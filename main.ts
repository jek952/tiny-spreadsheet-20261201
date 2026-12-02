// tiny spreadsheet evaluator — my own implementation of make.fun's formula subset (SPEC.md v1).
// Reads /input/<id>/workbook.txt, writes /output/<id>/values.txt: one "<ref>\t<value>" line per formula cell.
import { mkdirSync, readdirSync, readFileSync, writeFileSync } from 'node:fs';
import { join } from 'node:path';

// ---- values ----------------------------------------------------------------
// A value: number | string | boolean | {e:code} | null(blank). Errors are {e}.
type Err = { e: string };
type Val = number | string | boolean | Err | null;
const ERRS = ['#DIV/0!', '#VALUE!', '#REF!', '#NAME?', '#N/A', '#NUM!', '#CIRC!'];
const isErr = (v: Val): v is Err => v !== null && typeof v === 'object';
const DIV0: Err = { e: '#DIV/0!' };
const VAL: Err = { e: '#VALUE!' };
const REF: Err = { e: '#REF!' };
const NAME: Err = { e: '#NAME?' };
const NA: Err = { e: '#N/A' };
const NUM: Err = { e: '#NUM!' };
const CIRC: Err = { e: '#CIRC!' };

// ---- number <-> text --------------------------------------------------------
const NUMTEXT = /^[+-]?(?:\d+(?:\.\d+)?|\.\d+)(?:[eE][+-]?\d+)?%?$/;
// text -> number or VALUE error
function textNum(s: string): number | Err {
  const t = s.trim();
  if (t === '' || !NUMTEXT.test(t)) return VAL;
  if (t.endsWith('%')) return Number(t.slice(0, -1)) / 100;
  return Number(t);
}
function toNum(v: Val): number | Err {
  if (v === null) return 0;
  if (typeof v === 'number') return v;
  if (typeof v === 'boolean') return v ? 1 : 0;
  if (typeof v === 'string') return textNum(v);
  return v; // error
}
function numText(n: number): string {
  if (n === 0) return '0';
  return String(Number(n.toPrecision(15)));
}
function toText(v: Val): string | Err {
  if (v === null) return '';
  if (typeof v === 'string') return v;
  if (typeof v === 'boolean') return v ? 'TRUE' : 'FALSE';
  if (typeof v === 'number') return numText(v);
  return v;
}
function toBool(v: Val): boolean | Err {
  if (v === null) return false;
  if (typeof v === 'boolean') return v;
  if (typeof v === 'number') return v !== 0;
  if (typeof v === 'string') {
    const u = v.toUpperCase();
    if (u === 'TRUE') return true;
    if (u === 'FALSE') return false;
    return VAL;
  }
  return v;
}
const toInt = (v: Val): number | Err => {
  const n = toNum(v);
  return isErr(n) ? n : Math.trunc(n);
};

// ---- output formatting ------------------------------------------------------
function fmt(v: Val): string {
  if (v === null) return '0';
  if (typeof v === 'number') return Object.is(v, -0) ? '0' : String(v);
  if (typeof v === 'boolean') return v ? 'TRUE' : 'FALSE';
  if (typeof v === 'string') return JSON.stringify(v);
  return v.e;
}

// ---- references -------------------------------------------------------------
// cell key = col*1000 + row ; col 1..26, row 1..999
const key = (c: number, r: number) => c * 1000 + r;

// ---- AST --------------------------------------------------------------------
type Node =
  | { k: 'num'; v: number }
  | { k: 'str'; v: string }
  | { k: 'bool'; v: boolean }
  | { k: 'ref'; c: number; r: number }
  | { k: 'range'; c1: number; r1: number; c2: number; r2: number }
  | { k: 'un'; op: string; x: Node }
  | { k: 'pct'; x: Node }
  | { k: 'bin'; op: string; a: Node; b: Node }
  | { k: 'call'; name: string; args: Node[] };

// ---- parser (recursive descent) --------------------------------------------
class Parser {
  s: string; i = 0;
  constructor(s: string) { this.s = s; }
  ws() { while (this.i < this.s.length && this.s[this.i] === ' ') this.i++; }
  peek() { this.ws(); return this.s[this.i]; }
  eat(t: string) { this.ws(); if (this.s.startsWith(t, this.i)) { this.i += t.length; return true; } return false; }
  parse(): Node { const n = this.cmp(); return n; }
  cmp(): Node {
    let a = this.concat();
    for (;;) {
      this.ws();
      let op: string | null = null;
      for (const o of ['<=', '>=', '<>', '=', '<', '>']) if (this.s.startsWith(o, this.i)) { op = o; break; }
      if (!op) break;
      this.i += op.length;
      a = { k: 'bin', op, a, b: this.concat() };
    }
    return a;
  }
  concat(): Node {
    let a = this.add();
    while (this.peek() === '&') { this.i++; a = { k: 'bin', op: '&', a, b: this.add() }; }
    return a;
  }
  add(): Node {
    let a = this.mul();
    for (;;) { const c = this.peek(); if (c === '+' || c === '-') { this.i++; a = { k: 'bin', op: c, a, b: this.mul() }; } else break; }
    return a;
  }
  mul(): Node {
    let a = this.pow();
    for (;;) { const c = this.peek(); if (c === '*' || c === '/') { this.i++; a = { k: 'bin', op: c, a, b: this.pow() }; } else break; }
    return a;
  }
  pow(): Node {
    let a = this.unary();
    while (this.peek() === '^') { this.i++; a = { k: 'bin', op: '^', a, b: this.unary() }; }
    return a;
  }
  unary(): Node {
    const c = this.peek();
    if (c === '-' || c === '+') { this.i++; return { k: 'un', op: c, x: this.unary() }; }
    return this.postfix();
  }
  postfix(): Node {
    let a = this.primary();
    while (this.peek() === '%') { this.i++; a = { k: 'pct', x: a }; }
    return a;
  }
  primary(): Node {
    this.ws();
    const c = this.s[this.i];
    if (c === '(') { this.i++; const n = this.cmp(); this.eat(')'); return n; }
    if (c === '"') {
      this.i++; let out = '';
      for (;;) {
        const ch = this.s[this.i++];
        if (ch === '"') { if (this.s[this.i] === '"') { out += '"'; this.i++; } else break; }
        else out += ch;
      }
      return { k: 'str', v: out };
    }
    if (c >= '0' && c <= '9' || c === '.') {
      const m = /^(?:\d+(?:\.\d+)?|\.\d+)(?:[eE][+-]?\d+)?/.exec(this.s.slice(this.i))!;
      this.i += m[0].length;
      return { k: 'num', v: Number(m[0]) };
    }
    // word / ref / function
    const m = /^\$?[A-Za-z]+\$?\d*/.exec(this.s.slice(this.i));
    if (m) {
      const word = m[0];
      // function call?
      let j = this.i + word.length;
      while (this.s[j] === ' ') j++;
      if (this.s[j] === '(' && /^[A-Za-z]+$/.test(word)) {
        this.i = j + 1;
        const args: Node[] = [];
        this.ws();
        if (this.s[this.i] !== ')') {
          args.push(this.cmp());
          while (this.eat(',')) args.push(this.cmp());
        }
        this.eat(')');
        return { k: 'call', name: word.toUpperCase(), args };
      }
      // reference?
      const rm = /^(\$?)([A-Za-z])(\$?)(\d+)$/.exec(word);
      if (rm) {
        this.i += word.length;
        const col = rm[2].toUpperCase().charCodeAt(0) - 64;
        const row = Number(rm[4]);
        // range?
        if (this.peek() === ':') {
          this.i++;
          const w2 = /^\$?[A-Za-z]\$?\d+/.exec(this.s.slice(this.i))![0];
          this.i += w2.length;
          const rm2 = /^(\$?)([A-Za-z])(\$?)(\d+)$/.exec(w2)!;
          const col2 = rm2[2].toUpperCase().charCodeAt(0) - 64;
          const row2 = Number(rm2[4]);
          return { k: 'range', c1: Math.min(col, col2), r1: Math.min(row, row2), c2: Math.max(col, col2), r2: Math.max(row, row2) };
        }
        return { k: 'ref', c: col, r: row };
      }
      // bare word
      this.i += word.length;
      const up = word.toUpperCase();
      if (up === 'TRUE') return { k: 'bool', v: true };
      if (up === 'FALSE') return { k: 'bool', v: false };
      return { k: 'call', name: '__NAME__', args: [] }; // #NAME?
    }
    // unknown char — shouldn't happen on valid input
    this.i++;
    return { k: 'num', v: 0 };
  }
}

// ---- workbook model ---------------------------------------------------------
type Cell = { raw: Val; ast?: Node; isFormula: boolean };

function parseContent(content: string): Cell {
  if (content.startsWith('=')) {
    const ast = new Parser(content.slice(1)).parse();
    return { raw: null, ast, isFormula: true };
  }
  let v: Val;
  if (content.startsWith("'")) v = content.slice(1);
  else if (content === 'TRUE') v = true;
  else if (content === 'FALSE') v = false;
  else if (/^-?\d+(\.\d+)?$/.test(content)) v = Number(content);
  else v = content;
  return { raw: v, isFormula: false };
}

// ---- evaluator --------------------------------------------------------------
class Sheet {
  cells = new Map<number, Cell>();
  cache = new Map<number, Val>();
  state = new Map<number, number>(); // 0=computing,1=done
  circ = new Set<number>(); // cells on a cycle

  getCell(c: number, r: number): Cell | undefined { return this.cells.get(key(c, r)); }

  // value of a reference target cell
  cellValue(c: number, r: number): Val {
    if (c < 1 || c > 26 || r < 1 || r > 999) return null;
    const k = key(c, r);
    const cell = this.cells.get(k);
    if (!cell) return null;
    if (!cell.isFormula) return cell.raw;
    if (this.circ.has(k)) return CIRC;
    return this.evalCell(k);
  }

  evalCell(k: number): Val {
    if (this.cache.has(k)) return this.cache.get(k)!;
    const cell = this.cells.get(k)!;
    const v = this.evalNode(cell.ast!);
    this.cache.set(k, v);
    return v;
  }

  evalNode(n: Node): Val {
    switch (n.k) {
      case 'num': return n.v;
      case 'str': return n.v;
      case 'bool': return n.v;
      case 'ref': return this.cellValue(n.c, n.r);
      case 'range': return VAL; // range used as single value
      case 'un': {
        const x = this.evalNode(n.x);
        const num = toNum(x);
        if (isErr(num)) return num;
        if (n.op === '-') { const r = -num; return r === 0 ? 0 : r; }
        return num;
      }
      case 'pct': {
        const x = this.evalNode(n.x);
        const num = toNum(x);
        if (isErr(num)) return num;
        return num / 100;
      }
      case 'bin': return this.evalBin(n);
      case 'call': return this.evalCall(n);
    }
  }

  evalBin(n: { op: string; a: Node; b: Node }): Val {
    const op = n.op;
    const a = this.evalNode(n.a);
    if (isErr(a)) return a;
    if (op === '&') {
      const ta = toText(a); if (isErr(ta)) return ta;
      const b = this.evalNode(n.b); if (isErr(b)) return b;
      const tb = toText(b); if (isErr(tb)) return tb;
      return ta + tb;
    }
    if (op === '=' || op === '<>' || op === '<' || op === '>' || op === '<=' || op === '>=') {
      const b = this.evalNode(n.b); if (isErr(b)) return b;
      return this.compare(op, a, b);
    }
    // arithmetic
    const na = toNum(a); if (isErr(na)) return na;
    const b = this.evalNode(n.b); if (isErr(b)) return b;
    const nb = toNum(b); if (isErr(nb)) return nb;
    let r: number;
    switch (op) {
      case '+': r = na + nb; break;
      case '-': r = na - nb; break;
      case '*': r = na * nb; break;
      case '/': if (nb === 0) return DIV0; r = na / nb; break;
      case '^': {
        if (na === 0 && nb === 0) return NUM;
        if (na === 0 && nb < 0) return DIV0;
        if (na < 0 && !Number.isInteger(nb)) return NUM;
        r = Math.pow(na, nb);
        break;
      }
      default: r = 0;
    }
    if (!Number.isFinite(r)) return NUM;
    return r;
  }

  // comparison with blank-coercion and cross-type ordering
  compare(op: string, a: Val, b: Val): Val {
    // resolve blanks to the other side's type
    let av = a, bv = b;
    if (av === null && bv === null) { av = 0; bv = 0; }
    else if (av === null) av = blankLike(bv);
    else if (bv === null) bv = blankLike(av);
    const ta = typeRank(av), tb = typeRank(bv);
    let cmp: number;
    if (ta !== tb) cmp = ta - tb;
    else if (ta === 0) cmp = (av as number) - (bv as number) < 0 ? -1 : (av as number) === (bv as number) ? 0 : 1;
    else if (ta === 1) cmp = cmpText(av as string, bv as string);
    else cmp = (av === bv) ? 0 : (av ? 1 : -1);
    switch (op) {
      case '=': return cmp === 0;
      case '<>': return cmp !== 0;
      case '<': return cmp < 0;
      case '>': return cmp > 0;
      case '<=': return cmp <= 0;
      case '>=': return cmp >= 0;
    }
    return VAL;
  }

  // ---- reference-arg collection: cells in row-major order --------------------
  collectCells(n: Node): Val[] | Err {
    if (n.k === 'range') {
      const out: Val[] = [];
      for (let r = n.r1; r <= n.r2; r++)
        for (let c = n.c1; c <= n.c2; c++)
          out.push(this.cellValue(c, r));
      return out;
    }
    if (n.k === 'ref') return [this.cellValue(n.c, n.r)];
    // any other expression -> single value
    const v = this.evalNode(n);
    return [v];
  }

  evalCall(n: { name: string; args: Node[] }): Val {
    const name = n.name;
    const A = n.args;
    if (name === '__NAME__') return NAME;

    const asVal = (node: Node): Val => this.evalNode(node);

    switch (name) {
      case 'IF': {
        if (A.length < 2 || A.length > 3) return VAL;
        const cond = toBool(asVal(A[0]));
        if (isErr(cond)) return cond;
        if (cond) return asVal(A[1]);
        if (A.length === 3) return asVal(A[2]);
        return false;
      }
      case 'SUM': case 'AVERAGE': case 'MIN': case 'MAX': {
        if (A.length < 1) return VAL;
        const nums: number[] = [];
        for (const arg of A) {
          if (arg.k === 'range' || arg.k === 'ref') {
            const cells = this.collectCells(arg) as Val[];
            for (const cv of cells) {
              if (isErr(cv)) return cv;
              if (typeof cv === 'number') nums.push(cv);
              // skip text, boolean, blank
            }
          } else {
            const v = asVal(arg);
            const nn = toNum(v);
            if (isErr(nn)) return nn;
            nums.push(nn);
          }
        }
        if (name === 'SUM') { let s = 0; for (const x of nums) s += x; return Number.isFinite(s) ? s : NUM; }
        if (name === 'AVERAGE') { if (nums.length === 0) return DIV0; let s = 0; for (const x of nums) s += x; return Number.isFinite(s) ? s / nums.length : NUM; }
        if (name === 'MIN') { if (nums.length === 0) return 0; return Math.min(...nums); }
        if (name === 'MAX') { if (nums.length === 0) return 0; return Math.max(...nums); }
        break;
      }
      case 'COUNT': {
        if (A.length < 1) return VAL;
        let count = 0;
        for (const arg of A) {
          if (arg.k === 'range' || arg.k === 'ref') {
            const cells = this.collectCells(arg) as Val[];
            for (const cv of cells) if (typeof cv === 'number') count++;
          } else {
            const v = asVal(arg);
            if (isErr(v)) continue; // skip errors
            if (typeof v === 'number') count++;
            else if (typeof v === 'boolean') count++;
            else if (typeof v === 'string') { const nn = textNum(v); if (!isErr(nn)) count++; }
          }
        }
        return count;
      }
      case 'VLOOKUP': {
        if (A.length < 3 || A.length > 4) return VAL;
        const val = asVal(A[0]);
        if (isErr(val)) return val;
        if (val === null) return NA;
        if (A[1].k !== 'range' && A[1].k !== 'ref') return VAL;
        const colN = toInt(asVal(A[2]));
        if (isErr(colN)) return colN;
        let approx: boolean | Err = true;
        if (A.length === 4) { approx = toBool(asVal(A[3])); if (isErr(approx)) return approx; }
        const range = A[1] as Extract<Node, { k: 'range' }> | Extract<Node, { k: 'ref' }>;
        let c1: number, r1: number, c2: number, r2: number;
        if (range.k === 'range') { c1 = range.c1; r1 = range.r1; c2 = range.c2; r2 = range.r2; }
        else { c1 = c2 = range.c; r1 = r2 = range.r; }
        const width = c2 - c1 + 1;
        if (colN < 1) return VAL;
        if (colN > width) return REF;
        // first column cells
        const firstCol: Val[] = [];
        for (let r = r1; r <= r2; r++) firstCol.push(this.cellValue(c1, r));
        const type = approx ? 1 : 0;
        const idx = lookup(val, firstCol, type);
        if (idx < 0) return NA;
        const rr = r1 + idx;
        return this.cellValue(c1 + colN - 1, rr);
      }
      case 'INDEX': {
        if (A.length < 2 || A.length > 3) return VAL;
        if (A[0].k !== 'range' && A[0].k !== 'ref') return VAL;
        const range = A[0] as Extract<Node, { k: 'range' }> | Extract<Node, { k: 'ref' }>;
        let c1: number, r1: number, c2: number, r2: number;
        if (range.k === 'range') { c1 = range.c1; r1 = range.r1; c2 = range.c2; r2 = range.r2; }
        else { c1 = c2 = range.c; r1 = r2 = range.r; }
        const h = r2 - r1 + 1, w = c2 - c1 + 1;
        const a1 = toInt(asVal(A[1]));
        if (isErr(a1)) return a1;
        let row: number, col: number;
        if (A.length === 2) {
          if (h === 1 && w > 1) { row = 1; col = a1; }
          else { row = a1; col = 1; }
        } else {
          row = a1;
          const a2 = toInt(asVal(A[2])); if (isErr(a2)) return a2;
          col = a2;
        }
        if (row < 1 || col < 1) return VAL;
        if (row > h || col > w) return REF;
        return this.cellValue(c1 + col - 1, r1 + row - 1);
      }
      case 'MATCH': {
        if (A.length < 2 || A.length > 3) return VAL;
        const val = asVal(A[0]);
        if (isErr(val)) return val;
        if (val === null) return NA;
        if (A[1].k !== 'range' && A[1].k !== 'ref') return VAL;
        const range = A[1] as Extract<Node, { k: 'range' }> | Extract<Node, { k: 'ref' }>;
        let c1: number, r1: number, c2: number, r2: number;
        if (range.k === 'range') { c1 = range.c1; r1 = range.r1; c2 = range.c2; r2 = range.r2; }
        else { c1 = c2 = range.c; r1 = r2 = range.r; }
        let type = 1;
        if (A.length === 3) { const t = toInt(asVal(A[2])); if (isErr(t)) return t; type = Math.sign(t); }
        const h = r2 - r1 + 1, w = c2 - c1 + 1;
        if (h > 1 && w > 1) return NA;
        const cells: Val[] = [];
        for (let r = r1; r <= r2; r++) for (let c = c1; c <= c2; c++) cells.push(this.cellValue(c, r));
        const idx = lookup(val, cells, type);
        if (idx < 0) return NA;
        return idx + 1;
      }
      case 'CONCAT': {
        if (A.length < 1) return VAL;
        let out = '';
        for (const arg of A) {
          if (arg.k === 'range' || arg.k === 'ref') {
            const cells = this.collectCells(arg) as Val[];
            for (const cv of cells) { const t = toText(cv); if (isErr(t)) return t; out += t; }
          } else {
            const v = asVal(arg); const t = toText(v); if (isErr(t)) return t; out += t;
          }
        }
        return out;
      }
      case 'LEFT': case 'RIGHT': {
        if (A.length < 1 || A.length > 2) return VAL;
        const t = toText(asVal(A[0])); if (isErr(t)) return t;
        let nn = 1;
        if (A.length === 2) { const x = toInt(asVal(A[1])); if (isErr(x)) return x; nn = x; }
        if (nn < 0) return VAL;
        return name === 'LEFT' ? t.slice(0, nn) : (nn >= t.length ? t : t.slice(t.length - nn));
      }
      case 'LEN': {
        if (A.length !== 1) return VAL;
        const t = toText(asVal(A[0])); if (isErr(t)) return t;
        return t.length;
      }
      case 'DATE': {
        if (A.length !== 3) return VAL;
        const y = toInt(asVal(A[0])); if (isErr(y)) return y;
        const mo = toInt(asVal(A[1])); if (isErr(mo)) return mo;
        const d = toInt(asVal(A[2])); if (isErr(d)) return d;
        if (y < 1900 || y > 9999) return NUM;
        const serial = dateSerial(y, mo, d);
        if (serial < 61 || serial > 2958465) return NUM;
        return serial;
      }
      case 'YEAR': case 'MONTH': case 'DAY': {
        if (A.length !== 1) return VAL;
        const s = toNum(asVal(A[0])); if (isErr(s)) return s;
        const serial = Math.floor(s);
        if (serial < 61 || serial > 2958465) return NUM;
        const [yy, mm, dd] = fromSerial(serial);
        return name === 'YEAR' ? yy : name === 'MONTH' ? mm : dd;
      }
    }
    return NAME; // not a known function
  }
}

// blank coerces to other side's type default
function blankLike(other: Val): Val {
  if (typeof other === 'number') return 0;
  if (typeof other === 'string') return '';
  if (typeof other === 'boolean') return false;
  return 0;
}
// type ordering: number < text < boolean  => 0,1,2
function typeRank(v: Val): number {
  if (typeof v === 'number') return 0;
  if (typeof v === 'string') return 1;
  return 2; // boolean
}
function cmpText(a: string, b: string): number {
  const la = a.toLowerCase(), lb = b.toLowerCase();
  if (la < lb) return -1;
  if (la > lb) return 1;
  return 0;
}

// lookup in list of cells by type; returns 0-based index or -1
function lookup(val: Val, cells: Val[], type: number): number {
  const vt = typeRank(val);
  const eqOrCmp = (cell: Val): number | null => {
    // skip blank, error, different type
    if (cell === null || isErr(cell)) return null;
    if (typeRank(cell) !== vt) return null;
    // compare cell vs val (returns sign of cell - val)
    if (vt === 0) { const a = cell as number, b = val as number; return a < b ? -1 : a > b ? 1 : 0; }
    if (vt === 1) return cmpText(cell as string, val as string);
    const a = cell as boolean, b = val as boolean; return a === b ? 0 : (a ? 1 : -1);
  };
  if (type === 0) {
    for (let i = 0; i < cells.length; i++) { const c = eqOrCmp(cells[i]); if (c === 0) return i; }
    return -1;
  }
  if (type === 1) {
    // last one at or below the value, stopping at the first above
    let best = -1;
    for (let i = 0; i < cells.length; i++) {
      const c = eqOrCmp(cells[i]);
      if (c === null) continue;
      if (c <= 0) best = i;
      else break;
    }
    return best;
  }
  // type -1: last one at or above value, stopping at first below
  let best = -1;
  for (let i = 0; i < cells.length; i++) {
    const c = eqOrCmp(cells[i]);
    if (c === null) continue;
    if (c >= 0) best = i;
    else break;
  }
  return best;
}

// ---- Excel date serials -----------------------------------------------------
// serial 61 = 1900-03-01, proleptic Gregorian; day after 1899-12-30 is serial 1.
// Account for Excel's fictional 1900-02-29 (serials 1..60).
function dateSerial(y: number, mo: number, d: number): number {
  // normalize month into year
  let year = y + Math.floor((mo - 1) / 12);
  let month = ((mo - 1) % 12 + 12) % 12 + 1;
  // days from 1899-12-30 using Gregorian, then adjust for day offset
  const g = gregorianToDays(year, month, 1) + (d - 1);
  return g;
}
// days since 1899-12-30 (serial), proleptic Gregorian, but serials >=61 only valid.
// We compute true Gregorian serial where 1900-03-01 = 61.
function gregorianToDays(y: number, m: number, d: number): number {
  // days from epoch 1899-12-30
  const a = Math.floor((14 - m) / 12);
  const yy = y + 4800 - a;
  const mm = m + 12 * a - 3;
  const jdn = d + Math.floor((153 * mm + 2) / 5) + 365 * yy + Math.floor(yy / 4) - Math.floor(yy / 100) + Math.floor(yy / 400) - 32045;
  // serial 61 = 1900-03-01 (JDN 2415080) => offset 2415019
  return jdn - 2415019;
}
function fromSerial(serial: number): [number, number, number] {
  const jdn = serial + 2415019;
  let a = jdn + 32044;
  let b = Math.floor((4 * a + 3) / 146097);
  let c = a - Math.floor((146097 * b) / 4);
  let dd = Math.floor((4 * c + 3) / 1461);
  let e = c - Math.floor((1461 * dd) / 4);
  let m = Math.floor((5 * e + 2) / 153);
  const day = e - Math.floor((153 * m + 2) / 5) + 1;
  const month = m + 3 - 12 * Math.floor(m / 10);
  const year = 100 * b + dd - 4800 + Math.floor(m / 10);
  return [year, month, day];
}

// ---- circular reference detection ------------------------------------------
// Build reference graph over formula cells; mark every cell on a cycle as CIRC.
function markCircular(sheet: Sheet) {
  // edges: formula cell -> each formula cell it names (through ref/range, any arg)
  const edges = new Map<number, Set<number>>();
  const formulaKeys: number[] = [];
  for (const [k, cell] of sheet.cells) {
    if (!cell.isFormula) continue;
    formulaKeys.push(k);
    const targets = new Set<number>();
    collectRefs(cell.ast!, targets, sheet);
    edges.set(k, targets);
  }
  // Tarjan SCC
  let index = 0;
  const idx = new Map<number, number>();
  const low = new Map<number, number>();
  const onStack = new Set<number>();
  const stack: number[] = [];
  const circ = sheet.circ;
  const strongconnect = (v: number) => {
    idx.set(v, index); low.set(v, index); index++;
    stack.push(v); onStack.add(v);
    for (const w of edges.get(v) ?? []) {
      if (!idx.has(w)) { strongconnect(w); low.set(v, Math.min(low.get(v)!, low.get(w)!)); }
      else if (onStack.has(w)) low.set(v, Math.min(low.get(v)!, idx.get(w)!));
    }
    if (low.get(v) === idx.get(v)) {
      const comp: number[] = [];
      let w: number;
      do { w = stack.pop()!; onStack.delete(w); comp.push(w); } while (w !== v);
      if (comp.length > 1) for (const c of comp) circ.add(c);
      else {
        // self-loop?
        if ((edges.get(v) ?? new Set()).has(v)) circ.add(v);
      }
    }
  };
  // iterative would be safer but recursion is fine for <=200 cells
  for (const k of formulaKeys) if (!idx.has(k)) strongconnect(k);
}

// collect all formula cells named by this AST (whether evaluated or not)
function collectRefs(n: Node, out: Set<number>, sheet: Sheet) {
  switch (n.k) {
    case 'ref': {
      const k = key(n.c, n.r);
      const cell = sheet.cells.get(k);
      if (cell && cell.isFormula) out.add(k);
      break;
    }
    case 'range': {
      for (let r = n.r1; r <= n.r2; r++) for (let c = n.c1; c <= n.c2; c++) {
        const k = key(c, r);
        const cell = sheet.cells.get(k);
        if (cell && cell.isFormula) out.add(k);
      }
      break;
    }
    case 'un': case 'pct': collectRefs(n.k === 'un' ? n.x : n.x, out, sheet); break;
    case 'bin': collectRefs(n.a, out, sheet); collectRefs(n.b, out, sheet); break;
    case 'call': for (const a of n.args) collectRefs(a, out, sheet); break;
  }
}

// ---- top-level per-workbook -------------------------------------------------
function evalWorkbook(text: string): string {
  const sheet = new Sheet();
  const order: number[] = [];
  for (const line of text.split('\n')) {
    if (line === '') continue;
    const t = line.indexOf('\t');
    if (t < 0) continue;
    const ref = line.slice(0, t);
    const content = line.slice(t + 1);
    const rm = /^([A-Z])(\d+)$/.exec(ref);
    if (!rm) continue;
    const c = rm[1].charCodeAt(0) - 64;
    const r = Number(rm[2]);
    const cell = parseContent(content);
    sheet.cells.set(key(c, r), cell);
    if (cell.isFormula) order.push(key(c, r));
  }
  markCircular(sheet);
  const out: string[] = [];
  for (const k of order) {
    const c = Math.floor(k / 1000), r = k % 1000;
    const ref = String.fromCharCode(64 + c) + r;
    let v: Val;
    if (sheet.circ.has(k)) v = CIRC;
    else v = sheet.evalCell(k);
    out.push(ref + '\t' + fmt(v) + '\n');
  }
  return out.join('');
}

// ---- main -------------------------------------------------------------------
const I = process.env.MAKEFUN_INPUT_DIR ?? '/input';
const O = process.env.MAKEFUN_OUTPUT_DIR ?? '/output';
for (const id of readdirSync(I).sort()) {
  const text = readFileSync(join(I, id, 'workbook.txt'), 'utf8');
  mkdirSync(join(O, id), { recursive: true });
  writeFileSync(join(O, id, 'values.txt'), evalWorkbook(text));
}
