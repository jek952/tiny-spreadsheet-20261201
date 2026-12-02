// tiny spreadsheet evaluator for make.fun's formula subset (SPEC.md v1).
import{mkdirSync as MK,readdirSync as RD,readFileSync as RF,writeFileSync as WF}from'node:fs'
import{join as J}from'node:path'
const M=Math,F=M.floor,TR=M.trunc,FIN=Number.isFinite
const E=c=>({e:c}),iE=v=>v!==null&&typeof v=='object',DIV=E('#DIV/0!'),VAL=E('#VALUE!'),REF=E('#REF!'),NAME=E('#NAME?'),NA=E('#N/A'),NUM=E('#NUM!'),CIRC=E('#CIRC!')
const TH=e=>{throw e},ck=v=>iE(v)?TH(v):v
const NT=/^[+-]?(?:\d+(?:\.\d+)?|\.\d+)(?:[eE][+-]?\d+)?%?$/
const tN=s=>{const t=s.trim();return t==''||!NT.test(t)?VAL:t.endsWith('%')?+t.slice(0,-1)/100:+t}
const iN=v=>typeof v=='number',iS=v=>typeof v=='string',iB=v=>typeof v=='boolean'
const toN=v=>v===null?0:iN(v)?v:iB(v)?+v:iS(v)?ck(tN(v)):TH(v)
const TOT=v=>v===null?'':iS(v)?v:iB(v)?(v?'TRUE':'FALSE'):iN(v)?(v===0?'0':''+ +v.toPrecision(15)):TH(v)
const toB=v=>{if(v===null)return false;if(iB(v))return v;if(iN(v))return v!==0;if(iS(v)){const u=v.toUpperCase();return u=='TRUE'?true:u=='FALSE'?false:TH(VAL)}return TH(v)}
const tI=v=>TR(toN(v))
const fmt=v=>v===null?'0':iN(v)?''+v:iB(v)?(v?'TRUE':'FALSE'):iS(v)?JSON.stringify(v):v.e
const K=(c,r)=>c*1000+r
const CC=x=>x.toUpperCase().charCodeAt(0)-64
const RR=/^\$?([A-Za-z])\$?(\d+)$/
const tr=v=>iN(v)?0:iS(v)?1:2
const bl=o=>iS(o)?'':iB(o)?false:0
const cmp3=(a,b)=>{const t=tr(a);if(t==0)return a<b?-1:a>b?1:0;if(t==1){const x=a.toLowerCase(),y=b.toLowerCase();return x<y?-1:x>y?1:0}return a===b?0:a?1:-1}
let PS,PI
const W=()=>{while(PS[PI]==' ')PI++}
const PK=()=>{W();return PS[PI]}
const EAT=t=>{W();if(PS.startsWith(t,PI)){PI+=t.length;return 1}return 0}
const OPS=[['<=','>=','<>','=','<','>'],['&'],['+','-'],['*','/']]
const BIN=l=>{if(l>3)return PW()
let a=BIN(l+1)
for(;;){W();let op=null;for(const o of OPS[l])if(PS.startsWith(o,PI)){op=o;break}
if(!op)break;PI+=op.length;a={k:5,op,a,b:BIN(l+1)}}
return a}
const PW=()=>{let a=UN();while(PK()=='^'){PI++;a={k:5,op:'^',a,b:UN()}}return a}
const UN=()=>{const c=PK();if(c=='-'||c=='+'){PI++;return{k:6,op:c,x:UN()}}return PF()}
const PF=()=>{let a=PR();while(PK()=='%'){PI++;a={k:7,x:a}}return a}
const PR=()=>{W();const s=PS,c=s[PI]
if(c=='('){PI++;const n=BIN(0);EAT(')');return n}
if(c=='"'){PI++;let o='';for(;;){const ch=s[PI++];if(ch=='"'){if(s[PI]=='"'){o+='"';PI++}else break}else o+=ch}return{k:1,v:o}}
if(c>='0'&&c<='9'||c=='.'){const m=/^(?:\d+(?:\.\d+)?|\.\d+)(?:[eE][+-]?\d+)?/.exec(s.slice(PI));PI+=m[0].length;return{k:0,v:+m[0]}}
const m=/^\$?[A-Za-z]+\$?\d*/.exec(s.slice(PI))
if(m){const w=m[0];let j=PI+w.length;while(s[j]==' ')j++
if(s[j]=='('&&/^[A-Za-z]+$/.test(w)){PI=j+1;const A=[];W();if(s[PI]!=')'){A.push(BIN(0));while(EAT(','))A.push(BIN(0))}EAT(')');return{k:8,name:w.toUpperCase(),A}}
const rm=RR.exec(w)
if(rm){PI+=w.length;const col=CC(rm[1]),row=+rm[2]
if(PK()==':'){PI++;const w2=/^\$?[A-Za-z]\$?\d+/.exec(s.slice(PI))[0];PI+=w2.length;const r2=RR.exec(w2),c2=CC(r2[1]),rw2=+r2[2]
return{k:4,c1:M.min(col,c2),r1:M.min(row,rw2),c2:M.max(col,c2),r2:M.max(row,rw2)}}
return{k:3,c:col,r:row}}
PI+=w.length;const up=w.toUpperCase();if(up=='TRUE')return{k:2,v:true};if(up=='FALSE')return{k:2,v:false};return{k:9}}
PI++;return{k:0,v:0}}
const parse=f=>{PS=f;PI=0;return BIN(0)}
const pc=x=>{if(x[0]=='=')return{a:parse(x.slice(1)),f:1}
let v;if(x[0]=="'")v=x.slice(1);else if(x=='TRUE')v=true;else if(x=='FALSE')v=false;else if(/^-?\d+(\.\d+)?$/.test(x))v=+x;else v=x
return{raw:v,f:0}}
const lk=(val,cells,type)=>{const vt=tr(val)
const cc=c=>c===null||iE(c)||tr(c)!=vt?null:cmp3(c,val)
let b=-1;for(let i=0;i<cells.length;i++){const c=cc(cells[i]);if(c===null)continue
if(type==0){if(c==0)return i}else if(c*type<=0)b=i;else break}
return b}
const EP=Date.UTC(1899,11,30)
const dateSerial=(y,mo,d)=>(Date.UTC(y,mo-1,d)-EP)/864e5
const fromSerial=sr=>{const d=new Date(EP+sr*864e5);return[d.getUTCFullYear(),d.getUTCMonth()+1,d.getUTCDate()]}
let CL,CA,CI
const cv=(c,r)=>{if(c<1||c>26||r<1||r>999)return null;const k=K(c,r),cell=CL.get(k);if(!cell)return null;if(!cell.f)return cell.raw;if(CI.has(k))return CIRC;return ec(k)}
const ec=k=>{if(CA.has(k))return CA.get(k);let v;try{v=ev(CL.get(k).a)}catch(e){v=iE(e)?e:TH(e)}CA.set(k,v);return v}
const ev=n=>{switch(n.k){
case 0:case 1:case 2:return n.v
case 3:return cv(n.c,n.r)
case 4:return TH(VAL)
case 6:{const x=toN(ev(n.x));return n.op=='-'?(x?-x:0):x}
case 7:return toN(ev(n.x))/100
case 5:return eb(n)
case 8:return ck(cl(n))}}
const eb=n=>{const op=n.op,a=ev(n.a);ck(a)
if(op=='&'){const ta=TOT(a);return ta+TOT(ev(n.b))}
if(!'+-*/^'.includes(op))return cp(op,a,ck(ev(n.b)))
const na=toN(a),nb=toN(ev(n.b));let r
if(op=='+')r=na+nb;else if(op=='-')r=na-nb;else if(op=='*')r=na*nb
else if(op=='/'){if(nb===0)return TH(DIV);r=na/nb}
else{if(na===0&&nb===0)return TH(NUM);if(na===0&&nb<0)return TH(DIV);if(na<0&&!Number.isInteger(nb))return TH(NUM);r=M.pow(na,nb)}
return FIN(r)?r:TH(NUM)}
const cp=(op,a,b)=>{let av=a,bv=b
if(av===null&&bv===null){av=0;bv=0}else if(av===null)av=bl(bv);else if(bv===null)bv=bl(av)
const ta=tr(av),tb=tr(bv),c=ta!=tb?ta-tb:cmp3(av,bv)
return op=='='?c==0:op=='<>'?c!=0:op=='<'?c<0:op=='>'?c>0:op=='<='?c<=0:c>=0}
const rect=(c1,r1,c2,r2)=>{const o=[];for(let r=r1;r<=r2;r++)for(let c=c1;c<=c2;c++)o.push(cv(c,r));return o}
const c2=n=>n.k==4?rect(n.c1,n.r1,n.c2,n.r2):n.k==3?[cv(n.c,n.r)]:[ev(n)]
const rg=n=>n.k==4?[n.c1,n.r1,n.c2,n.r2]:[n.c,n.r,n.c,n.r]
const R=x=>x.k==3||x.k==4
const cl=n=>{const nm=n.name,A=n.A,L=A.length
if(n.k==9)return NAME
switch(nm){
case'IF':(L<2||L>3)&&TH(VAL);return toB(ev(A[0]))?ev(A[1]):L==3?ev(A[2]):false
case'SUM':case'AVERAGE':case'MIN':case'MAX':{L||TH(VAL);const ns=[]
for(const g of A){if(R(g)){for(const cv of c2(g)){if(iE(cv))return cv;if(iN(cv))ns.push(cv)}}else ns.push(toN(ev(g)))}
if(nm=='MIN')return ns.length?M.min(...ns):0
if(nm=='MAX')return ns.length?M.max(...ns):0
if(nm=='AVERAGE'&&!ns.length)return DIV
let s=0;for(const x of ns)s+=x;if(!FIN(s))return NUM
return nm=='AVERAGE'?s/ns.length:s}
case'COUNT':{L||TH(VAL);let n2=0
for(const g of A){if(R(g)){for(const cv of c2(g))if(iN(cv))n2++}else{let v;try{v=ev(g)}catch{continue}if(iN(v)||iB(v))n2++;else if(iS(v)&&!iE(tN(v)))n2++}}
return n2}
case'VLOOKUP':{(L<3||L>4)&&TH(VAL);const val=ev(A[0]);if(val===null)return NA
if(!R(A[1]))return VAL;const col=tI(ev(A[2])),ap=L==4?toB(ev(A[3])):true
const[c1,r1,c2,r2]=rg(A[1]),w=c2-c1+1;if(col<1)return VAL;if(col>w)return REF
const i=lk(val,rect(c1,r1,c1,r2),ap?1:0);return i<0?NA:cv(c1+col-1,r1+i)}
case'INDEX':{(L<2||L>3)&&TH(VAL);if(!R(A[0]))return VAL
const[c1,r1,c2,r2]=rg(A[0]),h=r2-r1+1,w=c2-c1+1,a1=tI(ev(A[1]))
let row,col;if(L==2){if(h==1&&w>1){row=1;col=a1}else{row=a1;col=1}}else{row=a1;col=tI(ev(A[2]))}
if(row<1||col<1)return VAL;if(row>h||col>w)return REF;return cv(c1+col-1,r1+row-1)}
case'MATCH':{(L<2||L>3)&&TH(VAL);const val=ev(A[0]);if(val===null)return NA
if(!R(A[1]))return VAL;const[c1,r1,c2,r2]=rg(A[1]),type=L==3?M.sign(tI(ev(A[2]))):1
const h=r2-r1+1,w=c2-c1+1;if(h>1&&w>1)return NA;const i=lk(val,rect(c1,r1,c2,r2),type);return i<0?NA:i+1}
case'CONCAT':{L||TH(VAL);let o=''
for(const g of A){if(R(g)){for(const cv of c2(g)){if(iE(cv))return cv;o+=TOT(cv)}}else o+=TOT(ev(g))}
return o}
case'LEFT':case'RIGHT':{(L<1||L>2)&&TH(VAL);const t=TOT(ev(A[0])),n2=L==2?tI(ev(A[1])):1;if(n2<0)return VAL;return nm=='LEFT'?t.slice(0,n2):(n2>=t.length?t:t.slice(t.length-n2))}
case'LEN':L!=1&&TH(VAL);return TOT(ev(A[0])).length
case'DATE':{L!=3&&TH(VAL);const y=tI(ev(A[0])),mo=tI(ev(A[1])),d=tI(ev(A[2]));if(y<1900||y>9999)return NUM;const sr=dateSerial(y,mo,d);return FIN(sr)&&sr>=61&&sr<=2958465?sr:NUM}
case'YEAR':case'MONTH':case'DAY':{L!=1&&TH(VAL);const sr=F(toN(ev(A[0])));if(sr<61||sr>2958465)return NUM;const q=fromSerial(sr);return nm=='YEAR'?q[0]:nm=='MONTH'?q[1]:q[2]}}
return NAME}
const cr=(n,out)=>{switch(n.k){
case 3:{const k=K(n.c,n.r),c=CL.get(k);if(c&&c.f)out.add(k);break}
case 4:{for(let r=n.r1;r<=n.r2;r++)for(let c=n.c1;c<=n.c2;c++){const k=K(c,r),cc=CL.get(k);if(cc&&cc.f)out.add(k)}break}
case 6:case 7:cr(n.x,out);break
case 5:cr(n.a,out);cr(n.b,out);break
case 8:for(const a of n.A)cr(a,out);break}}
const mark=()=>{const edges=new Map(),fk=[]
for(const[k,cell]of CL){if(!cell.f)continue;fk.push(k);const t=new Set();cr(cell.a,t);edges.set(k,t)}
for(const start of fk){const seen=new Set(),stk=[...edges.get(start)]
while(stk.length){const v=stk.pop();if(v===start){CI.add(start);break}if(seen.has(v))continue;seen.add(v);for(const w of edges.get(v)||[])stk.push(w)}}}
const ewb=text=>{CL=new Map();CA=new Map();CI=new Set();const order=[]
for(const line of text.split('\n')){if(line=='')continue;const t=line.indexOf('\t');if(t<0)continue
const ref=line.slice(0,t);if(!/^[A-Z]\d+$/.test(ref))continue
const cell=pc(line.slice(t+1)),k=K(CC(ref[0]),+ref.slice(1))
CL.set(k,cell);if(cell.f)order.push(k)}
mark()
const out=[]
for(const k of order){const ref=String.fromCharCode(64+F(k/1000))+k%1000
out.push(ref+'\t'+fmt(CI.has(k)?CIRC:ec(k))+'\n')}
return out.join('')}
const I=process.env.MAKEFUN_INPUT_DIR??'/input',O=process.env.MAKEFUN_OUTPUT_DIR??'/output'
for(const id of RD(I).sort()){MK(J(O,id),{recursive:true});WF(J(O,id,'values.txt'),ewb(RF(J(I,id,'workbook.txt'),'utf8')))}
