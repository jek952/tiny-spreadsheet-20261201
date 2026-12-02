q=require
f=q('fs')
eval(''+q('zlib').brotliDecompressSync
(f.readFileSync('/bot/a')))