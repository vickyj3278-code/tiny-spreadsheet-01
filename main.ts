import*as F from'node:fs';
const M=Math,[eD,eV,eR,eM,eA,eU,eC]=['#DIV/0!','#VALUE!','#REF!','#NAME?','#N/A','#NUM!','#CIRC!'].map(c=>({e:c}));
const isE=v=>v?.e!==undefined;
const fin=x=>isFinite(x)?x:eU;
const TR=/\s*(?:(\d+(?:\.\d+)?)|("(?:[^"]|"")*")|(\$?[A-Z]\$?[1-9]\d{0,2}(?::\$?[A-Z]\$?[1-9]\d{0,2})?)(?![A-Za-z0-9_.(])|([A-Za-z_][A-Za-z0-9_.]*)|(<>|<=|>=|[-+*/^&=<>%(),]))/y;
const TF=[x=>+x,x=>x.slice(1,-1).replaceAll('""','"'),x=>x.replaceAll('$',''),x=>x.toUpperCase(),x=>x];
function toks(s){const o=[];let a=0;while(1){TR.lastIndex=a;const m=TR.exec(s);if(!m)break;a=TR.lastIndex;
const g=m.findIndex((v,j)=>j&&v);o.push([g-1,TF[g-1](m[g])]);}return o;}
function parse(s){const T=toks(s);let i=0;
const isOp=()=>T[i]&&T[i][0]===4,op=v=>isOp()&&T[i][1]===v;
const bin=(nx,os)=>{let a=nx();while(isOp()&&os.includes(T[i][1]))a=[6,T[i++][1],a,nx()];return a;};
function prim(){const t=T[i++],k=t[0];
if(k<2)return[0,t[1]];
if(k===2){const ps=t[1].split(':').map(x=>[x.charCodeAt()-64,+x.slice(1)]);
if(ps.length===1)return[1,ps[0][0],ps[0][1]];const[a,b]=ps;
return[2,M.min(a[0],b[0]),M.min(a[1],b[1]),M.max(a[0],b[0]),M.max(a[1],b[1])];}
if(k===3){if(op('(')){const A=[];for(i++;!op(')');i++){A.push(cmp());if(!op(','))break;}i++;return[7,t[1],A];}
return[3,t[1]];}
const e=cmp();i++;return e;}
function un(){if(op('-')||op('+'))return[4,T[i++][1],un()];let a=prim();while(op('%')){i++;a=[5,a];}return a;}
const LV=[['=','<>','<','>','<=','>='],['&'],['+','-'],['*','/'],['^']];
const lvl=k=>k===5?un:()=>bin(lvl(k+1),LV[k]);
const cmp=lvl(0);
return cmp();}
const E0=Date.UTC(1899,11,30);
function sheet(text){const at=new Map(),fs=[];
for(const line of text.split('\n')){if(line==='')continue;const t=line.indexOf('\t'),ref=line.slice(0,t),src=line.slice(t+1);
const c=ref.charCodeAt()-64,r=+ref.slice(1),f=src[0]==='=';
const L={c,r,ref,a:f?parse(src.slice(1)):null,v:f?undefined:src[0]==="'"?src.slice(1):src==='TRUE'?true:src==='FALSE'?false:/^-?\d+(\.\d+)?$/.test(src)?+src:src};
at.set(r*32+c,L);if(f)fs.push(L);}
for(const f of fs){f.d=new Set();
const walk=n=>{if(n[0]===1){const g=at.get(n[2]*32+n[1]);if(g&&g.a)f.d.add(g);}
else if(n[0]===2){for(const g of fs)if(g.c>=n[1]&&g.c<=n[3]&&g.r>=n[2]&&g.r<=n[4])f.d.add(g);}
else for(const a of n[0]===6?[n[2],n[3]]:n[0]===4?[n[2]]:n[0]===5?[n[1]]:n[0]===7?n[2]:[])walk(a);};
walk(f.a);}
for(const f of fs){const seen=new Set(),stack=[...f.d];
while(stack.length){const x=stack.pop();if(x===f){f.z=true;break;}
if(seen.has(x))continue;seen.add(x);for(const y of x.d)stack.push(y);}}
function V(c,r){const x=at.get(r*32+c);if(!x)return null;if(!x.a)return x.v;
if(x.z)return eC;if(x.v===undefined){const v=EV(x.a);x.v=v===null?0:v;}return x.v;}
function N(v){if(typeof v==='number')return v;if(v===null)return 0;if(isE(v))return v;if(typeof v==='boolean')return+v;
const m=/^\s*([+-]?(?:\d+(?:\.\d*)?|\.\d+)(?:[eE][+-]?\d+)?)\s*(%?)\s*$/.exec(v);return m===null?eV:m[2]==='%'?+m[1]/100:+m[1];}
function S(v){if(typeof v==='string')return v;if(v===null)return'';if(isE(v))return v;
return typeof v==='boolean'?(v?'TRUE':'FALSE'):''+Number(v.toPrecision(15));}
function B(v){const t=typeof v;
if(t==='boolean')return v;if(t==='number')return v!==0;
if(t==='string'){const u=v.toUpperCase();return u==='TRUE'?true:u==='FALSE'?false:eV;}
return v===null?false:v;}
const zz=(v,o)=>v===null?(typeof o==='number'?0:typeof o==='string'?'':false):v;
function O(a,b){a=zz(a,b);b=zz(b,a);const ra=typeof a,rb=typeof b;
if(ra!==rb)return ra==='number'?-1:rb==='number'?1:ra==='string'?-1:1;
if(ra==='string'){const la=a.toLowerCase(),lb=b.toLowerCase();return la<lb?-1:la>lb?1:0;}
return a<b?-1:a>b?1:0;}
function LK(v,list,t){let f=-1,k=-1;for(const x of list){k++;
if(x===null||isE(x)||typeof x!==typeof v)continue;const o=O(x,v);
if(t===0){if(o===0)return k;}else if(t===1?o<=0:o>=0)f=k;else break;}return f;}
const R=n=>n[0]===2?{c1:n[1],r1:n[2],c2:n[3],r2:n[4]}:n[0]===1?{c1:n[1],r1:n[2],c2:n[1],r2:n[2]}:null;
function*CS(q){for(let r=q.r1;r<=q.r2;r++)for(let c=q.c1;c<=q.c2;c++)yield V(c,r);}
function NS(A){const o=[];for(const a of A){const q=R(a);
if(q){for(const v of CS(q)){if(isE(v))return v;if(typeof v==='number')o.push(v);}}
else{const v=N(EV(a));if(isE(v))return v;o.push(v);}}return o;}
const na=(A,lo,hi)=>A.length>=lo&&A.length<=hi,wn=a=>{const v=N(EV(a));return isE(v)?v:M.trunc(v);};
function agg(A,m){const xs=NS(A);if(isE(xs))return xs;let s=0,v=xs.length?xs[0]:0;
for(const x of xs){s+=x;if(m===2&&x<v||m===3&&x>v)v=x;}
return m===0?fin(s):m===1?(xs.length?fin(s/xs.length):eD):v;}
function side(A,l){if(!na(A,1,2))return eV;const t=S(EV(A[0]));if(isE(t))return t;
const n=A.length===2?wn(A[1]):1;if(isE(n))return n;if(n<0)return eV;
return l?t.slice(0,n):n===0?'':t.slice(-n);}
function part(A,k){if(!na(A,1,1))return eV;let n=N(EV(A[0]));if(isE(n))return n;n=M.floor(n);
if(n<61||n>2958465)return eU;const d=new Date(E0+n*864e5).toISOString();
return +d.slice(0,10).split('-')[k];}
function lkf(A,m){if(!na(A,m===0?3:2,m===0?4:3))return eV;
if(m===1){const q=R(A[0]);if(!q)return eV;let row=wn(A[1]);if(isE(row))return row;let col=1;
if(A.length===3){col=wn(A[2]);if(isE(col))return col;}
else if(q.r1===q.r2&&q.c2>q.c1){col=row;row=1;}
if(row<1||col<1)return eV;if(row>q.r2-q.r1+1||col>q.c2-q.c1+1)return eR;
return V(q.c1+col-1,q.r1+row-1);}
const v=EV(A[0]);if(isE(v))return v;if(v===null)return eA;const q=R(A[1]);if(!q)return eV;
if(m===2){let t=1;if(A.length===3){t=wn(A[2]);if(isE(t))return t;t=M.sign(t);}
if(q.r1!==q.r2&&q.c1!==q.c2)return eA;const k=LK(v,CS(q),t);return k<0?eA:k+1;}
const col=wn(A[2]);if(isE(col))return col;const ap=A.length===4?B(EV(A[3])):true;if(isE(ap))return ap;
if(col<1)return eV;if(col>q.c2-q.c1+1)return eR;
const k=LK(v,CS({c1:q.c1,r1:q.r1,c2:q.c1,r2:q.r2}),ap?1:0);return k<0?eA:V(q.c1+col-1,q.r1+k);}
const FN={
SUM:A=>agg(A,0),AVERAGE:A=>agg(A,1),MIN:A=>agg(A,2),MAX:A=>agg(A,3),
COUNT:A=>{let n=0;for(const a of A){const q=R(a);
if(q){for(const v of CS(q))if(typeof v==='number')n++;}
else{const v=EV(a);if(typeof v!=='object'&&!isE(N(v)))n++;}}return n;},
IF:A=>{if(!na(A,2,3))return eV;const c=B(EV(A[0]));if(isE(c))return c;
return c?EV(A[1]):A.length===3?EV(A[2]):false;},
VLOOKUP:A=>lkf(A,0),INDEX:A=>lkf(A,1),MATCH:A=>lkf(A,2),
CONCAT:A=>{let s='';for(const a of A){const q=R(a);
for(const v of q?CS(q):[EV(a)]){const t=S(v);if(isE(t))return t;s+=t;}}return s;},
LEFT:A=>side(A,true),RIGHT:A=>side(A,false),
LEN:A=>{if(!na(A,1,1))return eV;const t=S(EV(A[0]));return isE(t)?t:t.length;},
DATE:A=>{if(!na(A,3,3))return eV;const p=A.map(wn),e=p.find(isE);if(e)return e;
if(p[0]<1900||p[0]>9999)return eU;const s=(Date.UTC(p[0],p[1]-1,p[2])-E0)/864e5;
return s<61||s>2958465?eU:s;},
YEAR:A=>part(A,0),MONTH:A=>part(A,1),DAY:A=>part(A,2)};
function EV(n){switch(n[0]){
case 0:return n[1];case 1:return V(n[1],n[2]);case 2:return eV;
case 3:return n[1]==='TRUE'?true:n[1]==='FALSE'?false:eM;
case 4:{const v=EV(n[2]);if(n[1]==='+')return v;const x=N(v);return isE(x)?x:-x;}
case 5:{const x=N(EV(n[1]));return isE(x)?x:x/100;}
case 7:return n[1]in FN?FN[n[1]](n[2]):eM;
case 6:return BN(n[1],EV(n[2]),EV(n[3]));}}
function BN(op,a,b){
if(op==='&'){const s=S(a);if(isE(s))return s;const t=S(b);return isE(t)?t:s+t;}
if('=<>'.includes(op[0])){
if(isE(a))return a;if(isE(b))return b;const o=O(a,b);
return{'=':o===0,'<>':o!==0,'<':o<0,'>':o>0,'<=':o<=0,'>=':o>=0}[op];}
const x=N(a);if(isE(x))return x;const y=N(b);if(isE(y))return y;
if(op==='/')return y===0?eD:fin(x/y);
if(op==='^'){if(x===0&&y===0)return eU;if(x===0&&y<0)return eD;
const p=x**y;return p!==p?eU:fin(p);}
return fin(op==='+'?x+y:op==='-'?x-y:x*y);}
let out='';
for(const cell of fs){const v=V(cell.c,cell.r);
out+=cell.ref+'\t'+(isE(v)?v.e:typeof v==='boolean'?S(v):typeof v==='string'?JSON.stringify(v):v+'')+'\n';}
return out;}
const{MAKEFUN_INPUT_DIR:I='/input',MAKEFUN_OUTPUT_DIR:O='/output'}=process.env;
for(const id of F.readdirSync(I)){F.mkdirSync(O+'/'+id,{recursive:true});
F.writeFileSync(O+'/'+id+'/values.txt',sheet(F.readFileSync(I+'/'+id+'/workbook.txt','utf8')));}