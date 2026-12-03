import fs from "node:fs";
const E=(c)=>({e:c}),TR=Math.trunc,isE=(v)=>v!==null&&typeof v==="object",Z=Date.UTC(1899,11,30);
const EV=E("#VALUE!"),EN=E("#N/A"),EU=E("#NUM!"),ED=E("#DIV/0!"),EM=E("#NAME?"),ER=E("#REF!"),EC=E("#CIRC!");
const iN=(v)=>typeof v==="number",iS=(v)=>typeof v==="string",iB=(v)=>typeof v==="boolean";
function tn(x){
if(iN(x)||isE(x))return x;
if(iB(x))return x?1:0;
if(x===null)return 0;
const m=/^([+-]?(?:\d+(?:\.\d*)?|\.\d+)(?:[eE][+-]?\d+)?)(%?)$/.exec(x.trim());
if(!m)return EV;
let n=parseFloat(m[1]);if(m[2])n/=100;return n;
}
function ts(x){
if(iS(x)||isE(x))return x;
if(x===null)return "";
if(iB(x))return x?"TRUE":"FALSE";
return String(Number(x.toPrecision(15)));
}
function tb(x){
if(iB(x)||isE(x))return x;
if(x===null)return false;
if(iN(x))return x!==0;
const s=x.toLowerCase();
return s==="true"?true:s==="false"?false:EV;
}
function cp(a,b){
const z=(v,o)=>v===null?(iN(o)?0:iS(o)?"":false):v;
const x=z(a,b),y=z(b,a);
const r=(v)=>"nsb".indexOf((typeof v)[0]);
if(r(x)!==r(y))return r(x)<r(y)?-1:1;
if(iN(x))return x<y?-1:x>y?1:0;
if(iS(x)){const p=x.toLowerCase(),q=y.toLowerCase();return p<q?-1:p>q?1:0;}
return x===y?0:x?1:-1;
}
function rp(ref){const m=/^([A-Z])(\d+)$/.exec(ref);return[m[1].charCodeAt(0)-64,+m[2]];}
function rr(a,b){
const[c1,r1]=rp(a),[c2,r2]=rp(b),out=[];
for(let r=Math.min(r1,r2);r<=Math.max(r1,r2);r++)
for(let c=Math.min(c1,c2);c<=Math.max(c1,c2);c++)out.push(String.fromCharCode(64+c)+r);
return out;
}
let T,P;
const PREC={"=":1,"<>":1,"<":1,">":1,"<=":1,">=":1,"&":2,"+":3,"-":3,"*":4,"/":4,"^":5};
function nr(t){const m=/^\$?([A-Za-z])\$?(\d+)$/.exec(t);return m?m[1].toUpperCase()+(+m[2]):null;}
function ef(f){
const oT=T,oP=P;
T=f.match(/\d+(?:\.\d+)?|"(?:[^"]|"")*"|\$?[A-Za-z]\$?\d+|[A-Za-z]+|<>|<=|>=|\S/g)||[];P=0;
const v=expr(0);
T=oT;P=oP;return v;
}
function expr(min){
let l=un();
for(;;){const o=T[P],pr=PREC[o];if(pr===undefined||pr<min)return l;P++;l=bin(o,l,expr(pr+1));}
}
function bin(op,a,b){
if(isE(a))return a;
if(isE(b))return b;
if(op==="&")return ts(a)+ts(b);
if(!"+-*/^".includes(op)){const c=cp(a,b);
return{"=":c===0,"<>":c!==0,"<":c<0,">":c>0,"<=":c<=0,">=":c>=0}[op];}
const x=tn(a);if(isE(x))return x;
const y=tn(b);if(isE(y))return y;
let r;
if(op==="+")r=x+y;
else if(op==="-")r=x-y;
else if(op==="*")r=x*y;
else if(op==="/"){if(y===0)return ED;r=x/y;}
else{if(x===0&&y===0)return EU;if(x===0&&y<0)return ED;r=Math.pow(x,y);}
return isFinite(r)?r:EU;
}
function un(){
const t=T[P];
if(t==="-"){P++;const n=tn(un());return isE(n)?n:-n;}
if(t==="+"){P++;return un();}
let x=prim();
while(T[P]==="%"){P++;const n=tn(x);x=isE(n)?n:n/100;}
return x;
}
function prim(){
const t=T[P++];
if(t==="("){const e=expr(0);P++;return e;}
if(t[0]==='"')return t.slice(1,-1).replace(/""/g,'"');
if(/^\d/.test(t))return parseFloat(t);
const a=nr(t);
if(a!==null)return T[P]===":"?(P+=2,EV):get(a);
if(T[P]==="("){
P++;const spans=[];
if(T[P]!==")"){for(;;){const s=P;let d=0;
for(;;){const tk=T[P];if(tk==="(")d++;else if(tk===")"){if(d===0)break;d--;}else if(tk===","&&d===0)break;P++;}
spans.push([s,P]);if(T[P]===","){P++;continue;}break;}}
P++;const e2=P;const v=fc(t.toUpperCase(),spans);P=e2;return v;
}
return /^true$/i.test(t)?true:/^false$/i.test(t)?false:EM;
}
function es(span){P=span[0];return expr(0);}
function sr(span){
const d=span[1]-span[0];
if(d===1){const a=nr(T[span[0]]);return a===null?null:{refs:[a],rows:1,cols:1};}
if(d===3&&T[span[0]+1]===":"){
const a=nr(T[span[0]]),b=nr(T[span[0]+2]);
if(a===null||b===null)return null;
const[c1,r1]=rp(a),[c2,r2]=rp(b);
return{refs:rr(a,b),rows:Math.abs(r2-r1)+1,cols:Math.abs(c2-c1)+1};
}
return null;
}
function lk(val,cells,type){
let f=-1;
for(let i=0;i<cells.length;i++){
const c=cells[i];
if(c===null||isE(c)||typeof c!==typeof val)continue;
const d=cp(c,val);
if(type===0){if(d===0)return i;}
else if(type===1){if(d>0)break;f=i;}
else{if(d<0)break;f=i;}
}
return f;
}
function fc(name,A){
const L=A.length;
if(name==="IF"){
if(L<2||L>3)return EV;
const c=tb(es(A[0]));
if(isE(c))return c;
if(c)return es(A[1]);
return L===3?es(A[2]):false;
}
if(["SUM","AVERAGE","MIN","MAX","COUNT","CONCAT"].includes(name)){
const nums=[];let text="";
for(const sp of A){
const R=sr(sp);
const vs=R?R.refs.map((r)=>get(r)):[es(sp)];
for(const v of vs){
if(name==="COUNT"){if(iN(v)||(!R&&(iB(v)||(iS(v)&&!isE(tn(v))))))nums.push(1);continue;}
if(isE(v))return v;
if(name==="CONCAT")text+=ts(v);
else if(R){if(iN(v))nums.push(v);}
else{const n=tn(v);if(isE(n))return n;nums.push(n);}
}
}
if(name==="CONCAT")return text;
if(name==="COUNT")return nums.length;
if(name==="MIN")return nums.length?Math.min(...nums):0;
if(name==="MAX")return nums.length?Math.max(...nums):0;
let sum=0;for(const n of nums)sum+=n;
if(!isFinite(sum))return EU;
if(name==="SUM")return sum;
return nums.length?sum/nums.length:ED;
}
if(name==="VLOOKUP"||name==="MATCH"||name==="INDEX")return look(name,A);
if(name==="LEFT"||name==="RIGHT"){
if(L<1||L>2)return EV;
const t=ts(es(A[0]));
if(isE(t))return t;
let n=1;
if(L===2){const c=tn(es(A[1]));if(isE(c))return c;n=TR(c);}
if(n<0)return EV;
return name==="LEFT"?t.slice(0,n):t.slice(Math.max(0,t.length-n));
}
if(name==="LEN"){
if(L!==1)return EV;
const t=ts(es(A[0]));
return isE(t)?t:t.length;
}
if(name==="DATE"||name==="YEAR"||name==="MONTH"||name==="DAY"){
if(name==="DATE"){
if(L!==3)return EV;
const p=[];
for(const sp of A){const n=tn(es(sp));if(isE(n))return n;p.push(TR(n));}
if(p[0]<1900||p[0]>9999)return EU;
const s=Math.round((Date.UTC(p[0],p[1]-1,p[2])-Z)/864e5);
return s<61||s>2958465?EU:s;
}
if(L!==1)return EV;
const n=tn(es(A[0]));
if(isE(n))return n;
const s=Math.floor(n);
if(s<61||s>2958465)return EU;
const d=new Date(Z+s*864e5);
return name==="YEAR"?d.getUTCFullYear():name==="MONTH"?d.getUTCMonth()+1:d.getUTCDate();
}
return EM;
}
function look(name,A){
const L=A.length;
if(name==="INDEX"){
if(L<2||L>3)return EV;
const R=sr(A[0]);
if(!R)return EV;
const idx=[];
for(let j=1;j<L;j++){const n=tn(es(A[j]));if(isE(n))return n;idx.push(TR(n));}
let row,col;
if(L===2){if(R.rows===1&&R.cols>1){row=1;col=idx[0];}else{row=idx[0];col=1;}}
else{row=idx[0];col=idx[1];}
if(row<1||col<1)return EV;
if(row>R.rows||col>R.cols)return ER;
return get(R.refs[(row-1)*R.cols+(col-1)]);
}
if(L<(name==="VLOOKUP"?3:2)||L>4)return EV;
const val=es(A[0]);
if(isE(val))return val;
if(val===null)return EN;
const R=sr(A[1]);
if(!R)return EV;
if(name==="MATCH"){
let type=1;
if(L===3){const n=tn(es(A[2]));if(isE(n))return n;type=n>0?1:n<0?-1:0;}
if(R.rows>1&&R.cols>1)return EN;
const at=lk(val,R.refs.map((r)=>get(r)),type);
return at<0?EN:at+1;
}
const cn=tn(es(A[2]));
if(isE(cn))return cn;
const col=TR(cn);
let approx=true;
if(L===4){const b=tb(es(A[3]));if(isE(b))return b;approx=b;}
if(col<1)return EV;
if(col>R.cols)return ER;
const first=[];
for(let r=0;r<R.rows;r++)first.push(get(R.refs[r*R.cols]));
const at=lk(val,first,approx?1:0);
return at<0?EN:get(R.refs[at*R.cols+(col-1)]);
}
let C,M,BUSY;
function load(text){
C=new Map();M=new Map();BUSY=new Set();
for(const line of text.split("\n")){
const t=line.indexOf("\t"),ref=line.slice(0,t),c=line.slice(t+1);
const put=(v)=>C.set(ref,v);
if(c.startsWith("="))put({f:c.slice(1)});
else if(c.startsWith("'"))put({v:c.slice(1)});
else if(c==="TRUE"||c==="FALSE")put({v:c==="TRUE"});
else if(/^-?\d+(\.\d+)?$/.test(c))put({v:parseFloat(c)});
else put({v:c});
}
}
function get(ref){
if(M.has(ref))return M.get(ref);
const cell=C.get(ref);
if(!cell)return null;
if(cell.v!==undefined)return cell.v;
if(BUSY.has(ref))return EC;
BUSY.add(ref);
const v=ef(cell.f);
BUSY.delete(ref);
M.set(ref,v);return v;
}
function fmt(v){
return iN(v)?String(v):iS(v)?JSON.stringify(v):iB(v)?(v?"TRUE":"FALSE"):isE(v)?v.e:"0";
}
for(const id of fs.readdirSync("/input").sort()){
load(fs.readFileSync("/input/"+id+"/workbook.txt","utf8"));
const lines=[];
for(const[ref,cell]of C)if(cell.f!==undefined)lines.push(ref+"\t"+fmt(get(ref)));
fs.mkdirSync("/output/"+id,{recursive:true});
fs.writeFileSync("/output/"+id+"/values.txt",lines.length?lines.join("\n")+"\n":"");
}
