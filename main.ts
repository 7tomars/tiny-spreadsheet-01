import{mkdirSync,readdirSync,readFileSync,writeFileSync}from'node:fs';
const I=process.env.MAKEFUN_INPUT_DIR||'/input',O=process.env.MAKEFUN_OUTPUT_DIR||'/output';
const V='#VALUE!',D='#DIV/0!',N='#N/A',R='#REF!',U='#NUM!',H='#NAME?',C='#CIRC!';
const er=c=>({e:c}),isE=v=>v&&typeof v=='object'&&v.e!==undefined,fin=x=>Number.isFinite(x)?x:er(U);
const NT=/^\s*([+-]?\d+(?:\.\d+)?)\s*(%?)\s*$/;
const toN=v=>{if(typeof v=='number')return v;if(v===null)return 0;if(isE(v))return v;if(typeof v=='boolean')return v?1:0;const m=NT.exec(v);return m?m[2]?+m[1]/100:+m[1]:er(V)};
const nTx=n=>n===0?'0':String(+n.toPrecision(15));
const toT=v=>typeof v=='string'?v:v===null?'':isE(v)?v:typeof v=='boolean'?(v?'TRUE':'FALSE'):nTx(v);
const toB=v=>{if(typeof v=='boolean')return v;if(isE(v))return v;if(v===null)return false;if(typeof v=='number')return v!==0;return{TRUE:true,FALSE:false}[v.toUpperCase()]??er(V)};
const rk=v=>typeof v=='number'?0:typeof v=='string'?1:2;
const nz=(v,t)=>v===null?(typeof t=='number'?0:typeof t=='string'?'':false):v;
const ord=(a,b)=>{a=nz(a,b);b=nz(b,a);const x=rk(a),y=rk(b);if(x!==y)return x<y?-1:1;if(x==1){a=a.toLowerCase();b=b.toLowerCase()}return a<b?-1:a>b?1:0};
const EP=Date.UTC(1899,11,30);
const fmt=v=>isE(v)?v.e:typeof v=='boolean'?(v?'TRUE':'FALSE'):typeof v=='string'?JSON.stringify(v):String(v===0?0:v);
const constOf=s=>s[0]=="'"?s.slice(1):s=='TRUE'?true:s=='FALSE'?false:/^-?\d+(\.\d+)?$/.test(s)?+s:s;
const TR=/\s*(?:(\d+(?:\.\d+)?)|("(?:[^"]|"")*")|(\$?[A-Z]\$?[1-9]\d{0,2}(?::\$?[A-Z]\$?[1-9]\d{0,2})?)|([A-Za-z_][A-Za-z0-9_.]*)|(<>|<=|>=|[-+*/^&=<>%(),]))/y;
const cc=s=>[s.charCodeAt(0)-64,+s.slice(1)];
function tok(s){const o=[];let a=0;s=s.trimEnd();while(a<s.length){TR.lastIndex=a;const m=TR.exec(s);if(!m)throw 0;a=TR.lastIndex;const k=m[1]!==undefined?0:m[2]!==undefined?1:m[3]!==undefined?2:m[4]!==undefined?3:4;o.push(['nsrwo'[k],k==0?+m[1]:k==1?m[2].slice(1,-1).replaceAll('""','"'):k==2?m[3].replaceAll('$',''):k==3?m[4].toUpperCase():m[5]])}return o}
function parse(s){const t=tok(s);let i=0;const is=v=>t[i]&&t[i][0]=='o'&&t[i][1]==v,ex=v=>{if(!is(v))throw 0;i++};
const bn=(nx,ops)=>()=>{let a=nx();while(t[i]&&t[i][0]=='o'&&ops.includes(t[i][1])){const o=t[i++][1];a=['b',o,a,nx()]}return a};
const prim=()=>{const x=t[i++];if(!x)throw 0;if(x[0]=='n'||x[0]=='s')return['l',x[1]];if(x[0]=='r'){const p=x[1].split(':'),A=cc(p[0]);if(p.length==1)return['r',A[0],A[1]];const B=cc(p[1]);return['g',Math.min(A[0],B[0]),Math.min(A[1],B[1]),Math.max(A[0],B[0]),Math.max(A[1],B[1])]}if(x[0]=='w'){if(is('(')){i++;const a=[];while(!is(')')){a.push(cmp());if(!is(','))break;i++}ex(')');return['f',x[1],a]}if(x[1]=='TRUE'||x[1]=='FALSE')return['l',x[1]=='TRUE'];return['n',x[1]]}if(x[1]=='('){const e=cmp();ex(')');return e}throw 0};
const un=()=>{if(is('-')||is('+')){const o=t[i++][1];return['u',o,un()]}return prim()};
const pc=()=>{let a=un();while(is('%')){i++;a=['p',a]}return a};
const pw=bn(pc,'^'),pr=bn(pw,'*/'),sm=bn(pr,'+-'),ct=bn(sm,'&'),cmp=bn(ct,'=<> <= >=');
const T=cmp();if(t[i])throw 0;return T}
function run(cells){
const at=new Map();
for(const x of cells){const f=x.content.startsWith('=');at.set(x.r*32+x.c,{...x,f,a:f?parse(x.content.slice(1)):null,v:f?void 0:constOf(x.content)})}
const circ=new Set(),st=[];
const val=(c,r)=>{const x=at.get(r*32+c);if(!x)return null;if(!x.f)return x.v;if(circ.has(x))return er(C);if(x.v!==undefined)return x.v;const k=st.indexOf(x);if(k>=0){for(let j=k;j<st.length;j++)circ.add(st[j]);return er(C)}st.push(x);let v=evl(x.a);if(circ.has(x))v=er(C);st.pop();x.v=v===null?0:v;return x.v};
const rc=n=>n[0]=='g'?n:n[0]=='r'?['g',n[1],n[2],n[1],n[2]]:null;
const co=q=>{const o=[];for(let r=q[2];r<=q[4];r++)for(let c=q[1];c<=q[3];c++)o.push(val(c,r));return o};
const lk=(v,l,t)=>{let f=-1;const y=rk(v);for(let k=0;k<l.length;k++){const x=l[k];if(x===null||isE(x)||rk(x)!==y)continue;const o=ord(x,v);if(t===0){if(o===0)return k}else if(t===1?o<=0:o>=0)f=k;else break}return f};
const wh=v=>isE(v)?v:Math.trunc(v);
const nums=a=>{const o=[];for(const x of a){const q=rc(x);if(q){for(const v of co(q)){if(isE(v))return v;if(typeof v=='number')o.push(v)}}else{const v=toN(evl(x));if(isE(v))return v;o.push(v)}}return o};
const ag=(a,k)=>{const x=nums(a);if(isE(x))return x;let s=0;for(const v of x)s+=v;if(k==0)return fin(s);if(k==1)return x.length?fin(s/x.length):er(D);return x.length?(k==2?Math.min(...x):Math.max(...x)):0};
const wn=(a,i)=>wh(toN(evl(a[i])));
const sd=(a,l)=>{const t=toT(evl(a[0]));if(isE(t))return t;const n=a.length==2?wn(a,1):1;if(isE(n))return n;if(n<0)return er(V);return l?t.slice(0,n):n==0?'':t.slice(-n)};
const pt=(a,k)=>{let n=toN(evl(a[0]));if(isE(n))return n;n=Math.floor(n);if(n<61||n>2958465)return er(U);const W=new Date(EP+n*864e5);return[W.getUTCFullYear(),W.getUTCMonth()+1,W.getUTCDate()][k]};
const FN={
SUM:a=>ag(a,0),AVERAGE:a=>ag(a,1),MIN:a=>ag(a,2),MAX:a=>ag(a,3),
COUNT:a=>{let n=0;for(const x of a){const q=rc(x);if(q){for(const v of co(q))if(typeof v=='number')n++;continue}const v=evl(x);if(typeof v=='number')n++;else if(typeof v=='boolean'||(typeof v=='string'&&NT.test(v)))n++}return n},
IF:a=>{const c=toB(evl(a[0]));if(isE(c))return c;return c?evl(a[1]):a.length==3?evl(a[2]):false},
VLOOKUP:a=>{const v=evl(a[0]);if(isE(v))return v;if(v===null)return er(N);const q=rc(a[1]);if(!q)return er(V);const col=wn(a,2);if(isE(col))return col;const ap=a.length==4?toB(evl(a[3])):true;if(isE(ap))return ap;if(col<1)return er(V);if(col>q[3]-q[1]+1)return er(R);const k=lk(v,co(['g',q[1],q[2],q[1],q[4]]),ap?1:0);if(k<0)return er(N);return val(q[1]+col-1,q[2]+k)},
INDEX:a=>{const q=rc(a[0]);if(!q)return er(V);let r=wn(a,1);if(isE(r))return r;let c=1;if(a.length==3){c=wn(a,2);if(isE(c))return c}else if(q[2]==q[4]&&q[3]>q[1]){c=r;r=1}if(r<1||c<1)return er(V);if(r>q[4]-q[2]+1||c>q[3]-q[1]+1)return er(R);return val(q[1]+c-1,q[2]+r-1)},
MATCH:a=>{const v=evl(a[0]);if(isE(v))return v;if(v===null)return er(N);const q=rc(a[1]);if(!q)return er(V);let t=1;if(a.length==3){t=wn(a,2);if(isE(t))return t;t=Math.sign(t)}if(q[2]!=q[4]&&q[1]!=q[3])return er(N);const k=lk(v,co(q),t);return k<0?er(N):k+1},
CONCAT:a=>{let s='';for(const x of a){const q=rc(x);for(const v of q?co(q):[evl(x)]){const t=toT(v);if(isE(t))return t;s+=t}}return s},
LEFT:a=>sd(a,true),RIGHT:a=>sd(a,false),
LEN:a=>{const t=toT(evl(a[0]));return isE(t)?t:t.length},
DATE:a=>{const p=[wn(a,0),wn(a,1),wn(a,2)];for(const v of p)if(isE(v))return v;const[y,m,d]=p;if(y<1900||y>9999)return er(U);const mo=y*12+m-1,yy=Math.floor(mo/12),s=Math.round((Date.UTC(yy,mo-yy*12,1)+(d-1)*864e5-EP)/864e5);if(s<61||s>2958465)return er(U);return s},
YEAR:a=>pt(a,0),MONTH:a=>pt(a,1),DAY:a=>pt(a,2)};
const bn=(op,a,b)=>{if(op=='&'){const s=toT(a);if(isE(s))return s;const t=toT(b);return isE(t)?t:s+t}if('<=>'.includes(op[0])){if(isE(a))return a;if(isE(b))return b;const o=ord(a,b);return op=='='?o==0:op=='<>'?o!=0:op=='<'?o<0:op=='>'?o>0:op=='<='?o<=0:o>=0}const x=toN(a);if(isE(x))return x;const y=toN(b);if(isE(y))return y;if(op=='/')return y===0?er(D):fin(x/y);if(op!='^')return fin(op=='+'?x+y:op=='-'?x-y:x*y);if(x===0&&y===0)return er(U);if(x===0&&y<0)return er(D);const p=Math.pow(x,y);return Number.isNaN(p)?er(U):fin(p)};
const evl=n=>{switch(n[0]){case 'l':return n[1];case 'r':return val(n[1],n[2]);case 'g':return er(V);case 'n':return er(H);case 'u':{const v=evl(n[2]);if(n[1]=='+')return v;const x=toN(v);return isE(x)?x:x===0?0:-x}case 'p':{const x=toN(evl(n[1]));return isE(x)?x:x/100}case 'f':return FN[n[1]]?FN[n[1]](n[2]):er(H);case 'b':return bn(n[1],evl(n[2]),evl(n[3]))}throw 0};
return[...at.values()].filter(x=>x.f).map(x=>x.ref+'\t'+fmt(val(x.c,x.r))+'\n').join('');
}
for(const d of readdirSync(I).sort()){const txt=readFileSync(I+'/'+d+'/workbook.txt','utf8'),cells=[];for(const ln of txt.split('\n')){if(!ln)continue;const t=ln.indexOf('\t');cells.push({ref:ln.slice(0,t),c:ln.charCodeAt(0)-64,r:+ln.slice(1,t),content:ln.slice(t+1)})}mkdirSync(O+'/'+d,{recursive:true});writeFileSync(O+'/'+d+'/values.txt',run(cells))}
