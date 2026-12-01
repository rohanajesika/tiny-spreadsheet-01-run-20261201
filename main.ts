import*as $ from'node:fs'
const E=i=>({e:EC[i]}),EC=['#VALUE!','#DIV/0!','#REF!','#NAME?','#N/A','#NUM!','#CIRC!'],I=v=>v&&v.e,fl=Math.floor,
TOK=/\s*(?:(\d+(?:\.\d+)?)|("(?:[^"]|"")*")|(\$?[A-Z]\$?[1-9]\d{0,2}(?::\$?[A-Z]\$?[1-9]\d{0,2})?)(?![\w.(])|([A-Za-z_][\w.]*)|(<>|<=|>=|[-+*/^&=<>%(),]))/y,
at=s=>[s.charCodeAt(0)-64,+s.slice(1)],
NT=/^\s*([+-]?(?:\d+(?:\.\d*)?|\.\d+)(?:[eE][+-]?\d+)?)\s*(%?)\s*$/,
days=(y,m,d)=>{y-=m<=2?1:0;const e=fl(y/400),o=y-e*400;return e*146097+o*365+fl(o/4)-fl(o/100)+fl((153*(m+(m>2?-3:9))+2)/5)+d-1-719468},
civil=z=>{z+=719468;const e=fl(z/146097),d=z-e*146097,o=fl((d-fl(d/1460)+fl(d/36524)-fl(d/146096))/365),y=d-(365*o+fl(o/4)-fl(o/100)),p=fl((5*y+2)/153),m=p+(p<10?3:-9);return[o+e*400+(m<=2?1:0),m,y-fl((153*p+2)/5)+1]},
EP=-25569
const parse=s=>{
const t=[]
let m,i=0
TOK.lastIndex=0
while(TOK.lastIndex<s.length&&(m=TOK.exec(s)))t.push(m)
const o=v=>t[i]&&t[i][5]==v
const L=[['^'],['*','/'],['+','-'],['&'],['=','<>','<','>','<=','>=']]
const ex=d=>{let a=d?ex(d-1):pc(),r=()=>d?ex(d-1):pc();while(t[i]&&L[d].includes(t[i][5]))a=['b',t[i++][5],a,r()];return a}
const pr=()=>{
const x=t[i++]
if(!x)return['l',E(0)]
if(x[1])return['l',+x[1]]
if(x[2])return['l',x[2].slice(1,-1).replaceAll('""','"')]
if(x[3]){const[p,q=p]=x[3].replaceAll('$','').split(':').map(at);return['g',[Math.min(p[0],q[0]),Math.min(p[1],q[1]),Math.max(p[0],q[0]),Math.max(p[1],q[1])],p===q]}
if(x[4]){const w=x[4].toUpperCase();if(!o('('))return w=='TRUE'?['l',true]:w=='FALSE'?['l',false]:['l',E(3)];const a=[];for(i++;!o(')');o(',')&&i++)a.push(ex(4));i++;return['f',w,a]}
const e=ex(4)
i++
return e
}
const un=()=>o('-')||o('+')?['n',t[i++][5],un()]:pr()
const pc=()=>{let a=un();for(;o('%');i++)a=['p',a];return a}
return ex(4)
}
const wb=s=>{
const M=new Map,R=[]
for(const l of s.split('\n')){
if(!l)continue
const[p,c]=l.split('\t'),[a,b]=at(p),x={c:a,r:b,ref:p}
if(c[0]=='='){x.ast=parse(c.slice(1));R.push(x)}
else x.v=c[0]=="'"?c.slice(1):c=='TRUE'||c=='FALSE'?c=='TRUE':/^-?\d+(\.\d+)?$/.test(c)?+c:c
M.set(b*32+a,x)
}
const H=[...M.values()].filter(x=>x.ast),
nm=(n,u)=>{const k=n[0];if(k=='g'){const q=n[1];for(const g of H)if(g.c>=q[0]&&g.c<=q[2]&&g.r>=q[1]&&g.r<=q[3])u.dp.push(g)}else if(k=='b'){nm(n[2],u);nm(n[3],u)}else if(k=='n')nm(n[2],u);else if(k=='p')nm(n[1],u);else if(k=='f')for(const a of n[2])nm(a,u)},
CC=new Set,
V=(c,r)=>{const x=M.get(r*32+c);if(!x)return null;if(!x.ast)return x.v;if(CC.has(x))return E(6);if(x.v===void 0)x.v=ev(x.ast)??0;return x.v},
N=v=>{if(v===+v)return v;if(v===null)return 0;if(I(v))return v;if(v===!!v)return v?1:0;const m=NT.exec(v);return m?m[2]?+m[1]/100:+m[1]:E(0)},
T=v=>{if(v===v+'')return v;if(v===null)return'';if(I(v))return v;if(v===!!v)return v?'TRUE':'FALSE';return String(Number(v.toPrecision(15)))},
B=v=>{if(v===!!v)return v;if(I(v))return v;if(v===null)return false;if(v===+v)return v!==0;const u=v.toUpperCase();return u=='TRUE'?true:u=='FALSE'?false:E(0)},
K=v=>v===+v?0:v===v+''?1:2,
z=v=>v===+v?0:v===v+''?'':false,
O=(a,b)=>{if(a===null||b===null){if(a===null&&b===null)return 0;if(a===null)a=z(b);else b=z(a)}const x=K(a),y=K(b);if(x!==y)return x<y?-1:1;if(x==1){a=a.toLowerCase();b=b.toLowerCase()}return a<b?-1:a>b?1:0},
Z=x=>isFinite(x)?x:E(5),
W=v=>I(v)?v:Math.trunc(v),
h=a=>W(N(ev(a))),
G=n=>n[0]=='g'?n[1]:null,
C=q=>{const o=[];for(let r=q[1];r<=q[3];r++)for(let c=q[0];c<=q[2];c++)o.push(V(c,r));return o},
A=a=>{const o=[];for(const n of a){const q=G(n);if(q){for(const v of C(q)){if(I(v))return v;if(v===+v)o.push(v)}}else{const v=N(ev(n));if(I(v))return v;o.push(v)}}return o},
Q=(a,b)=>a!==null&&b!==null&&!I(a)&&!I(b)&&K(a)===K(b),
L=(v,l,t)=>{let f=-1;for(let k=0;k<l.length;k++){const x=l[k];if(!Q(x,v))continue;const o=O(x,v);if(t===0){if(o===0)return k}else if(t===1?o<=0:o>=0)f=k;else break}return f},
Y=(a,l)=>{if(a.length<1||a.length>2)return E(0);const t=T(ev(a[0]));if(I(t))return t;const n=a.length==2?h(a[1]):1;if(I(n))return n;if(n<0)return E(0);return l?t.slice(0,n):t.slice(-n||1e9)},
P=(a,k)=>{if(a.length!==1)return E(0);let n=N(ev(a[0]));if(I(n))return n;if((n=fl(n))<61||n>2958465)return E(5);return civil(n+EP)[k]},
X=(a,g)=>{const x=A(a);if(I(x))return x;let m=x.length?x[0]:0;for(const y of x)if(g?y>m:y<m)m=y;return m},
J={
SUM:a=>{const x=A(a);return I(x)?x:Z(x.reduce((s,y)=>s+y,0))},
AVERAGE:a=>{const x=A(a);if(I(x))return x;if(!x.length)return E(1);return Z(x.reduce((s,y)=>s+y,0)/x.length)},
MIN:a=>X(a,0),
MAX:a=>X(a,1),
COUNT:a=>{let n=0;for(const x of a){const q=G(x);if(q){for(const v of C(q))if(v===+v)n++}else{const v=ev(x);if(v===+v)n++;else if(v===!!v)n++;else if(v===v+''&&!I(N(v)))n++}}return n},
IF:a=>{if(a.length<2||a.length>3)return E(0);const c=B(ev(a[0]));if(I(c))return c;return c?ev(a[1]):a.length==3?ev(a[2]):false},
VLOOKUP:a=>{if(a.length<3||a.length>4)return E(0);const v=ev(a[0]);if(I(v))return v;if(v===null)return E(4);const q=G(a[1]);if(!q)return E(0);const c=h(a[2]);if(I(c))return c;const p=a.length==4?B(ev(a[3])):true;if(I(p))return p;if(c<1)return E(0);if(c>q[2]-q[0]+1)return E(2);const k=L(v,C([q[0],q[1],q[0],q[3]]),p?1:0);if(k<0)return E(4);return V(q[0]+c-1,q[1]+k)},
INDEX:a=>{if(a.length<2||a.length>3)return E(0);const q=G(a[0]);if(!q)return E(0);let r=h(a[1]),c=1;if(I(r))return r;if(a.length==3){c=h(a[2]);if(I(c))return c}else if(q[1]==q[3]&&q[2]>q[0]){c=r;r=1}if(r<1||c<1)return E(0);if(r>q[3]-q[1]+1||c>q[2]-q[0]+1)return E(2);return V(q[0]+c-1,q[1]+r-1)},
MATCH:a=>{if(a.length<2||a.length>3)return E(0);const v=ev(a[0]);if(I(v))return v;if(v===null)return E(4);const q=G(a[1]);if(!q)return E(0);let t=1;if(a.length==3){t=h(a[2]);if(I(t))return t;t=Math.sign(t)}if(q[1]!=q[3]&&q[0]!=q[2])return E(4);const k=L(v,C(q),t);return k<0?E(4):k+1},
CONCAT:a=>{let s='';for(const x of a){const q=G(x),w=q?C(q):[ev(x)];for(const v of w){const t=T(v);if(I(t))return t;s+=t}}return s},
LEFT:a=>Y(a,1),
RIGHT:a=>Y(a,0),
LEN:a=>{if(a.length!==1)return E(0);const t=T(ev(a[0]));return I(t)?t:t.length},
DATE:a=>{if(a.length!==3)return E(0);const p=a.map(h);for(const n of p)if(I(n))return n;const[y,m,d]=p;if(y<1900||y>9999)return E(5);const o=y*12+m-1,g=fl(o/12),s=days(g,o-g*12+1,1)+d-1-EP;return s<61||s>2958465?E(5):s},
YEAR:a=>P(a,0),
MONTH:a=>P(a,1),
DAY:a=>P(a,2),
},
D=(o,a,b)=>{
if(o=='&'){const s=T(a);if(I(s))return s;const t=T(b);return I(t)?t:s+t}
if('<>='.includes(o[0])){if(I(a))return a;if(I(b))return b;const x=O(a,b);return o=='='?x==0:o=='<>'?x!=0:o=='<'?x<0:o=='>'?x>0:o=='<='?x<=0:x>=0}
const x=N(a);if(I(x))return x;const y=N(b);if(I(y))return y
if(o=='/')return y==0?E(1):Z(x/y)
if(o!='^')return Z(o=='+'?x+y:o=='-'?x-y:x*y)
if(x==0&&y==0)return E(5)
if(x==0&&y<0)return E(1)
const p=x**y
return isNaN(p)?E(5):Z(p)
},
ev=n=>{
const[k,a,b,c]=n
if(k=='l')return a
if(k=='g')return b?V(a[0],a[1]):E(0)
if(k=='n'){if(a=='+')return ev(b);const x=N(ev(b));return I(x)?x:-x||0}
if(k=='p'){const x=N(ev(a));return I(x)?x:x/100}
if(k=='f'){const f=J[a];return f?f(b):E(3)}
return D(a,ev(b),ev(c))
},
fmt=v=>I(v)?v.e:v===v+''?'"'+v+'"':v===!!v?(v?'TRUE':'FALSE'):String(v)
for(const u of H){u.dp=[];nm(u.ast,u)}
for(const f of H){const w=new Set([f]),v=[...f.dp];while(v.length){const x=v.pop();if(x===f){CC.add(f);break}if(w.has(x))continue;w.add(x);v.push(...x.dp)}}
return R.map(x=>x.ref+'\t'+fmt(V(x.c,x.r))+'\n').join('')
}
const{MAKEFUN_INPUT_DIR:A='/input',MAKEFUN_OUTPUT_DIR:B='/output'}=process.env
for(const id of $.readdirSync(A).sort()){$.mkdirSync(B+'/'+id,{recursive:true});$.writeFileSync(B+'/'+id+'/values.txt',wb($.readFileSync(A+'/'+id+'/workbook.txt','utf8')))}
