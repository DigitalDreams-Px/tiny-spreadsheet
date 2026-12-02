import fs from'fs';
const I='/input',O='/output',EC=['#DIV/0!','#VALUE!','#REF!','#NAME?','#N/A','#NUM!','#CIRC!'],EP=Date.UTC(1899,11,30);
let m,u;
const Z=i=>({e:EC[i]}),E=v=>v!=null&&typeof v=='object'&&typeof v.e=='string',NR=/^\s*([+-]?(?:\d+(?:\.\d*)?|\.\d+)(?:[eE][+-]?\d+)?)\s*(%?)\s*$/,N=v=>typeof v=='number'?v:v===null?0:E(v)?v:typeof v=='boolean'?+v:(m=NR.exec(v))?+m[1]/(m[2]?100:1):Z(1),T=v=>typeof v=='string'?v:v===null?'':E(v)?v:typeof v=='boolean'?v?'TRUE':'FALSE':''+(+v.toPrecision(15)),B=v=>typeof v=='boolean'?v:E(v)?v:v===null?false:typeof v=='number'?v!==0:(u=v.toUpperCase())=='TRUE'?true:u=='FALSE'?false:Z(1),K=v=>typeof v=='number'?0:typeof v=='string'?1:2,Q=(a,b)=>{const x=a===null?K(b):K(a),y=b===null?K(a):K(b);if(x!=y)return x<y?-1:1;if(a===null)a=x?x==1?'':false:0;if(b===null)b=y?y==1?'':false:0;if(x==1)a=a.toLowerCase(),b=b.toLowerCase();return a<b?-1:a>b?1:0;},G=x=>isFinite(x)?x:Z(5);
const TR=/\s*(?:(\d+(?:\.\d+)?)|("(?:[^"]|"")*")|(\$?[A-Z]\$?\d+(?::\$?[A-Z]\$?\d+)?)(?![A-Za-z0-9_.(])|([A-Za-z_][A-Za-z0-9_.]*)|(<>|<=|>=|[-+*/^&=<>%(),]))/y;
const rc=s=>[s.charCodeAt(0)-64,+s.slice(1)];
function tok(s){const t=[];let i=0;for(;i<s.length;){if(!s.slice(i).trim())break;TR.lastIndex=i;if(!(m=TR.exec(s)))throw 0;i=TR.lastIndex;t.push(m[1]?['n',+m[1]]:m[2]?['s',m[2].slice(1,-1).replaceAll('""','"')]:m[3]?['r',m[3].replaceAll('$','')]:m[4]?['w',m[4].toUpperCase()]:['o',m[5]]);}return t;}
function parse(src){const ts=tok(src);let i=0;
const isO=v=>ts[i]&&ts[i][0]=='o'&&ts[i][1]==v;
const bin=(nx,ops)=>()=>{let a=nx(),o;while((o=ts[i])&&o[0]=='o'&&ops.includes(o[1])){i++;a=['b',o[1],a,nx()];}return a;};
const prm=()=>{const t=ts[i++];if(!t)throw 0;
if(t[0]=='n'||t[0]=='s')return['l',t[1]];
if(t[0]=='r'){const p=t[1].split(':'),A=rc(p[0]);if(p.length<2)return['r',A[0],A[1]];const q=rc(p[1]);return['g',Math.min(A[0],q[0]),Math.min(A[1],q[1]),Math.max(A[0],q[0]),Math.max(A[1],q[1])];}
if(t[0]=='w'){if(isO('(')){i++;const a=[];while(!isO(')')){a.push(cmp());if(isO(','))i++;}i++;return['f',t[1],a];}if(t[1]=='TRUE'||t[1]=='FALSE')return['l',t[1]=='TRUE'];return['n',t[1]];}
if(t[1]=='('){const e=cmp();i++;return e;}
throw 0;};
const un=()=>{let a=isO('-')||isO('+')?['u',ts[i++][1],un()]:prm();while(isO('%')){i++;a=['p',a];}return a;};
const pw=bin(un,'^'),pd=bin(pw,'*/'),sm=bin(pd,'+-'),cc=bin(sm,'&'),cmp=bin(cc,'=<>'+'<=>=');
const t=cmp();if(i<ts.length)throw 0;return t;}
function run(text){
const at={},fc=[];
for(const ln of text.split('\n')){if(!ln)continue;const p=ln.split('\t'),r=p[0],ct=p[1],f=ct[0]=='=',cl={ref:r,c:r.charCodeAt(0)-64,r:+r.slice(1),f,ast:f?parse(ct.slice(1)):0,v:f?undefined:ct[0]=="'"?ct.slice(1):ct=='TRUE'?true:ct=='FALSE'?false:/^-?\d+(\.\d+)?$/.test(ct)?+ct:ct};at[cl.r*32+cl.c]=cl;if(f)fc.push(cl);}
function dep(n,s){const k=n[0];if(k=='r'){const y=at[n[2]*32+n[1]];if(y&&y.f)s.add(y);}else if(k=='g'){for(const y of fc)if(y.c>=n[1]&&y.c<=n[3]&&y.r>=n[2]&&y.r<=n[4])s.add(y);}else if(k=='b'){dep(n[2],s);dep(n[3],s);}else if(k=='u'||k=='p')dep(n[k=='u'?2:1],s);else if(k=='f')for(const x of n[2])dep(x,s);}
const circ=new Set();
for(const x of fc){const s=new Set();dep(x.ast,s);x.dp=s;}
for(const x of fc){const q=[...x.dp],seen=new Set([x]);let h=0;while(q.length){const y=q.pop();if(y===x){h=1;break;}if(!seen.has(y)){seen.add(y);q.push(...y.dp);}}if(h)circ.add(x);}
function V(c,r){const x=at[r*32+c];if(!x)return null;if(x.f){if(circ.has(x))return Z(6);x.v??=Y(x.ast)??0;}return x.v;}
const R=n=>n[0]=='g'?n:n[0]=='r'?['g',n[1],n[2],n[1],n[2]]:null,W=v=>E(v)?v:Math.trunc(v),WN=g=>W(N(Y(g))),sm2=(a,d)=>{const x=M(a);if(E(x))return x;const s=x.reduce((p,c)=>p+c,0);return d?x.length?G(s/x.length):Z(0):G(s);},mm=(a,f)=>{const x=M(a);if(E(x))return x;return x.reduce((p,c)=>f(c,p)?c:p,x.length?x[0]:0);},AR={IF:23,VLOOKUP:34,INDEX:23,MATCH:23,LEFT:12,RIGHT:12,LEN:11,DATE:33,YEAR:11,MONTH:11,DAY:11},FN={
SUM:a=>sm2(a,0),
AVERAGE:a=>sm2(a,1),
MIN:a=>mm(a,(v,m)=>v<m),
MAX:a=>mm(a,(v,m)=>v>m),
COUNT:a=>{let n=0;for(const g of a){const q=R(g),vs=q?S(q):0;for(const v of vs||[Y(g)])n+=typeof v=='number'?1:!vs&&v!==null&&!E(N(v))?1:0;}return n;},
IF:a=>{const c=B(Y(a[0]));if(E(c))return c;return c?Y(a[1]):a.length==3?Y(a[2]):false;},
VLOOKUP:a=>{const v=Y(a[0]);if(E(v))return v;if(v===null)return Z(4);const q=R(a[1]);if(!q)return Z(1);const col=WN(a[2]);if(E(col))return col;const ap=a.length==4?B(Y(a[3])):true;if(E(ap))return ap;if(col<1)return Z(1);if(col>q[3]-q[1]+1)return Z(2);const k=L(v,S(['g',q[1],q[2],q[1],q[4]]),ap?1:0);if(k<0)return Z(4);return V(q[1]+col-1,q[2]+k);},
INDEX:a=>{const q=R(a[0]);if(!q)return Z(1);let row=WN(a[1]);if(E(row))return row;let col=1;if(a.length==3){col=WN(a[2]);if(E(col))return col;}else if(q[2]==q[4]&&q[3]>q[1]){col=row;row=1;}if(row<1||col<1)return Z(1);if(row>q[4]-q[2]+1||col>q[3]-q[1]+1)return Z(2);return V(q[1]+col-1,q[2]+row-1);},
MATCH:a=>{const v=Y(a[0]);if(E(v))return v;if(v===null)return Z(4);const q=R(a[1]);if(!q)return Z(1);let t=1;if(a.length==3){t=WN(a[2]);if(E(t))return t;t=Math.sign(t);}if(q[2]!=q[4]&&q[1]!=q[3])return Z(4);const k=L(v,S(q),t);return k<0?Z(4):k+1;},
CONCAT:a=>{let s='';for(const g of a){const q=R(g),vs=q?S(q):0;for(const v of vs||[Y(g)]){const t=T(v);if(E(t))return t;s+=t;}}return s;},
LEFT:a=>side(a,1),RIGHT:a=>side(a,0),
LEN:a=>{const t=T(Y(a[0]));return E(t)?t:t.length;},
DATE:a=>{const p=a.map(WN);for(const x of p)if(E(x))return x;if(p[0]<1900||p[0]>9999)return Z(5);const s=(Date.UTC(p[0],p[1]-1,p[2])-EP)/864e5;return s>=61&&s<=2958465?s:Z(5);},
YEAR:a=>part(a,0),MONTH:a=>part(a,1),DAY:a=>part(a,2)},fmt=w=>E(w)?w.e:typeof w=='boolean'?(w?'TRUE':'FALSE'):typeof w=='string'?JSON.stringify(w):''+w;
function S(q){const o=[];for(let r=q[2];r<=q[4];r++)for(let c=q[1];c<=q[3];c++)o.push(V(c,r));return o;}
function M(a){const o=[];for(const g of a){const q=R(g),vs=q?S(q):0;for(const v of vs||[Y(g)]){const w=vs?v:N(v);if(E(w))return w;if(typeof w=='number')o.push(w);}}return o;}
function L(v,l,t){let f=-1;for(let k=0;k<l.length;k++){const x=l[k];if(x===null||E(x)||K(x)!=K(v))continue;const o=Q(x,v);if(t==0&&o==0)return k;if(t!=0){if(t==1?o<=0:o>=0)f=k;else break;}}return f;}
function side(a,l){const t=T(Y(a[0]));if(E(t))return t;const n=a.length==2?WN(a[1]):1;if(E(n))return n;if(n<0)return Z(1);return l?t.slice(0,n):t.slice(t.length-n);}
function part(a,k){let n=N(Y(a[0]));if(E(n))return n;n=W(n);if(n<61||n>2958465)return Z(5);const d=new Date(EP+n*864e5);return[d.getUTCFullYear(),d.getUTCMonth()+1,d.getUTCDate()][k];}
function Y(n){const k=n[0];if(k=='l')return n[1];if(k=='r')return V(n[1],n[2]);if(k=='g')return Z(1);if(k=='n')return Z(3);if(k=='u'){const v=Y(n[2]),x=N(v);return n[1]=='+'?v:E(x)?x:x==0?0:-x;}if(k=='p'){const x=N(Y(n[1]));return E(x)?x:x/100;}if(k=='f'){const f=FN[n[1]],r=AR[n[1]];if(r&&(n[2].length<(r/10|0)||n[2].length>r%10))return Z(1);return f&&Object.hasOwn(FN,n[1])?f(n[2]):Z(3);}
const op=n[1],a=Y(n[2]),b=Y(n[3]);
if(op=='&'){const s=T(a),t=E(s)?0:T(b);return E(s)?s:E(t)?t:s+t;}
if(op[0]=='='||op[0]=='<'||op[0]=='>'){if(E(a))return a;if(E(b))return b;const o=Q(a,b);return{'=':o==0,'<>':o!=0,'<':o<0,'>':o>0,'<=':o<=0,'>=':o>=0}[op];}
const x=N(a);if(E(x))return x;const y=N(b);if(E(y))return y;
if(op=='/')return y==0?Z(0):G(x/y);if(op!='^')return G(op=='+'?x+y:op=='-'?x-y:x*y);if(x==0&&y==0)return Z(5);if(x==0&&y<0)return Z(0);const p=x**y;return p!=p?Z(5):G(p);}
return fc.map(x=>x.ref+'\t'+fmt(V(x.c,x.r))+'\n').join('');
}
for(const id of fs.readdirSync(I)){fs.mkdirSync(O+'/'+id,{recursive:true});fs.writeFileSync(O+'/'+id+'/values.txt',run(fs.readFileSync(I+'/'+id+'/workbook.txt','utf8')));}
