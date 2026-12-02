const fs=require('fs');
const E='#DIV/0! #VALUE! #REF! #NAME? #N/A #NUM! #CIRC!'.split(' ');
const num=v=>{if(typeof v=='number')return v;if(typeof v=='boolean')return v?1:0;if(v===null)return 0;let t=v.trim(),q=t.endsWith('%');if(q)t=t.slice(0,-1);
if(!/^[+-]?(?:\d+(?:\.\d+)?|\.\d+)(?:[eE][+-]?\d+)?$/.test(t))throw 2;let x=+t;return q?x/100:x};
const txt=v=>ty(v)==1?v:v===null?'':ty(v)==2?(v?'TRUE':'FALSE'):+v.toPrecision(15)+'';
const bln=v=>{if(typeof v=='boolean')return v;if(typeof v=='number')return v!==0;if(v===null)return false;
let t=v.trim().toLowerCase();if(t=='true')return true;if(t=='false')return false;throw 2};
const pr=r=>{r=r.replaceAll('$','');return[r.charCodeAt(0)-64,+r.slice(1)]};
const CL=c=>String.fromCharCode(64+c);
const N=a=>Math.trunc(num(ev(a)));
const ty=v=>typeof v=='number'?0:typeof v=='string'?1:2;
const ER=e=>typeof e=='number'?e:2;
const D0=Date.UTC(1899,11,30);
let CE=[];
function ed2(a,b){let[c0,r0,w,h]=RA(['R',a,b]);for(let i=w*h;i--;)CE.push(CL(c0+i%w)+(r0+(i/w|0)))}
let T=[],p=0,TR=0;
function tk(f){T=(f.slice(1).match(/"(?:[^"]|"")*"|\$?[A-Za-z]\$?[1-9]\d*|[A-Za-z]+|\d+(?:\.\d+)?|<=|>=|<>|\S/g)||[]).map(t=>t[0]=='"'?t:t.toUpperCase());p=0;let n=P(0);TR=p<T.length;return n}
function P(b){
let t=T[p++],n;
if(!t)n=['R'];else if(t=='-'||t=='+')n=['o',t,['n',0],P(6)];else if(t=='('){n=P(0);p++}
else if(t[0]=='"')n=['s',t.slice(1,-1).replace(/""/g,'"')];else if(/^\d/.test(t))n=['n',+t];
else if(/^\$?[A-Z]\$?[1-9]\d*$/.test(t)){let r=t.replaceAll('$','');n=['r',r];CE.push(r);if(T[p]==':'){p++;let u=T[p++];n=['R',r,u];ed2(r,u)}}
else if(/^[A-Z]+$/.test(t)){if(T[p]=='('){p++;let a=[];while(T[p]&&T[p]!=')'){a.push(P(0));if(T[p]==',')p++}p++;n=['f',t,a]}
else n=t=='TRUE'?['b',true]:t=='FALSE'?['b',false]:['x']}
else n=['x'];
for(;;){let o=T[p];if(o=='%'){p++;n=['o','/',n,['n',100]];continue}
let q=o&&'=<>'.includes(o[0])?1:o=='&'?2:'+-'.includes(o)?3:'*/'.includes(o)?4:o=='^'?5:0;
if(!q||q<b)break;p++;n=['o',o,n,P(q+1)]}
return n}
let W={},F={},M={},G={},CY={},TF={};
function gv2(r){if(!(r in F))return W[r]??null;if(CY[r])throw 7;if(r in M)return M[r];
let v=ev(F[r]);if(TF[r])throw 2;return M[r]=v}
function cells(a){let[c0,r0,w,h]=RA(a),o=[];for(let i=0;i<w*h;i++){try{o.push(gv2(CL(c0+i%w)+(r0+(i/w|0))))}catch(e){o.push({e:ER(e)})}}return o}
function cmp(a,b){a=a===null?(ty(b)==0?0:ty(b)==1?'':false):a;b=b===null?(ty(a)==0?0:ty(a)==1?'':false):b;
let x=ty(a),y=ty(b);if(x!=y)return x-y;if(x==1){a=a.toLowerCase();b=b.toLowerCase()}
return a<b?-1:a>b?1:0}
function lk(v,L,t){let b=-1;for(let i=0;i<L.length;i++){let c=L[i];if(c===null||(c&&c.e)||ty(c)!=ty(v))continue;let k=cmp(c,v);if(!t){if(!k)return i}else{if(t==1&&k>0||t==-1&&k<0)break;if(k*t<=0)b=i}}return b}
function ev(n){switch(n[0]){
case 'n':case 's':case 'b':return n[1];case 'r':return gv2(n[1]);case 'R':case 'x':throw n[0]=='R'?2:4;
case 'o':{let o=n[1];
if(o=='&')return txt(ev(n[2]))+txt(ev(n[3]));
if('=<>'.includes(o[0])){let c=cmp(ev(n[2]),ev(n[3]));return{'=':!c,'<>':!!c,'<':c<0,'>':c>0,'<=':c<=0,'>=':c>=0}[o]}
let a=num(ev(n[2])),b=num(ev(n[3]));
if(o=='/'){if(!b)throw 1}if(o=='^'){if(!a&&!b)throw 6;if(!a&&b<0)throw 1}
let r={'+':a+b,'-':a-b,'*':a*b,'/':a/b,'^':a**b}[o];
if(isNaN(r)||!isFinite(r))throw 6;return r}
case 'f':return call(n[1],n[2])}
throw 2}
function it(A,f){for(let a of A)if('rR'.includes(a[0])){for(let v of cells(a))f(v,1)}else{let v;try{v=ev(a)}catch(e){v={e:ER(e)}}f(v,0)}}
function RA(a){if(!'rR'.includes(a[0]))throw 2;let x=pr(a[1]),y=a[0]=='r'?x:pr(a[2]);return[Math.min(x[0],y[0]),Math.min(x[1],y[1]),Math.abs(y[0]-x[0])+1,Math.abs(y[1]-x[1])+1]}
const AC=(a,n,m)=>{if(a.length<n||a.length>m)throw 2};
function call(f,A){
if(f=='IF'){AC(A,2,3);return bln(ev(A[0]))?ev(A[1]):A.length>2?ev(A[2]):false}
if(f=='COUNT'){let c=0;if(!A.length)throw 2;
it(A,(v,r)=>{if(ty(v)==0)c++;else if(!r){if(typeof v=='boolean')c++;else if(ty(v)==1)try{num(v);c++}catch(e){}}});
return c}
if(f=='CONCAT'){let s='';if(!A.length)throw 2;
it(A,(v,r)=>{if(v&&v.e)throw v.e;s+=txt(v)});
return s}
if(f=='SUM'||f=='AVERAGE'||f=='MIN'||f=='MAX'){let s=0,c=0,mn=1/0,mx=-1/0;if(!A.length)throw 2;
it(A,(v,r)=>{if(v&&v.e)throw v.e;if(r&&ty(v))return;v=num(v);s+=v;c++;if(v<mn)mn=v;if(v>mx)mx=v});
if(!isFinite(s))throw 6;if(f=='SUM')return s;if(f=='AVERAGE'){if(!c)throw 1;return s/c}
return c?f=='MIN'?mn:mx:0}
if(f=='LEFT'||f=='RIGHT'){AC(A,1,2);
let t=txt(ev(A[0])),n=A.length>1?N(A[1]):1;if(n<0)throw 2;
return f=='LEFT'?t.slice(0,n):n?t.slice(-n):''}
if(f=='LEN'){AC(A,1,1);return txt(ev(A[0])).length}
if(f=='DATE'){AC(A,3,3);
let y=N(A[0]),m=N(A[1]),d=N(A[2]);if(y<1900||y>9999)throw 6;
let s=Math.round((Date.UTC(y,m-1,d)-D0)/864e5);if(s<61||s>2958465)throw 6;return s}
if(f=='YEAR'||f=='MONTH'||f=='DAY'){AC(A,1,1);
let s=Math.floor(num(ev(A[0])));if(s<61||s>2958465)throw 6;
let q=new Date(D0+s*864e5);return f=='YEAR'?q.getUTCFullYear():f=='MONTH'?q.getUTCMonth()+1:q.getUTCDate()}
if(f=='VLOOKUP'){AC(A,3,4);
let v=ev(A[0]);if(v===null)throw 5;
let[c0,r0,w,h]=RA(A[1]),col=N(A[2]),ap=A.length>3?bln(ev(A[3])):true;if(col<1)throw 2;if(col>w)throw 3;
let i=lk(v,cells(A[1]).filter((_,j)=>!(j%w)),ap?1:0);if(i<0)throw 5;
return gv2(CL(c0+col-1)+(r0+i))}
if(f=='INDEX'){AC(A,2,3);
let[c0,r0,w,h]=RA(A[0]),row,col;
if(A.length>2){row=N(A[1]);col=N(A[2])}else{let x=N(A[1]);if(h==1&&w>1){row=1;col=x}else{row=x;col=1}}
if(row<1||col<1)throw 2;if(row>h||col>w)throw 3;
return gv2(CL(c0+col-1)+(r0+row-1))}
if(f=='MATCH'){AC(A,2,3);
let v=ev(A[0]);if(v===null)throw 5;
let[c0,r0,w,h]=RA(A[1]),t=A.length>2?Math.sign(N(A[2])):1;if(h>1&&w>1)throw 5;
let i=lk(v,cells(A[1]),t);if(i<0)throw 5;return i+1}
throw 4}
function cy(r,s,v){if(v[r])return 0;v[r]=1;for(let x of G[r]||[])if(x==s||cy(x,s,v))return 1;return 0}
function run(dir){
W={};F={};M={};G={};CY={};TF={};
for(let ln of fs.readFileSync(dir+'/workbook.txt','utf8').split('\n')){if(!ln.includes('\t'))continue;
let[r,c]=ln.split('\t');
if(c[0]=='='){let s=[];CE=s;F[r]=tk(c);TF[r]=TR;G[r]=s}
else W[r]=c[0]=="'"?c.slice(1):({TRUE:true,FALSE:false}[c]??(/^-?\d+(\.\d+)?$/.test(c)?+c:c))}
for(let r in F)if(cy(r,r,{}))CY[r]=1;
let o='';for(let r in F){let v;try{v=gv2(r)}catch(e){v={e:ER(e)}}
o+=r+'\t'+(v&&v.e?E[v.e-1]:v===null?'0':ty(v)==0?''+v:ty(v)==1?JSON.stringify(v):v?'TRUE':'FALSE')+'\n'}
return o}
function wr(o,s){fs.mkdirSync(o,{recursive:true});fs.writeFileSync(o+'/values.txt',s)}
let{MAKEFUN_INPUT_DIR:IN='/input',MAKEFUN_OUTPUT_DIR:OUT='/output'}=process.env;
if(fs.existsSync(IN+'/workbook.txt')){let id=IN.match(/[^/]+$/)[0],s=run(IN);wr(OUT,s);wr(OUT+'/'+id,s)}
else for(let id of fs.readdirSync(IN))try{wr(OUT+'/'+id,run(IN+'/'+id))}catch(e){}
