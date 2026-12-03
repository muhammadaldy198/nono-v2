import{mkdirSync,readdirSync,readFileSync,writeFileSync}from'node:fs';
const E=process.env,I=E.MAKEFUN_INPUT_DIR??'/input',O=E.MAKEFUN_OUTPUT_DIR??'/output',F=Float64Array,U=Uint8Array,A=Int8Array;
const mn=Math.min,mx=Math.max,ab=Math.abs;
function solve(W,H,clues){var ls=[],N=W*H,inq=new U(H+W);
for(let k=0;k<H+W;k++){var c=clues[k],i=[...Array(k<H?W:H)].map((_,t)=>k<H?k*W+t:t*W+k-H);
var s=c.reduce((a,n)=>a+n+1,1),t=new U(s).fill(1),d=new U(s),o=0;
c.forEach(n=>{t[o]=0;t[o+n]=2;d[o+n]=1;o+=n+1});t[s-1]=2;var n=i.length,z=(n+1)*s;
ls.push([i,s-1,n,c.length,t,d,new F(z),new F(z),new F(n),new F(n),new U(z),new U(z)])}
function fb(L){var[,z,n,m,t,d,a,b,wf,we]=L,S=z+1;a.fill(0);b.fill(0);a[0]=1;
for(let i=0;i<n;i++){let sm=0;
for(let s=0;s<=mn(z,i);s++){var w=a[i*S+s];if(!w)continue;
if(we[i]&&t[s]!=1){a[(i+1)*S+s+d[s]]+=w*we[i];sm+=w*we[i]}
if(wf[i]&&t[s]!=2){a[(i+1)*S+s+1]+=w*wf[i];sm+=w*wf[i]}}
if(!sm)return;for(var s=S;s--;)a[(i+1)*S+s]/=sm}
if(!(a[n*S+z]+(m?a[n*S+z-1]:0)))return;b[n*S+z]=1;if(m)b[n*S+z-1]=1;
for(let i=n;i--;){let sm=0,fe=0,ff=0;
for(let s=mx(0,z-1-(n-i));s<S;s++){let w=0;
if(we[i]&&t[s]!=1)w+=we[i]*b[(i+1)*S+s+d[s]];
if(wf[i]&&t[s]!=2)w+=wf[i]*b[(i+1)*S+s+1];b[i*S+s]=w;sm+=w}
if(!sm)return;for(var s=S;s--;)b[i*S+s]/=sm;
for(let s=0;s<=mn(z,i);s++){var w=a[i*S+s];if(!w)continue;
if(t[s]!=1)fe+=w*we[i]*b[(i+1)*S+s+d[s]];
if(t[s]!=2)ff+=w*wf[i]*b[(i+1)*S+s+1]}
wf[i]=ff+fe?ff/(ff+fe):.5}return wf}
function pr(g,sd){var q=sd??[...ls.keys()];inq.fill(0);for(var i of q)inq[i]=1;
while(q.length){var li=q.pop();inq[li]=0;
var[idx,z,n,m,t,d,,,,,fa,d2]=ls[li],S=z+1;fa.fill(0);d2.fill(0);fa[0]=1;
for(let i=0;i<n;i++){var v=g[idx[i]];
for(let s=0;s<=mn(z,i);s++){if(!fa[i*S+s])continue;
if(v!==1&&t[s]!=1)fa[(i+1)*S+s+d[s]]=1;
if(v!==0&&t[s]!=2)fa[(i+1)*S+s+1]=1}}
if(!(fa[n*S+z]||(m&&fa[n*S+z-1])))return 0;d2[n*S+z]=1;if(m)d2[n*S+z-1]=1;
for(let i=n;i--;){var v=g[idx[i]];
for(let s=mx(0,z-1-(n-i));s<S;s++)
d2[i*S+s]=(v!==1&&t[s]!=1&&d2[(i+1)*S+s+d[s]])||(v!==0&&t[s]!=2&&d2[(i+1)*S+s+1])?1:0}
for(var i=n;i--;){var id=idx[i];if(g[id]>=0)continue;let ce=0,cf=0;
for(let s=0;s<=mn(z,i);s++){if(!fa[i*S+s])continue;
if(t[s]!=1&&d2[(i+1)*S+s+d[s]])ce=1;
if(t[s]!=2&&d2[(i+1)*S+s+1])cf=1}
var v=ce&&!cf?0:cf&&!ce?1:-1;if(v<0)continue;g[id]=v;
var pp=li<H?H+(id%W):(id/W)|0;if(!inq[pp]){inq[pp]=1;q.push(pp)}}}
return 1}
function bp(L,g,inp,out){var[idx,,n,,,,,,wf,we]=L;
for(var i=n;i--;){var id=idx[i],v=g[id];
wf[i]=v==0?0:1;we[i]=v==1?0:Math.E**-mx(-15,mn(15,inp[id]))}
var p=fb(L);if(!p)return 0;
for(var i=n;i--;){var id=idx[i],c=mx(1e-12,mn(1-1e-12,p[i]));
out[id]=mx(-20,mn(20,Math.log(c/(1-c))+Math.log(we[i]||1)))}
return 1}let pn=0;
function ps(g,mr,mc){var bl=id=>mr[id]+mc[id];if(++pn>2000)return;
for(;;){if(!pr(g))return;var u=[...g.keys()].filter(id=>g[id]<0);if(!u.length)return g;
u.sort((x,y)=>ab(bl(y))-ab(bl(x)));let pg=0,top=u[0];u.length=mn(6,u.length);
for(var cd of u){if(g[cd]>=0)continue;
var pf=bl(cd)>0?1:0,res=[];
for(var v of[pf,1-pf]){var h=g.slice();h[cd]=v;res.push(pr(h,[(cd/W)|0,H+(cd%W)])&&h)}
if(!res[0]&&!res[1])return;
if(!res[0]||!res[1]){g.set(res[0]||res[1]);pg=1;break}
for(var id=N;id--;)if(g[id]<0&&res[0][id]>=0&&res[0][id]===res[1][id]){g[id]=res[0][id];pg=1}
if(pg)break}
if(pg)continue;
var pf=bl(top)>0?1:0;
for(var v of[pf,1-pf]){var h=g.slice();h[top]=v;var r=ps(h,mr,mc);if(r)return r}
return}}
function at(){var g=new A(N).fill(-1),mr=new F(N),mc=new F(N),bl=id=>mr[id]+mc[id];
var fn=()=>{pn=0;return ps(g.slice(),mr,mc)};
for(;;){for(var k=2;k--;){
for(var y=H;y--;)if(!bp(ls[y],g,mc,mr))return fn();
for(var x=W;x--;)if(!bp(ls[H+x],g,mr,mc))return fn()}
var u=[...g.keys()].filter(id=>g[id]<0);if(u.length<=400)return fn();
u.sort((x,y)=>ab(bl(y))-ab(bl(x)));
var k=mx(1,u.length*.03|0),sd=[];
for(var i=k;i--;){var id=u[i];g[id]=bl(id)>0?1:0;sd.push((id/W)|0,H+(id%W))}
if(!pr(g,sd))return fn()}}
return at()??new A(N)}
for(var id of readdirSync(I)){
var rows=readFileSync(I+'/'+id+'/puzzle.txt','utf8').split('\n');
var[W,H]=rows[0].split(' ').map(Number);
var g=solve(W,H,rows.slice(1).map(r=>r=='0'?[]:r.split(' ').map(Number))),o='';
for(let y=0;y<H;y++){for(let x=0;x<W;x++)o+=g[y*W+x]===1?'#':'.';o+='\n'}
mkdirSync(O+'/'+id,{recursive:true});writeFileSync(O+'/'+id+'/solution.txt',o)}
