import json,os,urllib.request as R
E=os.environ["MAKEFUN_ENV_URL"]
def P(p,b):
 q=R.Request(E+p,data=json.dumps(b).encode())
 with R.urlopen(q) as r:return json.load(r)
DR=[1,1,-1,-1];DF=[-1,1,-1,1];Rk=[i//4 for i in range(32)];Fk=[(i%4)*2+i//4%2 for i in range(32)]
MB=[-1,8,4,8,0,0,0,-1,1,5,5,2,4,7,7,3,6,10,10,7,11,14,14,10,15,16,16,16,0,0,0,-1]
KB=[-6,0,3,-3,0,6,3,-3,0,6,9,3,6,12,9,3,3,9,12,6,3,9,6,0,-3,3,6,0,-3,3,0,-6]
TT={};N=0;LIM=20000;X=Exception;KI=[0]*128;HI=[0]*2048
def J(s,oc,th,tk,st,pa,ki,ds,out,rt,cr):
 a=False;r=Rk[s];f=Fk[s]
 for d in ds:
  r2=r+2*DR[d];f2=f+2*DF[d]
  if not(0<=r2<8 and 0<=f2<8):continue
  l=r2*4+f2//2
  if oc>>l&1:continue
  m=(r+DR[d])*4+(f+DF[d])//2
  if not th>>m&1:continue
  a=True;t=tk|1<<m;np=pa+(l,) if rt else pa
  if not ki and cr>>l&1:out.append((st,l,t,1,np))
  else:J(l,oc&~(1<<m),th&~(1<<m),t,st,np,ki,ds,out,rt,cr)
 if not a and tk:out.append((st,s,tk,0,pa))
def G(B,W,K,s,rt):
 us=B if s==0 else W;th=W if s==0 else B;oc=B|W;cr=15<<28*(1-s);ds=(0,1) if s==0 else (2,3);out=[]
 u=us
 while u:
  b=u&-u;sq=b.bit_length()-1;u^=b;ki=K>>sq&1;J(sq,oc&~b,th,0,sq,(sq,),ki,(0,1,2,3) if ki else ds,out,rt,cr)
 if out:return out,1
 u=us
 while u:
  b=u&-u;sq=b.bit_length()-1;u^=b;ki=K>>sq&1;r=Rk[sq];f=Fk[sq]
  for d in ((0,1,2,3) if ki else ds):
   a=r+DR[d];c=f+DF[d]
   if 0<=a<8 and 0<=c<8:
    t=a*4+c//2
    if not oc>>t&1:out.append((sq,t,0,1 if not ki and cr>>t&1 else 0,(sq,t) if rt else None))
 return out,0
def MK(B,W,K,s,f,t,c,cr,mt,ps):
 ki=K>>f&1;wk=ki or cr
 if s==0:
  ps+=(KB[t] if wk else MB[t])-(KB[f] if ki else MB[f])
  if cr:mt+=30
  cc=c
  while cc:
   b=cc&-cc;sq=b.bit_length()-1;cc^=b;k=K>>sq&1;mt+=130 if k else 100;ps+=KB[sq] if k else MB[31-sq]
  B=B^(1<<f)|(1<<t);W&=~c
 else:
  ps-=(KB[t] if wk else MB[31-t])-(KB[f] if ki else MB[31-f])
  if cr:mt-=30
  cc=c
  while cc:
   b=cc&-cc;sq=b.bit_length()-1;cc^=b;k=K>>sq&1;mt-=130 if k else 100;ps-=KB[sq] if k else MB[sq]
  W=W^(1<<f)|(1<<t);B&=~c
 K&=~c
 if ki:K^=(1<<f)|(1<<t)
 elif cr:K|=1<<t
 return B,W,K,mt,ps
def S(B,W,K,s,d,a,b,p,q,mt,ps):
 global N;N+=1
 if N>LIM:raise X
 if q>=40:return 0
 mv,cap=G(B,W,K,s,0)
 if not mv:return p-100000
 if d<=0 and not cap:
  t=mt*(24-(B|W).bit_count());v=mt+ps+(t//96 if t>=0 else -((-t)//96));return v if s==0 else -v
 key=(B,W,K,s);e=TT.get(key);tm=None
 if e and e[0]>=d:
  sc=e[2]
  if e[1]==1:return sc
  if e[1]==2 and sc>=b:return sc
  if e[1]==3 and sc<=a:return sc
  tm=e[3]
 mv.sort(key=lambda m:-(10000*(tm==m)+m[2].bit_count()*100+m[3]*20+60*(KI[p]==m[0]|m[1]<<5)+min(HI[s<<10|m[0]|m[1]<<5],50)))
 a0=a;best=-100001;bm=mv[0]
 for m in mv:
  f,t,c,cr,_=m;B2,W2,K2,mt2,ps2=MK(B,W,K,s,f,t,c,cr,mt,ps)
  sc=-S(B2,W2,K2,1-s,d-1,-b,-a,p+1,0 if c else q+1,mt2,ps2)
  if sc>best:best=sc;bm=m
  if sc>a:a=sc
  if a>=b:
   KI[p]=m[0]|m[1]<<5;HI[s<<10|KI[p]]+=d*d;break
 fl=3 if best<=a0 else 2 if best>=b else 1
 TT[key]=(d,fl,best,bm);return best
def RT(B,W,K,s,mt,ps,q):
 global N,HI,KI;N=0;TT.clear();HI=[0]*2048;KI=[0]*128;mv,cap=G(B,W,K,s,1)
 if len(mv)==1:return mv[0]
 mv.sort(key=lambda m:-(m[2].bit_count()*100+m[3]*20));best=mv[0]
 for d in (2,4,6,8,10):
  try:
   a=-1e5;sc=[]
   for m in mv:
    f,t,c,cr,_=m;B2,W2,K2,mt2,ps2=MK(B,W,K,s,f,t,c,cr,mt,ps)
    v=-S(B2,W2,K2,1-s,d-1,-1e5,-a,1,0 if c else q+1,mt2,ps2);sc.append((v,m))
    if v>a:a=v
   sc.sort(key=lambda x:-x[0]);mv=[m for _,m in sc];best=mv[0]
  except X:break
 return best
while True:
 g=P("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  z=g["position"].split();bd=z[0];s=0 if z[1]=='b' else 1;q=int(z[2]);B=W=K=mt=ps=0
  for i,ch in enumerate(bd):
   if ch!='.':
    k=ch.isupper();v=130 if k else 100
    if ch in 'bB':B|=1<<i;mt+=v;ps+=KB[i] if k else MB[i]
    else:W|=1<<i;mt-=v;ps-=KB[i] if k else MB[31-i]
    if k:K|=1<<i
  lg=g["legal_moves"]
  if len(lg)==1:ms=lg[0]
  else:
   bm=RT(B,W,K,s,mt,ps,q);ms=''.join(chr(97+Fk[x])+str(Rk[x]+1) for x in bm[4])
   if ms not in lg:ms=next((l for l in lg if l[:2]==ms[:2] and l[-2:]==ms[-2:]),lg[0])
  g=P("/move",{"game":g["game"],"move":ms})
