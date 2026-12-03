import json,os,sys,urllib.request
U=os.environ.get("MAKEFUN_ENV_URL") or sys.exit("no env")
F="abcdefgh"
def post(p,b):
 try:
  with urllib.request.urlopen(U+p,json.dumps(b).encode()) as x:return json.load(x)
 except:sys.exit(p)
S=[[-1]*4 for _ in range(32)];J=[[-1]*4 for _ in range(32)];M=[0]*32;HM=[0]*32;HK=[0]*32
def q(x,y):return y*4+(x-y%2)//2 if 0<=x<8>y>=0 and (x+y)%2==0 else -1
for i in range(32):
 r,f=i//4,(i%4)*2+(i//4)%2
 for d,(a,b) in enumerate(((-1,1),(1,1),(-1,-1),(1,-1))):
  S[i][d]=q(f+a,r+b);J[i][d]=q(f+2*a,r+2*b)
  if S[i][d]>=0:M[i]|=1<<S[i][d]
 a=[0,0,2,4,7,11,16,0][r]
 if 2<=r<=5 and 2<=f<=5:a+=3
 if f in(0,7):a-=1
 if r==0:a+=8 if f in(2,6) else 4 if f==4 else 0
 HM[i]=a;c=min(f,7-f)+min(r,7-r);HK[i]=3*c-6
N=[0];T={};K=[0]*128;D=[[(0,1),(2,3)],[(0,1,2,3),(0,1,2,3)]];I=10**9
class C(Exception):pass
def cp(s,k,o,t,side,p,c,out):
 a=0;ds=D[k][side];cr=7 if side==0 else 0
 for d in ds:
  l=J[s][d]
  if l<0 or (o>>l)&1:continue
  m=S[s][d]
  if not (t>>m)&1:continue
  a=1;n=c|(1<<m)
  if not k and l//4==cr:out.append((p+(l,),n))
  else:cp(l,k,o^(1<<m),t^(1<<m),side,p+(l,),n,out)
 if not a and c:out.append((p,c))
def gn(B,W,K2,side):
 us=B if side==0 else W;th=W if side==0 else B;o=B|W;out=[];oq=[];m=us
 while m:
  l=m&-m;s=l.bit_length()-1;m^=l
  if th&M[s]:cp(s,(K2>>s)&1,o^(1<<s),th,side,(s,),0,out)
  ds=D[(K2>>s)&1][side]
  for d in ds:
   t=S[s][d]
   if t>=0 and not (o>>t)&1:oq.append(((s,t),0))
 return out if out else oq
def ap(B,W,K2,side,mv):
 p,c=mv;f,t=p[0],p[-1];u=B if side==0 else W;v=W if side==0 else B
 u^=(1<<f)|(1<<t);u&=~c;v&=~c;k=(K2>>f)&1;K2&=~((1<<f)|c)
 if k or t//4==(7 if side==0 else 0):K2|=1<<t
 return (u,v,K2) if side==0 else (v,u,K2)
def ev(B,W,K2,side):
 s=m=n=0
 for x,sg in((B,1),(W,-1)):
  while x:
   l=x&-x;q=l.bit_length()-1;x^=l;n+=1;j=q if sg>0 else 31-q
   if (K2>>q)&1:s+=sg*(130+HK[j]);m+=sg*130
   else:s+=sg*(100+HM[j]);m+=sg*100
 v=s+m*(24-n)//96
 return v*(1-2*side)
def od(mv,tm,side,ply):
 def key(m):
  p,c=m
  if m==tm:return 1000000
  if c:return 500000+c.bit_count()*100+(100 if p[-1]//4 in(0,7) else 0)
  if p[-1]//4 in(0,7):return 400000
  if K[ply]==m:return 300000
  return 0
 return sorted(mv,key=key,reverse=True)
def sr(B,W,K2,side,d,a,be,q,ply=0):
 N[0]+=1
 if N[0]>12000:raise C
 if q>39:return 0
 mv=gn(B,W,K2,side)
 if not mv:return -100000+ply
 ic=mv[0][1]!=0
 if d<=0 and not ic:return ev(B,W,K2,side)
 k=(B,W,K2,side,q)
 if len(T)>100000:T.clear()
 e=T.get(k);tm=None
 if e and e[0]>=d:
  tm=e[3]
  if e[2]==0:return e[1]
  a=max(a,e[1]) if e[2]==1 else a;be=min(be,e[1]) if e[2]==2 else be
  if a>=be:return e[1]
 if d>0:mv=od(mv,tm,side,ply)
 a0,be0=a,be;best=-I;bm=mv[0]
 for i,m in enumerate(mv):
  B2,W2,K3=ap(B,W,K2,side,m);nq=0 if m[1] else q+1
  R=lambda dd,aa,bb:-sr(B2,W2,K3,1-side,dd,aa,bb,nq,ply+1)
  if i==0:v=R(d-1,-be,-a)
  else:
   rd=d-1
   if not m[1] and i>=3 and d>=3:rd=d-2
   v=R(rd,-a-1,-a)
   if v>a:v=R(d-1,-be,-a)
  if v>best:best=v;bm=m
  if best>a:a=best
  if a>=be:
   if not m[1]:K[ply]=m
   break
 T[k]=(d,best,0 if a0<best<be0 else 1 if best>=be0 else 2,bm)
 return best
def bm(B,W,K2,side,q,cl):
 mv=gn(B,W,K2,side)
 if len(mv)<2:return mv[0][0] if mv else()
 mv=od(mv,None,side,0);best,bm2=-I,mv[0];d=1;wn=0
 while d<=30 and(cl>20000 or d<3):
  cur,cm=-I,mv[0]
  try:
   for m in mv:
    B2,W2,K3=ap(B,W,K2,side,m);N[0]=0
    v=-sr(B2,W2,K3,1-side,d-1,-I,-cur,0 if m[1] else q+1,1)
    wn+=N[0]
    if v>cur:cur,cm=v,m
   best,bm2=cur,cm;d+=1
   if abs(best)>90000 or wn>15000:break
  except C:break
 return bm2[0]
def ps(pos):
 s=pos.split();B=W=K2=0
 for i,ch in enumerate(s[0]):
  p=".bBwW".find(ch)
  if p:
   if p<3:B|=1<<i
   else:W|=1<<i
   if p%2==0:K2|=1<<i
 return B,W,K2,0 if s[1]=="b" else 1
def ss(i):return F[(i%4)*2+(i//4)%2]+str(i//4+1)
while 1:
 g=post("/game",{});st=g["status"]
 if st=="done":break
 if st=="your_move":
  B,W,K2,side=ps(g["position"]);mv=bm(B,W,K2,side,g["no_capture_plies"],g["clock_left_ms"])
  m="".join(ss(x) for x in mv);lm=g["legal_moves"]
  if m not in lm:m=lm[0]
  g=post("/move",{"game":g["game"],"move":m})
