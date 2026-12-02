import json,os,sys,urllib.request
U=os.environ.get("MAKEFUN_ENV_URL") or sys.exit("no env")
F="abcdefgh"
def post(p,b):
 r=urllib.request.Request(U+p,data=json.dumps(b).encode(),headers={"content-type":"application/json"})
 try:
  with urllib.request.urlopen(r) as x:return json.load(x)
 except Exception as e:sys.exit(f"{p} {e}")
def sq(f,r):
 return r*4+(f-r%2)//2 if 0<=f<8 and 0<=r<8 and (f+r)%2==0 else -1
NB=[]
for i in range(32):
 r,f=i//4,(i%4)*2+(i//4)%2
 NB.append([(sq(f+a,r+b),sq(f+2*a,r+2*b)) for a,b in((-1,1),(1,1),(-1,-1),(1,-1))])
PM=[0]*32;PK=[0]*32
for i in range(32):
 r,f=i//4,(i%4)*2+(i//4)%2
 c=6-abs(f-3.5)-abs(r-3.5)
 PM[i]=int(c*2);PK[i]=int(c*3)
def caps(b,s,path,out,p):
 ds=(0,1) if p==1 else (2,3) if p==3 else (0,1,2,3)
 for d in ds:
  j,l=NB[s][d]
  if j<0 or l<0 or b[l]:continue
  t=b[j]
  if not t or (p<=2)==(t<=2):continue
  b[s]=0;b[j]=0;b[l]=p
  far=7 if p==1 else 0 if p==3 else -1
  if far>=0 and l//4==far:out.append(path+[l])
  else:
   z=[];caps(b,l,path+[l],z,p)
   if z:out.extend(z)
   else:out.append(path+[l])
  b[s]=p;b[j]=t;b[l]=0
def moves(b,side):
 c=[]
 for i in range(32):
  p=b[i]
  if p and (p<=2)==(side==0):caps(b,i,[i],c,p)
 if c:return c
 o=[]
 for i in range(32):
  p=b[i]
  if not p or (p<=2)!=(side==0):continue
  ds=(0,1) if p==1 else (2,3) if p==3 else (0,1,2,3)
  for d in ds:
   s=NB[i][d][0]
   if s>=0 and not b[s]:o.append([i,s])
 return o
def apply(b,mv):
 p=b[mv[0]];b[mv[0]]=0
 for a,c in zip(mv,mv[1:]):
  ra,fa=a//4,(a%4)*2+(a//4)%2;rc,fc=c//4,(c%4)*2+(c//4)%2
  if abs(rc-ra)==2:b[((ra+rc)//2)*4+(((fa+fc)//2)-((ra+rc)//2)%2)//2]=0
 l=mv[-1]
 if p==1 and l//4==7:p=2
 elif p==3 and l//4==0:p=4
 b[l]=p
def ev(b):
 s=0
 for i in range(32):
  p=b[i]
  if p==1:s+=100+PM[i]+(i//4)*6+(4 if i<4 else 0)
  elif p==2:s+=150+PK[i]
  elif p==3:s-=100+PM[31-i]+(7-i//4)*6+(4 if i>27 else 0)
  elif p==4:s-=150+PK[31-i]
 return s
N=[0];LIM=12000;T={}
class Cut(Exception):pass
def search(b,side,d,a,be):
 N[0]+=1
 if N[0]>LIM:raise Cut
 a0,be0=a,be
 k=(bytes(b),side)
 e=T.get(k)
 if e and e[0]>=d:
  if e[2]==0:return e[1]
  if e[2]==1:a=max(a,e[1])
  else:be=min(be,e[1])
  if a>=be:return e[1]
 if d==0:
  ms=moves(b,side)
  cp=[m for m in ms if len(m)>2 or abs(m[1]//4-m[0]//4)==2]
  if not cp:
   v=ev(b)
   return v if side==0 else -v
  best=-10**9
  for mv in cp:
   z=b[:];apply(b,mv);v=-search(b,1-side,0,-be,-a);b[:]=z
   if v>best:best=v
   if best>a:a=best
   if a>=be:break
  T[k]=(d,best,0 if a0<best<be0 else 1 if best>=be0 else 2)
  return best
 ms=moves(b,side)
 if not ms:return -100000-d
 ms.sort(key=lambda m:(-(len(m)-1 if abs(m[1]//4-m[0]//4)==2 else 0),-(b[m[0]] in(1,3) and m[-1]//4 in(0,7))))
 best=-10**9
 for mv in ms:
  z=b[:];apply(b,mv);v=-search(b,1-side,d-1,-be,-a);b[:]=z
  if v>best:best=v
  if best>a:a=best
  if a>=be:break
 T[k]=(d,best,0 if a0<best<be0 else 1 if best>=be0 else 2)
 return best
def bestmove(b,side):
 ms=moves(b,side)
 if not ms:return None
 T.clear()
 ms.sort(key=lambda m:(-(len(m)-1 if abs(m[1]//4-m[0]//4)==2 else 0),-(b[m[0]] in(1,3) and m[-1]//4 in(0,7))))
 best,bm=-10**9,ms[0];d=1
 while d<=30:
  N[0]=0;a=-10**9;cur,curmv=-10**9,ms[0]
  try:
   for mv in ms:
    z=b[:];apply(b,mv);v=-search(b,1-side,d-1,-10**9,-a);b[:]=z
    if v>cur:cur,curmv=v,mv
    if cur>a:a=cur
   best,bm=cur,curmv;d+=1
   if abs(best)>90000:break
  except Cut:break
 return bm
def parse(pos):
 b=[0]*32;mp={".":0,"b":1,"B":2,"w":3,"W":4}
 for i,ch in enumerate(pos.split()[0]):b[i]=mp[ch]
 return b,0 if pos.split()[1]=="b" else 1
def sqstr(i):
 r,f=i//4,(i%4)*2+(i//4)%2;return F[f]+str(r+1)
while True:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  b,side=parse(g["position"]);mv=bestmove(b,side)
  m="".join(sqstr(x) for x in mv)
  if m not in g["legal_moves"]:m=g["legal_moves"][0]
  g=post("/move",{"game":g["game"],"move":m})
