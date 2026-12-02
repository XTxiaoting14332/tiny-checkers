import json,os,urllib.request,urllib.error
U=os.environ["MAKEFUN_ENV_URL"]
def post(p,b):
 r=urllib.request.Request(U+p,data=json.dumps(b).encode(),headers={"content-type":"application/json"})
 try:
  with urllib.request.urlopen(r) as x:return json.load(x)
 except urllib.error.HTTPError:return{"status":"http_error"}
F=[(i%4)*2+(i//4)%2 for i in range(32)];R=[i//4 for i in range(32)]
NM=["abcdefgh"[F[i]]+str(R[i]+1)for i in range(32)];XY={(F[i],R[i]):i for i in range(32)}
STEP=[[(dr,XY[F[i]+df,R[i]+dr])for df in(-1,1)for dr in(-1,1)if(F[i]+df,R[i]+dr)in XY]for i in range(32)]
JUMP=[[]for _ in range(32)]
for i in range(32):
 for dr,j in STEP[i]:
  k=XY.get((2*F[j]-F[i],2*R[j]-R[i]))
  if k is not None:JUMP[i].append((dr,j,k))
ADV=[6,2,6,12,20,32,48,0]
VM=[100+ADV[R[i]]+(4 if 2<=F[i]<=5 else-3 if F[i]%7==0 else 0)for i in range(32)]
VK=[300+(7-max(abs(2*F[i]-7),abs(2*R[i]-7)))//2*5 for i in range(32)]
VW=[VM[(7-R[i])*4+i%4]for i in range(32)]
TB=[None,VM,VK,VW,VK]
def ev(b):
 s=0;mo=0
 for i in range(32):
  p=b[i]
  if p:
   s+=TB[p][i]if p<=2 else-TB[p][i]
   for dr,j in STEP[i]:
    if not b[j]and(p%2==0 or dr==(1 if p<=2 else-1)):mo+=1-2*(p>2)
 return s+3*mo
def jf(b,i,p,fw,out,path):
 ext=0
 for dr,ov,ln in JUMP[i]:
  if p%2 and dr!=fw:continue
  q=b[ov]
  if q and(q<=2)!=(p<=2)and not b[ln]:
   b[i]=0;b[ov]=0;b[ln]=p;path.append(ln);ext=1
   if R[ln]==(7 if p==1 else 0):out.append(tuple(path))
   else:jf(b,ln,p,fw,out,path)
   path.pop();b[i]=p;b[ov]=q;b[ln]=0
 if not ext and len(path)>1:out.append(tuple(path))
def gen(b,side):
 fw=1 if side==1 else-1;caps=[]
 for i in range(32):
  p=b[i]
  if p and(p<=2)==(side==1):jf(b,i,p,fw,caps,[i])
 if caps:return caps
 return[(i,j)for i in range(32)for dr,j in STEP[i]if b[i]and(b[i]<=2)==(side==1)and not b[j]and(b[i]%2==0 or dr==fw)]
def iscap(m):return abs(R[m[1]]-R[m[0]])==2
def apply(b,m):
 caps=[];p=b[m[0]];b[m[0]]=0
 for a,c in zip(m,m[1:]):
  if abs(R[c]-R[a])==2:
   x=XY[(F[a]+F[c])//2,(R[a]+R[c])//2];caps.append((x,b[x]));b[x]=0
 cr=p%2 and R[m[-1]]==(7 if p<2 else 0)
 if cr:p+=1
 b[m[-1]]=p
 return caps,cr
def undo(b,m,u):
 caps,cr=u;p=b[m[-1]]
 if cr:p-=1
 b[m[-1]]=0;b[m[0]]=p
 for x,q in caps:b[x]=q
TT={};N=0;CAP=20000;INF=10**9
class TO(Exception):pass
def ab(b,side,d,al,be,nc,ply):
 global N;N+=1
 if N>CAP:raise TO
 if nc>=40:return 0
 ent=None
 if d>0:
  ent=TT.get((bytes(b),side))
  if ent and ent[0]>=d:
   v=ent[1]
   if ent[2]==0:return v
   if ent[2]==1:al=max(al,v)
   else:be=min(be,v)
   if al>=be:return v
 ms=gen(b,side)
 if not ms:return-100000+ply
 cap=iscap(ms[0])
 if d<=0 and not cap:
  s=ev(b)*side
  return s-nc if s>40 else s+nc if s<-40 else s
 ms.sort(key=lambda m:-((100 if b[XY[(F[m[0]]+F[m[1]])//2,(R[m[0]]+R[m[1]])//2]]%2 else 300)if cap else TB[b[m[0]]][m[-1]]-TB[b[m[0]]][m[0]])-(100000 if ent and ent[3]==m else 0))
 best=-INF;bm=None;a0=al
 for m in ms:
  u=apply(b,m);v=-ab(b,-side,d-1 if d>0 else 0,-be,-al,0 if iscap(m)else nc+1,ply+1);undo(b,m,u)
  if v>best:best=v;bm=m
  if best>al:al=best
  if al>=be:break
 if d>0:TT[(bytes(b),side)]=(d,best,2 if best<=a0 else 1 if best>=be else 0,bm)
 return best
def choose(pos,legal,plies):
 global N,CAP
 t=pos.split();b=[".bBwW".index(ch)for ch in t[0]];side=1 if t[1]=="b"else-1;nc=int(t[2]);ms=gen(b,side)
 if not ms:return legal
 if len(ms)==1:return["".join(NM[i]for i in ms[0])]
 N=0;CAP=20000 if plies<120 else 10000 if plies<240 else 5000
 order=ms[:];best=ms[0]
 try:
  d=1
  while d<=60:
   al=-INF;cv=-INF;cb=None;scores={}
   for m in order:
    u=apply(b,m);v=-ab(b,-side,d-1,-INF,-al,0 if iscap(m)else nc+1,1);undo(b,m,u);scores[m]=v
    if v>cv:cv=v;cb=m
    if v>al:al=v
   best=cb;order=sorted(ms,key=lambda m:-scores.get(m,-INF));d+=1
 except TO:pass
 s="".join(NM[i]for i in best)
 return[s]+[x for x in legal if x!=s]
while True:
 g=post("/game",{})
 if g.get("status")=="done":break
 while g.get("status")=="your_move":
  for s in choose(g["position"],g["legal_moves"],g["plies"]):
   g2=post("/move",{"game":g["game"],"move":s})
   if g2.get("status")!="http_error":g=g2;break
  else:break
