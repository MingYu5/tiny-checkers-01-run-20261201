import json,os,sys,urllib.request as R
E=os.environ.get("MAKEFUN_ENV_URL") or sys.exit("no env")
F="abcdefgh"
D=((1,-1),(1,1),(-1,-1),(-1,1))
S=[[-1]*4 for _ in range(32)]
J=[[-1]*4 for _ in range(32)]
for q in range(32):
 r=q//4;f=(q%4)*2+(r&1)
 for d,(a,c) in enumerate(D):
  x=r+a;y=f+c
  if 0<=x<8 and 0<=y<8:S[q][d]=x*4+y//2
  x=r+2*a;y=f+2*c
  if 0<=x<8 and 0<=y<8:J[q][d]=x*4+y//2
TB=[100+5*(q//4)+(3 if 2<=(q%4)*2+(q//4&1)<=5 else 0)+(8 if q//4==0 else 0) for q in range(32)]
TK=[175+(2 if 2<=(q%4)*2+(q//4&1)<=5 else 0)+(2 if 2<=q//4<=5 else 0) for q in range(32)]
TT={};N=[0];C=[0];LM=[60000];MATE=100000
class X(Exception):pass
def ev(b):
 s=0
 for q,p in enumerate(b):
  if p==1:s+=TB[q]
  elif p==2:s+=TK[q]
  elif p==-1:s-=TB[31-q]
  elif p==-2:s-=TK[31-q]
 return s
def df(b,q,p,pa,ca,o,sd):
 m=0
 ds=(0,1) if p==1 else (2,3) if p==-1 else (0,1,2,3)
 for d in ds:
  t=S[q][d];j=J[q][d]
  if t>=0 and j>=0 and b[t]*sd<0 and b[j]==0:
   v=b[t];b[q]=0;b[t]=0;b[j]=p;pa.append(j);ca.append(t)
   if(p==1 and j>=28)or(p==-1 and j<4):o.append((tuple(pa),tuple(ca)))
   else:df(b,j,p,pa,ca,o,sd)
   pa.pop();ca.pop();b[q]=p;b[t]=v;b[j]=0;m=1
 if not m and len(pa)>1:o.append((tuple(pa),tuple(ca)))
def caps(b,sd):
 o=[]
 for q,p in enumerate(b):
  if p*sd>0:df(b,q,p,[q],[],o,sd)
 return o
def gen(b,sd):
 c=caps(b,sd)
 if c:return c
 o=[]
 for q,p in enumerate(b):
  if p*sd>0:
   ds=(0,1) if p==1 else (2,3) if p==-1 else (0,1,2,3)
   for d in ds:
    t=S[q][d]
    if t>=0 and b[t]==0:o.append(((q,t),()))
 return o
def ap(b,mv):
 c=b[:];pa,ca=mv;p=c[pa[0]]
 for s in ca:c[s]=0
 c[pa[0]]=0;c[pa[-1]]=p
 if p==1 and pa[-1]>=28:c[pa[-1]]=2
 elif p==-1 and pa[-1]<4:c[pa[-1]]=-2
 return c
def ms(b,mv):
 s=0
 for x in mv[1]:s+=175 if abs(b[x])==2 else 100
 p=b[mv[0][0]]
 if(p==1 and mv[0][-1]>=28)or(p==-1 and mv[0][-1]<4):s+=60
 return s
def qs(b,sd,al,be,pl):
 N[0]+=1
 if N[0]>LM[0]:raise X
 st=ev(b)*sd
 if st>=be:return be
 if st>al:al=st
 c=caps(b,sd)
 if not c:return al
 c.sort(key=lambda m:-ms(b,m))
 for m in c:
  v=-qs(ap(b,m),-sd,-be,-al,pl+1)
  if v>al:al=v
  if al>=be:break
 return al
def sr(b,sd,dep,al,be,pl):
 N[0]+=1
 if N[0]>LM[0]:raise X
 if dep<=0:return qs(b,sd,al,be,pl)
 k=(tuple(b),sd);e=TT.get(k)
 if e and e[0]>=dep:
  if e[2]==0:return e[1]
  if e[2]==1:al=max(al,e[1])
  elif e[2]==2:be=min(be,e[1])
  if al>=be:return e[1]
 mv=gen(b,sd)
 if not mv:return -MATE+pl
 bv=e[3] if e else None
 mv.sort(key=lambda m:(m!=bv,-ms(b,m)))
 bs=None;a0=al
 for m in mv:
  v=-sr(ap(b,m),-sd,dep-1,-be,-al,pl+1)
  if v>al:al=v;bs=m
  if al>=be:break
 fl=1 if al>=be else 0 if al>a0 else 2
 TT[k]=(dep,al,fl,bs)
 return al
def nm(q):
 r=q//4;return F[(q%4)*2+(r&1)]+str(r+1)
def th(pos,legal):
 if len(legal)==1:return legal[0]
 b=[0]*32
 for i,ch in enumerate(pos.split()[0]):b[i]={'b':1,'B':2,'w':-1,'W':-2}.get(ch,0)
 sd=1 if pos.split()[1]=='b' else -1
 ms2=[]
 for s in legal:
  pa=[]
  for i in range(0,len(s),2):
   f=ord(s[i])-97;r=int(s[i+1])-1;pa.append(r*4+f//2)
  ca=[]
  for a,c in zip(pa,pa[1:]):
   ra=a//4;rc=c//4
   if abs(rc-ra)==2:
    fa=(a%4)*2+(ra&1);fc=(c%4)*2+(rc&1);ca.append((ra+rc)//2*4+(fa+fc)//2//2)
  ms2.append((tuple(pa),tuple(ca)))
 N[0]=0;best=ms2[0];sc={m:0 for m in ms2};LM[0]=60000 if C[0]<8000000 else 25000 if C[0]<15000000 else 8000
 for dep in range(1,13):
  try:
   ms2.sort(key=lambda m:-sc[m]);al=-MATE;bb=None
   for m in ms2:
    v=-sr(ap(b,m),-sd,dep-1,-MATE,-al,1);sc[m]=v
    if v>al:al=v;bb=m
   best=bb
  except X:break
 C[0]+=N[0];return "".join(nm(q) for q in best[0])
def post(p,dy):
 q=R.Request(E+p,data=json.dumps(dy).encode(),headers={"Content-Type":"application/json"})
 try:
  with R.urlopen(q) as r:return json.load(r)
 except Exception as e:sys.exit(f"{p}: {e}")
while True:
 g=post("/game",{})
 if g.get("status")=="done":break
 while g.get("status")=="your_move":
  g=post("/move",{"game":g["game"],"move":th(g["position"],g["legal_moves"])})
 print("game",g["game"],g.get("outcome"),g.get("reason"),file=sys.stderr)
print("done",g.get("wins"),g.get("draws"),g.get("losses"),file=sys.stderr)
