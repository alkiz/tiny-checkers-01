import json,os,sys,http.client
U=os.environ.get("MAKEFUN_ENV_URL") or sys.exit("MAKEFUN_ENV_URL?")
H=U.split("://",1)[-1].split("/",1)[0]
H,P=(H.split(":")+["80"])[:2]
def post(p,b):
 c=http.client.HTTPConnection(H,int(P),timeout=30)
 c.request("POST",p,json.dumps(b),{"Content-Type":"application/json"})
 r=c.getresponse();d=r.read();c.close()
 if r.status>=400:sys.exit(f"{p} {r.status} {d!r}")
 return json.loads(d)
D=((1,-1),(1,1),(-1,-1),(-1,1))
ST=[[] for _ in range(32)];JM=[[] for _ in range(32)]
for i in range(32):
 r,f=i//4,(i%4)*2+(i//4)%2
 for dr,df in D:
  a,b=r+dr,f+df
  if 0<=a<8 and 0<=b<8:
   ST[i].append((a*4+b//2,dr))
   x,y=a+dr,b+df
   if 0<=x<8 and 0<=y<8:JM[i].append((a*4+b//2,x*4+y//2,dr))
def rf(i):return i//4,(i%4)*2+(i//4)%2
def mid(a,c):
 ra,fa=rf(a);rc,fc=rf(c);return (ra+rc)//2*4+(fa+fc)//2//2
def caps(b,s,i,pa,o):
 pc=b[i];q=0
 for m,d,dr in JM[i]:
  if abs(pc)==1 and dr!=s:continue
  v=b[m]
  if v and v*s<0 and not b[d]:
   q=1;b[i]=0;b[d]=pc;b[m]=0
   if abs(pc)==1 and (d>27 if s>0 else d<4):o.append(pa+(d,))
   else:caps(b,s,d,pa+(d,),o)
   b[i]=pc;b[d]=0;b[m]=v
 if not q and len(pa)>1:o.append(pa)
def gcap(b,s):
 o=[]
 for i,pc in enumerate(b):
  if pc*s>0:caps(b,s,i,(i,),o)
 return o
def gen(b,s):
 o=gcap(b,s)
 if o:return o
 for i,pc in enumerate(b):
  if pc*s>0:
   for d,dr in ST[i]:
    if abs(pc)==1 and dr!=s:continue
    if not b[d]:o.append((i,d))
 return o
def do(b,pa):
 pc=b[pa[0]];b[pa[0]]=0;tk=[]
 for a,c in zip(pa,pa[1:]):
  if abs(a//4-c//4)==2:
   m=mid(a,c);tk.append((m,b[m]));b[m]=0
 e=pa[-1]
 b[e]=2 if pc==1 and e>27 else -2 if pc==-1 and e<4 else pc
 return pc,tk
def undo(b,pa,pc,tk):
 b[pa[0]]=pc;b[pa[-1]]=0
 for m,v in tk:b[m]=v
# mob3 + trap6 per 0-move piece (tuned 4/6/8, 6 best); trap counted apart
def ev(b):
 v=0;m=0;u=0
 for i,pc in enumerate(b):
  if pc==1:
   v+=100+7*(i//4)+(4 if i<4 else 0)
   c=0
   for d,dr in ST[i]:
    if dr==1 and not b[d]:m+=1;c+=1
   if c<1:u+=1
  elif pc==2:
   v+=210+(3 if 9<=i<23 else 0)
   c=0
   for d,dr in ST[i]:
    if not b[d]:m+=1;c+=1
   if c<1:u+=1
  elif pc==-1:
   v-=100+7*(7-i//4)+(4 if i>27 else 0)
   c=0
   for d,dr in ST[i]:
    if dr==-1 and not b[d]:m-=1;c+=1
   if c<1:u-=1
  elif pc==-2:
   v-=210+(3 if 9<=i<23 else 0)
   c=0
   for d,dr in ST[i]:
    if not b[d]:m-=1;c+=1
   if c<1:u-=1
 return v-18*u+3*m
TT={};N=[0];LIM=12000
class A(Exception):pass
def qs(b,s,a,be):
 N[0]+=1
 if N[0]>LIM:raise A
 v=ev(b)*s
 if v>=be:return be
 if v>a:a=v
 for pa in gcap(b,s):
  pc,tk=do(b,pa);w=-qs(b,-s,-be,-a);undo(b,pa,pc,tk)
  if w>=be:return be
  if w>a:a=w
 return a
def sr(b,s,d,a,be):
 N[0]+=1
 if N[0]>LIM:raise A
 if d<=0:return qs(b,s,a,be)
 k=(tuple(b),s,d);e=TT.get(k)
 if e is not None:
  fl,v=e
  if fl==0:return v
  if fl==1 and v>=be:return v
  if fl==2 and v<=a:return v
 ms=gen(b,s)
 if not ms:return -100000
 ms.sort(key=lambda m:(-len(m),-m[-1]//4*s))
 a0=a;o=a;bv=-10**9;bm=None
 for pa in ms:
  pc,tk=do(b,pa);w=-sr(b,-s,d-1,-be,-o);undo(b,pa,pc,tk)
  if w>bv:bv,bm=w,pa
  if bv>o:o=bv
  if o>=be:
   TT[k]=(1,bv);return bv
 TT[k]=(0,bv) if bv>a0 else (2,bv)
 return bv
def nm(x):return (int(x[1])-1)*4+(ord(x[0])-97)//2
def choose(pos,legal):
 f=pos.split();b=[0]*32
 mp={"b":1,"B":2,"w":-1,"W":-2}
 for i,ch in enumerate(f[0]):b[i]=mp.get(ch,0)
 s=1 if f[1]=="b" else -1
 ps=[tuple(nm(mv[i:i+2]) for i in range(0,len(mv),2)) for mv in legal]
 if len(ps)==1:return legal[0]
 ps.sort(key=lambda p:(-len(p),-p[-1]//4*s))
 best=ps[0]
 for D in (2,4,6,8,10):
  N[0]=0
  try:
   v=-10**9;bm=None
   for pa in ps:
    pc,tk=do(b,pa);w=-sr(b,-s,D-1,-10**9,-v);undo(b,pa,pc,tk)
    if w>v:v,bm=w,pa
   best=bm
  except A:break
 return "".join("abcdefgh"[(p%4)*2+(p//4)%2]+str(p//4+1) for p in best)
while True:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  g=post("/move",{"game":g["game"],"move":choose(g["position"],g["legal_moves"])})
 print(f"game {g['game']}: {g['outcome']} by {g['reason']}",file=sys.stderr)
print(f"done: {g.get('wins')}W {g.get('draws')}D {g.get('losses')}L",file=sys.stderr)
