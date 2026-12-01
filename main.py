import json,os,sys,urllib.request as R,urllib.error as E
U=os.environ.get("MAKEFUN_ENV_URL") or sys.exit("no env")
F="abcdefgh"
D=((1,1),(1,-1),(-1,1),(-1,-1))
JM=[[[],[],[],[]] for _ in range(32)];ST=[[[],[],[],[]] for _ in range(32)]
P=[];K=[];MR=[]
for s in range(32):
 r=s//4;f=(s%4)*2+(r&1)
 P.append(7*r+(f in(3,4))*2+(r==0)*5)
 K.append(14-2*abs(f-3.5)-2*abs(r-3.5))
 MR.append((7-r)*4+(f-((7-r)&1))//2)
 for d,(a,b) in enumerate(D):
  x,y=r+a,f+b
  if 0<=x<8 and 0<=y<8:
   q=x*4+(y-(x&1))//2
   ST[s][1].append(q);ST[s][3].append(q)
   if d<2:ST[s][0].append(q)
   else:ST[s][2].append(q)
   x,y=r+2*a,f+2*b
   if 0<=x<8 and 0<=y<8:
    l=x*4+(y-(x&1))//2
    JM[s][1].append((q,l));JM[s][3].append((q,l))
    if d<2:JM[s][0].append((q,l))
    else:JM[s][2].append((q,l))
def nm(s):return F[(s%4)*2+(s//4&1)]+str(s//4+1)
def cr(t,k,l):return (not k) and ((t==0 and l>=28) or (t==1 and l<4))
def ap(b,t,s,l,m,k):
 x=list(b);o=0 if t==0 else 2
 x[o]&=~(1<<s);x[o+1]&=~(1<<s)
 if m>=0:x[2-o]&=~(1<<m);x[3-o]&=~(1<<m)
 x[o+1 if cr(t,k,l) or k else o]|=1<<l
 return tuple(x)
def jp(b,t,s,k,pa,ca):
 r=[];en=b[2]|b[3] if t==0 else b[0]|b[1];oc=b[0]|b[1]|b[2]|b[3]
 for m,l in JM[s][t*2+k]:
  if (en>>m)&1 and not (oc>>l)&1:
   if k==0 and (l>=28 if t==0 else l<4):r.append((pa+(l,),ca+(m,),1))
   else:
    z=jp(ap(b,t,s,l,m,k),t,l,k,pa+(l,),ca+(m,))
    r+=z if z else [(pa+(l,),ca+(m,),0)]
 return r
def gen(b,t):
 ok=b[1] if t==0 else b[3]
 en=b[2]|b[3] if t==0 else b[0]|b[1]
 x=(b[0]|b[1]) if t==0 else (b[2]|b[3]);oc=en|x
 cp=[]
 while x:
  l=x&-x;s=l.bit_length()-1;x^=l
  cp+=jp(b,t,s,(ok>>s)&1,(s,),())
 if cp:return cp
 mv=[];x=(b[0]|b[1]) if t==0 else (b[2]|b[3])
 while x:
  l=x&-x;s=l.bit_length()-1;x^=l
  k=(ok>>s)&1
  for q in ST[s][t*2+k]:
   if not (oc>>q)&1:mv.append(((s,q),(),1 if cr(t,k,q) else 0))
 return mv
def do(b,t,mv):
 pa,ca,c=mv;x=list(b);o=0 if t==0 else 2
 k=(b[o+1]>>pa[0])&1
 x[o]&=~(1<<pa[0]);x[o+1]&=~(1<<pa[0])
 for c in ca:x[2-o]&=~(1<<c);x[3-o]&=~(1<<c)
 x[o+1 if k or mv[2] else o]|=1<<pa[-1]
 return tuple(x)
def ev(b,t):
 s=0;c=0
 for o,v,w,m in ((0,100,P,0),(1,300,K,0),(2,-100,P,1),(3,-300,K,1)):
  x=b[o]
  while x:
   l=x&-x;i=l.bit_length()-1;x^=l;s+=v+w[MR[i] if m else i];c+=1
 s=s*(88-c)//64
 return s if t==0 else -s
TT={};ND=[0];LIM=20000;A=Exception
def sr(b,t,d,a,be,p,q):
 ND[0]+=1
 if ND[0]>LIM:raise A
 mv=gen(b,t)
 if not mv:return -99999+p
 if d<=0:
  v=ev(b,t)
  if v>=be or not mv[0][1] or q<=0:return v
  a=max(a,v)
  for m in mv:
   v=-sr(do(b,t,m),1-t,0,-be,-a,p+1,q-1)
   if v>a:a=v
   if a>=be:break
  return a
 e=TT.get((b,t));tt=None
 if e and e[0]>=d:
  if e[1]==0:return e[2]
  if e[1]==1 and e[2]>a:a=e[2]
  if e[1]==2 and e[2]<be:be=e[2]
  if a>=be:return e[2]
  tt=e[3]
 if tt:
  for i,m in enumerate(mv):
   if m[0]==tt:mv.insert(0,mv.pop(i));break
 mv=[m for m in mv if m[1]]+[m for m in mv if not m[1]]
 ao=a;bs=None
 for m in mv:
  v=-sr(do(b,t,m),1-t,d-1,-be,-a,p+1,q)
  if v>a:a=v;bs=m
  if a>=be:break
 TT[(b,t)]=(d,0 if a>ao and a<be else 1 if a>=be else 2,a,bs[0] if bs else None)
 return a
def root(b,t):
 om=gen(b,t)
 if len(om)==1:return om[0]
 best=om[0]
 for d in range(1,8):
  ND[0]=0
  try:
   a=-10**9;bb=best
   for m in om:
    v=-sr(do(b,t,m),1-t,d-1,-10**9,10**9,1,16)
    if v>a:a=v;bb=m
   best=bb
  except A:break
 return best
def post(p,y):
 q=R.Request(U+p,data=json.dumps(y).encode(),headers={"content-type":"application/json"})
 try:
  with R.urlopen(q) as r:return json.load(r)
 except E.HTTPError as ex:raise RuntimeError(f"{p} HTTP {ex.code}")
def choose(g):
 lg=g["legal_moves"]
 if len(lg)==1:return lg[0]
 ch=g["position"].split()[0];b=[0,0,0,0]
 for i,c in enumerate(ch):
  if c!=".":
   b["bBwW".index(c)]|=1<<i
 t=0 if g["colour"]=="black" else 1
 return "".join(nm(s) for s in root(b,t)[0])
while True:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  try:g=post("/move",{"game":g["game"],"move":choose(g)})
  except RuntimeError:g=post("/move",{"game":g["game"],"move":g["legal_moves"][0]})
