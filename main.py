import json,os,sys,urllib.request
U=os.environ.get("MAKEFUN_ENV_URL") or sys.exit("no env")
F="abcdefgh"
D=[]
for s in range(32):
 r=s//4;f=(s%4)*2+r%2;d=[]
 for a,b in((1,1),(1,-1),(-1,1),(-1,-1)):
  r2=r+a;f2=f+b
  if 0<=r2<8 and 0<=f2<8:
   m=r2*4+(f2-r2%2)//2;r3=r+2*a;f3=f+2*b
   d.append((m,r3*4+(f3-r3%2)//2 if 0<=r3<8 and 0<=f3<8 else -1))
 D.append(tuple(d))
T={};H={};K=[[]for _ in range(128)];N=[0];LIM=10000;INF=99999
class C(Exception):pass
def cap(B,s,p,g,pa,cp):
 r=[]
 for m,l in D[s]:
  if l>=0 and B[m]*g<0 and B[l]==0 and (abs(p)==2 or m//4-s//4==g):
   v=B[m];B[m]=0;B[s]=0;B[l]=p;q=p
   if abs(p)==1 and l//4==(7 if g>0 else 0):q=2*g;B[l]=q
   if q!=p:r.append((pa+(l,),cp+((m,v),)))
   else:
    x=cap(B,l,q,g,pa+(l,),cp+((m,v),));r+=x if x else [(pa+(l,),cp+((m,v),))]
   B[m]=v;B[s]=p;B[l]=0
 return r
def gen(B,g):
 c=[];m=[]
 for s,p in enumerate(B):
  if p*g>0:
   x=cap(B,s,p,g,(s,),())
   if x:c+=x
   else:
    for t,l in D[s]:
     if B[t]==0 and (abs(p)==2 or t//4-s//4==g):m.append(((s,t),()))
 return c if c else m
def do(B,m,g):
 o=B[m[0][0]];B[m[0][0]]=0
 for q,v in m[1]:B[q]=0
 p=o
 if abs(o)==1 and m[0][-1]//4==(7 if g>0 else 0):p=2*g
 B[m[0][-1]]=p;return o
def un(B,m,o):
 B[m[0][-1]]=0
 for q,v in m[1]:B[q]=v
 B[m[0][0]]=o
def ev(B,g):
 s=0;t=0;n=0
 for i,p in enumerate(B):
  if p:
   n+=1;a=abs(p);r=i//4;f=(i%4)*2+r%2;w=100 if a==1 else 300;v=w
   if a==1:v+=(r*14 if p>0 else (7-r)*14)+(16 if (p>0 and r==0) or (p<0 and r==7) else 0)+(8 if 3<=f<=4 and 2<=r<=5 else 0)
   elif 2<=f<=5 and 2<=r<=5:v+=8
   s+=v if p>0 else -v;t+=w if p>0 else -w
 return (s+t*(24-n)//24)*g
def srch(B,g,d,a,b,pl):
 N[0]+=1
 if N[0]>LIM:raise C
 ms=gen(B,g)
 if not ms:return -INF+pl
 if d<=0 and not ms[0][1]:return ev(B,g)+2*len(ms)
 k=(tuple(B),g);e=T.get(k)
 if e and e[0]>=d:
  if e[2]==0:return e[1]
  if e[2]==1:a=max(a,e[1])
  elif e[2]==2:b=min(b,e[1])
  if a>=b:return e[1]
 bm=e[3] if e else None;kl=K[pl]
 ms.sort(key=lambda m:(m!=bm,-len(m[1]),m not in kl,-H.get(m[0][0]*32+m[0][-1],0)))
 o=a;best=ms[0]
 for j,m in enumerate(ms):
  x=do(B,m,g)
  try:
   if j==0:v=-srch(B,-g,d-1,-b,-a,pl+1)
   else:
    v=-srch(B,-g,d-1,-a-1,-a,pl+1)
    if a<v<b:v=-srch(B,-g,d-1,-b,-a,pl+1)
  except C:un(B,m,x);raise
  un(B,m,x)
  if v>a:a=v;best=m
  if a>=b:
   if not m[1]:
    if m not in kl:K[pl]=[m]+kl[:1]
    h=m[0][0]*32+m[0][-1];H[h]=H.get(h,0)+d*d
   break
 if len(T)>200000:T.clear()
 T[k]=(d,a,1 if a>=b else 2 if a<=o else 0,best)
 return a
def root(B,g):
 ms=gen(B,g)
 if len(ms)==1:return ms[0]
 best=ms[0]
 for d in range(1,40):
  N[0]=0
  try:
   a=-INF;bb=None
   for j,m in enumerate(ms):
    x=do(B,m,g)
    try:
     v=-srch(B,-g,d-1,-INF,-a,1) if j==0 else -srch(B,-g,d-1,-a-1,-a,1)
     if j and a<v:v=-srch(B,-g,d-1,-INF,-a,1)
    except C:un(B,m,x);raise
    un(B,m,x)
    if v>a:a=v;bb=m
   best=bb;ms.remove(bb);ms.insert(0,bb)
  except C:break
 return best
def post(p,b):
 q=urllib.request.Request(U+p,data=json.dumps(b).encode(),headers={"content-type":"application/json"})
 try:
  with urllib.request.urlopen(q) as r:return json.load(r)
 except urllib.error.HTTPError as e:sys.exit(f"{p}: HTTP {e.code}")
def parse(t):
 z=t.split();B=[0]*32
 for i,c in enumerate(z[0]):B[i]={'b':1,'B':2,'w':-1,'W':-2}.get(c,0)
 return B,1 if z[1]=='b' else -1
def mstr(m):return ''.join(F[(s%4)*2+(s//4)%2]+str(s//4+1) for s in m[0])
def choose(pos,legal):
 B,g=parse(pos);s=mstr(root(B,g))
 return s if s in legal else legal[0]
def main():
 while True:
  gm=post("/game",{})
  if gm["status"]=="done":break
  while gm["status"]=="your_move":
   gm=post("/move",{"game":gm["game"],"move":choose(gm["position"],gm["legal_moves"])})
  print(f"game {gm['game']}: {gm['outcome']} by {gm['reason']}",file=sys.stderr)
 print("done",gm.get("wins"),gm.get("draws"),gm.get("losses"),file=sys.stderr)
if __name__=="__main__":main()
