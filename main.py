import json,os,http.client as H
U=os.environ.get("MAKEFUN_ENV_URL") or exit()
h,p=U[7:].split(":");C=H.HTTPConnection(h,int(p))
F="abcdefgh";R=range(32)
A=[[(r+a)*4+((f+b)>>1) if 0<=r+a<8 and 0<=f+b<8 else -1 for a,b in((1,-1),(1,1),(-1,-1),(-1,1))]for s in R for r,f in[(s//4,(s%4)*2+(s//4&1))]]
PM=[[0,3,6,10,15,21,28,0][s//4]+(3 if s%4 in(1,2)else-2)+(6*(s<4))for s in R]
PK=[6-abs(s//4-3)-abs(s%4*2+(s//4&1)-3)for s in R]
NB=14000;TT={};ND=[0];KI=[0]*96;RB=[0]
class AB(Exception):pass
def ev(bm,bk,wm,wk):
 s=0
 for b,v,T,g,M in((bm,1,PM,1,0),(bk,2,PK,1,0),(wm,1,PM,-1,1),(wk,2,PK,-1,1)):
  while b:
   t=b&-b;b^=t;i=t.bit_length()-1;s+=g*(100*v+T[(7-i//4)*4+i%4 if M else i])
 a,b2,c,d2=map(int.bit_count,(bm,bk,wm,wk))
 m=100*(a-c)+200*(b2-d2);n=a+b2+c+d2
 return s+m*(24-n)//48
def jp(s,om,ok,em,ek,oc,eo,pa,ca,kg,sd,cp):
 f=0
 for d in (range(4) if kg else (range(2) if sd==0 else range(2,4))):
  m=A[s][d];l=A[m][d] if m>=0 else -1
  if m>=0 and l>=0 and (eo>>m)&1 and not (oc>>l)&1:
   f=1;u=~(1<<s);w=~(1<<m);no=oc&u&w|(1<<l);ne=eo&w
   o2=om&u;o3=ok&u;n2=em&w;n3=ek&w
   cr=l>=28 if sd==0 else l<4
   if kg:o3|=1<<l
   elif cr:cp.append((pa+(l,),ca+(m,)));continue
   else:o2|=1<<l
   jp(l,o2,o3,n2,n3,no,ne,pa+(l,),ca+(m,),kg or cr,sd,cp)
 if not f and ca:cp.append((pa,ca))
def gen(bm,bk,wm,wk,sd):
 if sd:bm,bk,wm,wk=wm,wk,bm,bk
 om,ok,em,ek=bm,bk,wm,wk;oc=bm|bk|wm|wk;eo=em|ek;cp=[]
 q=om|ok
 while q:
  t=q&-q;q^=t;s=t.bit_length()-1;jp(s,om,ok,em,ek,oc,eo,(s,),(),(ok>>s)&1,sd,cp)
 if cp:return cp
 mv=[];q=om|ok
 while q:
  t=q&-q;q^=t;s=t.bit_length()-1;kg=(ok>>s)&1
  for d in (range(4) if kg else (range(2) if sd==0 else range(2,4))):
   m=A[s][d]
   if m>=0 and not (oc>>m)&1:mv.append(((s,m),()))
 return mv
def ap(bm,bk,wm,wk,sd,pa,ca):
 if sd:bm,bk,wm,wk=wm,wk,bm,bk
 f=pa[0];t=pa[-1];k=(bk>>f)&1;bm&=~(1<<f);bk&=~(1<<f)
 for c in ca:wm&=~(1<<c);wk&=~(1<<c)
 if k or t>=28 and sd==0 or t<4 and sd==1:bk|=1<<t
 else:bm|=1<<t
 return (wm,wk,bm,bk) if sd else (bm,bk,wm,wk)
def order(mv,tm,ply):
 return sorted(mv,key=lambda m:-(1200*len(m[1])+(10**7 if m[0]==tm else 9000 if m[0][0]*32+m[0][-1]==KI[ply] else 0)))
def sr(bm,bk,wm,wk,sd,d,a,b,nc,ply):
 ND[0]+=1
 if ND[0]>NB:raise AB
 if len(TT)>5e5:TT.clear()
 if nc>=40:return 0
 k=(bm,bk,wm,wk,sd,nc);e=TT.get(k);tm=None
 if e and e[0]>=d:
  if e[2]==0:return e[1]
  if e[2]==1:a=max(a,e[1])
  elif e[2]==2:b=min(b,e[1])
  if a>=b:return e[1]
  tm=e[3]
 mv=gen(bm,bk,wm,wk,sd)
 if not mv:return -10**5+ply
 if d<=0:
  v=ev(bm,bk,wm,wk)
  if sd:v=-v
  if v>=b:return b
  if v>a:a=v
  if not mv[0][1]:return a
  for pa,ca in order(mv,None,ply):
   q=ap(bm,bk,wm,wk,sd,pa,ca);v=-sr(q[0],q[1],q[2],q[3],1-sd,d-1,-b,-a,0,ply+1)
   if v>=b:return b
   if v>a:a=v
  return a
 ao=a;best=None
 for pa,ca in order(mv,tm,ply):
  q=ap(bm,bk,wm,wk,sd,pa,ca);v=-sr(q[0],q[1],q[2],q[3],1-sd,d-1,-b,-a,0 if ca else nc+1,ply+1)
  if v>a:
   a=v;best=(pa,ca)
   if a>=b:break
 if best:KI[ply]=best[0][0]*32+best[0][-1];RB[0]=best if ply==0 else RB[0]
 TT[k]=(d,a,2 if a<=ao else 1 if a>=b else 0,best[0] if best else None)
 return a
def choose(bm,bk,wm,wk,sd,nc):
 mv=gen(bm,bk,wm,wk,sd)
 if not mv:return ((),())
 if len(mv)==1:return mv[0]
 best=mv[0];d=1
 while d<=40:
  ND[0]=0;RB[0]=0
  try:
   sr(bm,bk,wm,wk,sd,d,-10**6,10**6,nc,0)
   if RB[0]:best=RB[0]
   d+=1
  except AB:break
 return best
def post(p,b):
 global C
 try:
  C.request("POST",p,b);r=C.getresponse()
  return {"status":"err"} if r.status>=400 else json.loads(r.read())
 except Exception:
  C=H.HTTPConnection(h,int(p));return {"status":"err"}
while True:
 g=post("/game","{}")
 if g.get("status")=="done":break
 while g.get("status")=="your_move":
  s,sd,nc=g["position"].split();Z=[0]*4
  for i,ch in enumerate(s):
   if ch!='.':Z['bBwW'.index(ch)]|=1<<i
  bm,bk,wm,wk=Z;sd=0 if sd=='b' else 1;nc=int(nc)
  mv=choose(bm,bk,wm,wk,sd,nc)
  m="".join(F[x%4*2+(x//4&1)]+str(x//4+1) for x in mv[0])
  if m not in g["legal_moves"]:m=g["legal_moves"][0]
  g=post("/move",'{"game":%d,"move":"%s"}'%(g["game"],m))
