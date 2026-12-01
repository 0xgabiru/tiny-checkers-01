import os,json,urllib.request as u
U=os.environ['MAKEFUN_ENV_URL']
def P(p,o):
 r=u.Request(U+p,data=json.dumps(o).encode())
 return json.load(u.urlopen(r))
S=[];J=[]
for i in range(32):
 r,c=i//4,i%4;f=2*c+(r&1)
 for d in range(4):
  a=1 if d<2 else -1;e=-1 if d%2==0 else 1
  x,y=r+a,f+e;X,Y=r+2*a,f+2*e
  S.append(x*4+(y-(x&1))//2 if 0<=x<8 and 0<=y<8 else -1)
  J.append(X*4+(Y-(X&1))//2 if 0<=X<8 and 0<=Y<8 else -1)
RK=[15<<(4*r) for r in range(8)]
CN=sum(1<<(r*4+c) for r in range(2,6) for c in (1,2))
def nm(i):return chr(97+2*(i&3)+((i>>2)&1))+str((i>>2)+1)
def mv2s(p):return ''.join(nm(i) for i in p)
def parse(t):
 p,s,n=t.split();b=B=w=W=0
 for i,ch in enumerate(p):
  if ch=='b':b|=1<<i
  elif ch=='B':B|=1<<i
  elif ch=='w':w|=1<<i
  elif ch=='W':W|=1<<i
 return b,B,w,W,0 if s=='b' else 1,int(n)
def jp(Q,sd,i,p,c,k):
 b,B,w,W=Q;e=(w,W) if sd==0 else (b,B);o=b|B|w|W;r=[]
 for d in (range(4) if k else (range(2) if sd==0 else range(2,4))):
  m=S[i*4+d];l=J[i*4+d]
  if m<0 or l<0:continue
  if ((e[0]|e[1])>>m)&1 and not (o>>l)&1:
   if sd==0:nb,nB,nw,nW=b,B,w&~(1<<m),W&~(1<<m)
   else:nb,nB,nw,nW=b&~(1<<m),B&~(1<<m),w,W
   if not k and (l>=28 if sd==0 else l<4):r.append((p+(l,),c|(1<<m)))
   else:
    s=jp((nb,nB,nw,nW),sd,l,p+(l,),c|(1<<m),k)
    r+=s if s else [(p+(l,),c|(1<<m))]
 return r
def gen(b,B,w,W,sd):
 om,ok=(b,B) if sd==0 else (w,W);o=b|B|w|W;C=[];Q=[];q=om|ok
 while q:
  x=q&-q;i=x.bit_length()-1;q^=x
  k=((B if sd==0 else W)>>i)&1
  Q2=(b&~x,B&~x,w,W) if sd==0 else (b,B,w&~x,W&~x)
  C+=jp(Q2,sd,i,(i,),0,k)
  for d in (range(4) if k else (range(2) if sd==0 else range(2,4))):
   s1=S[i*4+d]
   if s1>=0 and not (o>>s1)&1:Q.append(((i,s1),0))
 return C if C else Q
def ap(b,B,w,W,sd,m):
 p,c=m;a=p[0];z=p[-1]
 if sd==0:
  nb,nB=b&~(1<<a),B&~(1<<a);nw,nW=w&~c,W&~c
  if (B>>a)&1 or z>=28:nB|=1<<z
  else:nb|=1<<z
  return nb,nB,nw,nW,1
 nw,nW=w&~(1<<a),W&~(1<<a);nb,nB=b&~c,B&~c
 if (W>>a)&1 or z<4:nW|=1<<z
 else:nw|=1<<z
 return nb,nB,nw,nW,0
def ev(b,B,w,W):
 s=(b.bit_count()-w.bit_count())*100+(B.bit_count()-W.bit_count())*290
 for r,v in((0,4),(4,6),(5,14),(6,22)):s+=(b&RK[r]).bit_count()*v-(w&RK[7-r]).bit_count()*v
 s+=((b&CN).bit_count()-(w&CN).bit_count())*3
 return s
N=[0];TT={};LIM=20000
class Bud(Exception):pass
def qs(b,B,w,W,sd,nc,al,be,pl):
 N[0]+=1
 if N[0]>LIM:raise Bud
 v=ev(b,B,w,W)
 if sd:v=-v
 if v>=be:return be
 if v>al:al=v
 for m in [m for m in gen(b,B,w,W,sd) if m[1]]:
  nb,nB,nw,nW,ns=ap(b,B,w,W,sd,m)
  x=-qs(nb,nB,nw,nW,ns,0,-be,-al,pl+1)
  if x>al:al=x
  if al>=be:return be
 return al
def sr(b,B,w,W,sd,nc,dp,al,be,pl):
 N[0]+=1
 if N[0]>LIM:raise Bud
 if nc>=40:return 0
 k=(b,B,w,W,sd);e=TT.get(k)
 if e and e[0]>=dp:
  if e[2]==0:return e[1]
  if e[2]==1 and e[1]>=be:return e[1]
  if e[2]==2 and e[1]<=al:return e[1]
 ms=gen(b,B,w,W,sd)
 if not ms:return -99999+pl
 if dp<=0:return qs(b,B,w,W,sd,nc,al,be,pl)
 tm=e[3] if e else None
 ms.sort(key=lambda m:-(10000*(m==tm)+m[1].bit_count()*100))
 ao=al;bv=-10**9;bm=None
 for m in ms:
  nb,nB,nw,nW,ns=ap(b,B,w,W,sd,m)
  v=-sr(nb,nB,nw,nW,ns,0 if m[1] else nc+1,dp-1,-be,-al,pl+1)
  if v>bv:bv=v;bm=m
  if v>al:al=v
  if al>=be:break
 TT[k]=(dp,bv,1 if bv>=be else (2 if bv<=ao else 0),bm)
 return bv
def rt(b,B,w,W,sd,nc):
 ms=gen(b,B,w,W,sd)
 if len(ms)==1:return ms[0]
 N[0]=0;bm=ms[0]
 for dp in range(2,13):
  try:
   al=-10**9;best=None
   for m in ms:
    nb,nB,nw,nW,ns=ap(b,B,w,W,sd,m)
    v=-sr(nb,nB,nw,nW,ns,0 if m[1] else nc+1,dp-1,-10**9,-al,1)
    if v>al:al=v;best=m
   bm=best;ms.remove(best);ms.insert(0,best)
  except Bud:break
 return bm
if __name__=='__main__':
 while 1:
  g=P('/game',{})
  if g.get('status')=='done':break
  while g.get('status')=='your_move':
   b,B,w,W,sd,nc=parse(g['position']);m=rt(b,B,w,W,sd,nc);s=mv2s(m[0])
   if s not in g.get('legal_moves',[]):s=g['legal_moves'][0]
   g=P('/move',{'game':g['game'],'move':s})
