import json,os,sys,urllib.request as u
M=100000;K=150;N=20000
D=(1,1,-1,-1);F=(-1,1,-1,1)
S=[];J=[]
for q in range(32):
 r=q>>2;f=(q&3)*2+(r&1);a=[];b=[]
 for d in range(4):
  x=r+D[d];y=f+F[d];a.append(x*4+(y>>1) if 0<=x<8 and 0<=y<8 else -1)
  x+=D[d];y+=F[d];b.append(x*4+(y>>1) if 0<=x<8 and 0<=y<8 else -1)
 S.append(a);J.append(b)
A=(0,0,2,4,7,11,16,0);P=[];Q=[]
for q in range(32):
 r=q>>2;f=(q&3)*2+(r&1);m=A[r]
 if 2<=r<=5 and 2<=f<=5:m+=3
 if f in(0,7):m-=1
 if r==0:m+=8 if f in(2,6)else(4 if f==4 else 0)
 P.append(m);Q.append(3*(min(f,7-f)+min(r,7-r))-6)
def sq(n):return (ord(n[1])-49)*4+((ord(n[0])-97)>>1)
def nm(q):
 r=q>>2;return 'abcdefgh'[(q&3)*2+(r&1)]+str(r+1)
def ps(t):
 p=t.split();b=w=k=0
 for i,c in enumerate(p[0]):
  if c in 'bB':b|=1<<i
  if c in 'wW':w|=1<<i
  if c in 'BW':k|=1<<i
 return b,w,k,0 if p[1]=='b' else 1,int(p[2])
def g(b,w,k,sd):
 u=b if sd==0 else w;t=w if sd==0 else b;o=b|w;v=[];f=0 if sd==0 else 2
 def j(q,kg,a,e,oc,th,tk,st):
  n=0
  for d in range(a,e+1):
   l=J[q][d]
   if l<0 or (oc>>l)&1:continue
   m=S[q][d]
   if not (th>>m)&1:continue
   n=1;x=tk|(1<<m)
   if not kg and (l>=28 if sd==0 else l<4):v.append((st,l,x,1))
   else:j(l,kg,a,e,oc&~(1<<m),th&~(1<<m),x,st)
  if not n and tk:v.append((st,q,tk,0))
 m=u
 while m:
  l=m&-m;q=l.bit_length()-1;m^=l;kg=(k>>q)&1;a=0 if kg else f;e=3 if kg else f+1
  j(q,kg,a,e,o&~(1<<q),t,0,q)
 if v:return v
 m=u
 while m:
  l=m&-m;q=l.bit_length()-1;m^=l;kg=(k>>q)&1;a=0 if kg else f;e=3 if kg else f+1
  for d in range(a,e+1):
   y=S[q][d]
   if y>=0 and not (o>>y)&1:v.append((q,y,0,1 if not kg and (y>=28 if sd==0 else y<4) else 0))
 return v
def mk(b,w,k,sd,mv):
 f,t,c,cr=mv
 if sd==0:return (b&~(1<<f))|(1<<t),w&~c,(k&~c&~(1<<f))|((1<<t) if (k>>f)&1 or cr else 0)
 return b&~c,(w&~(1<<f))|(1<<t),(k&~c&~(1<<f))|((1<<t) if (k>>f)&1 or cr else 0)
def E(b,w,k):
 m=p=0;z=b
 while z:
  l=z&-z;q=l.bit_length()-1;z^=l
  if (k>>q)&1:m+=K;p+=Q[q]
  else:m+=100;p+=P[q]
 z=w
 while z:
  l=z&-z;q=l.bit_length()-1;z^=l;x=31-q
  if (k>>q)&1:m-=K;p-=Q[x]
  else:m-=100;p-=P[x]
 return m+p+m*(24-(b|w).bit_count())//96
T={};n=0
class A(Exception):pass
def s(b,w,k,sd,q,d,a,be,pl):
 global n
 n+=1
 if n>N:raise A
 if q>=40:return 0
 e=T.get((b,w,k,sd));t=None
 if e:
  t=e[3]
  if e[0]>=d:
   if e[2]==1:return e[1]
   if e[2]==2 and e[1]>=be:return e[1]
   if e[2]==3 and e[1]<=a:return e[1]
 m=g(b,w,k,sd)
 if not m:return -M+pl
 if d<=0:
  v=E(b,w,k);v=v if sd==0 else -v
  if v>=be:return be
  a=max(a,v)
  c=[x for x in m if x[2]]
  if not c:return v
  c.sort(key=lambda x:-x[2].bit_count())
  for mv in c:
   nb,nw,nk=mk(b,w,k,sd,mv)
   x=-s(nb,nw,nk,sd^1,0,0,-be,-a,pl+1)
   if x>a:a=x
   if a>=be:break
  return a
 m.sort(key=lambda x:(x!=t,-(x[2].bit_count() if x[2] else 0)))
 best=-M;bm=m[0];al=a
 for mv in m:
  nb,nw,nk=mk(b,w,k,sd,mv)
  x=-s(nb,nw,nk,sd^1,0 if mv[2] else q+1,d-1,-be,-al,pl+1)
  if x>best:best=x;bm=mv
  if best>al:al=best
  if al>=be:break
 fl=3 if best<=a else(2 if best>=be else 1)
 T[(b,w,k,sd)]=(d,best,fl,bm)
 return best
def mt(mv,lg,b,w,k,sd):
 f,t,c,cr=mv
 for x in lg:
  y=[sq(x[i:i+2]) for i in range(0,len(x),2)]
  if y[0]!=f or y[-1]!=t:continue
  z=0
  for a,bb in zip(y,y[1:]):
   ra,rb=a>>2,bb>>2
   if abs(ra-rb)==2:
    fa=(a&3)*2+(ra&1);fb=(bb&3)*2+(rb&1)
    z|=1<<(((ra+rb)//2)*4+(((fa+fb)//2)>>1))
  if z==c:return x
 return lg[0]
def ch(b,w,k,sd,q,lg):
 global n
 m=g(b,w,k,sd)
 if len(m)==1:return mt(m[0],lg,b,w,k,sd)
 bm=m[0];d=2;n=0
 while True:
  try:
   s(b,w,k,sd,q,d,-M,M,0)
   e=T.get((b,w,k,sd))
   if e:bm=e[3]
  except A:break
  d+=2
  if d>64:break
 return mt(bm,lg,b,w,k,sd)
U=os.environ.get('MAKEFUN_ENV_URL') or sys.exit('MAKEFUN_ENV_URL is not set')
def po(p,y):
 r=u.Request(U+p,data=json.dumps(y).encode(),headers={'content-type':'application/json'})
 with u.urlopen(r) as z:return json.load(z)
while True:
 G=po('/game',{})
 if G['status']=='done':break
 while G['status']=='your_move':
  b,w,k,sd,q=ps(G['position'])
  G=po('/move',{'game':G['game'],'move':ch(b,w,k,sd,q,G['legal_moves'])})
