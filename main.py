import json,os,sys,urllib.request as Q
E=os.environ["MAKEFUN_ENV_URL"]
F="abcdefgh"
N=[F[(i&3)*2+(i>>2&1)]+str(i//4+1)for i in range(32)]
S=[];J=[]
for i in range(32):
 r=i//4;f=(i&3)*2+(r&1);a=[];b=[]
 for d,e in((1,-1),(1,1),(-1,-1),(-1,1)):
  p=r+d;q=f+e;a.append(p*4+(q-(p&1))//2 if 0<=p<8 and 0<=q<8 else -1)
  p=r+2*d;q=f+2*e;b.append(p*4+(q-(p&1))//2 if 0<=p<8 and 0<=q<8 else -1)
 S.append(a);J.append(b)
P=[];K=[]
for i in range(32):
 r=i//4;f=(i&3)*2+(r&1)
 P.append((0,4,8,12,17,22,28,0)[r]+6*(r==0))
 K.append(4*(2<=r<6 and 2<=f<6))
B=10000
H=[0]*1024
T={}
C=[0]
class A(Exception):pass
def p(s):
 s=s.split()
 b=[0]*4
 for i,c in enumerate(s[0]):
  if c!='.':b['bBwW'.index(c)]|=1<<i
 return b+[0 if s[1]=='b' else 1,int(s[2])]
def y(D,ca):
 return sum(3 if(D[3] if D[4]==0 else D[1])>>c&1 else 1 for c in ca)
def g(D):
 bm,bk,wm,wk,sd,nc=D
 if sd:om,ok,em,ek=wm,wk,bm,bk;ds=(2,3)
 else:om,ok,em,ek=bm,bk,wm,wk;ds=(0,1)
 cr=7*(sd==0)
 own=om|ok;opp=em|ek;oc=own|opp;out=[]
 def j(s,oc,op,pa,ca,mn):
  f=0
  for d in((0,1,2,3) if not mn else ds):
   o=S[s][d];t=J[s][d]
   if t>=0 and op>>o&1 and not oc>>t&1:
    f=1
    if mn and t//4==cr:out.append((pa+(t,),ca+(o,)))
    else:j(t,(oc^(1<<o)^(1<<s))|(1<<t),op^(1<<o),pa+(t,),ca+(o,),mn)
  if not f and len(pa)>1:out.append((pa,ca))
 b=own
 while b:
  l=b&-b;s=l.bit_length()-1;b^=l
  j(s,oc,opp,(s,),(),not ok>>s&1)
 if out:return out
 ms=[]
 b=own
 while b:
  l=b&-b;s=l.bit_length()-1;b^=l
  for d in((0,1,2,3) if ok>>s&1 else ds):
   t=S[s][d]
   if t>=0 and not oc>>t&1:ms.append(((s,t),()))
 return ms
def m(D,v):
 bm,bk,wm,wk,sd,nc=D;pa,ca=v;s=pa[0];e=pa[-1]
 if sd:om,ok,em,ek=wm,wk,bm,bk
 else:om,ok,em,ek=bm,bk,wm,wk
 mn=not ok>>s&1
 if mn:
  om^=1<<s
  if e//4==7*(sd==0):ok|=1<<e
  else:om|=1<<e
 else:ok^=1<<s;ok|=1<<e
 for c in ca:
  if em>>c&1:em^=1<<c
  else:ek^=1<<c
 q=0 if ca else nc+1
 return (om,ok,em,ek,1,q) if sd==0 else (em,ek,om,ok,0,q)
def v(D):
 s=0
 for k in range(4):
  b=D[k];t=(P,K)[k%2];g=28*(k>1);u=1-2*(k>1);w=100+100*(k%2)
  while b:
   l=b&-b;s+=u*(w+t[(l.bit_length()-1)^g]);b^=l
 s=s*(72-(D[0]|D[1]|D[2]|D[3]).bit_count())//48
 return s if D[4]==0 else -s
def q(D,al,be):
 C[0]+=1
 if C[0]>B:raise A
 ms=g(D)
 if not ms:return -10000
 s=v(D)
 if s>=be:return be
 if s>al:al=s
 if not ms[0][1]:return al
 ms.sort(key=lambda z:-y(D,z[1]))
 for z in ms:
  x=-q(m(D,z),-be,-al)
  if x>al:
   al=x
   if al>=be:break
 return al
def r(D,al,be,de):
 C[0]+=1
 if C[0]>B:raise A
 if D[5]>=40:return 0
 k=D[0]|D[1]<<32|D[2]<<64|D[3]<<96|D[4]<<128|D[5]<<129
 e=T.get(k)
 if e and e[0]>=de:
  _,x,fl=e
  if fl==0:return x
  if fl==1 and x>al:al=x
  elif fl==2 and x<be:be=x
  if al>=be:return x
 if de<=0:return q(D,al,be)
 ms=g(D)
 if not ms:return -10000-de
 def o(z):
  pa,ca=z
  if ca:return 1000+y(D,ca)
  return H[pa[0]*32+pa[-1]]
 ms.sort(key=o,reverse=True)
 b=-10**9;oa=al
 for z in ms:
  x=-r(m(D,z),-be,-al,de-1)
  if x>b:b=x
  if x>al:
   al=x
   if al>=be:
    H[z[0][0]*32+z[0][-1]]+=de*de
    break
 fl=0 if b>oa and b<be else 1 if b>=be else 2
 T[k]=(de,b,fl)
 return b
def c(po,le):
 D=p(po)
 if len(le)==1:return le[0]
 rt=[]
 for mv in le:
  pa=tuple(N.index(mv[i:i+2])for i in range(0,len(mv),2))
  ca=[]
  for a,b in zip(pa,pa[1:]):
   if abs(a//4-b//4)==2:
    k=(a//4+b//4)//2;f=((a&3)*2+(a//4&1)+(b&3)*2+(b//4&1))//2
    ca.append(k*4+(f-(k&1))//2)
  rt.append((pa,tuple(ca)))
 bs=le[0]
 C[0]=0;T.clear()
 for de in range(1,65):
  try:
   al=-10**9;be=10**9;bb=None
   for z in rt:
    x=-r(m(D,z),-be,-al,de-1)
    if x>al:al=x;bb=z
   bs=''.join(N[x]for x in bb[0])
   rt.remove(bb);rt.insert(0,bb)
  except A:break
 return bs
def u(p,bo):
 q=Q.Request(E+p,data=json.dumps(bo).encode(),headers={"content-type":"application/json"})
 try:
  with Q.urlopen(q)as r:return json.load(r)
 except Exception as e:sys.exit(e)
while 1:
 G=u("/game",{})
 if G["status"]=="done":break
 while G["status"]=="your_move":
  G=u("/move",{"game":G["game"],"move":c(G["position"],G["legal_moves"])})
