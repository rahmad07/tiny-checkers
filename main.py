import json,os,sys,urllib.request as u
U=os.environ.get("MAKEFUN_ENV_URL") or sys.exit("no env")
D=((-1,1),(1,1),(-1,-1),(1,-1))
def nb(i,df,dr,k):
 f=(i%4)*2+(i//4)%2;r=i//4;x=f+k*df;y=r+k*dr
 return y*4+x//2 if 0<=x<8 and 0<=y<8 and x%2==y%2 else -1
S=tuple(tuple(nb(i,a,b,1) for a,b in D) for i in range(32))
J=tuple(tuple(nb(i,a,b,2) for a,b in D) for i in range(32))
Y=["abcdefgh"[(i%4)*2+(i//4)%2]+str(i//4+1) for i in range(32)]
A=(0,0,2,4,7,11,16,0)
M=[];K=[]
for i in range(32):
 f=(i%4)*2+(i//4)%2;r=i//4
 M.append(A[r]+(3 if 2<=r<=5 and 2<=f<=5 else 0)-(f in(0,7))+(8 if r==0 and f in(2,6) else 4 if r==0 and f==4 else 0))
 K.append(3*(min(f,7-f)+min(r,7-r))-6)
N=[0];B=[12000];T={}
class X(Exception):pass
def E(a,b,c,d,s):
 t=p=0
 for m,v,P,g in((a,100,M,1),(b,130,K,1),(c,100,M,-1),(d,130,K,-1)):
  while m:
   x=m&-m;q=x.bit_length()-1;m^=x;t+=g*v;p+=g*P[q if g>0 else 31-q]
 n=bin(a|b|c|d).count("1");v=t+p+int(t*(24-n)/96)
 return v if s==0 else -v
def G(a,b,c,d,s):
 if s==0:u,v,w=a|b,c|d,b
 else:u,v,w=c|d,a|b,d
 o=u|v;R=[]
 def H(cur,ph,cp,oo,tt,dr,kg):
  j=0
  for q in dr:
   l=J[cur][q]
   if l<0 or oo>>l&1:continue
   m=S[cur][q]
   if not tt>>m&1:continue
   j=1;z=1<<m
   if not kg and l//4==(7 if s==0 else 0):R.append((ph+(l,),cp|z,1))
   else:H(l,ph+(l,),cp|z,oo&~z,tt&~z,dr,kg)
  if not j and cp:R.append((ph,cp,0))
 z=u
 while z:
  x=z&-z;q=x.bit_length()-1;z^=x;k=w>>q&1
  H(q,(q,),0,o^(1<<q),v,(0,1,2,3) if k else((0,1) if s==0 else(2,3)),k)
 if R:return R
 z=u
 while z:
  x=z&-z;q=x.bit_length()-1;z^=x;k=w>>q&1
  for q2 in((0,1,2,3) if k else((0,1) if s==0 else(2,3))):
   t=S[q][q2]
   if t>=0 and not o>>t&1:R.append(((q,t),0,1 if not k and t//4==(7 if s==0 else 0) else 0))
 return R
def V(a,b,c,d,s,mv):
 p,cp,cr=mv;x,y=p[0],p[-1]
 if s==0:
  k=b>>x&1;a&=~(1<<x);b&=~(1<<x)
  if k or cr:b|=1<<y
  else:a|=1<<y
  c&=~cp;d&=~cp
 else:
  k=d>>x&1;c&=~(1<<x);d&=~(1<<x)
  if k or cr:d|=1<<y
  else:c|=1<<y
  a&=~cp;b&=~cp
 return a,b,c,d
def F(a,b,c,d,s,dp,al,be):
 N[0]+=1
 if N[0]>B[0]:raise X
 if dp<=0:
  v=E(a,b,c,d,s)
  if v>=be:return be
  if v>al:al=v
  for mv in G(a,b,c,d,s):
   if mv[1]:
    n2=V(a,b,c,d,s,mv);w=-F(n2[0],n2[1],n2[2],n2[3],1-s,0,-be,-al)
    if w>=be:return be
    if w>al:al=w
  return al
 k=(a,b,c,d,s);e=T.get(k);ao=al
 if e and e[0]>=dp:
  _,v,f,tm=e
  if f==0:return v
  if f==1 and v>=be:return be
  if f==2 and v<=al:return v
 mv=G(a,b,c,d,s)
 if not mv:return -100000-dp
 mv.sort(key=lambda m:(-bin(m[1]).count("1"),not m[2]))
 if e and e[3] is not None and e[3] in mv:mv.remove(e[3]);mv.insert(0,e[3])
 bs=-10**9;bm2=None
 for m in mv:
  n2=V(a,b,c,d,s,m);w=-F(n2[0],n2[1],n2[2],n2[3],1-s,dp-1,-be,-al)
  if w>bs:bs=w;bm2=m
  if w>al:al=w
  if al>=be:break
 f=2 if bs<=ao else(1 if bs>=be else 0)
 if len(T)<200000:T[k]=(dp,bs,f,bm2)
 return bs
def R(a,b,c,d,s):
 mv=G(a,b,c,d,s)
 if len(mv)==1:return mv[0]
 bs=mv[0];dp=2
 while dp<40:
  N[0]=0
  try:
   cb=None;cs=-10**9;al=-10**9
   for m in sorted(mv,key=lambda z:z!=bs):
    n2=V(a,b,c,d,s,m);w=-F(n2[0],n2[1],n2[2],n2[3],1-s,dp-1,-10**9,-al)
    if w>cs:cs=w;cb=m
    if w>al:al=w
   bs=cb;dp+=2
  except X:break
 return bs
def Q(p,b):
 q=u.Request(U+p,data=json.dumps(b).encode(),headers={"content-type":"application/json"})
 for _ in range(3):
  try:
   with u.urlopen(q) as r:return json.load(r)
  except Exception:pass
 return None
def L(p):
 s=p.split();a=b=c=d=0
 for i,ch in enumerate(s[0]):
  if ch=="b":a|=1<<i
  elif ch=="B":b|=1<<i
  elif ch=="w":c|=1<<i
  elif ch=="W":d|=1<<i
 return a,b,c,d,0 if s[1]=="b" else 1
while 1:
 g=Q("/game",{})
 if not g or g.get("status")=="done":break
 while g.get("status")=="your_move":
  try:
   a,b,c,d,s=L(g["position"]);m=R(a,b,c,d,s);v="".join(Y[i] for i in m[0])
   if v not in g["legal_moves"]:v=g["legal_moves"][0]
  except Exception:v=g["legal_moves"][0]
  h=Q("/move",{"game":g["game"],"move":v})
  if not h:break
  g=h
