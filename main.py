import json,os,sys,urllib.request as u
U=os.environ.get("MAKEFUN_ENV_URL") or sys.exit()
D=((-1,1),(1,1),(-1,-1),(1,-1))
def nb(i,df,dr,k):
 f=(i%4)*2+(i//4)%2;r=i//4;x=f+k*df;y=r+k*dr
 return y*4+x//2 if 0<=x<8 and 0<=y<8 and x%2==y%2 else -1
S=tuple(tuple(nb(i,a,b,1) for a,b in D) for i in range(32))
J=tuple(tuple(nb(i,a,b,2) for a,b in D) for i in range(32))
Y=["abcdefgh"[(i%4)*2+(i//4)%2]+str(i//4+1) for i in range(32)]
M=(-1,8,4,8,0,0,0,-1,1,5,5,2,4,7,7,3,6,10,10,7,11,14,14,10,15,16,16,16,0,0,0,-1)
K=(-6,0,3,-3,0,6,3,-3,0,6,9,3,6,12,9,3,3,9,12,6,3,9,6,0,-3,3,6,0,-3,3,0,-6)
N=[0];B=[20000];T={};K1=[0]*64;K2=[0]*64
class X(Exception):pass
def E(a,b,c,d,s):
 t=p=0
 for m,v,P,g in((a,100,M,1),(b,130,K,1),(c,100,M,-1),(d,130,K,-1)):
  while m:
   x=m&-m;q=x.bit_length()-1;m^=x;t+=g*v;p+=g*P[q if g>0 else 31-q]
 n=(a|b|c|d).bit_count();v=t+p+t*(24-n)//96
 return v if s==0 else -v
def G(a,b,c,d,s):
 if s==0:u,v,w=a|b,c|d,b
 else:u,v,w=c|d,a|b,d
 o=u|v;R=[];cr=7 if s==0 else 0;dr0=(0,1) if s==0 else(2,3)
 def C(q,cd,ln,cp,oo,tt,dr,kg):
  j=0
  for d in dr:
   l=J[q][d]
   if l<0 or oo>>l&1:continue
   m=S[q][d]
   if not tt>>m&1:continue
   j=1;z=1<<m;e=cd|l<<5*ln
   if not kg and l//4==cr:R.append((ln+1)<<111|1<<102|(cp|z)<<70|e|l<<106)
   else:C(l,e,ln+1,cp|z,oo&~z,tt&~z,dr,kg)
  if not j and cp:R.append(ln<<111|cp<<70|cd|q<<106)
 z=u
 while z:
  x=z&-z;q=x.bit_length()-1;z^=x;k=w>>q&1
  C(q,q,1,0,o^(1<<q),v,(0,1,2,3) if k else dr0,k)
 if R:return R
 z=u
 while z:
  x=z&-z;q=x.bit_length()-1;z^=x;k=w>>q&1
  for d in((0,1,2,3) if k else dr0):
   t=S[q][d]
   if t>=0 and not o>>t&1:R.append(2<<111|(1 if not k and t//4==cr else 0)<<102|q|t<<5|t<<106)
 return R
def V(a,b,c,d,s,mv):
 f=mv&31;t=mv>>106&31;p=mv>>70&0xFFFFFFFF;r=mv>>102&1
 if s==0:
  k=b>>f&1;a&=~(1<<f);b&=~(1<<f)
  if k or r:b|=1<<t
  else:a|=1<<t
  c&=~p;d&=~p
 else:
  k=d>>f&1;c&=~(1<<f);d&=~(1<<f)
  if k or r:d|=1<<t
  else:c|=1<<t
  a&=~p;b&=~p
 return a,b,c,d
def F(a,b,c,d,s,dp,al,be):
 N[0]+=1
 if N[0]>B[0]:raise X
 if dp<=0:
  v=E(a,b,c,d,s)
  if v>=be:return be
  if v>al:al=v
  mv=[m for m in G(a,b,c,d,s) if m>>70&0xFFFFFFFF]
  mv.sort(key=lambda m:-((m>>70)&0xFFFFFFFF).bit_count())
  for m in mv:
   n2=V(a,b,c,d,s,m);w=-F(n2[0],n2[1],n2[2],n2[3],1-s,0,-be,-al)
   if w>=be:return be
   if w>al:al=w
  return al
 k=a|b<<32|c<<64|d<<96|s<<128;e=T.get(k);ao=al;tm=0
 if e:
  tm=e[3]
  if e[0]>=dp:
   _,v,f,_=e
   if f==0:return v
   if f==1 and v>=be:return be
   if f==2 and v<=al:return v
 mv=G(a,b,c,d,s)
 if not mv:return -100000-dp
 mv.sort(key=lambda m:-(((m>>70)&0xFFFFFFFF).bit_count()*1000+500*(m>>102&1)+(100000 if m==tm else 400 if m==K1[dp] or m==K2[dp] else 0)))
 bs=-10**9;bm2=0
 for m in mv:
  n2=V(a,b,c,d,s,m);w=-F(n2[0],n2[1],n2[2],n2[3],1-s,dp-1,-be,-al)
  if w>bs:bs=w;bm2=m
  if w>al:al=w
  if al>=be:
   if not m>>70&0xFFFFFFFF:
    if K1[dp]!=m:K2[dp]=K1[dp];K1[dp]=m
   break
 f=2 if bs<=ao else(1 if bs>=be else 0)
 if len(T)<300000:T[k]=(dp,bs,f,bm2)
 return bs
def R(a,b,c,d,s):
 mv=G(a,b,c,d,s)
 if len(mv)==1:return mv[0]
 bs=mv[0];dp=2
 while dp<40:
  N[0]=0
  try:
   cb=0;cs=-10**9;al=-10**9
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
   a,b,c,d,s=L(g["position"]);m=R(a,b,c,d,s);v="".join(Y[m>>5*i&31] for i in range(m>>111))
   if v not in g["legal_moves"]:v=g["legal_moves"][0]
  except Exception:v=g["legal_moves"][0]
  h=Q("/move",{"game":g["game"],"move":v})
  if not h:break
  g=h
