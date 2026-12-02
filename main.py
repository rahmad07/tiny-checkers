import json,os,urllib.request as u
E=os.environ["MAKEFUN_ENV_URL"]
S=[];J=[];PM=[]
for s in range(32):
 r=s//4;f=2*(s%4)+r%2;a=[];b=[]
 for x,y in((1,-1),(1,1),(-1,-1),(-1,1)):
  p=r+x;q=f+y
  if 0<=p<8 and 0<=q<8:
   t=p*4+(q-p%2)//2;a.append(t)
   p+=x;q+=y
   if 0<=p<8 and 0<=q<8:b.append((t,p*4+(q-p%2)//2))
 S.append(tuple(a));J.append(tuple(b))
 PM.append(3*r+4*(r==0))
VM=tuple(100+x for x in PM)
def jp(s,oc,fo,kg,d):
 o=[]
 for mid,ld in J[s]:
  if fo>>mid&1 and oc>>ld&1==0 and (kg or (ld//4-s//4)*d>0):
   if not kg and ld//4 in(0,7):o.append(((s,ld),1<<mid))
   else:
    e=jp(ld,oc^(1<<mid)^(1<<s)^(1<<ld),fo^1<<mid,kg,d)
    o+=[((s,)+p,c|1<<mid)for p,c in e]if e else[((s,ld),1<<mid)]
 return o
def gn(bm,bk,wm,wk,sd):
 um,uk,om,ok=(bm,bk,wm,wk)if sd==0 else(wm,wk,bm,bk)
 oc=bm|bk|wm|wk;fo=om|ok;mv=[];p=um|uk;d=1-2*sd
 while p:
  l=p&-p;p^=l;s=l.bit_length()-1;mv+=jp(s,oc,fo,uk>>s&1,d)
 if mv:return mv
 p=um|uk
 while p:
  l=p&-p;p^=l;s=l.bit_length()-1
  for t in S[s]:
   if not oc>>t&1 and (uk>>s&1 or (t//4-s//4)*d>0):mv.append(((s,t),0))
 return mv
def ap(st,sd,mv):
 b=list(st);pa,cm=mv;a=pa[0];t=pa[-1];x=2*sd;y=2-x;kg=b[x+1]>>a&1
 b[x+1 if kg else x]^=1<<a;b[y]&=~cm;b[y+1]&=~cm
 b[x+1 if kg or t//4==7-7*sd else x]|=1<<t
 return tuple(b)
def ev(bm,bk,wm,wk):
 s=150*(bk.bit_count()-wk.bit_count())
 for bb,sg in((bm,1),(wm,-1)):
  m=bb
  while m:
   l=m&-m;m^=l;i=l.bit_length()-1;s+=sg*(VM[31-i]if sg<0 else VM[i])
 return s
class A(Exception):pass
N=[0];NB=[0];TT={};KL=[None]*64
INF=10**9
def sr(st,sd,dp,al,be,pl,nc):
 N[0]+=1
 if N[0]>NB[0]:raise A
 if nc>=40:return 0
 key=st+(sd,);e=TT.get(key)
 if e and e[0]>=dp and(e[2]==0 or(e[1]>=be if e[2]==1 else e[1]<=al)):return e[1]
 mv=gn(*st,sd)
 if not mv:return -(100000-pl)
 if dp<=0:
  cp=mv if mv[0][1]else[]
  if not cp:return ev(*st)*(1-2*sd)
  for m in cp:
   v2=-sr(ap(st,sd,m),1-sd,0,-be,-al,pl+1,0)
   if v2>al:al=v2
   if al>=be:return al
  return al
 tt=e[3]if e else None
 ok=lambda m:100000 if m==tt else 1000*m[1].bit_count()if m[1]else 500 if m==KL[pl]else 0
 mv.sort(key=ok,reverse=True)
 ao=al;best=None;fi=True
 for m in mv:
  s2=ap(st,sd,m);nn=0 if m[1] else nc+1
  if fi:v=-sr(s2,1-sd,dp-1,-be,-al,pl+1,nn);fi=False
  else:
   v=-sr(s2,1-sd,dp-1,-al-1,-al,pl+1,nn)
   if v>al:v=-sr(s2,1-sd,dp-1,-be,-al,pl+1,nn)
  if v>al:al=v;best=m
  if al>=be:
   if not m[1]:KL[pl]=m
   break
 TT[key]=(dp,al,1 if al>=be else 2 if al<=ao else 0,best)
 return al
def rd(st,sd,mvs,nc,dp,pr):
 mvs.sort(key=lambda m:(m!=pr,-m[1].bit_count()))
 al=-INF;best=mvs[0];fi=True
 for m in mvs:
  s2=ap(st,sd,m);nn=0 if m[1] else nc+1
  if fi:v=-sr(s2,1-sd,dp-1,-INF,-al,1,nn);fi=False
  else:
   v=-sr(s2,1-sd,dp-1,-al-1,-al,1,nn)
   if v>al:v=-sr(s2,1-sd,dp-1,-INF,-al,1,nn)
  if v>al:al=v;best=m
 return best
def ch(st,sd,mvs,nc):
 if len(mvs)==1:return mvs[0]
 pc=sum(x.bit_count()for x in st)
 NB[0]=20000 if pc>10 else 30000 if pc>6 else 60000
 N[0]=0;best=mvs[0]
 for dp in range(2,13):
  try:best=rd(st,sd,mvs,nc,dp,best)
  except A:break
 return best
def ps(p):
 b=[0]*4
 for i,c in enumerate(p.split()[0]):
  if c!='.':b['bBwW'.find(c)]|=1<<i
 return tuple(b)
def sq(s):
 r=s//4;return chr(97+2*(s%4)+(r&1))+str(r+1)
def si(nm):
 f=ord(nm[0])-97;r=int(nm[1])-1;return r*4+(f-r%2)//2
def pv(ms):
 pa=tuple(si(ms[i:i+2])for i in range(0,len(ms),2));cm=0
 for a,b in zip(pa,pa[1:]):
  if abs(b-a)>5:cm|=1<<(a+(b-a)//2+(a//4&1))
 return pa,cm
def post(p,b):
 try:
  with u.urlopen(u.Request(E+p,data=json.dumps(b).encode()))as x:return json.load(x)
 except Exception:return None
def main():
 while True:
  g=post("/game",{})
  if not g or g.get("status")=="done":break
  TT.clear()
  while g.get("status")=="your_move":
   pos=g["position"];nc=int(pos.split()[2]);sd=g["colour"]!="black";lm=g["legal_moves"]
   if len(lm)==1:mv=lm[0]
   else:
    st=ps(pos);mvs=[pv(x)for x in lm];mv="".join(sq(s)for s in ch(st,sd,mvs,nc)[0])
   g=post("/move",{"game":g["game"],"move":mv})or post("/move",{"game":g["game"],"move":lm[0]})
   if not g:break
main()
