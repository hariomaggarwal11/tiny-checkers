import json as j,os,sys,urllib.request as u
U=os.getenv("MAKEFUN_ENV_URL") or sys.exit(1)
A=(0,0,2,4,7,11,16,0);S=[];J=[];P=[];Q=[]
for i in range(32):
 r=i//4;f=(i%4)*2+r%2;s=[];t=[];v=A[r]
 if 1<r<6 and 1<f<6:v+=3
 if f in(0,7):v-=1
 if r==0:v+=8 if f in(2,6) else 4 if f==4 else 0
 P.append(v);Q.append(3*(min(f,7-f)+min(r,7-r))-6)
 for a,b in((1,-1),(1,1),(-1,-1),(-1,1)):
  x=r+a;y=f+b;s.append(x*4+y//2 if 0<=x<8 and 0<=y<8 else -1);x+=a;y+=b;t.append(x*4+y//2 if 0<=x<8 and 0<=y<8 else -1)
 S.append(tuple(s));J.append(tuple(t))
T={};H=[0]*2048;C=[0,0,0];Z=100000
def p(q,b):
 r=u.Request(U+q,data=j.dumps(b).encode(),headers={"content-type":"application/json"})
 try:
  with u.urlopen(r) as x:return j.load(x)
 except Exception:sys.exit(1)
def n(s):
 return "abcdefgh"[(s%4)*2+(s//4)%2]+str(s//4+1)
def q(t):
 a=t.split();B=W=V=0
 for i,c in enumerate(a[0]):
  x='bBwW'.find(c)
  if x>=0:
   if x<2:B|=1<<i
   else:W|=1<<i
   if x%2:V|=1<<i
 return B,W,V,0 if a[1]=='b' else 1,int(a[2])
D2=((0,1),(2,3),(0,1,2,3))
def d(sq,fr,kg,dr,oc,th,tk,pa,mv,sd):
 a=0
 for x in dr:
  ld=J[sq][x]
  if ld<0 or oc>>ld&1:continue
  md=S[sq][x]
  if not th>>md&1:continue
  a=1;t=tk|1<<md
  if not kg and(ld>=28 if sd==0 else ld<4):mv.append((fr,ld,t,1,pa+(ld,)))
  else:d(ld,fr,kg,dr,oc^1<<md,th^1<<md,t,pa+(ld,),mv,sd)
 if not a and tk:mv.append((fr,sq,tk,0,pa))
def g(B,W,V,sd):
 us=B if sd==0 else W;th=W if sd==0 else B;oc=B|W;mv=[];m=us
 while m:
  l=m&-m;s=l.bit_length()-1;m^=l;kg=V>>s&1;dr=D2[2 if kg else sd];d(s,s,kg,dr,oc^1<<s,th,0,(s,),mv,sd)
 if mv:return mv
 m=us
 while m:
  l=m&-m;s=l.bit_length()-1;m^=l;kg=V>>s&1;dr=D2[2 if kg else sd]
  for x in dr:
   t=S[s][x]
   if t>=0 and not oc>>t&1:mv.append((s,t,0,1 if not kg and(t>=28 if sd==0 else t<4)else 0,(s,t)))
 return mv
def a(B,W,V,sd,mv):
 fr,to,cp,cr,pa=mv
 if sd==0:B=B^1<<fr|1<<to;W&=~cp
 else:W=W^1<<fr|1<<to;B&=~cp
 V&=~cp
 if V>>fr&1:V=V^1<<fr|1<<to
 elif cr:V|=1<<to
 return B,W,V,sd^1
def v(B,W,V,sd):
 a=0;o=0;n=0
 for R,sg in((B,1),(W,-1)):
  m=R
  while m:
   l=m&-m;s=l.bit_length()-1;m^=l;n+=1;t=s if sg>0 else 31-s
   if V>>s&1:a+=130*sg;o+=sg*Q[t]
   else:a+=100*sg;o+=sg*P[t]
 s=a+o+int(a*(24-n)/96)
 return s if sd==0 else -s
def c(cp,V):
 r=0;m=cp
 while m:
  l=m&-m;s=l.bit_length()-1;m^=l;r+=130 if V>>s&1 else 100
 return r
def s(B,W,V,sd,dp,al,be,qu,pl):
 C[0]+=1
 if C[0]>=C[1]>0:C[2]=1;return 0
 if qu>=40:return 0
 mv=g(B,W,V,sd)
 if not mv:return -Z+pl
 cp=mv[0][2]!=0
 if dp<=0 and not cp:return v(B,W,V,sd)
 if dp<0:dp=0
 k=B|W<<32|V<<64|sd<<96|qu<<97;en=T.get(k);tm=-1
 if en and en[0]>=dp:
  x=en[1];x=x-pl if x>Z-128 else x+pl if x<-Z+128 else x
  if en[2]==0 or en[2]==1 and x>=be or en[2]==2 and x<=al:return x
  tm=en[3]
 def ky(x):
  fr,to,cp,cr,pa=x;e0=fr|to<<5;e1=e0|cp<<10|(1024 if cr else 0)
  if e1==tm:return -1000000
  if cp:return -(500000+c(cp,V)*10+(10 if cr else 0))
  if cr:return -400000
  return -H[sd*1024+fr*32+to]
 mv.sort(key=ky);a0=al;bs=-Z-1;bm=0
 for x in mv:
  B2,W2,V2,ns=a(B,W,V,sd,x);sc=-s(B2,W2,V2,ns,dp-1,-be,-al,0 if x[2] else qu+1,pl+1)
  if C[2]:return 0
  if sc>bs:bs=sc;bm=x[0]|x[1]<<5|x[2]<<10|(1024 if x[3] else 0)
  if sc>al:al=sc
  if al>=be:
   if not x[2] and not x[3]:H[sd*1024+x[0]*32+x[1]]+=dp*dp+1
   break
 ss=bs+pl if bs>Z-128 else bs-pl if bs<-Z+128 else bs;T[k]=(dp,ss,2 if bs<=a0 else 1 if bs>=be else 0,bm)
 return bs
def y(B,W,V,sd,qu,gp,lg):
 T.clear();H[:]=[0]*2048
 if len(lg)==1:return lg[0]
 mv=g(B,W,V,sd);bs=mv[0]
 for dp in range(1,11):
  C[0]=0;C[1]=8000;C[2]=0;al=-Z-1;cur=None;cs=-Z;od=[]
  for x in mv:
   B2,W2,V2,ns=a(B,W,V,sd,x);sc=-s(B2,W2,V2,ns,dp-1,-Z-1,-al,0 if x[2] else qu+1,1)
   if C[2]:break
   od.append((sc,x))
   if sc>cs:cs=sc;cur=x
   if sc>al:al=sc
  if C[2]:break
  od.sort(reverse=True);mv=[x for _,x in od];bs=cur
  if cs>=Z-128:break
 return ''.join(n(s) for s in bs[4])
while 1:
 G=p("/game",{})
 if G["status"]=="done":break
 while G["status"]=="your_move":
  B,W,V,sd,qu=q(G["position"]);G=p("/move",{"game":G["game"],"move":y(B,W,V,sd,qu,G.get("plies",0),G["legal_moves"])})
