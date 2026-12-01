import json,os
from urllib.request import*
U=os.environ["MAKEFUN_ENV_URL"]
B=8e3
NM=[];J=[];S=[];RM=[15<<(4*r)for r in range(8)]
for i in range(32):
 r,c=i//4,i%4;f=2*c+(r&1);NM.append(chr(97+f)+str(r+1));j=[];s=[]
 for dr,df in((1,1),(1,-1),(-1,1),(-1,-1)):
  a=(r+dr,f+df);l=(r+2*dr,f+2*df)
  ai=a[0]*4+(a[1]-(a[0]&1))//2;li=l[0]*4+(l[1]-(l[0]&1))//2
  if 0<=a[0]<8 and 0<=a[1]<8:s.append(ai)
  if 0<=min(a+l)and max(a+l)<8:j.append((ai,li,dr))
 J.append(j);S.append(s)
TT={};N=0;HI=[0]*2048
D=Exception
def jp(bm,bk,wm,wk,sd,s,path,cap):
 om,ok=(bm,bk)if sd==0 else(wm,wk);em,ek=(wm,wk)if sd==0 else(bm,bk)
 kg=ok>>s&1;fw=1 if sd==0 else-1;lr=7 if sd==0 else 0;oc=bm|bk|wm|wk;out=[]
 for a,l,dr in J[s]:
  if(kg or dr==fw)and(em|ek)>>a&1 and not oc>>l&1:
   nm=om;nk=ok
   if kg:nk^=(1<<s)|(1<<l)
   else:nm^=(1<<s)|(1<<l)
   ne=em&~(1<<a);nf=ek&~(1<<a);pr=not kg and l//4==lr
   if pr:nm&=~(1<<l);nk|=1<<l
   nb,nkb,nw,nkw=(nm,nk,ne,nf)if sd==0 else(ne,nf,nm,nk)
   if pr:out.append((path+(l,),cap|(1<<a)))
   else:
    q=jp(nb,nkb,nw,nkw,sd,l,path+(l,),cap|(1<<a));out+=q if q else[(path+(l,),cap|(1<<a))]
 return out
def gen(bm,bk,wm,wk,sd):
 om,ok=(bm,bk)if sd==0 else(wm,wk);out=[];x=om|ok
 while x:
  b=x&-x;x-=b;s=b.bit_length()-1;out+=jp(bm,bk,wm,wk,sd,s,(s,),0)
 if out:return out
 oc=bm|bk|wm|wk;fw=1 if sd==0 else-1;x=om|ok
 while x:
  b=x&-x;x-=b;s=b.bit_length()-1;kg=ok>>s&1
  for a in S[s]:
   if not oc>>a&1 and(kg or(a//4-s//4)==fw):out.append(((s,a),0))
 return out
def ap(bm,bk,wm,wk,sd,m):
 p,cap=m;s=p[0];e=p[-1];om,ok=(bm,bk)if sd==0 else(wm,wk);em,ek=(wm,wk)if sd==0 else(bm,bk)
 kg=ok>>s&1;nm=om;nk=ok
 if kg:nk^=(1<<s)|(1<<e)
 else:
  nm^=(1<<s)|(1<<e)
  if e//4==(7 if sd==0 else 0):nm&=~(1<<e);nk|=1<<e
 ne=em&~cap;nf=ek&~cap
 return(nm,nk,ne,nf)if sd==0 else(ne,nf,nm,nk)
def ev(bm,bk,wm,wk):
 s=100*(bm.bit_count()-wm.bit_count())+300*(bk.bit_count()-wk.bit_count())
 for r in range(8):s+=3*r*((bm&RM[r]).bit_count()-(wm&RM[7-r]).bit_count())
 return s
def qs(bm,bk,wm,wk,sd,al,be,ply,nc):
 global N;N+=1
 if N>B:raise D
 st=ev(bm,bk,wm,wk)
 if sd:st=-st
 ms=[m for m in gen(bm,bk,wm,wk,sd)if m[1]]
 if not ms:return be if st>=be else max(al,st)
 if st>=be:return be
 if st>al:al=st
 ms.sort(key=lambda m:-m[1].bit_count())
 for m in ms:
  v=-qs(*ap(bm,bk,wm,wk,sd,m),1-sd,-be,-al,ply+1,0)
  if v>=be:return be
  if v>al:al=v
 return al
def sr(bm,bk,wm,wk,sd,dep,al,be,ply,nc):
 global N;N+=1
 if N>B:raise D
 if nc>=40:return 0
 if dep<=0:return qs(bm,bk,wm,wk,sd,al,be,ply,nc)
 k=(bm,bk,wm,wk,sd);e=TT.get(k)
 if e and e[0]>=dep and(e[2]==0 or(e[2]==1 and e[1]>=be)or(e[2]==2 and e[1]<=al)):return e[1]
 ms=gen(bm,bk,wm,wk,sd)
 if not ms:return-9999+ply
 a0=al;h=sd*1024
 ms.sort(key=lambda m:-(m[1].bit_count()or HI[h+m[0][0]*32+m[0][-1]]))
 if e and e[3]in ms:ms.remove(e[3]);ms.insert(0,e[3])
 bs=-1e9;bmv=ms[0]
 for i,m in enumerate(ms):
  c=ap(bm,bk,wm,wk,sd,m);n2=0 if m[1]else nc+1
  r=1 if i>3 and dep>2 and not m[1]else 0
  w=(-be,-al)if i==0 else(-al-1,-al)
  v=-sr(*c,1-sd,dep-1-r,*w,ply+1,n2)
  if i and al<v<be:v=-sr(*c,1-sd,dep-1,-be,-al,ply+1,n2)
  if v>bs:bs=v;bmv=m
  if v>al:al=v
  if al>=be:
   if not m[1]:HI[h+m[0][0]*32+m[0][-1]]+=dep*dep
   break
 TT[k]=(dep,bs,0 if a0<bs<be else 1 if bs>=be else 2,bmv)
 return bs
def choose(pos):
 b,s,nc=pos.split();sd=0 if s=='b' else 1;nc=int(nc);A=[0]*4
 for i,ch in enumerate(b):
  j='bBwW'.find(ch)
  if j>=0:A[j]|=1<<i
 bm,bk,wm,wk=A
 ms=gen(bm,bk,wm,wk,sd)
 if len(ms)==1:return"".join(NM[i]for i in ms[0][0])
 global N;best=ms[0]
 for dep in range(1,13):
  N=0
  try:
   vs=[-sr(*ap(bm,bk,wm,wk,sd,m),1-sd,dep-1,-1e9,1e9,1,0 if m[1]else nc+1)for m in ms]
   ms=[m for _,m in sorted(zip(vs,ms),reverse=1)];best=ms[0]
  except D:break
 if len(TT)>4e5:TT.clear()
 return"".join(NM[i]for i in best[0])
def post(p,body):
 with urlopen(Request(U+p,data=json.dumps(body).encode()))as r:return json.load(r)
if __name__=="__main__":
 while 1:
  g=post("/game",{})
  if g["status"]=="done":break
  while g["status"]=="your_move":g=post("/move",{"game":g["game"],"move":choose(g["position"])})
