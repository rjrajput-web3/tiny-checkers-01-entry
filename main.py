import json,os,sys,urllib.request as U
E=os.environ.get("MAKEFUN_ENV_URL") or sys.exit(1)
XY=[];IX={}
for i in range(32):
 r=i//4;f=2*(i%4)+r%2;IX[(f,r)]=i;XY.append((f,r))
SQ=["abcdefgh"[f]+str(r+1) for f,r in XY]
NM={s:i for i,s in enumerate(SQ)}
D=[(-1,1),(1,1),(-1,-1),(1,-1)]
ST=[];JU=[]
for f,r in XY:
 st=[];ju=[]
 for df,dr in D:
  st.append(IX.get((f+df,r+dr),-1))
  m=IX.get((f+df,r+dr),-1);l=IX.get((f+2*df,r+2*dr),-1)
  ju.append((m,l) if m>=0 and l>=0 else None)
 ST.append(st);JU.append(ju)
KV=180;BUD=16000
PM=[[0]*32,[0]*32];PK=[0]*32
for i,(f,r) in enumerate(XY):
 e=2 if f in (0,7) else 0;c=int((3.5-abs(f-3.5))*2)
 PM[0][i]=r*5+c+(6 if r==0 else 0)+e
 PM[1][i]=(7-r)*5+c+(6 if r==7 else 0)+e
 PK[i]=c*2+e
def dirs(p,s):return range(4) if abs(p)==2 else (0,1) if s>0 else (2,3)
def far(i,s):return XY[i][1]==(7 if s>0 else 0)
def caps(b,i,p,s,path,out):
 fd=0
 for d in dirs(p,s):
  j=JU[i][d]
  if j and b[j[1]]==0 and b[j[0]]*s<0:
   fd=1;nb=b[:];nb[i]=0;nb[j[0]]=0;cr=abs(p)==1 and far(j[1],s)
   nb[j[1]]=s*2 if cr else p
   if cr:out.append(path+(j[1],))
   else:caps(nb,j[1],p,s,path+(j[1],),out)
 if not fd and len(path)>1:out.append(path)
def gen(b,s):
 out=[]
 for i,p in enumerate(b):
  if p*s>0:caps(b,i,p,s,(i,),out)
 if out:return out
 for i,p in enumerate(b):
  if p*s>0:
   for d in dirs(p,s):
    j=ST[i][d]
    if j>=0 and b[j]==0:out.append((i,j))
 return out
def iscap(m):return abs(XY[m[1]][1]-XY[m[0]][1])==2
def appl(b,m):
 nb=b[:];p=nb[m[0]];nb[m[0]]=0
 for a,c in zip(m,m[1:]):
  if abs(XY[c][1]-XY[a][1])==2:
   nb[IX[((XY[a][0]+XY[c][0])//2,(XY[a][1]+XY[c][1])//2)]]=0
 l=m[-1]
 if abs(p)==1 and far(l,p):p=2 if p>0 else -2
 nb[l]=p;return nb
def ev(b,s):
 t=0;mt=0;n=0;mo=[0,0]
 for i,p in enumerate(b):
  if not p:continue
  n+=1;u=100 if abs(p)==1 else KV
  v=u+(PM[0 if p>0 else 1][i] if abs(p)==1 else PK[i])
  t+=v if p>0 else -v;mt+=u if p>0 else -u
  k=p<0
  for d in dirs(p,p):
   j=ST[i][d]
   if j>=0 and b[j]==0:mo[k]+=1
 t+=(mo[0]-mo[1])*2+mt*(24-n)//12
 return t*s
class X(Exception):pass
ND=0;TT={};KL=[[None,None] for _ in range(80)];HI={}
def order(b,ms,ttm,ply):
 def sc(m):
  v=10**7 if m==ttm else 0
  if iscap(m):
   vv=sum(100 if abs(b[IX[((XY[a][0]+XY[c][0])//2,(XY[a][1]+XY[c][1])//2)]])==1 else KV for a,c in zip(m,m[1:]))
   v+=100000+vv*10+len(m)*100
  if abs(b[m[0]])==1 and far(m[-1],b[m[0]]):v+=5000
  if m==KL[ply][0]:v+=9000
  elif m==KL[ply][1]:v+=8000
  return v+HI.get(m,0)
 ms.sort(key=sc,reverse=True);return ms
def srch(b,s,d,al,be,ply):
 global ND;ND+=1
 if ND>BUD:raise X()
 key=(tuple(b),s);e=TT.get(key);ttm=None
 if e:
  ttm=e[3]
  if e[0]>=d:
   if e[2]==0:return e[1]
   if e[2]==1:al=max(al,e[1])
   else:be=min(be,e[1])
   if al>=be:return e[1]
 ms=gen(b,s)
 if not ms:return -100000+ply
 if d<=0 and not iscap(ms[0]):return ev(b,s)
 order(b,ms,ttm,ply);bs=-10**9;bm=ms[0];a0=al
 for m in ms:
  v=-srch(appl(b,m),-s,d-1,-be,-al,ply+1)
  if v>bs:bs=v;bm=m
  if v>al:al=v
  if al>=be:
   if not iscap(m):
    if KL[ply][0]!=m:KL[ply][1]=KL[ply][0];KL[ply][0]=m
    HI[m]=HI.get(m,0)+d*d
   break
 TT[key]=(d,bs,0 if a0<bs<be else 1 if bs>=be else 2,bm)
 return bs
def choose(g):
 legal=g["legal_moves"]
 if len(legal)==1:return legal[0]
 ps=g["position"].split()
 b=[{"b":1,"B":2,"w":-1,"W":-2}.get(c,0) for c in ps[0]]
 s=1 if ps[1]=="b" else -1
 rms=[tuple(NM[x[i:i+2]] for i in range(0,len(x),2)) for x in legal]
 global ND;ND=0
 best=rms[0]
 try:
  for dep in range(1,15):
   order(b,rms,None,0);al=-10**9;bm=rms[0];bs=-10**9
   for m in rms:
    v=-srch(appl(b,m),-s,dep-1,-10**9,-al,1)
    if v>bs:bs=v;bm=m
    if v>al:al=v
   best=bm
   if ND>BUD:break
 except X:pass
 return "".join(SQ[i] for i in best)
def post(p,body):
 q=U.Request(E+p,data=json.dumps(body).encode(),headers={"content-type":"application/json"})
 return json.load(U.urlopen(q))
if __name__=="__main__":
 while True:
  g=post("/game",{})
  if g["status"]=="done":break
  while g["status"]=="your_move":
   try:mv=choose(g)
   except Exception:mv=g["legal_moves"][0]
   g=post("/move",{"game":g["game"],"move":mv})
