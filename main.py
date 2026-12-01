import os,urllib.request as u,json
U=os.environ.get('MAKEFUN_ENV_URL','http://127.0.0.1:8080')
FL=[(i%4)*2+(i//4)%2 for i in range(32)]
RK=[i//4 for i in range(32)]
SN=[chr(97+FL[i])+str(RK[i]+1)for i in range(32)]
def nb(i,dr,df):
 r=RK[i]+dr;f=FL[i]+df
 return r*4+(f-r%2)//2 if 0<=r<8 and 0<=f<8 and(r+f)%2==0 else -1
FD=[];BD=[];AD=[];JF=[];JB=[];JA=[]
for i in range(32):
 f=[nb(i,1,d)for d in(-1,1)];b=[nb(i,-1,d)for d in(-1,1)]
 FD.append([x for x in f if x>=0]);BD.append([x for x in b if x>=0]);AD.append(FD[i]+BD[i])
 def jm(drs):
  o=[]
  for dr in drs:
   for df in(-1,1):
    m=nb(i,dr,df)
    if m>=0:
     t=nb(m,dr,df)
     if t>=0:o.append((m,t))
  return o
 JF.append(jm((1,)));JB.append(jm((-1,)));JA.append(jm((1,-1)))
PM=[RK[i]*RK[i]//2+(3 if FL[i] in(3,4)else 1 if FL[i] in(2,5)else 0)for i in range(32)]
TT={};N=[0];BUD=25000;INF=10**9
class Ab(Exception):pass
def jmps(i,p,b,out,path,caps):
 ds=JF[i] if p==1 else JB[i] if p==3 else JA[i];mv=False
 for m,t in ds:
  q=b[m]
  if q and(q-1)//2!=(p-1)//2 and b[t]==0:
   mv=True;b[i]=0;b[m]=0;b[t]=p
   if(p==1 and t>=28)or(p==3 and t<4):
    b[t]=p+1;out.append((tuple(path+[t]),tuple(caps+[m])));b[t]=p
   else:jmps(t,p,b,out,path+[t],caps+[m])
   b[i]=p;b[m]=q;b[t]=0
 if not mv and caps:out.append((tuple(path),tuple(caps)))
def gen(b,s):
 cs=[]
 for i,p in enumerate(b):
  if p and(p-1)//2==s:jmps(i,p,b,cs,[i],[])
 if cs:return cs
 ms=[]
 for i,p in enumerate(b):
  if p and(p-1)//2==s:
   for t in(FD[i] if p==1 else BD[i] if p==3 else AD[i]):
    if b[t]==0:ms.append(((i,t),()))
 return ms
def ev(b,s):
 v=m=n=0
 for i,p in enumerate(b):
  if p==1:v+=100+PM[i];m+=100;n+=1
  elif p==2:v+=160;m+=160;n+=1
  elif p==3:v-=100+PM[31-i];m-=100;n+=1
  elif p==4:v-=160;m-=160;n+=1
 v+=m*(24-n)//32
 return v if s==0 else -v
def ap(b,mv,cs):
 p=b[mv[0]];b[mv[0]]=0;vs=[]
 for c in cs:vs.append(b[c]);b[c]=0
 b[mv[-1]]=p+1 if(p==1 and mv[-1]>=28)or(p==3 and mv[-1]<4)else p
 return p,vs
def un(b,mv,cs,p,vs):
 b[mv[-1]]=0
 for c,v in zip(cs,vs):b[c]=v
 b[mv[0]]=p
def qs(b,s,a,be,pl):
 N[0]+=1
 if N[0]>BUD:raise Ab
 ms=gen(b,s)
 if not ms:return-10000+pl
 cs=[m for m in ms if m[1]]
 if not cs:return ev(b,s)
 for mv,cs in sorted(cs,key=lambda m:-(160 if b[m[1][0]] in(2,4)else 100)):
  p,vs=ap(b,mv,cs);v=-qs(b,1-s,-be,-a,pl+1);un(b,mv,cs,p,vs)
  if v>=be:return be
  if v>a:a=v
 return a
def sr(b,s,d,a,be,pl):
 N[0]+=1
 if N[0]>BUD:raise Ab
 k=(tuple(b),s);e=TT.get(k)
 if e and e[0]>=d:
  if e[2]==0:return e[1]
  if e[2]==1 and e[1]>=be:return e[1]
  if e[2]==2 and e[1]<=a:return e[1]
 ms=gen(b,s)
 if not ms:return-10000+pl
 if d<=0:return qs(b,s,a,be,pl)
 tm=e[3] if e else None
 def ok(m):
  if tm and m==tm:return 999
  if m[1]:return 500+(160 if b[m[1][0]] in(2,4)else 100)
  p=b[m[0][0]]
  return 200 if(p==1 and m[0][-1]>=28)or(p==3 and m[0][-1]<4)else 0
 ms.sort(key=ok,reverse=True)
 bst=-INF;bm=None;a0=a
 for mv,cs in ms:
  p,vs=ap(b,mv,cs);v=-sr(b,1-s,d-1,-be,-a,pl+1);un(b,mv,cs,p,vs)
  if v>bst:bst=v;bm=(mv,cs)
  if v>a:a=v
  if a>=be:break
 TT[k]=(d,bst,0 if a0<bst<be else 1 if bst>=be else 2,bm)
 return bst
def best(b,s):
 if len(TT)>200000:TT.clear()
 ms=gen(b,s)
 if len(ms)==1:return ms[0]
 bm=ms[0];N[0]=0
 for d in range(1,15):
  try:
   if d>1:ms.remove(bm);ms.insert(0,bm)
   cur=None;bv=-INF
   for mv,cs in ms:
    p,vs=ap(b,mv,cs);v=-sr(b,1-s,d-1,-INF,INF,1);un(b,mv,cs,p,vs)
    if v>bv:bv=v;cur=(mv,cs)
   bm=cur
  except Ab:break
 return bm
def post(p,o):
 q=u.Request(U+p,json.dumps(o).encode(),{'Content-Type':'application/json'})
 with u.urlopen(q,timeout=30)as x:return json.load(x)
def main():
 while True:
  g=post('/game',{})
  if g.get('status')=='done':return
  while g.get('status')=='your_move':
   b=[0 if c=='.'else 1 if c=='b'else 2 if c=='B'else 3 if c=='w'else 4 for c in g['position'][:32]];s=0 if g['colour']=='black'else 1
   mv,cs=best(b,s)
   m=''.join(SN[x]for x in mv)
   if m not in g.get('legal_moves',[]):m=g['legal_moves'][0]
   try:g=post('/move',{'game':g['game'],'move':m})
   except Exception:g=post('/game',{})
if __name__=='__main__':main()
