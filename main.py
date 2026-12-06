import json,os,urllib.request as R
U=os.getenv("MAKEFUN_ENV_URL")
JU,JF,JB,SF,SB=[],[],[],[],[]
for s in range(32):
 r,f=s>>2,(s&3)*2+(s>>2&1);ja,jf,jb,sf,sb=[],[],[],[],[]
 for dr,df in((1,1),(1,-1),(-1,1),(-1,-1)):
  r1,f1,r2,f2=r+dr,f+df,r+2*dr,f+2*df
  m=r1*4+f1//2 if -1<r1<8 and -1<f1<8 else -1
  l=r2*4+f2//2 if -1<r2<8 and -1<f2<8 else -1
  if m>=0:
   (sf,sb)[dr<0].append(m)
   if l>=0:ja.append((m,l));(jf,jb)[dr<0].append((m,l))
 for T,x in zip((JU,JF,JB,SF,SB),(ja,jf,jb,sf,sb)):T.append(x)
PM=(4,8,8,4,6,10,10,6,8,12,12,8,10,16,16,10,14,20,20,14,20,26,26,20,30,36,36,30,0,0,0,0)
PK="01101331144115511551144113310110"
KV=175;BUDGET=13e3;TT={};nodes=0;N9=-1e9;TO=TimeoutError
def J(S,sq,kg,sd,pa,val,out):
 oi=sd+sd;ei=2-oi;foe=S[ei]|S[ei+1];occ=S[0]|S[1]|S[2]|S[3]
 jt=JU[sq] if kg else (JF,JB)[sd][sq];n=len(out)
 for mid,land in jt:
  if foe>>mid&1 and not occ>>land&1:
   NS=list(S);v=val+(KV if S[ei+1]>>mid&1 else 100)
   NS[ei]&=~(1<<mid);NS[ei+1]&=~(1<<mid);src=oi+kg;NS[src]&=~(1<<sq)
   np=pa+[land] if pa is not None else None
   dst=oi+1 if not kg and (land<4 if sd else land>=28) else src
   NS[dst]|=1<<land
   if dst!=src:out.append((tuple(NS),np,v+40))
   else:J(NS,land,kg,sd,np,v,out)
 if len(out)==n and val:out.append((tuple(S),pa,val))
def G(S,sd,wp):
 oi=sd*2;occ=S[0]|S[1]|S[2]|S[3];out=[]
 for kind in (0,1):
  x=S[oi+kind]
  while x:
   b=x&-x;sq=b.bit_length()-1;x^=b
   J(S,sq,kind,sd,[sq] if wp else None,0,out)
 if out:return out
 res=[]
 for kind in (0,1):
  x=S[oi+kind]
  while x:
   b=x&-x;sq=b.bit_length()-1;x^=b
   sa=(SF[sq]+SB[sq]) if kind else (SF,SB)[sd][sq]
   for t in sa:
    if not occ>>t&1:
     NS=list(S);src=oi+kind;NS[src]&=~(1<<sq)
     dst=oi+1 if not kind and (t<4 if sd else t>=28) else src
     NS[dst]|=1<<t;res.append((tuple(NS),[sq,t] if wp else None,40 if dst!=src else 0))
 res.sort(key=lambda m:-m[2]);return res
def Q(S,sd,nc,al,be,ply):
 global nodes;nodes+=1
 if nodes>LIM:raise TO
 if nc>=40:return 0
 mv=G(S,sd,False)
 if not mv:return -100000+ply
 if mv[0][2]<100:
  s=0
  for x,t,g,k,m in ((S[0],PM,1,100,1),(S[1],PK,1,KV,2),(S[2],PM,-1,100,1),(S[3],PK,-1,KV,2)):
   while x:
    b=x&-x;i=b.bit_length()-1;x^=b
    s+=g*(k+m*int(t[i if g>0 else (7-(i>>2))*4+(i&3)]))
  v=(s,-s)[sd]+6
  if nc>20 and v*v>900:v-=3*(nc-20)*(1,-1)[v<0]
  return v
 best=N9
 for NS,pa,v in mv:
  sc=-Q(NS,1-sd,0,-be,-al,ply+1)
  if sc>best:best=sc
  if best>al:al=best
  if al>=be:break
 return best
def A(S,sd,nc,dep,al,be,ply):
 global nodes;nodes+=1
 if nodes>LIM:raise TO
 if nc>=40:return 0
 if dep<=0:return Q(S,sd,nc,al,be,ply)
 key=(S,sd);ent=TT.get(key);ttm=None
 if ent:
  if ent[0]>=dep:
   if ent[2]==0:return ent[1]
   if ent[2]==1:al=max(al,ent[1])
   else:be=min(be,ent[1])
   if al>=be:return ent[1]
  ttm=ent[3]
 mv=G(S,sd,False)
 if not mv:return -100000+ply
 mv.sort(key=lambda m:(m[0]!=ttm,-m[2]))
 a0=al;best=N9;bst=None
 for NS,pa,v in mv:
  sc=-A(NS,1-sd,0 if v>=100 else nc+1,dep-1,-be,-al,ply+1)
  if sc>best:best=sc;bst=NS
  if best>al:al=best
  if al>=be:break
 if len(TT)>3e5:TT.clear()
 TT[key]=(dep,best,0 if a0<best<be else (1 if best>al else 2),bst)
 return best
def C(S,sd,nc):
 global nodes,LIM
 mv=G(S,sd,True)
 if len(mv)==1:return mv[0][1]
 LIM=BUDGET*(2 if sum(S).bit_count()<=6 else 1);nodes=0;best=mv[0];dep=1
 try:
  while 1:
   al=N9;cur=None
   for NS,pa,v in mv:
    sc=-A(NS,1-sd,0 if v>=100 else nc+1,dep-1,N9,-al,1)
    if cur is None or sc>cur[0]:cur=(sc,NS,pa)
    if sc>al:al=sc
   best=(cur[1],cur[2]);dep+=1
   mv.sort(key=lambda m:(m[0]!=cur[1],-m[2],m[1]))
 except TO:pass
 return best[1]
def H(pa,body):
 return json.load(R.urlopen(R.Request(U+pa,json.dumps(body).encode())))
if __name__=="__main__":
 while 1:
  g=H("/game",{})
  if g["status"]=="done":break
  TT.clear()
  while g["status"]=="your_move":
   f=g["position"].split();S=[0,0,0,0]
   for i,ch in enumerate(f[0]):
    if ch==".":continue
    S["bBwW".index(ch)]|=1<<i
   pa=C(tuple(S),f[1]!="b",int(f[2]))
   g=H("/move",{"game":g["game"],"move":"".join("abcdefgh"[(s&3)*2+(s>>2&1)]+str(s//4+1) for s in pa)})
