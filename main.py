import json,os,urllib.request as U
E=os.environ.get("MAKEFUN_ENV_URL") or exit()
L=".bB..wW";ST=[-1]*128;JU=[-1]*128;JP=[-1]*1024
DS=[(),(0,1),(0,1,2,3),(),(),(2,3),(0,1,2,3)];SV=[None]*7;R=[i>>2 for i in range(32)];Fc=[(i&3)*2+(R[i]&1) for i in range(32)]
for s in range(32):
 r=R[s];f=Fc[s]
 for d,(dr,df) in enumerate(((1,-1),(1,1),(-1,-1),(-1,1))):
  r1,f1=r+dr,f+df
  if 0<=r1<8 and 0<=f1<8:ST[s*4+d]=r1*4+(f1>>1)
  r2,f2=r+2*dr,f+2*df
  if 0<=r2<8 and 0<=f2<8:JU[s*4+d]=r2*4+(f2>>1);JP[s*32+JU[s*4+d]]=ST[s*4+d]
for p in (1,2,5,6):SV[p]=[((170+8*(2<=Fc[i]<=5 and 2<=R[i]<=5)) if p&2 else (100+5*(a:=R[i] if p<4 else 7-R[i])+4*(2<=Fc[i]<=5 and 2<=R[i]<=5)+(14 if a==0 else 0)+(25 if a==6 else 12 if a==5 else 0)))*(1 if p<4 else -1) for i in range(32)]
cr=lambda p,s:p&1 and (s>=28 if p<4 else s<4)
J=lambda m:abs(m[1]-m[0])>5
def cp(b,s,p,path,out):
 f=0
 for d in DS[p]:
  m=ST[s*4+d];t=JU[s*4+d]
  if t>=0 and b[t]==0 and b[m] and (b[m]>>2)!=(p>>2):
   f=1;q=b[m];b[s]=0;b[m]=0
   if cr(p,t):b[t]=p+1;out.append(path+(t,));b[t]=0
   else:b[t]=p;cp(b,t,p,path+(t,),out);b[t]=0
   b[s]=p;b[m]=q
 if not f and len(path)>1:out.append(path)
def lg(b,side):
 o=[];o2=[]
 for s in range(32):
  p=b[s]
  if p and (p>>2)==side:
   cp(b,s,p,(s,),o)
   for d in DS[p]:
    t=ST[s*4+d]
    if t>=0 and b[t]==0:o2.append((s,t))
 return o or o2
def do(b,m):
 p=b[m[0]];b[m[0]]=0;u=[]
 for a,c in zip(m,m[1:]):
  if abs(c-a)>5:q=JP[a*32+c];u.append((q,b[q]));b[q]=0
 b[m[-1]]=p+1 if cr(p,m[-1]) else p;return p,u
def un(b,m,p,u):
 b[m[-1]]=0;b[m[0]]=p
 for q,v in u:b[q]=v
def ev(b,side,q):
 s=0;n=0
 for i,p in enumerate(b):
  if not p:continue
  n+=1;s+=SV[p][i];mo=0
  for d in DS[p]:
   t=ST[i*4+d]
   if t>=0:
    if b[t]==0:mo+=1
    elif (b[t]>>2)!=(p>>2):
     j=JU[i*4+d]
     if j>=0 and b[j]==0:mo+=2
  mo=3*mo-8*(mo==0);s+=mo if p<4 else -mo
 s+=s//9*(n<14)+s//5*(n<8)
 v=s if side==0 else -s
 return v-3*q if v>0 else v+2*q
TT={};ND=0;CAP=36000;I=10**9
def od(b,ms,tm):return sorted(ms,key=lambda m:(m==tm,(len(m)-1)*J(m),cr(b[m[0]],m[-1]),(SV[b[m[0]]][m[-1]]-SV[b[m[0]]][m[0]])*(1-2*(b[m[0]]>>2))),reverse=1)
def qs(b,side,q,pl,a,be,qd):
 global ND
 ND+=1
 if ND>CAP:raise EOFError
 if q>=40:return 0
 ms=lg(b,side)
 if not ms:return -100000-pl
 if qd<=0 or not J(ms[0]):return ev(b,side,q)
 best=-I
 for m in od(b,ms,None):
  p,u=do(b,m);v=-qs(b,side^1,0,pl+1,-be,-a,qd-1);un(b,m,p,u);best=max(best,v);a=max(a,v)
  if a>=be:break
 return best
def ab(b,side,q,pl,d,a,be):
 global ND
 ND+=1
 if ND>CAP:raise EOFError
 if q>=40:return 0
 if d<=0:return qs(b,side,q,pl,a,be,18)
 ms=lg(b,side)
 if not ms:return -100000-pl
 key=(bytes(b),side,q);hit=TT.get(key);tm=None;a0=a
 if hit:
  tm=hit[3]
  if hit[0]>=d:
   if hit[1]==0:return hit[2]
   if hit[1]==1:a=max(a,hit[2])
   else:be=min(be,hit[2])
   if a>=be:return hit[2]
 best=-I;bm=ms[0]
 for i,m in enumerate(od(b,ms,tm)):
  p,u=do(b,m);nq=0 if J(m) else q+1
  if i==0:v=-ab(b,side^1,nq,pl+1,d-1,-be,-a)
  else:
   v=-ab(b,side^1,nq,pl+1,d-1,-a-1,-a)
   if a<v<be:v=-ab(b,side^1,nq,pl+1,d-1,-be,-a)
  un(b,m,p,u)
  if v>best:best=v;bm=m
  a=max(a,v)
  if a>=be:break
 TT[key]=(d,2 if best<=a0 else 1 if best>=be else 0,best,bm);return best
nm=lambda s:chr(97+Fc[s])+str(R[s]+1)
def ch(g):
 global ND,TT
 pos=g["position"].split();b=[L.index(c) for c in pos[0]];side=0 if pos[1]<"c" else 1;q=int(pos[2]);pl=g["plies"];lm=g["legal_moves"]
 ms=[m for m in lg(b,side) if "".join(nm(s) for s in m) in lm]
 if not ms:return lm[0]
 if len(ms)==1:return "".join(nm(s) for s in ms[0])
 best=ms[0];ND=0;TT={};n=32-b.count(0);key=(bytes(b),side,q);sc=0
 for d in range(1,13+(n<=10)*8):
  try:
   a,bd=sc-60,sc+60;sc=ab(b,side,q,pl,d,a,bd)
   if sc<=a or sc>=bd:sc=ab(b,side,q,pl,d,-I,I)
   best=TT[key][3]
  except EOFError:break
 t="".join(nm(s) for s in best)
 return t if t in lm else lm[0]
def ps(p,x):
 with U.urlopen(U.Request(E+p,data=json.dumps(x).encode())) as z:return json.load(z)
while 1:
 g=ps("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":g=ps("/move",{"game":g["game"],"move":ch(g)})