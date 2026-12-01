import os,json,urllib.request
U=os.environ.get("MAKEFUN_ENV_URL","")
L=20000
N=[0]
TT={}
ST=[[-1]*4 for _ in range(32)]
JM=[[-1]*4 for _ in range(32)]
NM=[""]*32
for q in range(32):
 r=q//4;f=(q%4)*2+(r&1)
 NM[q]="abcdefgh"[f]+str(r+1)
 for d,(df,dr) in enumerate(((-1,1),(1,1),(-1,-1),(1,-1))):
  a=r+dr;b=f+df
  if 0<=a<8 and 0<=b<8:
   ST[q][d]=a*4+(b>>1)
   c=a+dr;e=b+df
   if 0<=c<8 and 0<=e<8: JM[q][d]=c*4+(e>>1)
DR=[(),(0,1),(0,1,2,3),(2,3),(0,1,2,3)]
class Ab(Exception): pass
def jmps(b,sq,pc,s,path,taken,out):
 for d in DR[pc]:
  m=ST[sq][d];l=JM[sq][d]
  if m<0 or l<0 or b[l]: continue
  v=b[m]
  if not v or (s==0 and v<3) or (s==1 and v>2): continue
  b[sq]=0;b[m]=0;b[l]=pc
  path.append(l);taken.append(m)
  if (pc==1 and l>=28) or (pc==3 and l<4):
   out.append((tuple(path),tuple(taken)))
  else:
   k=len(out);jmps(b,l,pc,s,path,taken,out)
   if len(out)==k: out.append((tuple(path),tuple(taken)))
  path.pop();taken.pop();b[l]=0;b[m]=v;b[sq]=pc
def gen(b,s):
 caps=[]
 for q in range(32):
  p=b[q]
  if p and (p<3)==(s==0): jmps(b,q,p,s,[q],[],caps)
 if caps: return caps
 qui=[]
 for q in range(32):
  p=b[q]
  if not p or (p<3)==(s==1): continue
  for d in DR[p]:
   t=ST[q][d]
   if t>=0 and not b[t]: qui.append(((q,t),()))
 return qui
def ev(b,s):
 t=0
 for q,p in enumerate(b):
  if not p: continue
  r=q//4;f=(q%4)*2+(r&1)
  if p==1: v=100+4*r+(6 if r==0 else 0)
  elif p==3: v=100+4*(7-r)+(6 if r==7 else 0)
  else: v=200+min(f,7-f)+min(r,7-r)
  t+=v if p<3 else -v
 return t if s==0 else -t
def do(b,m):
 pth,cp=m;pc=b[pth[0]];sv=[b[c] for c in cp]
 b[pth[0]]=0
 for c in cp: b[c]=0
 b[pth[-1]]=pc+1 if (pc==1 and pth[-1]>=28) or (pc==3 and pth[-1]<4) else pc
 return pc,sv
def un(b,m,pc,sv):
 pth,cp=m;b[pth[0]]=pc;b[pth[-1]]=0
 for c,v in zip(cp,sv): b[c]=v
def qsc(b,s,a,be,pl):
 N[0]+=1
 if N[0]>L: raise Ab
 st=ev(b,s)
 if st>=be: return st
 if st>a: a=st
 mv=gen(b,s)
 if not mv: return -99999+pl
 # terminal check stays after stand-pat: tried before it, trials scored lower
 mv=[m for m in mv if m[1]]
 if not mv: return st
 mv.sort(key=lambda m:-len(m[1]))
 for m in mv:
  pc,sv=do(b,m)
  v=-qsc(b,1-s,-be,-a,pl+1)
  un(b,m,pc,sv)
  if v>a: a=v
  if a>=be: break
 return a
def srch(b,s,d,a,be,pl):
 N[0]+=1
 if N[0]>L: raise Ab
 mv=gen(b,s)
 if not mv: return -99999+pl
 if d<=0: return qsc(b,s,a,be,pl)
 k=(tuple(b),s);e=TT.get(k);bm=None
 if e and e[2]>=d:
  fl,v,_,bm=e
  if fl==0: return v
  if fl==1 and v>=be: return v
  if fl==2 and v<=a: return v
 if bm: mv.sort(key=lambda m:(m!=bm,-len(m[1])))
 else: mv.sort(key=lambda m:-len(m[1]))
 a0=a;best=-10**9;bb=mv[0]
 for m in mv:
  pc,sv=do(b,m)
  v=-srch(b,1-s,d-1,-be,-a,pl+1)
  un(b,m,pc,sv)
  if v>best: best=v;bb=m
  if best>a: a=best
  if a>=be: break
 TT[k]=(0 if best>a0 and best<be else 1 if best>=be else 2,best,d,bb)
 return best
def best(b,s):
 b=list(b)
 mv=gen(b,s)
 if len(mv)==1: return mv[0]
 bm=mv[0];N[0]=0
 for d in range(1,10):
  try:
   a=-10**9;bv=-10**9;cur=None
   mv.sort(key=lambda m:m!=bm)
   for m in mv:
    pc,sv=do(b,m)
    v=-srch(b,1-s,d-1,-10**9,-a,1)
    un(b,m,pc,sv)
    if v>bv: bv=v;cur=m
    if v>a: a=v
   bm=cur
  except Ab: break
 return bm
def post(p,o):
 q=urllib.request.Request(U+p,data=json.dumps(o).encode(),headers={"Content-Type":"application/json"})
 with urllib.request.urlopen(q,timeout=10) as r: return json.loads(r.read())
def play(g):
 ps=g["position"].split()
 mp={".":0,"b":1,"B":2,"w":3,"W":4}
 bd=[mp[c] for c in ps[0][:32]]
 s=0 if (ps[1] if len(ps)>1 else g.get("colour","black")[0])=="b" else 1
 m=best(bd,s)
 t="".join(NM[q] for q in m[0])
 return t if t in g.get("legal_moves",[]) else g["legal_moves"][0]
def main():
 while True:
  g=post("/game",{})
  if g.get("status")=="done": return
  while g.get("status")=="your_move":
   try: mv=play(g)
   except Exception: mv=g["legal_moves"][0]
   try: g=post("/move",{"game":g["game"],"move":mv})
   except Exception:
    try: g=post("/move",{"game":g["game"],"move":g["legal_moves"][0]})
    except Exception: g=post("/game",{})
if __name__=="__main__": main()
