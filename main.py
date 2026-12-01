import os,json,urllib.request as u
def R(s):r=s>>2;return r,2*(s&3)+(r&1)
J=[];S=[]
for s in range(32):
 r,c=R(s);j=[];t=[]
 for a,b in((1,-1),(1,1),(-1,-1),(-1,1)):
  x,y=r+a,c+b
  if 0<=x<8>0<=y<8:
   m=(x<<2)|(y>>1);t.append((a,m));X,Y=r+2*a,c+2*b
   if 0<=X<8>0<=Y<8:j.append((a,m,(X<<2)|(Y>>1)))
 J.append(j);S.append(t)
A=(0,4,8,12,18,26,38,0);W=[];K=[]
for s in range(32):
 r,c=R(s);W.append(100+A[r]+8*(r==0)+3*(3<=c<=4));K.append(306-abs(3.5-r)-abs(3.5-c))
def E(b):
 s=0
 for x,t,g in zip(b,(W,K,W,K),(1,1,-1,-1)):
  while x:l=x&-x;q=l.bit_length()-1;s+=g*t[q if g>0 else 31-q];x^=l
 return s
def C(wm,wk,bm,bk,w,s,k,p,cp,o):
 if w:A,B,Ee,F,pr=wm,wk,bm,bk,7
 else:A,B,Ee,F,pr=bm,bk,wm,wk,0
 op=Ee|F;oc=wm|wk|bm|bk;f=0
 for dr,m,l in J[s]:
  if not k and ((dr==1)!=w):continue
  if (op>>m)&1 and not (oc>>l)&1:
   f=1;a,b,c,d=A,B,Ee,F
   c&=~(1<<m);d&=~(1<<m)
   if k:b&=~(1<<s)
   else:a&=~(1<<s)
   n=k or (l>>2)==pr
   if n and not k:o.append((p+(l,),cp+(m,)))
   else:
    if n:b|=1<<l
    else:a|=1<<l
    C(*(a,b,c,d) if w else (c,d,a,b),w,l,n,p+(l,),cp+(m,),o)
 if not f and cp:o.append((p,cp))
def G(b,w):
 wm,wk,bm,bk=b;om,ok=(wm,wk) if w else (bm,bk);o=[]
 x=om|ok
 while x:
  l=x&-x;s=l.bit_length()-1;x^=l;C(wm,wk,bm,bk,w,s,(ok>>s)&1,(s,),(),o)
 if o:return o,1
 x=om|ok;oc=wm|wk|bm|bk
 while x:
  l=x&-x;s=l.bit_length()-1;x^=l;k=(ok>>s)&1
  for dr,d in S[s]:
   if not k and ((dr==1)!=w):continue
   if not (oc>>d)&1:o.append(((s,d),()))
 return o,0
def P(b,mv,w):
 wm,wk,bm,bk=b;p,cp=mv;s,e=p[0],p[-1]
 if w:A,B,Ee,F,pr=wm,wk,bm,bk,7
 else:A,B,Ee,F,pr=bm,bk,wm,wk,0
 k=(B>>s)&1;A&=~(1<<s);B&=~(1<<s)
 for c in cp:Ee&=~(1<<c);F&=~(1<<c)
 if k or (e>>2)==pr:B|=1<<e
 else:A|=1<<e
 return (A,B,Ee,F) if w else (Ee,F,A,B)
N=[0];D=15000;T={};L={};H={}
class X(Exception):pass
M=100000
def F(b,w,d,a,be,pl,q):
 N[0]+=1
 if (N[0]&1023)==0 and N[0]>D:raise X()
 if q>=40:
  s=E(b) if w else -E(b);return -15 if s>50 else (15 if s<-50 else 0)
 k=(b,w);e=T.get(k)
 if e and e[0]>=d:
  _,sc,fl,_=e
  if fl==0:return sc
  if fl==1 and sc>a:a=sc
  if fl==2 and sc<be:be=sc
  if a>=be:return sc
 mv,cp=G(b,w)
 if not mv:return -M+pl
 if d<=0:
  st=E(b) if w else -E(b)
  if st>=be:return be
  if st>a:a=st
  if not cp:return a
 bt=None;og=a;tm=e and e[3];kl=L.setdefault(pl,[])
 mv.sort(key=lambda m:(m==tm)*9+(m in kl)*8+(len(m[1])>0)*(7+len(m[1]))+H.get(m,0)//100,reverse=True)
 for i,m in enumerate(mv):
  nb=P(b,m,w);nq=0 if m[1] else q+1
  if i==0:sc=-F(nb,not w,d-1,-be,-a,pl+1,nq)
  else:
   sc=-F(nb,not w,d-1,-a-1,-a,pl+1,nq)
   if a<sc<be:sc=-F(nb,not w,d-1,-be,-a,pl+1,nq)
  if sc>a:a=sc;bt=m
  if a>=be:
   if not m[1]:
    if m not in kl:kl.insert(0,m);del kl[2:]
    H[m]=H.get(m,0)+d*d
   break
 fl=2 if a<=og else (1 if a>=be else 0)
 T[k]=(d,a,fl,bt)
 return a
def O(b,w,lg):
 bt=lg[0];T.clear();L.clear();H.clear();sc={}
 for d in range(1,13):
  N[0]=0;cu=None;ba=-M
  try:
   for m in lg:
    s=-F(P(b,m,w),not w,d-1,-M,M,1,not m[1]);sc[m]=s
    if s>ba:ba=s;cu=m
  except X:break
  if cu is None:break
  bt=cu;lg.sort(key=lambda m:-sc.get(m,-M))
 return bt
def ms(mv):return "".join(chr(97+R(s)[1])+str(R(s)[0]+1) for s in mv[0])
def ps(ms):
 p=[]
 for i in range(0,len(ms),2):
  c=ord(ms[i])-97;r=int(ms[i+1])-1;p.append((r<<2)|(c>>1))
 cp=[]
 for a,b in zip(p,p[1:]):
  ra,ca=R(a);rb,cb=R(b)
  if abs(rb-ra)==2:cp.append(((ra+rb)//2<<2)|((ca+cb)//2>>1))
 return (tuple(p),tuple(cp))
V=os.getenv("MAKEFUN_ENV_URL","").rstrip("/")
def cl(rt,o):
 q=u.Request(V+rt,data=json.dumps(o).encode(),headers={"Content-Type":"application/json"})
 with u.urlopen(q,timeout=30) as r:return json.load(r)
def main():
 g=cl("/game",{})
 while g["status"]!="done":
  if g["status"]=="over":g=cl("/game",{});continue
  n=g["game"];w=g.get("colour") in("black","b");b=(4095,0,4293918720,0);t=1
  for s in g.get("moves",[]):b=P(b,ps(s),t==1);t=3-t
  lg=g.get("legal_moves",[])
  if not lg:cl("/resign",{"game":n});g=cl("/game",{});continue
  mv=[ps(x) for x in lg];mv.sort(key=lambda m:-len(m[1]));g=cl("/move",{"game":n,"move":ms(O(b,w,mv))})
if __name__=="__main__":main()
