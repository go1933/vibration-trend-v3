import json,math,os,sys
L=math.log
def md(a):
 s=sorted(a);n=len(s)
 return s[n//2] if n%2 else .5*(s[n//2-1]+s[n//2])
def fl(t,l):
 n=len(t);f=[0]*n
 o=sorted(l);bg=se=0;cu=-1
 for j in range(n-1):
  g=o[j+1]-o[j]
  if g>bg:se,bg,cu=bg,g,j
  elif g>se:se=g
 if bg<.3 or cu<0:return f
 if se>0 and bg<1.5*se:return f
 lo=[i for i in range(n) if l[i]<=o[cu]];hi=[i for i in range(n) if l[i]>o[cu]]
 if len(hi)<15:
  if len(hi)<4 or bg<2:return f
  fh=min(t[i] for i in hi);la=sum(1 for i in lo if t[i]>fh);hs=set(hi)
  wn=sum(1 for i in hi if i-1 in hs or i+1 in hs)
  if la<3 or wn<.7*len(hi):return f
  for i in lo:f[i]=1
  return f
 lt=sorted(t[i] for i in lo);ht=sorted(t[i] for i in hi)
 def mg(a):
  d=[a[j+1]-a[j] for j in range(len(a)-1)]
  return md(d) if d else 0
 hb=sum(1 for x in ht if x<lt[0]);hn=sum(1 for x in ht if lt[0]<=x<=lt[-1])
 sp=mg(lt)>8*max(mg(ht),1e-9)
 rg=len(lo)>=6 and lt[-1]-lt[0]>=10 and hb<=2 and hn<=max(2,.25*len(lo)) and not sp and not(ht[-1]-ht[0]<14 and lt[-1]<ht[0])
 if rg:return f
 for i in lo:f[i]=1
 return f
def tc(c,a,p):
 m=len(c)
 if m<2:return "no_change",None
 b=md(c[:max(6,m-10)]);r=0
 for i in range(m-1,-1,-1):
  if c[i]>b+.223:r+=1
  else:break
 if r==6:return "insufficient_data",None
 if 2<=r<=5 or r>=7:
  q=m-r;z=p[q];lp=a[z-1] if z>0 else a[0];mi=.5*(lp+a[z])
  if a[-1]-mi<7:return "insufficient_data",None
 return "no_change",None
def rs(t,l,f,o):
 a=b=None
 for i in range(len(t)):
  if t[i]<o and not f[i]:a=i
  if b is None and t[i]>=o and not f[i]:b=i
 if a is None or b is None:return False
 if t[b]-t[a]>=7:
  nx=[l[i] for i in range(b,len(t)) if not f[i]][:8]
  if nx and l[b]>=max(nx)-.1:return True
 bl=[i for i in range(len(t)) if a<i<b and f[i]]
 if len(bl)<4:return False
 return t[bl[-1]]-t[bl[0]]>=2
def ds(c,t):
 m=len(c);i=0
 while i<m:
  b=md(c[max(0,i-10):i]) if i>0 else md(c[:10])
  if c[i]>b+.405:
   j=i
   while j+1<m and c[j+1]>b+.405:j+=1
   if j-i+1>=3 and t[j]-t[i]>=2 and i>=6:
    tl=c[j+1:j+6]
    if len(tl)>=3 and sum(1 for x in tl if x<b+.262)>=3:
     rn=0;r=0
     while r<m:
      if c[r]>b+.405:
       s=r
       while r+1<m and c[r+1]>b+.405:r+=1
       if r-s+1>=3:rn+=1
      r+=1
     if rn>=2:return None
     pr=[k for k in range(m) if t[k]<t[i]];po=[k for k in range(m) if t[k]>=t[i]]
     if len(pr)>=6 and pr and t[pr[-1]]-t[pr[0]]>=10 and len(po)>=7 and t[po[-1]]-t[po[0]]>=14:
      return .5*(t[i-1]+t[i]) if i>0 else t[0]
   i=j+1
  else:i+=1
 return None
def dc(x):
 s=repr(float(x))
 return 0 if "." not in s else len(s.split(".")[1])
def asn(ct,cl,co):
 cm=len(ct);lg=[i for i in range(cm) if dc(ct[i])>=8]
 if not lg:return None
 gd=[]
 for i in range(cm-1):
  if not all(i<=j<=i+1 for j in lg):continue
  mi=.5*(ct[i]+ct[i+1])
  if abs(mi-co)>10:continue
  if i+1>=cm-5:continue
  bf=cl[max(0,i-2):i+1];af=cl[i+1:i+4]
  if not bf or not af:continue
  if md(af)>md(bf)+.14:gd.append((abs(mi-co),mi))
 if not gd:return None
 gd.sort();return gd[0][1]
def solve(t,v):
 try:return _cl(t,v)
 except Exception:return "insufficient_data",None
def _cl(t,v):
 n=len(t)
 if n<4 or len(v)!=n:return "insufficient_data",None
 lg=[L(max(x,1e-12)) for x in v];fl2=fl(t,lg)
 ac=[i for i in range(n) if not fl2[i]]
 if len(ac)<15 or t[ac[-1]]-t[ac[0]]<14:return "insufficient_data",None
 at=[t[i] for i in ac];al=[lg[i] for i in ac]
 m=len(al);gl=[0]*m
 for i in range(m):
  w=al[max(0,i-2):min(m,i+3)];ce=md(w);ma=md([abs(x-ce) for x in w])
  if abs(al[i]-ce)>max(.35,4*ma):gl[i]=1
  if 0<i<m-1 and al[i]-max(al[i-1],al[i+1])>.35:gl[i]=1
 cn=[ac[i] for i in range(m) if not gl[i]]
 if len(cn)<15:cn=ac
 cl=[lg[i] for i in cn];ct=[t[i] for i in cn];cm=len(cn)
 pa={x:p for p,x in enumerate(ac)};cp=[pa[i] for i in cn]
 sp=ct[-1]-ct[0];bw=sp/180;bn={}
 for i in range(cm):bn.setdefault(int(ct[i]//bw),[]).append(i)
 ky=sorted(bn);bt=[ct[bn[k][0]] for k in ky];bv=[md([cl[i] for i in bn[k]]) for k in ky]
 B=len(ky);mn=sum(bv)/B;ce=[x-mn for x in bv];en=sum(x*x for x in ce)
 if en<=0:return tc(cl,at,cp)
 bs=(0,0,0,0)
 for k in range(1,B):
  if bt[k-1]-bt[0]<10:continue
  a2=0;cnt=0
  for j in range(k,B):
   a2+=ce[j];cnt+=1
   if a2>0 and (j==B-1 or (bt[B-1]-bt[j]>6 and 1<=bt[j]-bt[k]<=14)):
    sc=a2*a2/(cnt-cnt*cnt/B)
    if sc>bs[0]:bs=(sc,0 if j==B-1 else 1,k,j+1)
  if bt[B-1]-bt[k]>=14:
   for p in (1,.7):
    sx=sxx=sxy=0
    for j in range(k,B):
     x=(bt[j]-bt[k])**p;sx+=x;sxx+=x*x;sxy+=x*ce[j]
    dn=sxx-sx*sx/B
    if sxy>0 and dn>0:
     sc=sxy*sxy/dn
     if sc>bs[0]:bs=(sc,2,k,B)
 sc,ty,k,e2=bs
 if sc<=.3*en:
  s2=ds(cl,ct)
  if s2 is not None and not rs(t,lg,fl2,s2):return "spike_recovery",min(max(s2,t[0]),t[-1])
  return tc(cl,at,cp)
 pp=bv[:k]+bv[e2:];b2=md(pp) if pp else bv[0];el=md(bv[k:e2])-b2
 if el<.14:
  s2=ds(cl,ct)
  if s2 is not None and not rs(t,lg,fl2,s2):return "spike_recovery",min(max(s2,t[0]),t[-1])
  return tc(cl,at,cp)
 op=sorted(pp)
 if op and op[-len(op)//9]>=b2+.7*el:return tc(cl,at,cp)
 if ty==2:
  sb=md(bv[:k]) if k>0 else bv[0];e3=md(bv[-max(1,B//3):]);re=e3-sb
  if re<=0:on=.5*(bt[k-1]+bt[k]) if k>0 else bt[0]
  else:
   sm=[md(cl[max(0,i-1):min(cm,i+2)]) for i in range(cm)]
   dp=sb+max(.1*re,.12);cb=sb+.7*re;on=None;i=0
   while i<cm and on is None:
    if sm[i]>dp:
     nx=sm[i:i+3]
     if len(nx)>=2 and md(nx)>dp:
      j=i;rc=False
      while j<cm:
       if sm[j]>=cb:rc=True;break
       w3=sm[j:min(cm,j+3)]
       if len(w3)>=2 and md(w3)<=dp:break
       j+=1
      if rc:on=.5*(ct[i-1]+ct[i]) if i>0 else ct[0]
      else:i=j+1;continue
    i+=1
   if on is None:
    th=sb+.15*re;ht=sb+.7*re;hx=cm-1
    for i in range(cm):
     if sm[i]>ht:hx=i;break
    l2=None
    for i in range(hx,-1,-1):
     if sm[i]<=th:l2=i;break
    if l2 is None:on=ct[0]
    elif l2>=cm-1:on=ct[-1]
    else:on=.5*(ct[l2]+ct[l2+1])
 else:
  ot=b2+.3*el;s0=0
  while s0<cm and ct[s0]<bt[k]:s0+=1
  o2=s0
  while o2>0 and md(cl[max(0,o2-3):o2])>ot:o2-=1
  on=.5*(ct[o2-1]+ct[o2]) if o2>0 else ct[0]
 sn=asn(ct,cl,on)
 if sn is not None:on=sn
 pr=[i for i in range(cm) if ct[i]<on];po=[i for i in range(cm) if ct[i]>=on]
 ps=ct[pr[-1]]-ct[pr[0]] if pr else 0;qs=ct[po[-1]]-ct[po[0]] if po else 0
 if len(pr)<6 or ps<10 or len(po)==6 or 7<=qs<14:return "insufficient_data",None
 if len(po)<6 or qs<7:return tc(cl,at,cp)
 pb=bv[k:e2];th=max(1,len(pb)//3);er=md(pb[:th]);lt=md(pb[-th:])
 if ty==2:lb="sustained_rise" if lt-er>=.2 else "step_stable"
 elif ty==1:
  rv=md(bv[e2:]) if e2<B else b2
  lb="spike_recovery" if rv<b2+.5*el else "step_stable"
  if lb=="spike_recovery":
   sg=bv[k:e2]
   if len(sg)>=3 and bt[e2-1]-bt[k]>=7:
    pk=max(sg);tp=sum(1 for x in sg if x>=pk-.2)/len(sg);eg=md(sg[:2]+sg[-2:])
    if tp>=.35 and pk-eg<.3:lb="no_change"
 else:
  if lt<b2+.5*el:lb="spike_recovery" if er>=b2+.14 else "no_change"
  else:lb="step_stable"
 if lb=="no_change":return "no_change",None
 if lb=="spike_recovery" and rs(t,lg,fl2,on):return "no_change",None
 on=min(max(on,t[0]),t[-1])
 return lb,on
def rc(a,b):
 try:
  with open(a,encoding="utf-8") as f:d=json.load(f)
  lb,on=solve(d["timestamps"],d["values"])
 except Exception:lb,on="insufficient_data",None
 os.makedirs(os.path.dirname(b) or ".",exist_ok=True)
 with open(b,"w",encoding="utf-8") as f:f.write(json.dumps({"label":lb,"onset_time":on}))
def main(a):
 if len(a)>=3:rc(a[1],a[2]);return 0
 i=os.environ.get("MAKEFUN_INPUT_DIR","/input");o=os.environ.get("MAKEFUN_OUTPUT_DIR","/output")
 try:nm=sorted(x for x in os.listdir(i) if x.endswith(".in"))
 except OSError:nm=[]
 for n in nm:rc(os.path.join(i,n),os.path.join(o,n[:-3]+".out"))
 return 0
if __name__=="__main__":sys.exit(main(sys.argv))
