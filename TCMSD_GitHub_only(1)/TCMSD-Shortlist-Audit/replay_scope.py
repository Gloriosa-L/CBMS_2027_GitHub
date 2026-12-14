"""Local replay. Arguments: CPU run directory, formal case_ranks.csv.gz, BGE logits.npz, output folder."""
from pathlib import Path
import sys,hashlib,json,csv,gzip
from collections import Counter
import numpy as np
from scipy.special import softmax
cache,formal,logits,out=map(Path,sys.argv[1:])
out.mkdir(exist_ok=True,parents=True)
def stream(p):
 with gzip.open(p,'rt',encoding='utf-8-sig') as f:yield from csv.DictReader(f)
def save(name,rows):
 with (out/(name+'.csv')).open('w',encoding='utf8',newline='') as f:
  w=csv.DictWriter(f,fieldnames=list(rows[0]));w.writeheader();w.writerows(rows)
def check(p,h):
 assert hashlib.sha256(p.read_bytes()).hexdigest()==h
 return np.load(p,allow_pickle=False)
def lock(x):return json.loads((cache/x/'prediction_lock.json').read_text())
L=lock('bge')
b=check(cache/'bge/locked_predictions.npz',L['sha256'])
t=check(cache/'tcmsd/locked_predictions.npz',lock('tcmsd')['sha256'])
z=check(cache/'tcmsd/review_scores.npz',L['review_scores_sha256'])
enc=check(logits,L['bge_logits_sha256'])
eq=np.testing.assert_array_equal
voc=b['vocabulary']
for f in [t,enc,z]:eq(f['vocabulary'],voc)
for f in [t,enc]:eq(f['ids'].astype(str),b['ids'].astype(str))
H=t['legacy_anchor'];eq(b['legacy_anchor'],H)
A=b['anchor']
def order(z):return np.argsort(-z,axis=1,kind='stable')
def ranks(z):return np.argsort(order(z),axis=1)+1
def protect(a,s):
 s=s.copy();s[np.arange(len(s)),a[:,0]]=-np.inf
 return np.c_[a[:,0],order(s)[:,:4]]
B=enc['two_fields_test_logits'];V=z['primary'];G=z['auxiliary_sgd']
eq(order(B)[:,:5],A);eq(protect(H,V),t['legacy_fused_transfer'])
spec=L['specs']['three_ordinary']
mats=[B,V,G]
fusion=sum(w*softmax(m/T,axis=1) for w,T,m in zip(spec['weights'],spec['temperatures'],mats))
eq(protect(A,fusion),b['three_ordinary'])
def path(a,s,donor='rear'):
 target=protect(a,s)
 # Add new labels in target order. Remove labels absent from the target, lowest original rank first.
 inv=ranks(s)
 p=[a.copy() for i in range(5)]
 for i,(x,u) in enumerate(zip(a,target)):
  add=[j for j in u if j not in x]
  rem=[j for j in range(4,0,-1) if x[j] not in u]
  if donor=='source':rem.sort(key=lambda j:inv[i,x[j]],reverse=True)
  assert len(add)==len(rem)
  for k,(j,c) in enumerate(zip(rem,add),1):
   for nxt in p[k:]:nxt[i,j]=c
 eq(np.sort(p[-1]),np.sort(target))
 p[-1]=target
 return p
paths={'hist_svc':path(H,V),'hist_svc_donor':path(H,V,'source'),'hist_sgd':path(H,G),'hist_bge':path(H,B),'bge_svc':path(A,V)}
eq(paths['hist_svc'][-1],t['legacy_fused_transfer'])
rr=sum(1./(60+ranks(x)) for x in mats)
wr=sum(w/(60+ranks(x)) for x,w in zip(mats,spec['weights']))
R=protect(A,rr);W=protect(A,wr)
Y=[r for r in stream(formal) if r['model']=='zybert' and r['arm']=='direct' and r['seed']=='6791']
N=len(Y);assert N==5486
eq([int(r['public_row']) for r in Y],np.arange(N))
y,group=[np.array([int(r[k]) for r in Y]) for k in ['gold_label_index','duplicate_group']]
for file in ('tcmsd','bge'):
 rows=[r for r in stream(cache/file/'case_decisions.csv.gz') if r['arm']=='legacy_anchor']
 eq([int(r['gold_label_index']) for r in rows],y);eq([int(r['row_id']) for r in rows],np.arange(N))
 eq([[int(r[f'r{i}']) for i in range(1,6)] for r in rows],H)
n=z['class_train_count'][y]; low=n<=19
assert low.sum()==89
def hit(x):return (x==y[:,None]).any(1).astype(int)
def swaps(a,u):return 5-(a[:,:,None]==u[:,None,:]).any(2).sum(1)
raw=[];hist=[];band=[]
allrows=np.ones(N,bool)
def comp(method,k,a,u,mask=allrows):
 eq(a[:,0],u[:,0]);assert (np.diff(np.sort(u),axis=1)>0).all()
 count=swaps(a,u)[mask]
 ha,hb=hit(a)[mask],hit(u)[mask];delta=hb-ha
 g,d=(delta>0).sum(),(delta<0).sum()
 name=method+'_'+str(k)
 groups=np.unique(group[mask],return_inverse=True)[1]
 ns=np.bincount(groups);ds=np.bincount(groups,weights=delta).astype(int)
 ct=Counter(zip(ns,ds));pairs=sorted(ct)
 for l,h in pairs:hist.append(dict(id=name,size=l,net=h,groups=ct[l,h]))
 # Same ordered-cluster draw as the existing CPU protocol.
 rng=np.random.default_rng(901)
 vals=[]
 if g+d:
  for j in range(20):
   draw=rng.integers(0,len(ns),(100,len(ns)))
   vals.extend(100*ds[draw].sum(1)/ns[draw].sum(1))
 lo,hi=np.quantile(vals or [0],[.025,.975])
 r=dict(method=method,cap=k,n=len(ha),clusters=len(ns),baseline=ha.sum(),hits=hb.sum(),edited=(count>0).sum(),replacements=count.sum(),g=g,d=d,net=g-d,pp=100*(g-d)/len(ha),lo=lo,hi=hi,low_hits=hb[low[mask]].sum(),unchanged_first=len(ha))
 raw.append(r)
 for bd,m in [('low',low),('mid',(n>19)&(n<140)),('high',n>=140)]:
  sel=m[mask];q=delta[sel]
  band.append(dict(id=name,band=bd,n=sel.sum(),before=ha[sel].sum(),after=hb[sel].sum(),g=(q>0).sum(),d=(q<0).sum()))
 if method in ('hist_svc','hist_svc_donor','bge_svc','step','hist_sgd','hist_bge') or k=='all':print(method,k,*[round(float(r[j]),3) for j in ['hits','edited','g','d','pp','lo','hi','low_hits']])
for name,p in paths.items():
 for k,u in enumerate(p):
  eq(swaps(p[0],u),np.minimum(k,swaps(p[0],p[-1])))
  comp(name,k,p[0],u)
  if name=='hist_svc' and k:
   comp('step',k,p[k-1],u)
   comp('strict',k,H,u,np.array([int(r['strict_masked']) for r in Y],bool))
   comp('full_minus_cap',k,u,p[-1])
  if name in ('hist_sgd','hist_bge') and k:comp(name+'_vs_svc',k,paths['hist_svc'][k],u)
for key,a,u in [('rrf',A,R),('weighted_rrf',A,W),('pool',A,b['three_ordinary']),('rrf_minus_pool',b['three_ordinary'],R),('weighted_minus_pool',b['three_ordinary'],W),('legacy_gate',H,t['legacy_direct_consensus']),('BGE_full',A,b['consensus_protected'])]:comp(key,'all',a,u)
save('scope',raw);save('scope_hist',hist);save('scope_bands',band)
def similarity(i,j):
 a,b1=[set(str(voc[x]).removesuffix('证')) for x in (i,j)]
 return len(a&b1)/len(a|b1)
lex=[]
for name,a,u in [('historical_svc',H,paths['hist_svc'][-1]),('bge',A,b['consensus_protected'])]+[(m,*[np.array([[int(r[f'rank{j}']) for j in range(1,6)] for r in stream(formal) if r['model']==m and r['seed']=='6791' and r['arm']==arm]) for arm in ['direct','with_rear_policy']]) for m in ['zybert','macbert']]:
 eq(a[:,0],u[:,0])
 for desc,mask in [('displaced',hit(a)>hit(u)),('recovered',hit(a)<hit(u))]:
  vals=[];stay=[]
  for i in np.where(mask)[0]:
   rest=set(a[i] if desc=='displaced' else u[i])-{y[i]}
   vals.append(max(similarity(y[i],j) for j in rest))
   stay.append(max(similarity(y[i],j) for j in set(a[i])&set(u[i])))
  lex.append(dict(method=name,state=desc,n=len(vals),zero=sum(v==0 for v in vals),positive=sum(v>0 for v in vals),half=sum(v>=.5 for v in vals),median=np.median(vals),shared_only_positive=sum(v>0 for v in stay)))
print(lex);save('label_overlap',lex)
print('caps',np.bincount(swaps(H,paths['hist_svc'][-1])))

