"""Audit aggregate contrasts and independently resample grouped net changes."""
import csv,json
from pathlib import Path
import numpy as np
base=Path(__file__).resolve().parent
p=base/'data'
def read(name):
 with (p/(name+'.csv')).open(encoding='utf-8-sig') as f:return list(csv.DictReader(f))
s,b,h=map(read,['scope','scope_bands','scope_hist'])
assert (p/'scope.csv').read_bytes()==(base/'source/fig3/data/scope.csv').read_bytes()
out={}
rng=np.random.default_rng(20261214)
for x in s:
 key=x['method']+'_'+x['cap']
 assert key not in out
 z=[v for v in b if v['id']==key]
 assert len(z)==3 and set(t['band'] for t in z)=={'low','mid','high'}
 for i,j in [('n','n'),('baseline','before'),('hits','after'),('g','g'),('d','d')]:
  assert int(x[i])==sum(int(r[j]) for r in z)
 for v in z:assert int(v['after'])-int(v['before'])==int(v['g'])-int(v['d'])
 assert int(x['low_hits'])==int(next(t['after'] for t in z if t['band']=='low'))
 n,net=int(x['n']),int(x['net'])
 assert n==int(x['unchanged_first']) and abs(100*net/n-float(x['pp']))<1.e-9
 assert net==int(x['g'])-int(x['d'])==int(x['hits'])-int(x['baseline'])
 a,d,m=np.array([[int(v[j]) for j in ['size','net','groups']] for v in h if v['id']==key]).T
 assert a@m==n and d@m==net and m.sum()==int(x['clusters'])
 w=rng.multinomial(m.sum(),m/m.sum(),size=10000)
 lo,hi=np.quantile(100*(w@d)/(w@a),[.025,.975])
 out[key]=[net,round(float(lo),4),round(float(hi),4)]
for k in range(1,5):
 assert out['step_'+str(k)][0]==out['hist_svc_'+str(k)][0]-out['hist_svc_'+str(k-1)][0]
assert out['hist_svc_4'][0]==out['hist_svc_donor_4'][0]==-128
assert out['rrf_minus_pool_all'][0]==out['rrf_all'][0]-out['pool_all'][0]
for row in read('label_overlap'):
 assert int(row['positive'])+int(row['zero'])==int(row['n'])
 assert int(row['half'])<=int(row['positive']) and int(row['shared_only_positive'])<=int(row['positive'])
print(json.dumps({'contrast_count':len(out),'draws':10000,'seed':20261214,'net_and_ci_pp':out},indent=2))
