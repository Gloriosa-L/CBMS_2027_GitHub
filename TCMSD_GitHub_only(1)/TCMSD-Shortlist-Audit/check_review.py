"""Recompute pre-adjudication agreement and reconcile published support counts."""
from pathlib import Path
import csv
from collections import Counter

base = Path(__file__).resolve().parent
folder = base / 'data' / 'review'
def read(name):
    with (folder / name).open(encoding='utf-8-sig', newline='') as f:
        return list(csv.reader(f))[1:]

def kappa(groups):
    cells = Counter()
    for group,item,a,b,n in read('contingency.csv'):
        if group in groups and item == '相对比较':
            cells[a,b] += int(n)
    n = sum(cells.values())
    same = sum(v for (a,b),v in cells.items() if a==b)
    left,right = Counter(),Counter()
    for (a,b),v in cells.items():
        left[a]+=v
        right[b]+=v
    chance=sum(left[a]*right[a] for a in left)
    return n,same,(n*same-chance)/(n*n-chance)

for (label,n,s,k),groups in zip(read('agreement.csv'),[['全部'],['恢复','置换'],['置换']],strict=True):
    N,S,K = kappa(groups)
    assert (int(n),int(s))==(N,S) and abs(K-float(k))<.000001
    print('Agreement',S,N,round(K,6))

r = {row[0]:row for row in read('adjudicated.csv')}
assert (folder/'adjudicated.csv').read_bytes()==(base/'source/schematic/data/review.csv').read_bytes()
def values(key):
    row = r[key]
    ns = list(map(int,row[3:8]))
    assert sum(ns)==int(row[1])
    assert abs(float(row[9])-100*(ns[0]-ns[1])/sum(ns))<.0051
    return ns
for key in r: values(key)
def total(rows): return [sum(x) for x in zip(*rows)]
for kind,limit in [('置换',4),('恢复',2)]:
    assert total([values(f'{kind}第{i}步') for i in range(1,limit+1)])==values(kind)
assert total([values(f'置换第{i}步') for i in (3,4)])==values('后两步置换')==[26,1,0,16,0]
bands=[list(map(int,x[1:])) for x in read('bands.csv')]
assert total(bands[:3])==bands[3]==[159,86,16,4,53]
assert bands[3][1:]==values('置换')[:4]
assert bands[0][1:]==values('低频置换')[:4]
assert 159+31+89-bands[0][0]==262
assert values('恢复')==[12,11,0,8,0]
assert values('低频')==[38,17,8,26,0]
assert [int(i) for i in read('adjudication_counts.csv')[0][1:]]==[262,248,14,14,0]
assert next(list(map(int,row[3:])) for row in read('support.csv') if row[0]=='低频' and row[2]=='参考支持')==[25,54,2,8,0]
print('Historical displacements, recoveries and low-frequency review verified.')

