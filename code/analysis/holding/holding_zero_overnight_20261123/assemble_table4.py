"""Compact Table 4 review data, preserving observed versus fitted estimands."""
from pathlib import Path
import csv,hashlib,json
import os
ROOT=Path(os.environ['STABLECOIN_ARCHIVE_ROOT']).resolve()
OUT=ROOT/'reports/holding-zero-overnight-20261123';OUT.mkdir(exist_ok=True)
SOURCES={}
def read(p):
    path=ROOT/p;raw=path.read_bytes();SOURCES[p]=dict(md5=hashlib.md5(raw).hexdigest(),bytes=len(raw))
    return list(csv.DictReader(x for x in raw.decode('utf-8-sig').splitlines() if not x.startswith('#')))
base='reports/transaction-fifo-20261123/supplemental/'
fpath=base+'family_merged/point_metrics.csv';family=read(fpath)
dpath=base+'prepared/deletion_point_estimates.csv';deletion=read(dpath)
opath='reports/holding-zero-overnight-20261123/accounting_v3/transaction_fifo_observed_deletions.csv';observed=read(opath)
apath='code/reviewer_tasks_20261106/t03_allocation/corrected/results/aft_role_ratios.csv';aft=read(apath)
cpath='code/reviewer_tasks_20261106/t03_allocation/corrected/results/comparison_pooled.csv';accounting=read(cpath)
cats=['Centralized exchange','Market maker','DeFi protocol','Bridge','Other (labeled)']
def select(rows,**key):
    result=[r for r in rows if all(r[k]==v for k,v in key.items())]
    if len(result)!=1:raise ValueError((key,len(result)))
    return result[0]
rows=[]
def add(name,rule,variant,family_name,obs,beta,bsource,osource):
    row=dict(row=name,accounting=rule,variant=variant,duration_family=family_name,observed_24h_pct=100*float(obs[0]),observed_7d_pct=100*float(obs[1]),
        share_estimand='observed departure / recorded inflow of retained population',beta_estimand='positive-duration AFT log-median ratio vs Unidentified',
        beta_source=bsource,share_source=osource)
    row.update({f'beta_{c}':beta[c] for c in cats});rows.append(row)
for variant,label in [('baseline','Transaction-first FIFO baseline'),('top5','Exclude five largest recipients'),('defi_top3','Exclude three largest DeFi contracts'),('bridge_top2','Exclude two largest bridges')]:
    o=select(observed,variant=variant)
    if variant=='baseline':b={c:float(select(family,variant='baseline',metric='holding_beta',category=c)['value']) for c in cats};bs=fpath
    else:b={c:float(select(deletion,target=variant,category=c)['beta']) for c in cats};bs=dpath
    add(label,'OLDER_TX',variant,'lognormal',(o['observed_24h'],o['observed_7d']),b,bs,opath)
for rule,label in [('FIFO_BASE','Block-priority FIFO'),('LIFO_S1','Block-priority LIFO'),('PROP_S1','Block-priority proportional'),('OLDER','Age-priority FIFO')]:
    o=select(accounting,rule=rule,group='ALL');b={c:float(select(aft,rule=rule,role=c)['beta']) for c in cats}
    add(label,rule,'baseline','lognormal',(o['h24_share'],o['d7_share']),b,apath,cpath)
for fam,label in [('loglogistic','Log-logistic positive durations'),('weibull','Weibull positive durations')]:
    o=select(observed,variant='baseline');b={c:float(select(family,variant=fam,metric='holding_beta',category=c)['value']) for c in cats}
    add(label,'OLDER_TX','baseline',fam,(o['observed_24h'],o['observed_7d']),b,fpath,opath)
p=OUT/'table4_positive_duration.csv'
with p.open('w',newline='',encoding='utf-8') as f:
    w=csv.DictWriter(f,fieldnames=list(rows[0]));w.writeheader();w.writerows(rows)
(OUT/'table4_positive_duration_sources.json').write_text(json.dumps(dict(sources=SOURCES,
 note='Weekly raw/epsilon encoding does not change any holding row. Accounting rows retain their original block-priority definitions. Category-deletion identities verified in accounting_v3/deletion_target_identity.csv. Shares are observed, not modeled joint mixtures. All entries are point estimates; interval exports remain separate.'),indent=2)+'\n')
print(p)
