"""Stage current-paper weekly tables/figure data; never edit publication sources."""
from pathlib import Path
import os
import hashlib,json,re,shutil
import numpy as np,pandas as pd
ROOT=Path(os.environ.get('STABLECOIN_RESEARCH_ROOT',str(Path(os.environ['STABLECOIN_ARCHIVE_ROOT'])/'research')))
BASE=ROOT/'reports/no-epsilon-rerun-20261123';OUT=Path(os.environ['STABLECOIN_OUTPUT_ROOT'])/'weekly/readiness';OUT.mkdir(parents=True,exist_ok=True)
def read(p):return pd.read_csv(ROOT/p,comment='#')
sources={}
def source(p):
 p=Path(p);p=p if p.is_absolute()else ROOT/p
 assert p.exists(),p
 rel=p.resolve().as_posix();sources[rel]=hashlib.md5(p.read_bytes()).hexdigest();return rel
def emit(frame,name):frame.to_csv(OUT/name,index=False);return source(OUT/name)
rawsrc=Path(os.environ.get('NOEPS_DESCRIPTIVE_CSV',str(ROOT/'code/no_epsilon_rerun_20261123/inputs/descriptive_raw_panel.csv')));source(rawsrc)
d=pd.read_csv(rawsrc,dtype={'base':str,'wallet_episode':str});s=d.loc[d.H_S.eq(1)].copy()
assert len(d)==122511 and len(s)==49617 and s.M_S.eq(0).sum()==4427

# Supplementary histogram: exactly the old 50 interior bins and end masses.
oldh=read('tex/assets/corrected-data/p0/v28-data/imbalance_histogram.csv')
hist=[]
for r in oldh.to_dict('records'):
 v=s.M_S if r['role']=='All'else s.loc[s.role.eq(r['role']),'M_S']
 if str(r['bin']).startswith('M = 0'):n=v.eq(0).sum()
 elif str(r['bin']).startswith('M = 1'):n=v.eq(1).sum()
 else:n=(v.gt(0)&v.lt(1)&v.ge(r['lo'])&v.lt(r['hi'])).sum()
 r['weeks']=int(n);hist.append(r)
hist=pd.DataFrame(hist)
for g,z in hist.groupby('role'):assert z.weeks.sum()==(len(s)if g=='All'else s.role.eq(g).sum())
emit(hist,'imbalance_histogram.csv')
oldgf=read('tex/assets/corrected-data/p0/v28-data/near_offsetting_by_gross_flow.csv')
s['flowbin']=np.clip(np.searchsorted(np.arange(1.5,10,.5),np.log10(s.A_S),side='right')+1,1,18)
gf=[]
for r in oldgf.to_dict('records'):
 z=s.loc[s.flowbin.eq(r['bin_index'])&(True if r['role']=='All'else s.role.eq(r['role']))]
 assert len(z)==r['weeks'],r
 r['share_M_S_lt_0.1']=z.M_S.lt(.1).mean()if len(z)else np.nan
 r['shown_in_plot']='TRUE'if len(z)>=30 else'FALSE';gf.append(r)
emit(pd.DataFrame(gf),'near_offsetting_by_gross_flow.csv')

cats=['Centralized exchange','Market maker','DeFi protocol','Bridge','Other (labeled)','Unidentified','All']
obs_path='code/no_epsilon_rerun_20261123/retrieved/observed/observed_table3_raw.csv';source(obs_path);ob=read(obs_path)
family_path='reports/no-epsilon-rerun-20261123/cluster/family/standardized_shares.csv';source(family_path);fa=read(family_path)
defs=[('Model free baseline','baseline',.1,'baseline'),('Alternative datasets','band_1001_10000',.1,'Ranks 1,001--10,000'),('Alternative datasets','sc_count',.1,'Stablecoin activity'),('Alternative datasets','mixed_ranksum',.1,'Combined activity'),('Alternative datasets','sc_usd',.1,'Stablecoin value'),('Flow construction','no_threshold',.1,'No $1 threshold'),('Flow construction','baseline',.05,'Balance definition I < 0.05'),('Flow construction','baseline',.2,'Balance definition I < 0.2')]
t=[]
for section,arm,threshold,label in defs:
 z=ob.loc[ob.arm.eq(arm)&ob.threshold.eq(threshold)].set_index('category');assert set(z.index)==set(cats)
 key='recoded_share_pct'if label=='Previous epsilon recoding'else'share_pct'
 t.append(dict(section=section,label=label,estimand='observed wallet-week share',**{g:float(z.loc[g,key])for g in cats}))
for tag,label in [('LN','Logit-normal (primary model)'),('OB','Ordered beta'),('G1','Gamma on odds'),('B1','Three-part beta')]:
 z=fa.loc[fa.model.eq(tag)].set_index('category');t.append(dict(section='Imbalance distributions',label=label,estimand='common-predictor standardized fitted share',**{g:100*float(z.loc[g,'probability'])for g in cats}))
emit(pd.DataFrame(t),'table3_raw.csv')

calpath='reports/no-epsilon-rerun-20261123/cluster/baseline_merged/calibration_point.csv';cipath='reports/no-epsilon-rerun-20261123/cluster/baseline_merged/calibration_pointwise_intervals.csv'
source(calpath);source(cipath);cal=read(calpath).set_index('category');ci=read(cipath)
ct=[]
for metric,name in [('I0','Offsetting flows, I=0'),('I_lt_0.1','Balanced flows, I<0.1'),('I1','One-sided flows, I=1')]:
 r=ci.loc[ci.category.eq('All')&ci.metric.eq(metric)].iloc[0]
 ct.append(dict(label=name,observed=100*cal.loc['All','obs_'+metric],fitted=100*r.estimate,lower=100*r.lower,upper=100*r.upper))
emit(pd.DataFrame(ct),'weekly_calibration_table.csv')
parameters=source('reports/no-epsilon-rerun-20261123/cluster/baseline_merged/parameter_intervals.csv')
rank=pd.read_csv(Path(os.environ['STABLECOIN_OUTPUT_ROOT'])/'weekly/descriptive/weekly-imbalance-by-flow-rank.csv',comment='#')
rank['balanced_pct']=100*(rank.I_zero+rank.I_low)/rank.observations;rank['zero_pct']=100*rank.I_zero/rank.observations
emit(rank,'figure3_bin_summary.csv')
year=s.assign(year=pd.to_datetime(s.week).dt.year,balanced=s.M_S.lt(.1)).groupby(['year','role']).balanced.agg(['mean','size']).reset_index();emit(year,'annual_category_balance.csv')
pooled=s.assign(year=pd.to_datetime(s.week).dt.year).groupby('year').M_S.apply(lambda x:100*x.lt(.1).mean())
summary={'weekly_rows':len(d),'active_rows':int(d.Z.sum()),'stablecoin_active_rows':len(s),'positive_imbalance_rows':int(s.M_S.gt(0).sum()),'interior_rows':int((s.M_S.gt(0)&s.M_S.lt(1)).sum()),'interior_below_002':int((s.M_S.gt(0)&s.M_S.lt(.02)).sum()),'zero_rows':int(s.M_S.eq(0).sum()),'one_rows':int(s.M_S.eq(1).sum()),'balanced_rows':int(s.M_S.lt(.1).sum()),'balanced_pct':100*s.M_S.lt(.1).mean(),'median_imbalance':float(s.M_S.median()),'both_directions_pct':100*s.M_S.lt(1).mean(),'mean_total_flow_usd':float(s.A_S.mean()),'annual_pooled_balance_pct':pooled.to_dict(),'zero_pct_by_flow_bin_range':[rank.zero_pct.min(),rank.zero_pct.max()],'balanced_below_half_bins':rank.loc[rank.balanced_pct.lt(50),'bin'].tolist(),'previous_recoding_row_note':'Reverse sensitivity preserves the previous construction, instead of retaining a redundant no-epsilon row.'}
(OUT/'descriptive_numbers.json').write_text(json.dumps(summary,indent=2)+'\n');source(OUT/'descriptive_numbers.json')


(OUT/'source_hashes.json').write_text(json.dumps(sources,indent=2)+'\n')
print('Raw weekly summaries and current Table B.1 exported; no previous-recoding row.')
