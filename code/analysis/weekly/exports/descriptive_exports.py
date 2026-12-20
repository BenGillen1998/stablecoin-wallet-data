"""Prepare raw-response paper data alongside current assets; never publish them."""
from pathlib import Path
import os
import hashlib,json
import numpy as np
import pandas as pd
HERE=Path(__file__).resolve().parent
R=Path(os.environ.get('STABLECOIN_RESEARCH_ROOT',str(Path(os.environ['STABLECOIN_ARCHIVE_ROOT'])/'research')))
OUT=Path(os.environ['STABLECOIN_OUTPUT_ROOT'])/'weekly/descriptive'
OUT.mkdir(parents=True,exist_ok=True)
src=Path(os.environ.get('NOEPS_DESCRIPTIVE_CSV',str(R/'code/no_epsilon_rerun_20261123/inputs/descriptive_raw_panel.csv')))
d=pd.read_csv(src,dtype={'base':str,'wallet_episode':str})
assert len(d)==122511 and d.H_S.sum()==49617 and d.base.nunique()==1000
assert not d.duplicated(['base','week']).any()
s=d.loc[d.H_S.eq(1)].copy()
assert s.M_S.eq(s.M_S_raw).all() and s.M_S.eq(0).sum()==4427
oldbins=pd.read_csv(R/'tex/assets/corrected-data/p0/table-data/imbalance_bins.csv',comment='#')
rows=[]
for row in oldbins.to_dict('records'):
    asset=row['asset'];col,eligible=('M_E','H_E') if asset=='Ether' else ('M_S','H_S')
    x=d.loc[d[eligible].eq(1),col]
    mask={'I = 0':x.eq(0),'0 < I < 0.1':x.gt(0)&x.lt(.1),
          '0.1 <= I <= 0.9':x.ge(.1)&x.le(.9),'I > 0.9':x.gt(.9),
          'I = 1':x.eq(1),'I >= 0.1':x.ge(.1),
          'I < 0.1 (cumulative)':x.lt(.1),'I <= 1e-3 (cumulative)':x.le(.001)}[row['bin']]
    row.update(wallet_weeks=int(mask.sum()),denominator_count=len(x),share=mask.mean(),share_pct_1dp=f'{100*mask.mean():.1f}')
    rows.append(row)
bins=pd.DataFrame(rows);bins.to_csv(OUT/'imbalance_bins.csv',index=False)
s['bin'],edges=pd.qcut(s.A_S,20,labels=False,retbins=True)
rows=[]
for k,g in s.groupby('bin'):
    v=g.M_S
    rows.append(dict(bin=k+1,percentile_lo=k*5,percentile_hi=(k+1)*5,observations=len(g),
                     flow_min_usd=g.A_S.min(),flow_max_usd=g.A_S.max(),quantile_lower_usd=edges[k],
                     quantile_upper_usd=edges[k+1],I_zero=int(v.eq(0).sum()),I_low=int((v.gt(0)&v.lt(.1)).sum()),
                     I_middle=int((v.ge(.1)&v.lt(1)).sum()),I_one=int(v.eq(1).sum())))
rank=pd.DataFrame(rows)
old=pd.read_csv(R/'tex/assets/corrected-data/p0/table-data/weekly-imbalance-by-flow-rank.csv',comment='#')
for col in ['bin','observations','flow_min_usd','flow_max_usd','quantile_lower_usd','quantile_upper_usd']:
    assert np.allclose(rank[col],old[col],rtol=1e-13,atol=1e-10),col
assert rank[['I_zero','I_low','I_middle','I_one']].sum().tolist()==[4427,30384,10292,4514]
rank.to_csv(OUT/'weekly-imbalance-by-flow-rank.csv',index=False)
dd=d.assign(balanced=d.H_S.eq(1)&d.M_S.lt(.1))
w=dd.groupby(['role','week']).agg(eligible_wallets=('base','size'),stablecoin_active_wallets=('H_S','sum'),
                                stablecoin_gross_flow_usd=('A_S','sum'),near_offsetting_wallets=('balanced','sum'))
w=w.reindex(pd.MultiIndex.from_product([sorted(d.role.unique()),sorted(d.week.unique())],names=['role','week']),fill_value=0).reset_index()
w=w.rename(columns={'role':'wallet_category','week':'week_start'})
w.wallet_category=w.wallet_category.replace({'Centralized exchange':'Centralised exchange','DeFi protocol':'DeFi/token contracts','Other (labeled)':'Other labelled'})
w['source']='Raw post-$1-filter imbalance; no epsilon recoding'
oldw=pd.read_csv(R/'tex/assets/corrected-data/p0/table-data/weekly-observed.csv')
cmp=w.merge(oldw,on=['week_start','wallet_category'],suffixes=('_raw','_old'),validate='one_to_one')
assert len(cmp)==1560
for col in ['eligible_wallets','stablecoin_active_wallets','stablecoin_gross_flow_usd']:
    assert np.allclose(cmp[col+'_raw'],cmp[col+'_old'],rtol=1e-12,atol=.011),col
assert w.near_offsetting_wallets.sum()==34811
w.to_csv(OUT/'weekly-observed.csv',index=False)
bins.merge(oldbins,on=['asset','binning','bin'],suffixes=('_raw','_old'),validate='one_to_one').to_csv(OUT/'figure3_pooled_comparison.csv',index=False)
meta={'source':str(src),'source_sha256':hashlib.sha256(src.read_bytes()).hexdigest(),
      'rows':len(d),'stablecoin_active':len(s),'raw_lt01':int(s.M_S.lt(.1).sum()),
      'raw_zero':int(s.M_S.eq(0).sum()),'published':False,
      'note':'Current Figure3 Ether counts applied additional before-filter recoding outside canonical M_E; compare to actual asset export.'}
(OUT/'verification.json').write_text(json.dumps(meta,indent=2)+'\n')
print('PASS raw bin partitions, unchanged flow-bin boundaries, calendar coverage, unchanged participation/flow curves')
print('Prepared new data under',OUT)
