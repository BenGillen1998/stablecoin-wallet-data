#!/usr/bin/env python3
"""Emit all seven manuscript tables from external analytical outputs.

The result is LaTeX tabular content plus a JSON numeric audit, not a manuscript
editor. Captions and surrounding prose remain author-controlled. See README.md
for input-map keys, output producers, estimands and interval families.
"""
from __future__ import annotations
import argparse
import csv
import hashlib
import json
import math
import os
from pathlib import Path
import sys
import pandas as pd

HERE=Path(__file__).resolve().parent
sys.path.insert(0,str(HERE/'src'))
from category_comparison_data import load as category_comparisons, METRICS, DISPLAY_CATEGORIES, RATIO_METRICS

CATS=['Centralized exchange','Market maker','DeFi protocol','Bridge','Other (labeled)','Unidentified','All']
HOLD_CATS=['Centralized exchange','Market maker','DeFi protocol','Other (labeled)','Unidentified']
LINK_CATS=dict(zip(HOLD_CATS+['Bridge'],['Centralized exchange','Market maker','DeFi/token contracts','Other identified','Unidentified','Bridge']))
TOKENS=['USDC','USDT','DAI','BUSD','USDe','TUSD','FDUSD','USDP','FRAX','crvUSD','sUSD','GUSD','LUSD','MIM','PYUSD','GHO','DOLA','USDD','alUSD','WETH']

def ratio_number(value):
    x=float(value)
    if not x>0:raise ValueError('Ratios must be positive.')
    if x<.001 or x>=1000:
        m,e=f'{x:.1e}'.split('e')
        return m+r'{\times}10^{'+str(int(e))+'}'
    decimals=1-math.floor(math.log10(x))
    return f'{round(x,decimals):,.{max(0,decimals)}f}'.replace(',',r'{,}')

def tex_text(value):
    return str(value).replace('&',r'\&').replace('%',r'\%').replace('_',r'\_').replace('$',r'\$')

def find(frame,**keys):
    keep=pd.Series(True,index=frame.index)
    for k,v in keys.items():keep&=frame[k].eq(v)
    result=frame.loc[keep]
    if len(result)!=1:raise ValueError(f'Expected one row: {keys}; got {len(result)}')
    return result.iloc[0]

def main():
    p=argparse.ArgumentParser(description=__doc__)
    p.add_argument('--tables',nargs='+',choices=['1','2','3','B1','B2','B3','C1'],default=['1','2','3','B1','B2','B3','C1'])
    p.add_argument('--inputs',type=Path,required=True,help='JSON mapping of named inputs to external paths')
    p.add_argument('--data-root',type=Path,default=os.environ.get('STABLECOIN_DATA_ROOT'))
    p.add_argument('--output',type=Path,default=os.environ.get('STABLECOIN_OUTPUT_ROOT'))
    a=p.parse_args()
    if a.output is None:p.error('--output or STABLECOIN_OUTPUT_ROOT is required')
    a.output=Path(a.output);a.output.mkdir(parents=True,exist_ok=True)
    paths=json.loads(a.inputs.read_text(encoding='utf-8'));audit={'inputs':{},'tables':{}}
    def path(key):
        if key not in paths:raise KeyError(f'Missing input-map key: {key}')
        q=Path(paths[key])
        if not q.is_absolute():
            if a.data_root is None:raise ValueError('Relative inputs require --data-root or STABLECOIN_DATA_ROOT.')
            q=Path(a.data_root)/q
        audit['inputs'][key]={'path':str(q),'sha256':hashlib.sha256(q.read_bytes()).hexdigest()}
        return q
    def read(key):return pd.read_csv(path(key),comment='#')
    def save(name,rows,columns,meta=None):
        audit['tables'][name]={'columns':columns,'rows':rows,'notes':meta or ''}
        n=len(columns)
        lines=[r'\begin{tabular}{@{}l'+'r'*(n-1)+r'@{}}',r'\toprule',' & '.join(columns)+r' \\',r'\midrule']
        lines+=[' & '.join(r)+r' \\' for r in rows]
        lines += [r'\bottomrule',r'\end{tabular}']
        (a.output/f'table_{name}.tex').write_text('\n'.join(lines)+'\n',encoding='utf-8')
    raw=None
    if any(t in a.tables for t in ('1','B3')):
        raw=pd.read_csv(path('raw-panel'),dtype={'base':str,'wallet_episode':str})
        if not raw.loc[raw.H_S.eq(1),'M_S'].equals(raw.loc[raw.H_S.eq(1),'M_S_raw']):raise ValueError('Requires no-recoding panel.')
    if '1' in a.tables:
        d=raw;s=d.loc[d.H_S.eq(1)];active=d.loc[d.Z.eq(1)]
        rows=[['Calendar weeks',f'{d.week.nunique():,}'],['Wallet observation periods',f'{d.wallet_episode.nunique():,}'],['Weekly observations',f'{len(d):,}'],
              ['Active',f'{100*d.Z.mean():.1f}'+r'\%'],['Inactive',f'{100*(1-d.Z.mean()):.1f}'+r'\%'],
              ['Ether only',f'{100*((active.H_E==1)&(active.H_S==0)).mean():.1f}'+r'\%'],
              ['Ether and stablecoins',f'{100*((active.H_E==1)&(active.H_S==1)).mean():.1f}'+r'\%'],
              ['Stablecoins only',f'{100*((active.H_E==0)&(active.H_S==1)).mean():.1f}'+r'\%'],
              ['Mean total flow (USD million)',f'{s.A_S.mean()/1e6:.0f}'],['Median imbalance',f'{s.M_S.median():.3f}'],
              [r'Offsetting flows ($I=0$)',f'{100*s.M_S.eq(0).mean():.1f}'+r'\%'],[r'One-sided flows ($I=1$)',f'{100*s.M_S.eq(1).mean():.1f}'+r'\%']]
        save('1',rows,['Quantity','Value'],'Activity uses all weeks; asset use uses active weeks; flow/imbalance use stablecoin-active weeks.')
    if '2' in a.tables:
        w=read('wallet-holding-summary');m=read('holding-months')
        inflow=w.inflow.sum();immediate=m.same_block_usd.sum();held=w.unmatched.sum();anomalous=m.anomalous_usd.sum()
        if not math.isclose(inflow,m.all_inflow_usd.sum(),rel_tol=1e-10):raise ValueError('Holding denominators differ.')
        positive=inflow-immediate-held-anomalous
        rows=[['All recorded inflow (USD billion)',f'{inflow/1e9:,.1f}']]
        for label,v in [('Same-block departures',immediate),('Departures after the arrival block',positive),('Within 24 hours',w.departed_24h.sum()),('Within 7 days',w.departed_7d.sum()),('Held at observation end',held)]:
            rows.append([label,f'{100*v/inflow:.1f}'+r'\%'])
        save('2',rows,['Quantity','Value'],'Observed percentages of all recorded inflow; positive matched dollars subtract excluded anomaly dollars.')
    if '3' in a.tables:
        rows=category_comparisons(path('pairwise-comparisons'));lookup={(r['category_a'],r['metric']):r for r in rows};out=[]
        for c in DISPLAY_CATEGORIES:
            est=[];interval=[]
            for metric in METRICS:
                r=lookup[c,metric];f=ratio_number if metric in RATIO_METRICS else lambda v:f'{float(v):.1f}'
                stars='**' if float(r['adjusted_p'])<.01 else '*' if float(r['adjusted_p'])<.05 else ''
                est.append('$'+f(r['estimate'])+(r'^{'+stars+'}' if stars else '')+'$')
                interval.append('$['+f(r['lower'])+r',\,'+f(r['upper'])+']$')
            out.extend([[c,*est],['',*interval]])
        save('3',out,['Category','Total flow','Balanced flow','Immediate departure','Positive holding time'],'Reference bridges; 15-pair simultaneous family separately for each outcome; 500 draws. Ratios in columns 2,5; differences in pp in columns 3,4.')
    if 'B1' in a.tables:
        d=read('weekly-robustness');out=[]
        d=d.loc[~d.label.isin(['Previous epsilon recoding','Offsetting recoding'])]
        for r in d.to_dict('records'):
            label='Model free baseline' if r['section']=='Model free baseline' else r['label']
            label=label.replace('Balance definition I < 0.05',r'Balance definition $I<0.05$').replace('Balance definition I < 0.2',r'Balance definition $I<0.2$').replace('No $1 threshold',r'No \$1 threshold')
            out.append([label,*[f'${float(r[c]):.1f}$' for c in CATS]])
        save('B1',out,['Specification','CEX','Market maker','DeFi','Bridge','Other identified','Unidentified','All'],'Observed rows use each retained sample. Fitted rows standardize to common predictors; All weights category shares by baseline active-week counts.')
    if 'B2' in a.tables:
        positive=read('holding-positive');immediate=read('holding-immediate');links=read('holding-link-probabilities')
        checks=[('Baseline','OLDER_TX','baseline','lognormal','logit'),('Top five excluded','OLDER_TX','top5','lognormal','logit'),('Top three DeFi excluded','OLDER_TX','defi_top3','lognormal','logit'),('Top two bridges excluded','OLDER_TX','bridge_top2','lognormal','logit'),('LIFO','LIFO_S1','baseline','lognormal','logit'),('Proportional','PROP_S1','baseline','lognormal','logit'),('Age priority','OLDER','baseline','lognormal','logit'),('Block-priority FIFO','FIFO_BASE','baseline','lognormal','logit'),('Probit','OLDER_TX','baseline','lognormal','probit'),('Complementary log-log','OLDER_TX','baseline','lognormal','cloglog'),('Log-logistic','OLDER_TX','baseline','loglogistic','logit'),('Weibull','OLDER_TX','baseline','weibull','logit')]
        out=[]
        for label,rule,variant,family,link in checks:
            if link=='logit':
                b=float(find(immediate,rule=rule,variant=variant,category='Bridge').probability)
                pp=[100*(float(find(immediate,rule=rule,variant=variant,category=c).probability)-b) for c in HOLD_CATS]
            else:
                b=float(find(links,link=link,category='Bridge').estimate)
                pp=[float(find(links,link=link,category=LINK_CATS[c]).estimate)-b for c in HOLD_CATS]
            r=find(positive,accounting=rule,variant=variant,duration_family=family);b=float(r['beta_Bridge'])
            beta=[(0 if c=='Unidentified' else float(r['beta_'+c]))-b for c in HOLD_CATS]
            out.append([label,*[f'${v:.1f}$' for v in pp],*[f'${v:.2f}$' for v in beta]])
        save('B2',out,['Specification',*['Immediate: '+c for c in HOLD_CATS],*['Positive: '+c for c in HOLD_CATS]],'Immediate category-minus-bridge pp; positive beta_category minus beta_bridge. Point comparisons only. LIFO/proportional retain block priority. Link alternatives reuse lognormal; duration alternatives reuse logit immediate component.')
    if 'B3' in a.tables:
        cal=read('weekly-calibration');cv=read('weekly-cv');s=raw.loc[raw.H_S.eq(1)]
        out=[['Observed',f'${100*s.M_S.lt(.1).mean():.1f}$',f'${s.M_S.mean():.3f}$','---','---']]
        for model,label in [('LN','Logit-normal'),('OB','Ordered beta'),('B1','Three-part beta'),('G1','Gamma on odds')]:
            c=find(cal,model=model,category='All')
            l=find(cv,encoding='raw',scheme='wallet',score='period_lpd',family=model).estimate
            b=find(cv,encoding='raw',scheme='wallet',score='brier_near',family=model).estimate
            out.append([label,f'${100*c["I_lt_0.1"]:.1f}$',f'${c.mean_I:.3f}$',f'${l:.3f}$',f'${b:.3f}$'])
        save('B3',out,['Distribution','Balanced share (percent)','Mean imbalance','Joint log score','Brier score'],'Calibration conditional on fitted intercepts; five whole-wallet prediction folds, raw response, Laplace non-Gaussian fits.')
    if 'C1' in a.tables:
        d=read('token-config')
        if len(d)!=22 or d.symbol.nunique()!=20:raise ValueError('Current token config requires 22 contracts: 19 stablecoins + two historical contracts + WETH.')
        d['order']=d.symbol.map({v:i for i,v in enumerate(TOKENS)});d=d.sort_values('order',kind='stable')
        out=[[r.symbol,r'\texttt{'+r.token_address+'}',str(r.decimals)] for r in d.itertuples()]
        save('C1',out,['Token','Contract address','Decimals'])
    (a.output/'table_values.json').write_text(json.dumps(audit,indent=2),encoding='utf-8')
    print('Wrote tables '+', '.join(a.tables)+' and table_values.json')

if __name__=='__main__':main()
