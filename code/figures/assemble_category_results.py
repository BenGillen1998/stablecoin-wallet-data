#!/usr/bin/env python3
"""Assemble Table 3's four separate 15-pair families from accepted model exports.

This is an inference/reporting adapter, not a replacement for upstream fit,
sample-identity, provenance or convergence checks. Supply the accepted compact
JSON exports from those stages. No cross-outcome pairing or joint test is made.
"""
from pathlib import Path
import argparse
import hashlib
import json
import sys
import numpy as np
import pandas as pd

HERE=Path(__file__).resolve().parent
sys.path.insert(0,str(HERE.parent/'analysis/weekly'))
from inference import CATEGORIES,METRICS,LOG_METRICS,pairwise,bridge_rows

WEEKLY_IDS=[i for i in range(1,511) if i not in {26,99,179,210,319,352,371,400,433,442}]
HOLDING_IDS=list(range(1,501))

def read_model(path,metric):
    obj=json.loads(path.read_text(encoding='utf-8'))
    expected=WEEKLY_IDS if metric in ('total_flow','balanced_probability') else HOLDING_IDS
    if obj.get('metric')!=metric or obj.get('categories')!=CATEGORIES or obj.get('ids')!=expected:
        raise ValueError(f'{metric}: wrong metric, categories or prescribed replicate IDs.')
    hat=np.asarray(obj.get('point'),float);draws=np.asarray(obj.get('draws'),float)
    if hat.shape!=(6,) or draws.shape!=(500,6) or not np.isfinite(hat).all() or not np.isfinite(draws).all():
        raise ValueError(f'{metric}: incomplete/nonfinite compact exports.')
    if metric in LOG_METRICS:
        if hat[5]!=0 or not (draws[:,5]==0).all():raise ValueError('Expected unidentified-reference log coefficients.')
    elif (hat<0).any() or (hat>1).any() or (draws<0).any() or (draws>1).any():
        raise ValueError('Invalid probability export.')
    if metric in ('same_block','holding_time') and obj.get('accounting_rule')!='OLDER_TX':
        raise ValueError('Current holding outcomes require transaction-first FIFO (OLDER_TX).')
    if metric=='same_block' and obj.get('estimand_status')!='model fitted standardized probability':
        raise ValueError('The immediate component must be a fitted standardized probability, not observed share.')
    return obj

def main():
    p=argparse.ArgumentParser(description=__doc__)
    for key in METRICS:p.add_argument('--'+key.replace('_','-'),type=Path,required=True)
    p.add_argument('--output',type=Path,required=True)
    a=p.parse_args();a.output.mkdir(parents=True,exist_ok=True)
    rows=[];diagnostics={};sources={}
    for metric in METRICS:
        path=getattr(a,metric);obj=read_model(path,metric)
        result,diag,_,_=pairwise(metric,obj)
        for row in result:row['estimand_status']='model fitted standardized probability' if metric=='same_block' else 'model fitted'
        rows.extend(result);diagnostics[metric]=diag
        sources[metric]={'path':str(path),'sha256':hashlib.sha256(path.read_bytes()).hexdigest()}
    bridge=bridge_rows(rows)
    for row in bridge:
        if row['metric']=='same_block':row['estimand_status']='model fitted standardized probability'
    pd.DataFrame(rows).to_csv(a.output/'pairwise_comparisons.csv',index=False)
    pd.DataFrame(bridge).to_csv(a.output/'bridge_category_comparisons.csv',index=False)
    (a.output/'diagnostics.json').write_text(json.dumps(diagnostics,indent=2)+'\n',encoding='utf-8')
    (a.output/'provenance.json').write_text(json.dumps({'inputs':sources,'categories':CATEGORIES,
        'separate_families':True,'comparisons_per_family':15,'draws_per_outcome':500,
        'cross_outcome_pairing':False,'upstream_requirement':'Inputs must be the accepted exports from fitting/merging stages; this adapter does not certify a new fit.'},indent=2)+'\n',encoding='utf-8')
    print('Wrote 60 pairwise comparisons and 20 bridge displays, with separate 15-pair inference families.')

if __name__=='__main__':main()
