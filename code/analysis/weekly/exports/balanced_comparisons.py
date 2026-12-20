"""Export the current all-pair balance comparisons from accepted compact draws.

Uses the unchanged archived inference.py implementation. No fits or resampling.
"""
from pathlib import Path
import argparse
import hashlib
import json
import sys
import numpy as np
import pandas as pd

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from inference import CATEGORIES, SOURCE_NAMES, pairwise

IDS = [i for i in range(1,501) if i not in {26,99,179,210,319,352,371,400,433,442}] + list(range(501,511))

def main():
    parser=argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--baseline-merged',type=Path,required=True)
    parser.add_argument('--out',type=Path,required=True)
    a=parser.parse_args()
    if a.out.exists() and any(a.out.iterdir()): raise ValueError('Output must be new or empty')
    a.out.mkdir(parents=True,exist_ok=True)
    files=[a.baseline_merged/'standardized_point.csv',a.baseline_merged/'standardized_draws.csv']
    point,draws=[pd.read_csv(p) for p in files]
    names={v:k for k,v in SOURCE_NAMES.items()}
    for d in (point,draws): d['category']=d.category.map(lambda x:names.get(x,x))
    assert len(point)==6 and len(draws)==3000
    assert set(point.category)==set(CATEGORIES) and set(draws.rep_id)==set(IDS)
    assert not point.duplicated('category').any() and not draws.duplicated(['rep_id','category']).any()
    hat=point.set_index('category').loc[CATEGORIES,'lt_marg'].to_numpy(float)
    D=draws.pivot(index='rep_id',columns='category',values='lt_marg').loc[IDS,CATEGORIES].to_numpy(float)
    assert np.isfinite(hat).all() and np.isfinite(D).all()
    obj=dict(metric='balanced_probability',scale='probability',categories=CATEGORIES,point=hat.tolist(),draws=D.tolist(),ids=IDS,
             note='Raw imbalance; fine-grid endpoints; common resampled active-observation standardization.')
    rows,diag,_,_=pairwise('balanced_probability',obj)
    bridge=[]
    for r in rows:
        if 'Bridge' not in (r['category_a'],r['category_b']):continue
        z=dict(r)
        if z['category_a']=='Bridge':
            z['category_a'],z['category_b']=z['category_b'],z['category_a']
            for key in ('estimate','analysis_estimate','bootstrap_mean','standardized_bootstrap_bias','bootstrap_skewness'):
                z[key]=-r[key]
            for lo,hi in [('lower','upper'),('lower_unclipped','upper_unclipped'),('analysis_lower','analysis_upper')]:
                z[lo],z[hi]=-r[hi],-r[lo]
            z['direction']='Higher' if z['significant'] and z['estimate']>0 else 'Lower' if z['significant'] else 'Not resolved'
        z.update(reference='Bridge',displayed_family_size=5,interval_family_id='balanced_probability:all-15-category-pairs')
        bridge.append(z)
    pd.DataFrame(rows).to_csv(a.out/'pairwise_comparisons.csv',index=False)
    pd.DataFrame(bridge).to_csv(a.out/'bridge_comparisons.csv',index=False)
    (a.out/'balanced_probability.json').write_text(json.dumps(obj,indent=2)+'\n',encoding='utf-8')
    (a.out/'diagnostics.json').write_text(json.dumps(diag,indent=2)+'\n',encoding='utf-8')
    provenance={str(p.resolve()):hashlib.sha256(p.read_bytes()).hexdigest() for p in files}
    (a.out/'provenance.json').write_text(json.dumps({'inputs':provenance,'n_draws':500,'simultaneous_family':15,
        'method':'centered bootstrap sup-t; critical order476/500; plus-one adjusted p-values',
        'note':'Bridge rows are a subset of the same15-pair family; not a new5-pair test.'},indent=2)+'\n',encoding='utf-8')
    print('PASS: 500 paired draws, 15 comparisons, five bridge displays; no refits.')

if __name__=='__main__':main()
