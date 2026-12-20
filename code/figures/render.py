#!/usr/bin/env python3
"""Render the eight current-paper figures from explicitly supplied external inputs.

Input map values may be absolute paths or relative to STABLECOIN_DATA_ROOT.
No input data are bundled. Default paths are DATA_ROOT/figure_inputs/<key>.csv.
"""
from __future__ import annotations
import argparse
import importlib
import json
import os
from pathlib import Path
import sys

HERE=Path(__file__).resolve().parent
sys.path.insert(0,str(HERE/'src'))
TARGETS={
 '1':('draw_figure1_uses_and_ledger','fig_uses_and_ledger.pdf'),
 '2':('draw_weekly_panel','fig_weekly_panel.pdf'),
 '3':('draw_weekly_patterns','fig_weekly_patterns.pdf'),
 '4':('draw_category_dollars','fig_category_dollars.pdf'),
 '5':('draw_longitudinal_patterns_four_panel','fig_longitudinal_patterns.pdf'),
 '6':('draw_holding_example','fig_holding_example.pdf'),
 '7':('draw_departure_timing','fig_departure_timing.pdf'),
 '8':('draw_event_imbalance_changes','fig_event_flow_ratio_imbalance_changes.pdf'),
}
KEYS=['near_offsetting_by_gross_flow','imbalance_histogram','duration_histogram_log10',
      'same_block_share_by_arrival_month','weekly-imbalance-by-flow-rank','imbalance_bins',
      'category-counts','composition-role-timing','weekly-observed','role-timing',
      'event-means','event-flows']

class Inputs:
    """Path-only adapter; all scientific loading/plotting remains in src/."""
    def __init__(self,mapping,root,prefix=''):
        self.mapping=mapping;self.root=root;self.prefix=prefix
    def __truediv__(self,name):
        name=self.prefix+str(name)
        if name=='corrected-data':
            return Inputs(self.mapping,self.root,'corrected-data/')
        key=name.removesuffix('.csv')
        if key.startswith('corrected-data/'):
            key=key.split('/',1)[1]
            if key=='role-timing':key='composition-role-timing'
        return self.path(key)
    def path(self,key):
        if key not in KEYS:raise KeyError('Unknown figure input: '+key)
        if key in self.mapping:
            p=Path(self.mapping[key])
            if not p.is_absolute():
                if self.root is None:raise ValueError('Relative input paths require --data-root or STABLECOIN_DATA_ROOT.')
                p=self.root/p
        else:
            if self.root is None:raise ValueError('Supply --inputs, --data-root, or STABLECOIN_DATA_ROOT; no data are bundled.')
            p=self.root/'figure_inputs'/(key+'.csv')
        if not p.is_file():raise FileNotFoundError(f'Missing {key}: {p}; rebuild or supply the documented producer output.')
        return p

def main():
    p=argparse.ArgumentParser(description=__doc__)
    p.add_argument('--figures',nargs='+',choices=list(TARGETS),default=list(TARGETS))
    p.add_argument('--inputs',type=Path,help='JSON input map; keys listed in inputs.example.json')
    p.add_argument('--data-root',type=Path,default=os.environ.get('STABLECOIN_DATA_ROOT'))
    p.add_argument('--output',type=Path,default=os.environ.get('STABLECOIN_OUTPUT_ROOT'))
    a=p.parse_args()
    if a.output is None:p.error('--output or STABLECOIN_OUTPUT_ROOT is required')
    a.output=Path(a.output);a.output.mkdir(parents=True,exist_ok=True)
    inputs=Inputs(json.loads(a.inputs.read_text(encoding='utf-8')) if a.inputs else {},Path(a.data_root) if a.data_root else None)
    for number in a.figures:
        name,target=TARGETS[number];m=importlib.import_module(name);out=a.output/target
        if number in ('1','6'):m.draw(out)
        elif number in ('2','3'):
            m.DATA=inputs;m.draw(out)
        elif number=='4':
            m.ROOT=inputs;m.draw(out)
        elif number=='5':m.draw(m.load_panel(inputs.path('weekly-observed')),out,include_direction=False)
        elif number=='7':m.draw(out,inputs.path('role-timing'))
        elif number=='8':m.draw(out,inputs.path('event-means'),inputs.path('event-flows'),flow_first=True,explicit_baseline_labels=False,relative=False,flow_ratio=True)
        print(out)

if __name__=='__main__':main()
