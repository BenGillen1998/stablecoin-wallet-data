#!/usr/bin/env python3
"""Synthetic display checks; requires no empirical data or network access."""
from pathlib import Path
import csv
import importlib.util
import json
import math
import subprocess
import sys
import tempfile

HERE=Path(__file__).resolve().parent
sys.path.insert(0,str(HERE/'src'))
import draw_event_imbalance_changes as event
import wallet_example
from category_comparison_data import validate_source
sys.path.insert(0,str(HERE))
from tables import ratio_number
from assemble_category_results import read_model, HOLDING_IDS, CATEGORIES

def reject(function,*args):
    try:function(*args)
    except (ValueError,AssertionError):return
    raise AssertionError('Expected invalid input to be rejected.')

def main():
    assert ratio_number(.0000978)==r'9.8{\times}10^{-5}'
    assert ratio_number(3700)==r'3.7{\times}10^{3}'
    assert ratio_number(.02564)=='0.026'
    reject(ratio_number,0)
    reject(validate_source,[])
    # The hypothetical accounting example must conserve every dated receipt.
    for receipt in wallet_example.RECEIPTS:
        allocated=sum(a[2] for a in wallet_example.ALLOCATIONS if a[0]==receipt.key)
        assert math.isclose(allocated,receipt.amount),receipt.key
    with tempfile.TemporaryDirectory(prefix='stablecoin-display-check-') as scratch:
        t=Path(scratch);src=t/'events.csv'
        fields=['event','contrast','model','family_size','confidence_level','n_ok','mean_I_change_hat_pp','primary_ci_low_pp','primary_ci_high_pp']
        rows=[dict(event=f'E{i}',contrast='fixed_gross_flow',model='three-part logit-normal',family_size=6,confidence_level=.95,n_ok=5000,mean_I_change_hat_pp=0,primary_ci_low_pp=-1,primary_ci_high_pp=1) for i in range(1,7)]
        def write():
            with src.open('w',newline='') as f:
                w=csv.DictWriter(f,fieldnames=fields);w.writeheader();w.writerows(rows)
        write();assert len(event.load(src))==6
        rows[0]['family_size']=12;write();reject(event.load,src)
        rows[0]['family_size']=6;rows[0]['contrast']='scaled_gross_flow';write();reject(event.load,src)
        compact=t/'immediate.json'
        model={'metric':'same_block','categories':CATEGORIES,'ids':HOLDING_IDS,
               'point':[.2]*6,'draws':[[.2]*6 for _ in HOLDING_IDS],
               'accounting_rule':'OLDER_TX','estimand_status':'model fitted standardized probability'}
        compact.write_text(json.dumps(model));read_model(compact,'same_block')
        model['accounting_rule']='FIFO_BASE';compact.write_text(json.dumps(model));reject(read_model,compact,'same_block')
        model['accounting_rule']='OLDER_TX';model['estimand_status']='observed';compact.write_text(json.dumps(model));reject(read_model,compact,'same_block')
        # A four-week toy panel has three active weeks and one of each asset use.
        panel=t/'panel.csv'
        panel.write_text('base,week,role,wallet_episode,H_E,H_S,A_E,A_S,M_E,M_S,M_S_raw,Z,B,C\na,2020-01-01,Unidentified,a1,1,0,100,0,1,,,1,0,0\na,2020-01-08,Unidentified,a1,1,1,10,20,0,0,0,1,1,0\na,2020-01-15,Unidentified,a1,0,0,0,0,,,,0,0,0\nb,2020-01-01,Bridge,b1,0,1,0,100,,1,1,1,0,1\n')
        mapping=t/'inputs.json';mapping.write_text(json.dumps({'raw-panel':str(panel)}))
        subprocess.run([sys.executable,str(HERE/'tables.py'),'--tables','1','--inputs',str(mapping),'--output',str(t/'out')],check=True,stdout=subprocess.DEVNULL)
        data=json.loads((t/'out/table_values.json').read_text())['tables']['1']['rows']
        values=dict(data)
        assert values['Weekly observations']=='4' and values['Active']==r'75.0\%'
        assert values['Ether only']==values['Ether and stablecoins']==values['Stablecoins only']==r'33.3\%'
        assert values['Median imbalance']=='0.500'
        # A recoded response is not accepted as the current raw panel.
        panel.write_text(panel.read_text().replace(',0,0,1,1,0',',0,0.1,1,1,0'))
        failed=subprocess.run([sys.executable,str(HERE/'tables.py'),'--tables','1','--inputs',str(mapping),'--output',str(t/'bad')],stdout=subprocess.DEVNULL,stderr=subprocess.PIPE)
        assert failed.returncode!=0
    print('PASS: synthetic counts/denominators, notation, accounting conservation, and invalid-source rejection.')

if __name__=='__main__':main()
