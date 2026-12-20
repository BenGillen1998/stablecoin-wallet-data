"""End-to-end compact observed-share CLI with synthetic accounting and tamper control."""
from pathlib import Path
import csv, hashlib, json, subprocess, sys, tempfile
import numpy as np

HERE=Path(__file__).resolve().parent
def write(path,rows):
    with path.open('w',newline='',encoding='utf-8') as f:
        w=csv.DictWriter(f,fieldnames=list(rows[0]));w.writeheader();w.writerows(rows)
def md5(path):return hashlib.md5(path.read_bytes()).hexdigest()

with tempfile.TemporaryDirectory(prefix='transaction-fifo-observed-') as tmp:
    root=Path(tmp);prep=root/'prepared';prep.mkdir()
    gross=5769549661919.94;pb=.978930318573364;pe=.966940366453399
    roles=['Centralized exchange','Market maker','DeFi protocol','Bridge','Other (labeled)','Unidentified']
    rows=[]
    for i in range(642):
        den=gross/(2*5) if i<5 else gross/(2*637)
        p=2*pb-pe if i<5 else pe
        rows.append(dict(wallet=f'0x{i+1:040x}',category=roles[i%6],baseline_num=den*p,
                         baseline_den=den,excluded_top5='TRUE' if i<5 else 'FALSE'))
    write(prep/'wallet_departure_counts.csv',rows)
    write(prep/'point_observed.csv',[dict(quantity='share_7d_baseline',value=pb),
                                     dict(quantity='share_7d_excluding_corrected_top5',value=pe)])
    state_hash=hashlib.md5(b'explicit synthetic state fixture').hexdigest()
    write(prep/'prepare_manifest.csv',[dict(file='supplemental.rds',md5=state_hash)])
    output=[dict(file=p.name,md5=md5(p)) for p in sorted(prep.glob('*.csv'))]
    output.append(dict(file='supplemental.rds',md5=state_hash))
    write(prep/'output_manifest.csv',output)
    (prep/'COMPLETE').write_text('COMPLETE\noutput_manifest_md5='+md5(prep/'output_manifest.csv')+'\n',newline='\n')
    result=subprocess.run([sys.executable,str(HERE/'observed.py'),str(prep),str(root/'result')],capture_output=True,text=True)
    if result.returncode:raise AssertionError(result.stdout+'\n'+result.stderr)
    with np.load(root/'result/holding_paired_draws.npz') as x:
        assert x['shares'].shape==(20000,2) and np.isfinite(x['shares']).all()
    prov=json.loads((root/'result/holding_provenance.json').read_text())
    assert prov['all_prescribed_draws_retained'] and prov['plan']['replicates']==20000
    assert prov['prepared_state_md5']==state_hash
    with (prep/'wallet_departure_counts.csv').open('a') as f:f.write('\n')
    bad=subprocess.run([sys.executable,str(HERE/'observed.py'),str(prep),str(root/'tampered')],capture_output=True,text=True)
    assert bad.returncode!=0 and 'changed supplemental output' in bad.stderr
print('PASS: compact observed CLI, 20000 retained draws, completed-manifest check, modified-count rejection')
