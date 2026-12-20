"""Same 20,000-draw observed-share protocol, with the new OLDER_TX inputs."""
from pathlib import Path
import argparse, hashlib, importlib.util, json
import numpy as np

HERE = Path(__file__).resolve().parent
spec = importlib.util.spec_from_file_location('observed_kernel', HERE/'vendor/observed_shares.py')
k = importlib.util.module_from_spec(spec)
spec.loader.exec_module(k)

def main():
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument('prepared', type=Path); ap.add_argument('output', type=Path)
    a = ap.parse_args()
    if a.output.exists() and any(a.output.iterdir()): raise ValueError('Output is not empty')
    vm = json.loads((HERE/'vendor_manifest.json').read_text())
    for m in vm:
        assert hashlib.md5((HERE/m['file']).read_bytes()).hexdigest() == m['md5']
    counts = a.prepared/'wallet_departure_counts.csv'
    point = a.prepared/'point_observed.csv'
    manifest = a.prepared/'output_manifest.csv'
    complete = (a.prepared/'COMPLETE').read_text().splitlines()
    assert complete==['COMPLETE','output_manifest_md5='+hashlib.md5(manifest.read_bytes()).hexdigest()]
    emitted = {r['file']:r['md5'] for r in k.read_csv(manifest)}
    for p in [counts,point,a.prepared/'prepare_manifest.csv']:
        if p.name not in emitted or hashlib.md5(p.read_bytes()).hexdigest()!=emitted[p.name]:
            raise ValueError(f'Unaccepted or changed supplemental output: {p.name}')
    prepared = k.read_csv(a.prepared/'prepare_manifest.csv')
    assert len(prepared)==1 and prepared[0]['file']=='supplemental.rds'
    assert prepared[0]['md5']==emitted['supplemental.rds']
    rows = sorted(k.read_csv(counts), key=lambda r: r['wallet'])
    wallets = [r['wallet'].lower() for r in rows]
    if len(wallets)!=642 or len(set(wallets))!=642: raise ValueError('Incomplete wallet population')
    roles = np.array([r['category'] for r in rows])
    num = np.array([float(r['baseline_num']) for r in rows])
    den = np.array([float(r['baseline_den']) for r in rows])
    flag = np.array([r['excluded_top5'].upper()=='TRUE' for r in rows])
    if flag.sum()!=5 or (den<=0).any() or (num<0).any() or (num>den*(1+1e-10)).any():
        raise ValueError('Invalid accounting or target mask')
    np.testing.assert_allclose(den.sum(),5769549661919.94,rtol=1e-9)
    po = {r['quantity']:float(r['value']) for r in k.read_csv(point)}
    expected = [po['share_7d_baseline'], po['share_7d_excluding_corrected_top5']]
    # Reproduce the archived OLDER_TX point, not the previous same-block-first point.
    np.testing.assert_allclose(expected,[.978930318573364,.966940366453399],rtol=0,atol=1e-9)
    prov = dict(rule='OLDER_TX', input_counts=str(counts.resolve()),input_sha256=k.sha256(counts),
                point_observed=str(point.resolve()),point_observed_sha256=k.sha256(point),
                wrapper_sha256=k.sha256(Path(__file__)),prepared_state_md5=emitted['supplemental.rds'],
                completed_manifest_sha256=k.sha256(manifest),top5=[w for w,f in zip(wallets,flag) if f])
    k.run_family('holding',['baseline','exclude_top5'],
        {'baseline':'transaction-first FIFO, all recorded inflow',
         'exclude_top5':'transaction-first FIFO excluding fixed five largest recipients'},
        wallets,roles,np.column_stack([den,den*(~flag)]),np.column_stack([num,num*(~flag)]),
        a.output,prov,points_expected=expected)

if __name__=='__main__': main()
