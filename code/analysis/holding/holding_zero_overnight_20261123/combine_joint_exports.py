from pathlib import Path
import csv,hashlib,json,math
import os
ROOT=Path(os.environ['STABLECOIN_ARCHIVE_ROOT']).resolve();O=ROOT/'reports/holding-zero-overnight-20261123'
out=O/'joint_complete';out.mkdir(exist_ok=True)
sources=[]
for name in ['joint_departure_summary.csv','joint_survivor_points.csv']:
    def read(folder):
        p=O/folder/name;sources.append(dict(path=p.relative_to(ROOT).as_posix(),md5=hashlib.md5(p.read_bytes()).hexdigest()))
        return list(csv.DictReader(p.open(newline='',encoding='utf-8-sig')))
    base=read('joint');extra=read('joint_fifo_families')
    fields=list(base[0]);key=lambda r:(r['rule'],r['family'],r['group'],r['hours'])
    index={key(r):r for r in base}
    for r in extra:
        if r['family']=='lognormal':
            old=index[key(r)]
            for field in ['lower','upper','eligible_dollars']:
                assert math.isclose(float(r[field]),float(old[field]),rel_tol=1e-12,abs_tol=1e-12)
        else:
            assert key(r) not in index;index[key(r)]=r;base.append(r)
    assert len({(r['rule'],r['family']) for r in base})==6
    with (out/name).open('w',newline='',encoding='utf-8') as f:
        w=csv.DictWriter(f,fieldnames=fields);w.writeheader();w.writerows(base)
(out/'provenance.json').write_text(json.dumps(dict(sources=sources,
    interpretation='Modeled zero plus positive duration combined cell by cell, then averaged with actual-category eligible-dollar weights. This differs from the common-standardized category zero-probability comparison. Lognormal intervals use paired original 500 wallet samples and bounded unidentified nuisance contributions. Log-logistic and Weibull are point-only because their 2,000-draw resamples differ from the zero model.'),indent=2)+'\n')
files=list(out.iterdir())
with (out/'output_manifest.csv').open('w',newline='',encoding='utf-8') as f:
    w=csv.DictWriter(f,fieldnames=['file','md5']);w.writeheader();w.writerows(dict(file=p.name,md5=hashlib.md5(p.read_bytes()).hexdigest()) for p in files if p.name!='output_manifest.csv')
print(out)
