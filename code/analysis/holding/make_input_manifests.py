"""Materialize pin manifests only when every external artifact matches its hash."""
from pathlib import Path
import argparse,csv,hashlib,json,os,re

def main():
    ap=argparse.ArgumentParser();ap.add_argument('--archive-root',required=True);a=ap.parse_args()
    root=Path(a.archive_root).resolve()
    contracts=json.loads((Path(__file__).resolve().parent/'INPUTS.json').read_text())['contracts']
    ready=[]
    for c in contracts:
        rows=[]
        for row in c['rows']:
            def subst(m):
                if not os.environ.get(m[1]):raise ValueError('Set '+m[1])
                return os.environ[m[1]]
            path=Path(re.sub(r'\$\{([^}]+)\}',subst,row['path'])).resolve()
            h=hashlib.md5()
            with path.open('rb') as f:
                for chunk in iter(lambda:f.read(8*1024*1024),b''):h.update(chunk)
            if h.hexdigest()!=row['md5']:raise ValueError('Historical artifact differs: '+str(path))
            rows.append(dict(row,path=path.as_posix()))
        dest=root/c['target']
        if dest.exists():raise FileExistsError('Refusing overwrite: '+str(dest))
        ready.append((dest,rows,c['schema']))
    for dest,rows,fields in ready:
        dest.parent.mkdir(parents=True,exist_ok=True)
        with dest.open('w',encoding='utf-8',newline='') as f:
            w=csv.DictWriter(f,fieldnames=fields);w.writeheader();w.writerows(rows)
        print(dest)
if __name__=='__main__':main()
