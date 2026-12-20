"""Parse packaged sources and run synthetic holding checks in an isolated copy."""
from pathlib import Path
import argparse, concurrent.futures, json, os, shutil, subprocess, tempfile, time

def main():
    ap=argparse.ArgumentParser()
    ap.add_argument('--rscript',default='Rscript')
    ap.add_argument('--r-library',help='Optional existing R library, e.g. a library containing lpSolve')
    ap.add_argument('--archive-root',help='Optional external reference archive, needed only for the baseline replay-guard fixture')
    ap.add_argument('--tests',nargs='*',help='Optional relative test paths; default runs all independent synthetic tests')
    ap.add_argument('--output',required=True)
    ap.add_argument('--parse-only',action='store_true')
    a=ap.parse_args()
    home=Path(__file__).resolve().parent
    output=Path(a.output).resolve();output.mkdir(parents=True,exist_ok=True)
    for p in home.rglob('*.py'):compile(p.read_text(encoding='utf-8-sig'),str(p),'exec')
    with tempfile.TemporaryDirectory(prefix='stablecoin-holding-tests-') as tmp:
        lane=Path(tmp)/'holding';shutil.copytree(home,lane,ignore=shutil.ignore_patterns('__pycache__'))
        env=os.environ.copy()
        if os.name=='nt':
            for key in list(env):
                if key.startswith('LC_') or key in ('LANG','LANGUAGE'):env.pop(key)
            env['LANG']='C'
        for key in ('OMP_NUM_THREADS','OPENBLAS_NUM_THREADS','MKL_NUM_THREADS','NUMEXPR_NUM_THREADS'):env[key]='1'
        env['STABLECOIN_HOLDING_CODE_ROOT']=str(lane)
        env['IMMEDIATE_MODEL_DIR']=str(lane/'immediate_departure_20261123/model_v2')
        if a.r_library:env['R_LIBS']=str(Path(a.r_library).resolve())+os.pathsep+env.get('R_LIBS','')
        if a.archive_root:env['STABLECOIN_ARCHIVE_ROOT']=str(Path(a.archive_root).resolve())
        parse_code='a<-commandArgs(TRUE);p<-list.files(a[1],pattern="[.]R$",recursive=TRUE,full.names=TRUE);for(f in p)parse(f);cat("PARSED",length(p),"R source files\\n")'
        jobs=[('R_parse',['--vanilla','-e',parse_code,str(lane)])]
        if not a.parse_only:
            default_tests=['transaction_fifo_20261123/audit/test_block_batch_equivalence.R',
                      'immediate_departure_20261123/tests/run_core.R',
                      'immediate_departure_20261123/tests/run_boundaries.R',
                      'immediate_departure_20261123/tests/run_worker.R',
                      'immediate_departure_20261123/link_sensitivity/test_core.R',
                      'immediate_departure_20261123/link_sensitivity/test_worker.R',
                      'transaction_fifo_20261123/supplemental/test_kernels.R']
            if a.archive_root:default_tests.insert(0,'transaction_fifo_20261123/baseline/test_baseline.R')
            for p in (a.tests if a.tests is not None else default_tests):
                jobs.append((p.replace('/','__'),['--vanilla',str(lane/p)]))
        def run(job):
            name,args=job;start=time.monotonic()
            try:
                proc=subprocess.run([a.rscript,*args],env=env,cwd=lane,capture_output=True,text=True,encoding='utf-8',errors='replace',timeout=900)
            except subprocess.TimeoutExpired:
                (output/(name+'.log')).write_text('Timed out after 900 seconds',encoding='utf-8')
                return dict(test=name,exit_code=124,seconds=round(time.monotonic()-start,2))
            (output/(name+'.log')).write_text(proc.stdout+'\n'+proc.stderr,encoding='utf-8')
            return dict(test=name,exit_code=proc.returncode,seconds=round(time.monotonic()-start,2))
        with concurrent.futures.ThreadPoolExecutor(max_workers=2) as pool:results=list(pool.map(run,jobs))
    result={'status':'passed' if all(x['exit_code']==0 for x in results) else 'failed','scope':'synthetic and source checks only; no empirical refits','results':results}
    (output/'holding_checks.json').write_text(json.dumps(result,indent=2),encoding='utf-8')
    print(json.dumps(result,indent=2))
    raise SystemExit(0 if result['status']=='passed' else 1)
if __name__=='__main__':main()
