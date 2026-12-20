"""Run selected package checks without empirical fits, downloads or cluster access."""
from pathlib import Path
import argparse
import ast
import json
import os
import subprocess
import sys
import time

ROOT=Path(__file__).resolve().parents[1]
p=argparse.ArgumentParser(description=__doc__)
p.add_argument('--rscript',default='Rscript')
p.add_argument('--r-library',help='Optional installed R package library')
p.add_argument('--suite',choices=['all','syntax','data','weekly','holding','presentation'],default='all')
p.add_argument('--output',type=Path,required=True)
a=p.parse_args()
out=a.output.resolve()
if out.exists(): p.error('Use a new output directory')
out.mkdir(parents=True)
env=dict(os.environ,OMP_NUM_THREADS='1',OPENBLAS_NUM_THREADS='1',MKL_NUM_THREADS='1',DUCK_THREADS='1')
env.update(STABLECOIN_CODE_ROOT=str(ROOT),STABLECOIN_DATA_ROOT=str(out/'external-data'),
           STABLECOIN_REFERENCE_ROOT=str(out/'external-reference'),STABLECOIN_ARCHIVE_ROOT=str(out/'external-archive'),
           STABLECOIN_OUTPUT_ROOT=str(out/'synthetic-outputs'))
if os.name=='nt':
    for key in list(env):
        if key=='LANG' or key.startswith('LC_'):env.pop(key)
if a.r_library:env['R_LIBS']=str(Path(a.r_library).resolve())+os.pathsep+env.get('R_LIBS','')
records=[]
def run(name,command,cwd=ROOT,timeout=300):
    start=time.monotonic()
    try:
        result=subprocess.run([str(x) for x in command],cwd=cwd,env=env,capture_output=True,timeout=timeout)
        log=result.stdout+b'\n'+result.stderr;code=result.returncode
    except subprocess.TimeoutExpired as exc:
        log=(exc.stdout or b'')+b'\n'+(exc.stderr or b'')+b'\nTIMEOUT';code=124
    except OSError as exc:
        log=str(exc).encode();code=127
    (out/(name+'.log')).write_bytes(log)
    row=dict(test=name,exit_code=code,seconds=round(time.monotonic()-start,2))
    records.append(row);print(json.dumps(row),flush=True)
    (out/'checks.json').write_text(json.dumps(records,indent=2),encoding='utf-8')

if a.suite in ('all','syntax'):
    files=list(ROOT.rglob('*.py'))
    for f in files:ast.parse(f.read_text(encoding='utf-8-sig'),filename=str(f))
    print(f'Python parsed: {len(files)}')
    run('R_syntax',[a.rscript,'--vanilla',ROOT/'tools/check_r_syntax.R',ROOT])
if a.suite in ('all','data'):
    run('hierarchy_construction',[a.rscript,'--vanilla','test_hier_build.R'],ROOT/'analysis/data/legacy_core')
    empty=out/'missing-inputs.json';empty.write_text('{}',encoding='utf-8')
    command=[sys.executable,ROOT/'tools/run_data_stage.py','corrections/t04_panel_v2.R','--config',empty]
    result=subprocess.run([str(x) for x in command],cwd=ROOT,env=env,capture_output=True)
    (out/'data_missing_input_rejection.log').write_bytes(result.stdout+result.stderr)
    assert result.returncode==2,'Missing scientific inputs were not rejected'
    records.append({'test':'data_missing_input_rejection','exit_code':0})
if a.suite in ('all','weekly'):
    lane=ROOT/'analysis/weekly'
    run('weekly_event_mixture',[a.rscript,'--vanilla',lane/'events/test_event_predictions.R'])
    run('weekly_cv_density',[a.rscript,'--vanilla',lane/'cv_extended/test_core.R',lane/'cv_extended'])
    run('weekly_standardization',[a.rscript,'--vanilla',lane/'family_standardized/test_core.R',lane/'family_standardized/core.R'])
if a.suite in ('all','holding'):
    command=[sys.executable,ROOT/'analysis/holding/check_sources.py','--rscript',a.rscript,'--output',out/'holding']
    if a.r_library:command+=['--r-library',a.r_library]
    run('holding_synthetic',command,timeout=1800)
if a.suite in ('all','presentation'):
    test=ROOT/'figures/check_sources.py'
    if test.is_file():run('presentation_synthetic',[sys.executable,test])
    else:raise SystemExit('Missing packaged presentation check')
(out/'checks.json').write_text(json.dumps(records,indent=2),encoding='utf-8')
raise SystemExit(any(r['exit_code'] for r in records))
