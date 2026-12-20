"""Preview/run one packaged data stage with explicit environment configuration."""
import argparse
import glob
import json
import os
from pathlib import Path
import re
import subprocess
import sys

ROOT = Path(__file__).resolve().parents[1]
DATA = ROOT / 'analysis/data'
p = argparse.ArgumentParser(description=__doc__)
p.add_argument('stage', nargs='?')
p.add_argument('--list', action='store_true')
p.add_argument('--config', type=Path)
p.add_argument('--rscript', default='Rscript')
p.add_argument('--execute', action='store_true', help='Run; otherwise only report the checked command')
a = p.parse_args()
stages = sorted(x.relative_to(DATA).as_posix() for x in DATA.rglob('*.R'))
if a.list:
    print('\n'.join(stages)); raise SystemExit(0)
if a.stage not in stages: p.error('Choose a packaged stage from --list')
if a.config is None: p.error('--config is required')
config = json.loads(a.config.read_text(encoding='utf-8'))
if not isinstance(config, dict) or any(not isinstance(k,str) or isinstance(v,(dict,list)) for k,v in config.items()):
    p.error('Configuration must be a JSON object of scalar environment variables')
script = DATA / a.stage
env = dict(os.environ)
env.update({k:str(v) for k,v in config.items()})
env.update(OMP_NUM_THREADS='1', OPENBLAS_NUM_THREADS='1', MKL_NUM_THREADS='1')
env.setdefault('DUCK_THREADS','1')
env.setdefault('STABLECOIN_CODE_ROOT',str(ROOT))
if a.stage == 'reference_models/hier_fit.R': env.setdefault('FITS','A1,A2')
if a.stage == 'reference_models/hier_boot_chunk.R':
    env.setdefault('BOOT_MODE','case'); env.setdefault('BOOT_SEED','20260915')
    env.setdefault('BOOT_B','510'); env.setdefault('BOOT_CENTRE','full'); env.setdefault('BOOT_EVENTS','1')
if os.name=='nt':
    for k in list(env):
        if k=='LANG' or k.startswith('LC_'): env.pop(k)
text = script.read_text(encoding='utf-8-sig')
required = set(re.findall(r'''(?:env_req|e)\(["']([A-Z_0-9]+)["']\)''', text))
missing = sorted(k for k in required if not env.get(k))
path_keys = {k for k in required if k.endswith(('_CSV','_RDS','_FILE','_GLOB'))}
path_keys.update(required & {'PANEL','GFIX_PANEL','PANEL_V2','PANEL_CERT','PANEL_BAND','PANEL_R6',
    'PANEL_BASELINE','EVENTS','EXTRAS','LEGACY_LEGS','CELLS','INIT','ROSTER','DEFICIT_PAIRS',
    'SHORTFALL_PAIRS','DEDUP_DIR','T02_STAGE_DIR','T02_RANK_DIR','T02_ROSTER_DIR','T02_WEEKLY_DIR'})
path_keys -= {'OUT_ROSTER','ROLES_OUT'}
absent_paths = sorted(k for k in path_keys if env.get(k) and not glob.glob(env[k]))
report = {'stage':a.stage, 'cwd':str(script.parent), 'command':[a.rscript,'--vanilla',script.name],
          'configured_variables':sorted(config), 'missing_required_variables':missing,
          'missing_input_paths':absent_paths,
          'mode':'execute' if a.execute else 'dry-run',
          'note':'Scientific input-hash and reference checks execute inside the R source.'}
print(json.dumps(report,indent=2))
if missing or absent_paths: raise SystemExit(2)
if a.execute:
    raise SystemExit(subprocess.run(report['command'],cwd=script.parent,env=env).returncode)
