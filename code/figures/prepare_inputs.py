#!/usr/bin/env python3
"""Create the few display adapters from numerical analysis outputs.

No models are fitted. Outputs are derived summaries, written outside the release.
Other figure inputs are written directly by the weekly/holding export stages.
"""
import argparse
from pathlib import Path
import numpy as np
import pandas as pd

ROLE_NAMES={'Centralized exchange':'Centralised exchange','DeFi protocol':'DeFi/token contracts',
            'Other (labeled)':'Other labelled','Other identified':'Other labelled'}

def main():
    p=argparse.ArgumentParser(description=__doc__)
    p.add_argument('--raw-panel',type=Path,required=True)
    p.add_argument('--holding-role-timing',type=Path,required=True)
    p.add_argument('--event-coefficients',type=Path,required=True)
    p.add_argument('--output',type=Path,required=True)
    a=p.parse_args();a.output.mkdir(parents=True,exist_ok=True)
    d=pd.read_csv(a.raw_panel,dtype={'base':str,'wallet_episode':str})
    if d.groupby('base').role.nunique().max()!=1:raise ValueError('Wallet categories must be fixed within address.')
    counts=d.groupby('role').agg(addresses=('base','nunique'),observation_periods=('wallet_episode','nunique')).reset_index()
    counts=counts.rename(columns={'role':'wallet_role'})
    counts.wallet_role=counts.wallet_role.replace(ROLE_NAMES)
    counts=pd.concat([counts,pd.DataFrame([{'wallet_role':'All','addresses':d.base.nunique(),'observation_periods':d.wallet_episode.nunique()}])],ignore_index=True)
    counts.to_csv(a.output/'category-counts.csv',index=False)
    timing=pd.read_csv(a.holding_role_timing,comment='#')
    timing.wallet_role=timing.wallet_role.replace(ROLE_NAMES)
    timing=timing.loc[timing.wallet_role.ne('All'),['wallet_role','inflow_usd_billion']]
    timing=pd.concat([timing,pd.DataFrame([{'wallet_role':'All','inflow_usd_billion':timing.inflow_usd_billion.sum()}])],ignore_index=True)
    timing.to_csv(a.output/'composition-role-timing.csv',index=False)
    events=pd.read_csv(a.event_coefficients)
    events=events.loc[events.coefficient.str.startswith('flow::')].sort_values('coefficient')
    if len(events)!=6 or not events.family_n.eq(24).all() or not events.n_boot.eq(500).all():
        raise ValueError('Expected six flow rows from the 24-coefficient, 500-draw family.')
    out=pd.DataFrame({'event':events.coefficient.str.split('::').str[1],
         'family_size':events.family_n,'confidence_level':.95,'n_ok':events.n_boot,
         'interval_method':'sup-t over twenty-four event coefficients',
         'mean_flow_change_pct':100*(np.exp(events.estimate)-1),
         'ci_low_pct':100*(np.exp(events.lower)-1),'ci_high_pct':100*(np.exp(events.upper)-1)})
    out.to_csv(a.output/'event-flows.csv',index=False)
    print('Wrote category-counts.csv, composition-role-timing.csv and event-flows.csv')

if __name__=='__main__':main()
