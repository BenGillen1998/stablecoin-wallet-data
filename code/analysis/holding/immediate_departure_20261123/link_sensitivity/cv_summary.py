"""Fixed-fit paired whole-wallet uncertainty for link CV; no fitting."""
from pathlib import Path
import argparse, hashlib, json
import numpy as np
import pandas as pd


def summarize(source, output):
    source, output = Path(source), Path(output)
    assert (source / 'COMPLETE').is_file(), 'CV merge incomplete'
    manifest = pd.read_csv(source / 'output_manifest.csv', dtype=str)
    assert {'wallet_scores.csv','wallet_roster.csv','fold_scores.csv','provenance.rds'} <= set(manifest.file)
    assert not manifest.file.duplicated().any()
    digest = hashlib.md5((source / 'output_manifest.csv').read_bytes()).hexdigest()
    assert 'manifest_md5=' + digest in (source / 'COMPLETE').read_text()
    for row in manifest.itertuples(index=False):
        assert Path(row.file).name == row.file
        assert hashlib.md5((source / row.file).read_bytes()).hexdigest() == row.md5
    D = pd.read_csv(source / 'wallet_scores.csv', dtype={'wallet': str, 'role': str})
    roster = pd.read_csv(source / 'wallet_roster.csv', dtype={'wallet': str, 'role': str})
    assert len(roster) == 642 and not roster.wallet.duplicated().any()
    assert len(D[['rule','link','fold']].drop_duplicates()) == 30
    assert not D.duplicated(['rule','link','wallet']).any()
    assert D.wallet.isin(roster.wallet).all()
    roles = sorted(roster.role.unique())
    rng = np.random.default_rng(20261123)
    multiplicities = np.zeros((2000,642), dtype=np.int32)
    for b in range(2000):
        for role in roles:
            ix = np.flatnonzero(roster.role.to_numpy() == role)
            chosen = rng.choice(ix, len(ix), replace=True)
            multiplicities[b] += np.bincount(chosen, minlength=642)
    estimates, draws, coverage = {}, {}, []
    for rule in ('FIFO_BASE','OLDER_TX'):
        masks = []
        for link in ('logit','probit','cloglog'):
            subset = D[(D.rule==rule)&(D.link==link)].set_index('wallet')
            assert not subset[['dollars','total_test_dollars','brier','log_loss','infinite_loss_dollars']].isna().any().any()
            assert subset.role.eq(roster.set_index('wallet').loc[subset.index].role).all()
            assert subset.fold.eq(roster.set_index('wallet').loc[subset.index].fold).all()
            sub = subset.reindex(roster.wallet)
            columns = ['dollars','total_test_dollars','brier','log_loss','infinite_loss_dollars']
            V = sub[columns].fillna(0).to_numpy(float)
            assert np.isfinite(V[:,[0,1,2,4]]).all() and (V>=0).all()
            assert np.all(V[:,0] <= V[:,1]*(1+1e-12))
            masks.append(V[:,:2])
            denom = V[:,0].sum()
            assert denom>0
            B = multiplicities @ V[:,0]
            assert (B>0).all()
            estimates[rule,link,'brier'] = V[:,2].sum()/denom
            draws[rule,link,'brier'] = (multiplicities @ V[:,2])/B
            logloss = V[:,3]
            estimates[rule,link,'log_loss'] = logloss.sum()/denom
            finite = np.isfinite(logloss)
            L = (multiplicities @ np.where(finite,logloss,0))/B
            L[(multiplicities[:,~finite]>0).any(axis=1)] = np.inf
            draws[rule,link,'log_loss'] = L
            coverage.append(dict(rule=rule,link=link,total_test_dollars=V[:,1].sum(),scorable_dollars=denom,
                scorable_fraction=denom/V[:,1].sum(),infinite_loss_dollars=V[:,4].sum(),
                brier=estimates[rule,link,'brier'],log_loss=estimates[rule,link,'log_loss']))
        assert all(np.array_equal(masks[0],v) for v in masks[1:]), 'Link masks differ'
    contrasts = []
    for rule in ('FIFO_BASE','OLDER_TX'):
        for link in ('probit','cloglog'):
            for score in ('brier','log_loss'):
                a,b = estimates[rule,link,score],estimates[rule,'logit',score]
                da,db = draws[rule,link,score],draws[rule,'logit',score]
                valid = np.isfinite(a) and np.isfinite(b) and np.isfinite(da).all() and np.isfinite(db).all()
                if valid:
                    delta = a-b;lo,hi = np.quantile(da-db,[.025,.975],method='linear')
                else: delta=lo=hi=np.nan
                contrasts.append(dict(rule=rule,alternative=link,score=score,estimate=delta,lower=lo,upper=hi,
                    defined=valid,draws=2000,coverage='pointwise 95%; fixed training fits and folds',
                    interpretation='alternative minus logit; smaller score is better'))
    assert not output.exists() or not any(output.iterdir()), 'Refuse overwrite'
    output.mkdir(parents=True,exist_ok=True)
    pd.DataFrame(coverage).to_csv(output/'pooled_scores.csv',index=False)
    pd.DataFrame(contrasts).to_csv(output/'paired_score_changes.csv',index=False)
    metadata=dict(status='complete',cv_manifest_md5=digest,seed=20261123,draws=2000,
        resampling='whole wallets within category, paired across links and accounting rules',
        conditioning='fixed five folds, fitted models, and date-only spline basis',
        infinite_losses='reported without clipping; undefined differences receive no interval',
        brier='sum[Z(1-p)^2+N p^2]/sum[Z+N]',
        script_sha256=hashlib.sha256(Path(__file__).read_bytes()).hexdigest())
    (output/'provenance.json').write_text(json.dumps(metadata,indent=2)+'\n')
    (output/'COMPLETE').write_text('COMPLETE\n')
    return pd.DataFrame(coverage), pd.DataFrame(contrasts)


if __name__=='__main__':
    p=argparse.ArgumentParser();p.add_argument('source');p.add_argument('output');a=p.parse_args()
    print(summarize(a.source,a.output)[1].to_string(index=False))
