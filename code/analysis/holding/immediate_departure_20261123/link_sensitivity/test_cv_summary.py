"""Independent fixed-fit scoring and infinite-loss fixtures; no fitting."""
from pathlib import Path
import hashlib, tempfile, unittest
import numpy as np
import pandas as pd
import cv_summary as c

def manifest(root):
    files=[p for p in root.iterdir() if p.name not in ('COMPLETE','output_manifest.csv')]
    pd.DataFrame([dict(file=p.name,md5=hashlib.md5(p.read_bytes()).hexdigest()) for p in files]).to_csv(root/'output_manifest.csv',index=False)
    digest=hashlib.md5((root/'output_manifest.csv').read_bytes()).hexdigest()
    (root/'COMPLETE').write_text('COMPLETE\nmanifest_md5='+digest+'\n')

def fixture(root):
    root.mkdir();wallets=[f'0x{j:040x}' for j in range(642)]
    roster=pd.DataFrame(dict(wallet=wallets,role=[f'R{j%6}' for j in range(642)],fold=[1+(j//6)%5 for j in range(642)]))
    roster.to_csv(root/'wallet_roster.csv',index=False)
    records=[]
    for rule in ('FIFO_BASE','OLDER_TX'):
        for link,shift in [('logit',0),('probit',.01),('cloglog',-.02)]:
            for j,row in roster.iterrows():
                amount=j+1
                records.append(dict(rule=rule,link=link,fold=row.fold,wallet=row.wallet,role=row.role,
                    dollars=amount,total_test_dollars=2*amount,brier=amount*(.2+shift),log_loss=amount*(.5+shift),infinite_loss_dollars=0))
    pd.DataFrame(records).to_csv(root/'wallet_scores.csv',index=False)
    pd.DataFrame(records)[['rule','link','fold']].drop_duplicates().to_csv(root/'fold_scores.csv',index=False)
    (root/'provenance.rds').write_bytes(b'FIXTURE ONLY');manifest(root)

class CVTests(unittest.TestCase):
    def setUp(self):self.tmp=tempfile.TemporaryDirectory();self.root=Path(self.tmp.name);self.source=self.root/'cv';fixture(self.source)
    def tearDown(self):self.tmp.cleanup()
    def test_exact_paired_constant_difference_and_denominator(self):
        levels,contrasts=c.summarize(self.source,self.root/'out')
        self.assertTrue(np.allclose(levels.scorable_fraction,.5))
        for row in contrasts.itertuples():
            target=.01 if row.alternative=='probit' else -.02
            self.assertTrue(np.allclose([row.estimate,row.lower,row.upper],target,atol=1e-14))
        with self.assertRaises(AssertionError):c.summarize(self.source,self.root/'out')
    def test_infinite_boundary_loss_is_preserved(self):
        path=self.source/'wallet_scores.csv';d=pd.read_csv(path,dtype={'wallet':str})
        k=(d.rule=='OLDER_TX')&(d.link=='probit');i=d.index[k][0]
        d.loc[i,'log_loss']=np.inf;d.loc[i,'infinite_loss_dollars']=d.loc[i,'dollars'];d.to_csv(path,index=False);manifest(self.source)
        levels,contrasts=c.summarize(self.source,self.root/'out')
        row=levels[(levels.rule=='OLDER_TX')&(levels.link=='probit')].iloc[0]
        self.assertTrue(np.isinf(row.log_loss));self.assertGreater(row.infinite_loss_dollars,0)
        target=contrasts[(contrasts.rule=='OLDER_TX')&(contrasts.alternative=='probit')&(contrasts.score=='log_loss')].iloc[0]
        self.assertFalse(target.defined);self.assertTrue(np.isnan(target.lower))
        self.assertTrue(contrasts[contrasts.score=='brier'].defined.all())
    def test_hash_nan_and_mask_rejections(self):
        path=self.source/'wallet_scores.csv';old=path.read_bytes();d=pd.read_csv(path,dtype={'wallet':str})
        d.loc[0,'brier']=np.nan;d.to_csv(path,index=False)
        with self.assertRaises(AssertionError):c.summarize(self.source,self.root/'out')
        manifest(self.source)
        with self.assertRaises(AssertionError):c.summarize(self.source,self.root/'out')
        path.write_bytes(old);d=pd.read_csv(path,dtype={'wallet':str});d.loc[0,'dollars']*=.5;d.to_csv(path,index=False);manifest(self.source)
        with self.assertRaises(AssertionError):c.summarize(self.source,self.root/'out')

if __name__=='__main__':unittest.main(verbosity=2)
