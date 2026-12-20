"""Execute the production SQL, checking zero/nonzero, censoring, and tiny mass."""
from pathlib import Path
import duckdb

HERE = Path(__file__).resolve().parent
con = duckdb.connect()
con.execute("CREATE TABLE events(wallet VARCHAR,symbol VARCHAR,ts TIMESTAMP,dir INTEGER,amount DOUBLE)")
con.executemany("INSERT INTO events VALUES(?,?,?,?,?)", [
    ('w','USDC','2020-01-01 00:00:00',1,100),
    ('w','USDC','2020-01-01 00:00:00',-1,30),
    ('w','USDC','2020-01-02 00:00:00',1,1e-12),
    ('w','USDC','2020-01-02 00:00:00',-1,1e-12),
    ('v','USDT','2025-01-01 00:00:00',1,7),
])
rows = con.execute((HERE/'sql/receipt_blocks.sql').read_text()).fetchdf()
assert rows.loc[rows.wallet=='w','week'].iloc[0] == 0
assert rows.loc[rows.wallet=='v','week'].iloc[0] == 261
assert rows.loc[rows.wallet=='w','zero_dollars'].iloc[0] == 30+1e-12
assert rows.loc[rows.wallet=='v','zero_dollars'].iloc[0] == 0
con.execute('''CREATE TABLE pieces(wallet VARCHAR,symbol VARCHAR,in_ts TIMESTAMP,
 amount DOUBLE,class VARCHAR,is_initial BOOLEAN,same_block BOOLEAN,dwell_sec DOUBLE,censored_sec DOUBLE)''')
con.executemany('INSERT INTO pieces VALUES(?,?,?,?,?,?,?,?,?)',[
 ('w','USDC','2020-01-01',30,'matched',False,True,0,None),
 ('w','USDC','2020-01-01',60,'matched',False,False,600,None),
 ('w','USDC','2020-01-01',10,'still_held',False,False,None,1000),
 ('v','USDT','2025-01-01',7,'still_held',False,False,None,0),
 ('v','USDT','2025-01-01',1e-12,'anomalous_negative',False,False,-1,None),
 # Tiny genuine failure mass must survive beside huge success dollars.
 ('q','DAI','2020-01-01',1e18,'matched',False,True,0,None),
 ('q','DAI','2020-01-01',1e-12,'matched',False,False,1,None),
 # Opening stock is never a dated receipt outcome.
 ('q','DAI','2020-01-01',900,'matched',True,False,100,None),
])
d = con.execute((HERE/'sql/older_cells.sql').read_text()).fetchdf().set_index('wallet')
assert d.loc['w','zero_dollars']==30 and d.loc['w','nonzero_dollars']==70
assert d.loc['v','nonzero_dollars']==7 and d.loc['v','zero_followup_dollars']==7
assert d.loc['v','anomalous_dollars']==1e-12
assert d.loc['q','positive_departure_dollars']==1e-12
assert d.loc['q','nonzero_dollars']==1e-12
assert d.loc['q','eligible_piece_dollars']-d.loc['q','zero_dollars']==0
assert len(d)==3
print('Production SQL passed: full denominator, original week origin, opening stock, anomalies, zero-followup and separately preserved tiny nonzero mass.')
