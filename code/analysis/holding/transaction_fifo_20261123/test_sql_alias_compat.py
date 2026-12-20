"""Exercise the complete SQL paths affected by explicit reserved aliases."""
from pathlib import Path
import re
import tempfile
import duckdb

home = Path(__file__).resolve().parent
aggregate = (home / 'supplemental/aggregate.R').read_text()
curves = (home / 'supplemental/curves.R').read_text()
replacements = {
    ') AS INTEGER) week,': ') AS INTEGER) AS week,',
    "COALESCE(r.role,'Unidentified') role,": "COALESCE(r.role,'Unidentified') AS role,",
}
for old, new in replacements.items():
    assert aggregate.count(old) == 1
    aggregate = aggregate.replace(old, new)
old = "strftime(in_ts,'%Y-%m') month,"
assert curves.count(old) == 1
curves = curves.replace(old, "strftime(in_ts,'%Y-%m') AS month,")

def query(source, start):
    match = re.search('"(' + re.escape(start) + '[^"]*)"', source, re.S)
    assert match, start
    return match.group(1)

c = duckdb.connect()
c.execute('CREATE TABLE pc(wallet VARCHAR,symbol VARCHAR,amount DOUBLE,in_ts TIMESTAMP,'
          'class VARCHAR,dwell_sec DOUBLE,censored_sec DOUBLE,same_block BOOLEAN,'
          'same_tx BOOLEAN,is_initial BOOLEAN)')
c.execute("INSERT INTO pc VALUES ('a','USDC',10,'2020-01-01','matched',3600,NULL,false,false,false),"
          "('a','USDC',2,'2020-01-01','matched',0,NULL,true,true,false),"
          "('b','USDT',5,'2020-01-08','still_held',NULL,7200,false,false,false)")
c.execute('CREATE TABLE roles(wallet VARCHAR,role VARCHAR)')
c.execute("INSERT INTO roles VALUES ('a','Bridge'),('b','Unidentified')")
c.execute(query(aggregate, 'CREATE VIEW eligible'))
with tempfile.TemporaryDirectory() as d:
    path = (Path(d) / 'wallet.parquet').as_posix()
    c.execute(query(aggregate, 'COPY(SELECT f.wallet').replace('%s', path))
    c.execute(query(aggregate, 'CREATE VIEW fresh').replace('%s', path))
    c.execute('CREATE VIEW prior AS SELECT * FROM fresh')
    got = c.execute(query(aggregate, 'SELECT sum(CASE')).fetchone()
    assert got == (0, 0, 0)
    assert c.execute('SELECT sum(dollars),sum(n) FROM fresh').fetchone() == (15, 2)
    c.execute(query(aggregate, 'COPY(SELECT * FROM fresh)').replace('%s', (Path(d)/'pooled.parquet').as_posix()))
months = c.execute(query(curves, 'SELECT strftime')).fetchall()
assert len(months) == 1 and months[0][2:4] == (2, 2)
for key in ('symbol', 'wallet'):
    med = c.execute(query(curves, 'WITH durations AS').replace('%s', key)).fetchall()
    summaries = c.execute(query(curves, 'SELECT %s,count(DISTINCT').replace('%s', key)).fetchall()
    assert len(med) == 1 and med[0][1] == 1
    assert len(summaries) == 2
print('PASS: full aggregation, archived-bin comparison, monthly accounting, and exact median/summary SQL; DuckDB',duckdb.__version__)
