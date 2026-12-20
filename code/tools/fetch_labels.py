"""Fetch the three frozen label snapshots, rejecting a stale or corrupt cache."""
from pathlib import Path
import argparse
import hashlib
import json
import urllib.request

SOURCES = [
    ("combinedAccountLabels.json", "brianleect/etherscan-labels", "35bf798c2d9e39e82931994cb559a102c32903e4", "data/etherscan/combined/combinedAccountLabels.json", "1365a775d69ba4dfbc623f762c4be1f2"),
    ("combinedTokenLabels.json", "brianleect/etherscan-labels", "2dec0bc51da17dc3f4fa56881cb14b7401c0dd36", "data/etherscan/combined/combinedTokenLabels.json", "6dfe1b706558338efe792acc097fcefa"),
    ("dawsbot_accounts.csv", "dawsbot/eth-labels", "3446e22d803b399aae93945ddbdd474c8d60297b", "data/csv/accounts.csv", "d363f68ee6f5b7a05a2213a15041f77f"),
]
parser = argparse.ArgumentParser()
parser.add_argument("destination", type=Path)
args = parser.parse_args()
args.destination.mkdir(parents=True, exist_ok=True)
for name, repo, commit, rel, expected in SOURCES:
    dest = args.destination / name
    if dest.exists():
        data = dest.read_bytes()
    else:
        url = f"https://raw.githubusercontent.com/{repo}/{commit}/{rel}"
        with urllib.request.urlopen(url, timeout=60) as response:
            data = response.read()
    actual = hashlib.md5(data).hexdigest()
    if actual != expected:
        raise SystemExit(f"REFUSING {name}: MD5 {actual}, expected {expected}; no file replaced")
    if not dest.exists():
        with dest.open("xb") as output: output.write(data)
    print(json.dumps({"file": name, "bytes": len(data), "md5": actual, "verified": True}), flush=True)
