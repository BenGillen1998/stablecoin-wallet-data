"""Verify all packaged bytes. This is an integrity check, not scientific replication."""
from pathlib import Path
import argparse
import csv
import hashlib
import json
import sys

parser = argparse.ArgumentParser()
parser.add_argument("--root", type=Path, default=Path(__file__).resolve().parents[1])
parser.add_argument("--require-release-ready", action="store_true")
args = parser.parse_args()
root = args.root.resolve()
rows = list(csv.DictReader((root / "MANIFEST.csv").open(encoding="utf-8")))
failures = []
seen = set()
for row in rows:
    rel = row["path"]
    p = (root / rel).resolve()
    if root not in p.parents or rel in seen:
        failures.append("invalid or duplicate manifest path: " + rel); continue
    seen.add(rel)
    if not p.is_file():
        failures.append("missing: " + rel); continue
    data = p.read_bytes()
    if len(data) != int(row["bytes"]) or hashlib.md5(data).hexdigest() != row["md5"] or hashlib.sha256(data).hexdigest() != row["sha256"]:
        failures.append("checksum/size mismatch: " + rel)
for p in root.rglob("*"):
    if p.is_file():
        rel = p.relative_to(root).as_posix()
        if rel not in seen and rel != "MANIFEST.csv" and not rel.startswith("validation/") and "__pycache__" not in p.parts:
            failures.append("unmanifested file: " + rel)
status = json.loads((root / "RELEASE_STATUS.json").read_text(encoding="utf-8"))
if args.require_release_ready and status["status"] != "CERTIFIED_FOR_RELEASE":
    failures.append("candidate is not certified for release; see RELEASE_STATUS.json")
print(json.dumps({"files_checked": len(rows), "integrity_pass": not failures, "status": status["status"], "failures": failures}, indent=2))
sys.exit(bool(failures))
