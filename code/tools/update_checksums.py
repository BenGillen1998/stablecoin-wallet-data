"""Regenerate the two integrity files from the Git index after reviewing changes."""
from pathlib import Path
import csv
import hashlib
import subprocess

ROOT = Path(__file__).resolve().parents[2]
MANIFEST = "code/MANIFEST.csv"
CHECKSUMS = "SHA256SUMS"


def git(*args):
    return subprocess.check_output(["git", *args], cwd=ROOT)


def main():
    # Use only tracked files that are in the staged snapshot. Never add files.
    paths = sorted(git("ls-files", "-z").decode("utf-8").strip("\0").split("\0"))
    if git("diff", "--name-only", "--", ".", ":(exclude)" + MANIFEST, ":(exclude)" + CHECKSUMS):
        raise SystemExit("Review and stage edits before calculating checksums.")
    if not paths or "verify.py" not in paths or "code/README.md" not in paths:
        raise SystemExit("Run in a Git checkout of the data and code repository.")
    records = {}
    for name in paths:
        if name in {MANIFEST, CHECKSUMS}:
            continue
        p = ROOT / name
        if p.is_symlink() or not p.is_file():
            raise SystemExit(f"Expected a file: {name}")
        raw = p.read_bytes()
        records[name] = (len(raw), hashlib.md5(raw).hexdigest(), hashlib.sha256(raw).hexdigest())
    with (ROOT / MANIFEST).open("w", encoding="utf-8", newline="") as f:
        writer = csv.writer(f, lineterminator="\n")
        writer.writerow(["path", "bytes", "md5", "sha256"])
        for name, hashes in records.items():
            if name.startswith("code/"):
                writer.writerow([name.removeprefix("code/"), *hashes])
    records[MANIFEST] = (None, None, hashlib.sha256((ROOT / MANIFEST).read_bytes()).hexdigest())
    entries = [f"{hashes[2]}  {name}\n" for name, hashes in sorted(records.items())]
    (ROOT / CHECKSUMS).write_bytes("".join(entries).encode("utf-8"))
    print(f"Updated {MANIFEST} and {CHECKSUMS} for {len(entries)} files.")


if __name__ == "__main__":
    main()
