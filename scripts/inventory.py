"""Check the package tree and every test/example file against its ledger."""
import hashlib
from pathlib import Path
import re
import sys

root = Path.cwd()
docs = ["GUIDE.md", "README.md", "CHANGELOG.md", "FIXTURES.md", "LICENSE"]
for name in docs:
    if not Path(name).is_file():
        sys.exit("missing " + name)
    for target in re.findall(r'\]\(([^)]+)\)', Path(name).read_text()):
        path = (root / target).resolve()
        if not path.is_relative_to(root) or not path.is_file():
            sys.exit("broken link " + target)
records = re.findall(
    r'^([0-9a-f]{64})  (\S+)$', Path("FIXTURES.md").read_text(), re.M)
expected = {path: digest for digest, path in records}
if len(records) != len(expected):
    sys.exit("duplicate FIXTURES.md entries")
actual = {str(p): hashlib.sha256(p.read_bytes()).hexdigest()
          for folder in ("offline", "test", "test-offline", "examples", "scripts") for p in Path(folder).rglob("*")
          if p.is_file() and not {".stack-work", "dist", "dist-newstyle"}.intersection(p.parts)}
for name in docs:
    if name != "FIXTURES.md":
        actual[name] = hashlib.sha256(Path(name).read_bytes()).hexdigest()
if actual != expected:
    sys.exit("unlisted, changed or absent: " + str(sorted(
        k for k in actual.keys() | expected.keys() if actual.get(k) != expected.get(k))))
print("PASS guide links and synthetic file inventory")
