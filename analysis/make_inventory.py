"""Write SOURCE_SHA256.json: SHA-256 of every archive file except .git/, .validate-work/ and the inventory itself.
  python analysis/make_inventory.py"""
import hashlib, json
from pathlib import Path
ROOT = Path(__file__).resolve().parent.parent
pins = {}
for p in sorted(ROOT.rglob('*')):
    rel = p.relative_to(ROOT).as_posix()
    if p.is_file() and not rel.startswith(('.git/', '.validate-work/')) and '__pycache__/' not in rel and rel != 'SOURCE_SHA256.json':
        pins[rel] = hashlib.sha256(p.read_bytes()).hexdigest()
(ROOT / 'SOURCE_SHA256.json').write_text(json.dumps(pins, indent=1, sort_keys=True) + '\n', encoding='utf-8', newline='\n')
print(f'{len(pins)} files pinned')
