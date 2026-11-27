"""Fail-closed archive verifier for multiplicative-ma-reproducible.

  python analysis/verify_archive.py      (from anywhere; standard library only)

Checks: (1) SHA-256 inventory SOURCE_SHA256.json covers exactly the files present; (2) app/original and app/fixed match
app/app-sha256.json and the upstream blob hashes recorded there; (3) every configuration in data/corpus.json is present once
in each archived app capture and in results/reference.json; (4) expected/paper_values.json equals the counts in
results/summary.json; (5) metadata placeholders and text hygiene (no CR, no absolute user paths, no tabs in markdown).
Exits 1 on the first failing group, printing every failure of that group.
"""
import hashlib, json, sys
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
SKIP_DIRS = ('.git/', '.validate-work/')
fails = []

def sha(p):
    return hashlib.sha256(Path(p).read_bytes()).hexdigest()

def files():
    out = []
    for p in sorted(ROOT.rglob('*')):
        if p.is_file():
            rel = p.relative_to(ROOT).as_posix()
            if rel.startswith(SKIP_DIRS) or '__pycache__/' in rel or rel == 'SOURCE_SHA256.json':
                continue
            out.append(rel)
    return out

def group(name, problems):
    if problems:
        print(f'FAIL {name}:')
        for x in problems[:20]:
            print('  ', x)
        sys.exit(1)
    print(f'PASS {name}')

def load(rel):
    return json.loads((ROOT / rel).read_text(encoding='utf-8'))

# 1 inventory
pins = load('SOURCE_SHA256.json')
present = files()
probs = [f'missing {f}' for f in sorted(set(pins) - set(present))] + [f'unlisted {f}' for f in sorted(set(present) - set(pins))]
probs += [f'hash {f}' for f in present if f in pins and sha(ROOT / f) != pins[f]]
group(f'inventory ({len(pins)} files)', probs)

# 2 app snapshots
app = load('app/app-sha256.json')
probs = []
for variant in ('original', 'fixed'):
    rec = app[variant]
    for rel, h in rec['files'].items():
        p = ROOT / 'app' / variant / rel
        if not p.is_file() or sha(p) != h:
            probs.append(f'{variant}/{rel}')
        gb = rec['git_blob'].get(rel)
        if p.is_file() and gb:
            data = p.read_bytes()
            if hashlib.sha1(b'blob %d\0' % len(data) + data).hexdigest() != gb:
                probs.append(f'{variant}/{rel} differs from git blob {gb} of commit {rec["commit"]}')
group('app snapshots (sha256 + upstream git blob identity)', probs)

# 3 coverage
corpus = load('data/corpus.json')
ref = load('results/reference.json')
ids = {'pairwise': [c['id'] for c in corpus['pairwise']], 'nma': [c['id'] for c in corpus['nma']]}
probs = []
for k, v in ids.items():
    if len(v) != len(set(v)):
        probs.append(f'duplicate ids in corpus {k}')
    if set(v) != set(ref[k]):
        probs.append(f'reference {k} ids differ from corpus')
for variant in ('original', 'fixed'):
    for k, page in (('pairwise', 'ma'), ('nma', 'nma')):
        cap = load(f'results/app-{variant}-{page}.json')
        if set(cap['configs']) != set(ids[k]) or len(cap['configs']) != len(ids[k]):
            probs.append(f'capture {variant}-{page} does not cover the corpus exactly')
group(f'coverage ({len(ids["pairwise"])} pairwise + {len(ids["nma"])} network configurations, 2 page variants)', probs)

# 4 expected counts
exp = load('expected/paper_values.json')
summ = load('results/summary.json')
probs = [f'{k}: expected {exp[k]} archived {summ.get(k)}' for k in exp if k in ('original', 'fixed') and exp[k] != summ.get(k)]
group('expected counts', probs)

# 5 metadata + hygiene
probs = []
cff = (ROOT / 'CITATION.cff').read_text(encoding='utf-8')
zen = load('.zenodo.json')
if '<ALLMETA' in cff or '<ALLMETA' in json.dumps(zen):
    probs.append('unfilled <ALLMETA placeholder in CITATION.cff or .zenodo.json')
for tok in ('v1.10.0', '10.5281/zenodo.24515927'):
    if tok not in cff:
        probs.append(f'CITATION.cff lacks {tok}')
    if tok not in json.dumps(zen):
        probs.append(f'.zenodo.json lacks {tok}')
for rel in present:
    if rel.startswith('app/') or not rel.endswith(('.md', '.R', '.py', '.js', '.json', '.cff', '.csv', '.txt')):
        continue
    b = (ROOT / rel).read_bytes()
    if b'\r' in b:
        probs.append(f'CR in {rel}')
    t = b.decode('utf-8', 'replace')
    users = 'Us' + 'ers'   # split so this file does not match itself
    if any(p in t for p in ('C:\\' + users + '\\', 'C:/' + users + '/', '/c/' + users + '/')):
        probs.append(f'absolute user path in {rel}')
group('metadata and text hygiene', probs)
print('ARCHIVE PASS')
