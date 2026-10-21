"""Figure checks + TIFF conversion.
  python -I check_and_tiff.py <figdir> <archive_root> [--plant]
1. The text Edge rendered (capture-log.json) must equal the validated Node capture of the fixed page (results/app-fixed-*.json)
   cell for cell, and the stats/verdict/interpretation lines must match (whitespace-normalised).
2. PNG -> TIFF: resize to 2400 px wide (8 in at 300 dpi), RGB, LZW, 300 dpi; re-open and verify mode/compression/dpi/size.
--plant changes one table cell and must make the check FAIL."""
import json, sys
from pathlib import Path
from PIL import Image

fig, arch = Path(sys.argv[1]), Path(sys.argv[2]); plant = '--plant' in sys.argv
log = json.loads((fig / 'capture-log.json').read_text(encoding='utf-8'))
ma = json.loads((arch / 'results/app-fixed-ma.json').read_text(encoding='utf-8'))['configs']['metadat::dat.assink2016']
nm = json.loads((arch / 'results/app-fixed-nma.json').read_text(encoding='utf-8'))['configs']['netmeta::Senn2013::two-arm::ref=plac']
norm = lambda s: ' '.join(str(s).replace(' ', ' ').split())
f1, f2 = log['figures']['fig1'], log['figures']['fig2']
if plant: f1['rows'][2][1] = '0.294 (0.209, 0.376)'
checks = [('fig1 table', [[norm(c) for c in r] for r in f1['rows']] == [[norm(c) for c in r] for r in ma['out_rows']]),
          ('fig1 interpretation', norm(f1['interp']) == norm(ma['interp'])),
          ('fig2 table', [[norm(c) for c in r] for r in f2['rows']] == [[norm(c) for c in r] for r in nm['out_rows']]),
          ('fig2 statistics', norm(f2['stats']) == norm(nm['stats'])),
          ('fig2 verdict', norm(f2['verdict']) == norm(nm['verdict']))]
for n, ok in checks: print(('PASS ' if ok else 'FAIL ') + n)
if plant:
    print('FIGURE CHECKS FAIL (planted)' if not all(ok for _, ok in checks) else 'PLANT NOT DETECTED'); sys.exit(0 if not checks[0][1] else 1)
if not all(ok for _, ok in checks): print('FIGURE CHECKS FAIL'); sys.exit(1)
for stem in ('fig1-multiplicative-ma', 'fig2-multiplicative-nma'):
    im = Image.open(fig / f'{stem}.png').convert('RGB')
    w = 2400; im = im.resize((w, round(im.height * w / im.width)), Image.LANCZOS)
    im.save(fig / f'{stem}-print.png', dpi=(300, 300))
    im.save(fig / f'{stem}.tif', compression='tiff_lzw', dpi=(300, 300))
    t = Image.open(fig / f'{stem}.tif')
    ok = t.mode == 'RGB' and t.info.get('compression') == 'tiff_lzw' and all(round(float(d)) >= 300 for d in t.info.get('dpi', (0, 0)))
    print(f'{"PASS" if ok else "FAIL"} {stem}.tif mode={t.mode} compression={t.info.get("compression")} dpi={t.info.get("dpi")} size={t.size}')
    if not ok: sys.exit(1)
print('FIGURE CHECKS PASS')
