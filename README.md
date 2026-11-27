# UWLS and multiplicative-heterogeneity meta-analysis in the browser: validation against the R packages metafor and netmeta

Validated pages: the allmeta apps `multiplicative-ma` (pairwise unrestricted weighted least squares, UWLS) and `multiplicative-nma`
(two-arm network version), as published on allmeta main at commit `31e48df21ba12b1d69618417387714e5d897811b` (`app/original`) and
with the corrections of branch `f1000/p29-multiplicative-ma` at commit `134966bbe1bf03cb255612b9838039ed92a6f571` (`app/fixed`).
Upstream repository: https://github.com/mahmood726-cyber/allmeta. At archive build time the branch was not merged.
Release: allmeta v1.10.0, https://github.com/mahmood726-cyber/allmeta/releases/tag/v1.10.0; DOI 10.5281/zenodo.24515927.

## What is validated

Pairwise page: the UWLS estimate (inverse-variance fixed-effect estimate; SE multiplied by sqrt(phi), phi = Q/(k - 1), not floored;
95% CI with t(0.975, k - 1)), and the fixed-effect and Paule–Mandel random-effects rows shown beside it. Network page: the
common-effect contrast-based NMA of two-arm trials with every SE multiplied by sqrt(phi), phi = Q/(n - p), t(0.975, n - p)
intervals; the Paule–Mandel additive comparison and the AIC verdict. Reference: **R 4.6.0, metafor 5.2.1, netmeta 3.7.0**
(metadat 1.6.0, jsonlite 2.0.0): `rma(method = "FE")` scaled by sqrt(QE/(k - 1)) (cross-checked inside R against
`lm(yi ~ 1, weights = 1/vi)` within 1e-10), `rma(method = "FE")` and `rma(method = "PM")`; `netmeta(common = TRUE)` TE.common,
seTE.common, Q and df.Q. No package implements the page's network PM + AIC rule, so it is checked against an independent R
re-computation (`lm.wfit`, `uniroot`); these checks are labelled "[R re-computation]". The protocol is `PREREG.md`
(written before any result; addenda A1–A3 dated).

Corpus (complete enumeration, `data/ledger.csv`): every metadat data frame with `yi`/`vi` (15 inputs, 2,390 rows, none dropped), their k = 2
sub-inputs, display under "exponentiate" where |yi| <= 20, and 9 probes: **54 pairwise configurations**. All 13 netmeta datasets
contain multi-arm studies: each full network is a multi-arm refusal probe (13), and the 12 connected two-arm subnetworks plus 5
fitted probes (17 networks) are fitted with every treatment as reference (77 fits), with 3 further refusal probes:
**93 network configurations**.

Tolerances: |app - R| / max(1, |R|) <= 1e-9 for closed-form quantities; 1e-6 for the iterative Paule–Mandel quantities and the
network log-likelihood/AIC; I-squared compared on the 0–1 scale; counts, accepted rows, refusals, verdicts and displayed text
exact. Displayed numbers whose R value lies within 1e-6 of a rounding boundary are boundary-skipped (4 cells), not counted.

## Results

| Page | Checks passed |
|---|---|
| Original (main 31e48df) | **5253/5419** |
| Fixed (branch 134966b) | **5419/5419** |

Largest normalised differences on the fixed page: UWLS 1.8 × 10⁻¹³ (t quantile), network quantities 1.7 × 10⁻¹³ (t quantile; estimates and limits 1.5 × 10⁻¹³),
fixed-effect Wald limits 8.2 × 10⁻¹⁰ (the page's normal-quantile approximation), PM quantities 1.3 × 10⁻¹² (limits 8.4 × 10⁻¹⁰).
Per-quantity counts: `results/comparison-*.csv`; every failure: `results/failures-original.txt`.

## Faults found and fixed (all 166 original failures)

| Fault (original page) | Failing checks | Fix (branch commit) |
|---|---:|---|
| D1 malformed numbers prefix-parsed by `parseFloat` (`0.4oops` -> 0.4, `0.2x` -> SE 0.2) on both pages | 108 | strict whole-field numbers (bdd2edc) |
| D2 multi-arm trials fitted as independent contrasts (no study field; the page's own scope note excludes them) | 28 | optional 5th field = study label; a label on more than one contrast refuses the fit (bdd2edc) |
| D3 df = 0 networks (single contrast, spanning tree): Q is rounding noise, ML phi = Q/n -> 0, the page printed an arbitrary AIC verdict (e.g. "Multiplicative preferred, ΔAIC = 139.60", or NaN) that changed with the reference treatment | 30 | no AIC verdict when df = 0; "φ not estimable" message (134966b) |

Failing tests were committed first (e4a5576, 7b6638d): `tests/test_multiplicative_pages.py` in allmeta, 7/7 after the fix.

## Conventions (stated, not defects)
- phi < 1 is not floored (as `lm`): UWLS intervals are then narrower than the fixed-effect interval; the page says so.
- Network df = 0: phi set to 1, fixed-effect SEs and normal-quantile intervals (= netmeta common-effect limits), no AIC verdict.
- Fixed-effect and PM rows use normal-quantile (Wald) intervals; UWLS uses t(k - 1).
- The network AIC uses the PM tau-squared plug-in for the additive model and phi_ML = Q/n for the multiplicative model (engine
  header); it is an approximate model-selection aid, checked here only for arithmetic agreement with the stated formulas.

## Reproduce

Requirements: R 4.6.0 with exactly metafor 5.2.1, netmeta 3.7.0, metadat 1.6.0 and jsonlite 2.0.0; optionally Node.js (any
recent version) to re-run the pages; Python 3 (standard library) for the verifier. Set `R_LIBS_USER` to the libraries holding
these versions and `R_ENVIRON_USER` to an empty file (`NUL` on Windows). From the archive root:

```text
Rscript validate.R
python analysis/verify_archive.py
```

`validate.R` refuses any version difference; SHA-256 checks the inventory (`SOURCE_SHA256.json`); rebuilds the corpus from
metadat/netmeta (must be byte-identical to `data/`); refits the full R reference (must match `results/reference.json` within
1e-12); re-runs both page snapshots in Node (if available) and requires identical captures; compares the archived captures of
both pages with the fresh reference (counts must equal `expected/paper_values.json`); and plants three defects (P1 one app
UWLS Q × (1 + 1e-8), P2 one network configuration dropped, P3 one reference SE × (1 + 1e-8)), each of which must make the gate
fail. The first P1 attempt perturbed a UWLS SE of 0.042 and was NOT detected: 1e-8 relative is 4.2 × 10⁻¹⁰ absolute, below the
1e-9 × max(1, |R|) tolerance. validate.R keeps this as an informative check that must pass, so the tolerance floor is visible.
An existing `.validate-work/` is refused. The last line is

```text
5419/5419 checks pass (fixed page, allmeta branch f1000/p29-multiplicative-ma at 134966b; 4 boundary-skipped display cells not counted)
```

Fresh validation: `Rscript validate.R` on a `git archive` copy of archive commit f48fa26 (R 4.6.0, the pinned versions, Node
v24.22.0; 531.5 s) printed original 5253/5419 (matches expected), fixed 5419/5419, and all three planted defects detected;
`verify_archive.py` printed ARCHIVE PASS (`results/fresh-validate-f48fa26.log`; library paths replaced by tokens).
The same machine was used for the archive build; a second-machine run has not been done.

Figure records (`figures/`): `capture.js` drove headless Microsoft Edge 155.0.4283.62 over the DevTools protocol on the
`app/fixed` pages (file URLs, light colour scheme, device scale factor 3, only `#hub-back` hidden), entering
`metadat::dat.assink2016` (Figure 1) and `netmeta::Senn2013::two-arm` with reference `plac` (Figure 2) exactly as in
`data/corpus.json`; `capture-log.json` holds the text Edge rendered. `check_and_tiff.py` requires that text to equal the
validated Node capture cell for cell (5/5 checks, `check_figures.log`; a planted cell change fails, `check_figures-plant.log`),
then the only post-processing: resize to 2400 px wide and save RGB LZW TIFF at 300 dpi (verified on re-open).

## Limits
- Pages were run in Node.js (VM, minimal simulated document, the page's own scripts in document order and its own click
  handlers); no browser engine was used for the counts. Layout, accessibility and other browsers are untested here; figures were
  captured in Microsoft Edge (headless).
- Network scope is two-arm trials only: multi-arm trials are refused, not modelled. Q and phi assume independent contrasts.
- metadat inputs with dependent effect sizes (e.g. dat.assink2016, dat.mccurdy2020) are used as marginal numerical inputs; no
  substantive conclusion is drawn from pooling them as independent.
- The pages show no p-values and no prediction intervals; none are checked.
- Only R 4.6.0 with the listed versions was used; other versions are refused, not assumed equivalent.

## Layout
`app/` page snapshots (byte-identical to the upstream git blobs, `app/app-sha256.json`) and the allmeta licence; `R/` corpus,
reference, comparison and version scripts; `bench/run_app.js` the Node harness; `data/` corpus and ledger; `results/` reference,
captures, comparisons, failures and `summary.json`; `expected/paper_values.json` pinned counts; `analysis/` verifier and
inventory writer; `PREREG.md` the protocol. MIT licence for the archive tooling (`LICENSE`); the app files keep allmeta's licence.
