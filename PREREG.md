# PREREG — paper 29: multiplicative-heterogeneity (UWLS) meta-analysis and two-arm NMA in allmeta

Written 2026-10-21, BEFORE any app output or R result was produced in this lane. Only the source code of the pages
was read (allmeta main 31e48df21ba12b1d69618417387714e5d897811b). Its SHA-256 is recorded in STATUS.md at the time of writing;
any later change is an addendum below a dated line, never an edit of this text.

## 1. Apps under test (the "page")
- `multiplicative-ma/index.html` (pairwise) — loads `shared/build-info.js`, `shared/ma-core.js`, `shared/uwls.js`, then its inline script.
- `multiplicative-nma/index.html` (network) — loads `shared/build-info.js`, `shared/ma-core.js`, `shared/multiplicative-nma.js`, then its inline script.
- Harness: Node.js runs those files in a VM context in the page's order, with a minimal simulated document holding the page's element ids.
  Each configuration is entered by setting the textarea value (and the reference / scale selects) and dispatching the page's own
  `click` handler on the run button. Full-precision numbers are captured by wrapping the engine entry points
  (`AlmUWLS.uwls`, `AlmMaCore.pool`, `AlmMultiplicativeNMA.fit`) AFTER the page has loaded them (the wrapper returns the engine's own
  object unchanged); the rendered table/stat/verdict text is captured from the simulated DOM.

## 2. R oracle (pinned; the run refuses on any version difference)
R 4.6.0, metafor 5.2.1, netmeta 3.7-0, metadat and jsonlite at the versions installed in the lane library (recorded in versions.R).
- Pairwise UWLS: `rma(yi, vi, method = "FE")`: mu = beta, seFE = se, Q = QE, df = k - 1, phi = Q/df (unfloored),
  se = seFE * sqrt(phi), CI = mu -/+ qt(0.975, df) * se, tCrit = qt(0.975, df). Cross-check inside R (not counted): the same numbers
  from `summary(lm(yi ~ 1, weights = 1/vi))` within 1e-10.
- Pairwise fixed-effect row: `rma(method = "FE", test = "z")`: mu, se, ci.lb, ci.ub.
- Pairwise additive row: `rma(method = "PM", test = "z", control = list(tol = 1e-12, maxiter = 10000))`: tau2, mu, se, ci.lb, ci.ub, I2.
- Network: `netmeta(TE, seTE, treat1, treat2, studlab, common = TRUE, reference.group = ref, sm = "MD")` with treat1 = the app's
  trtB, treat2 = trtA (app effect = trtB vs trtA): estimate = TE.common[t, ref], seFE = seTE.common[t, ref], Q, df.Q, I2 = max(0,(Q-df)/Q);
  phi = Q/df.Q; se = seFE*sqrt(phi); CI = estimate -/+ qt(0.975, df) * se. If df.Q = 0 the app's convention (phi = 1, z interval) is the
  expected value: se = seFE, CI = netmeta lower.common/upper.common.
- Network additive comparison and AIC (no package implements the app's PM-for-NMA + AIC rule): independent R re-computation —
  Paule–Mandel tau2 by `uniroot` on generalised Q(tau2) = n - p using `lm.wfit` on the incidence design (tol 1e-14), then
  logLik/AIC by the formulas stated in the engine header, verdict by the stated >= 2 rule. These are reported as a separate
  "R re-computation" group, not as package agreement.

## 3. Corpus (complete enumeration, no truncation)
- Pairwise: every object listed by `data(package = "metadat")` that is a data.frame with numeric columns `yi` and `vi`. Rows with
  finite yi and finite vi > 0 are entered as `yi, sqrt(vi)` printed with 17 significant digits (R and page receive the same doubles;
  R uses vi = sei^2). Inputs with < 2 such rows are refusal probes. Every input is run under scale "as entered"; display checks
  are also run under "exponentiate".
- k = 2: for every pairwise input with >= 3 rows, the sub-input of its first two accepted rows (df = 1, t = 12.706).
- Network: every dataset of netmeta 3.7-0. Contrast-level datasets are used as supplied; arm-level datasets are converted with
  `pairwise()` (measure as in the dataset's help example; this is input preparation only). A network whose studies are all two-arm
  is a corpus network, fitted with every treatment as reference. For a network with multi-arm studies: (a) the full contrast set is a
  multi-arm REFUSAL probe; (b) the two-arm-only subnetwork (multi-arm studies dropped) is a corpus network if it is connected with
  >= 2 treatments. Each contrast line carries the study label as a 5th field: `trtA, trtB, effect, SE, study`.
- Probes (pairwise): k = 1 (refusal text), phi < 1 (unfloored convention: SE and CI NARROWER than fixed effect, interpretation text says
  "< 1"), identical effects (Q = 0, phi = 0), malformed numeric fields (`0.4oops`, `0.2x` as SE: line must be rejected), SE = 0,
  negative SE, missing SE, comment and blank lines, tab separator, optional label.
- Probes (network): disconnected network (refusal), under-identified (refusal), one contrast / df = 0 (convention above),
  two treatments with two contrasts (must equal the pairwise UWLS app on the same data), malformed numeric field, multi-arm study (refusal).

## 4. Expected behaviour that counts as a defect if absent
- Malformed numeric fields are rejected (not prefix-parsed).
- Contrasts sharing a study label (multi-arm trial) are refused, as the page's own scope note says the engine cannot model them.
- k < 2 refused; disconnected / under-identified networks refused.

## 5. Tolerances
- Closed-form quantities (all UWLS, FE, network common-effect quantities, Q, phi, tCrit, I2 network): |app - R| / max(1, |R|) <= 1e-9.
- Iterative quantities (pairwise PM tau2 and every quantity of the PM row; network PM tau2, logLik, AIC): <= 1e-6, because both sides
  solve a root-finding problem with different algorithms and stopping rules.
- I2 (pairwise, 0-100 scale) is compared on the 0-1 scale.
- Integers (k, df, n, p), refusals, verdict category and strings: exact.
- Displayed text: equal to the page's formatting rule applied to the R value; a cell whose R value lies within 1e-9 of a rounding
  boundary is counted as boundary-skipped, not passed.

## 6. Gate and planted defects
- The gate prints `N/N checks pass` and exits nonzero unless every check passes AND every pre-registered configuration is present
  in both the app capture and the reference (coverage check).
- Planted defects (each must make the gate FAIL; result recorded): (P1) one captured app value multiplied by (1 + 1e-8);
  (P2) one configuration deleted from the app capture; (P3) one reference value perturbed after its hash was recorded.
- Report original-page counts (main 31e48df) and fixed-page counts (branch f1000/p29-multiplicative-ma) separately.

## 7. Worked example
A CC-BY observational meta-analysis in which UWLS and random effects differ; chosen from the metadat corpus (observational,
heterogeneous, licence checked) before figures are made; its numbers are taken from the validated capture.

---
## Addenda (dated; written after results existed — they do not alter sections 1–7 above)
- A1 (2026-10-21 ~21:40 UTC, written into build_corpus.R before the first comparison): the "exponentiate" display variant is
  built only for pairwise inputs with all |yi| <= 20 (JavaScript toFixed switches to exponent notation at 1e21, R sprintf does
  not); network display checks use "as entered" only. Recorded per input in data/ledger.csv.
- A2 (2026-10-21 ~22:00 UTC, after the first comparison found defect D3): for networks with df = 0 the expected behaviour is
  "no AIC comparison" (verdict "not estimable", null logLik/AIC); the original page reports an arbitrary verdict and is counted
  as failing these checks. All other df = 0 expectations of section 2 are unchanged.
- A3 (same time): the Node harness stripped any "<...>" span as a tag, deleting the page's literal "< 2" text; it now strips only
  real tags (as the HTML parser does). Harness defect, not a page defect; every capture was re-made after the change.
