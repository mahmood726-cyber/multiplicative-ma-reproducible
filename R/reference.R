# R reference for paper 29 (PREREG.md section 2). Reads data/corpus.json, writes <OUT>/reference.json.
# Pairwise: metafor rma FE (UWLS = FE with SE x sqrt(Q/(k-1)), t_{k-1} CI; cross-checked against lm), rma FE z, rma PM.
# Network: netmeta common-effect (TE.common, seTE.common, Q, df.Q) + sqrt(phi) inflation; PM tau2 / logLik / AIC by an
# independent R re-computation (lm.wfit on the incidence design + uniroot).
suppressPackageStartupMessages({ library(metafor); library(netmeta); library(jsonlite) })
if (!exists('OUT')) OUT <- Sys.getenv('P29_OUT', '.')
if (!exists('CORPUS')) CORPUS <- Sys.getenv('P29_CORPUS', 'data/corpus.json')
corpus <- fromJSON(CORPUS, simplifyVector = FALSE)
num <- function(x) as.numeric(unlist(x))
PM_CONTROL <- list(tol = .Machine$double.eps^0.75, threshold = 1e-12, maxiter = 10000)

ref_pairwise <- function(cfg) {
  yi <- num(cfg$yi); sei <- num(cfg$sei); vi <- sei^2; k <- length(yi)
  if (k < 2) return(list(id = cfg$id, kind = 'refuse', k = k))
  fe <- rma(yi, vi, method = 'FE')
  Q <- fe$QE; df <- k - 1; phi <- Q / df; seFE <- fe$se; se <- seFE * sqrt(phi); tq <- qt(0.975, df)
  mu <- as.numeric(fe$beta)
  # in-R cross-check (not counted): lm with weights 1/vi gives the same estimate and SE (UWLS definition).
  if (Q > 0) {
    lmf <- summary(lm(yi ~ 1, weights = 1 / vi))
    stopifnot(abs(lmf$coefficients[1, 1] - mu) <= 1e-10 * max(1, abs(mu)),
              abs(lmf$coefficients[1, 2] - se) <= 1e-10 * max(1, se))
  }
  pm <- tryCatch(rma(yi, vi, method = 'PM', control = PM_CONTROL), error = function(e) NULL)
  if (is.null(pm)) pm <- rma(yi, vi, method = 'PM', control = c(PM_CONTROL, list(tau2.max = 1e8)))
  list(id = cfg$id, kind = 'fit', k = k, df = df,
       uwls = list(mu = mu, se = se, seFE = seFE, phi = phi, Q = Q, k = k, df = df,
                   ciLo = mu - tq * se, ciHi = mu + tq * se, tCrit = tq),
       fe = list(mu = mu, se = seFE, ciLo = fe$ci.lb, ciHi = fe$ci.ub),
       pm = list(tau2 = pm$tau2, mu = as.numeric(pm$beta), se = pm$se, ciLo = pm$ci.lb, ciHi = pm$ci.ub, I2 = pm$I2))
}

design <- function(rows, trts) {
  p <- length(trts) - 1; X <- matrix(0, length(rows), p)
  for (i in seq_along(rows)) { a <- match(rows[[i]]$trtA, trts); b <- match(rows[[i]]$trtB, trts)
    if (a > 1) X[i, a - 1] <- -1; if (b > 1) X[i, b - 1] <- 1 }
  X
}

ref_nma <- function(cfg) {
  rows <- cfg$rows; trts <- unlist(cfg$treatments_page)   # page order: reference first
  if (!identical(cfg$kind, 'fit')) return(list(id = cfg$id, kind = cfg$kind))
  ref <- trts[1]
  d <- data.frame(treat1 = vapply(rows, function(r) r$trtB, ''), treat2 = vapply(rows, function(r) r$trtA, ''),
                  TE = vapply(rows, function(r) as.numeric(r$yi), 0), seTE = vapply(rows, function(r) as.numeric(r$sei), 0),
                  studlab = vapply(rows, function(r) r$study, ''), stringsAsFactors = FALSE)
  nm <- suppressWarnings(netmeta(TE, seTE, treat1, treat2, studlab, data = d, common = TRUE, random = FALSE,
                                 reference.group = ref, sm = 'MD'))
  n <- nrow(d); p <- length(trts) - 1; Q <- nm$Q; df <- nm$df.Q
  stopifnot(df == n - p)
  phi <- if (df > 0) Q / df else 1
  tq <- if (df > 0) qt(0.975, df) else qnorm(0.975)
  eff <- list()
  for (t in trts[-1]) {
    est <- nm$TE.common[t, ref]; seFE <- nm$seTE.common[t, ref]; se <- seFE * sqrt(phi)
    lo <- if (df > 0) est - tq * se else nm$lower.common[t, ref]
    hi <- if (df > 0) est + tq * se else nm$upper.common[t, ref]
    eff[[t]] <- list(estimate = est, seFE = seFE, se = se, ciLo = lo, ciHi = hi)
  }
  # --- independent R re-computation of the additive comparison and AIC (engine formulas) ---
  X <- design(rows, trts); y <- d$TE; v <- d$seTE^2
  Qat <- function(t2) { f <- lm.wfit(X, y, 1 / (v + t2)); sum(f$weights * f$residuals^2) }
  dfpm <- max(1, n - p)
  tau2 <- if (Qat(0) <= dfpm) 0 else { hi <- max(0.01, Qat(0) / dfpm); while (Qat(hi) > dfpm) hi <- hi * 2
    uniroot(function(t) Qat(t) - dfpm, c(0, hi), tol = 1e-14, maxiter = 10000)$root }
  fre <- lm.wfit(X, y, 1 / (v + tau2)); ffe <- lm.wfit(X, y, 1 / v)
  stopifnot(abs(sum(ffe$weights * ffe$residuals^2) - Q) <= 1e-9 * max(1, Q))
  phiML <- Q / n
  llAdd <- sum(dnorm(y, y - fre$residuals, sqrt(v + tau2), log = TRUE))
  llMult <- sum(dnorm(y, y - ffe$residuals, sqrt(phiML * v), log = TRUE))
  aicAdd <- -2 * llAdd + 2 * (p + 1); aicMult <- -2 * llMult + 2 * (p + 1); dA <- aicAdd - aicMult
  pref <- if (dA >= 2) 'multiplicative' else if (dA <= -2) 'additive' else 'comparable'
  # PREREG addendum A2: df = 0 -> no dispersion parameter is estimable; no logLik/AIC, verdict 'not-estimable'.
  if (df == 0) { llAdd <- llMult <- aicAdd <- aicMult <- dA <- NA_real_; pref <- 'not-estimable' }
  list(id = cfg$id, kind = 'fit', n = n, p = p, Q = Q, df = df, phi = phi, tCrit = tq,
       I2 = if (df > 0) max(0, (Q - df) / Q) else 0, effects = eff,
       recompute = list(tau2 = tau2, logLikAdd = llAdd, logLikMult = llMult, aicAdd = aicAdd, aicMult = aicMult, aicDiff = dA,
                        prefer = pref))
}

# sign convention check: one contrast trtA=A, trtB=B, effect 0.5 must give B vs A = +0.5
chk <- netmeta(0.5, 0.2, 'B', 'A', 's', common = TRUE, random = FALSE, reference.group = 'A', sm = 'MD')
stopifnot(abs(chk$TE.common['B', 'A'] - 0.5) < 1e-14)

res <- list(pairwise = lapply(corpus$pairwise, ref_pairwise), nma = lapply(corpus$nma, ref_nma))
names(res$pairwise) <- vapply(corpus$pairwise, function(c) c$id, ''); names(res$nma) <- vapply(corpus$nma, function(c) c$id, '')
local({ con <- file(file.path(OUT, 'reference.json'), 'wb'); on.exit(close(con))
  writeLines(toJSON(res, digits = I(17), auto_unbox = TRUE, null = 'null', na = 'null'), con, useBytes = TRUE) })
cat(sprintf('REFERENCE: pairwise configs=%d (fits=%d) nma configs=%d (fits=%d)\n', length(res$pairwise),
            sum(vapply(res$pairwise, function(r) r$kind == 'fit', TRUE)), length(res$nma), sum(vapply(res$nma, function(r) r$kind == 'fit', TRUE))))
