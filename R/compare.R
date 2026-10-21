# Comparison gate for paper 29 (PREREG.md sections 5-6). Compares one app capture pair (pairwise + network) with the
# R reference, per pre-registered configuration; prints per-quantity counts and "N/N checks pass".
#   compare_capture(corpus, reference, cap_ma, cap_nma, label, plant = '') -> list(total, passed, table, failures)
# plant: '' | 'value' (P1: one captured app value x (1 + 1e-8)) | 'drop' (P2: one configuration removed from the capture).
TOL_CLOSED <- 1e-9; TOL_ITER <- 1e-6
wlf <- function(text, path) { con <- file(path, 'wb'); on.exit(close(con)); writeLines(text, con, useBytes = TRUE) }  # LF on every OS
wcsv <- function(df, path) wlf(capture.output(write.csv(df, row.names = FALSE)), path)
U <- list(phi = 'φ', tau = 'τ', sq = '²', dash = '—', ge = '≥', arrow = '→', Delta = 'Δ', nbsp = ' ')
NUMRE <- '-?(NaN|Infinity|[0-9]+(\\.[0-9]+)?(e[+-]?[0-9]+)?)'

jsfix <- function(x, d) {           # Number.prototype.toFixed for the values that occur here
  if (is.null(x) || length(x) == 0 || is.na(x)) return('NaN')
  if (is.infinite(x)) return(if (x > 0) 'Infinity' else '-Infinity')
  s <- sprintf(paste0('%.', d, 'f'), x)
  if (x == 0) s <- sub('^-', '', s)
  s
}
boundary <- function(x, d) { if (!is.finite(x)) return(FALSE); y <- abs(x) * 10^d; abs(y - floor(y) - 0.5) < 1e-6 }
template <- function(s) gsub(NUMRE, '#', s, perl = TRUE)
tokens <- function(s) regmatches(s, gregexpr(NUMRE, s, perl = TRUE))[[1]]
nz <- function(x) if (is.null(x)) NA_real_ else if (is.character(x)) switch(x, 'NaN' = NaN, 'Inf' = Inf, '-Inf' = -Inf, as.numeric(x)) else as.numeric(x)

compare_capture <- function(corpus, reference, cap_ma, cap_nma, label, plant = '') {
  rows <- list(); fails <- character(0)
  add <- function(q, ok, diff = NA_real_, tol = NA_real_, what = '') {
    rows[[length(rows) + 1]] <<- data.frame(quantity = q, ok = isTRUE(ok), diff = diff, tol = tol, stringsAsFactors = FALSE)
    if (!isTRUE(ok)) fails <<- c(fails, paste0(q, ' :: ', what))
  }
  num_check <- function(q, app, r, tol, what) {
    a <- nz(app); b <- nz(r)
    if (!is.finite(a) || !is.finite(b)) { add(q, identical(is.nan(a), is.nan(b)) && (is.nan(a) || identical(a, b)), NA, tol, what); return() }
    d <- abs(a - b) / max(1, abs(b)); add(q, d <= tol, d, tol, paste0(what, sprintf(' app=%.17g R=%.17g rel=%.3g', a, b, d)))
  }
  disp_check <- function(q, text, tmpl, vals, what) {   # vals: list of list(x, d) or a literal string
    toks <- character(0); skip <- FALSE
    for (v in vals) if (is.character(v)) toks <- c(toks, v) else { if (boundary(v[[1]], v[[2]])) skip <- TRUE; toks <- c(toks, jsfix(v[[1]], v[[2]])) }
    if (skip) { add(paste0(q, ' [boundary-skipped]'), TRUE, NA, NA, what); return() }
    ok <- identical(template(text), tmpl) && identical(tokens(text), toks)
    add(q, ok, NA, 0, paste0(what, ' page="', text, '" expected tokens=', paste(toks, collapse = '|'), ' template="', tmpl, '"'))
  }
  # ---- planted defects (P1, P2) operate on the capture, never on the reference ----
  # 'value' perturbs UWLS Q (|R| >= 1, so 1e-8 relative exceeds the 1e-9 x max(1, |R|) tolerance); 'value-small' perturbs the
  # UWLS SE (0.042 for the first input): 1e-8 relative is 4.2e-10 absolute, below tolerance, so it is EXPECTED not to fail.
  if (plant %in% c('value', 'value-small')) { id <- names(cap_ma$configs)[1]; cl <- cap_ma$configs[[id]]$calls
    j <- which(vapply(cl, function(z) z$fn == 'uwls', TRUE))[1]; q <- if (plant == 'value') 'Q' else 'se'
    cap_ma$configs[[id]]$calls[[j]]$ret[[q]] <- cap_ma$configs[[id]]$calls[[j]]$ret[[q]] * (1 + 1e-8) }
  if (plant == 'drop') cap_nma$configs[[names(cap_nma$configs)[length(cap_nma$configs)]]] <- NULL

  # ---- coverage: every pre-registered configuration present exactly once on both sides ----
  ids_ma <- vapply(corpus$pairwise, function(c) c$id, ''); ids_nma <- vapply(corpus$nma, function(c) c$id, '')
  for (side in list(list('pairwise', ids_ma, names(cap_ma$configs)), list('network', ids_nma, names(cap_nma$configs)))) {
    add(paste0('coverage: ', side[[1]], ' app capture'), setequal(side[[2]], side[[3]]) && length(side[[2]]) == length(side[[3]]), NA, 0,
        paste0('missing ', paste(head(setdiff(side[[2]], side[[3]]), 3), collapse = ','), ' extra ', paste(head(setdiff(side[[3]], side[[2]]), 3), collapse = ',')))
  }
  add('coverage: reference', setequal(ids_ma, names(reference$pairwise)) && setequal(ids_nma, names(reference$nma)), NA, 0, 'reference ids')

  # ---- pairwise ----
  for (cfg in corpus$pairwise) {
    cap <- cap_ma$configs[[cfg$id]]; if (is.null(cap)) next
    R <- reference$pairwise[[if (is.null(cfg$ref_id)) cfg$id else cfg$ref_id]]
    ex <- identical(cfg$scale, 'exp'); tx <- function(v) if (ex) exp(nz(v)) else nz(v)
    calls <- cap$calls; fn <- vapply(calls, function(z) z$fn, '')
    if (identical(R$kind, 'refuse')) {
      msg <- paste0('Enter ', U$ge, '2 studies', if (length(cfg$errs)) paste0(' (check ', paste0('line ', unlist(cfg$errs), collapse = ', '), ')') else '', '.')
      add('pairwise refusal (no engine call, message)', length(calls) == 0 && identical(cap$out_text, msg), NA, 0, paste0(cfg$id, ' got "', cap$out_text, '" calls=', length(calls)))
      next
    }
    u <- calls[[which(fn == 'uwls')[1]]]
    fe <- calls[[which(vapply(calls, function(z) z$fn == 'pool' && identical(z$args[[3]]$method, 'FE'), TRUE))[1]]]
    pm <- calls[[which(vapply(calls, function(z) z$fn == 'pool' && identical(z$args[[3]]$method, 'PM'), TRUE))[1]]]
    yi <- as.numeric(unlist(cfg$yi)); vi <- as.numeric(unlist(cfg$sei))^2
    add('pairwise accepted rows (exact)', identical(as.numeric(unlist(u$args[[1]])), yi) && identical(as.numeric(unlist(u$args[[2]])), vi), NA, 0, cfg$id)
    if (!ex) {
      for (q in c('mu', 'se', 'seFE', 'phi', 'Q', 'ciLo', 'ciHi', 'tCrit')) num_check(paste0('UWLS ', q), u$ret[[q]], R$uwls[[q]], TOL_CLOSED, cfg$id)
      for (q in c('k', 'df')) add(paste0('UWLS ', q, ' (exact)'), identical(as.integer(u$ret[[q]]), as.integer(R$uwls[[q]])), NA, 0, cfg$id)
      for (q in c('mu', 'se', 'ciLo', 'ciHi')) num_check(paste0('FE ', q), fe$ret[[q]], R$fe[[q]], TOL_CLOSED, cfg$id)
      for (q in c('tau2', 'mu', 'se', 'ciLo', 'ciHi')) num_check(paste0('PM ', q), pm$ret[[q]], R$pm[[q]], TOL_ITER, cfg$id)
      num_check('PM I2 (0-1 scale)', nz(pm$ret$I2) / 100, nz(R$pm$I2) / 100, TOL_ITER, cfg$id)
    }
    o <- cap$out_rows; sc <- if (ex) ' [exp]' else ''
    tri <- function(m, lo, hi) list(list(tx(m), 3), list(tx(lo), 3), list(tx(hi), 3))
    disp_check(paste0('display FE estimate', sc), o[[1]][[2]], '# (#, #)', tri(R$fe$mu, R$fe$ciLo, R$fe$ciHi), cfg$id)
    disp_check(paste0('display FE SE', sc), o[[1]][[3]], '#', list(list(R$fe$se, 4)), cfg$id)
    disp_check(paste0('display PM estimate', sc), o[[2]][[2]], '# (#, #)', tri(R$pm$mu, R$pm$ciLo, R$pm$ciHi), cfg$id)
    disp_check(paste0('display PM SE', sc), o[[2]][[3]], '#', list(list(R$pm$se, 4)), cfg$id)
    disp_check(paste0('display PM heterogeneity', sc), o[[2]][[4]], paste0(U$tau, U$sq, ' = #, I', U$sq, ' = #%'), list(list(R$pm$tau2, 4), list(R$pm$I2, 0)), cfg$id)
    disp_check(paste0('display UWLS estimate', sc), o[[3]][[2]], '# (#, #)', tri(R$uwls$mu, R$uwls$ciLo, R$uwls$ciHi), cfg$id)
    disp_check(paste0('display UWLS SE', sc), o[[3]][[3]], '#', list(list(R$uwls$se, 4)), cfg$id)
    disp_check(paste0('display UWLS phi', sc), o[[3]][[4]], paste0(U$phi, ' = # (Q/#)'), list(list(R$uwls$phi, 3), as.character(R$uwls$df)), cfg$id)
    add(paste0('display row labels', sc), identical(vapply(o, function(r) r[[1]], ''), c('Fixed-effect (IV)', 'Random-effects (PM, additive)', 'Multiplicative (UWLS)')) &&
          identical(o[[1]][[4]], U$dash), NA, 0, cfg$id)
    phi <- nz(R$uwls$phi)
    if (abs(phi - 1) < 1e-9) add(paste0('display interpretation [boundary-skipped]', sc), TRUE) else {
      head <- 'Multiplicative (UWLS) is highlighted as the primary estimate. '
      tm <- if (phi >= 1) paste0(head, U$phi, ' = # > #: the data are over-dispersed relative to a common effect (heterogeneity and/or small-study effects), so UWLS widens the CI beyond fixed-effect.')
            else paste0(head, U$phi, ' = # < #: less variation than a common-effect model expects; UWLS narrows the CI (some implementations floor ', U$phi, ' at # ', U$dash, ' here it follows lm exactly, unfloored).')
      disp_check(paste0('display interpretation', sc), cap$interp, tm, c(list(list(phi, 2)), as.list(rep('1', if (phi >= 1) 1 else 2))), cfg$id)
    }
  }

  # ---- network ----
  for (cfg in corpus$nma) {
    cap <- cap_nma$configs[[cfg$id]]; if (is.null(cap)) next
    R <- reference$nma[[cfg$id]]; calls <- cap$calls
    if (!identical(cfg$kind, 'fit')) {
      exp_msg <- switch(cfg$kind,
        refuse_multiarm = paste0('Not fitted: multi-arm study ', cfg$multi_msg, '. This engine treats contrasts as independent and cannot model a multi-arm trial; enter one chosen contrast per study or use a multi-arm NMA engine.'),
        refuse_disconnected = 'Could not fit: singular network design (is the network connected?)',
        refuse_underidentified = paste0('Could not fit: under-identified: ', cfg$n, ' contrasts for ', cfg$p, ' basic parameters'))
      okcall <- if (cfg$kind == 'refuse_multiarm') length(calls) == 0 else (length(calls) == 1 && identical(calls[[1]]$ret$ok, FALSE))
      add(paste0('network refusal: ', sub('refuse_', '', cfg$kind)), okcall && identical(cap$out_text, exp_msg), NA, 0,
          paste0(cfg$id, ' got "', substr(cap$out_text, 1, 120), '" calls=', length(calls)))
      add(paste0('network refusal: ', sub('refuse_', '', cfg$kind), ' (stats/verdict cleared)'), identical(cap$stats, '') && identical(cap$verdict, ''), NA, 0, cfg$id)
      next
    }
    f <- calls[[length(calls)]]; ret <- f$ret
    exp_rows <- lapply(cfg$rows, function(r) list(trtA = r$trtA, trtB = r$trtB, yi = as.numeric(r$yi), sei = as.numeric(r$sei)))
    got_rows <- lapply(f$args[[1]], function(r) list(trtA = r$trtA, trtB = r$trtB, yi = as.numeric(r$yi), sei = as.numeric(r$sei)))
    add('network accepted contrasts (exact)', identical(got_rows, exp_rows) && identical(unlist(f$args[[2]]), unlist(cfg$treatments_page)), NA, 0, cfg$id)
    add('network reference selector (exact)', identical(unlist(cap$reference_options), unlist(cfg$treatments_input)) && identical(cap$reference_value, cfg$reference), NA, 0, cfg$id)
    add('network fit ok', identical(ret$ok, TRUE), NA, 0, cfg$id)
    if (!identical(ret$ok, TRUE)) next
    trts <- unlist(cfg$treatments_page)
    for (t in trts[-1]) for (q in c('estimate', 'seFE', 'se', 'ciLo', 'ciHi')) num_check(paste0('NMA ', q), ret$effects[[t]][[q]], R$effects[[t]][[q]], TOL_CLOSED, paste(cfg$id, t))
    for (q in c('Q', 'phi', 'tCrit', 'I2')) num_check(paste0('NMA ', q), ret[[q]], R[[q]], TOL_CLOSED, cfg$id)
    for (q in c('df', 'n', 'p')) add(paste0('NMA ', q, ' (exact)'), identical(as.integer(ret[[q]]), as.integer(R[[q]])), NA, 0, cfg$id)
    rc <- R$recompute
    num_check('NMA additive PM tau2 [R re-computation]', ret$additive$tau2, rc$tau2, TOL_ITER, cfg$id)
    num_check('NMA logLik additive [R re-computation]', ret$additive$logLik, rc$logLikAdd, TOL_ITER, cfg$id)
    num_check('NMA logLik multiplicative [R re-computation]', ret$multiplicative$logLik, rc$logLikMult, TOL_ITER, cfg$id)
    num_check('NMA AIC additive [R re-computation]', ret$additive$aic, rc$aicAdd, TOL_ITER, cfg$id)
    num_check('NMA AIC multiplicative [R re-computation]', ret$multiplicative$aic, rc$aicMult, TOL_ITER, cfg$id)
    dA <- nz(rc$aicDiff)
    if (is.finite(dA) && min(abs(dA - 2), abs(dA + 2)) < 1e-6) add('NMA AIC verdict [boundary-skipped]', TRUE)
    else add('NMA AIC verdict (exact) [R re-computation]', identical(ret$prefer, rc$prefer), NA, 0, cfg$id)
    # display
    ex <- identical(cfg$scale, 'exp'); tx <- function(v) if (ex) exp(nz(v)) else nz(v); o <- cap$out_rows
    add('display NMA treatment column (exact)', identical(vapply(o, function(r) r[[1]], ''), c(paste0(trts[1], ' (reference)'), trts[-1])) &&
          identical(unlist(o[[1]][2:4]), rep(U$dash, 3)), NA, 0, cfg$id)
    for (i in seq_along(trts)[-1]) { e <- R$effects[[trts[i]]]
      disp_check('display NMA effect (CI)', o[[i]][[2]], '# (#, #)', list(list(tx(e$estimate), 3), list(tx(e$ciLo), 3), list(tx(e$ciHi), 3)), paste(cfg$id, trts[i]))
      disp_check('display NMA SE (mult., fixed)', paste(o[[i]][[3]], o[[i]][[4]]), '# #', list(list(e$se, 4), list(e$seFE, 4)), paste(cfg$id, trts[i])) }
    disp_check('display NMA statistics line', cap$stats, paste0('Q = # on # df', U$phi, ' = #I', U$sq, ' = #%contrasts n = #, basic params p = #'),
               list(list(R$Q, 3), as.character(R$df), list(R$phi, 3), list(100 * nz(R$I2), 0), as.character(R$n), as.character(R$p)), cfg$id)
    if (identical(rc$prefer, 'not-estimable')) {
      add('display NMA verdict (df = 0, exact)', identical(cap$verdict, paste0(U$phi, ' not estimable (df = 0: as many basic parameters as contrasts, so no residual heterogeneity information). The table shows fixed-effect SEs with normal-quantile 95% CIs; no additive-vs-multiplicative AIC comparison is made.')),
          NA, 0, paste0(cfg$id, ' page="', cap$verdict, '"'))
    } else if (!(is.finite(dA) && min(abs(dA - 2), abs(dA + 2)) < 1e-6) && abs(nz(R$phi) - 1) >= 1e-9) {
      pre <- switch(rc$prefer,
        multiplicative = list(paste0('Multiplicative preferred (', U$Delta, 'AIC = # ', U$ge, ' # in its favour).'), list(list(dA, 2), '2')),
        additive = list(paste0('Additive random-effects preferred (', U$Delta, 'AIC = # ', U$ge, ' # in its favour; ', U$tau, U$sq, ' = #).'), list(list(-dA, 2), '2', list(rc$tau2, 4))),
        comparable = list(paste0('Comparable (|', U$Delta, 'AIC| = # < #): report both. ', U$tau, U$sq, ' = #.'), list(list(abs(dA), 2), '2', list(rc$tau2, 4))))
      post <- if (nz(R$phi) >= 1) paste0(U$phi, ' ', U$ge, ' # ', U$arrow, ' over-dispersed (CIs widened vs fixed-effect).') else paste0(U$phi, ' < # ', U$arrow, ' under-dispersed (CIs narrowed; ', U$phi, ' is unfloored, following lm/UWLS).')
      disp_check('display NMA verdict', cap$verdict, paste0(pre[[1]], ' ', U$nbsp, 'AICmult = #, AICadd = #. ', post),
                 c(pre[[2]], list(list(rc$aicMult, 2), list(rc$aicAdd, 2), '1')), cfg$id)
    } else add('display NMA verdict [boundary-skipped]', TRUE)
    add('display NMA forest drawn', isTRUE(cap$forest_len > 0), NA, 0, cfg$id)
  }
  tab <- do.call(rbind, rows)
  tab$quantity <- sub(' \\[exp\\]$', ' [exp]', tab$quantity)
  agg <- do.call(rbind, lapply(split(tab, factor(tab$quantity, levels = unique(tab$quantity))), function(d)
    data.frame(quantity = d$quantity[1], checks = nrow(d), passed = sum(d$ok), max_difference = suppressWarnings(max(c(-Inf, d$diff), na.rm = TRUE)),
               tolerance = d$tol[1], stringsAsFactors = FALSE)))
  agg$max_difference[!is.finite(agg$max_difference)] <- NA
  sk <- grepl('[boundary-skipped]', tab$quantity, fixed = TRUE)   # PREREG 5: boundary cells are skipped, not passed
  list(label = label, total = sum(!sk), passed = sum(tab$ok[!sk]), skipped = sum(sk), table = agg, failures = fails)
}
