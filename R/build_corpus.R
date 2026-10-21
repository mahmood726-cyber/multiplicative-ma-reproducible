# Builds data/corpus.json + data/ledger.csv by complete enumeration (PREREG.md section 3). Input preparation only: no fits.
suppressPackageStartupMessages({ library(netmeta); library(jsonlite) })
if (!exists('OUT')) OUT <- Sys.getenv('P29_OUT', 'data')
wlf <- function(text, path) { con <- file(path, 'wb'); on.exit(close(con)); writeLines(text, con, useBytes = TRUE) }  # LF on every OS
g17 <- function(x) { s <- sprintf('%.17g', x); stopifnot(identical(as.numeric(s), x)); s }
ledger <- list(); L <- function(...) ledger[[length(ledger) + 1]] <<- data.frame(..., stringsAsFactors = FALSE)

# ---------------- pairwise ----------------
pw <- list()
mk_pw <- function(id, text, yi, sei, errs = integer(0), scale = 'linear', ref_id = NULL, source = '')
  list(id = id, text = text, yi = I(as.numeric(yi)), sei = I(as.numeric(sei)), errs = I(as.integer(errs)), scale = scale, ref_id = ref_id, source = source)
items <- data(package = 'metadat')$results[, 'Item']
for (nm in items) {
  e <- new.env(); data(list = nm, package = 'metadat', envir = e)
  for (o in ls(e)) {
    x <- get(o, e)
    if (!(is.data.frame(x) && all(c('yi', 'vi') %in% names(x)) && is.numeric(x$yi) && is.numeric(x$vi))) next
    yi <- as.numeric(x$yi); vi <- as.numeric(x$vi); ok <- is.finite(yi) & is.finite(vi) & vi > 0
    yi <- yi[ok]; sei <- sqrt(vi[ok])
    text <- paste(vapply(seq_along(yi), function(i) paste0(g17(yi[i]), ', ', g17(sei[i])), ''), collapse = '\n')
    id <- paste0('metadat::', o)
    L(set = 'pairwise', id = id, rows_supplied = nrow(x), rows_entered = sum(ok), rows_dropped_nonfinite = sum(!ok), note = '')
    pw[[length(pw) + 1]] <- mk_pw(id, text, yi, sei, source = paste0('metadat 1.6-0 ', o))
    if (all(abs(c(yi)) <= 20)) pw[[length(pw) + 1]] <- mk_pw(paste0(id, '::exp'), text, yi, sei, scale = 'exp', ref_id = id, source = 'display under exponentiate')
    else L(set = 'pairwise', id = paste0(id, '::exp'), rows_supplied = NA, rows_entered = NA, rows_dropped_nonfinite = NA, note = 'exp display variant omitted: |yi| > 20')
    if (length(yi) >= 3) {
      t2 <- paste(strsplit(text, '\n')[[1]][1:2], collapse = '\n')
      pw[[length(pw) + 1]] <- mk_pw(paste0(id, '::k2'), t2, yi[1:2], sei[1:2], source = 'first two rows (k = 2, df = 1)')
    }
  }
}
EX <- '0.10, 0.20\n0.30, 0.25\n0.50, 0.18\n0.20, 0.30\n0.90, 0.22\n0.40, 0.28\n1.10, 0.35\n0.05, 0.15'
pw[[length(pw) + 1]] <- mk_pw('probe::page-example', EX, c(.10, .30, .50, .20, .90, .40, 1.10, .05), c(.20, .25, .18, .30, .22, .28, .35, .15), source = 'page built-in example')
pw[[length(pw) + 1]] <- mk_pw('probe::k1', '0.3, 0.2', numeric(0), numeric(0), source = 'k = 1 refusal')
pw[[length(pw) + 1]] <- mk_pw('probe::junk', '0.4oops, 0.2\n0.3, 0.2x\n0.5, 0.3\n0.1, 0.25\n, 0.2\n0.2,', c(.5, .1), c(.3, .25), errs = c(1, 2, 5, 6), source = 'malformed numeric fields')
pw[[length(pw) + 1]] <- mk_pw('probe::junk-refuse', '0.4oops, 0.2\n0.5, 0.3', numeric(0), numeric(0), errs = 1L, source = 'malformed field leaves one row')
pw[[length(pw) + 1]] <- mk_pw('probe::se-zero-negative-missing', '0.1, 0\n0.2, -0.1\n0.15\n0.2, 0.1\n0.3, 0.2\n0.25, 0.15', c(.2, .3, .25), c(.1, .2, .15), errs = 1:3, source = 'SE = 0, negative SE, missing SE')
pw[[length(pw) + 1]] <- mk_pw('probe::comments-tabs-labels', '# header\n\n0.1\t0.2\tA\n0.3, 0.25, B\n  0.5,0.18  \n-1.5e-1, 2E-1, s4', c(.1, .3, .5, -.15), c(.2, .25, .18, .2), source = 'comment/blank lines, tab separator, labels, exponent notation')
pw[[length(pw) + 1]] <- mk_pw('probe::phi-below-1', '0.10, 0.5\n0.12, 0.5\n0.11, 0.4\n0.09, 0.6', c(.10, .12, .11, .09), c(.5, .5, .4, .6), source = 'phi < 1 (unfloored convention)')
pw[[length(pw) + 1]] <- mk_pw('probe::identical-effects', '0.2, 0.1\n0.2, 0.2\n0.2, 0.3', c(.2, .2, .2), c(.1, .2, .3), source = 'Q = 0, phi = 0')
pw[[length(pw) + 1]] <- mk_pw('probe::k2-wide', '-2.5, 0.1\n3.0, 0.4', c(-2.5, 3), c(.1, .4), source = 'k = 2, strongly heterogeneous')

# ---------------- network ----------------
nets <- list()
conv <- function(nm, x) switch(nm,
  Baker2009 = pairwise(treatment, exac, total, studlab = study, data = x, sm = 'OR'),
  Dogliotti2014 = pairwise(treatment, stroke, total, studlab = study, data = x, sm = 'OR'),
  Dong2013 = pairwise(treatment, death, randomized, studlab = id, data = x, sm = 'OR'),
  Franchini2012 = pairwise(list(Treatment1, Treatment2, Treatment3), n = list(n1, n2, n3), mean = list(y1, y2, y3), sd = list(sd1, sd2, sd3), studlab = Study, data = x, sm = 'MD'),
  Gurusamy2011 = pairwise(treatment, death, n, studlab = study, data = x, sm = 'OR'),
  Linde2015 = pairwise(list(treatment1, treatment2, treatment3), event = list(resp1, resp2, resp3), n = list(n1, n2, n3), studlab = id, data = x, sm = 'OR'),
  Linde2016 = data.frame(TE = x$lnOR, seTE = x$selnOR, treat1 = x$treat1, treat2 = x$treat2, studlab = x$id),
  Senn2013 = data.frame(TE = x$TE, seTE = x$seTE, treat1 = x$treat1, treat2 = x$treat2, studlab = x$studlab),
  Stowe2010 = pairwise(list(t1, t2, t3), n = list(n1, n2, n3), mean = list(y1, y2, y3), sd = list(sd1, sd2, sd3), studlab = study, data = x, sm = 'MD'),
  Woods2010 = pairwise(treatment, event = r, n = N, studlab = author, data = x, sm = 'OR'),
  dietaryfat = pairwise(list(treat1, treat2, treat3), event = list(d1, d2, d3), time = list(years1, years2, years3), studlab = ID, data = x, sm = 'IRR'),
  parkinson = pairwise(list(Treatment1, Treatment2, Treatment3), n = list(n1, n2, n3), mean = list(y1, y2, y3), sd = list(sd1, sd2, sd3), studlab = Study, data = x, sm = 'MD'),
  smokingcessation = pairwise(list(treat1, treat2, treat3), event = list(event1, event2, event3), n = list(n1, n2, n3), studlab = seq_len(nrow(x)), data = x, sm = 'OR'),
  stop('no conversion rule for ', nm))
clean <- function(s) trimws(gsub('[,\t]', ';', as.character(s)))
connected <- function(d) { tr <- unique(c(d$a, d$b)); seen <- tr[1]; repeat { nb <- unique(c(d$b[d$a %in% seen], d$a[d$b %in% seen])); new <- setdiff(nb, seen); if (!length(new)) break; seen <- c(seen, new) }; length(seen) == length(tr) }
net_text <- function(d) paste(vapply(seq_len(nrow(d)), function(i) paste(d$a[i], d$b[i], g17(d$y[i]), g17(d$s[i]), d$st[i], sep = ', '), ''), collapse = '\n')
add_net <- function(id, d, kind = 'fit', source = '', extra = list()) {
  tin <- unique(as.vector(rbind(d$a, d$b)))
  rows <- lapply(seq_len(nrow(d)), function(i) list(trtA = d$a[i], trtB = d$b[i], yi = d$y[i], sei = d$s[i], study = d$st[i]))
  txt <- net_text(d)
  if (kind == 'fit') { for (r in tin) nets[[length(nets) + 1]] <<- c(list(id = paste0(id, '::ref=', r), kind = 'fit', text = txt, reference = r, rows = rows,
                                       treatments_input = I(tin), treatments_page = I(c(r, setdiff(tin, r))), source = source), extra) }
  else nets[[length(nets) + 1]] <<- c(list(id = id, kind = kind, text = txt, reference = NULL, rows = rows, treatments_input = I(tin), source = source), extra)
}
for (nm in data(package = 'netmeta')$results[, 'Item']) {
  e <- new.env(); data(list = nm, package = 'netmeta', envir = e); x <- get(nm, e)
  p <- suppressWarnings(conv(nm, x))
  d <- data.frame(a = clean(p$treat2), b = clean(p$treat1), y = as.numeric(p$TE), s = as.numeric(p$seTE), st = clean(p$studlab), stringsAsFactors = FALSE)
  ok <- is.finite(d$y) & is.finite(d$s) & d$s > 0; nbad <- sum(!ok); d <- d[ok, ]
  cnt <- table(d$st); multi <- names(cnt)[cnt > 1]
  L(set = 'network', id = paste0('netmeta::', nm), rows_supplied = nrow(p), rows_entered = nrow(d), rows_dropped_nonfinite = nbad,
    note = sprintf('%d studies, %d multi-arm, %d treatments', length(cnt), length(multi), length(unique(c(d$a, d$b)))))
  if (!length(multi)) { add_net(paste0('netmeta::', nm), d, source = paste0('netmeta 3.7-0 ', nm, ' (all two-arm)')); next }
  mm <- paste(vapply(unique(d$st[d$st %in% multi]), function(s) paste0(s, ' (', cnt[[s]], ' contrasts)'), ''), collapse = ', ')
  add_net(paste0('netmeta::', nm, '::multi-arm'), d, kind = 'refuse_multiarm', source = 'full network with multi-arm studies', extra = list(multi_msg = mm))
  d2 <- d[!(d$st %in% multi), ]
  if (nrow(d2) >= 1 && length(unique(c(d2$a, d2$b))) >= 2 && connected(d2)) add_net(paste0('netmeta::', nm, '::two-arm'), d2, source = paste0(nm, ': multi-arm studies dropped'))
  else L(set = 'network', id = paste0('netmeta::', nm, '::two-arm'), rows_supplied = nrow(d2), rows_entered = NA, rows_dropped_nonfinite = NA, note = 'two-arm subnetwork not connected or < 2 treatments: not a corpus network')
}
P <- function(txt) { l <- strsplit(txt, '\n')[[1]]; f <- strsplit(l, ', ')
  data.frame(a = vapply(f, `[`, '', 1), b = vapply(f, `[`, '', 2), y = as.numeric(vapply(f, `[`, '', 3)), s = as.numeric(vapply(f, `[`, '', 4)), st = vapply(f, `[`, '', 5), stringsAsFactors = FALSE) }
add_net('probe::page-example', P('A, B, 0.50, 0.20, s1\nA, C, 0.80, 0.25, s2\nB, C, 0.40, 0.30, s3\nA, B, 0.65, 0.28, s4\nA, C, 0.70, 0.22, s5'), source = 'page built-in example (labels added)')
add_net('probe::df0-single', P('A, B, 0.50, 0.20, s1'), source = 'one contrast, df = 0')
add_net('probe::df0-tree', P('A, B, 0.50, 0.20, s1\nA, C, 0.30, 0.25, s2'), source = 'spanning tree, df = 0')
add_net('probe::two-treatments', P('A, B, 0.50, 0.20, s1\nA, B, 0.30, 0.25, s2\nA, B, 0.10, 0.15, s3'), source = 'two treatments (= pairwise UWLS)')
nets[[length(nets) + 1]] <- list(id = 'probe::disconnected', kind = 'refuse_disconnected', text = 'A, B, 0.5, 0.2, s1\nA, B, 0.3, 0.25, s2\nC, D, 0.1, 0.3, s3',
  reference = NULL, rows = list(), treatments_input = I(c('A', 'B', 'C', 'D')), source = 'disconnected, n = p')
nets[[length(nets) + 1]] <- list(id = 'probe::under-identified', kind = 'refuse_underidentified', text = 'A, B, 0.5, 0.2, s1\nC, D, 0.1, 0.3, s2', n = 2, p = 3,
  reference = NULL, rows = list(), treatments_input = I(c('A', 'B', 'C', 'D')), source = 'n < p')
nets[[length(nets) + 1]] <- list(id = 'probe::multi-arm', kind = 'refuse_multiarm', text = 'A, B, 0.5, 0.2, s1\nA, C, 0.8, 0.25, s1\nB, C, 0.3, 0.3, s1\nA, B, 0.6, 0.3, s2',
  multi_msg = 's1 (3 contrasts)', reference = NULL, rows = list(), treatments_input = I(c('A', 'B', 'C')), source = 'constructed three-arm study')
jk <- P('A, B, 0.6, 0.2, s2\nB, C, 0.4, 0.3, s4\nA, C, 0.7, 0.22, s5')
add_net('probe::junk', jk, source = 'malformed numeric fields (lines 1 and 3 must be rejected)')
for (i in which(startsWith(vapply(nets, function(n) n$id, ''), 'probe::junk')))
  nets[[i]]$text <- 'A, B, 0.5oops, 0.2, s1\nA, B, 0.6, 0.2, s2\nA, C, 0.8, 0.25x, s3\nB, C, 0.4, 0.3, s4\nA, C, 0.7, 0.22, s5'

ids <- c(vapply(pw, function(c) c$id, ''), vapply(nets, function(c) c$id, '')); stopifnot(!anyDuplicated(ids))
dir.create(OUT, showWarnings = FALSE, recursive = TRUE)
wlf(toJSON(list(pairwise = pw, nma = nets), digits = I(17), auto_unbox = TRUE, null = 'null'), file.path(OUT, 'corpus.json'))
wlf(capture.output(write.csv(do.call(rbind, ledger), row.names = FALSE)), file.path(OUT, 'ledger.csv'))
cat(sprintf('CORPUS: pairwise configs=%d network configs=%d (fit %d, refusal %d)\n', length(pw), length(nets),
  sum(vapply(nets, function(n) n$kind == 'fit', TRUE)), sum(vapply(nets, function(n) n$kind != 'fit', TRUE))))
