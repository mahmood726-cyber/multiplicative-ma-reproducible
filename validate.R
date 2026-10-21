# One-command validation (run from the archive root):   Rscript validate.R
# 1. refuses unless R and package versions equal R/versions.R (fail-closed);
# 2. SHA-256 checks the complete inventory (SOURCE_SHA256.json);
# 3. rebuilds the corpus from metadat/netmeta and requires it to equal data/corpus.json and data/ledger.csv byte for byte;
# 4. refits the whole R reference (metafor + netmeta + the R re-computation) and requires it to match results/reference.json (1e-12);
# 5. if node is on PATH, re-runs both page snapshots in the Node harness and requires the captures to equal the archived ones;
# 6. compares the archived captures of the original and the fixed page with the FRESH reference: per-quantity counts must equal
#    expected/paper_values.json and the fixed page must pass every check;
# 7. plants three defects (P1 app value x (1 + 1e-8), P2 one configuration dropped, P3 reference value perturbed) and requires
#    each to make the gate fail.  Any failure exits nonzero.
# Library paths: set R_LIBS_USER (or R_LIBS) to the libraries holding the exact versions; set R_ENVIRON_USER to an empty file
# (NUL on Windows) or run Rscript --no-environ, so a user .Renviron cannot change them. No package is installed; no network is used.
start <- proc.time()[['elapsed']]
source('R/versions.R')
cat('.libPaths():\n'); print(.libPaths()); cat(R.version.string, '\n')
actual <- installed_versions(); print(actual); check_versions(actual); cat('Version check PASS\n')
suppressPackageStartupMessages({ library(jsonlite); library(metafor); library(netmeta) })
source('R/compare.R')
die <- function(...) { cat('VALIDATION FAILED: ', ..., '\n', sep = ''); quit(status = 1) }
rd <- function(f) fromJSON(f, simplifyVector = FALSE)

# 2 inventory
pins <- rd('SOURCE_SHA256.json')
files <- list.files('.', recursive = TRUE, all.files = TRUE, no.. = TRUE)
files <- files[!grepl('^(\\.git|\\.validate-work)/', files) & !grepl('(^|/)__pycache__/', files) & files != 'SOURCE_SHA256.json']
inventory_bad <- function(pins, files, hashes) {
  if (!setequal(files, names(pins)) || length(files) != length(pins)) return(paste('inventory mismatch: missing', paste(head(setdiff(names(pins), files), 3), collapse = ','),
                                                                               'extra', paste(head(setdiff(files, names(pins)), 3), collapse = ',')))
  bad <- names(pins)[unname(hashes[names(pins)]) != unlist(pins, use.names = FALSE)]
  if (length(bad)) paste('SHA-256 mismatch:', paste(head(bad, 5), collapse = ', ')) else ''
}
hashes <- tools::sha256sum(files); names(hashes) <- files
msg <- inventory_bad(pins, files, hashes); if (nzchar(msg)) die(msg)
cat(sprintf('Input SHA-256 checks PASS: %d files\n', length(pins)))

work <- '.validate-work'
if (file.exists(work)) die('existing .validate-work refused (stale-result guard); move it aside first')
dir.create(work)

# 3 corpus
local({ OUT <- work; sys.source('R/build_corpus.R', envir = environment()) })
for (f in c('corpus.json', 'ledger.csv'))
  if (!identical(readBin(file.path(work, f), 'raw', 1e8), readBin(file.path('data', f), 'raw', 1e8))) die('fresh ', f, ' differs from data/', f)
cat('Corpus rebuilt from metadat/netmeta: identical to data/corpus.json and data/ledger.csv\n')

# 4 reference
local({ OUT <- work; CORPUS <- 'data/corpus.json'; sys.source('R/reference.R', envir = environment()) })
fresh <- rd(file.path(work, 'reference.json')); archived <- rd('results/reference.json')
ref_diff <- function(a, b, path = '') {
  if (is.list(a) || is.list(b)) {
    if (!is.list(a) || !is.list(b) || !identical(names(a), names(b)) || length(a) != length(b)) return(paste('structure', path))
    for (i in seq_along(a)) { d <- ref_diff(a[[i]], b[[i]], paste0(path, '/', if (is.null(names(a))) i else names(a)[i])); if (nzchar(d)) return(d) }
    return('')
  }
  if (is.null(a) || is.null(b)) return(if (is.null(a) && is.null(b)) '' else paste('null', path))
  if (is.numeric(a) && is.numeric(b)) return(if (abs(a - b) <= 1e-12 * max(1, abs(b))) '' else sprintf('%s: %.17g vs %.17g', path, a, b))
  if (identical(a, b)) '' else paste('value', path)
}
d <- ref_diff(fresh, archived); if (nzchar(d)) die('fresh reference differs from results/reference.json at ', d)
cat('Fresh R reference matches results/reference.json within 1e-12\n')

# 5 node re-capture
node <- Sys.which('node')
strip_node <- function(x) { x$node <- NULL; x }
if (nzchar(node)) {
  for (v in c('original', 'fixed')) for (pg in c('ma', 'nma')) {
    f <- file.path(work, sprintf('app-%s-%s.json', v, pg))
    st <- system2(node, c('bench/run_app.js', file.path('app', v), paste0('multiplicative-', pg), 'data/corpus.json', f), stdout = FALSE)
    if (!identical(as.integer(st), 0L)) die('node harness failed for ', v, '/', pg)
    if (!identical(strip_node(rd(f)), strip_node(rd(sprintf('results/app-%s-%s.json', v, pg))))) die('re-capture differs from results/app-', v, '-', pg, '.json')
  }
  cat(sprintf('Node re-capture (%s) of both page snapshots: identical to the archived captures\n', system2(node, '--version', stdout = TRUE)))
} else cat('node not on PATH: page re-capture SKIPPED (archived captures compared)\n')

# 6 comparison against the FRESH reference
corpus <- rd('data/corpus.json'); expected <- rd('expected/paper_values.json')
res <- list()
for (v in c('original', 'fixed')) {
  r <- compare_capture(corpus, fresh, rd(sprintf('results/app-%s-ma.json', v)), rd(sprintf('results/app-%s-nma.json', v)), v)
  wcsv(r$table, file.path(work, sprintf('comparison-%s.csv', v)))
  wlf(r$failures, file.path(work, sprintf('failures-%s.txt', v)))
  e <- expected[[v]]
  if (r$passed != e$passed || r$total != e$total || r$skipped != e$skipped) die(sprintf('%s: %d/%d (%d skipped) differs from expected %d/%d (%d)', v, r$passed, r$total, r$skipped, e$passed, e$total, e$skipped))
  arch <- read.csv(sprintf('results/comparison-%s.csv', v), stringsAsFactors = FALSE)
  if (!identical(arch$quantity, r$table$quantity) || !identical(as.integer(arch$checks), as.integer(r$table$checks)) || !identical(as.integer(arch$passed), as.integer(r$table$passed)))
    die('per-quantity counts for ', v, ' differ from results/comparison-', v, '.csv')
  res[[v]] <- r
}
if (res$fixed$passed != res$fixed$total) die('fixed page does not pass every check')
cat(sprintf('Original page (allmeta main 31e48df, expected failures D1-D3): %d/%d checks pass - matches expected/paper_values.json\n', res$original$passed, res$original$total))

# 7 planted defects
fx_ma <- rd('results/app-fixed-ma.json'); fx_nma <- rd('results/app-fixed-nma.json')
p1 <- compare_capture(corpus, fresh, fx_ma, fx_nma, 'P1', plant = 'value')
p2 <- compare_capture(corpus, fresh, fx_ma, fx_nma, 'P2', plant = 'drop')
p1s <- compare_capture(corpus, fresh, fx_ma, fx_nma, 'P1-small', plant = 'value-small')
cat(sprintf('Tolerance floor (informative, expected to pass): UWLS SE 0.0422 x (1 + 1e-8) = 4.2e-10 absolute, below 1e-9 x max(1, |R|): %d/%d\n', p1s$passed, p1s$total))
if (p1s$passed != p1s$total) die('the sub-tolerance perturbation unexpectedly failed')
pert <- fresh; pert$pairwise[[1]]$uwls$se <- pert$pairwise[[1]]$uwls$se * (1 + 1e-8)
p3a <- ref_diff(pert, archived)
tmp <- file.path(work, 'reference-perturbed.json'); wlf(toJSON(pert, digits = I(17), auto_unbox = TRUE, null = 'null', na = 'null'), tmp)
h2 <- hashes; h2['results/reference.json'] <- tools::sha256sum(tmp); p3b <- inventory_bad(pins, files, h2)
plants <- c(P1 = p1$passed < p1$total, P2 = p2$passed < p2$total, P3 = nzchar(p3a) && nzchar(p3b))
cat(sprintf('Planted defects: P1 (one app UWLS Q x (1 + 1e-8)) gate %s: %d/%d; P2 (one network configuration dropped) gate %s: %d/%d; P3 (reference SE x (1 + 1e-8)) %s: %s; %s\n',
            if (plants[['P1']]) 'FAILS' else 'PASSES', p1$passed, p1$total, if (plants[['P2']]) 'FAILS' else 'PASSES', p2$passed, p2$total,
            if (plants[['P3']]) 'REFUSED' else 'NOT DETECTED', p3a, p3b))
if (!all(plants)) die('a planted defect was not detected')
summary <- list(original = list(passed = res$original$passed, total = res$original$total, skipped = res$original$skipped),
                fixed = list(passed = res$fixed$passed, total = res$fixed$total, skipped = res$fixed$skipped),
                plants = list(P1 = sprintf('%d/%d', p1$passed, p1$total), P2 = sprintf('%d/%d', p2$passed, p2$total), P3 = p3a))
wlf(toJSON(summary, auto_unbox = TRUE, pretty = TRUE), file.path(work, 'summary.json'))
cat(sprintf('Runtime: %.1f seconds\n', proc.time()[['elapsed']] - start))
cat(sprintf('%d/%d checks pass (fixed page, allmeta branch f1000/p29-multiplicative-ma at 134966b; %d boundary-skipped display cells not counted)\n',
            res$fixed$passed, res$fixed$total, res$fixed$skipped))
