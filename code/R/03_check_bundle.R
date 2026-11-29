# 03_check_bundle.R  Parity check: the objects rebuilt in R against the bundle of the old database engine
# Reads:  list A from make_tables() (R/02_tables.R) and the reference bundle analysis/tb_jkn_aggregates.rds (4 June 2026, built by
#         the old engine on the billed amount FKL47; the cost patch of the engine, patch_cost_fkl48.R, was never applied to it)
# Makes:  a table with one row per bundle object: SAME (values and row order), ORDER (same values, other row order: the
#         visit tables have no order of their own in SQL) or DIFF (with the largest absolute difference), and a note.
# Run on its own (about 25 minutes), from the analysis/ folder:
#           source("R/00_extract.R"); source("R/01_clean.R"); source("R/02_tables.R"); source("R/03_check_bundle.R")
#           raw <- extract_raw()
#           parity_run(raw)        # FKL47 and the old settings: every object must equal the bundle, or the difference is listed
#           report_run(raw)        # FKL48 and the corrections: the objects the report draws from
# The parity run uses cost_field = "FKL47" (the amount the old bundle summed) and the settings of the old engine (D8, D9, D10
# in R/01_clean.R switched back); the report itself uses FKL48 and the corrected settings.

check_against_bundle <- function(A, ref_file = "tb_jkn_aggregates.rds") {
  ref <- readRDS(ref_file)
  num <- function(c) if (inherits(c, "integer64")) as.numeric(bit64::as.double.integer64(c)) else c
  norm <- function(x) {
    if (is.data.frame(x)) {
      x <- as.data.frame(x); rownames(x) <- NULL
      x[] <- lapply(x, function(c) { c <- num(c); if (is.factor(c)) as.character(c) else if (is.integer(c)) as.numeric(c) else c })
    } else if (inherits(x, "integer64")) x <- as.numeric(bit64::as.double.integer64(x))
    else if (is.list(x)) x <- lapply(x, norm)
    else if (is.integer(x)) x <- as.numeric(x)
    x
  }
  sorted <- function(x) { if (!is.data.frame(x) || !nrow(x)) return(x); x <- x[do.call(order, unname(as.list(x))), , drop = FALSE]; rownames(x) <- NULL; x }
  maxdiff <- function(a, b) {
    if (!is.data.frame(a) || !is.data.frame(b) || !identical(dim(a), dim(b))) return(NA_real_)
    d <- vapply(names(b), function(k) if (is.numeric(a[[k]]) && is.numeric(b[[k]])) max(abs(a[[k]] - b[[k]]), na.rm = TRUE) else NA_real_, 0)
    if (all(is.na(d))) NA_real_ else max(d, na.rm = TRUE)
  }
  one <- function(k) {
    a <- norm(A[[k]]); b <- norm(ref[[k]])
    if (is.null(a)) return(c("MISSING", ""))
    if (isTRUE(all.equal(a, b, check.attributes = FALSE, tolerance = 1e-9))) return(c("SAME", ""))
    if (isTRUE(all.equal(sorted(a), sorted(b), check.attributes = FALSE, tolerance = 1e-9))) return(c("ORDER", ""))
    d <- maxdiff(sorted(a), sorted(b))
    c("DIFF", if (is.na(d)) "" else paste("max abs difference", format(d)))
  }
  keys <- setdiff(names(ref), "meta")
  r <- t(vapply(keys, one, character(2)))
  out <- data.frame(object = keys, status = r[, 1], note = r[, 2], stringsAsFactors = FALSE)
  rownames(out) <- NULL
  print(table(out$status)); if (any(out$status != "SAME")) print(out[out$status != "SAME", ])
  invisible(out)
}

# Parity run: the settings of the old engine, cost FKL47.
parity_run <- function(raw) {
  assign("MEAN_TRUNCATED", TRUE, envir = globalenv()); assign("SPECIAL_COUNTS_NONE", TRUE, envir = globalenv())
  assign("COMORB_DENOM", "cohort", envir = globalenv())
  A <- make_tables(clean_all(raw, cost_field = "FKL47"))
  list(A = A, check = check_against_bundle(A))
}

# Report run: verified amount FKL48 and the corrected settings.
report_run <- function(raw) {
  assign("MEAN_TRUNCATED", FALSE, envir = globalenv()); assign("SPECIAL_COUNTS_NONE", FALSE, envir = globalenv())
  assign("COMORB_DENOM", "scanned", envir = globalenv())
  A <- make_tables(clean_all(raw, cost_field = "FKL48"))
  list(A = A, check = check_against_bundle(A))
}
