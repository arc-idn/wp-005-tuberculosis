# Step 6. House look of the exhibits: centre palette (INF, teal) by name, chart theme, number format, and the helpers that write the
# numbers behind every exhibit to outputs/tables/ (the ggplot wrapper, addXL and ex_tab).
# Reads R/arc_style.R (through R/04_paper_setup.R) and the objects of R/05_load_objects.R; writes nothing by itself.

## ---- House chart theme and table style from R/arc_style.R, centre palette (INF: teal) by name -----------------------
th   <- function(b=12) theme_arc(b)
NAVY <- arc_palette("INF", "lead"); BLUE <- arc_palette("INF", "tint"); TEAL <- ARC_FIX[["navy"]]
AMBER <- ARC_FIX[["gold"]]; RED <- ARC_FIX[["rust"]]; PURPLE <- ARC_FIX[["purple"]]
GREEN <- ARC_FIX[["green"]]; ORANGE <- ARC_FIX[["orange"]]; GREY <- ARC_FIX[["grey"]]
SEQ_LO <- arc_palette("INF", "seq")[1]; SEQ_HI <- arc_palette("INF", "seq")[6]
ISLAND_COLS <- c("Java"=NAVY,"Sumatra"=BLUE,"Sulawesi"=TEAL,"Kalimantan"=AMBER,
  "Bali-Nusa Tenggara"=PURPLE,"Maluku-Papua"=RED,"Unknown"=GREY)
# the five diagnostic groups, heaviest form first (the order of the printed edition), one colour each
GRP_LEVELS <- c("Nervous system and meningeal TB (A17)", "Miliary and disseminated TB (A19)", "Other extrapulmonary TB (A18)",
                "Pulmonary TB, confirmed (A15)", "Pulmonary TB, clinical or unconfirmed (A16)")
GRP_COLS <- setNames(c(RED, PURPLE, AMBER, NAVY, BLUE), GRP_LEVELS)
LVL_COLS <- c("FKTP (Primary)"=TEAL,"FKRTL Outpatient"=BLUE,"FKRTL Inpatient"=NAVY)

CAP <- "Source: BPJS Kesehatan Sample Data 2015-2024, tuberculosis cohort and regular sample | ICD-10 A15-A19 | FKTP + FKRTL | weighted by PSTV15"
fmt <- function(x) formatC(round(x), format="d", big.mark=",")
yrx <- function() scale_x_continuous(breaks=2015:2024, labels=function(x) paste0("'",substr(x,3,4)))

## ---- Companion tables: every exhibit writes the numbers it shows to outputs/tables/<chunk>.csv --------------------------
XL <- list(); .fign <- list()
addXL <- function(name, df){
  d <- as.data.frame(df); d[] <- lapply(d, function(c) if (is.factor(c)) as.character(c) else c)
  XL[[name]] <<- d
  utils::write.csv(d, file.path(OUT_DIR, "tables", paste0(name, ".csv")), row.names = FALSE)
  invisible(df) }
ggplot <- function(data = NULL, mapping = ggplot2::aes(), ..., environment = parent.frame()) {
  if (is.data.frame(data)) {
    lab <- sub("^fig-", "", knitr::opts_current$get("label")); if (is.null(lab) || !length(lab)) lab <- "fig"
    .fign[[lab]] <<- (.fign[[lab]] %||% 0L) + 1L
    addXL(paste0(lab, "_fig", .fign[[lab]]), data) }
  ggplot2::ggplot(data, mapping, ..., environment = environment) }

## ---- A table of the paper: the data it shows go to outputs/tables/<name>.csv and the workbook; the table is a pipe table -----------
## `data` is written as it stands (before any formatting); `digits` names the columns shown with a fixed number of decimals and a
## thousands separator; `labels` renames columns for the reader; numeric columns are right-aligned, text columns left-aligned.
ex_tab <- function(data, name, labels = NULL, digits = NULL, show = NULL, right = NULL) {
  addXL(name, data)
  d <- as.data.frame(data, check.names = FALSE); d[] <- lapply(d, function(c) if (is.factor(c)) as.character(c) else c)
  if (!is.null(show)) d <- d[, show, drop = FALSE]
  align <- ifelse(vapply(d, is.numeric, logical(1)) | names(d) %in% right, "r", "l")
  for (cn in names(d)) if (is.numeric(d[[cn]]))                   # fixed decimals where named, otherwise as stored (years, counts)
    d[[cn]] <- if (cn %in% names(digits)) ifelse(is.na(d[[cn]]), "-", formatC(d[[cn]], format = "f", digits = digits[[cn]], big.mark = ","))
               else ifelse(is.na(d[[cn]]), "-", as.character(d[[cn]]))
  if (!is.null(labels)) names(d)[match(names(labels), names(d))] <- unlist(labels)
  knitr::kable(d, format = "pipe", align = align, row.names = FALSE)
}
