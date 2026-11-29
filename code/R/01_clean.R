# 01_clean.R  Cleaning: from the raw extract to the visit universe `tbv`, the patient table `pt` and the member tables
# Reads:  the list from extract_raw() (R/00_extract.R)
# Makes:  clean_all(raw) returns a list with
#           fk     all hospital (FKRTL) claims of the cohort file, with the case-definition flags
#           tbv    the TB visit universe (hospital and primary care), one row per visit
#           pt     one row per cohort patient, the backbone of most tables
#           memb   member rows of the cohort file, genm one row per regular-sample member
#           r_fkrtl  the regular-sample hospital claims, kept for the cross-check
#
# This file is the old database engine (tb_jkn_engine.R, archived) rewritten in R, statement by statement. PostgreSQL rules
# that matter for the numbers are kept on purpose (see "Porting traps" in the reproducibility standard): NULL is not
# FALSE (the flags below carry NA through `|`), a missing diagnosis is no diagnosis, text is trimmed and upper-cased the
# way the SQL did it, and the visit table has no order of its own.
#
# DECISIONS THAT SHAPE THE NUMBERS (change them here and every table follows)
#   D1  Case definition, hospital claim (FKRTL): a TB visit when the first three characters (trimmed, upper case) of the
#       admission diagnosis FKL15A or the diagnosis FKL16 are A15 to A19 ("masuk"), or those of the primary diagnoses
#       FKL17A or FKL18 are ("primer"), or the secondary-diagnosis list SDX holds an A15 to A19 code. Active TB only:
#       sequelae (B90) and screening codes (Z20.1, R76.1, Z03) are not counted.
#   D2  Case definition, primary care (FKTP): a visit when the diagnosis FKP15 starts with A15 to A19.
#   D3  Diagnostic group of a visit = the first TB code found in FKL15A, FKL17A, FKL16, FKL18, then SDX (hospital), or in
#       FKP15 (primary care). Groups by severity: A17 (meningitis and nervous system), A19 (miliary), A18 (other
#       extrapulmonary), A15 (pulmonary, confirmed), A16 (pulmonary, not confirmed); a patient's group is the lowest group
#       number among the visits.
#   D4  Period: claims with service year 2015 to 2024 (`year` for hospital claims, the year of `date_kap` for primary care).
#   D5  Weights: PSTV15 of the claim row; the patient weight is the largest PSTV15 on the patient's visits.
#   D6  Member characteristics of the patient (sex, segment, class, province, district, year of death, birth date) are read
#       from the patient's visit rows (largest value; birth date smallest), as the engine did, not from the member file.
#       Province and district codes are BPS codes.
#   D7  Cost: the VERIFIED amount FKL48 of the hospital visits with an amount above zero (PI decision, 7 Nov 2026; the
#       billed amount FKL47 gave the figures of the edition of 4 June 2026 and is kept only for the parity check).
#   D8  Physical and other comorbidity (pillar G): nine conditions looked up in FKL15A and SDX of ALL hospital claims
#       2015-2024 of the cohort patients; the share is over the cohort patients who have at least one hospital claim (the
#       patients scanned), and a patient whose diagnosis fields are all empty has no condition (never "3+").
#   D9  Mean visits per patient (tables `visit_rate`, `equity_*`, `tx_duration_stats`) are the true means. The old engine
#       averaged database counts, which R reads as 64-bit integers, and the mean of those is cut to a whole number (the
#       bundle of 4 June shows 2, 6, 0 where the means are 2.4, 5.7, 0.4). MEAN_TRUNCATED <- TRUE reproduces the bundle.
#   D10 Special-drug claims (FKL44): a claim counts when FKL44 holds a drug code (DD-nn-I/II); the value NONE is "no
#       special drug" and is not counted (the old engine counted every non-empty text, NONE included, which made 447
#       thousand claims out of about 1.7 thousand). SPECIAL_COUNTS_NONE <- TRUE reproduces the bundle.

# data.table is attached first (before dplyr, so dplyr's functions keep their names in the report)
if (!"package:data.table" %in% search()) suppressPackageStartupMessages(library(data.table))

MEAN_TRUNCATED      <- FALSE   # D9
SPECIAL_COUNTS_NONE <- FALSE   # D10
COMORB_DENOM        <- "scanned"   # D8: "scanned" (patients with a hospital claim) or "cohort" (all patients, the old bundle)
mean_cut <- function(x) if (MEAN_TRUNCATED) trunc(mean(x)) else mean(x)

# ---- helpers -------------------------------------------------------------------------------------------------------
# Regular expression that returns NA for a missing text, as SQL `~` returns NULL (R's grepl returns FALSE).
rx <- function(x, p) { r <- grepl(p, x, perl = TRUE); r[is.na(x)] <- NA; r }
# SQL upper(left(trim(x), 3)): spaces trimmed, first three characters, upper case.
f3 <- function(x) toupper(substr(gsub("^ +| +$", "", x), 1, 3))
# SQL fc(): the ICD-3 code when it is A15 to A19, else NA.
fcode <- function(x) { z <- f3(x); z[!rx(z, "^A1[5-9]") %in% TRUE] <- NA_character_; z }
# max / min that return NA (of the same type) when every value is missing, like SQL max()/min().
smax <- function(x) if (all(is.na(x))) x[NA_integer_] else max(x, na.rm = TRUE)
smin <- function(x) if (all(is.na(x))) x[NA_integer_] else min(x, na.rm = TRUE)
# SQL sum(): NA when every value is missing.
ssum <- function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
# Round half away from zero (PostgreSQL round(numeric)); R's round() rounds halves to even.
round_half_up <- function(x, d = 0) sign(x) * floor(abs(x) * 10^d + 0.5) / 10^d

PROV_LU <- tibble::tribble(~prov, ~prov_name, ~island,
 11,"Aceh","Sumatera",12,"Sumatera Utara","Sumatera",13,"Sumatera Barat","Sumatera",14,"Riau","Sumatera",
 15,"Jambi","Sumatera",16,"Sumatera Selatan","Sumatera",17,"Bengkulu","Sumatera",18,"Lampung","Sumatera",
 19,"Kep. Bangka Belitung","Sumatera",21,"Kepulauan Riau","Sumatera",31,"DKI Jakarta","Jawa",
 32,"Jawa Barat","Jawa",33,"Jawa Tengah","Jawa",34,"DI Yogyakarta","Jawa",35,"Jawa Timur","Jawa",36,"Banten","Jawa",
 51,"Bali","Bali-Nusra",52,"Nusa Tenggara Barat","Bali-Nusra",53,"Nusa Tenggara Timur","Bali-Nusra",
 61,"Kalimantan Barat","Kalimantan",62,"Kalimantan Tengah","Kalimantan",63,"Kalimantan Selatan","Kalimantan",
 64,"Kalimantan Timur","Kalimantan",65,"Kalimantan Utara","Kalimantan",71,"Sulawesi Utara","Sulawesi",
 72,"Sulawesi Tengah","Sulawesi",73,"Sulawesi Selatan","Sulawesi",74,"Sulawesi Tenggara","Sulawesi",
 75,"Gorontalo","Sulawesi",76,"Sulawesi Barat","Sulawesi",81,"Maluku","Maluku-Papua",82,"Maluku Utara","Maluku-Papua",
 91,"Papua Barat","Maluku-Papua",94,"Papua","Maluku-Papua",95,"Papua Barat Daya","Maluku-Papua",
 96,"Papua Selatan","Maluku-Papua",97,"Papua Tengah","Maluku-Papua")

RANK_LAB <- c("TB SSP / Meningitis (A17)", "TB Milier / Diseminata (A19)", "TB Ekstraparu lain (A18)",
              "TB Paru terkonfirmasi (A15)", "TB Paru klinis/tak terkonfirmasi (A16)", "Lainnya")
glab <- function(r) ifelse(!is.na(r) & r >= 1 & r <= 6, RANK_LAB[r], "Lainnya")
# The diagnostic group (1 = heaviest) from an ICD-3 code; a missing code or any other code is group 6.
grank_of <- function(code) {
  out <- rep(6L, length(code))
  out[code %in% "A16"] <- 5L; out[code %in% "A15"] <- 4L; out[code %in% "A18"] <- 3L
  out[code %in% "A19"] <- 2L; out[code %in% "A17"] <- 1L
  out
}

# ---- hospital claims of the cohort file: flags of the case definition (D1, D3, D4) ----------------------------------
make_fk <- function(fkrtl) {
  fk <- data.table::copy(fkrtl)
  u_sdx <- toupper(fk$SDX)
  fk[, masuk  := rx(f3(FKL15A), "^A1[5-9]") | rx(f3(FKL16), "^A1[5-9]")]
  fk[, primer := rx(f3(FKL17A), "^A1[5-9]") | rx(f3(FKL18), "^A1[5-9]")]
  fk[, sdx_tb := rx(u_sdx, "(^|[^A-Z])A1[5-9]")]
  fk[, tb := masuk | primer | sdx_tb]                                          # three-valued: TRUE, FALSE or NA
  fk[, tb_strict := masuk | primer]
  # resistance (U8x) and HIV (B20-B24) markers in any diagnosis field
  uu <- function(x) toupper(x)
  fk[, mdr := as.integer(rx(uu(FKL15A), "^U8") | rx(uu(FKL16), "^U8") | rx(uu(FKL17A), "^U8") | rx(uu(FKL18), "^U8") |
                         rx(u_sdx, "(^|[^A-Z])U8"))]
  fk[, hiv := as.integer(rx(uu(FKL15A), "^B2[0-4]") | rx(uu(FKL16), "^B2[0-4]") | rx(uu(FKL17A), "^B2[0-4]") |
                         rx(uu(FKL18), "^B2[0-4]") | rx(u_sdx, "(^|[^A-Z])B2[0-4]"))]
  sdx_m <- regexpr("A1[5-9]", u_sdx, perl = TRUE)
  sdx_code <- ifelse(sdx_m > 0, substr(u_sdx, sdx_m, sdx_m + 2), NA_character_)
  fk[, code := data.table::fcoalesce(fcode(FKL15A), fcode(FKL17A), fcode(FKL16), fcode(FKL18), sdx_code)]   # D3
  fk
}

# ---- the TB visit universe (hospital visits of a TB case + primary-care visits with a TB code) ---------------------
make_tbv <- function(fk, fktp, cost_field = "FKL48") {
  h <- fk[year >= 2015 & year <= 2024 & tb %in% TRUE]                           # D1, D4
  cst <- h[[cost_field]]
  hh <- h[, .(pid = PSTV01, w = PSTV15, sex = as.integer(PSTV05), birth = PSTV03, seg = as.integer(PSTV08),
              kelas = as.integer(PSTV07), prov = as.integer(PSTV09), kab = as.integer(PSTV10), dyear = as.integer(PSTV18),
              yr = as.integer(year), src = "FKRTL", lvl = ifelse(FKL10 %in% 2, "fkrtl_inp", "fkrtl_out"),
              d = FKL03, dis = FKL04, cost = ifelse(!is.na(cst) & cst > 0, cst, NA_real_), fkl14 = as.integer(FKL14),
              own = as.integer(FKL07), htype = as.integer(FKL09), poli = as.integer(FKL11),
              cbg = toupper(gsub("^ +| +$", "", FKL19A)), code = code, tb_strict = tb_strict,
              mdr = mdr, hiv = hiv)]
  fp <- fktp[, .(pid = PSTV01, w = PSTV15, sex = as.integer(PSTV05), birth = PSTV03, seg = as.integer(PSTV08),
                 kelas = as.integer(PSTV07), prov = as.integer(PSTV09), kab = as.integer(PSTV10), dyear = as.integer(PSTV18),
                 yr = as.integer(format(date_kap, "%Y")), src = "FKTP", lvl = "fktp", d = date_kap, dis = date_kap,
                 cost = NA_real_, fkl14 = NA_integer_, own = NA_integer_, htype = NA_integer_, poli = NA_integer_,
                 cbg = NA_character_, code = fcode(FKP15), tb_strict = TRUE, mdr = 0L, hiv = 0L)]
  fp <- fp[yr >= 2015 & yr <= 2024 & !is.na(code)]                              # D2, D4
  tbv <- data.table::rbindlist(list(hh, fp), use.names = TRUE)
  tbv[, grank := grank_of(code)]
  tbv
}

# ---- one row per patient (D5, D6) --------------------------------------------------------------------------------
make_pt <- function(tbv) {
  p <- tbv[, .(w = smax(w), sex = smax(sex), birth = smin(birth), seg = smax(seg), kelas = smax(kelas), prov = smax(prov),
               kab = smax(kab), dyear = smax(dyear), first_yr = min(yr), last_yr = max(yr), first_d = min(d),
               last_d = max(data.table::fcoalesce(dis, d)),
               n_fktp = sum(lvl == "fktp"), n_rjtl = sum(lvl == "fkrtl_out"), n_ritl = sum(lvl == "fkrtl_inp"),
               ever_mdr = smax(mdr), ever_hiv = smax(hiv), total_cost = ssum(cost), primary_rank = min(grank)), by = pid]
  data.table::setorder(p, pid)
  pt <- as.data.frame(p)
  pt <- dplyr::mutate(pt, grp = factor(glab(primary_rank), levels = RANK_LAB),
    age = first_yr - as.integer(format(birth, "%Y")), age = ifelse(age < 0 | age > 110, NA, age),
    age_kat = cut(age, c(-Inf, 17, 39, 59, Inf), labels = c("<18", "18–39", "40–59", "≥60")),
    sex_lab = dplyr::recode(sex, `1` = "Laki-laki", `2` = "Perempuan", .default = "Tidak diketahui"),
    seg_lab = dplyr::recode(seg, `1` = "Bukan Pekerja", `2` = "PBI APBN", `3` = "PBI APBD", `4` = "PBPU (Mandiri)", `5` = "PPU", .default = "Missing"),
    pbi = dplyr::case_when(seg %in% c(2, 3) ~ "PBI (Disubsidi)", seg %in% c(1, 4, 5) ~ "Non-PBI", TRUE ~ "Missing"),
    kelas_lab = dplyr::recode(kelas, `1` = "Kelas I", `2` = "Kelas II", `3` = "Kelas III", .default = "Missing"),
    visits_total = n_fktp + n_rjtl + n_ritl,
    any_inp = n_ritl > 0, any_fktp = n_fktp > 0, any_fkrtl = (n_rjtl + n_ritl) > 0,
    span_days = as.numeric(last_d - first_d))
  pt$island <- dplyr::coalesce(PROV_LU$island[match(pt$prov, PROV_LU$prov)], "Tidak diketahui")
  pt
}

# ---- member tables ---------------------------------------------------------------------------------------------
# One row per member, the latest member row (regular sample: latest `member_year`).
latest_member <- function(m, order_vec = NULL) {
  yo  <- if (is.null(order_vec)) m$year else match(m$member_year, order_vec)
  ord <- order(m$PSTV01, -yo, method = "radix")          # newest row of each member first
  m[ord[!duplicated(m$PSTV01[ord])]]
}

# ---- all cleaning in one call ------------------------------------------------------------------------------------
clean_all <- function(raw, cost_field = "FKL48") {
  m <- raw$tb
  tk <- function(x) message(sprintf("[clean %s] %s", format(Sys.time(), "%H:%M:%S"), x))
  tk("hospital claims and case-definition flags"); fk <- make_fk(m$fkrtl)
  tk("visit universe"); tbv <- make_tbv(fk, m$fktp, cost_field)
  tk("patient table"); pt <- make_pt(tbv)
  tk("member tables")
  genm <- latest_member(raw$reguler$member, MEMBER_YEAR_ORDER)
  tk("done")
  list(fk = fk, tbv = tbv, pt = pt, genm = genm, m_member = m$member, r_member = raw$reguler$member,
       r_fkrtl = raw$reguler$fkrtl, cost_field = cost_field)
}
