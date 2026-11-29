# 02_tables.R  Every number the report shows, as one list `A`
# Reads:  the list from clean_all() (R/01_clean.R): fk, tbv, pt, genm, member and reguler tables
# Makes:  make_tables(cl) returns A, a list of data frames with the same names the old engine bundle had; the report
#         draws from it. Weights are PSTV15 ("weighted" = national projection of JKN members); "raw" = sample counts.
# Rounding follows the old engine: where PostgreSQL rounded a numeric value (round_half_up) the same here, where the
# engine rounded in R (round) the same here. Each section is the SQL statement of the old engine rewritten in R; the
# parts the engine already wrote in R are kept as they were.

# progress line with the elapsed minutes (the whole build takes a while; the messages show where it is)
.t0 <- Sys.time()
tick <- function(label) message(sprintf("[%5.1f min] %s", as.numeric(difftime(Sys.time(), .t0, units = "mins")), label))

make_tables <- function(cl, strict_flow = TRUE) {
  .t0 <<- Sys.time()
  library(dplyr); library(tidyr)
  fk <- cl$fk; tbv <- cl$tbv; pt <- cl$pt; genm <- cl$genm
  cf <- cl$cost_field
  q50 <- function(x) stats::quantile(x, 0.5, type = 7, names = FALSE)      # percentile_cont(0.5)
  q25 <- function(x) stats::quantile(x, 0.25, type = 7, names = FALSE)
  q75 <- function(x) stats::quantile(x, 0.75, type = 7, names = FALSE)
  rk <- function(df) { df <- as.data.frame(df); rownames(df) <- NULL; df }
  fk_y <- fk[year >= 2015 & year <= 2024]                                   # hospital claims of the study period
  A <- list()

  # --- LAYER 0: cohort flow -------------------------------------------------------------------------------------
  tick("LAYER 0: cohort flow")
  A$meta <- list(built = as.character(Sys.time()), source = "the BPJS Kesehatan sample database (BPJS_DB_NAME) schema tb (Nesting/TB RDS), read from the Dataverse files",
    case_def = "Kunjungan TB = ICD-10 A15-A19 (TB AKTIF) di diagnosis masuk/primer/sekunder (FKL15A/17A/16/18/SDX); FKTP: FKP15. Sekuele (B90) & skrining (Z20.1/R76.1/Z03) dikecualikan. Flag: U8x (penanda resistansi antibiotik = proxy bising/upper-bound), B20-24 (HIV).",
    years = "2015-2024", weight = "PSTV15 (proyeksi nasional)", rank_lab = RANK_LAB, tb_rows = nrow(tbv),
    tb_pids = data.table::uniqueN(tbv$pid), cost_field = cf)
  A$cohort_flow <- data.frame(
    member_cohort = data.table::uniqueN(cl$m_member$PSTV01),
    any_fkrtl_claim = data.table::uniqueN(fk$PSTV01),
    fkrtl_tb_pts = data.table::uniqueN(tbv[src == "FKRTL"]$pid),
    fktp_tb_pts = data.table::uniqueN(tbv[src == "FKTP"]$pid),
    analytic_cohort = nrow(pt))
  got <- as.numeric(unlist(A$cohort_flow[1, ])); want <- c(118747, 110356, 98930, 87088, 118220)
  if (strict_flow && !identical(got, want) && Sys.getenv("ARC_ALLOW_DRIFT") != "1")
    stop("Cohort flow ", paste(got, collapse = " / "), " differs from the published edition ", paste(want, collapse = " / "),
         ". Report this to the PI; set ARC_ALLOW_DRIFT=1 only after a data refresh has been confirmed.")

  # --- patient backbone -----------------------------------------------------------------------------------------
  tick("patient backbone")
  N_TB <- nrow(pt)
  pt_out <- pt; pt_out$pid <- sprintf("%.0f", pt_out$pid)      # the bundle keeps the patient number as text
  A$pt <- pt_out
  A$strata_patient <- pt |> count(grp, wt = w, name = "weighted") |>
    left_join(count(pt, grp, name = "raw"), by = "grp") |>
    mutate(pct_w = round(100 * weighted / sum(weighted), 1)) |> arrange(desc(weighted))

  # --- PILLAR A prevalence / incidence / geography ----------------------------------------------------------------
  tick("PILLAR A prevalence / incidence / geography")
  vr <- tbv[, .(w = max(w), grank = min(grank)), by = .(pid, yr)]
  A$prev_year <- rk(vr[, .(raw_pts = .N, wt_pts = round_half_up(sum(w))), by = .(yr, grank)][order(yr, grank)]) |>
    mutate(grp = factor(glab(grank), levels = RANK_LAB))
  A$prev_year_total <- A$prev_year |> group_by(yr) |>
    summarise(raw_pts = sum(raw_pts), wt_pts = sum(wt_pts), .groups = "drop")
  A$incidence <- pt |> filter(first_yr >= 2016) |> count(first_yr, wt = w, name = "wt_new") |>
    left_join(count(filter(pt, first_yr >= 2016), first_yr, name = "raw_new"), by = "first_yr") |> rename(yr = first_yr)
  prov_lu <- PROV_LU
  A$geo_prov <- pt |> count(prov, wt = w, name = "wt_pts") |> left_join(count(pt, prov, name = "raw_pts"), by = "prov") |>
    left_join(prov_lu, by = "prov") |> mutate(prov_name = coalesce(prov_name, "Tidak diketahui"),
    island = coalesce(island, "Tidak diketahui"), pct = round(100 * wt_pts / sum(wt_pts), 1)) |> arrange(desc(wt_pts))
  A$geo_island <- A$geo_prov |> group_by(island) |>
    summarise(wt_pts = sum(wt_pts), raw_pts = sum(raw_pts), .groups = "drop") |>
    mutate(pct = round(100 * wt_pts / sum(wt_pts), 1)) |> arrange(desc(wt_pts))
  A$district_prev <- pt |> filter(!is.na(kab)) |> count(kab, wt = w, name = "wt_pts") |>
    left_join(count(filter(pt, !is.na(kab)), kab, name = "raw_pts"), by = "kab") |> arrange(desc(wt_pts))

  # --- PILLAR B/C utilisation / length of stay / setting ------------------------------------------------------------
  tick("PILLAR B/C utilisation / length of stay")
  A$util_year <- rk(tbv[, .(raw_visits = .N, wt_visits = round_half_up(sum(w))), by = .(yr, lvl)][order(yr, lvl)]) |>
    mutate(level = recode(lvl, fktp = "FKTP (Primer)", fkrtl_out = "FKRTL Rawat Jalan", fkrtl_inp = "FKRTL Rawat Inap"))
  A$visit_rate <- pt |> group_by(grp) |>
    summarise(n_pts = n(), mean_fktp = round(mean_cut(n_fktp), 1), mean_rjtl = round(mean_cut(n_rjtl), 1),
      mean_ritl = round(mean_cut(n_ritl), 2), mean_total = round(mean_cut(visits_total), 1),
      pct_ever_inp = round(100 * mean(any_inp), 1), .groups = "drop") |> arrange(desc(n_pts))
  inp <- tbv[lvl == "fkrtl_inp" & tb_strict %in% TRUE & !is.na(dis) & !is.na(d)][, los := as.integer(dis - d)][los >= 0 & los <= 365]
  los_stats <- function(x) x[, .(n_inp = .N, mean_los = round_half_up(mean(los), 1), median_los = q50(los), q1 = q25(los), q3 = q75(los))]
  A$los <- rk(inp[, los_stats(.SD), by = grank][order(grank)]) |> mutate(grp = factor(glab(grank), levels = RANK_LAB))
  inp[, kelas_rs := data.table::fcase(htype %in% c(1, 5, 9), "RS Kelas A", htype %in% c(2, 6, 10), "RS Kelas B",
      htype %in% c(3, 7, 11), "RS Kelas C", htype %in% c(4, 8, 12), "RS Kelas D", htype %in% 25, "Klinik",
      htype %in% c(13:24, 26), "RS Khusus", default = "Lainnya/Missing")]
  A$los_class <- rk(inp[, los_stats(.SD), by = kelas_rs][order(-n_inp)][, .(kelas_rs, n_inp, mean_los, median_los, q1, q3)])
  fkr <- tbv[src == "FKRTL"]
  A$care_setting_year <- rk(fkr[, .(raw = .N, wt = round_half_up(sum(w))), by = .(yr, htype)]) |>
    mutate(setting = case_when(htype == 25 ~ "Klinik", htype %in% c(1:12) ~ "RS Umum",
      htype %in% c(13:24, 26) ~ "RS Khusus", TRUE ~ "Lainnya")) |>
    group_by(yr, setting) |> summarise(raw = sum(raw), wt = sum(wt), .groups = "drop")
  A$care_setting_total <- A$care_setting_year |> group_by(setting) |>
    summarise(wt = sum(wt), .groups = "drop") |> mutate(pct = round(100 * wt / sum(wt), 1)) |> arrange(desc(wt))
  A$ownership <- rk(fkr[, .(raw = .N, wt = round_half_up(sum(w))),
      by = .(owner = data.table::fcase(own %in% 9, "Swasta", own %in% 1:8, "Publik", default = "Lainnya"))][order(-wt)])
  A$emergency_year <- rk(fkr[, .(raw_igd = sum(poli %in% c(7, 14)), tot_fkrtl = .N,
      wt_igd = round_half_up(sum(w[poli %in% c(7, 14)]))), by = yr][order(yr)]) |>
    mutate(pct_igd = round(100 * raw_igd / tot_fkrtl, 1))

  # --- PILLAR B FKTP + coverage --------------------------------------------------------------------------------------
  tick("PILLAR B FKTP / coverage")
  A$fktp_dx <- rk(tbv[src == "FKTP", .(raw = .N, wt = round_half_up(sum(w))), by = grank][order(-wt)]) |>
    mutate(grp = factor(glab(grank), levels = RANK_LAB))
  A$fktp_year <- rk(tbv[src == "FKTP", .(raw = .N, wt = round_half_up(sum(w))), by = yr][order(yr)])
  ptc <- pt |> mutate(grpc = case_when(any_fktp & any_fkrtl ~ "FKTP + FKRTL", any_fktp & !any_fkrtl ~ "FKTP saja",
                                       !any_fktp & any_fkrtl ~ "FKRTL saja", TRUE ~ "Lainnya"))
  A$coverage <- ptc |> count(grpc, wt = w, name = "wt") |>
    left_join(count(ptc, grpc, name = "raw"), by = "grpc") |>
    mutate(pct = round(100 * wt / sum(wt), 1)) |> arrange(desc(wt))

  # --- PILLAR D referral and connectivity ----------------------------------------------------------------------------
  tick("PILLAR D referral")
  A$referral_rate_year <- rk(fk_y[, .(pct_via_fktp = round_half_up(100 * sum(!is.na(FKP02) & nzchar(trimws(FKP02))) / .N, 1)),
                                  by = .(yr = as.integer(year))][order(yr)])
  A$referrer_type <- rk(fk_y[FKL10 %in% 2 & !is.na(FKL28) & FKL28 != 98, .(raw = .N), by = .(code = as.integer(FKL28))][order(-raw)]) |>
    mutate(perujuk = recode(code, `1` = "Puskesmas", `2` = "Rumah Sakit", `3` = "Klinik Pratama", `4` = "Dokter Umum",
      `5` = "Klinik Utama", `6` = "Apotik", `7` = "Dokter Gigi", `8` = "Laboratorium", `9` = "Pemerintah", .default = "Lainnya"),
      pct = round(100 * raw / sum(raw), 1))
  rg <- fk_y[FKL10 %in% 2 & !is.na(FKL25) & FKL25 != 98]
  A$referral_geo <- data.frame(same_kab = sum(rg$FKL05 == rg$FKL25 & rg$FKL06 == rg$FKL26, na.rm = TRUE),
    cross_kab = sum(rg$FKL05 == rg$FKL25 & rg$FKL06 != rg$FKL26, na.rm = TRUE),
    cross_prov = sum(rg$FKL05 != rg$FKL25, na.rm = TRUE), tot = nrow(rg))
  fl <- tbv[, .(f_fktp = any(src == "FKTP"), f_rjtl = any(lvl == "fkrtl_out"), f_ritl = any(lvl == "fkrtl_inp")), by = pid]
  A$flow_levels <- data.frame(n_pts = nrow(fl), ever_fktp = sum(fl$f_fktp), ever_rjtl = sum(fl$f_rjtl), ever_ritl = sum(fl$f_ritl),
                              fktp_only = sum(fl$f_fktp & !fl$f_rjtl & !fl$f_ritl))

  # --- PILLAR E member-faskes geography -------------------------------------------------------------------------------
  tick("PILLAR E member-faskes geography")
  mm <- cl$m_member[!is.na(PSTV09) & !is.na(PSTV13)]
  A$mf_geo <- data.frame(tot = nrow(mm), same_prov = round_half_up(100 * sum(mm$PSTV09 == mm$PSTV13, na.rm = TRUE) / nrow(mm), 1),
                         same_kab = round_half_up(100 * sum(mm$PSTV10 == mm$PSTV14, na.rm = TRUE) / nrow(mm), 1))
  A$mf_geo_prov <- rk(mm[, .(members = .N, pct_same_kab = round_half_up(100 * sum(PSTV10 == PSTV14, na.rm = TRUE) / .N, 1)),
                         by = .(prov = as.integer(PSTV09))][members >= 100])

  # --- PILLAR F cascade, continuity, LTFU, MDR, TB-HIV, outcome ----------------------------------------------------------
  tick("PILLAR F cascade / duration")
  MAXDATE <- max(pmax(tbv$d, data.table::fcoalesce(tbv$dis, tbv$d), na.rm = TRUE), na.rm = TRUE)
  A$maxdate <- as.character(MAXDATE)
  durdf <- pt |> mutate(dur_cat = cut(span_days, c(-Inf, 1, 59, 179, 365, Inf),
    labels = c("Kontak tunggal (0 hari)", "1–59 hari", "60–179 hari", "180–365 hari", ">365 hari")))
  A$tx_duration <- durdf |> count(dur_cat, wt = w, name = "wt_pts") |>
    left_join(count(durdf, dur_cat, name = "raw_pts"), by = "dur_cat") |>
    mutate(pct = round(100 * wt_pts / sum(wt_pts), 1))
  A$tx_duration_stats <- pt |> summarise(
    median_days = round(median(span_days, na.rm = TRUE)),
    q1 = round(quantile(span_days, .25, na.rm = TRUE)), q3 = round(quantile(span_days, .75, na.rm = TRUE)),
    mean_contacts = round(mean_cut(visits_total), 1), median_contacts = median(visits_total))
  elig <- pt |> filter(first_d <= MAXDATE - 168)
  A$completion_proxy <- list(
    n_eligible = nrow(elig), n_eligible_wt = round(sum(elig$w)),
    completed = sum(elig$span_days >= 168, na.rm = TRUE), completed_wt = round(sum(elig$w[elig$span_days >= 168], na.rm = TRUE)),
    completion_pct = round(100 * sum(elig$w[elig$span_days >= 168], na.rm = TRUE) / sum(elig$w), 1))
  A$completion_by_grp <- elig |> group_by(grp = as.character(grp)) |>
    summarise(n_elig = n(), pct_sustained = round(100 * weighted.mean(span_days >= 168, w, na.rm = TRUE), 1), .groups = "drop") |>
    arrange(desc(n_elig))
  A$completion_by_seg <- elig |> filter(pbi != "Missing") |> group_by(pbi) |>
    summarise(n_elig = n(), pct_sustained = round(100 * weighted.mean(span_days >= 168, w, na.rm = TRUE), 1), .groups = "drop")
  A$completion_by_year <- elig |> group_by(first_yr) |>
    summarise(n_elig = n(), pct_sustained = round(100 * weighted.mean(span_days >= 168, w, na.rm = TRUE), 1), .groups = "drop") |>
    filter(first_yr >= 2016) |> rename(yr = first_yr)
  A$ltfu_proxy <- list(
    n_eligible = nrow(elig), n_eligible_wt = round(sum(elig$w)),
    early_drop = sum(elig$span_days < 60 & elig$visits_total <= 2, na.rm = TRUE),
    early_drop_wt = round(sum(elig$w[elig$span_days < 60 & elig$visits_total <= 2], na.rm = TRUE)),
    early_drop_pct = round(100 * sum(elig$w[elig$span_days < 60 & elig$visits_total <= 2], na.rm = TRUE) / sum(elig$w), 1))

  tick("PILLAR F MDR / TB-HIV")
  A$mdr <- list(n_mdr = sum(pt$ever_mdr > 0, na.rm = TRUE), n_mdr_wt = round(sum(pt$w[pt$ever_mdr > 0], na.rm = TRUE)),
    pct = round(100 * sum(pt$w[pt$ever_mdr > 0], na.rm = TRUE) / sum(pt$w), 2))
  fy <- tbv[mdr %in% 1L, .(fy = min(yr)), by = pid]                      # first year with a resistance marker
  A$mdr_year <- rk(fy[, .(n_mdr = .N), by = .(yr = fy)][order(yr)])
  # special-drug claims (FKL44) among the cohort patients (D10: NONE is not a drug)
  spd <- fk_y[PSTV01 %in% pt$pid & !is.na(FKL44) & nzchar(trimws(FKL44))]
  if (!SPECIAL_COUNTS_NONE) spd <- spd[toupper(trimws(FKL44)) != "NONE"]
  A$special_drug <- data.frame(n_claims = nrow(spd), n_pts = data.table::uniqueN(spd$PSTV01))
  A$tbhiv <- list(n_hiv = sum(pt$ever_hiv > 0, na.rm = TRUE), n_hiv_wt = round(sum(pt$w[pt$ever_hiv > 0], na.rm = TRUE)),
    pct = round(100 * sum(pt$w[pt$ever_hiv > 0], na.rm = TRUE) / sum(pt$w), 2))
  A$tbhiv_by_grp <- pt |> group_by(grp = as.character(grp)) |>
    summarise(n_pts = n(), pct_hiv = round(100 * weighted.mean(ever_hiv > 0, w, na.rm = TRUE), 2), .groups = "drop") |> arrange(desc(pct_hiv))

  tick("PILLAR F outcome: mortality + hospitalisation")
  A$mort_pstv18 <- pt |> filter(!is.na(dyear)) |> count(dyear, wt = w, name = "wt_deaths") |>
    left_join(count(filter(pt, !is.na(dyear)), dyear, name = "raw_deaths"), by = "dyear")
  A$mort_inhosp <- rk(tbv[src == "FKRTL" & fkl14 %in% 3, .(raw_deaths = .N, wt_deaths = round_half_up(sum(w))), by = yr][order(yr)])
  A$mort_inhosp_grp <- rk(tbv[src == "FKRTL" & tb_strict %in% TRUE, .(raw_deaths = sum(fkl14 %in% 3), n_inp = sum(lvl == "fkrtl_inp")),
                              by = grank][order(grank)]) |>
    mutate(grp = factor(glab(grank), levels = RANK_LAB), cfr_inp = round(100 * raw_deaths / pmax(n_inp, 1), 1))
  A$n_tb_pts <- N_TB
  A$mort_overall <- list(n_pts = N_TB, deaths_pstv18 = sum(!is.na(pt$dyear)),
    deaths_pstv18_wt = round(sum(pt$w[!is.na(pt$dyear)])), crude_pct = round(100 * sum(!is.na(pt$dyear)) / N_TB, 2),
    deaths_inhosp = sum(A$mort_inhosp$raw_deaths))
  A$hosp_overall <- list(pct_ever_inp = round(100 * weighted.mean(pt$any_inp, pt$w, na.rm = TRUE), 1),
    n_inp_pts = sum(pt$any_inp), n_inp_pts_wt = round(sum(pt$w[pt$any_inp])))

  # --- PILLAR G comorbidity (D8) ----------------------------------------------------------------------------------------
  tick("PILLAR G comorbidity")
  # nine conditions looked up in FKL15A (upper case, anchored) and in the SDX list (letter kept) of all hospital claims
  # 2015-2024 of the cohort patients; an empty field is no diagnosis (NA counts as FALSE here, as it does in SQL count(DISTINCT CASE))
  COMORB <- data.frame(key = c("dm", "hiv", "malnut", "copd", "ht", "hepatitis", "ckd", "cancer", "mental"),
    rx = c("E1[0-4]", "B2[0-4]", "E4[0-6]", "J4[0-7]", "I1[0-5]", "B1[5-9]", "N1[7-9]", "C", "F"),
    komorbid = c("Diabetes (E10–14)", "HIV/AIDS (B20–24)", "Malnutrisi/Gizi (E40–46)", "PPOK/Asma (J40–47)", "Hipertensi (I10–15)",
                 "Hepatitis virus (B15–19)", "Gangguan Ginjal (N17–19)", "Kanker (C)", "Gangguan Jiwa (F)"), stringsAsFactors = FALSE)
  fkc <- fk_y[PSTV01 %in% pt$pid, .(pid = PSTV01, dx = toupper(FKL15A), sdx = toupper(SDX))]
  hit <- vapply(COMORB$rx, function(r) (grepl(paste0("^", r), fkc$dx, perl = TRUE) | grepl(paste0("(^|[^A-Z])", r), fkc$sdx, perl = TRUE)) %in% TRUE,
                logical(nrow(fkc)))
  colnames(hit) <- COMORB$key
  pat <- rowsum(hit * 1L, fkc$pid) > 0                                       # patient by condition
  A$comorbid_n_scanned <- nrow(pat)
  den <- if (COMORB_DENOM == "cohort") N_TB else A$comorbid_n_scanned
  n_per <- as.numeric(colSums(pat))
  A$comorbid <- tibble::tibble(komorbid = COMORB$komorbid, n_pts = n_per, pct = round(100 * n_per / den, 1)) |>
    arrange(desc(n_pts))
  ncc <- rowSums(pat[, c("dm", "hiv", "malnut", "copd", "ht", "hepatitis", "ckd"), drop = FALSE])
  bin <- ifelse(ncc >= 3, "3+", as.character(ncc))
  nn <- vapply(c("0", "1", "2", "3+"), function(b) sum(bin == b), numeric(1))
  A$comorbid_count <- data.frame(n_komorbid = c("0", "1", "2", "3+"), n_pts = unname(nn), pct = round(100 * unname(nn) / sum(nn), 1))
  # internal checks: k conditions need at least k condition records; the count table covers the scanned patients
  s7 <- c("dm", "hiv", "malnut", "copd", "ht", "hepatitis", "ckd")
  if (sum(c(0, 1, 2, 3) * nn) > sum(colSums(pat[, s7]))) stop("Impossible comorbidity counts: more condition records implied by the count table than recorded per condition.")
  if (sum(nn) != A$comorbid_n_scanned) stop("The comorbidity count table and the per-condition table do not cover the same patients.")
  A$tb_vs_other_year <- rk(fk_y[, .(wt_tb = round_half_up(sum(PSTV15[tb %in% TRUE])), wt_other = round_half_up(sum(PSTV15[tb %in% FALSE]))),
                                by = .(yr = as.integer(year))][order(yr)])
  oc <- fk_y[tb %in% FALSE]
  chap <- data.table::fcase(grepl("^I", oc$FKL15A), "Kardiovaskular (I)", grepl("^E", oc$FKL15A), "Endokrin/Metabolik (E)",
    grepl("^J", oc$FKL15A), "Pernapasan (J)", grepl("^K", oc$FKL15A), "Pencernaan (K)", grepl("^[GH]", oc$FKL15A), "Saraf/Indera (G/H)",
    grepl("^N", oc$FKL15A), "Genitourinari (N)", grepl("^[AB]", oc$FKL15A), "Infeksi lain (A/B)",
    grepl("^[MST]", oc$FKL15A), "Muskuloskeletal/Cedera (M/S/T)", grepl("^Z", oc$FKL15A), "Faktor/kontak layanan (Z)",
    grepl("^[CD]", oc$FKL15A), "Neoplasma/Darah (C/D)", default = "Lain")
  A$other_chapter <- rk(data.table::data.table(chap = chap, w = oc$PSTV15)[, .(raw = .N, wt = round_half_up(sum(w))), by = chap][order(-wt)]) |>
    mutate(pct = round(100 * wt / sum(wt), 1))
  cf_col <- fk_y[[cf]]                                   # the cost column of the run: FKL48 (report) or FKL47 (parity)
  cf_pos <- !is.na(cf_col) & cf_col > 0                  # a claim without an amount above zero is not counted
  cf_amt <- ifelse(cf_pos, cf_col * fk_y$PSTV15, NA_real_)
  A$cost_split <- data.frame(
    tb_cost_bil = round_half_up(sum(cf_amt[fk_y$tb %in% TRUE], na.rm = TRUE) / 1e9, 1),
    other_cost_bil = round_half_up(sum(cf_amt[fk_y$tb %in% FALSE], na.rm = TRUE) / 1e9, 1))

  # --- PILLAR H economics (verified amount FKL48, D7) -------------------------------------------------------------------
  tick("PILLAR H economics")
  cs <- tbv[src == "FKRTL" & !is.na(cost)]
  A$cost_year <- rk(cs[, .(n_claims = .N, total_bil_idr = round_half_up(sum(cost * w) / 1e9, 1), mean_cost = round_half_up(mean(cost)),
                           median_cost = q50(cost)), by = yr][order(yr)])
  A$cost_group <- rk(cs[, .(n_claims = .N, total_bil_idr = round_half_up(sum(cost * w) / 1e9, 2), mean_cost = round_half_up(mean(cost)),
                            median_cost = q50(cost)), by = .(grank, setting = ifelse(lvl == "fkrtl_inp", "Rawat Inap", "Rawat Jalan"))][order(grank, setting)]) |>
    mutate(grp = factor(glab(grank), levels = RANK_LAB))
  cb <- tbv[src == "FKRTL" & !is.na(cbg) & cbg != ""]
  A$cbg_top <- rk(cb[, .(n_claims = .N, total_bil_idr = round_half_up(sum(cost * w, na.rm = TRUE) / 1e9, 2),
                         mean_cost = round_half_up(mean(cost, na.rm = TRUE))), by = cbg][order(-n_claims)][1:15])
  pc <- pt |> filter(!is.na(total_cost) & total_cost > 0) |> arrange(desc(total_cost)) |>
    mutate(wc = total_cost * w, cum = cumsum(wc) / sum(wc), cump = cumsum(w) / sum(w))
  A$pareto <- data.frame(top_pct = c(1, 5, 10, 20),
    spend_share = sapply(c(.01, .05, .10, .20), function(p) round(100 * pc$cum[which(pc$cump >= p)[1]], 1)))
  A$cost_total_bil <- round(sum(pt$total_cost * pt$w, na.rm = TRUE) / 1e9, 1)
  A$cost_mdr <- pt |> mutate(mdr_lab = ifelse(ever_mdr > 0, "TB Resistan Obat (U8x)", "TB Sensitif")) |>
    group_by(mdr_lab) |> summarise(n_pts = n(), median_cost = round(median(total_cost, na.rm = TRUE)),
      mean_cost = round(mean(total_cost, na.rm = TRUE)), pct_inp = round(100 * mean(any_inp), 1), .groups = "drop")

  # --- stable-cohort validation ------------------------------------------------------------------------------------------
  tick("stable cohort")
  fl2 <- tbv[, .(fy = min(yr), ly = max(yr)), by = pid]
  st <- fl2[fy <= 2016 & ly >= 2023]$pid
  py <- tbv[pid %in% st, .(w = max(w)), by = .(pid, yr)]
  A$stable_prev <- rk(py[, .(raw_pts = .N, wt_pts = round_half_up(sum(w))), by = yr][order(yr)])
  A$stable_n <- length(st)

  # --- TABLE 1 sample characteristics (FKTP / FKRTL / Overall / General Pop) ---------------------------------------------
  tick("Table 1 + general population")
  wdist <- function(df, var, lab) {
    df |> filter(!is.na(.data[[var]]) & !.data[[var]] %in% c("Missing", "Tidak diketahui")) |>
      count(level = as.character(.data[[var]]), wt = w, name = "n") |>
      mutate(pct = round(100 * n / sum(n), 1), char = lab) |> select(char, level, pct) }
  col_long <- function(df, with_grp) {
    out <- bind_rows(wdist(df, "sex_lab", "Jenis Kelamin"), wdist(df, "age_kat", "Kelompok Usia"),
      wdist(df, "seg_lab", "Segmentasi (Membership)"), wdist(df, "kelas_lab", "Kelas Rawat"),
      wdist(df, "island", "Pulau"))
    if (with_grp) out <- bind_rows(out, wdist(df, "grp", "Kelompok Diagnostik"))
    out }
  char_order <- c("Jenis Kelamin", "Kelompok Usia", "Segmentasi (Membership)", "Kelas Rawat", "Pulau", "Kelompok Diagnostik")
  g <- data.table::copy(genm)[, `:=`(sex = as.integer(PSTV05), seg = as.integer(PSTV08), kelas = as.integer(PSTV07),
                                      prov = as.integer(PSTV09), age = as.integer(2024 - as.integer(format(PSTV03, "%Y"))), w = PSTV15)]
  gl <- data.table::rbindlist(list(
    g[sex %in% 1:2, .(w, chr = "Jenis Kelamin", level = ifelse(sex == 1, "Laki-laki", "Perempuan"))],
    g[age >= 0 & age <= 110, .(w, chr = "Kelompok Usia", level = data.table::fcase(age < 18, "<18", age < 40, "18–39", age < 60, "40–59", default = "≥60"))],
    g[seg %in% 1:5, .(w, chr = "Segmentasi (Membership)", level = c("Bukan Pekerja", "PBI APBN", "PBI APBD", "PBPU (Mandiri)", "PPU")[seg])],
    g[kelas %in% 1:3, .(w, chr = "Kelas Rawat", level = c("Kelas I", "Kelas II", "Kelas III")[kelas])],
    g[!is.na(prov), .(w, chr = "Pulau", level = data.table::fcase(prov >= 11 & prov <= 21, "Sumatera", prov >= 31 & prov <= 36, "Jawa",
        prov >= 51 & prov <= 53, "Bali-Nusra", prov >= 61 & prov <= 65, "Kalimantan", prov >= 71 & prov <= 76, "Sulawesi",
        prov >= 81, "Maluku-Papua"))]))
  gl <- gl[!is.na(level)][, .(sw = sum(w), n = .N), by = .(chr, level)]
  gl[, pct := round_half_up(100 * sw / sum(sw), 1), by = chr]
  gen <- rk(gl[, .(chr, level, pct, n)])
  A$genpop_dist <- gen |> rename(char = chr)
  gp_n <- data.frame(raw = nrow(genm), wt = round_half_up(sum(genm$PSTV15)))
  o  <- col_long(pt, TRUE) |> rename(Overall = pct)
  ff <- col_long(filter(pt, any_fktp), TRUE) |> rename(FKTP = pct)
  fr <- col_long(filter(pt, any_fkrtl), TRUE) |> rename(FKRTL = pct)
  gp <- gen |> transmute(char = chr, level, GeneralPop = pct)
  A$table1 <- ff |> full_join(fr, by = c("char", "level")) |> full_join(o, by = c("char", "level")) |>
    full_join(gp, by = c("char", "level")) |>
    mutate(char = factor(char, levels = char_order)) |> arrange(char, desc(Overall)) |>
    select(char, level, FKTP, FKRTL, Overall, GeneralPop)
  A$table1_n <- data.frame(kolom = c("FKTP", "FKRTL", "Overall", "GeneralPop"),
    wt = c(round(sum(pt$w[pt$any_fktp])), round(sum(pt$w[pt$any_fkrtl])), round(sum(pt$w)), as.numeric(gp_n$wt)),
    raw = c(sum(pt$any_fktp), sum(pt$any_fkrtl), nrow(pt), as.numeric(gp_n$raw)))

  # --- PILLAR I equity and representation versus the general population ---------------------------------------------------
  tick("PILLAR I equity")
  A$equity_segment <- pt |> group_by(pbi) |>
    summarise(n_pts = n(), wt_pts = round(sum(w)), mean_visits = round(mean_cut(visits_total), 1),
      pct_inp = round(100 * mean(any_inp), 1), median_cost = round(median(total_cost, na.rm = TRUE)), .groups = "drop")
  A$equity_island <- pt |> group_by(island) |>
    summarise(n_pts = n(), wt_pts = round(sum(w)), mean_visits = round(mean_cut(visits_total), 1),
      pct_inp = round(100 * mean(any_inp), 1), .groups = "drop") |> arrange(desc(wt_pts))
  A$genpop_prov <- rk(g[!is.na(prov), .(raw = .N, wt = round_half_up(sum(w))), by = prov])
  A$genpop_seg  <- rk(g[seg %in% 1:5, .(raw = .N, wt = round_half_up(sum(w))), by = seg])
  A$served_rate_prov <- A$geo_prov |> select(prov, prov_name, island, tb_wt = wt_pts) |>
    left_join(A$genpop_prov |> select(prov, genpop_wt = wt), by = "prov") |>
    filter(!is.na(genpop_wt) & genpop_wt > 0 & !is.na(prov_name)) |>
    mutate(rate_per100k = round(tb_wt / genpop_wt * 1e5, 0)) |> arrange(desc(rate_per100k))
  seg_lab_map <- c(`1` = "Bukan Pekerja", `2` = "PBI APBN", `3` = "PBI APBD", `4` = "PBPU (Mandiri)", `5` = "PPU")
  tb_seg <- pt |> filter(seg %in% 1:5) |> count(seg, wt = w, name = "tb_wt")
  A$ses_gradient <- tb_seg |> left_join(A$genpop_seg |> select(seg, genpop_wt = wt), by = "seg") |>
    mutate(segmen = seg_lab_map[as.character(seg)],
           pbi = ifelse(seg %in% c(2, 3), "PBI (disubsidi)", "Non-PBI"),
           rate_per1000 = round(tb_wt / genpop_wt * 1000, 2)) |> arrange(desc(rate_per1000))
  A$repr_index <- A$table1 |> filter(!is.na(GeneralPop) & GeneralPop > 0) |>
    mutate(repr = round(Overall / GeneralPop, 2)) |> select(char, level, Overall, GeneralPop, repr)

  # --- regular-sample cross-check (sample-design validation) ---------------------------------------------------------------
  tick("regular-sample cross-check")
  A$crosscheck <- reguler_crosscheck(cl, years = 2015:2024)
  A$crosscheck$served_rate_prov_reg <- merge(A$crosscheck$served_rate_prov_reg, as.data.frame(prov_lu), by = "prov", all.x = TRUE)
  A$crosscheck$served_rate_prov_reg <- A$crosscheck$served_rate_prov_reg[order(-A$crosscheck$served_rate_prov_reg$rate_per100k), ]
  tick("tables done")
  A
}

# The helper of the old engine (reguler_crosscheck.R), in R on the files: the same TB definition applied to the regular
# 1% household sample (continuous, unbiased) and to the cohort file, so the report can show that the cohort's yearly counts are
# a feature of its construction (seeded in 2019), and the served rate with numerator and denominator from one sample.
reguler_crosscheck <- function(cl, years = 2015:2024) {
  y0 <- min(years); y1 <- max(years)
  tb_m <- function(d) (rx(toupper(d$FKL15A), "^A1[5-9]") | rx(toupper(d$FKL16), "^A1[5-9]") | rx(toupper(d$FKL17A), "^A1[5-9]") |
                       rx(toupper(d$FKL18), "^A1[5-9]") | rx(toupper(d$SDX), "(^|[^A-Z])A1[5-9]")) %in% TRUE
  rf <- cl$r_fkrtl[year >= y0 & year <= y1]
  rm_ <- rf[tb_m(rf)]
  trend <- function(d) as.data.frame(d[, .(w = max(PSTV15)), by = .(pid = PSTV01, yr = as.integer(year))][, .(raw = .N, wt = round_half_up(sum(w))), by = yr][order(yr)])
  cf <- cl$fk[year >= y0 & year <= y1]; cm_ <- cf[tb_m(cf)]
  out <- list()
  out$trend_reguler <- trend(rm_)
  out$trend_cohort  <- trend(cm_)
  out$compare <- merge(transform(out$trend_reguler, sampel = "Reguler (household, unbiased)"),
                       transform(out$trend_cohort,  sampel = "Kohort (enriched, seed)"), all = TRUE)
  # served rate per province: numerator and denominator both from the regular sample
  num_prov <- as.data.frame(rm_[, .(prov = smax(as.integer(PSTV09)), w = max(PSTV15)), by = PSTV01][!is.na(prov), .(raw = .N, num_wt = round_half_up(sum(w))), by = prov])
  gm <- latest_member(cl$r_member, MEMBER_YEAR_ORDER)
  den_prov <- as.data.frame(gm[!is.na(PSTV09), .(den_wt = round_half_up(sum(PSTV15)), den_raw = .N), by = .(prov = as.integer(PSTV09))])
  out$served_rate_prov_reg <- merge(num_prov, den_prov, by = "prov", all.x = TRUE) |>
    within({ rate_per100k <- round(num_wt / den_wt * 1e5, 0) })
  out$served_rate_prov_reg <- out$served_rate_prov_reg[order(-out$served_rate_prov_reg$rate_per100k), ]
  num_seg <- as.data.frame(rm_[, .(seg = smax(as.integer(PSTV08)), w = max(PSTV15)), by = PSTV01][seg %in% 1:5, .(num_wt = round_half_up(sum(w))), by = seg])
  den_seg <- as.data.frame(gm[as.integer(PSTV08) %in% 1:5, .(den_wt = round_half_up(sum(PSTV15))), by = .(seg = as.integer(PSTV08))])
  segmap <- c(`1` = "Bukan Pekerja", `2` = "PBI APBN", `3` = "PBI APBD", `4` = "PBPU (Mandiri)", `5` = "PPU")
  out$served_rate_seg_reg <- merge(num_seg, den_seg, by = "seg") |>
    within({ segmen <- segmap[as.character(seg)]; pbi <- ifelse(seg %in% c(2, 3), "PBI (disubsidi)", "Non-PBI")
             rate_per1000 <- round(num_wt / den_wt * 1000, 2) })
  # design diagnostics: individuals per household, overlap of the two samples, the year the cohort was drawn
  nu <- function(x) data.table::uniqueN(x[!is.na(x)])
  rpid <- unique(cl$r_member$PSTV01); cpid <- unique(cl$m_member$PSTV01)
  out$design <- list(
    reguler_indiv = nu(cl$r_member$PSTV01), reguler_hh = nu(cl$r_member$PSTV02),
    reguler_per_hh = round(nu(cl$r_member$PSTV01) / nu(cl$r_member$PSTV02), 2),
    cohort_indiv = nu(cl$m_member$PSTV01), cohort_hh = nu(cl$m_member$PSTV02),
    cohort_per_hh = round(nu(cl$m_member$PSTV01) / nu(cl$m_member$PSTV02), 2),
    overlap_pct = round(100 * sum(cpid %in% rpid) / length(cpid), 1), seed_year = as.integer(min(cl$m_member$year)))
  out
}
