# Step 10. Tables of the paper, one function per table. Each returns the pipe table that its chunk in the text prints and writes the data it
# shows to outputs/tables/<name>.csv and to the workbook (ex_tab() of R/06_house.R). Reads the objects of R/05_load_objects.R.

# flow of the cohort (STROBE); reads A$cohort_flow.
t_cohort_flow <- function() {
  cf <- A$cohort_flow
  d <- data.frame(Step = c("Members of the cohort file", "Members with at least one hospital claim of any cause",
                           "Patients with at least one hospital claim with an active TB code", "Patients with at least one primary-care claim with an active TB code",
                           "Analytic cohort: patients with at least one active TB claim at either level"),
                  Patients = c(cf$member_cohort, cf$any_fkrtl_claim, cf$fkrtl_tb_pts, cf$fktp_tb_pts, cf$analytic_cohort), check.names = FALSE)
  ex_tab(d, "cohort-flow", digits = c(Patients = 0))
}

# design of the two samples; reads A$crosscheck$design.
t_design <- function() {
  dz <- A$crosscheck$design
  d <- data.frame(Property = c("Individuals", "Households (PSTV02)", "Individuals per household", "Share of cohort individuals also in the regular sample", "Year in which the sample was drawn"),
                  `Cohort file (TB)` = c(fmt(dz$cohort_indiv), fmt(dz$cohort_hh), sprintf("%.2f (one person per household)", dz$cohort_per_hh), sprintf("%.1f%%", dz$overlap_pct), as.character(dz$seed_year)),
                  `Regular sample (1% of members)` = c(fmt(dz$reguler_indiv), fmt(dz$reguler_hh), sprintf("%.2f (whole households)", dz$reguler_per_hh), "-", "continuous"),
                  check.names = FALSE)
  ex_tab(d, "design", right = NULL)
}

# patients served per year in the regular sample, with the change on the year before; reads A$crosscheck$trend_reguler.
t_trend_reg <- function() {
  rt <- A$crosscheck$trend_reguler |> mutate(wt = as.numeric(wt), yoy = round((wt - dplyr::lag(wt)) / dplyr::lag(wt) * 100, 1))
  ex_tab(rt, "trend-reg", labels = list(yr = "Year", raw = "Patients (sample)", wt = "Patients (weighted)", yoy = "Change on the year before (%)"),
         digits = c(raw = 0, wt = 0, yoy = 1))
}

# patients served per year in the cohort file, with the change on the year before; reads A$prev_year_total.
t_trend_cohort <- function() {
  pt1 <- A$prev_year_total |> mutate(yoy = round((wt_pts - dplyr::lag(wt_pts)) / dplyr::lag(wt_pts) * 100, 1))
  ex_tab(pt1, "trend-cohort", labels = list(yr = "Year", raw_pts = "Patients (sample)", wt_pts = "Patients (weighted)", yoy = "Change on the year before (%)"),
         digits = c(raw_pts = 0, wt_pts = 0, yoy = 1))
}

# national comparison: WHO estimates and notifications against the claims; reads A$incidence, A$crosscheck$trend_reguler and the registered external values.
t_gap <- function() {
  inc24 <- A$incidence$wt_new[A$incidence$yr == 2024]; reg24 <- A$crosscheck$trend_reguler$wt[A$crosscheck$trend_reguler$yr == 2024]
  d <- data.frame(
    Measure = c("Estimated TB incidence, Indonesia, 2024 (WHO)", "Notified new and relapse cases, 2024 (WHO)", "Patients with a TB-coded hospital claim in 2024, regular sample (weighted)",
                "New patients with a TB claim in 2024, cohort file (weighted)"),
    Value = c(paste0(fmt(N$who_inc$value), " (", fmt(N$who_inc_lo$value), " to ", fmt(N$who_inc_hi$value), "); ", N$who_inc_rate$text, " per 100,000"),
              fmt(N$who_notif$value), fmt(reg24), fmt(inc24)),
    Note = c("Estimate of all incident cases, whatever the source of care", "Cases reported to the national programme from all sources",
             "Any TB code in any diagnosis field, repeat patients included; hospital claims only",
             "First TB claim in the sample falls in 2024; the cohort file is a seeded draw, not a trend"), check.names = FALSE)
  ex_tab(d, "gap")
}

# characteristics of served patients against the general JKN population; reads A$table1, A$table1_n.
t_characteristics <- function() {
  d <- A$table1 |> mutate(char = as.character(char)) |> filter(char != "Diagnostic group" | TRUE)
  d <- d[, c("char", "level", "FKTP", "FKRTL", "Overall", "GeneralPop")]
  names(d) <- c("Characteristic", "Level", "Primary care (FKTP)", "Hospital (FKRTL)", "All cohort patients", "General JKN population")
  ex_tab(d, "characteristics", digits = c("Primary care (FKTP)" = 1, "Hospital (FKRTL)" = 1, "All cohort patients" = 1, "General JKN population" = 1))
}

# diagnostic groups of the cohort; reads A$strata_patient.
t_strata <- function() {
  ex_tab(A$strata_patient, "strata", labels = list(grp = "Diagnostic group (heaviest form per patient)", weighted = "Patients (weighted)", raw = "Patients (sample)", pct_w = "Share (%)"),
         digits = c(weighted = 0, raw = 0, pct_w = 1))
}

# the 12 provinces with the highest burden; reads A$geo_prov.
t_prov_top <- function() {
  g <- A$geo_prov |> filter(prov_name != "Unknown") |> head(12) |> mutate(Rank = row_number()) |> select(Rank, prov_name, island, wt_pts, pct)
  ex_tab(g, "prov-top", labels = list(prov_name = "Province", island = "Island", wt_pts = "Patients (weighted)", pct = "Share (%)"), digits = c(wt_pts = 0, pct = 1))
}

# the 20 districts with the highest burden, named through the BPS crosswalk; reads A$district_prev and data/xwalk_bps_kemendagri.csv.
t_district_top <- function() {
  xw <- read.csv("data/xwalk_bps_kemendagri.csv", stringsAsFactors = FALSE)
  nm <- ifelse(xw$kota, tools::toTitleCase(tolower(xw$kab_name_canonical)), paste("Kabupaten", tools::toTitleCase(tolower(xw$kab_name_canonical))))
  prov_nm <- PROV_LU$prov_name[match(as.integer(substr(xw$bps_code, 1, 2)), PROV_LU$prov)]
  xw$district <- nm; xw$province <- prov_nm
  d <- A$district_prev |> mutate(code = as.integer(kab)) |> left_join(xw |> transmute(code = as.integer(bps_code), district, province), by = "code") |>
    filter(!is.na(district)) |> head(20) |> mutate(Rank = row_number()) |> select(Rank, code, district, province, wt_pts, raw_pts)
  ex_tab(d, "district-top", labels = list(code = "BPS code", district = "District", province = "Province", wt_pts = "Patients (weighted)", raw_pts = "Patients (sample)"),
         digits = c(wt_pts = 0, raw_pts = 0), show = c("Rank", "code", "district", "province", "wt_pts", "raw_pts"))
}

# use of primary care and hospital care by patient; reads A$coverage.
t_coverage <- function() {
  ex_tab(A$coverage |> filter(grpc != "Other"), "coverage", labels = list(grpc = "Pattern of use", wt = "Patients (weighted)", raw = "Patients (sample)", pct = "Share (%)"),
         digits = c(wt = 0, raw = 0, pct = 1))
}

# visits per patient and hospitalisation by diagnostic group; reads A$visit_rate.
t_visit_rate <- function() {
  vr <- A$visit_rate |> mutate(grp = as.character(grp)) |> arrange(match(grp, GRP_LEVELS))
  ex_tab(vr, "visit-rate", labels = list(grp = "Diagnostic group", n_pts = "Patients (sample)", mean_fktp = "FKTP visits", mean_rjtl = "Hospital outpatient visits",
                                         mean_ritl = "Hospital inpatient episodes", mean_total = "All visits", pct_ever_inp = "Ever hospitalised (%)"),
         digits = c(n_pts = 0, mean_fktp = 1, mean_rjtl = 1, mean_ritl = 2, mean_total = 1, pct_ever_inp = 1))
}

# length of stay by diagnostic group; reads A$los.
t_los <- function() {
  l <- A$los |> filter(!is.na(grp)) |> mutate(grp = as.character(grp), iqr = paste0(median_los, " (", q1, " to ", q3, ")")) |> arrange(match(grp, GRP_LEVELS)) |>
    select(grp, n_inp, mean_los, iqr)
  ex_tab(l, "los", labels = list(grp = "Diagnostic group", n_inp = "Inpatient episodes (sample)", mean_los = "Mean stay (days)", iqr = "Median stay (first to third quartile)"),
         digits = c(n_inp = 0, mean_los = 1))
}

# length of stay by hospital class; reads A$los_class.
t_los_class <- function() {
  l <- A$los_class |> mutate(iqr = paste0(median_los, " (", q1, " to ", q3, ")")) |> select(kelas_rs, n_inp, mean_los, iqr)
  ex_tab(l, "los-class", labels = list(kelas_rs = "Hospital class or type", n_inp = "Inpatient episodes (sample)", mean_los = "Mean stay (days)", iqr = "Median stay (first to third quartile)"),
         digits = c(n_inp = 0, mean_los = 1))
}

# emergency-department visits by year; reads A$emergency_year.
t_emergency <- function() {
  em <- A$emergency_year |> select(yr, raw_igd, pct_igd)
  ex_tab(em, "emergency", labels = list(yr = "Year", raw_igd = "Emergency-department visits (sample)", pct_igd = "Share of hospital visits (%)"), digits = c(raw_igd = 0, pct_igd = 1))
}

# type of facility that referred an inpatient episode; reads A$referrer_type.
t_referrer <- function() {
  rt <- A$referrer_type |> head(6) |> select(perujuk, raw, pct)
  ex_tab(rt, "referrer", labels = list(perujuk = "Type of referring facility", raw = "Inpatient episodes (sample)", pct = "Share (%)"), digits = c(raw = 0, pct = 1))
}

# registration of members near their home; reads A$mf_geo.
t_mf <- function() {
  mf <- A$mf_geo
  d <- data.frame(Indicator = c("Registered with a facility in the same province", "Registered with a facility in the same district"), `Share of member rows (%)` = c(mf$same_prov, mf$same_kab), check.names = FALSE)
  ex_tab(d, "mf-geo", digits = c("Share of member rows (%)" = 1))
}

# contact lasting six months or more by membership group; reads A$completion_by_seg.
t_completion_seg <- function() {
  ex_tab(A$completion_by_seg, "completion-seg", labels = list(pbi = "Membership group", n_elig = "Eligible patients (sample)", pct_sustained = "Contact of six months or more (%)"),
         digits = c(n_elig = 0, pct_sustained = 1))
}

# drug-resistance marker and special-drug claims; reads A$mdr, A$special_drug.
t_resistance <- function() {
  md <- A$mdr; sd <- A$special_drug
  d <- data.frame(Indicator = c("Patients with a resistance marker (U8x), sample", "Patients with a resistance marker, weighted", "Share of the cohort (%)",
                                "Patients with a special-drug claim (FKL44), sample"),
                  Value = c(fmt(md$n_mdr), fmt(md$n_mdr_wt), sprintf("%.2f", md$pct), fmt(sd$n_pts)), check.names = FALSE)
  ex_tab(d, "resistance")
}

# cost and hospitalisation by resistance marker; reads A$cost_mdr.
t_cost_mdr <- function() {
  ex_tab(A$cost_mdr, "cost-mdr", labels = list(mdr_lab = "Group", n_pts = "Patients (sample)", median_cost = "Median cost per patient (IDR)", mean_cost = "Mean cost per patient (IDR)", pct_inp = "Ever hospitalised (%)"),
         digits = c(n_pts = 0, median_cost = 0, mean_cost = 0, pct_inp = 1))
}

# HIV code by diagnostic group; reads A$tbhiv_by_grp.
t_tbhiv <- function() {
  t <- A$tbhiv_by_grp |> filter(n_pts >= 200) |> mutate(grp = as.character(grp)) |> arrange(match(grp, GRP_LEVELS))
  ex_tab(t, "tbhiv", labels = list(grp = "Diagnostic group", n_pts = "Patients (sample)", pct_hiv = "With an HIV code (%)"), digits = c(n_pts = 0, pct_hiv = 2))
}

# hospitalisation and mortality indicators; reads A$hosp_overall, A$mort_overall.
t_mort <- function() {
  mo <- A$mort_overall
  d <- data.frame(Indicator = c("Ever hospitalised (% of cohort patients)", "Deaths in hospital (discharge status), patients in the sample", "Deaths by year of death (PSTV18), patients in the sample",
                                "Crude share of patients with a year of death (%)"),
                  Value = c(sprintf("%.1f", A$hosp_overall$pct_ever_inp), fmt(mo$deaths_inhosp), fmt(mo$deaths_pstv18), sprintf("%.2f", mo$crude_pct)), check.names = FALSE)
  ex_tab(d, "mortality")
}

# spending on TB claims against spending on the other claims of the same patients; reads A$cost_split.
t_cost_split <- function() {
  cs <- A$cost_split
  d <- data.frame(Category = c("TB-coded hospital claims", "Other hospital claims of the same patients"), `Verified amount (IDR billion, weighted, 2015-2024)` = c(cs$tb_cost_bil, cs$other_cost_bil), check.names = FALSE)
  ex_tab(d, "cost-split", digits = c("Verified amount (IDR billion, weighted, 2015-2024)" = 1))
}

# cost by diagnostic group and setting; reads A$cost_group.
t_cost_group <- function() {
  cg <- A$cost_group |> filter(!is.na(grp)) |> mutate(grp = as.character(grp)) |> arrange(match(grp, GRP_LEVELS), setting) |> select(grp, setting, n_claims, total_bil_idr, mean_cost, median_cost)
  ex_tab(cg, "cost-group", labels = list(grp = "Diagnostic group", setting = "Setting", n_claims = "Claims (sample)", total_bil_idr = "Total (IDR billion)", mean_cost = "Mean per claim (IDR)", median_cost = "Median per claim (IDR)"),
         digits = c(n_claims = 0, total_bil_idr = 1, mean_cost = 0, median_cost = 0))
}

# concentration of spending; reads A$pareto.
t_pareto <- function() {
  ex_tab(A$pareto, "pareto", labels = list(top_pct = "Most expensive patients (%)", spend_share = "Share of the verified TB spending (%)"), digits = c(top_pct = 0, spend_share = 1))
}

# the 15 INA-CBG groups with most claims; reads A$cbg_top.
t_cbg <- function() {
  ex_tab(A$cbg_top, "cbg", labels = list(cbg = "INA-CBG group", n_claims = "Claims (sample)", total_bil_idr = "Total (IDR billion, weighted)", mean_cost = "Mean per claim (IDR)"),
         digits = c(n_claims = 0, total_bil_idr = 1, mean_cost = 0))
}

# chi-square test of the profile of patients against the general population; reads chi_rows() of R/11_equity.R.
t_chisq <- function() ex_tab(chi_rows(), "chisq", digits = c("Cramer V" = 3))

# concentration index by outcome; reads ci_served, ci_inp (R/11_equity.R).
t_ci <- function() {
  d <- data.frame(Outcome = c("Served rate of the members of a segment (regular sample)", "Ever hospitalised, among served patients (cohort file)"),
                  `Concentration index` = c(ci_served$CI, ci_inp$CI), check.names = FALSE)
  ex_tab(d, "ci", digits = c("Concentration index" = 3))
}

# use and cost by membership group and island; reads A$equity_segment, A$equity_island.
t_equity_use <- function() {
  s <- A$equity_segment |> filter(pbi != "Unknown") |> transmute(Group = pbi, Dimension = "Membership group", n_pts, wt_pts, mean_visits, pct_inp, median_cost)
  i <- A$equity_island |> filter(island != "Unknown") |> transmute(Group = island, Dimension = "Island", n_pts, wt_pts, mean_visits, pct_inp, median_cost = NA_real_)
  ex_tab(bind_rows(s, i), "equity-use", labels = list(n_pts = "Patients (sample)", wt_pts = "Patients (weighted)", mean_visits = "Mean visits per patient", pct_inp = "Ever hospitalised (%)", median_cost = "Median cost per patient (IDR)"),
         digits = c(n_pts = 0, wt_pts = 0, mean_visits = 1, pct_inp = 1, median_cost = 0))
}

# claimed and verified amount by year; reads A_parity$cost_year (billed amount FKL47, the settings of the old engine) and A$cost_year.
t_claimed_verified <- function() {
  d <- A_parity$cost_year |> select(yr, claimed = total_bil_idr) |> left_join(A$cost_year |> select(yr, verified = total_bil_idr), by = "yr") |> mutate(difference = round(verified - claimed, 1))
  ex_tab(d, "claimed-verified", labels = list(yr = "Year", claimed = "Claimed amount (IDR billion)", verified = "Verified amount (IDR billion)", difference = "Difference (IDR billion)"),
         digits = c(claimed = 1, verified = 1, difference = 1))
}

# the figures of the earlier edition that changed, old and new; reads A_parity and A.
t_changed <- function() {
  g <- function(x) as.character(x)
  vr_o <- A_parity$visit_rate |> mutate(grp = as.character(grp)); vr_n <- A$visit_rate |> mutate(grp = as.character(grp))
  vr <- vr_o |> inner_join(vr_n, by = "grp", suffix = c("_old", "_new"))
  rows <- list(
    data.frame(Figure = "Verified TB spending 2015-2024 (IDR billion)", Old = f(A_parity$cost_total_bil, 1), New = f(A$cost_total_bil, 1)),
    data.frame(Figure = "Spending on other claims of the same patients (IDR billion)", Old = f(A_parity$cost_split$other_cost_bil, 1), New = f(A$cost_split$other_cost_bil, 1)),
    data.frame(Figure = paste0("Mean visits per patient, ", vr$grp), Old = f(vr$mean_total_old, 1), New = f(vr$mean_total_new, 1)),
    data.frame(Figure = "Claims with a special drug (FKL44)", Old = fmt(A_parity$special_drug$n_claims), New = fmt(A$special_drug$n_claims)),
    data.frame(Figure = "Patients with a special-drug claim", Old = fmt(A_parity$special_drug$n_pts), New = fmt(A$special_drug$n_pts)),
    data.frame(Figure = paste0("Recorded share, ", A$comorbid$komorbid, " (%)"), Old = f(A_parity$comorbid$pct[match(A$comorbid$komorbid, A_parity$comorbid$komorbid)], 1), New = f(A$comorbid$pct, 1)),
    data.frame(Figure = "Median cost per patient, no resistance marker (IDR)", Old = fmt(A_parity$cost_mdr$median_cost[2]), New = fmt(A$cost_mdr$median_cost[2])),
    data.frame(Figure = "Median cost per patient, membership group PBI (IDR)", Old = fmt(A_parity$equity_segment$median_cost[A_parity$equity_segment$pbi == "PBI (subsidised)"]), New = fmt(A$equity_segment$median_cost[A$equity_segment$pbi == "PBI (subsidised)"])))
  ex_tab(do.call(rbind, rows), "changed-figures")
}
