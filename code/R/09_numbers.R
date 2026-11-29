# Step 9. The register of every number quoted in the text. Each number is registered once with num(key, value, text): the value is computed from list A
# (or from the parity list A_parity, or from the checks), or it is an external constant with its source on the same line. The text of the paper reads the
# numbers as `r N$key$text`; a key that is not registered stops the render, and the register is written to outputs/_numbers.csv at the end of the render.
# Reads A, A_parity, CHECK, CHECK_PARITY, N_SCAN, FKL15A_EMPTY, RAWFACT, ci_served and ci_inp; needs R/08_text_helpers.R.

P1 <- function(x) pct(x, 1)             # a share already in per cent, one decimal
I0 <- function(x) f(x, 0)               # a count with a thousands separator

## ---- external constants, each with its source ----------------------------------------------------------------------------------------
# WHO tuberculosis data for Indonesia (data download of the WHO Global Tuberculosis Programme, read on 19 November 2026; whodata2026 in references.bib):
# estimates file (year 2024), notifications file (2019 to 2024) and treatment outcomes file (cohort of 2023, new and relapse cases).
num("who_inc", 1080000, "1.08 million"); num("who_inc_lo", 905000, "905,000"); num("who_inc_hi", 1230000, "1,230,000")
num("who_inc_rate", 382, "382"); num("who_notif", 839018, "839,018"); num("who_cov", 77, "77%"); num("who_tbhiv", 3.0, "3.0%")
num("who_n19", 559847, "559,847"); num("who_n20", 384025, "384,025"); num("who_n21", 432577, "432,577"); num("who_n24", 839018, "839,018")
num("who_coh", 718814, "718,814")
num("who_succ_pct", 100 * 615315 / 718814, P1(100 * 615315 / 718814)); num("who_lost_pct", 100 * 59319 / 718814, P1(100 * 59319 / 718814))
num("who_died_pct", 100 * 26955 / 718814, P1(100 * 26955 / 718814))
num("who_conf", 100 * 404849 / (404849 + 341014), P1(100 * 404849 / (404849 + 341014)))     # new pulmonary cases 2024: confirmed 404,849, clinically diagnosed 341,014
num("who_hivpos", 17706, "17,706"); num("who_hivtested", 581753, "581,753"); num("who_hivtest_share", 100 * 581753 / 839018, P1(100 * 581753 / 839018))
# literature (values read from the abstracts, checked in PubMed)
num("surya_20", 20, "20%")                                  # surya2017: only 20% of patients met diagnostic capacity where they first sought care
num("tani_pct", 22.6, "22.6%"); num("tani_n", 2817, "2,817")   # taniguchi2024: 637 in-hospital deaths among 2,817 patients with miliary TB, Japan
num("jeon_rr", 3.11, "3.11 (95% CI 2.27 to 4.26)")          # jeon2008: relative risk of active TB with diabetes, cohort studies
num("baker_rr", 1.69, "1.69 (95% CI 1.36 to 2.12)")         # baker2011: failure and death during TB treatment with diabetes
num("alis_dm", 14.8, "14.8%")                               # alisjahbana2007: diabetes among 737 patients with pulmonary TB, an urban setting in Indonesia
num("byrne_or", 3.05, "3.05 (95% CI 2.42 to 3.85)")         # byrne2015: pooled odds ratio of COPD after TB, adults over 40
num("lonn_bmi", 13.8, "13.8%")                              # lonnroth2010: reduction in TB incidence per unit of body mass index
num("mah_hiv", 1.9, "1.9%")                                 # mahendradhata2008: HIV prevalence among TB patients tested in Jogjakarta, 2006
num("horton_mf", 2.21, "2.21 (95% CI 1.92 to 2.54)")        # horton2016: male-to-female prevalence ratio, bacteriologically positive TB
num("fuady_cat", 36, "36%"); num("fuady_poor", 43, "43%"); num("fuady_nonpoor", 25, "25%"); num("fuady_mdr", 83, "83%")   # fuady2018
num("vdh_tb", 169, "169"); num("vdh_mdr", 2342, "2,342")    # vandenhof2016: total cost of an episode in Indonesia, USD
num("indarti_succ", 41.4, "41.4%")                          # indarti2022: overall success of MDR-TB treatment, East Java, 2016-2018

## ---- the cohort, the samples and the checks ------------------------------------------------------------------------------------------
cf <- A$cohort_flow; t1 <- A$table1; t1n <- A$table1_n; dz <- A$crosscheck$design
num("n_cohort", cf$analytic_cohort, I0(cf$analytic_cohort)); num("n_member", cf$member_cohort, I0(cf$member_cohort))
num("n_visits", A$meta$tb_rows, I0(A$meta$tb_rows)); num("n_wt", t1n$wt[t1n$kolom == "All cohort patients"], I0(t1n$wt[t1n$kolom == "All cohort patients"]))
num("n_scan", N_SCAN, I0(N_SCAN))
num("n1_fktp", t1n$raw[t1n$kolom == "FKTP"], I0(t1n$raw[t1n$kolom == "FKTP"])); num("n1_fkrtl", t1n$raw[t1n$kolom == "FKRTL"], I0(t1n$raw[t1n$kolom == "FKRTL"]))
num("n1_all", t1n$raw[t1n$kolom == "All cohort patients"], I0(t1n$raw[t1n$kolom == "All cohort patients"]))
num("n1_gen", t1n$raw[t1n$kolom == "General JKN population"], I0(t1n$raw[t1n$kolom == "General JKN population"]))
num("seed_year", dz$seed_year, as.character(dz$seed_year)); num("cohort_per_hh", dz$cohort_per_hh, f(dz$cohort_per_hh, 2)); num("reg_per_hh", dz$reguler_per_hh, f(dz$reguler_per_hh, 2))
num("overlap_pct", dz$overlap_pct, P1(dz$overlap_pct))
num("par_total", nrow(CHECK_PARITY), as.character(nrow(CHECK_PARITY))); num("par_same", sum(CHECK_PARITY$status == "SAME"), as.character(sum(CHECK_PARITY$status == "SAME")))
num("par_order", sum(CHECK_PARITY$status == "ORDER"), as.character(sum(CHECK_PARITY$status == "ORDER"))); num("par_diff", sum(CHECK_PARITY$status == "DIFF"), as.character(sum(CHECK_PARITY$status == "DIFF")))
num("rep_diff", sum(CHECK$status == "DIFF"), as.character(sum(CHECK$status == "DIFF")))
num("fkl15a_2017", FKL15A_EMPTY[["2017"]], P1(FKL15A_EMPTY[["2017"]])); num("fkl15a_2018", FKL15A_EMPTY[["2018"]], P1(FKL15A_EMPTY[["2018"]]))
num("mf_rows", A$mf_geo$tot, I0(A$mf_geo$tot))

## ---- RQ1: patients per year, forms, age and sex, geography ---------------------------------------------------------------------------
tr <- A$crosscheck$trend_reguler; rg <- function(y) tr$wt[tr$yr == y]
for (y in c(2015, 2018, 2019, 2020, 2021, 2022, 2023, 2024)) num(paste0("reg", substr(y, 3, 4)), rg(y), I0(rg(y)))
num("reg_fall", 100 * (rg(2019) - rg(2021)) / rg(2019), P1(100 * (rg(2019) - rg(2021)) / rg(2019)))
num("reg_gain", 100 * (rg(2024) - rg(2019)) / rg(2019), P1(100 * (rg(2024) - rg(2019)) / rg(2019)))
py <- A$prev_year_total; cy <- function(y) py$wt_pts[py$yr == y]
num("coh19", cy(2019), I0(cy(2019))); num("coh24", cy(2024), I0(cy(2024))); num("coh_ratio", cy(2019) / cy(2024), f(cy(2019) / cy(2024), 1))
sp <- A$stable_prev; sy <- function(y) sp$wt_pts[sp$yr == y]
num("stable_n", A$stable_n, I0(A$stable_n)); num("stab18", sy(2018), I0(sy(2018))); num("stab19", sy(2019), I0(sy(2019))); num("stab22", sy(2022), I0(sy(2022)))
num("new24", A$incidence$wt_new[A$incidence$yr == 2024], I0(A$incidence$wt_new[A$incidence$yr == 2024]))
st <- A$strata_patient; sg <- function(g) st$pct_w[st$grp == g]
num("a15", sg("Pulmonary TB, confirmed (A15)"), P1(sg("Pulmonary TB, confirmed (A15)"))); num("a16", sg("Pulmonary TB, clinical or unconfirmed (A16)"), P1(sg("Pulmonary TB, clinical or unconfirmed (A16)")))
num("a18", sg("Other extrapulmonary TB (A18)"), P1(sg("Other extrapulmonary TB (A18)"))); num("a19", sg("Miliary and disseminated TB (A19)"), P1(sg("Miliary and disseminated TB (A19)")))
num("a17", sg("Nervous system and meningeal TB (A17)"), P1(sg("Nervous system and meningeal TB (A17)")))
w15 <- st$weighted[st$grp == "Pulmonary TB, confirmed (A15)"]; w16 <- st$weighted[st$grp == "Pulmonary TB, clinical or unconfirmed (A16)"]
num("conf_share", 100 * w15 / (w15 + w16), P1(100 * w15 / (w15 + w16)))
tv <- function(ch, lv, col = "Overall") t1[[col]][t1$char == ch & t1$level == lv]
num("male_pat", tv("Sex", "Male"), P1(tv("Sex", "Male"))); num("male_gen", tv("Sex", "Male", "GeneralPop"), P1(tv("Sex", "Male", "GeneralPop")))
num("male_repr", tv("Sex", "Male") / tv("Sex", "Male", "GeneralPop"), f(tv("Sex", "Male") / tv("Sex", "Male", "GeneralPop"), 2))
num("mf_ratio", tv("Sex", "Male") / tv("Sex", "Female"), f(tv("Sex", "Male") / tv("Sex", "Female"), 2))
for (k in list(c("u18", "<18"), c("o60", "≥60"), c("a1839", "18-39"))) {
  num(paste0(k[1], "_pat"), tv("Age group", k[2]), P1(tv("Age group", k[2]))); num(paste0(k[1], "_gen"), tv("Age group", k[2], "GeneralPop"), P1(tv("Age group", k[2], "GeneralPop")))
}
num("a1839_repr", tv("Age group", "18-39") / tv("Age group", "18-39", "GeneralPop"), f(tv("Age group", "18-39") / tv("Age group", "18-39", "GeneralPop"), 2))
.w <- function(x, w, p) { o <- order(x); x <- x[o]; w <- w[o]; x[which(cumsum(w) / sum(w) >= p)[1]] }
.pa <- A$pt[!is.na(A$pt$age), ]
num("age_med", .w(.pa$age, .pa$w, .5), as.character(.w(.pa$age, .pa$w, .5))); num("age_q1", .w(.pa$age, .pa$w, .25), as.character(.w(.pa$age, .pa$w, .25))); num("age_q3", .w(.pa$age, .pa$w, .75), as.character(.w(.pa$age, .pa$w, .75)))
num("java_pat", tv("Island", "Java"), P1(tv("Island", "Java"))); num("java_gen", tv("Island", "Java", "GeneralPop"), P1(tv("Island", "Java", "GeneralPop")))
gp <- A$geo_prov; num("top5", sum(gp$pct[1:5]), P1(sum(gp$pct[1:5]))); num("sum_pat", A$geo_island$pct[A$geo_island$island == "Sumatra"], P1(A$geo_island$pct[A$geo_island$island == "Sumatra"]))
dp <- A$district_prev; num("dist1", dp$wt_pts[1], I0(dp$wt_pts[1])); num("dist2", dp$wt_pts[2], I0(dp$wt_pts[2])); num("dist3", dp$wt_pts[3], I0(dp$wt_pts[3]))

## ---- RQ2: use of services, stay, referral ------------------------------------------------------------------------------------------------
uy <- A$util_year; vt <- tapply(uy$wt_visits, uy$level, sum); vs <- 100 * vt / sum(vt)
num("vis_out", vs[["FKRTL Outpatient"]], P1(vs[["FKRTL Outpatient"]])); num("vis_fktp", vs[["FKTP (Primary)"]], P1(vs[["FKTP (Primary)"]])); num("vis_inp", vs[["FKRTL Inpatient"]], P1(vs[["FKRTL Inpatient"]]))
num("visits_mean", A$tx_duration_stats$mean_contacts, f(A$tx_duration_stats$mean_contacts, 1))
vr <- A$visit_rate; vg <- function(g) vr$mean_total[vr$grp == g]
num("vr_a17", vg("Nervous system and meningeal TB (A17)"), f(vg("Nervous system and meningeal TB (A17)"), 1)); num("vr_a19", vg("Miliary and disseminated TB (A19)"), f(vg("Miliary and disseminated TB (A19)"), 1))
num("vr_a15", vg("Pulmonary TB, confirmed (A15)"), f(vg("Pulmonary TB, confirmed (A15)"), 1)); num("vr_a16", vg("Pulmonary TB, clinical or unconfirmed (A16)"), f(vg("Pulmonary TB, clinical or unconfirmed (A16)"), 1))
cvg <- A$coverage; cg <- function(g) cvg$pct[cvg$grpc == g]
num("cov_both", cg("FKTP and FKRTL"), P1(cg("FKTP and FKRTL"))); num("cov_fkrtl", cg("FKRTL only"), P1(cg("FKRTL only"))); num("cov_fktp", cg("FKTP only"), P1(cg("FKTP only")))
num("ever_inp", A$hosp_overall$pct_ever_inp, P1(A$hosp_overall$pct_ever_inp)); num("ever_inp_n", A$hosp_overall$n_inp_pts_wt, I0(A$hosp_overall$n_inp_pts_wt))
num("inp_a17", vr$pct_ever_inp[vr$grp == "Nervous system and meningeal TB (A17)"], P1(vr$pct_ever_inp[vr$grp == "Nervous system and meningeal TB (A17)"]))
lo <- A$los; lg <- function(g, col) lo[[col]][lo$grp == g]
num("los_a17", lg("Nervous system and meningeal TB (A17)", "mean_los"), f(lg("Nervous system and meningeal TB (A17)", "mean_los"), 1)); num("los_a17_med", lg("Nervous system and meningeal TB (A17)", "median_los"), as.character(lg("Nervous system and meningeal TB (A17)", "median_los")))
num("los_a15", lg("Pulmonary TB, confirmed (A15)", "mean_los"), f(lg("Pulmonary TB, confirmed (A15)", "mean_los"), 1))
lc <- A$los_class; lcm <- function(k) lc$mean_los[lc$kelas_rs == k]
num("los_clsA", lcm("Hospital class A"), f(lcm("Hospital class A"), 1)); num("los_clsC", lcm("Hospital class C"), f(lcm("Hospital class C"), 1)); num("los_clsD", lcm("Hospital class D"), f(lcm("Hospital class D"), 1))
cs <- A$care_setting_total; num("gen_hosp", cs$pct[cs$setting == "General hospital"], P1(cs$pct[cs$setting == "General hospital"]))
ow <- A$ownership; ow_pub <- 100 * ow$wt[ow$owner == "Public"] / sum(ow$wt); num("pub_own", ow_pub, P1(ow_pub)); num("priv_own", 100 - ow_pub, P1(100 - ow_pub))
em <- A$emergency_year; num("igd19", em$pct_igd[em$yr == 2019], P1(em$pct_igd[em$yr == 2019])); num("igd24", em$pct_igd[em$yr == 2024], P1(em$pct_igd[em$yr == 2024]))
rr <- A$referral_rate_year; for (y in c(2018, 2020, 2023)) num(paste0("ref", substr(y, 3, 4)), rr$pct_via_fktp[rr$yr == y], P1(rr$pct_via_fktp[rr$yr == y]))
rt <- A$referrer_type; num("ref_hosp", rt$pct[rt$perujuk == "Hospital"], P1(rt$pct[rt$perujuk == "Hospital"])); num("ref_pusk", rt$pct[rt$perujuk == "Puskesmas"], P1(rt$pct[rt$perujuk == "Puskesmas"]))
rgg <- A$referral_geo; num("ref_same", 100 * rgg$same_kab / rgg$tot, P1(100 * rgg$same_kab / rgg$tot)); num("ref_cross", 100 * rgg$cross_kab / rgg$tot, P1(100 * rgg$cross_kab / rgg$tot))
num("ref_prov", 100 * rgg$cross_prov / rgg$tot, P1(100 * rgg$cross_prov / rgg$tot)); num("mf_kab", A$mf_geo$same_kab, P1(A$mf_geo$same_kab))

## ---- RQ3: continuity -----------------------------------------------------------------------------------------------------------------
ds <- A$tx_duration_stats; num("span_med", ds$median_days, I0(ds$median_days)); num("span_q1", ds$q1, I0(ds$q1)); num("span_q3", ds$q3, I0(ds$q3)); num("contacts_med", ds$median_contacts, I0(ds$median_contacts))
td <- A$tx_duration; for (i in 1:5) num(paste0("dur", i - 1), td$pct[i], P1(td$pct[i]))
num("sixm", A$completion_proxy$completion_pct, P1(A$completion_proxy$completion_pct)); num("elig_n", A$completion_proxy$n_eligible, I0(A$completion_proxy$n_eligible))
num("early", A$ltfu_proxy$early_drop_pct, P1(A$ltfu_proxy$early_drop_pct))
cb <- A$completion_by_grp; cgp <- function(g) cb$pct_sustained[cb$grp == g]
num("comp_a19", cgp("Miliary and disseminated TB (A19)"), P1(cgp("Miliary and disseminated TB (A19)"))); num("comp_a17", cgp("Nervous system and meningeal TB (A17)"), P1(cgp("Nervous system and meningeal TB (A17)")))
num("comp_a18", cgp("Other extrapulmonary TB (A18)"), P1(cgp("Other extrapulmonary TB (A18)"))); num("comp_a15", cgp("Pulmonary TB, confirmed (A15)"), P1(cgp("Pulmonary TB, confirmed (A15)")))
num("comp_a16", cgp("Pulmonary TB, clinical or unconfirmed (A16)"), P1(cgp("Pulmonary TB, clinical or unconfirmed (A16)")))
cbs <- A$completion_by_seg; num("comp_pbi", cbs$pct_sustained[cbs$pbi == "PBI (subsidised)"], P1(cbs$pct_sustained[cbs$pbi == "PBI (subsidised)"]))
num("comp_nonpbi", cbs$pct_sustained[cbs$pbi == "Non-PBI"], P1(cbs$pct_sustained[cbs$pbi == "Non-PBI"]))

## ---- RQ4: resistance, HIV, conditions, death -------------------------------------------------------------------------------------------
num("mdr_n", A$mdr$n_mdr, I0(A$mdr$n_mdr)); num("mdr_pct", A$mdr$pct, pct(A$mdr$pct, 2))
cm <- A$cost_mdr; num("mdr_med", cm$median_cost[1], I0(cm$median_cost[1])); num("nomdr_med", cm$median_cost[2], I0(cm$median_cost[2]))
num("mdr_inp", cm$pct_inp[1], P1(cm$pct_inp[1])); num("nomdr_inp", cm$pct_inp[2], P1(cm$pct_inp[2]))
num("hiv_n", A$tbhiv$n_hiv, I0(A$tbhiv$n_hiv)); num("hiv_pct", A$tbhiv$pct, pct(A$tbhiv$pct, 2)); num("hiv_wt", A$tbhiv$n_hiv_wt, I0(A$tbhiv$n_hiv_wt))
th_ <- A$tbhiv_by_grp; num("hiv_a17", th_$pct_hiv[th_$grp == "Nervous system and meningeal TB (A17)"], pct(th_$pct_hiv[th_$grp == "Nervous system and meningeal TB (A17)"], 2))
num("hiv_a16", th_$pct_hiv[th_$grp == "Pulmonary TB, clinical or unconfirmed (A16)"], pct(th_$pct_hiv[th_$grp == "Pulmonary TB, clinical or unconfirmed (A16)"], 2))
co <- A$comorbid; cop <- function(k) co$pct[co$komorbid == k]
num("cm_copd", cop("COPD and asthma (J40-47)"), P1(cop("COPD and asthma (J40-47)"))); num("cm_ht", cop("Hypertension (I10-15)"), P1(cop("Hypertension (I10-15)")))
num("cm_dm", cop("Diabetes (E10-14)"), P1(cop("Diabetes (E10-14)"))); num("cm_ca", cop("Cancer (C)"), P1(cop("Cancer (C)"))); num("cm_mal", cop("Malnutrition (E40-46)"), P1(cop("Malnutrition (E40-46)")))
num("comorb_hiv", cop("HIV/AIDS (B20-24)"), P1(cop("HIV/AIDS (B20-24)")))
cc <- A$comorbid_count; num("cm_any", 100 - cc$pct[cc$n_komorbid == "0"], P1(100 - cc$pct[cc$n_komorbid == "0"])); num("cm_3", cc$pct[cc$n_komorbid == "3+"], P1(cc$pct[cc$n_komorbid == "3+"]))
tvo <- A$tb_vs_other_year; num("other_share", 100 * sum(tvo$wt_other) / (sum(tvo$wt_other) + sum(tvo$wt_tb)), P1(100 * sum(tvo$wt_other) / (sum(tvo$wt_other) + sum(tvo$wt_tb))))
oc <- A$other_chapter; ocp <- function(k) oc$pct[oc$chap == k]
num("chap_z", ocp("Health-service contact (Z)"), P1(ocp("Health-service contact (Z)"))); num("chap_lain", ocp("Other or empty"), P1(ocp("Other or empty")))
num("chap_j", ocp("Respiratory (J)"), P1(ocp("Respiratory (J)"))); num("chap_i", ocp("Cardiovascular (I)"), P1(ocp("Cardiovascular (I)")))
num("deaths_hosp", A$mort_overall$deaths_inhosp, I0(A$mort_overall$deaths_inhosp)); num("deaths_pstv", A$mort_overall$deaths_pstv18, I0(A$mort_overall$deaths_pstv18))
mg <- A$mort_inhosp_grp; mgp <- function(g) mg$cfr_inp[mg$grp == g]
num("cfr_a17", mgp("Nervous system and meningeal TB (A17)"), P1(mgp("Nervous system and meningeal TB (A17)"))); num("cfr_a19", mgp("Miliary and disseminated TB (A19)"), P1(mgp("Miliary and disseminated TB (A19)")))
num("cfr_a15", mgp("Pulmonary TB, confirmed (A15)"), P1(mgp("Pulmonary TB, confirmed (A15)"))); num("cfr_a16", mgp("Pulmonary TB, clinical or unconfirmed (A16)"), P1(mgp("Pulmonary TB, clinical or unconfirmed (A16)")))
num("cfr_a18", mgp("Other extrapulmonary TB (A18)"), P1(mgp("Other extrapulmonary TB (A18)")))

## ---- RQ5: cost -------------------------------------------------------------------------------------------------------------------------
num("cost_tb", A$cost_split$tb_cost_bil, f(A$cost_split$tb_cost_bil, 1)); num("cost_other", A$cost_split$other_cost_bil, f(A$cost_split$other_cost_bil, 1))
num("other_ratio", A$cost_split$other_cost_bil / A$cost_split$tb_cost_bil, f(A$cost_split$other_cost_bil / A$cost_split$tb_cost_bil, 1))
cgp_ <- A$cost_group; inp_b <- sum(cgp_$total_bil_idr[cgp_$setting == "Inpatient"]); num("inp_cost_pct", 100 * inp_b / sum(cgp_$total_bil_idr), P1(100 * inp_b / sum(cgp_$total_bil_idr)))
cyr <- A$cost_year; for (y in c(2015, 2019, 2024)) num(paste0("cy", y), cyr$total_bil_idr[cyr$yr == y], f(cyr$total_bil_idr[cyr$yr == y], 1))
num("cm2022", cyr$mean_cost[cyr$yr == 2022], I0(cyr$mean_cost[cyr$yr == 2022])); num("cm2023", cyr$mean_cost[cyr$yr == 2023], I0(cyr$mean_cost[cyr$yr == 2023]))
cgi <- function(g, col) cgp_[[col]][cgp_$grp == g & cgp_$setting == "Inpatient"]
num("cg_a17_mean", cgi("Nervous system and meningeal TB (A17)", "mean_cost"), I0(cgi("Nervous system and meningeal TB (A17)", "mean_cost")))
num("cg_a17_med", cgi("Nervous system and meningeal TB (A17)", "median_cost"), I0(cgi("Nervous system and meningeal TB (A17)", "median_cost")))
num("cg_a18_mean", cgi("Other extrapulmonary TB (A18)", "mean_cost"), I0(cgi("Other extrapulmonary TB (A18)", "mean_cost"))); num("cg_a15_mean", cgi("Pulmonary TB, confirmed (A15)", "mean_cost"), I0(cgi("Pulmonary TB, confirmed (A15)", "mean_cost")))
num("cg_pulm_inp", cgi("Pulmonary TB, confirmed (A15)", "total_bil_idr") + cgi("Pulmonary TB, clinical or unconfirmed (A16)", "total_bil_idr"), f(cgi("Pulmonary TB, confirmed (A15)", "total_bil_idr") + cgi("Pulmonary TB, clinical or unconfirmed (A16)", "total_bil_idr"), 1))
om <- cgp_$median_cost[cgp_$setting == "Outpatient"]; num("out_med", min(om), paste(I0(min(om)), "to", I0(max(om))))
cbt <- A$cbg_top; resp <- sum(cbt$total_bil_idr[grepl("^Respiratory inflammation and infection", cbt$cbg)]); num("cbg_resp", 100 * resp / A$cost_split$tb_cost_bil, P1(100 * resp / A$cost_split$tb_cost_bil))
num("cbg_chronic_n", cbt$n_claims[cbt$cbg == "Other minor chronic disease"], I0(cbt$n_claims[cbt$cbg == "Other minor chronic disease"]))
pa <- A$pareto; for (k in c(1, 5, 10, 20)) num(paste0("par", k), pa$spend_share[pa$top_pct == k], P1(pa$spend_share[pa$top_pct == k]))
num("gap_total", A_parity$cost_total_bil - A$cost_total_bil, f(A_parity$cost_total_bil - A$cost_total_bil, 1))

## ---- RQ6: equity -------------------------------------------------------------------------------------------------------------------------
ri <- A$repr_index; rv <- function(ch, lv) ri$repr[ri$char == ch & ri$level == lv]
num("repr_pbpu", rv("Membership segment", "PBPU (informal self-paying)"), f(rv("Membership segment", "PBPU (informal self-paying)"), 2))
num("repr_apbn", rv("Membership segment", "PBI central-subsidised"), f(rv("Membership segment", "PBI central-subsidised"), 2))
num("repr_papua", rv("Island", "Maluku-Papua"), f(rv("Island", "Maluku-Papua"), 2)); num("repr_bali", rv("Island", "Bali-Nusa Tenggara"), f(rv("Island", "Bali-Nusa Tenggara"), 2))
.chi <- chi_rows(); num("cv_seg", .chi[["Cramer V"]][.chi$Characteristic == "Membership segment"], f(.chi[["Cramer V"]][.chi$Characteristic == "Membership segment"], 3))
spr <- A$crosscheck$served_rate_prov_reg; rpv <- function(p) spr$rate_per100k[which(spr$prov_name == p)]
for (k in list(c("rp_bali", "Bali"), c("rp_dki", "DKI Jakarta"), c("rp_gor", "Gorontalo"), c("rp_jabar", "Jawa Barat"), c("rp_kepri", "Kepulauan Riau"), c("rp_sulut", "Sulawesi Utara"),
               c("rp_papua", "Papua"), c("rp_ntb", "Nusa Tenggara Barat"), c("rp_ntt", "Nusa Tenggara Timur"))) num(k[1], rpv(k[2]), I0(rpv(k[2])))
ssg <- A$crosscheck$served_rate_seg_reg; rs <- function(s) ssg$rate_per1000[ssg$segmen == s]
num("rate_pbpu", rs("PBPU (informal self-paying)"), f(rs("PBPU (informal self-paying)"), 1)); num("rate_nw", rs("Non-worker (BP)"), f(rs("Non-worker (BP)"), 1)); num("rate_ppu", rs("PPU (formal-sector employee)"), f(rs("PPU (formal-sector employee)"), 1))
num("rate_apbn", rs("PBI central-subsidised"), f(rs("PBI central-subsidised"), 1)); num("rate_apbd", rs("PBI regional-subsidised"), f(rs("PBI regional-subsidised"), 1))
.pb <- ssg$pbi == "PBI (subsidised)"; r_pbi <- 1000 * sum(ssg$num_wt[.pb]) / sum(ssg$den_wt[.pb]); r_non <- 1000 * sum(ssg$num_wt[!.pb]) / sum(ssg$den_wt[!.pb])
num("rate_pbi", r_pbi, f(r_pbi, 1)); num("rate_nonpbi", r_non, f(r_non, 1)); num("rate_ratio", r_non / r_pbi, f(r_non / r_pbi, 1))
num("ci_served", ci_served$CI, f(ci_served$CI, 3)); num("ci_inp", ci_inp$CI, f(ci_inp$CI, 3))
es <- A$equity_segment; eg <- function(g, col) es[[col]][es$pbi == g]
num("inp_pbi", eg("PBI (subsidised)", "pct_inp"), P1(eg("PBI (subsidised)", "pct_inp"))); num("inp_nonpbi", eg("Non-PBI", "pct_inp"), P1(eg("Non-PBI", "pct_inp")))
num("cost_pbi", eg("PBI (subsidised)", "median_cost"), I0(eg("PBI (subsidised)", "median_cost"))); num("cost_nonpbi", eg("Non-PBI", "median_cost"), I0(eg("Non-PBI", "median_cost")))
ei <- A$equity_island; ek <- function(g, col) ei[[col]][ei$island == g]
num("inp_sulawesi", ek("Sulawesi", "pct_inp"), P1(ek("Sulawesi", "pct_inp"))); num("vis_java", ek("Java", "mean_visits"), f(ek("Java", "mean_visits"), 1)); num("vis_mp", ek("Maluku-Papua", "mean_visits"), f(ek("Maluku-Papua", "mean_visits"), 1))
