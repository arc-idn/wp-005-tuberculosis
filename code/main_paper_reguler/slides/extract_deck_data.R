suppressPackageStartupMessages({library(bit64); library(jsonlite)})
base <- Sys.getenv("ARC_PROJECT_DIR", ".")
A <- readRDS(file.path(base, "tb_reguler_aggregates.rds"))
H <- readRDS(file.path(base, "hh_km.rds"))

fix <- function(x) {
  if (is.data.frame(x)) { for (j in names(x)) x[[j]] <- fix(x[[j]]); return(as.data.frame(x)) }
  if (inherits(x, "integer64")) return(as.numeric(x))
  if (is.list(x)) { return(lapply(x, fix)) }
  if (is.factor(x)) return(as.character(x))
  x
}

out <- list()
keys <- c("strata_patient","prev_year_total","incidence","geo_island","geo_prov",
          "util_year","visit_rate","los","los_class","care_setting_total","ownership",
          "coverage","referral_rate_year","referrer_type","fktp_dx",
          "tx_duration","tx_duration_stats","completion_proxy","completion_by_grp",
          "completion_by_seg","completion_by_year","ltfu_proxy","mdr","tbhiv","tbhiv_by_grp",
          "mort_pstv18","mort_inhosp","mort_inhosp_grp","mort_overall","hosp_overall",
          "comorbid","comorbid_count","tb_vs_other_year","other_chapter","cost_split",
          "cost_year","cost_group","pareto","cost_total_bil","cost_mdr","stable_prev",
          "table1","table1_n","equity_segment","equity_island","ses_gradient","repr_index",
          "served_rate_prov","genpop_dist","n_tb_pts","maxdate","emergency_year","district_prev",
          "cohort_flow","meta")
for (k in keys) out[[k]] <- fix(A[[k]])
out$crosscheck_seg  <- fix(A$crosscheck$served_rate_seg_reg)
out$crosscheck_prov <- fix(A$crosscheck$served_rate_prov_reg)
out$crosscheck_cmp  <- fix(A$crosscheck$compare)
out$crosscheck_design <- fix(A$crosscheck$design)
out$hh <- list(main_hr=fix(H$main_hr), main_risk=fix(H$main_risk),
               hh_struct=fix(H$hh_struct), strat=fix(H$strat), cox_mv=fix(H$cox_mv))

write(toJSON(out, auto_unbox=TRUE, digits=8, na="null"), "deck_data.json")
cat("ok\n")
cat("n_tb_pts:", A$n_tb_pts, "\n")
cat("cohort_flow:\n"); print(fix(A$cohort_flow))
cat("tx median contacts:\n"); print(fix(A$tx_duration_stats))
cat("visit_rate:\n"); print(fix(A$visit_rate))
cat("comorbid:\n"); print(fix(A$comorbid))
cat("stable_n:", as.numeric(A$stable_n), "\n")
cat("meta tb_rows/pids:", A$meta$tb_rows, A$meta$tb_pids, "\n")
cat("los:\n"); print(fix(A$los))
cat("cost_group:\n"); print(fix(A$cost_group))
cat("mort_inhosp_grp:\n"); print(fix(A$mort_inhosp_grp))
cat("comorbid_count:\n"); print(fix(A$comorbid_count))
cat("other_chapter:\n"); print(fix(A$other_chapter))
cat("emergency:\n"); print(fix(A$emergency_year))
cat("referral_geo:\n"); print(fix(A$referral_geo))
cat("flow_levels:\n"); print(fix(A$flow_levels))
cat("mdr_year:\n"); print(fix(A$mdr_year))
