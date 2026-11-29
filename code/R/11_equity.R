# Step 11. Concentration index of the served rate, ARC locked method (Kakwani form on the membership segments).
# Reads R/arc_equity.R and A_code$crosscheck$served_rate_seg_reg (the copy of list A that keeps the canonical Indonesian segment labels
# the method needs); writes nothing. Creates ci_served (served rate, regular sample) and ci_inp (ever hospitalised, cohort patients).
# ARC locked equity method (one method, the same in every ARC JKN report): the weights are the general JKN members of the segment
# (the denominator of the served rate), never the number of served patients.
source("R/arc_equity.R")
.sg    <- A_code$crosscheck$served_rate_seg_reg |> mutate(prop = rate_per1000 / 1000)
.r_inp <- A_code$pt |> dplyr::filter(!is.na(seg_lab)) |> group_by(segmen = seg_lab) |> summarise(r = sum(w[any_inp]) / sum(w), .groups = "drop")
.j_inp <- .sg |> select(segmen, den_wt) |> left_join(.r_inp, by = "segmen")
ci_served <- arc_ci(.sg$segmen, .sg$den_wt, .sg$prop, index = "kakwani")
ci_inp    <- arc_ci(.j_inp$segmen, .j_inp$den_wt, .j_inp$r, index = "kakwani")

# Chi-square test of the profile of the cohort patients against the general JKN population, for four characteristics; Cramér's V is the size of
# the difference. Reads A$pt and A$genpop_dist (relabelled); returns one row per characteristic.
chi_rows <- function() {
  ovmap <- c("Sex" = "sex_lab", "Age group" = "age_kat", "Membership segment" = "seg_lab", "Island" = "island")
  lapply(names(ovmap), function(ch) {
    v <- ovmap[[ch]]
    ov <- A$pt |> filter(!is.na(.data[[v]]) & !as.character(.data[[v]]) %in% c("Unknown")) |> count(level = as.character(.data[[v]]), name = "ov")
    gp <- A$genpop_dist |> filter(char == ch) |> select(level, gp = n)
    d <- inner_join(ov, gp, by = "level"); M <- as.matrix(d[, c("ov", "gp")])
    ct <- suppressWarnings(chisq.test(M)); cv <- sqrt(as.numeric(ct$statistic) / (sum(M) * (min(dim(M)) - 1)))
    data.frame(Characteristic = ch, `Cramer V` = round(cv, 3), `p value` = ifelse(ct$p.value < 0.001, "<0.001", sprintf("%.3f", ct$p.value)), check.names = FALSE)
  }) |> bind_rows()
}
