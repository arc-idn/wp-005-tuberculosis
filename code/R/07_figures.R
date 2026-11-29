# Step 7. Figures of the paper, one function per figure. Each returns the ggplot (or patchwork) that its chunk in the text prints; the
# title, the note and the source of each figure are written in its caption in the text. Reads the objects of R/05_load_objects.R and the
# chart theme of R/06_house.R; every figure also writes the numbers it shows to outputs/tables/<figure>_fig<n>.csv (the ggplot wrapper of
# R/06_house.R).

# one bar chart of weighted patients by category with the count and the share printed at the end of each bar (used by several figures)
.bar_h <- function(d, y, x, fill, lab, cols = NULL, xlab = "Patients (weighted)") {
  p <- ggplot(d, aes(.data[[x]], .data[[y]], fill = .data[[fill]])) + geom_col(width = .72) +
    geom_text(aes(label = lab), hjust = -0.05, size = 3, color = "black") +
    scale_x_continuous(labels = fmt, expand = expansion(mult = c(0, .32))) + labs(x = xlab, y = NULL) + th()
  if (!is.null(cols)) p <- p + scale_fill_manual(values = cols, guide = "none")
  p
}

# patients served per year, regular sample against the cohort file; reads A$crosscheck; writes outputs/tables/trend-samples_fig1.csv.
f_trend_samples <- function() {
  cmp <- dplyr::bind_rows(
    A$crosscheck$trend_reguler |> dplyr::transmute(yr, wt = as.numeric(wt), Sample = "Regular sample (household design)"),
    A$crosscheck$trend_cohort  |> dplyr::transmute(yr, wt = as.numeric(wt), Sample = "Cohort file (enriched, seeded in 2019)"))
  sy <- A$crosscheck$design$seed_year
  ggplot(cmp, aes(yr, wt, colour = Sample)) +
    annotate("rect", xmin = sy - 0.4, xmax = sy + 0.4, ymin = 0, ymax = Inf, fill = AMBER, alpha = .15) +
    annotate("text", x = sy, y = max(cmp$wt) * 1.07, label = "seed year: the two samples meet", size = 3, colour = "black") +
    geom_line(linewidth = 1.1) + geom_point(size = 2) +
    scale_colour_manual(values = c("Cohort file (enriched, seeded in 2019)" = AMBER, "Regular sample (household design)" = NAVY), name = NULL) +
    yrx() + scale_y_continuous(labels = fmt, limits = c(0, NA), expand = expansion(mult = c(0, .1))) +
    labs(x = NULL, y = "Patients with a TB code (weighted)") + th() + guides(colour = guide_legend(nrow = 2))
}

# cohort file: patients per year (panel A) and the stable cohort on its own scale (panel B); reads A$prev_year_total, A$stable_prev,
# A$stable_n; writes outputs/tables/cohort-year_fig1.csv and _fig2.csv.
f_cohort_year <- function() {
  pyt <- A$prev_year_total
  p1 <- ggplot(pyt, aes(yr, wt_pts)) + geom_area(fill = BLUE, alpha = .25) + geom_line(colour = NAVY, linewidth = 1.1) + geom_point(colour = NAVY, size = 2) +
    geom_text(aes(label = fmt(wt_pts)), vjust = -1.4, size = 2.8, colour = "black", check_overlap = TRUE) +
    yrx() + scale_y_continuous(labels = fmt, limits = c(0, NA), expand = expansion(mult = c(0, .16))) +
    labs(title = "All cohort patients", x = NULL, y = "Patients (weighted)") + th()
  sc <- A$stable_prev |> dplyr::filter(yr <= 2023) |> dplyr::transmute(yr, N = as.numeric(wt_pts))
  p2 <- ggplot(sc, aes(yr, N)) + geom_line(colour = AMBER, linewidth = 1.1) + geom_point(colour = AMBER, size = 2) +
    geom_text(aes(label = fmt(N)), vjust = -0.9, size = 2.8, colour = "black") +
    yrx() + scale_y_continuous(labels = fmt, limits = c(0, NA), expand = expansion(mult = c(0, .16))) +
    labs(title = paste0("Stable cohort of ", fmt(A$stable_n), " patients, observed from 2016 to 2023"), x = NULL, y = "Patients per year (weighted)") + th()
  (patchwork::free(p1) / patchwork::free(p2)) + patchwork::plot_annotation(tag_levels = "A")
}

# diagnostic groups, heaviest form per patient; reads A$strata_patient; writes outputs/tables/strata_fig1.csv.
f_strata <- function() {
  sp <- A$strata_patient |> mutate(grp = factor(grp, levels = rev(GRP_LEVELS)))
  .bar_h(sp, "grp", "weighted", "grp", paste0(fmt(sp$weighted), " (", sp$pct_w, "%)"), GRP_COLS)
}

# island of residence; reads A$geo_island; writes outputs/tables/island_fig1.csv.
f_island <- function() {
  isl <- A$geo_island |> filter(island != "Unknown") |> mutate(island = forcats::fct_reorder(island, wt_pts))
  .bar_h(isl, "island", "wt_pts", "island", paste0(fmt(isl$wt_pts), " (", isl$pct, "%)"), ISLAND_COLS)
}

# age and sex pyramid of served patients (age at first TB claim); reads A$pt; writes outputs/tables/pyramid_fig1.csv.
f_pyramid <- function() {
  ab <- A$pt |> dplyr::filter(!is.na(age), sex %in% c(1, 2)) |>
    dplyr::mutate(band = cut(age, c(-Inf, 9, 19, 29, 39, 49, 59, 69, Inf), labels = c("<10", "10-19", "20-29", "30-39", "40-49", "50-59", "60-69", "70+"))) |>
    dplyr::count(band, sex_lab, wt = w, name = "N") |> dplyr::mutate(N2 = ifelse(sex_lab == "Male", -N, N))
  ggplot(ab, aes(N2, band, fill = sex_lab)) + geom_col(width = .82) +
    scale_x_continuous(labels = function(x) fmt(abs(x))) +
    scale_fill_manual(values = c("Male" = NAVY, "Female" = RED), name = NULL) +
    labs(x = "Patients (weighted)", y = "Age group at the first TB claim") + th()
}

# visits per year by level of care; reads A$util_year; writes outputs/tables/util_fig1.csv.
f_util <- function() {
  uy <- A$util_year |> mutate(level = factor(level, levels = c("FKTP (Primary)", "FKRTL Outpatient", "FKRTL Inpatient")))
  ggplot(uy, aes(yr, wt_visits, fill = level)) + geom_area(alpha = .92, colour = "white", linewidth = .2) +
    scale_fill_manual(values = LVL_COLS, name = NULL) + yrx() +
    scale_y_continuous(labels = fmt, expand = expansion(mult = c(0, .05))) + labs(x = NULL, y = "TB visits (weighted)") + th()
}

# share of hospital visits that came by referral from primary care, 2018-2023; reads A$referral_rate_year; writes outputs/tables/refrate_fig1.csv.
f_refrate <- function() {
  rr <- A$referral_rate_year |> filter(yr >= 2018, yr <= 2023)
  ggplot(rr, aes(yr, pct_via_fktp)) + geom_col(fill = TEAL, width = .6) +
    geom_text(aes(label = paste0(pct_via_fktp, "%")), vjust = -0.4, size = 3, colour = "black") +
    scale_x_continuous(breaks = 2018:2023, labels = function(x) paste0("'", substr(x, 3, 4))) +
    scale_y_continuous(limits = c(0, 100), expand = expansion(mult = c(0, .1))) + labs(x = NULL, y = "% of hospital visits by referral from FKTP") + th()
}

# geography of the referral of inpatient episodes; reads A$referral_geo; writes outputs/tables/refgeo_fig1.csv.
f_refgeo <- function() {
  rg <- A$referral_geo
  d <- tibble::tibble(kind = c("Same district", "Another district, same province", "Another province"), n = c(rg$same_kab, rg$cross_kab, rg$cross_prov)) |>
    mutate(pct = round(100 * n / sum(n), 1), kind = factor(kind, levels = rev(kind)))
  ggplot(d, aes(pct, kind, fill = kind)) + geom_col(width = .6) +
    geom_text(aes(label = paste0(pct, "%")), hjust = -0.1, size = 3.2, colour = "black") +
    scale_fill_manual(values = c("Same district" = NAVY, "Another district, same province" = AMBER, "Another province" = RED), guide = "none") +
    scale_x_continuous(limits = c(0, 110), expand = c(0, 0)) + labs(x = "% of referred inpatient episodes", y = NULL) + th()
}

# the 12 provinces where the fewest members are registered with a facility in their own district; reads A$mf_geo_prov, A$geo_prov; writes outputs/tables/mfprov_fig1.csv.
f_mfprov <- function() {
  provref <- A$geo_prov |> dplyr::select(prov, prov_name, island) |> dplyr::distinct()
  d <- A$mf_geo_prov |> left_join(provref, by = "prov") |> filter(!is.na(prov_name)) |> arrange(pct_same_kab) |> head(12) |>
    mutate(prov_name = forcats::fct_reorder(prov_name, -pct_same_kab))
  ggplot(d, aes(pct_same_kab, prov_name)) + geom_col(fill = TEAL, width = .7) +
    geom_text(aes(label = paste0(pct_same_kab, "%")), hjust = -0.1, size = 3, colour = "black") +
    scale_x_continuous(limits = c(0, 108), expand = c(0, 0)) + labs(x = "% of members registered with a facility in the district of residence", y = NULL) + th()
}

# duration of contact; reads A$tx_duration; writes outputs/tables/duration_fig1.csv.
f_duration <- function() {
  lv <- c("Single contact (0 days)", "1-59 days", "60-179 days", "180-365 days", ">365 days")
  td <- A$tx_duration |> mutate(dur_cat = factor(dur_cat, levels = lv))
  ggplot(td, aes(dur_cat, wt_pts, fill = dur_cat)) + geom_col(width = .72) +
    geom_text(aes(label = paste0(pct, "%")), vjust = -0.4, size = 3, colour = "black") +
    scale_fill_manual(values = setNames(c(RED, ORANGE, AMBER, BLUE, NAVY), lv), guide = "none") +
    scale_y_continuous(labels = fmt, expand = expansion(mult = c(0, .12))) + labs(x = "Span between first and last TB contact", y = "Patients (weighted)") + th()
}

# share of patients with contact lasting six months or more, by diagnostic group; reads A$completion_by_grp; writes outputs/tables/completion_fig1.csv.
f_completion <- function() {
  cby <- A$completion_by_grp |> filter(n_elig >= 200) |> mutate(grp = factor(grp, levels = rev(GRP_LEVELS)))
  ggplot(cby, aes(pct_sustained, grp, fill = grp)) + geom_col(width = .68) +
    geom_text(aes(label = paste0(pct_sustained, "%")), hjust = -0.15, size = 3, colour = "black") +
    scale_fill_manual(values = GRP_COLS, guide = "none") +
    scale_x_continuous(limits = c(0, max(cby$pct_sustained) * 1.2), expand = expansion(mult = c(0, .02))) +
    labs(x = "% of eligible patients with contact lasting six months or more", y = NULL) + th()
}

# in-hospital case fatality by diagnostic group; reads A$mort_inhosp_grp; writes outputs/tables/cfr_fig1.csv.
f_cfr <- function() {
  cfr <- A$mort_inhosp_grp |> filter(!is.na(grp), n_inp >= 100) |> mutate(grp = factor(as.character(grp), levels = rev(GRP_LEVELS)))
  ggplot(cfr, aes(cfr_inp, grp, fill = grp)) + geom_col(width = .68) +
    geom_text(aes(label = paste0(cfr_inp, "%  (", scales::comma(n_inp), " episodes)")), hjust = -0.05, size = 3, colour = "black") +
    scale_fill_manual(values = GRP_COLS, guide = "none") +
    scale_x_continuous(limits = c(0, max(cfr$cfr_inp) * 1.55), expand = expansion(mult = c(0, .02))) +
    labs(x = "% of inpatient episodes that ended in death in hospital", y = NULL) + th()
}

# conditions recorded in hospital claims; reads A$comorbid; writes outputs/tables/comorbid_fig1.csv.
f_comorbid <- function() {
  co <- A$comorbid |> mutate(komorbid = forcats::fct_reorder(komorbid, pct))
  ggplot(co, aes(pct, komorbid)) + geom_col(fill = RED, width = .68) +
    geom_text(aes(label = paste0(pct, "%")), hjust = -0.15, size = 3, colour = "black") +
    scale_x_continuous(limits = c(0, max(co$pct) * 1.18), expand = expansion(mult = c(0, .02))) +
    labs(x = "% of patients with a hospital claim", y = NULL) + th()
}

# number of condition groups per patient; reads A$comorbid_count; writes outputs/tables/comocount_fig1.csv.
f_comocount <- function() {
  cc <- A$comorbid_count
  ggplot(cc, aes(n_komorbid, pct, fill = n_komorbid)) + geom_col(width = .7) +
    geom_text(aes(label = paste0(pct, "%")), vjust = -0.4, size = 3, colour = "black") +
    scale_fill_manual(values = c("0" = GREY, "1" = TEAL, "2" = AMBER, "3+" = RED), guide = "none") +
    scale_y_continuous(expand = expansion(mult = c(0, .12))) + labs(x = "Number of condition groups recorded", y = "% of patients with a hospital claim") + th()
}

# hospital visits coded TB and visits coded otherwise, same patients; reads A$tb_vs_other_year; writes outputs/tables/tb-vs-other_fig1.csv.
f_tb_vs_other <- function() {
  mvp <- A$tb_vs_other_year |> tidyr::pivot_longer(c(wt_tb, wt_other), names_to = "kind", values_to = "wt") |>
    mutate(kind = dplyr::recode(kind, wt_tb = "TB-coded visits", wt_other = "Other visits"))
  ggplot(mvp, aes(yr, wt, fill = kind)) + geom_area(alpha = .92, colour = "white", linewidth = .2) +
    scale_fill_manual(values = c("TB-coded visits" = NAVY, "Other visits" = RED), name = NULL) + yrx() +
    scale_y_continuous(labels = fmt, expand = expansion(mult = c(0, .05))) + labs(x = NULL, y = "Hospital visits (weighted)") + th()
}

# verified hospital spending on TB claims per year; reads A$cost_year; writes outputs/tables/cost-year_fig1.csv.
f_cost_year <- function() {
  cy <- A$cost_year
  ggplot(cy, aes(yr, total_bil_idr)) + geom_col(fill = NAVY, width = .7) +
    geom_text(aes(label = f(total_bil_idr, 1)), vjust = -0.5, size = 2.9, colour = "black") +
    scale_x_continuous(breaks = 2015:2024, labels = function(x) paste0("'", substr(x, 3, 4))) +
    scale_y_continuous(expand = expansion(mult = c(0, .12))) + labs(x = NULL, y = "Verified amount (IDR billion)") + th()
}

# representation index of patients against the general JKN population; reads A$repr_index; writes outputs/tables/repr_fig1.csv.
f_repr <- function() {
  ri <- A$repr_index |> filter(char %in% c("Sex", "Age group", "Membership segment", "Island")) |>
    mutate(char = factor(char, levels = c("Sex", "Age group", "Membership segment", "Island"))) |> arrange(repr) |>
    mutate(level = factor(level, levels = unique(level)))
  ggplot(ri, aes(repr, level, fill = repr >= 1)) + geom_col(width = .7) + geom_vline(xintercept = 1, linetype = "dashed", colour = GREY) +
    geom_text(aes(label = sprintf("%.2f", repr), hjust = ifelse(repr >= 1, -0.2, 1.2)), size = 2.9, colour = "black") +
    facet_wrap(~char, scales = "free_y", ncol = 2) +
    scale_fill_manual(values = c(`TRUE` = NAVY, `FALSE` = RED), guide = "none") + scale_x_continuous(expand = expansion(mult = c(.16, .16))) +
    labs(x = "Representation index (share of patients over share of the general JKN population)", y = NULL) + th(11)
}

# cumulative served rate per 100,000 members by province, regular sample; reads A$crosscheck$served_rate_prov_reg; writes outputs/tables/rate-prov_fig1.csv.
f_rate_prov <- function() {
  sr <- A$crosscheck$served_rate_prov_reg |> dplyr::filter(!is.na(prov_name) & prov_name != "Unknown") |> dplyr::mutate(prov_name = forcats::fct_reorder(prov_name, rate_per100k))
  ggplot(sr, aes(rate_per100k, prov_name, fill = island)) + geom_col(width = .74) +
    geom_text(aes(label = scales::comma(rate_per100k)), hjust = -0.1, size = 2.7, colour = "black") +
    scale_fill_manual(values = ISLAND_COLS, name = NULL) + scale_x_continuous(labels = scales::comma, expand = expansion(mult = c(0, .13))) +
    labs(x = "Patients per 100,000 members (cumulative 2015-2024)", y = NULL) + th(10)
}

# province map of the cumulative served rate; reads A$crosscheck$served_rate_prov_reg, R/arc_map.R and the boundary files in geo/; writes
# outputs/tables/prov-map_fig1.csv.
f_prov_map <- function() {
  Sys.setenv(ARC_GEO_DIR = "geo")
  source("R/arc_map.R")
  srm <- A$crosscheck$served_rate_prov_reg |> dplyr::filter(!is.na(prov_name) & prov_name != "Unknown")
  addXL("prov-map_fig1", srm)
  .m <- arc_map(srm, region = "prov_name", value = "rate_per100k", level = "province", legend = "per 100k", palette = "burden",
                collapse_papua = TRUE, write = FALSE)
  .m$plot + scale_fill_gradientn(colours = arc_palette("INF", "seq"), na.value = "grey92", name = "per 100k")
}

# cumulative served rate per 1,000 members by membership segment, regular sample; reads A$crosscheck$served_rate_seg_reg; writes outputs/tables/ses_fig1.csv.
f_ses <- function() {
  sg <- A$crosscheck$served_rate_seg_reg |> dplyr::mutate(segmen = factor(segmen, levels = segmen[order(rate_per1000)]))
  ggplot(sg, aes(rate_per1000, segmen, fill = pbi)) + geom_col(width = .66) +
    geom_text(aes(label = rate_per1000), hjust = -0.15, size = 3, colour = "black") +
    scale_fill_manual(values = c("PBI (subsidised)" = RED, "Non-PBI" = NAVY), name = NULL) + scale_x_continuous(expand = expansion(mult = c(0, .12))) +
    labs(x = "Patients per 1,000 members of the segment (cumulative 2015-2024)", y = NULL) + th()
}

# conceptual framework: the care pathway of a person with TB, what claims record at each step and what lies outside claims; reads nothing
# but the text below; writes outputs/tables/framework_fig1.csv. No arrow is estimated.
f_framework <- function() {
  wrap <- function(x, w = 17) vapply(x, function(s) paste(strwrap(s, w), collapse = "\n"), "")
  step <- c("Illness and first care seeking", "Diagnosis in primary care (FKTP) or hospital (FKRTL)", "Notification and drug supply by the national programme",
            "Treatment for six months or longer", "Outcome: cure, death, loss to follow-up")
  seen <- c("Membership segment, province, first TB-coded claim", "Primary-care and hospital claims with a TB code; referral",
            "Not recorded: first-line drugs come from the programme", "Visits, hospital stay and verified amount; span of contact",
            "Death in hospital and year of death; no outcome field")
  hyp  <- c("H1, H2, H8", "H3, H4", "H1, H5", "H5, H6, H7", "H5, H6")
  xmin <- 1 + (0:4) * 19.8; w <- 17.8
  top  <- data.frame(x0 = xmin, x1 = xmin + w, y0 = 46, y1 = 66, lab = wrap(step), tag = hyp)
  mid  <- data.frame(x0 = xmin, x1 = xmin + w, y0 = 18, y1 = 38, lab = wrap(seen))
  out  <- data.frame(x0 = 1, x1 = 99, y0 = 3, y1 = 12,
    lab = "Outside claims: people not yet diagnosed, care sought outside JKN, programme drugs and notification records, bacteriological results, treatment outcome, deaths outside hospital")
  addXL("framework_fig1", rbind(data.frame(row = "pathway", label = step), data.frame(row = "recorded in claims", label = seen), data.frame(row = "outside claims", label = out$lab)))
  sz <- 3.5
  ggplot2::ggplot() +
    ggplot2::geom_rect(data = top, ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1), fill = "white", colour = "black", linewidth = 0.5) +
    ggplot2::geom_text(data = top, ggplot2::aes(x = (x0 + x1) / 2, y = (y0 + y1) / 2, label = lab), size = sz, lineheight = 0.95, colour = "black") +
    ggplot2::geom_text(data = top, ggplot2::aes(x = (x0 + x1) / 2, y = 69.5, label = tag), size = sz, fontface = "bold", colour = ARC_INK) +
    ggplot2::geom_segment(data = top[-5, ], ggplot2::aes(x = x1, xend = x1 + 2, y = 56, yend = 56), colour = "black", linewidth = 0.5,
                          arrow = grid::arrow(length = grid::unit(2.2, "mm"), type = "closed")) +
    ggplot2::geom_segment(data = top, ggplot2::aes(x = (x0 + x1) / 2, xend = (x0 + x1) / 2, y = y0, yend = 38), colour = "black", linewidth = 0.4, linetype = "22") +
    ggplot2::geom_rect(data = mid, ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1), fill = "white", colour = "black", linewidth = 0.5) +
    ggplot2::geom_text(data = mid, ggplot2::aes(x = (x0 + x1) / 2, y = (y0 + y1) / 2, label = lab), size = sz, lineheight = 0.95, colour = "black") +
    ggplot2::geom_rect(data = out, ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1), fill = "white", colour = "black", linewidth = 0.5, linetype = "22") +
    ggplot2::geom_text(data = out, ggplot2::aes(x = (x0 + x1) / 2, y = (y0 + y1) / 2, label = vapply(lab, function(s) paste(strwrap(s, 80), collapse = "\n"), "")),
                       size = sz, lineheight = 0.95, colour = "black") +
    ggplot2::scale_x_continuous(limits = c(0, 100), expand = c(0, 0)) + ggplot2::scale_y_continuous(limits = c(0, 72), expand = c(0, 0)) +
    ggplot2::theme_void() + ggplot2::theme(plot.background = ggplot2::element_rect(fill = "white", colour = NA), plot.margin = ggplot2::margin(4, 4, 4, 4))
}
