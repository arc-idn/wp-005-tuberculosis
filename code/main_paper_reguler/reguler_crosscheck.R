## ###########################################################################
## reguler_crosscheck.R — REUSABLE helper (arc-bpjs-thematic-report)
## Disease cohorts (tb/mental/dm/kia/covid) are ENRICHED INDIVIDUAL draws SEEDED
## at a frame year (TB=2019) and almost disjoint from `reguler` (~2% overlap).
## => their per-year/cumulative counts are sample-construction artifacts, NOT
##    epidemiology, EXCEPT a cross-section near the seed year.
## `reguler` is the proper 1% HOUSEHOLD sample (continuous, smooth) → use it for
## UNBIASED temporal trends, population rates, and household analyses (cluster PSTV02).
##
## reguler_crosscheck(con, icd3, cohort) returns:
##   $trend_reguler / $trend_cohort / $compare  — distinct patients/yr (raw+wt)
##   $served_rate_prov_reg / $served_rate_seg_reg — served-rate from REGULER ONLY
##       (numerator & denominator same frame — the internally-consistent rate)
##   $design — indiv/household ratio, cohort↔reguler overlap, detected seed year
## ###########################################################################
reguler_crosscheck <- function(con, icd3, cohort, years=2015:2024){
  q <- function(s) DBI::dbGetQuery(con, s)
  y0 <- min(years); y1 <- max(years)
  bare <- sub('^\\^', '', icd3)                       # 'A1[5-9]' from '^A1[5-9]'
  ## dx-match over FKL15A/16/17A/18/SDX for a fkrtl table
  m <- sprintf("(upper(\"FKL15A\") ~ '%1$s' OR upper(\"FKL16\") ~ '%1$s' OR upper(\"FKL17A\") ~ '%1$s' OR upper(\"FKL18\") ~ '%1$s' OR upper(\"SDX\") ~ '(^|[^A-Z])%2$s')",
               icd3, bare)
  trend <- function(sch) q(sprintf(
    "WITH pp AS (SELECT (\"PSTV01\"::bigint)::text pid, year::int yr, max(\"PSTV15\") w
       FROM %s.fkrtl WHERE year BETWEEN %d AND %d AND %s GROUP BY 1,2)
     SELECT yr, count(*) raw, round(sum(w)) wt FROM pp GROUP BY yr ORDER BY yr", sch, y0, y1, m))
  out <- list()
  out$trend_reguler <- trend("reguler")
  out$trend_cohort  <- trend(cohort)
  out$compare <- merge(
    transform(out$trend_reguler, sampel="Reguler (household, unbiased)"),
    transform(out$trend_cohort,  sampel="Kohort (enriched, seed)"), all=TRUE)
  ## served-rate per province — BOTH numerator & denominator from reguler (cumulative)
  num_prov <- q(sprintf(
    "WITH pp AS (SELECT (\"PSTV01\"::bigint)::text pid, max(\"PSTV09\"::int) prov, max(\"PSTV15\") w
       FROM reguler.fkrtl WHERE year BETWEEN %d AND %d AND %s GROUP BY 1)
     SELECT prov, count(*) raw, round(sum(w)) num_wt FROM pp WHERE prov IS NOT NULL GROUP BY prov", y0, y1, m))
  den_prov <- q("WITH gm AS (SELECT DISTINCT ON ((\"PSTV01\"::bigint)::text) (\"PSTV01\"::bigint)::text pid,
       \"PSTV09\"::int prov, \"PSTV15\" w FROM reguler.member ORDER BY (\"PSTV01\"::bigint)::text, member_year DESC NULLS LAST)
     SELECT prov, round(sum(w)) den_wt, count(*) den_raw FROM gm WHERE prov IS NOT NULL GROUP BY prov")
  out$served_rate_prov_reg <- merge(num_prov, den_prov, by="prov", all.x=TRUE) |>
    within({ rate_per100k <- round(num_wt/den_wt*1e5, 0) })
  out$served_rate_prov_reg <- out$served_rate_prov_reg[order(-out$served_rate_prov_reg$rate_per100k),]
  ## served-rate per segment (PSTV08) per 1000 — reguler only
  num_seg <- q(sprintf(
    "WITH pp AS (SELECT (\"PSTV01\"::bigint)::text pid, max(\"PSTV08\"::int) seg, max(\"PSTV15\") w
       FROM reguler.fkrtl WHERE year BETWEEN %d AND %d AND %s GROUP BY 1)
     SELECT seg, round(sum(w)) num_wt FROM pp WHERE seg IN (1,2,3,4,5) GROUP BY seg", y0, y1, m))
  den_seg <- q("WITH gm AS (SELECT DISTINCT ON ((\"PSTV01\"::bigint)::text) (\"PSTV01\"::bigint)::text pid,
       \"PSTV08\"::int seg, \"PSTV15\" w FROM reguler.member ORDER BY (\"PSTV01\"::bigint)::text, member_year DESC NULLS LAST)
     SELECT seg, round(sum(w)) den_wt FROM gm WHERE seg IN (1,2,3,4,5) GROUP BY seg")
  segmap <- c(`1`="Bukan Pekerja",`2`="PBI APBN",`3`="PBI APBD",`4`="PBPU (Mandiri)",`5`="PPU")
  out$served_rate_seg_reg <- merge(num_seg, den_seg, by="seg") |>
    within({ segmen <- segmap[as.character(seg)]; pbi <- ifelse(seg %in% c(2,3),"PBI (disubsidi)","Non-PBI")
             rate_per1000 <- round(num_wt/den_wt*1000, 2) })
  ## design diagnostics
  d <- q(sprintf("SELECT
    (SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) FROM reguler.member) reg_indiv,
    (SELECT count(DISTINCT (\"PSTV02\"::bigint)::text) FROM reguler.member) reg_hh,
    (SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) FROM %1$s.member) coh_indiv,
    (SELECT count(DISTINCT (\"PSTV02\"::bigint)::text) FROM %1$s.member) coh_hh", cohort))
  ov <- q(sprintf("SELECT count(*) FILTER (WHERE r.pid IS NOT NULL) ov, count(*) tot FROM
    (SELECT DISTINCT (\"PSTV01\"::bigint)::text pid FROM %s.member) t
    LEFT JOIN (SELECT DISTINCT (\"PSTV01\"::bigint)::text pid FROM reguler.member) r USING (pid)", cohort))
  seed <- q(sprintf("SELECT min(year)::int seed FROM %s.member", cohort))$seed
  out$design <- list(
    reguler_indiv=as.numeric(d$reg_indiv), reguler_hh=as.numeric(d$reg_hh),
    reguler_per_hh=round(as.numeric(d$reg_indiv)/as.numeric(d$reg_hh),2),
    cohort_indiv=as.numeric(d$coh_indiv), cohort_hh=as.numeric(d$coh_hh),
    cohort_per_hh=round(as.numeric(d$coh_indiv)/as.numeric(d$coh_hh),2),
    overlap_pct=round(100*as.numeric(ov$ov)/as.numeric(ov$tot),1), seed_year=seed)
  out
}
