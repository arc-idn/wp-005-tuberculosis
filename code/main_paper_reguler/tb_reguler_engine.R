## ###########################################################################
## ARC7.5 — Tuberkulosis dalam JKN (Data Sampel BPJS Kesehatan 2015–2024)
## ENGINE: build ONE indexed TEMP table of the TB visit universe, then run
## all aggregations fast. Saves bundle RDS for the house-style RMD.
## Adapted from the validated ARC9.3 Mental engine (same CORE pipeline).
## Source: the BPJS Kesehatan sample database (BPJS_DB_NAME) schema `tb` (loaded 1:1 from Nesting/TB RDS).
## Case definition: ICD-10 A15–A19 (TB AKTIF). B90 (sekuele) & kode skrining
## (Z20.1/R76.1/Z03) DIKECUALIKAN dari denominator TB-aktif. Flag: U8x (penanda
## resistansi antibiotik — proxy bising/upper-bound, BUKAN RR/MDR tervalidasi),
## B20-24 (HIV). Weighted by PSTV15. Codebook-correct PSTV.
## DEPENDENSI lintas-skema: kolom General-Pop / Pilar I memakai schema `reguler`
## (genm) — pastikan reguler.member ada sebelum run.
## SWAP points vs template: schema tb, 4 FKTP year-tables, TB ICD regex,
##   TB diagnostic subgroups (anatomi/keparahan), TB encounter typology,
##   F-pillar = treatment cascade/LTFU/MDR/TB-HIV/outcome (bukan FUH/readmit).
## ###########################################################################
suppressPackageStartupMessages({
  library(DBI); library(RPostgres); library(dplyr); library(tidyr); library(lubridate); library(bit64)
})
OUT <- Sys.getenv("ARC_LOCAL_DIR", "."); LOG <- file.path(OUT,"engine.log")
lg <- function(...) { cat(sprintf("[%s] ", format(Sys.time(),"%H:%M:%S")), ..., "\n", file=LOG, append=TRUE);
                      cat(sprintf("[%s] ", format(Sys.time(),"%H:%M:%S")), ..., "\n") }
cat("", file=LOG)
con <- dbConnect(RPostgres::Postgres(),
                 dbname=Sys.getenv("BPJS_DB_NAME"), host=Sys.getenv("BPJS_DB_HOST"),
                 port=as.integer(Sys.getenv("BPJS_DB_PORT")), user=Sys.getenv("BPJS_DB_USER"),
                 password=Sys.getenv("BPJS_DB_PASSWORD"))
q  <- function(sql) dbGetQuery(con, sql)
ex <- function(sql) dbExecute(con, sql)
lg("connected to the BPJS Kesehatan sample database (BPJS_DB_NAME) / schema REGULER (TB analysis)")

## ---- SQL fragments : TB ICD set ---------------------------------------------
## Captured 3-char code = TB AKTIF (A15–A19) ONLY. Sekuele TB (B90) dikecualikan
## (penyakit inaktif/pasca-TB → bukan beban TB aktif; dapat jadi edisi terpisah).
fc <- function(col) sprintf("CASE WHEN upper(left(trim(%s),3)) ~ '^A1[5-9]' THEN upper(left(trim(%s),3)) END", col, col)
FCODE_FKTP  <- fc('"FKP15"')

## TB encounter = TB code in masuk / primer / sekunder (SDX). (Tidak ada poli
## khusus TB seperti RSJ; TB dilayani di poli paru/penyakit dalam.)
MASUK_TB  <- "(upper(left(trim(\"FKL15A\"),3)) ~ '^A1[5-9]' OR upper(left(trim(\"FKL16\"),3)) ~ '^A1[5-9]')"
PRIMER_TB <- "(upper(left(trim(\"FKL17A\"),3)) ~ '^A1[5-9]' OR upper(left(trim(\"FKL18\"),3)) ~ '^A1[5-9]')"
SDX_TB    <- "(upper(\"SDX\") ~ '(^|[^A-Z])A1[5-9]')"
FCODE_BROAD <- sprintf("COALESCE(%s,%s,%s,%s, upper(substring(upper(\"SDX\") from 'A1[5-9]')))",
                       fc('"FKL15A"'), fc('"FKL17A"'), fc('"FKL16"'), fc('"FKL18"'))
TB_FKRTL  <- sprintf("(%s OR %s OR %s)", MASUK_TB, PRIMER_TB, SDX_TB)
## drug-resistance & HIV co-infection markers (any dx field / SDX)
MDR_FLAG  <- "(upper(\"FKL15A\") ~ '^U8' OR upper(\"FKL16\") ~ '^U8' OR upper(\"FKL17A\") ~ '^U8' OR upper(\"FKL18\") ~ '^U8' OR upper(\"SDX\") ~ '(^|[^A-Z])U8')"
HIV_FLAG  <- "(upper(\"FKL15A\") ~ '^B2[0-4]' OR upper(\"FKL16\") ~ '^B2[0-4]' OR upper(\"FKL17A\") ~ '^B2[0-4]' OR upper(\"FKL18\") ~ '^B2[0-4]' OR upper(\"SDX\") ~ '(^|[^A-Z])B2[0-4]')"

## TB encounter typology by coding source (teaches FKL15A vs FKL17A gotcha)
VTYPE <- sprintf("CASE WHEN %s THEN 'TB: diagnosis masuk (klinis)'
   WHEN %s THEN 'TB: hanya primer (administratif)'
   WHEN %s THEN 'TB: komorbid sekunder (SDX)' END", MASUK_TB, PRIMER_TB, SDX_TB)

## TB diagnostic subgroups (anatomi + keparahan klinis). Priority (paling berat dulu):
## SSP/meningitis (A17) > Milier/diseminata (A19) > Ekstraparu lain (A18) >
## Paru terkonfirmasi (A15) > Paru klinis/tak-terkonfirmasi (A16) > Sekuele (B90).
grank <- function(code) sprintf("CASE
    WHEN %1$s = 'A17' THEN 1 WHEN %1$s = 'A19' THEN 2 WHEN %1$s = 'A18' THEN 3
    WHEN %1$s = 'A15' THEN 4 WHEN %1$s = 'A16' THEN 5 ELSE 6 END", code)
RANK_LAB <- c("TB SSP / Meningitis (A17)","TB Milier / Diseminata (A19)","TB Ekstraparu lain (A18)",
              "TB Paru terkonfirmasi (A15)","TB Paru klinis/tak terkonfirmasi (A16)","Lainnya")
glab <- function(r) ifelse(!is.na(r) & r>=1 & r<=6, RANK_LAB[r], "Lainnya")

## ===========================================================================
## BUILD indexed temp table of the TB visit universe (once) ==================
## ===========================================================================
lg("building temp table tbv ...")
ex("DROP TABLE IF EXISTS tbv")
## FKRTL block (carries dx fields, cost, mdr/hiv flags, typology)
fkrtl_sel <- sprintf("
  SELECT (\"PSTV01\"::bigint)::text pid, \"PSTV15\"::numeric w, \"PSTV05\"::int sex,
         \"PSTV03\"::date birth, \"PSTV08\"::int seg, \"PSTV07\"::int kelas,
         \"PSTV09\"::int prov, \"PSTV10\"::int kab, \"PSTV18\"::int dyear, year::int yr, 'FKRTL' src,
         CASE WHEN \"FKL10\"=2 THEN 'fkrtl_inp' ELSE 'fkrtl_out' END lvl,
         \"FKL03\"::date d, \"FKL04\"::date dis,
         CASE WHEN \"FKL47\">0 THEN \"FKL47\"::numeric END cost, \"FKL14\"::int fkl14,
         \"FKL07\"::int own, \"FKL09\"::int htype, \"FKL11\"::int poli, upper(trim(\"FKL19A\")) cbg,
         %s code, %s vtype, (%s OR %s) tb_strict, (%s)::int mdr, (%s)::int hiv
  FROM reguler.fkrtl WHERE year BETWEEN 2015 AND 2024 AND %s",
  FCODE_BROAD, VTYPE, MASUK_TB, PRIMER_TB, MDR_FLAG, HIV_FLAG, TB_FKRTL)
## four FKTP year-tables (tb cohort split 2015_2021 / 2022 / 2023 / 2024); same column order
fktp_tables <- c("fktp_2015_2016","fktp_2017_2018","fktp_2019_2020","fktp_2021","fktp_2022","fktp_2023","fktp_2024")
fktp_sel <- paste(sprintf("
  SELECT (\"PSTV01\"::bigint)::text, \"PSTV15\"::numeric, \"PSTV05\"::int, \"PSTV03\"::date,
         \"PSTV08\"::int, \"PSTV07\"::int, \"PSTV09\"::int, \"PSTV10\"::int, NULL::int,
         EXTRACT(YEAR FROM date_kap)::int, 'FKTP', 'fktp', date_kap::date, date_kap::date,
         NULL::numeric, NULL::int, NULL::int, NULL::int, NULL::int, NULL::text,
         %s, 'TB: layanan primer (FKTP)', true, 0, 0
  FROM reguler.%s WHERE EXTRACT(YEAR FROM date_kap) BETWEEN 2015 AND 2024 AND %s IS NOT NULL",
  FCODE_FKTP, fktp_tables, FCODE_FKTP), collapse="\n  UNION ALL")
ex(sprintf("CREATE TEMP TABLE tbv AS WITH u AS (%s\n  UNION ALL%s\n) SELECT u.*, %s grank FROM u",
  fkrtl_sel, fktp_sel, grank("code")))
ex("CREATE INDEX ON tbv(pid)"); ex("CREATE INDEX ON tbv(pid,d)"); ex("ANALYZE tbv")
ntb <- q("SELECT count(*) n, count(DISTINCT pid) p FROM tbv")
lg("tbv rows:", as.character(ntb$n), " distinct pid:", as.character(ntb$p))
ex("DROP TABLE IF EXISTS tbpid"); ex("CREATE TEMP TABLE tbpid AS SELECT DISTINCT pid FROM tbv")
ex("CREATE INDEX ON tbpid(pid)"); ex("ANALYZE tbpid")
## Materialize ALL claims of TB patients ONCE (reguler.fkrtl holds the whole population,
## scanning it 6.7GB per query is slow). Per-TB-patient pillars then read this small table.
lg("materializing tbpat_fkrtl (all FKRTL claims of TB patients) ...")
ex("DROP TABLE IF EXISTS tbpat_fkrtl")
ex("CREATE TEMP TABLE tbpat_fkrtl AS SELECT f.* FROM reguler.fkrtl f
    JOIN tbpid p ON (f.\"PSTV01\"::bigint)::text=p.pid WHERE f.year BETWEEN 2015 AND 2024")
ex("ANALYZE tbpat_fkrtl")
nclaims <- q("SELECT count(*) n FROM tbpat_fkrtl")
lg("tbpat_fkrtl rows:", as.character(nclaims$n))

A <- list()
A$meta <- list(built=as.character(Sys.time()), source="the BPJS Kesehatan sample database (BPJS_DB_NAME) schema REGULER (sampel universal/household 1%) — TB A15-19",
  case_def="Kunjungan TB = ICD-10 A15-A19 (TB AKTIF) di diagnosis masuk/primer/sekunder (FKL15A/17A/16/18/SDX); FKTP: FKP15. Sekuele (B90) & skrining (Z20.1/R76.1/Z03) dikecualikan. Flag: U8x (penanda resistansi antibiotik = proxy bising/upper-bound), B20-24 (HIV).",
  years="2015-2024", weight="PSTV15 (proyeksi nasional)", rank_lab=RANK_LAB,
  tb_rows=as.numeric(ntb$n), tb_pids=as.numeric(ntb$p))

## ---- LAYER 0 cohort flow ----------------------------------------------------
lg("L0 cohort flow")
## In REGULER, the tables hold the whole 1% population. "member_cohort" = ALL reguler
## members (the population denominator); analytic_cohort = members with >=1 active-TB claim.
A$cohort_flow <- q("SELECT
  (SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) FROM reguler.member) member_cohort,
  (SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) FROM reguler.member) any_fkrtl_claim,
  (SELECT count(DISTINCT pid) FROM tbv WHERE src='FKRTL') fkrtl_tb_pts,
  (SELECT count(DISTINCT pid) FROM tbv WHERE src='FKTP')  fktp_tb_pts,
  (SELECT count(*) FROM tbpid) analytic_cohort")

## ---- PATIENT-LEVEL backbone -------------------------------------------------
lg("patient backbone")
pt <- q("SELECT pid, max(w) w, max(sex) sex, min(birth) birth, max(seg) seg, max(kelas) kelas,
  max(prov) prov, max(kab) kab, max(dyear) dyear, min(yr) first_yr, max(yr) last_yr,
  min(d) first_d, max(COALESCE(dis,d)) last_d,
  count(*) FILTER (WHERE lvl='fktp') n_fktp,
  count(*) FILTER (WHERE lvl='fkrtl_out') n_rjtl,
  count(*) FILTER (WHERE lvl='fkrtl_inp') n_ritl,
  max(mdr) ever_mdr, max(hiv) ever_hiv,
  sum(cost) total_cost, min(grank) primary_rank
  FROM tbv GROUP BY pid")
lg("patients:", nrow(pt))
pt <- pt |> mutate(grp=factor(glab(primary_rank),levels=RANK_LAB),
  age=first_yr-year(birth), age=ifelse(age<0|age>110,NA,age),
  age_kat=cut(age,c(-Inf,17,39,59,Inf),labels=c("<18","18–39","40–59","≥60")),
  sex_lab=recode(sex,`1`="Laki-laki",`2`="Perempuan",.default="Tidak diketahui"),
  seg_lab=recode(seg,`1`="Bukan Pekerja",`2`="PBI APBN",`3`="PBI APBD",`4`="PBPU (Mandiri)",`5`="PPU",.default="Missing"),
  pbi=case_when(seg %in% c(2,3)~"PBI (Disubsidi)", seg %in% c(1,4,5)~"Non-PBI", TRUE~"Missing"),
  kelas_lab=recode(kelas,`1`="Kelas I",`2`="Kelas II",`3`="Kelas III",.default="Missing"),
  visits_total=coalesce(n_fktp,0L)+coalesce(n_rjtl,0L)+coalesce(n_ritl,0L),
  any_inp=n_ritl>0, any_fktp=n_fktp>0, any_fkrtl=(n_rjtl+n_ritl)>0,
  span_days=as.numeric(last_d-first_d))
A$pt <- pt
A$strata_patient <- pt |> count(grp,wt=w,name="weighted") |>
  left_join(count(pt,grp,name="raw"),by="grp") |>
  mutate(pct_w=round(100*weighted/sum(weighted),1)) |> arrange(desc(weighted))

## ---- PILLAR A prevalence / incidence / geo ----------------------------------
lg("PA prevalence/incidence/geo")
A$prev_year <- q("WITH vr AS (SELECT pid, max(w) w, yr, min(grank) grank FROM tbv GROUP BY pid, yr)
  SELECT yr, grank, count(*) raw_pts, round(sum(w)) wt_pts FROM vr GROUP BY yr,grank ORDER BY yr,grank") |>
  mutate(grp=factor(glab(grank),levels=RANK_LAB))
A$prev_year_total <- A$prev_year |> group_by(yr) |>
  summarise(raw_pts=sum(raw_pts), wt_pts=sum(wt_pts), .groups="drop")
A$incidence <- pt |> filter(first_yr>=2016) |> count(first_yr,wt=w,name="wt_new") |>
  left_join(count(filter(pt,first_yr>=2016),first_yr,name="raw_new"),by="first_yr") |> rename(yr=first_yr)
prov_lu <- tibble::tribble(~prov,~prov_name,~island,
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
A$geo_prov <- pt |> count(prov,wt=w,name="wt_pts") |> left_join(count(pt,prov,name="raw_pts"),by="prov") |>
  left_join(prov_lu,by="prov") |> mutate(prov_name=coalesce(prov_name,"Tidak diketahui"),
  island=coalesce(island,"Tidak diketahui"), pct=round(100*wt_pts/sum(wt_pts),1)) |> arrange(desc(wt_pts))
A$geo_island <- A$geo_prov |> group_by(island) |>
  summarise(wt_pts=sum(wt_pts),raw_pts=sum(raw_pts),.groups="drop") |>
  mutate(pct=round(100*wt_pts/sum(wt_pts),1)) |> arrange(desc(wt_pts))
A$district_prev <- pt |> filter(!is.na(kab)) |> count(kab, wt=w, name="wt_pts") |>
  left_join(count(filter(pt,!is.na(kab)),kab,name="raw_pts"),by="kab") |> arrange(desc(wt_pts))

## ---- PILLAR B/C utilization / LOS / setting ---------------------------------
lg("PBC utilization/LOS")
A$util_year <- q("SELECT yr, lvl, count(*) raw_visits, round(sum(w)) wt_visits FROM tbv GROUP BY yr,lvl ORDER BY yr,lvl") |>
  mutate(level=recode(lvl, fktp="FKTP (Primer)", fkrtl_out="FKRTL Rawat Jalan", fkrtl_inp="FKRTL Rawat Inap"))
A$visit_rate <- pt |> group_by(grp) |>
  summarise(n_pts=n(), mean_fktp=round(mean(n_fktp),1), mean_rjtl=round(mean(n_rjtl),1),
    mean_ritl=round(mean(n_ritl),2), mean_total=round(mean(visits_total),1),
    pct_ever_inp=round(100*mean(any_inp),1), .groups="drop") |> arrange(desc(n_pts))
A$los <- q("SELECT grank, count(*) n_inp, round(avg(los)::numeric,1) mean_los,
  percentile_cont(0.5) WITHIN GROUP (ORDER BY los) median_los,
  percentile_cont(0.25) WITHIN GROUP (ORDER BY los) q1,
  percentile_cont(0.75) WITHIN GROUP (ORDER BY los) q3
  FROM (SELECT grank,(dis-d) los FROM tbv WHERE lvl='fkrtl_inp' AND tb_strict AND dis IS NOT NULL AND d IS NOT NULL
        AND (dis-d) BETWEEN 0 AND 365) z GROUP BY grank ORDER BY grank") |>
  mutate(grp=factor(glab(grank),levels=RANK_LAB))
A$los_class <- q("SELECT kelas_rs, count(*) n_inp, round(avg(los)::numeric,1) mean_los,
  percentile_cont(0.5) WITHIN GROUP (ORDER BY los) median_los,
  percentile_cont(0.25) WITHIN GROUP (ORDER BY los) q1, percentile_cont(0.75) WITHIN GROUP (ORDER BY los) q3
  FROM (SELECT CASE WHEN htype IN (1,5,9) THEN 'RS Kelas A' WHEN htype IN (2,6,10) THEN 'RS Kelas B'
      WHEN htype IN (3,7,11) THEN 'RS Kelas C' WHEN htype IN (4,8,12) THEN 'RS Kelas D'
      WHEN htype=25 THEN 'Klinik' WHEN htype IN (13,14,15,16,17,18,19,20,21,22,23,24,26) THEN 'RS Khusus'
      ELSE 'Lainnya/Missing' END kelas_rs,
      (dis-d) los FROM tbv WHERE lvl='fkrtl_inp' AND tb_strict AND dis IS NOT NULL AND d IS NOT NULL AND (dis-d) BETWEEN 0 AND 365) z
  GROUP BY kelas_rs ORDER BY n_inp DESC")
A$care_setting_year <- q("SELECT yr, htype, count(*) raw, round(sum(w)) wt FROM tbv
  WHERE src='FKRTL' GROUP BY yr,htype") |>
  mutate(setting=case_when(htype==25~"Klinik", htype %in% c(1:12)~"RS Umum",
    htype %in% c(13:24,26)~"RS Khusus", TRUE~"Lainnya")) |>
  group_by(yr,setting) |> summarise(raw=sum(raw), wt=sum(wt), .groups="drop")
A$care_setting_total <- A$care_setting_year |> group_by(setting) |>
  summarise(wt=sum(wt), .groups="drop") |> mutate(pct=round(100*wt/sum(wt),1)) |> arrange(desc(wt))
A$ownership <- q("SELECT CASE WHEN own=9 THEN 'Swasta' WHEN own BETWEEN 1 AND 8 THEN 'Publik' ELSE 'Lainnya' END owner,
  count(*) raw, round(sum(w)) wt FROM tbv WHERE src='FKRTL' GROUP BY 1 ORDER BY wt DESC")
A$emergency_year <- q("SELECT yr, count(*) FILTER(WHERE poli IN (7,14)) raw_igd, count(*) tot_fkrtl,
  round(sum(w) FILTER(WHERE poli IN (7,14))) wt_igd
  FROM tbv WHERE src='FKRTL' GROUP BY yr ORDER BY yr") |>
  mutate(pct_igd=round(100*raw_igd/tot_fkrtl,1))

## ---- PILLAR B FKTP + coverage -----------------------------------------------
lg("PB FKTP/coverage")
A$fktp_dx <- q("SELECT grank, count(*) raw, round(sum(w)) wt FROM tbv WHERE src='FKTP' GROUP BY grank ORDER BY wt DESC") |>
  mutate(grp=factor(glab(grank),levels=RANK_LAB))
A$fktp_year <- q("SELECT yr, count(*) raw, round(sum(w)) wt FROM tbv WHERE src='FKTP' GROUP BY yr ORDER BY yr")
ptc <- pt |> mutate(grpc=case_when(any_fktp & any_fkrtl~"FKTP + FKRTL", any_fktp & !any_fkrtl~"FKTP saja",
                                   !any_fktp & any_fkrtl~"FKRTL saja", TRUE~"Lainnya"))
A$coverage <- ptc |> count(grpc, wt=w, name="wt") |>
  left_join(count(ptc, grpc, name="raw"), by="grpc") |>
  mutate(pct=round(100*wt/sum(wt),1)) |> arrange(desc(wt))

## ---- PILLAR D Inter referral & connectivity ---------------------------------
lg("PD referral")
## restricted to TB encounters (reguler holds everyone) via TB_FKRTL filter
A$referral_rate_year <- q(sprintf("SELECT year::int yr,
   round(100.0*count(*) FILTER(WHERE \"FKP02\" IS NOT NULL AND trim(\"FKP02\")<>'')/count(*),1) pct_via_fktp
   FROM tbpat_fkrtl WHERE year BETWEEN 2015 AND 2024 AND %s GROUP BY yr ORDER BY yr", TB_FKRTL))
A$referrer_type <- q(sprintf("SELECT \"FKL28\"::int code, count(*) raw FROM tbpat_fkrtl
   WHERE year BETWEEN 2015 AND 2024 AND \"FKL10\"=2 AND %s AND \"FKL28\" IS NOT NULL AND \"FKL28\"<>98 GROUP BY 1 ORDER BY raw DESC", TB_FKRTL)) |>
  mutate(perujuk=recode(code,`1`="Puskesmas",`2`="Rumah Sakit",`3`="Klinik Pratama",`4`="Dokter Umum",
    `5`="Klinik Utama",`6`="Apotik",`7`="Dokter Gigi",`8`="Laboratorium",`9`="Pemerintah", .default="Lainnya"),
    pct=round(100*raw/sum(raw),1))
A$referral_geo <- q(sprintf("SELECT
   count(*) FILTER(WHERE \"FKL05\"=\"FKL25\" AND \"FKL06\"=\"FKL26\") same_kab,
   count(*) FILTER(WHERE \"FKL05\"=\"FKL25\" AND \"FKL06\"<>\"FKL26\") cross_kab,
   count(*) FILTER(WHERE \"FKL05\"<>\"FKL25\") cross_prov, count(*) tot
   FROM tbpat_fkrtl WHERE year BETWEEN 2015 AND 2024 AND \"FKL10\"=2 AND %s AND \"FKL25\" IS NOT NULL AND \"FKL25\"<>98", TB_FKRTL))
A$flow_levels <- q("WITH p AS (SELECT pid, bool_or(src='FKTP') f_fktp,
     bool_or(lvl='fkrtl_out') f_rjtl, bool_or(lvl='fkrtl_inp') f_ritl FROM tbv GROUP BY pid)
   SELECT count(*) n_pts, count(*) FILTER(WHERE f_fktp) ever_fktp,
     count(*) FILTER(WHERE f_rjtl) ever_rjtl, count(*) FILTER(WHERE f_ritl) ever_ritl,
     count(*) FILTER(WHERE f_fktp AND NOT f_rjtl AND NOT f_ritl) fktp_only FROM p")

## ---- PILLAR E member-faskes geography ---------------------------------------
lg("PE member-faskes geo")
## restricted to TB patients (reguler.member holds everyone)
A$mf_geo <- q("SELECT count(*) tot,
   round(100.0*count(*) FILTER(WHERE \"PSTV09\"=\"PSTV13\")/count(*),1) same_prov,
   round(100.0*count(*) FILTER(WHERE \"PSTV10\"=\"PSTV14\")/count(*),1) same_kab
   FROM reguler.member WHERE \"PSTV09\" IS NOT NULL AND \"PSTV13\" IS NOT NULL
   AND (\"PSTV01\"::bigint)::text IN (SELECT pid FROM tbpid)")
A$mf_geo_prov <- q("SELECT \"PSTV09\"::int prov, count(*) members,
   round(100.0*count(*) FILTER(WHERE \"PSTV10\"=\"PSTV14\")/count(*),1) pct_same_kab
   FROM reguler.member WHERE \"PSTV09\" IS NOT NULL AND \"PSTV13\" IS NOT NULL
   AND (\"PSTV01\"::bigint)::text IN (SELECT pid FROM tbpid) GROUP BY 1 HAVING count(*)>=30")

## ===========================================================================
## PILLAR F — TB treatment cascade, continuity, LTFU, MDR, TB-HIV, outcome ====
## (replaces the mental FUH/readmission F-pillar) ============================
## ===========================================================================
lg("PF cascade / duration")
MAXDATE <- as.Date(q("SELECT max(GREATEST(d, COALESCE(dis,d)))::text md FROM tbv")$md)
A$maxdate <- as.character(MAXDATE)
## Treatment-duration distribution (span first->last TB contact, per patient).
## Standard short-course TB Rx = 6 months (~180d); MDR up to 18-24 months.
durdf <- pt |> mutate(
  dur_cat=cut(span_days, c(-Inf,1,59,179,365,Inf),
    labels=c("Kontak tunggal (0 hari)","1–59 hari","60–179 hari","180–365 hari",">365 hari")))
A$tx_duration <- durdf |> count(dur_cat, wt=w, name="wt_pts") |>
  left_join(count(durdf, dur_cat, name="raw_pts"), by="dur_cat") |>
  mutate(pct=round(100*wt_pts/sum(wt_pts),1))
A$tx_duration_stats <- pt |> summarise(
  median_days=round(median(span_days,na.rm=TRUE)),
  q1=round(quantile(span_days,.25,na.rm=TRUE)), q3=round(quantile(span_days,.75,na.rm=TRUE)),
  mean_contacts=round(mean(visits_total),1), median_contacts=median(visits_total))
## Completion proxy (sustained engagement >=168d / ~6 months) among patients with
## >=168d of potential follow-up after first contact (avoid right-censoring bias).
elig <- pt |> filter(first_d <= MAXDATE - 168)
A$completion_proxy <- list(
  n_eligible=nrow(elig), n_eligible_wt=round(sum(elig$w)),
  completed=sum(elig$span_days>=168, na.rm=TRUE), completed_wt=round(sum(elig$w[elig$span_days>=168], na.rm=TRUE)),
  completion_pct=round(100*sum(elig$w[elig$span_days>=168], na.rm=TRUE)/sum(elig$w),1))
A$completion_by_grp <- elig |> group_by(grp=as.character(grp)) |>
  summarise(n_elig=n(), pct_sustained=round(100*weighted.mean(span_days>=168, w, na.rm=TRUE),1), .groups="drop") |>
  arrange(desc(n_elig))
A$completion_by_seg <- elig |> filter(pbi!="Missing") |> group_by(pbi) |>
  summarise(n_elig=n(), pct_sustained=round(100*weighted.mean(span_days>=168, w, na.rm=TRUE),1), .groups="drop")
A$completion_by_year <- elig |> group_by(first_yr) |>
  summarise(n_elig=n(), pct_sustained=round(100*weighted.mean(span_days>=168, w, na.rm=TRUE),1), .groups="drop") |>
  filter(first_yr>=2016) |> rename(yr=first_yr)
## LTFU proxy: among eligible (>=168d potential follow-up), patients whose
## engagement ended early (<60d span) with only 1-2 contacts = possible LTFU/
## non-completion. (Proxy only — BPJS has no formal outcome field.)
A$ltfu_proxy <- list(
  n_eligible=nrow(elig), n_eligible_wt=round(sum(elig$w)),
  early_drop=sum(elig$span_days<60 & elig$visits_total<=2, na.rm=TRUE),
  early_drop_wt=round(sum(elig$w[elig$span_days<60 & elig$visits_total<=2], na.rm=TRUE)),
  early_drop_pct=round(100*sum(elig$w[elig$span_days<60 & elig$visits_total<=2], na.rm=TRUE)/sum(elig$w),1))

lg("PF MDR / TB-HIV")
## MDR/RR-TB: patients with any U8x resistance marker co-occurring with TB
A$mdr <- list(
  n_mdr=sum(pt$ever_mdr>0,na.rm=TRUE), n_mdr_wt=round(sum(pt$w[which(pt$ever_mdr>0)])),
  pct=round(100*sum(pt$w[which(pt$ever_mdr>0)])/sum(pt$w),2))
A$mdr_year <- q("WITH p AS (SELECT pid, min(yr) FILTER(WHERE mdr=1) fy FROM tbv GROUP BY pid)
  SELECT fy yr, count(*) n_mdr FROM p WHERE fy IS NOT NULL GROUP BY fy ORDER BY fy")
## special-drug (FKL44-46) claims among TB patients — supplementary MDR/2nd-line signal
A$special_drug <- q("SELECT count(*) n_claims, count(DISTINCT (\"PSTV01\"::bigint)::text) n_pts
  FROM tbpat_fkrtl f JOIN tbpid p ON (f.\"PSTV01\"::bigint)::text=p.pid
  WHERE f.year BETWEEN 2015 AND 2024 AND f.\"FKL44\" IS NOT NULL AND trim(f.\"FKL44\")<>''")
## TB-HIV co-infection
A$tbhiv <- list(
  n_hiv=sum(pt$ever_hiv>0,na.rm=TRUE), n_hiv_wt=round(sum(pt$w[which(pt$ever_hiv>0)])),
  pct=round(100*sum(pt$w[which(pt$ever_hiv>0)])/sum(pt$w),2))
A$tbhiv_by_grp <- pt |> group_by(grp=as.character(grp)) |>
  summarise(n_pts=n(), pct_hiv=round(100*weighted.mean(ever_hiv>0, w, na.rm=TRUE),2), .groups="drop") |> arrange(desc(pct_hiv))

lg("PF outcome: mortality + hospitalization")
A$mort_pstv18 <- pt |> filter(!is.na(dyear)) |> count(dyear,wt=w,name="wt_deaths") |>
  left_join(count(filter(pt,!is.na(dyear)),dyear,name="raw_deaths"),by="dyear")
A$mort_inhosp <- q("SELECT yr, count(*) raw_deaths, round(sum(w)) wt_deaths FROM tbv
  WHERE src='FKRTL' AND fkl14=3 GROUP BY yr ORDER BY yr")
A$mort_inhosp_grp <- q("SELECT grank, count(*) FILTER(WHERE fkl14=3) raw_deaths, count(*) FILTER(WHERE lvl='fkrtl_inp') n_inp
  FROM tbv WHERE src='FKRTL' AND tb_strict GROUP BY grank ORDER BY grank") |>
  mutate(grp=factor(glab(grank),levels=RANK_LAB), cfr_inp=round(100*raw_deaths/pmax(n_inp,1),1))
N_TB <- nrow(pt); A$n_tb_pts <- N_TB
A$mort_overall <- list(n_pts=N_TB, deaths_pstv18=sum(!is.na(pt$dyear)),
  deaths_pstv18_wt=round(sum(pt$w[!is.na(pt$dyear)])), crude_pct=round(100*sum(!is.na(pt$dyear))/N_TB,2),
  deaths_inhosp=sum(A$mort_inhosp$raw_deaths))
A$hosp_overall <- list(pct_ever_inp=round(100*weighted.mean(pt$any_inp, pt$w, na.rm=TRUE),1),
  n_inp_pts=sum(pt$any_inp), n_inp_pts_wt=round(sum(pt$w[pt$any_inp])))

## ---- PILLAR G comorbidity (TB-relevant) -------------------------------------
lg("PG comorbidity")
## Komorbiditas dipindai di diagnosis masuk (FKL15A) DAN sekunder (SDX) — capture
## lebih lengkap (FKL15A-saja under-capture ~3x utk DM). Tetap lower-bound.
cmd <- function(rx) sprintf("count(DISTINCT CASE WHEN dx ~ '^%1$s' OR sdx ~ '(^|[^A-Z])%1$s' THEN pid END)", rx)
A$comorbid <- q(sprintf("SELECT
   %s dm, %s hiv, %s malnut, %s copd, %s ht, %s hepatitis, %s ckd, %s cancer, %s mental
  FROM (SELECT (f.\"PSTV01\"::bigint)::text pid, upper(f.\"FKL15A\") dx, upper(f.\"SDX\") sdx FROM tbpat_fkrtl f
        WHERE f.year BETWEEN 2015 AND 2024) f JOIN tbpid p USING (pid)",
   cmd('E1[0-4]'),cmd('B2[0-4]'),cmd('E4[0-6]'),cmd('J4[0-7]'),cmd('I1[0-5]'),cmd('B1[5-9]'),cmd('N1[7-9]'),cmd('C'),cmd('F'))) |>
  tidyr::pivot_longer(everything(), names_to="key", values_to="n_pts") |>
  mutate(komorbid=recode(key, dm="Diabetes (E10–14)", hiv="HIV/AIDS (B20–24)",
    malnut="Malnutrisi/Gizi (E40–46)", copd="PPOK/Asma (J40–47)", ht="Hipertensi (I10–15)",
    hepatitis="Hepatitis virus (B15–19)", ckd="Gangguan Ginjal (N17–19)",
    cancer="Kanker (C)", mental="Gangguan Jiwa (F)"),
    pct=round(100*n_pts/N_TB,1)) |> arrange(desc(n_pts)) |> select(komorbid,n_pts,pct)
A$comorbid_count <- q(sprintf("WITH c AS (
  SELECT (f.\"PSTV01\"::bigint)::text pid,
   %s+%s+%s+%s+%s+%s+%s ncc
  FROM (SELECT \"PSTV01\", upper(\"FKL15A\") dx, upper(\"SDX\") sdx, year FROM tbpat_fkrtl) f
   JOIN tbpid p ON (f.\"PSTV01\"::bigint)::text=p.pid
  WHERE f.year BETWEEN 2015 AND 2024 GROUP BY 1)
  SELECT CASE WHEN ncc=0 THEN '0' WHEN ncc=1 THEN '1' WHEN ncc=2 THEN '2' ELSE '3+' END n_komorbid,
   count(*) n_pts FROM c GROUP BY 1 ORDER BY 1",
   "max((dx ~ '^E1[0-4]' OR sdx ~ '(^|[^A-Z])E1[0-4]')::int)",
   "max((dx ~ '^B2[0-4]' OR sdx ~ '(^|[^A-Z])B2[0-4]')::int)",
   "max((dx ~ '^E4[0-6]' OR sdx ~ '(^|[^A-Z])E4[0-6]')::int)",
   "max((dx ~ '^J4[0-7]' OR sdx ~ '(^|[^A-Z])J4[0-7]')::int)",
   "max((dx ~ '^I1[0-5]' OR sdx ~ '(^|[^A-Z])I1[0-5]')::int)",
   "max((dx ~ '^B1[5-9]' OR sdx ~ '(^|[^A-Z])B1[5-9]')::int)",
   "max((dx ~ '^N1[7-9]' OR sdx ~ '(^|[^A-Z])N1[7-9]')::int)")) |>
  mutate(pct=round(100*n_pts/sum(n_pts),1))
## TB vs non-TB (physical) visit/cost split within the TB cohort
A$tb_vs_other_year <- q(sprintf("
SELECT year::int yr,
  round(sum(\"PSTV15\") FILTER(WHERE %s)) wt_tb,
  round(sum(\"PSTV15\") FILTER(WHERE NOT %s)) wt_other
FROM tbpat_fkrtl WHERE year BETWEEN 2015 AND 2024 GROUP BY yr ORDER BY yr", TB_FKRTL, TB_FKRTL))
A$other_chapter <- q(sprintf("
SELECT chap, count(*) raw, round(sum(w)) wt FROM (
  SELECT \"PSTV15\" w, CASE
    WHEN \"FKL15A\" ~ '^I' THEN 'Kardiovaskular (I)'
    WHEN \"FKL15A\" ~ '^E' THEN 'Endokrin/Metabolik (E)'
    WHEN \"FKL15A\" ~ '^J' THEN 'Pernapasan (J)'
    WHEN \"FKL15A\" ~ '^K' THEN 'Pencernaan (K)'
    WHEN \"FKL15A\" ~ '^[GH]' THEN 'Saraf/Indera (G/H)'
    WHEN \"FKL15A\" ~ '^N' THEN 'Genitourinari (N)'
    WHEN \"FKL15A\" ~ '^[AB]' THEN 'Infeksi lain (A/B)'
    WHEN \"FKL15A\" ~ '^[MST]' THEN 'Muskuloskeletal/Cedera (M/S/T)'
    WHEN \"FKL15A\" ~ '^Z' THEN 'Faktor/kontak layanan (Z)'
    WHEN \"FKL15A\" ~ '^[CD]' THEN 'Neoplasma/Darah (C/D)'
    ELSE 'Lain' END chap
  FROM tbpat_fkrtl WHERE year BETWEEN 2015 AND 2024 AND NOT %s) z
GROUP BY chap ORDER BY wt DESC", TB_FKRTL)) |>
  mutate(pct=round(100*wt/sum(wt),1))
A$cost_split <- q(sprintf("SELECT
  round((sum(\"FKL47\"*\"PSTV15\") FILTER(WHERE %s AND \"FKL47\">0)/1e9)::numeric,1) tb_cost_bil,
  round((sum(\"FKL47\"*\"PSTV15\") FILTER(WHERE NOT %s AND \"FKL47\">0)/1e9)::numeric,1) other_cost_bil
  FROM tbpat_fkrtl WHERE year BETWEEN 2015 AND 2024", TB_FKRTL, TB_FKRTL))

## ---- PILLAR H economics -----------------------------------------------------
lg("PH economics")
A$cost_year <- q("SELECT yr, count(*) n_claims, round(sum(cost*w)/1e9,1) total_bil_idr,
  round(avg(cost)) mean_cost, percentile_cont(0.5) WITHIN GROUP (ORDER BY cost) median_cost
  FROM tbv WHERE src='FKRTL' AND cost IS NOT NULL GROUP BY yr ORDER BY yr")
A$cost_group <- q("SELECT grank, CASE WHEN lvl='fkrtl_inp' THEN 'Rawat Inap' ELSE 'Rawat Jalan' END setting,
  count(*) n_claims, round(sum(cost*w)/1e9,2) total_bil_idr, round(avg(cost)) mean_cost,
  percentile_cont(0.5) WITHIN GROUP (ORDER BY cost) median_cost
  FROM tbv WHERE src='FKRTL' AND cost IS NOT NULL GROUP BY grank,setting ORDER BY grank,setting") |>
  mutate(grp=factor(glab(grank),levels=RANK_LAB))
A$cbg_top <- q("SELECT cbg, count(*) n_claims, round(sum(cost*w)/1e9,2) total_bil_idr, round(avg(cost)) mean_cost
  FROM tbv WHERE src='FKRTL' AND cbg IS NOT NULL AND cbg<>'' GROUP BY cbg ORDER BY n_claims DESC LIMIT 15")
pc <- pt |> filter(!is.na(total_cost) & total_cost>0) |> arrange(desc(total_cost)) |>
  mutate(wc=total_cost*w, cum=cumsum(wc)/sum(wc), cump=cumsum(w)/sum(w))
A$pareto <- data.frame(top_pct=c(1,5,10,20),
  spend_share=sapply(c(.01,.05,.10,.20), function(p) round(100*pc$cum[which(pc$cump>=p)[1]],1)))
A$cost_total_bil <- round(sum(pt$total_cost*pt$w,na.rm=TRUE)/1e9,1)
## cost of MDR vs non-MDR patients
A$cost_mdr <- pt |> mutate(mdr_lab=ifelse(ever_mdr>0,"TB Resistan Obat (U8x)","TB Sensitif")) |>
  group_by(mdr_lab) |> summarise(n_pts=n(), median_cost=round(median(total_cost,na.rm=TRUE)),
    mean_cost=round(mean(total_cost,na.rm=TRUE)), pct_inp=round(100*mean(any_inp),1), .groups="drop")

## ---- stable-cohort validation -----------------------------------------------
lg("stable cohort")
A$stable_prev <- q("WITH fl AS (SELECT pid,min(yr) fy,max(yr) ly FROM tbv GROUP BY pid),
  st AS (SELECT pid FROM fl WHERE fy<=2016 AND ly>=2023),
  py AS (SELECT m.pid,m.yr,max(m.w) w FROM tbv m JOIN st USING(pid) GROUP BY m.pid,m.yr)
  SELECT yr, count(*) raw_pts, round(sum(w)) wt_pts FROM py GROUP BY yr ORDER BY yr")
A$stable_n <- q("WITH fl AS (SELECT pid,min(yr) fy,max(yr) ly FROM tbv GROUP BY pid)
  SELECT count(*) n FROM fl WHERE fy<=2016 AND ly>=2023")$n

## ===========================================================================
## TABLE 1 — sample characteristics (FKTP / FKRTL / Overall / General Pop) ====
## ===========================================================================
lg("Table 1 + General Pop")
wdist <- function(df,var,lab){
  df |> filter(!is.na(.data[[var]]) & !.data[[var]] %in% c("Missing","Tidak diketahui")) |>
    count(level=as.character(.data[[var]]), wt=w, name="n") |>
    mutate(pct=round(100*n/sum(n),1), char=lab) |> select(char,level,pct) }
pt$island <- coalesce(prov_lu$island[match(pt$prov,prov_lu$prov)],"Tidak diketahui")
A$pt <- pt   # re-save with island column (used by Pillar I chi-square)
col_long <- function(df, with_grp){
  out <- bind_rows(wdist(df,"sex_lab","Jenis Kelamin"), wdist(df,"age_kat","Kelompok Usia"),
    wdist(df,"seg_lab","Segmentasi (Membership)"), wdist(df,"kelas_lab","Kelas Rawat"),
    wdist(df,"island","Pulau"))
  if(with_grp) out <- bind_rows(out, wdist(df,"grp","Kelompok Diagnostik"))
  out }
char_order <- c("Jenis Kelamin","Kelompok Usia","Segmentasi (Membership)","Kelas Rawat","Pulau","Kelompok Diagnostik")
ex("DROP TABLE IF EXISTS genm")
ex("CREATE TEMP TABLE genm AS SELECT DISTINCT ON ((\"PSTV01\"::bigint)::text) (\"PSTV01\"::bigint)::text pid,
   \"PSTV15\"::numeric w, \"PSTV05\"::int sex, \"PSTV08\"::int seg, \"PSTV07\"::int kelas, \"PSTV09\"::int prov,
   (2024 - EXTRACT(YEAR FROM \"PSTV03\"::date))::int age
   FROM reguler.member ORDER BY (\"PSTV01\"::bigint)::text, member_year DESC NULLS LAST")
ex("ANALYZE genm")
gen <- q("SELECT chr, level, round(100.0*sum(w)/sum(sum(w)) OVER (PARTITION BY chr),1) pct, count(*) n FROM (
    SELECT w,'Jenis Kelamin' chr, CASE sex WHEN 1 THEN 'Laki-laki' WHEN 2 THEN 'Perempuan' END level FROM genm WHERE sex IN (1,2)
    UNION ALL SELECT w,'Kelompok Usia', CASE WHEN age<18 THEN '<18' WHEN age<40 THEN '18–39' WHEN age<60 THEN '40–59' ELSE '≥60' END FROM genm WHERE age BETWEEN 0 AND 110
    UNION ALL SELECT w,'Segmentasi (Membership)', CASE seg WHEN 1 THEN 'Bukan Pekerja' WHEN 2 THEN 'PBI APBN' WHEN 3 THEN 'PBI APBD' WHEN 4 THEN 'PBPU (Mandiri)' WHEN 5 THEN 'PPU' END FROM genm WHERE seg IN (1,2,3,4,5)
    UNION ALL SELECT w,'Kelas Rawat', CASE kelas WHEN 1 THEN 'Kelas I' WHEN 2 THEN 'Kelas II' WHEN 3 THEN 'Kelas III' END FROM genm WHERE kelas IN (1,2,3)
    UNION ALL SELECT w,'Pulau', CASE WHEN prov BETWEEN 11 AND 21 THEN 'Sumatera' WHEN prov BETWEEN 31 AND 36 THEN 'Jawa'
       WHEN prov BETWEEN 51 AND 53 THEN 'Bali-Nusra' WHEN prov BETWEEN 61 AND 65 THEN 'Kalimantan'
       WHEN prov BETWEEN 71 AND 76 THEN 'Sulawesi' WHEN prov>=81 THEN 'Maluku-Papua' END FROM genm WHERE prov IS NOT NULL
  ) z WHERE level IS NOT NULL GROUP BY chr, level")
A$genpop_dist <- gen |> rename(char=chr)
gp_n <- q("SELECT count(*) raw, round(sum(w)) wt FROM genm")
o  <- col_long(pt,TRUE)    |> rename(Overall=pct)
ff <- col_long(filter(pt,any_fktp),TRUE)  |> rename(FKTP=pct)
fr <- col_long(filter(pt,any_fkrtl),TRUE) |> rename(FKRTL=pct)
gp <- gen |> transmute(char=chr, level, GeneralPop=pct)
A$table1 <- ff |> full_join(fr,by=c("char","level")) |> full_join(o,by=c("char","level")) |>
  full_join(gp,by=c("char","level")) |>
  mutate(char=factor(char,levels=char_order)) |> arrange(char, desc(Overall)) |>
  select(char,level,FKTP,FKRTL,Overall,GeneralPop)
A$table1_n <- data.frame(kolom=c("FKTP","FKRTL","Overall","GeneralPop"),
  wt=c(round(sum(pt$w[pt$any_fktp])), round(sum(pt$w[pt$any_fkrtl])), round(sum(pt$w)), as.numeric(gp_n$wt)),
  raw=c(sum(pt$any_fktp), sum(pt$any_fkrtl), nrow(pt), as.numeric(gp_n$raw)))

## ===========================================================================
## PILLAR I — equity & representation vs general population ===================
## ===========================================================================
lg("PI equity")
A$equity_segment <- pt |> group_by(pbi) |>
  summarise(n_pts=n(), wt_pts=round(sum(w)), mean_visits=round(mean(visits_total),1),
    pct_inp=round(100*mean(any_inp),1), median_cost=round(median(total_cost,na.rm=TRUE)), .groups="drop")
A$equity_island <- pt |> group_by(island) |>
  summarise(n_pts=n(), wt_pts=round(sum(w)), mean_visits=round(mean(visits_total),1),
    pct_inp=round(100*mean(any_inp),1), .groups="drop") |> arrange(desc(wt_pts))
A$genpop_prov <- q("SELECT prov, count(*) raw, round(sum(w)) wt FROM genm WHERE prov IS NOT NULL GROUP BY prov")
A$genpop_seg  <- q("SELECT seg, count(*) raw, round(sum(w)) wt FROM genm WHERE seg IN (1,2,3,4,5) GROUP BY seg")
A$served_rate_prov <- A$geo_prov |> select(prov, prov_name, island, tb_wt=wt_pts) |>
  left_join(A$genpop_prov |> select(prov, genpop_wt=wt), by="prov") |>
  filter(!is.na(genpop_wt) & genpop_wt>0 & !is.na(prov_name)) |>
  mutate(rate_per100k=round(tb_wt/genpop_wt*1e5,0)) |> arrange(desc(rate_per100k))
seg_lab_map <- c(`1`="Bukan Pekerja",`2`="PBI APBN",`3`="PBI APBD",`4`="PBPU (Mandiri)",`5`="PPU")
tb_seg <- pt |> filter(seg %in% 1:5) |> count(seg, wt=w, name="tb_wt")
A$ses_gradient <- tb_seg |> left_join(A$genpop_seg |> select(seg, genpop_wt=wt), by="seg") |>
  mutate(segmen=seg_lab_map[as.character(seg)],
         pbi=ifelse(seg %in% c(2,3),"PBI (disubsidi)","Non-PBI"),
         rate_per1000=round(tb_wt/genpop_wt*1000,2)) |> arrange(desc(rate_per1000))
A$repr_index <- A$table1 |> filter(!is.na(GeneralPop) & GeneralPop>0) |>
  mutate(repr=round(Overall/GeneralPop,2)) |> select(char,level,Overall,GeneralPop,repr)

## ---- REGULER cross-check (sample-design validation) -------------------------
lg("reguler cross-check (unbiased trend + served-rate from reguler household sample)")
source(file.path(OUT,"reguler_crosscheck.R"))
A$crosscheck <- tryCatch(reguler_crosscheck(con, icd3='^A1[5-9]', cohort='tb'),
                         error=function(e){ lg("crosscheck FAILED:", conditionMessage(e)); NULL })
## attach province names to the reguler served-rate
if(!is.null(A$crosscheck)){
  A$crosscheck$served_rate_prov_reg <- merge(A$crosscheck$served_rate_prov_reg,
    prov_lu, by="prov", all.x=TRUE)
  A$crosscheck$served_rate_prov_reg <- A$crosscheck$served_rate_prov_reg[
    order(-A$crosscheck$served_rate_prov_reg$rate_per100k),]
}

saveRDS(A, file.path(OUT,"tb_reguler_aggregates.rds"))
lg("SAVED bundle tb_reguler_aggregates.rds. DONE.")
dbDisconnect(con)
cat("\n== HEADLINES ==\n"); print(A$cohort_flow); print(A$strata_patient)
print(A$prev_year_total); cat("completion proxy:\n"); print(A$completion_proxy)
cat("MDR:\n"); print(A$mdr); cat("TB-HIV:\n"); print(A$tbhiv); print(A$pareto)
cat("DONE\n")
