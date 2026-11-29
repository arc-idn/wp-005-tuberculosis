# Step 5. Build list A, the tables of the paper, from the raw BPJS Kesehatan files and relabel the categories in English.
# Reads the five raw files of the Dataverse (through R/00_extract.R, which uses the one variable ARC_DATAVERSE, read only), cleans
# them (R/01_clean.R), computes every table (R/02_tables.R) and compares the tables with the engine bundle of 4 June 2026
# (tb_jkn_aggregates.rds, R/03_check_bundle.R). Two runs are made: the parity run (billed amount FKL47 and the settings of the old
# engine, which must give the bundle back) and the report run (verified amount FKL48 and the corrected settings, which gives list A).
# Needs R/04_paper_setup.R to have run. Every render starts from the raw files (about five minutes, 15 GB of memory) and writes
# nothing outside outputs/. For repeated test renders only: when the environment variable ARC_TB_CACHE names a folder, the result is
# saved there as tb_objects.rds and, when ARC_TB_REUSE is 1, read back from there instead of from the raw files.
source("R/00_extract.R"); source("R/01_clean.R"); source("R/02_tables.R"); source("R/03_check_bundle.R")
CACHE <- if (nzchar(Sys.getenv("ARC_TB_CACHE"))) file.path(Sys.getenv("ARC_TB_CACHE"), "tb_objects.rds") else NA_character_

if (identical(Sys.getenv("ARC_TB_REUSE"), "1") && !is.na(CACHE) && file.exists(CACHE)) {
  .obj <- readRDS(CACHE)
} else {
  raw <- extract_raw()
  # facts about the raw files that the Data chapter quotes (counted before the cleaning)
  fk0 <- raw$tb$fkrtl
  .e <- function(x) is.na(x) | !nzchar(trimws(x))
  RAWFACT <- list(
    n_member_rows = nrow(raw$tb$member), n_fkrtl_rows = nrow(fk0), n_fktp_rows = nrow(raw$tb$fktp),
    n_reg_member_rows = nrow(raw$reguler$member), n_reg_fkrtl_rows = nrow(raw$reguler$fkrtl),
    fkl15a_empty = tapply(.e(fk0$FKL15A), fk0$year, mean) * 100                       # % of hospital claims without an admission diagnosis, by year
  )
  rm(fk0)
  par <- parity_run(raw)                 # step 1: billed amount and old settings; the objects must equal the bundle of 4 June 2026
  rep <- report_run(raw)                 # step 2: verified amount and corrected settings; list A of the paper
  .obj <- list(A = rep$A, check = rep$check, A_parity = par$A, check_parity = par$check, rawfact = RAWFACT)
  if (!is.na(CACHE)) { dir.create(dirname(CACHE), recursive = TRUE, showWarnings = FALSE); saveRDS(.obj, CACHE) }
  rm(raw, par, rep); invisible(gc())
}
A <- .obj$A; A_parity <- .obj$A_parity; CHECK <- .obj$check; CHECK_PARITY <- .obj$check_parity; RAWFACT <- .obj$rawfact; rm(.obj)

# ---- clean the types: no 64-bit integers, no data.table in the tables -------------------------------------------------
fix64 <- function(x){
  if (is.data.frame(x)) { x <- as.data.frame(x); x[] <- lapply(x, function(c) if (inherits(c, "integer64")) as.numeric(c) else c); x }
  else if (is.list(x)) lapply(x, fix64)
  else if (inherits(x, "integer64")) as.numeric(x) else x }
A <- fix64(A); A_parity <- fix64(A_parity)

# ---- English display labels (labels only; grouping, weights and counts are unchanged) --------------------------------
# The engine stores category labels in Indonesian. The equity method needs the canonical segment labels, so the copy A_code keeps
# the engine's labels and is the one the concentration index reads. relab() also turns every en dash of a label into a hyphen.
A_code <- A
LBL_EN <- c(
  "TB SSP / Meningitis (A17)"="Nervous system and meningeal TB (A17)", "TB Milier / Diseminata (A19)"="Miliary and disseminated TB (A19)",
  "TB Ekstraparu lain (A18)"="Other extrapulmonary TB (A18)", "TB Paru terkonfirmasi (A15)"="Pulmonary TB, confirmed (A15)",
  "TB Paru klinis/tak terkonfirmasi (A16)"="Pulmonary TB, clinical or unconfirmed (A16)", "Lainnya"="Other",
  "Jawa"="Java", "Sumatera"="Sumatra", "Sulawesi"="Sulawesi", "Kalimantan"="Kalimantan", "Bali-Nusra"="Bali-Nusa Tenggara",
  "Maluku-Papua"="Maluku-Papua", "Tidak diketahui"="Unknown",
  "FKTP (Primer)"="FKTP (Primary)", "FKRTL Rawat Jalan"="FKRTL Outpatient", "FKRTL Rawat Inap"="FKRTL Inpatient",
  "Rawat Inap"="Inpatient", "Rawat Jalan"="Outpatient",
  "Non-PBI"="Non-PBI", "PBI (Disubsidi)"="PBI (subsidised)", "PBI (disubsidi)"="PBI (subsidised)", "Missing"="Unknown",
  "PBPU (Mandiri)"="PBPU (informal self-paying)", "Bukan Pekerja"="Non-worker (BP)", "PPU"="PPU (formal-sector employee)",
  "PBI APBN"="PBI central-subsidised", "PBI APBD"="PBI regional-subsidised",
  "Kelas I"="Class I", "Kelas II"="Class II", "Kelas III"="Class III",
  "RS Kelas A"="Hospital class A", "RS Kelas B"="Hospital class B", "RS Kelas C"="Hospital class C", "RS Kelas D"="Hospital class D",
  "RS Khusus"="Specialty hospital", "RS Umum"="General hospital", "Klinik"="Clinic", "Lainnya/Missing"="Other or missing",
  "Publik"="Public", "Swasta"="Private",
  "Jenis Kelamin"="Sex", "Kelas Rawat"="Ward class", "Pulau"="Island", "Kelompok Usia"="Age group",
  "Segmentasi (Membership)"="Membership segment", "Kelompok Diagnostik"="Diagnostic group",
  "Laki-laki"="Male", "Perempuan"="Female",
  "FKTP + FKRTL"="FKTP and FKRTL", "FKRTL saja"="FKRTL only", "FKTP saja"="FKTP only",
  "Rumah Sakit"="Hospital", "Klinik Pratama"="Primary clinic (klinik pratama)", "Dokter Umum"="General practitioner",
  "Klinik Utama"="Main clinic (klinik utama)", "Apotik"="Pharmacy", "Pemerintah"="Government", "Laboratorium"="Laboratory",
  "Dokter Gigi"="Dentist",
  "Kontak tunggal (0 hari)"="Single contact (0 days)", "1–59 hari"="1-59 days", "60–179 hari"="60-179 days",
  "180–365 hari"="180-365 days", ">365 hari"=">365 days",
  "PPOK/Asma (J40–47)"="COPD and asthma (J40-47)", "Hipertensi (I10–15)"="Hypertension (I10-15)",
  "Diabetes (E10–14)"="Diabetes (E10-14)", "Kanker (C)"="Cancer (C)", "Malnutrisi/Gizi (E40–46)"="Malnutrition (E40-46)",
  "Gangguan Jiwa (F)"="Mental disorders (F)", "Gangguan Ginjal (N17–19)"="Kidney disorders (N17-19)",
  "HIV/AIDS (B20–24)"="HIV/AIDS (B20-24)", "Hepatitis virus (B15–19)"="Viral hepatitis (B15-19)",
  "Faktor/kontak layanan (Z)"="Health-service contact (Z)", "Lain"="Other or empty", "Pernapasan (J)"="Respiratory (J)",
  "Kardiovaskular (I)"="Cardiovascular (I)", "Muskuloskeletal/Cedera (M/S/T)"="Musculoskeletal and injury (M, S, T)",
  "Saraf/Indera (G/H)"="Nervous system and senses (G, H)", "Endokrin/Metabolik (E)"="Endocrine and metabolic (E)",
  "Genitourinari (N)"="Genitourinary (N)", "Pencernaan (K)"="Digestive (K)", "Infeksi lain (A/B)"="Other infection (A, B)",
  "Neoplasma/Darah (C/D)"="Neoplasm and blood (C, D)",
  "TB Resistan Obat (U8x)"="Drug-resistance marker (U8x)", "TB Sensitif"="No resistance marker recorded",
  "PENYAKIT KRONIS KECIL LAIN-LAIN"="Other minor chronic disease", "PENYAKIT KRONIS BESAR LAIN-LAIN"="Other major chronic disease",
  "KONSULTASI ATAU PEMERIKSAAN LAIN-LAIN"="Other consultation or examination",
  "PERADANGAN DAN INFEKSI PERNAFASAN RINGAN"="Respiratory inflammation and infection, mild",
  "PENYAKIT KRONIS KECIL LAINLAIN"="Other minor chronic disease (code variant)", "PERAWATAN LUKA"="Wound care",
  "PERADANGAN DAN INFEKSI PERNAFASAN SEDANG"="Respiratory inflammation and infection, moderate",
  "PROSEDUR THERAPI FISIK DAN PROSEDUR KECIL MUSKULOSKLETAL"="Physical therapy and minor musculoskeletal procedures",
  "PROSEDUR TERAPI SALURAN PERNAFASAN"="Respiratory tract therapy procedure", "PENYAKIT AKUT KECIL LAIN-LAIN"="Other minor acute disease",
  "PROSEDUR ULTRASOUND LAIN-LAIN"="Other ultrasound procedure", "PROSEDUR REHABILITASI"="Rehabilitation procedure",
  "KONTAK PELAYANAN KESEHATAN LAIN-LAIN"="Other health-service contact", "PARU AKUT"="Acute lung disease",
  "PROSEDUR UJI FUNGSI PARU"="Lung function test procedure",
  "Reguler (household, unbiased)"="Regular sample (household)", "Kohort (enriched, seed)"="Cohort file (enriched, seeded)",
  "Overall"="All cohort patients", "GeneralPop"="General JKN population")
relab <- function(x) {
  if (is.factor(x)) x <- as.character(x)
  if (is.character(x)) { i <- match(x, names(LBL_EN)); x[!is.na(i)] <- unname(LBL_EN[i[!is.na(i)]]); return(gsub("–|—", "-", x, perl = TRUE)) }
  if (is.data.frame(x)) { x[] <- lapply(x, relab); return(x) }
  if (is.list(x)) return(lapply(x, relab))
  x
}
A <- relab(A); A_parity <- relab(A_parity)
# the table of the sample design: column names of the tables that carry Indonesian text in a name are set in the exhibits
N_SCAN <- as.numeric(A$comorbid_n_scanned)          # patients with at least one hospital claim (the denominator of the comorbidity shares)
FKL15A_EMPTY <- RAWFACT$fkl15a_empty                # % of hospital claims without an admission diagnosis, by claim year
