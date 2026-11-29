# Step 12. Companion workbook: every aggregate table of the paper as one sheet. Reads list A (R/05_load_objects.R); writes
# outputs/tables_tb_jkn.xlsx. The sheet names are those of the printed editions, so a reader who knows the workbook finds the same sheets.
write_workbook <- function() {
  invisible({
  if(requireNamespace("writexl",quietly=TRUE)){
    ac <- function(d){ if(is.data.frame(d)){ d[] <- lapply(d, function(c) if(is.factor(c)) as.character(c) else c) }; d }
    writexl::write_xlsx(list(
      cohort_flow=ac(A$cohort_flow), strata=ac(A$strata_patient),
      prevalensi_tahun=ac(A$prev_year_total), prevalensi_grup=ac(A$prev_year),
      insidensi=ac(A$incidence), karakteristik_sampel=ac(A$table1), karakteristik_n=ac(A$table1_n),
      geo_provinsi=ac(A$geo_prov), geo_pulau=ac(A$geo_island), kabupaten=ac(head(A$district_prev, 515)),
      utilisasi_tahun=ac(A$util_year), visit_rate=ac(A$visit_rate), los=ac(A$los), los_kelas_rs=ac(A$los_class),
      tempat_layanan=ac(A$care_setting_year), kepemilikan=ac(A$ownership), igd=ac(A$emergency_year),
      fktp_diagnosis=ac(A$fktp_dx), cakupan=ac(A$coverage), rujukan_tahun=ac(A$referral_rate_year),
      rujukan_tipe=ac(A$referrer_type), rujukan_geo=ac(A$referral_geo), alur_faskes=ac(A$flow_levels),
      member_faskes_geo=ac(A$mf_geo), member_faskes_prov=ac(A$mf_geo_prov),
      durasi_kontak=ac(A$tx_duration), durasi_stats=ac(A$tx_duration_stats), completion_grup=ac(A$completion_by_grp),
      completion_segmen=ac(A$completion_by_seg), completion_tahun=ac(A$completion_by_year),
      resistansi_tahun=ac(A$mdr_year), tbhiv_grup=ac(A$tbhiv_by_grp), mortalitas_inhosp=ac(A$mort_inhosp),
      mortalitas_grup=ac(A$mort_inhosp_grp), mortalitas_pstv18=ac(A$mort_pstv18),
      komorbid=ac(A$comorbid), komorbid_jumlah=ac(A$comorbid_count), tb_vs_lain=ac(A$tb_vs_other_year),
      bab_diagnosis_lain=ac(A$other_chapter),
      biaya_tahun=ac(A$cost_year), biaya_grup=ac(A$cost_group), inacbg_top=ac(A$cbg_top), biaya_split=ac(A$cost_split),
      pareto=ac(A$pareto), biaya_resistansi=ac(A$cost_mdr),
      ekuitas_segmen=ac(A$equity_segment), ekuitas_pulau=ac(A$equity_island), ses_gradient=ac(A$ses_gradient),
      served_rate_prov=ac(A$served_rate_prov), representation_index=ac(A$repr_index),
      reguler_tren=ac(A$crosscheck$trend_reguler), kohort_tren=ac(A$crosscheck$trend_cohort),
      reguler_served_prov=ac(A$crosscheck$served_rate_prov_reg), reguler_served_segmen=ac(A$crosscheck$served_rate_seg_reg),
      kohort_stabil=ac(A$stable_prev)),
      file.path(OUT_DIR,"tables_tb_jkn.xlsx"))
  }})
}
