## Precompute household-contact survival (KM + cumrisk + stratified + MULTIVARIABLE Cox)
## -> small hh_km.rds so the report renders fast (no 75MB CSV at render time).
suppressPackageStartupMessages({library(survival); library(data.table)})
DIR <- Sys.getenv("ARC_PROJECT_DIR", ".")
setwd(DIR)
ct <- fread("km_contacts_strat.csv"); ct[, yrs := time_days/365.25]; ct <- ct[yrs>0]
## derive covariates
ct[, age_grp := cut(age_t0, c(-Inf,4,14,24,44,64,Inf), labels=c("<5","5–14","15–24","25–44","45–64","≥65"))]
ct[age_t0<0|age_t0>100, age_grp := NA]
ct[, sex_lab := fifelse(sex==1,"Laki-laki", fifelse(sex==2,"Perempuan",NA_character_))]
ct[, pbi := fcase(seg==2,"PBI APBN", seg==3,"PBI APBD", seg %in% c(1,4,5),"Non-PBI", default=NA_character_)]
ct[, region := fifelse(prov %in% 31:36,"Jawa","Luar Jawa")]
ct[, idx_form := fifelse(idx_a15==1,"Indeks TB paru terkonfirmasi (A15)","Indeks bentuk lain")]

out <- list()

## ---- main 2-arm: kontak vs populasi ----
pop <- fread("km_pop.csv"); set.seed(2019); pop <- pop[sample(.N, 400000)]
pop[, iy := sample(ct$idx_year, .N, replace=TRUE)][, t0 := as.Date(paste0(iy,"-07-01"))]
pop[, fdate := suppressWarnings(as.Date(fd))]; maxd <- as.Date("2024-12-31")
pop <- pop[is.na(fdate) | fdate > t0]
pop[, event := as.integer(!is.na(fdate) & fdate <= maxd)]
pop[, endd := pmin(fifelse(is.na(fdate), maxd, fdate), maxd)][, yrs := as.numeric(endd-t0)/365.25]
pop <- pop[yrs>0]
dj <- rbind(data.table(arm="Kontak serumah", yrs=ct$yrs, event=ct$event, w=ct$w),
            data.table(arm="Populasi umum",  yrs=pop$yrs, event=pop$event, w=pop$w))
dj[, arm := factor(arm, levels=c("Populasi umum","Kontak serumah"))]
fitJ <- survfit(Surv(yrs,event)~arm, data=dj, weights=w)
coxJ <- coxph(Surv(yrs,event)~arm, data=dj, weights=w, robust=TRUE)
out$main_hr <- list(hr=exp(coef(coxJ))[1], lo=exp(confint(coxJ))[1,1], hi=exp(confint(coxJ))[1,2])
out$main_km <- with(fitJ, data.table(time=time, surv=surv, lower=lower, upper=upper,
  arm=rep(sub("arm=","",names(fitJ$strata)), fitJ$strata)))[time<=4]
sJ <- summary(fitJ, times=1:3)
out$main_risk <- dcast(data.table(arm=sub("arm=","",sJ$strata), t=sJ$time, ci=round((1-sJ$surv)*1e5)), t~arm, value.var="ci")
out$n_contacts <- nrow(ct); out$n_events <- sum(ct$event)

## ---- household structure descriptives ----
out$hh_struct <- list(n_contacts=nrow(ct), n_index_hh=uniqueN(ct$hh),
  contacts_per_hh=round(nrow(ct)/uniqueN(ct$hh),2), n_events=sum(ct$event))

## ---- stratified risk tables (KM per group, 1/2/3 yr) ----
strat_risk <- function(gv){
  dd <- ct[!is.na(get(gv))]; dd[, g:=factor(get(gv))]
  f <- survfit(Surv(yrs,event)~g, data=dd, weights=w); s <- summary(f, times=1:3)
  r <- dcast(data.table(g=sub("g=","",s$strata), t=s$time, ci=round((1-s$surv)*1e5)), g~t, value.var="ci")
  setnames(r, c("Kelompok","1 thn /100k","2 thn /100k","3 thn /100k"))
  ns <- dd[, .(n=.N, kasus=sum(event)), by=g]; setnames(ns,"g","Kelompok"); ns[,Kelompok:=as.character(Kelompok)]
  merge(ns, r, by="Kelompok")[, Strata:=gv][]
}
out$strat <- rbindlist(lapply(c("age_grp","sex_lab","pbi","region","idx_form"), strat_risk), fill=TRUE)

## KM curve points PER STRATIFICATION (semua dimensi, bukan cuma umur) — utk tab kurva
km_pts <- function(gv){
  dd <- ct[!is.na(get(gv))]; dd[, g:=factor(get(gv))]
  f <- survfit(Surv(yrs,event)~g, data=dd, weights=w)
  with(f, data.table(time=time, surv=surv, grp=rep(sub("g=","",names(f$strata)), f$strata)))[time<=3]
}
out$strat_km <- setNames(lapply(c("age_grp","sex_lab","pbi","region","idx_form"), km_pts),
                         c("age_grp","sex_lab","pbi","region","idx_form"))
out$age_km <- out$strat_km[["age_grp"]]   # back-compat

## ---- MULTIVARIABLE Cox (mutually adjusted, cluster by household) ----
cm <- ct[!is.na(age_grp) & !is.na(sex_lab) & !is.na(pbi)]
cm[, age_grp := relevel(factor(age_grp), ref="25–44")]
cm[, sex_lab := relevel(factor(sex_lab), ref="Laki-laki")]
cm[, pbi := relevel(factor(pbi), ref="Non-PBI")]
cm[, region := relevel(factor(region), ref="Jawa")]
cm[, idx_form := relevel(factor(idx_form), ref="Indeks bentuk lain")]
coxmv <- coxph(Surv(yrs,event) ~ age_grp + sex_lab + pbi + region + idx_form,
               data=cm, weights=w, cluster=hh, robust=TRUE)
sm <- summary(coxmv)
labmap <- c(age_grp="Umur (vs 25–44)", sex_lab="Jenis kelamin (vs L)", pbi="Segmen (vs Non-PBI)",
            region="Wilayah (vs Jawa)", idx_form="Bentuk indeks (vs lain)")
nm <- rownames(sm$coefficients)
pref <- sub("([a-z_]+).*","\\1", nm)
out$cox_mv <- data.table(
  Domain = labmap[pref],
  Level  = sub("^(age_grp|sex_lab|pbi|region|idx_form)","", nm),
  HR     = round(sm$conf.int[,1],2),
  CI     = paste0(round(sm$conf.int[,3],2),"–",round(sm$conf.int[,4],2)),
  p      = ifelse(sm$coefficients[,"Pr(>|z|)"]<0.001,"<0,001", formatC(sm$coefficients[,"Pr(>|z|)"],format="f",digits=3)))
out$cox_n <- nrow(cm); out$cox_events <- sum(cm$event)

## ---- FORGONE-CARE adjustment + NEGATIVE CONTROL (Hipertensi) ----
gethr <- function(sm, term){ i <- which(rownames(sm$conf.int)==term); if(length(i)==0) NA_real_ else round(sm$conf.int[i,1],2) }
## (1) adjust TB model for engagement/akses (log jumlah klaim FKRTL = peluang terdeteksi)
cm[, lutil := log1p(n_util)]
coxmv_adj <- coxph(Surv(yrs,event) ~ age_grp+sex_lab+pbi+region+idx_form + lutil, data=cm, weights=w, cluster=hh, robust=TRUE)
sma <- summary(coxmv_adj); smu <- summary(coxmv)
## (2) negative control: Hipertensi (I10-15) — outcome non-menular; at-risk = belum HT saat t0
cn <- ct[nc_prev==0 & !is.na(age_grp) & !is.na(sex_lab) & !is.na(pbi)]
cn[, ncyrs := nc_time/365.25]; cn <- cn[ncyrs>0]
refs <- c(age_grp="25–44", sex_lab="Laki-laki", pbi="Non-PBI", region="Jawa", idx_form="Indeks bentuk lain")
for(v in names(refs)) set(cn, j=v, value=relevel(factor(cn[[v]]), ref=refs[[v]]))
coxnc <- coxph(Surv(ncyrs,nc_event) ~ age_grp+sex_lab+pbi+region+idx_form, data=cn, weights=w, cluster=hh, robust=TRUE)
smn <- summary(coxnc)
## negative control 2: Cedera/Trauma (S/T) — non-menular, SEMUA UMUR (valid utk uji umur <5)
ci2 <- ct[inj_prev==0 & !is.na(age_grp) & !is.na(sex_lab) & !is.na(pbi)]
ci2[, ijyrs := inj_time/365.25]; ci2 <- ci2[ijyrs>0]
for(v in names(refs)) set(ci2, j=v, value=relevel(factor(ci2[[v]]), ref=refs[[v]]))
coxij <- coxph(Surv(ijyrs,inj_event) ~ age_grp+sex_lab+pbi+region+idx_form, data=ci2, weights=w, cluster=hh, robust=TRUE)
smi <- summary(coxij)
terms <- c("age_grp<5","age_grp45–64","idx_formIndeks TB paru terkonfirmasi (A15)","pbiPBI APBN","regionLuar Jawa")
labs  <- c("Umur <5 (vs 25–44)","Umur 45–64","Indeks A15 terkonfirmasi","PBI APBN (vs Non-PBI)","Luar Jawa (vs Jawa)")
jenis <- c("Penularan","Penularan","Penularan (sumber)","Akses/deteksi","Akses/deteksi")
out$cmp_table <- data.table(Sinyal=jenis, Faktor=labs,
  `HR TB (kasar)`                  = sapply(terms, function(t) gethr(smu,t)),
  `HR TB (+adj akses)`             = sapply(terms, function(t) gethr(sma,t)),
  `HR Cedera (NC semua-umur)`      = sapply(terms, function(t) gethr(smi,t)),
  `HR Hipertensi (NC dewasa)`      = sapply(terms, function(t) gethr(smn,t)))
out$nc_n <- nrow(cn); out$nc_events <- sum(cn$nc_event)
out$inj_n <- nrow(ci2); out$inj_events <- sum(ci2$inj_event)

saveRDS(out, file.path(DIR,"hh_km.rds"))
cat("SAVED hh_km.rds | main HR:", round(out$main_hr$hr,2), "| cox_mv rows:", nrow(out$cox_mv), "| contacts:", out$n_contacts, "\n")
print(out$cox_mv)
