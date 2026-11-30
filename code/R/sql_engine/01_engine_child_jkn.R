## ============================================================================
## MNC-E-01, Kesehatan Anak dalam JKN (BPJS Sample 2015-2024), schema `reguler`
## Pediatric counterpart to AGE-A-01 LTC/aging. Age-defined cohort (0-17), reguler
## household sample (has FKTP+FKRTL; kia_anak cohort lacks FKTP). Demographics via
## member-join (NOT per-claim PSTV03; fktp_2022 91% NULL). Weighted PSTV15.
## ============================================================================
suppressPackageStartupMessages({library(DBI); library(RPostgres); library(dplyr); library(tidyr); library(bit64)})
SHARED <- "R"                      # run from analysis/; R/arc_engine_helpers.R is the copy of the shared engine helpers
source(file.path(SHARED,"arc_engine_helpers.R"))
OUT <- getwd()                     # run from analysis/ (the folder that holds child_jkn_aggregates.rds); the bundle and engine.log are written here
LOG <- file.path(OUT,"engine.log"); cat("", file=LOG)
lg <- function(...) { cat(sprintf("[%s] ",format(Sys.time(),"%H:%M:%S")),...,"\n",file=LOG,append=TRUE); cat(sprintf("[%s] ",format(Sys.time(),"%H:%M:%S")),...,"\n") }
con <- dbConnect(RPostgres::Postgres(), dbname = Sys.getenv("BPJS_DB_NAME"), host = Sys.getenv("BPJS_DB_HOST"), port = as.integer(Sys.getenv("BPJS_DB_PORT")), user = Sys.getenv("BPJS_DB_USER"), password=Sys.getenv("BPJS_DB_PASSWORD"))
q <- function(s) dbGetQuery(con,s); ex <- function(s) dbExecute(con,s)
fix64 <- function(df){ for(j in seq_along(df)) if(inherits(df[[j]],"integer64")) df[[j]] <- as.numeric(df[[j]]); df }
lg("connected")
YR_LO<-2015L; YR_HI<-2024L

fktp_tabs <- q("SELECT table_name FROM information_schema.tables WHERE table_schema='reguler' AND table_name LIKE 'fktp%' ORDER BY table_name")$table_name
has_col <- function(tab,col) nrow(q(sprintf("SELECT 1 FROM information_schema.columns WHERE table_schema='reguler' AND table_name='%s' AND column_name='%s'",tab,col)))>0
ABAND <- function(a) sprintf("CASE WHEN %1$s<1 THEN 1 WHEN %1$s BETWEEN 1 AND 4 THEN 2 WHEN %1$s BETWEEN 5 AND 9 THEN 3 WHEN %1$s BETWEEN 10 AND 14 THEN 4 WHEN %1$s BETWEEN 15 AND 17 THEN 5 END", a)
ABAND_LAB <- c("Bayi (<1 th)","Balita (1-4 th)","Anak (5-9 th)","Anak (10-14 th)","Remaja (15-17 th)")
alab <- function(b) ifelse(!is.na(b)&b>=1&b<=5, ABAND_LAB[b], NA_character_)

lg("demo (member demographics)")
ex("DROP TABLE IF EXISTS demo")
ex("CREATE TEMP TABLE demo AS SELECT DISTINCT ON ((\"PSTV01\"::bigint)::text) (\"PSTV01\"::bigint)::text pid,
  \"PSTV03\"::date birth, \"PSTV05\"::int sex, \"PSTV08\"::int seg, \"PSTV07\"::int kelas,
  \"PSTV09\"::int prov, \"PSTV10\"::int kab, \"PSTV18\"::int dyear
  FROM reguler.member WHERE \"PSTV03\" IS NOT NULL ORDER BY (\"PSTV01\"::bigint)::text, member_year DESC NULLS LAST")
ex("CREATE INDEX ON demo(pid)"); ex("ANALYZE demo")

lg("build cv (child visit universe 0-17)")
ex("DROP TABLE IF EXISTS cv")
ex(sprintf("CREATE TEMP TABLE cv AS
SELECT m.pid, f.\"PSTV15\"::numeric w, m.sex, m.birth, (f.year::int-EXTRACT(YEAR FROM m.birth)::int) age,
  m.seg,m.kelas,m.prov,m.kab,m.dyear, f.year::int yr, 'FKRTL' src,
  CASE WHEN f.\"FKL10\"=2 THEN 'fkrtl_inp' ELSE 'fkrtl_out' END lvl,
  f.\"FKL03\"::date d, f.\"FKL04\"::date dis,
  CASE WHEN f.\"FKL48\">0 THEN f.\"FKL48\"::numeric END cost, f.\"FKL14\"::int fkl14,
  f.\"FKL07\"::int own, f.\"FKL09\"::int htype, f.\"FKL11\"::int poli, f.\"FKL23\"::int sev,
  upper(trim(f.\"FKL19A\")) cbg, f.\"FKP02\" fkp02,
  upper(left(trim(COALESCE(NULLIF(trim(f.\"FKL15A\"),''),NULLIF(trim(f.\"FKL16\"),''),NULLIF(trim(f.\"FKL17A\"),''),NULLIF(trim(f.\"FKL18\"),''))),3)) code, upper(f.\"SDX\") sdx
FROM reguler.fkrtl f JOIN demo m ON (f.\"PSTV01\"::bigint)::text=m.pid
WHERE f.year BETWEEN %d AND %d AND (f.year::int-EXTRACT(YEAR FROM m.birth)::int) BETWEEN 0 AND 17", YR_LO,YR_HI))
for(tb in fktp_tabs){
  dxcol <- if(has_col(tb,"FKP14A")) "upper(left(trim(f.\"FKP14A\"),3))" else "upper(left(trim(f.\"FKP15\"),3))"
  fkp02 <- if(has_col(tb,"FKP02")) "f.\"FKP02\"::text" else "NULL::text"
  ex(sprintf("INSERT INTO cv SELECT m.pid, f.\"PSTV15\"::numeric, m.sex, m.birth,
    (EXTRACT(YEAR FROM f.date_kap)::int-EXTRACT(YEAR FROM m.birth)::int), m.seg,m.kelas,m.prov,m.kab,m.dyear,
    EXTRACT(YEAR FROM f.date_kap)::int,'FKTP','fktp',f.date_kap::date,f.date_kap::date,
    NULL::numeric,NULL::int,NULL::int,NULL::int,NULL::int,NULL::int,NULL::text,%s,%s,NULL::text
    FROM reguler.%s f JOIN demo m ON (f.\"PSTV01\"::bigint)::text=m.pid
    WHERE EXTRACT(YEAR FROM f.date_kap) BETWEEN %d AND %d AND (EXTRACT(YEAR FROM f.date_kap)::int-EXTRACT(YEAR FROM m.birth)::int) BETWEEN 0 AND 17",
    fkp02, dxcol, tb, YR_LO, YR_HI)); lg("  + ",tb)
}
ex("CREATE INDEX ON cv(pid)"); ex("CREATE INDEX ON cv(pid,d)"); ex("ANALYZE cv")
ncv <- fix64(q("SELECT count(*) n, count(DISTINCT pid) p FROM cv")); lg("cv rows:",ncv$n," pid:",ncv$p)

A <- list(meta=list(built=as.character(Sys.time()),
  source="the BPJS Kesehatan sample database (BPJS_DB_NAME) schema reguler (sampel rumah tangga) usia 0-17 saat pelayanan; FKTP+FKRTL; tertimbang PSTV15",
  years=sprintf("%d-%d",YR_LO,YR_HI), aband_lab=ABAND_LAB, cv_rows=ncv$n, cv_pids=ncv$p,
  note="Sampel reguler under-capture bayi lahir pasca-snapshot; kia_anak cohort dipakai sbg pembanding lintas-seksi"))

## condition flags (scan code + sdx)
flagcol <- function(rx) sprintf("max((code ~ '^%1$s' OR (sdx IS NOT NULL AND sdx ~ '(^|;)%1$s'))::int)", rx)
PED <- list(ispa="J0[0-6]", pneumonia="J1[2-8]", diare="A0[02-9]", dengue="A9[01]", tifoid="A01",
  tb="A1[5-9]", lbw="P07", neonatal_other="P[0-9]", asfiksia="P21", sepsis_neo="P36", jaundice="P59",
  imunisasi="Z2[3-7]", kongenital="Q[0-9]", malnutrisi="E4[0-6]", anemia="D5[0-9]|D6[0-4]",
  asma="J4[5-6]", dermatitis="L2[0-5]", otitis="H6[5-6]", epilepsi="G40", demam_kejang="R56",
  thalasemia="D56", diabetes_anak="E10", karies="K0[0-4]")
PED_LAB <- c(ispa="ISPA (J00-06)",pneumonia="Pneumonia (J12-18)",diare="Diare/GE (A00-09 sel. tifoid)",dengue="Dengue (A90-91)",
  tifoid="Tifoid (A01)",tb="Tuberkulosis (A15-19)",lbw="BBLR (P07)",neonatal_other="Kondisi neonatal (P)",
  asfiksia="Asfiksia lahir (P21)",sepsis_neo="Sepsis neonatal (P36)",jaundice="Ikterus neonatal (P59)",
  imunisasi="Imunisasi (Z23-27)",kongenital="Kelainan kongenital (Q)",malnutrisi="Malnutrisi (E40-46)",
  anemia="Anemia (D50-64)",asma="Asma (J45-46)",dermatitis="Dermatitis (L20-25)",otitis="Otitis media (H65-66)",
  epilepsi="Epilepsi (G40)",demam_kejang="Kejang demam (R56)",thalasemia="Thalassemia (D56)",
  diabetes_anak="Diabetes tipe-1 (E10)",karies="Karies/gigi (K00-04)")
ACSC <- list(pneumonia="J1[3-8]",diare_dehidrasi="A0[0-9]|E86",asma="J4[5-6]",
  vpd="A3[3-7]|B05|B06|B26|A80",isk="N39",ent="J0[2-6]")
ACSC_LAB <- c(pneumonia="Pneumonia (J13-18)",diare_dehidrasi="Diare/dehidrasi (A00-09,E86)",asma="Asma (J45-46)",
  vpd="Penyakit dapat dicegah imunisasi (tetanus/difteri/campak/gondok/polio)",isk="ISK (N39)",ent="Infeksi THT (J02-06)")

lg("cohort flow + pt backbone")
A$cohort_flow <- fix64(q("SELECT
  (SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) FROM reguler.member WHERE \"PSTV03\" IS NOT NULL AND (2024-EXTRACT(YEAR FROM \"PSTV03\"::date)) BETWEEN 0 AND 17) member_child,
  (SELECT count(DISTINCT pid) FROM cv) analytic_cohort,
  (SELECT count(DISTINCT pid) FROM cv WHERE src='FKTP') fktp_pts,
  (SELECT count(DISTINCT pid) FROM cv WHERE src='FKRTL') fkrtl_pts,
  (SELECT count(DISTINCT pid) FROM cv WHERE lvl='fkrtl_inp') inp_pts"))
ped_sel <- paste(sprintf("%s p_%s",sapply(PED,flagcol),names(PED)),collapse=",\n ")
pt <- fix64(q(sprintf("SELECT pid, max(w) w, max(sex) sex, min(birth) birth, min(age) age_min,
  max(seg) seg, max(kelas) kelas, max(prov) prov, max(kab) kab, max(dyear) dyear, min(yr) first_yr, max(yr) last_yr,
  count(*) FILTER(WHERE lvl='fktp') n_fktp, count(*) FILTER(WHERE lvl='fkrtl_out') n_rjtl,
  count(*) FILTER(WHERE lvl='fkrtl_inp') n_ritl, sum(cost) total_cost,
  %s FROM cv GROUP BY pid", ped_sel)))
lg("patients:",nrow(pt))
pt <- pt |> mutate(aband=case_when(age_min<1~1L,age_min<=4~2L,age_min<=9~3L,age_min<=14~4L,age_min<=17~5L,TRUE~NA_integer_),
  grp=factor(alab(aband),levels=ABAND_LAB), u5=age_min<5,
  sex_lab=recode(sex,`1`="Laki-laki",`2`="Perempuan",.default="TT"),
  seg_lab=recode(seg,`1`="Bukan Pekerja",`2`="PBI APBN",`3`="PBI APBD",`4`="PBPU (Mandiri)",`5`="PPU",.default="Missing"),
  pbi=case_when(seg %in% c(2,3)~"PBI (Disubsidi)",seg %in% c(1,4,5)~"Non-PBI",TRUE~"Missing"),
  kelas_lab=recode(kelas,`1`="Kelas I",`2`="Kelas II",`3`="Kelas III",.default="Missing"),
  visits_total=coalesce(n_fktp,0)+coalesce(n_rjtl,0)+coalesce(n_ritl,0),
  any_inp=n_ritl>0, any_fktp=n_fktp>0, any_fkrtl=(n_rjtl+n_ritl)>0)
prov_lu <- tibble::tribble(~prov,~island,
 11,"Sumatera",12,"Sumatera",13,"Sumatera",14,"Sumatera",15,"Sumatera",16,"Sumatera",17,"Sumatera",18,"Sumatera",19,"Sumatera",21,"Sumatera",
 31,"Jawa",32,"Jawa",33,"Jawa",34,"Jawa",35,"Jawa",36,"Jawa",51,"Bali-Nusra",52,"Bali-Nusra",53,"Bali-Nusra",
 61,"Kalimantan",62,"Kalimantan",63,"Kalimantan",64,"Kalimantan",65,"Kalimantan",71,"Sulawesi",72,"Sulawesi",73,"Sulawesi",74,"Sulawesi",75,"Sulawesi",76,"Sulawesi",
 81,"Maluku-Papua",82,"Maluku-Papua",91,"Maluku-Papua",92,"Maluku-Papua",94,"Maluku-Papua",95,"Maluku-Papua",96,"Maluku-Papua",97,"Maluku-Papua")
provname <- tibble::tribble(~prov,~prov_name, 11,"Aceh",12,"Sumatera Utara",13,"Sumatera Barat",14,"Riau",15,"Jambi",16,"Sumatera Selatan",17,"Bengkulu",18,"Lampung",19,"Kep. Bangka Belitung",21,"Kepulauan Riau",31,"DKI Jakarta",32,"Jawa Barat",33,"Jawa Tengah",34,"DI Yogyakarta",35,"Jawa Timur",36,"Banten",51,"Bali",52,"NTB",53,"NTT",61,"Kalimantan Barat",62,"Kalimantan Tengah",63,"Kalimantan Selatan",64,"Kalimantan Timur",65,"Kalimantan Utara",71,"Sulawesi Utara",72,"Sulawesi Tengah",73,"Sulawesi Selatan",74,"Sulawesi Tenggara",75,"Gorontalo",76,"Sulawesi Barat",81,"Maluku",82,"Maluku Utara",91,"Papua Barat",94,"Papua")
pt$island <- coalesce(prov_lu$island[match(pt$prov,prov_lu$prov)],"Tidak diketahui")
A$strata_patient <- pt |> count(grp,wt=w,name="weighted") |> left_join(count(pt,grp,name="raw"),by="grp") |>
  mutate(pct_w=round(100*weighted/sum(weighted),1)) |> arrange(grp)

## A burden
lg("A burden")
A$prev_year <- fix64(q(sprintf("WITH vr AS (SELECT pid,yr,max(w) w,%s aband FROM cv GROUP BY pid,yr)
  SELECT yr,aband,count(*) raw_pts,round(sum(w)) wt_pts FROM vr WHERE aband IS NOT NULL GROUP BY yr,aband ORDER BY yr,aband",ABAND("min(age)")))) |>
  mutate(grp=factor(alab(aband),levels=ABAND_LAB))
A$prev_year_total <- A$prev_year |> group_by(yr) |> summarise(raw_pts=sum(raw_pts),wt_pts=sum(wt_pts),.groups="drop")
A$pyramid <- fix64(q("WITH p AS (SELECT pid,max(w) w,max(sex) sex,min(age) age FROM cv GROUP BY pid)
  SELECT CASE WHEN age<1 THEN '0' ELSE (floor(age))::text END ageyr, sex, count(*) raw, round(sum(w)) wt
  FROM p WHERE age BETWEEN 0 AND 17 AND sex IN (1,2) GROUP BY 1,2 ORDER BY 1,2"))
A$geo_prov <- pt |> filter(!is.na(prov)) |> count(prov,wt=w,name="wt_pts") |> left_join(count(pt,prov,name="raw_pts"),by="prov") |>
  left_join(provname,by="prov") |> left_join(prov_lu,by="prov") |> mutate(prov_name=coalesce(prov_name,"TT"),island=coalesce(island,"TT"),pct=round(100*wt_pts/sum(wt_pts),1)) |> arrange(desc(wt_pts))
A$geo_island <- A$geo_prov |> group_by(island) |> summarise(wt_pts=sum(wt_pts),raw_pts=sum(raw_pts),.groups="drop") |> mutate(pct=round(100*wt_pts/sum(wt_pts),1)) |> arrange(desc(wt_pts))

## entry point (first contact)
lg("entry point")
A$visiting_total <- fix64(q("SELECT count(DISTINCT pid) n FROM cv"))
A$visiting_year <- fix64(q("WITH vr AS (SELECT pid,yr,max(w) w FROM cv GROUP BY pid,yr) SELECT yr,count(*) raw_pts,round(sum(w)) wt_pts FROM vr GROUP BY yr ORDER BY yr"))
ex("DROP TABLE IF EXISTS fv")
ex("CREATE TEMP TABLE fv AS WITH f AS (SELECT pid,min(d) fd FROM cv WHERE d IS NOT NULL GROUP BY pid)
  SELECT DISTINCT ON (l.pid) l.pid,l.w,l.src,l.lvl,l.code FROM cv l JOIN f ON l.pid=f.pid AND l.d=f.fd
  ORDER BY l.pid, CASE l.lvl WHEN 'fktp' THEN 1 WHEN 'fkrtl_out' THEN 2 ELSE 3 END")
ENTRY <- "CASE WHEN lvl='fktp' THEN '1 FKTP (Primer)' WHEN lvl='fkrtl_out' THEN '2 FKRTL Rawat Jalan' ELSE '3 FKRTL Rawat Inap' END"
A$entry_overall <- fix64(q(sprintf("SELECT %s entry,count(*) raw,round(sum(w)) wt FROM fv GROUP BY 1 ORDER BY 1",ENTRY))) |> mutate(pct=round(100*raw/sum(raw),1))

## B FKTP
lg("B FKTP")
A$fktp_dx_top <- fix64(q("SELECT code icd3,count(*) raw,round(sum(w)) wt FROM cv WHERE src='FKTP' AND code IS NOT NULL AND code<>'' AND code!~'^Z' GROUP BY code ORDER BY raw DESC LIMIT 20"))
A$fktp_year <- fix64(q("SELECT yr,count(*) raw,round(sum(w)) wt FROM cv WHERE src='FKTP' GROUP BY yr ORDER BY yr"))
ptc <- pt |> mutate(grpc=case_when(any_fktp&any_fkrtl~"FKTP + FKRTL",any_fktp&!any_fkrtl~"FKTP saja",!any_fktp&any_fkrtl~"FKRTL saja",TRUE~"Lainnya"))
A$coverage <- ptc |> count(grpc,wt=w,name="wt") |> left_join(count(ptc,grpc,name="raw"),by="grpc") |> mutate(pct=round(100*wt/sum(wt),1)) |> arrange(desc(wt))

## C FKRTL
lg("C FKRTL")
A$util_year <- fix64(q("SELECT yr,lvl,count(*) raw_visits,round(sum(w)) wt_visits FROM cv GROUP BY yr,lvl ORDER BY yr,lvl")) |>
  mutate(level=recode(lvl,fktp="FKTP (Primer)",fkrtl_out="FKRTL Rawat Jalan",fkrtl_inp="FKRTL Rawat Inap"))
A$los_band <- fix64(q(sprintf("SELECT aband,count(*) n_inp,round(avg(los)::numeric,1) mean_los,
  percentile_cont(0.5) WITHIN GROUP(ORDER BY los) median_los FROM (SELECT %s aband,(dis-d) los FROM cv WHERE lvl='fkrtl_inp' AND dis IS NOT NULL AND d IS NOT NULL AND (dis-d) BETWEEN 0 AND 365) z WHERE aband IS NOT NULL GROUP BY aband ORDER BY aband",ABAND("age")))) |> mutate(grp=factor(alab(aband),levels=ABAND_LAB))
A$inp_dx_top <- fix64(q("SELECT code icd3,count(*) raw,round(sum(w)) wt FROM cv WHERE lvl='fkrtl_inp' AND code IS NOT NULL AND code<>'' AND code!~'^Z' GROUP BY code ORDER BY raw DESC LIMIT 20"))
A$out_dx_top <- fix64(q("SELECT code icd3,count(*) raw,round(sum(w)) wt FROM cv WHERE lvl='fkrtl_out' AND code IS NOT NULL AND code<>'' AND code!~'^Z' GROUP BY code ORDER BY raw DESC LIMIT 20"))
A$severity <- fix64(q("SELECT CASE sev WHEN 2 THEN '1 Ringan' WHEN 3 THEN '2 Sedang' WHEN 4 THEN '3 Berat' ELSE '9 Lainnya/TT' END severity,count(*) raw,round(sum(w)) wt FROM cv WHERE lvl='fkrtl_inp' GROUP BY 1 ORDER BY 1"))

## D referral  -- FIX: split by FKL10 (outpatient FKP02 is meaningful; inpatient FKP02 essentially unrecorded)
lg("D referral (split out vs inp)")
A$referral_rate_year <- fix64(q(sprintf("SELECT year::int yr,
  CASE WHEN f.\"FKL10\"=2 THEN 'Rawat Inap' ELSE 'Rawat Jalan' END setting,
  round(100.0*count(*) FILTER(WHERE \"FKP02\" IS NOT NULL AND trim(\"FKP02\"::text)<>'')/count(*),1) pct_via_fktp,
  count(*) n FROM reguler.fkrtl f JOIN demo m ON (f.\"PSTV01\"::bigint)::text=m.pid WHERE year BETWEEN %d AND %d AND (year::int-EXTRACT(YEAR FROM m.birth)::int) BETWEEN 0 AND 17 GROUP BY yr,setting ORDER BY yr,setting",YR_LO,YR_HI)))

## F conditions (pediatric) + ACSC + mortality
lg("F conditions")
N<-nrow(pt); A$n_child<-N; A$n_u5<-sum(pt$u5)
A$cond_prev <- lapply(names(PED),function(k){ fl<-pt[[paste0("p_",k)]]; fl[is.na(fl)]<-0
  data.frame(key=k,condition=PED_LAB[k],n_pts=sum(fl>0),wt_pts=round(sum(pt$w[fl>0])),pct=round(100*sum(fl>0)/N,2)) }) |> bind_rows() |> arrange(desc(n_pts))
A$cond_u5 <- lapply(names(PED),function(k){ sub<-pt[pt$u5,]; fl<-sub[[paste0("p_",k)]]; fl[is.na(fl)]<-0
  data.frame(key=k,condition=PED_LAB[k],n_pts=sum(fl>0),pct=round(100*sum(fl>0)/nrow(sub),2)) }) |> bind_rows() |> arrange(desc(n_pts))
acsc_filt <- paste(sprintf("code ~ '^%s'",unlist(ACSC)),collapse=" OR ")
A$acsc_overall <- fix64(q(sprintf("WITH inp AS (SELECT code FROM cv WHERE lvl='fkrtl_inp') SELECT count(*) n_adm,count(*) FILTER(WHERE %s) n_acsc,round(100.0*count(*) FILTER(WHERE %s)/count(*),1) pct_acsc FROM inp",acsc_filt,acsc_filt)))
A$acsc_breakdown <- lapply(names(ACSC),function(k){ d<-fix64(q(sprintf("SELECT count(*) n_adm,round(sum(w)) wt FROM cv WHERE lvl='fkrtl_inp' AND code ~ '^%s'",ACSC[[k]]))); data.frame(key=k,condition=ACSC_LAB[k],n_adm=d$n_adm,wt_adm=d$wt) }) |> bind_rows() |> arrange(desc(n_adm))
A$mort_inhosp_year <- fix64(q("SELECT yr,count(*) raw_deaths,round(sum(w)) wt_deaths FROM cv WHERE src='FKRTL' AND fkl14=3 GROUP BY yr ORDER BY yr"))
A$mort_band <- fix64(q(sprintf("SELECT aband,count(*) raw_deaths,round(sum(w)) wt_deaths FROM (SELECT %s aband,w FROM cv WHERE src='FKRTL' AND fkl14=3) z WHERE aband IS NOT NULL GROUP BY aband ORDER BY aband",ABAND("age")))) |> mutate(grp=factor(alab(aband),levels=ABAND_LAB))
A$mort_overall <- list(inhosp_deaths_raw=sum(A$mort_inhosp_year$raw_deaths), inhosp_deaths_wt=round(sum(A$mort_inhosp_year$wt_deaths)))

## H economics
lg("H economics")
A$cost_year <- fix64(q("SELECT yr,count(*) n_claims,round(sum(cost*w)/1e9,1) total_bil_idr,round(avg(cost)) mean_cost FROM cv WHERE src='FKRTL' AND cost IS NOT NULL GROUP BY yr ORDER BY yr"))
A$cost_band <- pt |> filter(!is.na(grp)) |> group_by(grp) |> summarise(n=n(),wt_pts=round(sum(w)),tot_cost_bil=round(sum(total_cost*w,na.rm=TRUE)/1e9,1),mean_cost_pp=round(weighted.mean(total_cost,w,na.rm=TRUE)),.groups="drop")
A$cbg_top <- fix64(q("SELECT cbg,count(*) n_claims,round(sum(cost*w)/1e9,2) total_bil_idr,round(avg(cost)) mean_cost FROM cv WHERE src='FKRTL' AND cbg IS NOT NULL AND cbg<>'' GROUP BY cbg ORDER BY n_claims DESC LIMIT 15"))
pc <- pt |> filter(!is.na(total_cost)&total_cost>0) |> arrange(desc(total_cost)) |> mutate(wc=total_cost*w,cum=cumsum(wc)/sum(wc),cump=cumsum(w)/sum(w))
A$pareto <- data.frame(top_pct=c(1,5,10,20),spend_share=sapply(c(.01,.05,.10,.20),function(p) round(100*pc$cum[which(pc$cump>=p)[1]],1)))
A$cost_total_bil <- round(sum(pt$total_cost*pt$w,na.rm=TRUE)/1e9,1)
## --- CANONICAL cost-year (raw in-sample AND weighted projection), latest-year headline, NO cumulative ---
## Built on the child cohort (cv = reguler.fkrtl restricted to age 0-17); cost field = FKL48 (mapped to cv.cost).
A$cost_year_std <- fix64(q("SELECT yr,
  count(*) n_claims_raw,
  round(sum(cost)/1e9,1)   cost_bil_insample,
  round(sum(cost*w)/1e9,1) cost_bil_proj,
  round(avg(cost))         mean_cost
  FROM cv WHERE src='FKRTL' AND cost IS NOT NULL GROUP BY yr ORDER BY yr"))
{ ly<-max(A$cost_year_std$yr,na.rm=TRUE); r<-A$cost_year_std[A$cost_year_std$yr==ly,,drop=FALSE]
  A$cost_latest_year     <- ly
  A$cost_latest_proj_bil <- as.numeric(r$cost_bil_proj[1])
  A$cost_latest_insm_bil <- as.numeric(r$cost_bil_insample[1])
  A$cost_latest_meanclaim<- as.numeric(r$mean_cost[1]) }
lg("cost latest yr",A$cost_latest_year," proj(M):",A$cost_latest_proj_bil," insample(M):",A$cost_latest_insm_bil)

## I equity + genm + Table1
lg("I equity + Table1")
ex("DROP TABLE IF EXISTS genm")
ex("CREATE TEMP TABLE genm AS SELECT DISTINCT ON ((\"PSTV01\"::bigint)::text) (\"PSTV01\"::bigint)::text pid,
  \"PSTV15\"::numeric w,\"PSTV05\"::int sex,\"PSTV08\"::int seg,\"PSTV07\"::int kelas,\"PSTV09\"::int prov,
  (2024-EXTRACT(YEAR FROM \"PSTV03\"::date))::int age FROM reguler.member WHERE \"PSTV03\" IS NOT NULL ORDER BY (\"PSTV01\"::bigint)::text, member_year DESC NULLS LAST")
ex("ANALYZE genm")
A$genpop_prov <- fix64(q("SELECT prov,count(*) raw,round(sum(w)) wt FROM genm WHERE prov IS NOT NULL AND age BETWEEN 0 AND 17 GROUP BY prov"))
gp_child <- fix64(q("SELECT count(*) raw,round(sum(w)) wt FROM genm WHERE age BETWEEN 0 AND 17"))
A$genpop_child_n <- gp_child
## FIX (served-rate denominator mismatch): the cumulative served numerator (2015-2024) was divided by the 2024
## age-0-17 snapshot, producing rates >1000/1000 because ~20% of served children aged out of the snapshot.
## Period-correct denominator = members EVER aged 0-17 at any point during 2015-2024 (enrolment-window cohort).
ex("DROP TABLE IF EXISTS evermem")
ex("CREATE TEMP TABLE evermem AS SELECT DISTINCT ON ((\"PSTV01\"::bigint)::text) (\"PSTV01\"::bigint)::text pid,
  \"PSTV15\"::numeric w,\"PSTV09\"::int prov, EXTRACT(YEAR FROM \"PSTV03\"::date)::int byr FROM reguler.member
  WHERE \"PSTV03\" IS NOT NULL ORDER BY (\"PSTV01\"::bigint)::text, member_year DESC NULLS LAST")
ex("ANALYZE evermem")
A$genpop_prov_ever <- fix64(q(sprintf("SELECT prov,count(*) raw,round(sum(w)) wt FROM evermem WHERE prov IS NOT NULL AND (%d-byr)<=17 AND (%d-byr)>=0 GROUP BY prov",YR_LO,YR_HI)))
A$genpop_child_ever <- fix64(q(sprintf("SELECT count(*) raw,round(sum(w)) wt FROM evermem WHERE (%d-byr)<=17 AND (%d-byr)>=0",YR_LO,YR_HI)))
## legacy snapshot rate (retained, flagged in report)
A$served_rate_prov_snap <- A$geo_prov |> select(prov,prov_name,island,served_wt=wt_pts) |> left_join(A$genpop_prov |> select(prov,genpop_wt=wt),by="prov") |>
  filter(!is.na(genpop_wt)&genpop_wt>0&!is.na(prov_name)) |> mutate(rate_per1000=round(served_wt/genpop_wt*1000,0)) |> arrange(desc(rate_per1000))
## period-correct served rate (primary)
A$served_rate_prov <- A$geo_prov |> select(prov,prov_name,island,served_wt=wt_pts) |> left_join(A$genpop_prov_ever |> select(prov,genpop_wt=wt),by="prov") |>
  filter(!is.na(genpop_wt)&genpop_wt>0&!is.na(prov_name)) |> mutate(rate_per1000=round(pmin(served_wt/genpop_wt,1)*1000,0)) |> arrange(desc(rate_per1000))
seg_lab_map <- c(`1`="Bukan Pekerja",`2`="PBI APBN",`3`="PBI APBD",`4`="PBPU (Mandiri)",`5`="PPU")
A$genpop_seg <- fix64(q("SELECT seg,count(*) raw,round(sum(w)) wt FROM genm WHERE seg IN (1,2,3,4,5) AND age BETWEEN 0 AND 17 GROUP BY seg"))
ex(sprintf("ALTER TABLE evermem ADD COLUMN IF NOT EXISTS seg int"))
ex(sprintf("UPDATE evermem e SET seg=g.seg FROM genm g WHERE e.pid=g.pid"))
A$genpop_seg_ever <- fix64(q(sprintf("SELECT seg,count(*) raw,round(sum(w)) wt FROM evermem WHERE seg IN (1,2,3,4,5) AND (%d-byr)<=17 AND (%d-byr)>=0 GROUP BY seg",YR_LO,YR_HI)))
A$equity_segment <- pt |> filter(seg %in% 1:5) |> group_by(seg) |> summarise(n_pts=n(),served_wt=round(sum(w)),mean_visits=round(mean(visits_total),1),pct_inp=round(100*mean(any_inp),1),mean_cost_pp=round(weighted.mean(total_cost,w,na.rm=TRUE)),.groups="drop") |>
  left_join(A$genpop_seg_ever|>select(seg,genpop_wt=wt),by="seg") |> mutate(segmen=seg_lab_map[as.character(seg)],pbi=ifelse(seg %in% c(2,3),"PBI (disubsidi)","Non-PBI"),served_rate_per1000=round(pmin(served_wt/genpop_wt,1)*1000,0)) |> arrange(desc(served_rate_per1000))
A$equity_island <- pt |> group_by(island) |> summarise(n_pts=n(),served_wt=round(sum(w)),mean_visits=round(mean(visits_total),1),pct_inp=round(100*mean(any_inp),1),mean_cost_pp=round(weighted.mean(total_cost,w,na.rm=TRUE)),.groups="drop") |> arrange(desc(served_wt))

## Table 1
wdist <- function(df,var,lab) df |> filter(!is.na(.data[[var]]) & !.data[[var]] %in% c("Missing","TT","Tidak diketahui")) |> count(level=as.character(.data[[var]]),wt=w,name="n") |> mutate(pct=round(100*n/sum(n),1),char=lab) |> select(char,level,pct)
col_long <- function(df) bind_rows(wdist(df,"sex_lab","Jenis Kelamin"),wdist(df,"grp","Kelompok Usia"),wdist(df,"seg_lab","Segmentasi"),wdist(df,"kelas_lab","Kelas Rawat"),wdist(df,"island","Pulau"))
gen <- fix64(q("SELECT chr,level,round(100.0*sum(w)/sum(sum(w)) OVER (PARTITION BY chr),1) pct FROM (
  SELECT w,'Jenis Kelamin' chr,CASE sex WHEN 1 THEN 'Laki-laki' WHEN 2 THEN 'Perempuan' END level FROM genm WHERE sex IN (1,2) AND age BETWEEN 0 AND 17
  UNION ALL SELECT w,'Kelompok Usia',CASE WHEN age<1 THEN 'Bayi (<1 th)' WHEN age<=4 THEN 'Balita (1-4 th)' WHEN age<=9 THEN 'Anak (5-9 th)' WHEN age<=14 THEN 'Anak (10-14 th)' ELSE 'Remaja (15-17 th)' END FROM genm WHERE age BETWEEN 0 AND 17
  UNION ALL SELECT w,'Segmentasi',CASE seg WHEN 1 THEN 'Bukan Pekerja' WHEN 2 THEN 'PBI APBN' WHEN 3 THEN 'PBI APBD' WHEN 4 THEN 'PBPU (Mandiri)' WHEN 5 THEN 'PPU' END FROM genm WHERE seg IN (1,2,3,4,5) AND age BETWEEN 0 AND 17
  UNION ALL SELECT w,'Kelas Rawat',CASE kelas WHEN 1 THEN 'Kelas I' WHEN 2 THEN 'Kelas II' WHEN 3 THEN 'Kelas III' END FROM genm WHERE kelas IN (1,2,3) AND age BETWEEN 0 AND 17
  UNION ALL SELECT w,'Pulau',CASE WHEN prov BETWEEN 11 AND 21 THEN 'Sumatera' WHEN prov BETWEEN 31 AND 36 THEN 'Jawa' WHEN prov BETWEEN 51 AND 53 THEN 'Bali-Nusra' WHEN prov BETWEEN 61 AND 65 THEN 'Kalimantan' WHEN prov BETWEEN 71 AND 76 THEN 'Sulawesi' WHEN prov>=81 THEN 'Maluku-Papua' END FROM genm WHERE prov IS NOT NULL AND age BETWEEN 0 AND 17
  ) z WHERE level IS NOT NULL GROUP BY chr,level"))
o <- col_long(pt)|>rename(Overall=pct); ff <- col_long(filter(pt,any_fktp))|>rename(FKTP=pct); fr <- col_long(filter(pt,any_fkrtl))|>rename(FKRTL=pct)
gp <- gen|>transmute(char=chr,level,GeneralPop=pct)
A$table1 <- ff|>full_join(fr,by=c("char","level"))|>full_join(o,by=c("char","level"))|>full_join(gp,by=c("char","level")) |>
  mutate(char=factor(char,levels=c("Jenis Kelamin","Kelompok Usia","Segmentasi","Kelas Rawat","Pulau"))) |> arrange(char,desc(Overall)) |> select(char,level,FKTP,FKRTL,Overall,GeneralPop)
A$table1_n <- data.frame(kolom=c("FKTP","FKRTL","Overall","GenPop"),
  raw=c(sum(pt$any_fktp),sum(pt$any_fkrtl),nrow(pt),as.numeric(gp_child$raw)))

## ============================================================================
## EXTRA BREAKDOWNS for comprehensive report (tabsets, year/island/age/sex/setting)
## ============================================================================
lg("EXTRA: prev by island x year")
A$prev_island_year <- fix64(q(sprintf("WITH vr AS (SELECT pid,yr,max(w) w,max(prov) prov FROM cv GROUP BY pid,yr)
  SELECT yr, CASE WHEN prov BETWEEN 11 AND 21 THEN 'Sumatera' WHEN prov BETWEEN 31 AND 36 THEN 'Jawa' WHEN prov BETWEEN 51 AND 53 THEN 'Bali-Nusra' WHEN prov BETWEEN 61 AND 65 THEN 'Kalimantan' WHEN prov BETWEEN 71 AND 76 THEN 'Sulawesi' WHEN prov>=81 THEN 'Maluku-Papua' ELSE 'Tidak diketahui' END island,
  count(*) raw_pts, round(sum(w)) wt_pts FROM vr GROUP BY yr,island ORDER BY yr,island")))

lg("EXTRA: prev_year_total wt for headline")
A$prev_year_total <- A$prev_year |> group_by(yr) |> summarise(raw_pts=sum(raw_pts),wt_pts=sum(wt_pts),.groups="drop")

lg("EXTRA: entry by age band")
ENTRY2 <- "CASE WHEN lvl='fktp' THEN '1 FKTP (Primer)' WHEN lvl='fkrtl_out' THEN '2 FKRTL Rawat Jalan' ELSE '3 FKRTL Rawat Inap' END"
A$entry_band <- fix64(q(sprintf("WITH f AS (SELECT pid,min(d) fd FROM cv WHERE d IS NOT NULL GROUP BY pid),
  fvb AS (SELECT DISTINCT ON (l.pid) l.pid,l.w,l.lvl,%s aband FROM cv l JOIN f ON l.pid=f.pid AND l.d=f.fd
    ORDER BY l.pid, CASE l.lvl WHEN 'fktp' THEN 1 WHEN 'fkrtl_out' THEN 2 ELSE 3 END)
  SELECT aband, %s entry, count(*) raw, round(sum(w)) wt FROM fvb WHERE aband IS NOT NULL GROUP BY aband,entry ORDER BY aband,entry",ABAND("l.age"),ENTRY2))) |>
  mutate(grp=factor(alab(aband),levels=ABAND_LAB)) |> group_by(aband) |> mutate(pct=round(100*raw/sum(raw),1)) |> ungroup()

lg("EXTRA: entry by segment")
A$entry_seg <- fix64(q(sprintf("WITH f AS (SELECT pid,min(d) fd FROM cv WHERE d IS NOT NULL GROUP BY pid),
  fvb AS (SELECT DISTINCT ON (l.pid) l.pid,l.w,l.lvl,l.seg FROM cv l JOIN f ON l.pid=f.pid AND l.d=f.fd
    ORDER BY l.pid, CASE l.lvl WHEN 'fktp' THEN 1 WHEN 'fkrtl_out' THEN 2 ELSE 3 END)
  SELECT seg, %s entry, count(*) raw, round(sum(w)) wt FROM fvb WHERE seg IN (1,2,3,4,5) GROUP BY seg,entry ORDER BY seg,entry",ENTRY2))) |>
  mutate(segmen=recode(seg,`1`="Bukan Pekerja",`2`="PBI APBN",`3`="PBI APBD",`4`="PBPU (Mandiri)",`5`="PPU")) |>
  group_by(seg) |> mutate(pct=round(100*raw/sum(raw),1)) |> ungroup()

lg("EXTRA: condition prevalence by age band (tabset)")
A$cond_band <- bind_rows(lapply(ABAND_LAB,function(L){ sub<-pt[!is.na(pt$grp)&pt$grp==L,]; nb<-nrow(sub); if(nb==0) return(NULL)
  bind_rows(lapply(names(PED),function(k){ fl<-sub[[paste0("p_",k)]]; fl[is.na(fl)]<-0
    data.frame(grp=L,key=k,condition=PED_LAB[k],n_pts=sum(fl>0),pct=round(100*sum(fl>0)/nb,2)) })) }))
A$cond_band$grp <- factor(A$cond_band$grp,levels=ABAND_LAB)

lg("EXTRA: condition prevalence by sex")
A$cond_sex <- bind_rows(lapply(c("Laki-laki","Perempuan"),function(S){ sub<-pt[pt$sex_lab==S,]; ns<-nrow(sub); if(ns==0) return(NULL)
  bind_rows(lapply(names(PED),function(k){ fl<-sub[[paste0("p_",k)]]; fl[is.na(fl)]<-0
    data.frame(sex_lab=S,key=k,condition=PED_LAB[k],n_pts=sum(fl>0),pct=round(100*sum(fl>0)/ns,2)) })) }))

lg("EXTRA: neonatal/perinatal focus trend (P-codes by year)")
A$neonatal_year <- fix64(q("SELECT yr,
  count(*) FILTER(WHERE code ~ '^P07') raw_lbw, count(*) FILTER(WHERE code ~ '^P21') raw_asfiksia,
  count(*) FILTER(WHERE code ~ '^P36') raw_sepsis, count(*) FILTER(WHERE code ~ '^P59') raw_jaundice,
  round(sum(w) FILTER(WHERE code ~ '^P07')) wt_lbw, round(sum(w) FILTER(WHERE code ~ '^P21')) wt_asfiksia,
  round(sum(w) FILTER(WHERE code ~ '^P36')) wt_sepsis, round(sum(w) FILTER(WHERE code ~ '^P59')) wt_jaundice
  FROM cv WHERE code IS NOT NULL GROUP BY yr ORDER BY yr"))
A$neonatal_overall <- fix64(q("SELECT
  count(DISTINCT pid) FILTER(WHERE code ~ '^P07') n_lbw, count(DISTINCT pid) FILTER(WHERE code ~ '^P21') n_asfiksia,
  count(DISTINCT pid) FILTER(WHERE code ~ '^P36') n_sepsis, count(DISTINCT pid) FILTER(WHERE code ~ '^P59') n_jaundice,
  round(sum(w) FILTER(WHERE code ~ '^P07')) wt_lbw FROM cv"))

lg("EXTRA: immunization & pediatric-infection visits per year")
A$infect_year <- fix64(q("WITH vr AS (SELECT pid,yr,max(w) w,
  max((code ~ '^J0[0-6]')::int) ispa, max((code ~ '^J1[2-8]')::int) pneumonia,
  max((code ~ '^A0[09]')::int) diare, max((code ~ '^A9[01]')::int) dengue,
  max((code ~ '^Z2[3-7]')::int) imun FROM cv GROUP BY pid,yr)
  SELECT yr, round(sum(w) FILTER(WHERE ispa=1)) wt_ispa, round(sum(w) FILTER(WHERE pneumonia=1)) wt_pneumonia,
  round(sum(w) FILTER(WHERE diare=1)) wt_diare, round(sum(w) FILTER(WHERE dengue=1)) wt_dengue,
  round(sum(w) FILTER(WHERE imun=1)) wt_imun FROM vr GROUP BY yr ORDER BY yr"))

lg("EXTRA: number of distinct pediatric conditions per child")
pflags <- pt[,paste0("p_",names(PED))]; pflagsm <- as.matrix(pflags); pflagsm[is.na(pflagsm)] <- 0
pt$ncond <- rowSums(pflagsm>0)
pt$ncond_cat <- cut(pt$ncond,breaks=c(-1,0,1,2,3,Inf),labels=c("0","1","2","3","4+"))
A$ncond_dist <- pt |> count(ncond_cat,wt=w,name="wt") |> left_join(count(pt,ncond_cat,name="raw"),by="ncond_cat") |>
  mutate(pct=round(100*wt/sum(wt),1))
A$ncond_band <- pt |> filter(!is.na(grp)) |> group_by(grp) |> summarise(n=n(),mean_ncond=round(mean(ncond),2),
  pct_2plus=round(100*mean(ncond>=2),1),pct_3plus=round(100*mean(ncond>=3),1),.groups="drop")

lg("EXTRA: cost by setting (out vs inp) per year")
A$cost_setting_year <- fix64(q("SELECT yr, CASE WHEN lvl='fkrtl_inp' THEN 'Rawat Inap' ELSE 'Rawat Jalan' END setting,
  round(sum(cost*w)/1e9,1) total_bil_idr FROM cv WHERE src='FKRTL' AND cost IS NOT NULL GROUP BY yr,setting ORDER BY yr,setting"))

lg("EXTRA: cost by island")
A$cost_island <- pt |> group_by(island) |> summarise(n=n(),wt_pts=round(sum(w)),
  tot_cost_bil=round(sum(total_cost*w,na.rm=TRUE)/1e9,1),mean_cost_pp=round(weighted.mean(total_cost,w,na.rm=TRUE)),.groups="drop") |> arrange(desc(tot_cost_bil))

lg("EXTRA: LOS per year + severity per year")
A$los_year <- fix64(q("SELECT yr, count(*) n_inp, round(avg(los)::numeric,1) mean_los,
  percentile_cont(0.5) WITHIN GROUP(ORDER BY los) median_los FROM
  (SELECT yr,(dis-d) los FROM cv WHERE lvl='fkrtl_inp' AND dis IS NOT NULL AND d IS NOT NULL AND (dis-d) BETWEEN 0 AND 365) z GROUP BY yr ORDER BY yr"))
A$severity_year <- fix64(q("SELECT yr, CASE sev WHEN 2 THEN '1 Ringan' WHEN 3 THEN '2 Sedang' WHEN 4 THEN '3 Berat' ELSE '9 Lainnya/TT' END severity,
  count(*) raw, round(sum(w)) wt FROM cv WHERE lvl='fkrtl_inp' GROUP BY yr,severity ORDER BY yr,severity"))

lg("EXTRA: utilisation rate per capita (visits per served child) by year")
A$visits_per_child_year <- fix64(q("SELECT yr, count(*) n_claims, count(DISTINCT pid) n_pts,
  round(count(*)::numeric/count(DISTINCT pid),2) claims_per_child FROM cv GROUP BY yr ORDER BY yr"))

lg("EXTRA: ACSC by year")
acsc_filt2 <- paste(sprintf("code ~ '^%s'",unlist(ACSC)),collapse=" OR ")
A$acsc_year <- fix64(q(sprintf("SELECT yr, count(*) n_adm, count(*) FILTER(WHERE %s) n_acsc,
  round(100.0*count(*) FILTER(WHERE %s)/count(*),1) pct_acsc FROM cv WHERE lvl='fkrtl_inp' GROUP BY yr ORDER BY yr",acsc_filt2,acsc_filt2)))

## ============================================================================
## NEW ANALYSES from two-model review (Sonnet/Review B) + ARC own DB re-checks
## ============================================================================

## NEW 1 (drift quantification): share of patients spanning >1 age band over the window.
lg("NEW: age-band span drift quantification")
A$band_span <- fix64(q(sprintf("WITH pa AS (SELECT pid, %s aband FROM cv WHERE age BETWEEN 0 AND 17),
  ps AS (SELECT pid, count(DISTINCT aband) nb FROM pa WHERE aband IS NOT NULL GROUP BY pid)
  SELECT CASE WHEN nb=1 THEN '1 band (stabil)' WHEN nb=2 THEN '2 band' ELSE '3+ band' END span,
  count(*) n FROM ps GROUP BY 1 ORDER BY 1",ABAND("age"))))
A$band_span$pct <- round(100*A$band_span$n/sum(A$band_span$n),1)

## NEW 2 (year-specific age-banded prevalence cross-check): served children per year by age band AT TIME OF CLAIM,
## not earliest age. This corrects the cond_band drift by using claim-time banding for the burden trend.
lg("NEW: claim-time age band served per year (drift-corrected)")
A$prev_year_claimage <- fix64(q(sprintf("WITH vr AS (SELECT pid,yr,max(w) w,%s aband FROM cv WHERE age BETWEEN 0 AND 17 GROUP BY pid,yr,%s)
  SELECT yr,aband,count(*) raw_pts,round(sum(w)) wt_pts FROM vr WHERE aband IS NOT NULL GROUP BY yr,aband ORDER BY yr,aband",ABAND("age"),ABAND("age")))) |>
  mutate(grp=factor(alab(aband),levels=ABAND_LAB))

## NEW 3 (diarrhoea code composition): show the burden recovered by the A0[02-9] fix vs old A0[09].
lg("NEW: diarrhoea ICD composition (fix impact)")
A$diare_codes <- fix64(q("SELECT code, count(*) raw, round(sum(w)) wt FROM cv
  WHERE code ~ '^A0' AND code !~ '^A01' GROUP BY code ORDER BY raw DESC"))
A$diare_codes$pct <- round(100*A$diare_codes$raw/sum(A$diare_codes$raw),1)

## NEW 4 (under-5 vs 5-17 service & cost split): policy-relevant balita focus.
lg("NEW: under-5 vs 5-17 split")
A$u5_split <- pt |> mutate(grp2=ifelse(u5,"Balita (<5 th)","Anak-Remaja (5-17 th)")) |>
  group_by(grp2) |> summarise(n=n(),wt_pts=round(sum(w)),mean_visits=round(mean(visits_total),2),
    pct_inp=round(100*mean(any_inp),1),tot_cost_bil=round(sum(total_cost*w,na.rm=TRUE)/1e9,1),
    mean_cost_pp=round(weighted.mean(total_cost,w,na.rm=TRUE)),.groups="drop")

## NEW 5 (severity x age band, with corrected FKL23 mapping): who carries the genuinely severe cases.
lg("NEW: corrected severity by age band")
A$severity_band <- fix64(q(sprintf("SELECT %s aband,
  CASE sev WHEN 2 THEN '1 Ringan' WHEN 3 THEN '2 Sedang' WHEN 4 THEN '3 Berat' ELSE '9 Lainnya/TT' END severity,
  count(*) raw, round(sum(w)) wt FROM cv WHERE lvl='fkrtl_inp' AND age BETWEEN 0 AND 17 GROUP BY aband,severity ORDER BY aband,severity",ABAND("age")))) |>
  mutate(grp=factor(alab(aband),levels=ABAND_LAB)) |> filter(!is.na(grp)) |>
  group_by(aband) |> mutate(pct=round(100*raw/sum(raw),1)) |> ungroup()

A$pt <- pt
saveRDS(A, file.path(OUT,"child_jkn_aggregates.rds"))
lg("SAVED bundle")
dbDisconnect(con)
cat("\n== HEADLINES ==\n"); print(A$cohort_flow); print(A$strata_patient)
cat("u5:",A$n_u5,"of",A$n_child,"\n"); print(head(A$cond_prev,10)); print(A$acsc_overall)
cat("cost_total_bil:",A$cost_total_bil,"  inhosp child deaths wt:",A$mort_overall$inhosp_deaths_wt,"\n"); cat("DONE\n")
