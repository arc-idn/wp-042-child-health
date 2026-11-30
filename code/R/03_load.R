# Step 3. Loads the analysis objects. The engine's aggregate tables (list A, 73 objects, engine run of 8 November 2026) come from
# child_jkn_aggregates.rds, which stays at the root of the analysis folder because the manuscript build reads it there. The tables the bundle lacks
# are rebuilt in R/rebuilt_objects.R, and five tables (referrer type, referral geography, residence against serving facility, cross-province care and
# the immunisation chain) are rebuilt from the raw hospital rows in data/raw/ by R/child_raw.R and checked against the values printed in the earlier
# edition. Labels stay as the engine wrote them until the last block, which turns them into English where an exhibit shows them (labels only;
# grouping, keys and weights are not touched). Reads child_jkn_aggregates.rds, data/raw/, data/published_*.csv, R/arc_equity.R, R/rebuilt_objects.R,
# R/child_raw.R; writes outputs/tables/raw_vs_published.csv and raw_candidates.csv.

if (!file.exists("child_jkn_aggregates.rds")) stop("Missing child_jkn_aggregates.rds in the analysis folder (see README.md).")
if (!all(file.exists(file.path("data", "raw", c("child_fkrtl_rows.csv.gz", "child_fktp_immunisation.csv.gz")))))
  stop("Missing data/raw/: the five hospital-row tables need the raw rows written once by R/00_extract.R (README.md section 2).")
A <- readRDS("child_jkn_aggregates.rds")
fix64 <- function(x){
  if(is.data.frame(x)){ x[] <- lapply(x, function(c) if(inherits(c,"integer64")) as.numeric(c) else c); x }
  else if(is.list(x)) lapply(x, fix64)
  else if(inherits(x,"integer64")) as.numeric(x) else x }
A <- fix64(A)
N_OBJ <- length(A)                                # objects of the engine bundle
pt <- A$pt
source("R/arc_equity.R"); source("R/rebuilt_objects.R")
A <- rebuild_child_objects(A)                     # built on the engine's own labels (the equity helpers need them)
source("R/child_raw.R")
A$vpd_fraction <- child_vpd_from_bundle(A)        # Table F.8, from the engine's ACSC table
A <- child_raw_apply(A)                           # Tables D.2, D.3, Geo.1, Geo.2 and F.8b from the raw hospital rows
A$validator <- rbind(A$validator, data.frame(check = "Tables rebuilt from the raw hospital rows reproduce the values of an earlier calculation",
  observed = format(A$raw_check$matched), expected = format(A$raw_check$of), status = ifelse(A$raw_check$matched == A$raw_check$of, "OK", "FLAG")))
## ---- ENGLISH LABEL LAYER: recode Indonesian category labels to English ----
## (display labels only; numbers/keys unchanged so all joins stay valid)
.rc<-function(v,map){ ix<-match(as.character(v),names(map)); out<-ifelse(is.na(ix),as.character(v),unname(map)[ix]); if(is.factor(v)) factor(out,levels=unname(map)[match(levels(v),names(map))][!is.na(match(levels(v),names(map)))]) else out }
.ABMAP<-c("Bayi (<1 th)"="Infant (<1 yr)","Balita (1-4 th)"="Under-5 (1-4 yr)","Anak (5-9 th)"="Child (5-9 yr)","Anak (10-14 th)"="Child (10-14 yr)","Remaja (15-17 th)"="Adolescent (15-17 yr)")
.ENTMAP<-c("1 FKTP (Primer)"="1 FKTP (Primary)","2 FKRTL Rawat Jalan"="2 FKRTL Outpatient","3 FKRTL Rawat Inap"="3 FKRTL Inpatient")
.LVLMAP<-c("FKTP (Primer)"="FKTP (Primary)","FKRTL Rawat Jalan"="FKRTL Outpatient","FKRTL Rawat Inap"="FKRTL Inpatient")
.SEVMAP<-c("1 Ringan"="1 Mild","2 Sedang"="2 Moderate","3 Berat"="3 Severe","9 Lainnya/TT"="9 Other/Unknown")
.ISLMAP<-c("Jawa"="Java","Sumatera"="Sumatra","Sulawesi"="Sulawesi","Kalimantan"="Kalimantan","Bali-Nusra"="Bali-Nusa Tenggara","Maluku-Papua"="Maluku-Papua","Tidak diketahui"="Unknown","TT"="Unknown")
.COVMAP<-c("FKTP saja"="FKTP only","FKTP + FKRTL"="FKTP + FKRTL","FKRTL saja"="FKRTL only","Lainnya"="Other")
.PBIMAP<-c("PBI (disubsidi)"="PBI (subsidised)","Non-PBI"="Non-PBI")
.SEXMAP<-c("Laki-laki"="Male","Perempuan"="Female")
.SETMAP<-c("Rawat Inap"="Inpatient","Rawat Jalan"="Outpatient")
A$meta$aband_lab<-unname(.ABMAP[A$meta$aband_lab])
relab<-function(tab,col,map){ if(!is.null(A[[tab]]) && col %in% names(A[[tab]])) A[[tab]][[col]]<<-.rc(A[[tab]][[col]],map) }
for(tb in c("strata_patient")) relab(tb,"grp",.ABMAP)
for(tb in c("prev_year","prev_island_year","entry_band","los_band","mort_band","cond_band","ncond_band","cost_band")) relab(tb,"grp",.ABMAP)
for(tb in c("entry_overall","entry_band","entry_seg")) relab(tb,"entry",.ENTMAP)
relab("util_year","level",.LVLMAP)
relab("severity","severity",.SEVMAP); relab("severity_year","severity",.SEVMAP)
for(tb in c("geo_island","geo_prov","prev_island_year","cost_island","equity_island","served_rate_prov")) relab(tb,"island",.ISLMAP)
relab("coverage","grpc",.COVMAP)
relab("equity_segment","pbi",.PBIMAP)
relab("cond_sex","sex_lab",.SEXMAP)
relab("cost_setting_year","setting",.SETMAP)
## segments (membership) : keep PBI APBN/APBD acronyms, translate worker categories
.SEGMAP<-c("Bukan Pekerja"="Non-worker","PPU"="PPU (wage earner)","PBPU (Mandiri)"="PBPU (self-paying)","PBI APBN"="PBI APBN (central)","PBI APBD"="PBI APBD (regional)")
for(tb in c("equity_segment","entry_seg")) relab(tb,"segmen",.SEGMAP)
## condition labels (Pillar F) : translate disease names, keep ICD ranges
.CONDMAP<-c(
 "ISPA (J00-06)"="URTI (J00-06)","Karies/gigi (K00-04)"="Dental caries (K00-04)","Diare/GE (A00-09 sel. tifoid)"="Diarrhoea/GE (A00-09 excl. typhoid)",
 "Dermatitis (L20-25)"="Dermatitis (L20-25)","Kondisi neonatal (P)"="Neonatal conditions (P)","Tifoid (A01)"="Typhoid (A01)",
 "Dengue (A90-91)"="Dengue (A90-91)","Pneumonia (J12-18)"="Pneumonia (J12-18)","Asma (J45-46)"="Asthma (J45-46)",
 "Otitis media (H65-66)"="Otitis media (H65-66)","Ikterus neonatal (P59)"="Neonatal jaundice (P59)","Kejang demam (R56)"="Febrile seizure (R56)",
 "Tuberkulosis (A15-19)"="Tuberculosis (A15-19)","Kelainan kongenital (Q)"="Congenital anomaly (Q)","Imunisasi (Z23-27)"="Immunisation (Z23-27)",
 "Anemia (D50-64)"="Anaemia (D50-64)","BBLR (P07)"="Low birth weight (P07)","Asfiksia lahir (P21)"="Birth asphyxia (P21)",
 "Malnutrisi (E40-46)"="Malnutrition (E40-46)","Epilepsi (G40)"="Epilepsy (G40)","Sepsis neonatal (P36)"="Neonatal sepsis (P36)",
 "Thalassemia (D56)"="Thalassaemia (D56)","Diabetes tipe-1 (E10)"="Type-1 diabetes (E10)")
for(tb in c("cond_prev","cond_band","cond_sex")) relab(tb,"condition",.CONDMAP)
## ACSC condition labels
.ACSCMAP<-c(
 "Diare/dehidrasi (A00-09,E86)"="Diarrhoea/dehydration (A00-09,E86)","Pneumonia (J13-18)"="Pneumonia (J13-18)",
 "Infeksi THT (J02-06)"="ENT infection (J02-06)","Asma (J45-46)"="Asthma (J45-46)",
 "Penyakit dapat dicegah imunisasi (tetanus/difteri/campak/gondok/polio)"="Vaccine-preventable disease (tetanus/diphtheria/measles/mumps/polio)","ISK (N39)"="UTI (N39)")
relab("acsc_breakdown","condition",.ACSCMAP)
## Table 1 group headers + remaining level labels (segments, class, sex, age, island)
.T1CHARMAP<-c("Jenis Kelamin"="Sex","Kelompok Usia"="Age group","Segmentasi"="Membership segment","Kelas Rawat"="Care class","Pulau"="Island")
.T1LVLMAP<-c(.ABMAP,.SEXMAP,.SEGMAP,.ISLMAP,"Kelas I"="Class I","Kelas II"="Class II","Kelas III"="Class III")
relab("table1","char",.T1CHARMAP); relab("table1","level",.T1LVLMAP)
