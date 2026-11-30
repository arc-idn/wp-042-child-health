# Step 7. The exhibits of the paper: one function per figure (ex_<id>) and one per table that stands alone (tb_<id>). A figure function builds the
# numbers behind the chart, writes them to outputs/tables/<name>.csv through wcsv(), keeps the companion table in the list TBLS (printed in
# Appendix A.1) and returns the chart. The code of every exhibit is the code of the earlier edition; only the title, the subtitle and the source
# line moved from inside the exhibit into its caption in the text. Reads the objects of R/03_load.R and the helpers of R/04_house.R; writes
# outputs/tables/*.csv.

# Cohort age distribution, Figure: Distribution of Served Children by Age Group. Reads A$strata_patient; writes outputs/tables/L0_strata.csv.
ex_l0_strata <- function() {
  st<-A$strata_patient|>mutate(grp=factor(grp,levels=AB))|>wcsv("L0_strata")
  p <- ggplot(st,aes(weighted,grp,fill=grp))+geom_col(width=.7)+geom_text(aes(label=paste0(fmt(weighted)," (",pc1(pct_w),")")),hjust=-0.03,size=3,color=NAVY2,fontface="bold")+
    scale_fill_manual(values=ABAND_COLS,guide="none")+scale_x_continuous(labels=label_number(scale_cut=cut_short_scale()),expand=expansion(mult=c(0,.22)))+
    labs(title="Distribution of Served Children by Age Group · Unit: unique patients",subtitle="Weighted unique patients (national projection)",x="Children (weighted)",y=NULL,caption=CAP)+th()
  p
}

# Served per year, Figure: Children Served by JKN per Year by Age Group. Reads A$prev_year, A$prev_year_total; writes outputs/tables/A1_prev_year.csv. Companion table kept in TBLS[["a1-prev-year"]].
ex_a1_prev_year <- function() {
  py<-A$prev_year|>filter(!is.na(grp))|>mutate(grp=factor(grp,levels=AB))|>wcsv("A1_prev_year")
  covid_y<-max(A$prev_year_total$wt_pts,na.rm=TRUE)*1.02
  p <- ggplot(py,aes(yr,wt_pts,fill=grp))+geom_col(width=.72)+scale_fill_manual(values=ABAND_COLS,name=NULL)+yrx()+
    annotate("rect",xmin=2019.5,xmax=2021.5,ymin=0,ymax=Inf,fill=ARC_FIX[["gold"]],alpha=.10)+
    annotate("text",x=2020.5,y=covid_y,label="COVID-19 pandemic dip\n(2020-2021)",size=2.9,color=ARC_INK,fontface="bold",lineheight=.9)+
    scale_y_continuous(labels=label_number(scale_cut=cut_short_scale()),limits=c(0,NA),expand=expansion(mult=c(0,.10)))+guides(fill=guide_legend(nrow=2))+
    labs(title="Children Served by JKN per Year by Age Group · Unit: unique patients",subtitle="Weighted unique patients. The highlighted 2020-2021 decline reflects service restrictions during the COVID-19 pandemic.",x=NULL,y="Children (weighted)",caption=CAP)+th()
  ## companion table
  pyt<-A$prev_year_total|>transmute(Year=yr,`Children (sample)`=raw_pts,`Children (weighted)`=wt_pts)|>wcsv("A1_prev_year_total")
  TBLS[["a1-prev-year"]] <<- gt::gt(pyt)|>gt::tab_header(title=gt::md("**Table A.1: Children Served by JKN per Year** · _Unit: Unique patients (weighted)_"))|>gt::fmt_number(columns=2:3,decimals=0,use_seps=TRUE)|>gt::tab_source_note(gt::md(CAP))|>gfmt()
  p
}

# Age pyramid, Figure: Age-Sex Pyramid of Served Children (0-17). Reads A$pyramid; writes outputs/tables/A2_pyramid.csv. Companion table kept in TBLS[["a2-pyramid"]].
ex_a2_pyramid <- function() {
  pyr<-A$pyramid|>mutate(sex_lab=ifelse(sex==1,"Male","Female"),wt_signed=ifelse(sex==1,-wt,wt),ageyr=as.integer(ageyr))|>wcsv("A2_pyramid")
  mx<-max(pyr$wt)
  p <- ggplot(pyr,aes(wt_signed,factor(ageyr),fill=sex_lab))+geom_col(width=.85)+scale_fill_manual(values=c("Male"=INK,"Female"=MIST),name=NULL)+
    scale_x_continuous(labels=function(x) label_number(scale_cut=cut_short_scale())(abs(x)),limits=c(-mx,mx))+guides(fill=guide_legend(nrow=1))+
    labs(title="Age-Sex Pyramid of Served Children (0-17) · Unit: unique patients",subtitle="Weighted unique patients. The under-five dominance at early ages reflects the infection burden.",x="Patients (weighted)",y="Age (years)",caption=CAP)+th()
  ## companion table
  pyrt<-pyr|>group_by(ageyr)|>summarise(Male=sum(wt[sex==1]),Female=sum(wt[sex==2]),.groups="drop")|>head(18)|>wcsv("A2_pyramid_tab")
  TBLS[["a2-pyramid"]] <<- gt::gt(pyrt)|>gt::cols_label(ageyr="Age (yr)")|>gt::tab_header(title=gt::md("**Table A.2: Children Served by Age & Sex** · _Unit: Unique patients (weighted)_"))|>gt::fmt_number(columns=2:3,decimals=0,use_seps=TRUE)|>gt::tab_source_note(gt::md(CAP))|>gfmt()
  p
}

# Geography (island), Figure: Children Served by Island. Reads A$geo_island; writes outputs/tables/A3_geo_island.csv. Companion table kept in TBLS[["a3-geo-island"]].
ex_a3_geo_island <- function() {
  gi<-A$geo_island|>mutate(island=fct_reorder(island,wt_pts))|>wcsv("A3_geo_island")
  p <- ggplot(gi,aes(wt_pts,island,fill=island))+geom_col(width=.7)+geom_text(aes(label=paste0(fmt(wt_pts)," (",pc1(pct),")")),hjust=-0.04,size=3,color=NAVY2,fontface="bold")+
    scale_fill_manual(values=ISLAND_COLS,guide="none")+scale_x_continuous(labels=label_number(scale_cut=cut_short_scale()),expand=expansion(mult=c(0,.2)))+
    labs(title="Children Served by Island · Unit: unique patients",x="Children (weighted)",y=NULL,caption=CAP)+th()
  ## companion table
  gp<-A$geo_prov|>select(Province=prov_name,Island=island,`Sample`=raw_pts,`Weighted`=wt_pts,`%`=pct)|>head(15)|>wcsv("A3_geo_prov")
  TBLS[["a3-geo-island"]] <<- gt::gt(gp)|>gt::tab_header(title=gt::md("**Table A.3: Top 15 Provinces by Children Served** · _Unit: Unique patients (weighted)_"))|>gt::fmt_number(columns=c(Sample,Weighted),decimals=0,use_seps=TRUE)|>gt::tab_source_note(gt::md(CAP))|>gfmt()
  p
}

# Trend by island, Figure: Trend in Children Served per Year by Island. Reads A$prev_island_year; writes outputs/tables/A4_prev_island_year.csv. Companion table kept in TBLS[["a4-prev-island-year"]].
ex_a4_prev_island_year <- function() {
  piy<-A$prev_island_year|>filter(island!="Unknown")|>wcsv("A4_prev_island_year")
  p <- ggplot(piy,aes(yr,wt_pts,color=island))+geom_line(linewidth=1)+geom_point(size=1.6)+
    scale_color_manual(values=ISLAND_COLS,name=NULL)+yrx()+scale_y_continuous(labels=label_number(scale_cut=cut_short_scale()),limits=c(0,NA),expand=expansion(mult=c(.02,.08)))+guides(color=guide_legend(nrow=2))+
    labs(title="Trend in Children Served per Year by Island · Unit: unique patients",subtitle="Weighted unique patients per year. Java dominates volume; all islands recovered after 2021.",x=NULL,y="Children (weighted)",caption=CAP)+th()
  ## companion table
  piyt<-piy|>tidyr::pivot_wider(id_cols=yr,names_from=island,values_from=wt_pts)|>wcsv("A4_prev_island_year_tab")
  TBLS[["a4-prev-island-year"]] <<- gt::gt(piyt)|>gt::cols_label(yr="Year")|>gt::tab_header(title=gt::md("**Table A.4: Children Served per Year by Island** · _Unit: Unique patients (weighted)_"))|>gt::fmt_number(columns=where(is.numeric),decimals=0,use_seps=TRUE)|>gt::tab_source_note(gt::md(CAP))|>gfmt()
  p
}

# Stable-subcohort validation (accrual de-bias, A5), Figure: Burden Composition: All Patients vs Stable Subcohort (2019-2022). Reads A$stable_sub; writes outputs/tables/A5_stable_sub.csv. Companion table kept in TBLS[["a5-stable-sub"]].
ex_a5_stable_sub <- function() {
  ssb<-A$stable_sub$compare|>tidyr::pivot_longer(-c(cohort,n),names_to="indicator",values_to="pct")|>
    mutate(indicator=recode(indicator,any_inp="Ever inpatient",p_ispa="URTI",p_pneumonia="Pneumonia",p_diare="Diarrhoea/GE",p_neonatal_other="Neonatal condition"),
      cohort=recode(cohort,`Semua pasien`="All patients"),cohort=gsub("Subkohort stabil","Stable subcohort",cohort))|>wcsv("A5_stable_sub")
  stab_lab<-grep("Stable",unique(ssb$cohort),value=TRUE)
  p <- ggplot(ssb,aes(indicator,pct,fill=cohort))+geom_col(position="dodge",width=.72)+geom_text(aes(label=pc1(pct)),position=position_dodge(width=.72),vjust=-0.4,size=2.5,color=LBLC)+scale_fill_manual(values=setNames(c(MIST,TEAL),c("All patients",stab_lab)),name=NULL)+scale_y_continuous(limits=c(0,NA),expand=expansion(mult=c(0,.14)))+
    labs(title="Burden Composition: All Patients vs Stable Subcohort (2019-2022) · Unit: unique patients",subtitle=sprintf("The stable subcohort (%s children, present across the window) shows higher condition prevalence because of ascertainment accumulation among long-followed children. This gap limits composition inference from the full cohort.",fmt(A$stable_sub$n_stable)),x=NULL,y="% children",caption=CAP)+th()+theme(axis.text.x=element_text(angle=10,hjust=1))
  ## companion table
  scmp<-A$stable_sub$compare|>mutate(cohort=recode(cohort,`Semua pasien`="All patients"),cohort=gsub("Subkohort stabil","Stable subcohort",cohort))
  TBLS[["a5-stable-sub"]] <<- gt::gt(scmp)|>gt::cols_label(cohort="Group of children",n="Children in the sample",any_inp="Ever inpatient",p_ispa="URTI",p_pneumonia="Pneumonia",p_diare="Diarrhoea/GE",p_neonatal_other="Neonatal condition")|>gt::tab_header(title=gt::md("**Table A.5: All Patients vs Stable Subcohort** · _% patients (weighted)_"))|>gt::fmt_number(columns=n,decimals=0,use_seps=TRUE)|>gt::fmt_number(columns=-c(cohort,n),decimals=1)|>gt::tab_source_note(gt::md(paste(CAP,"| stable subcohort: children observed in 2019 or earlier and again in 2022 or later, a check on accrual bias")))|>gfmt()
  p
}

# Children visiting per year, Figure: Number of Children Visiting JKN Services per Year. Reads A$visiting_year, A$visiting_total; writes outputs/tables/B0_visiting_year.csv. Companion table kept in TBLS[["b0-visiting-year"]].
ex_b0_visiting_year <- function() {
  vy<-A$visiting_year|>wcsv("B0_visiting_year")
  p <- ggplot(vy,aes(yr,wt_pts))+geom_col(width=.7,fill=INK)+geom_text(aes(label=label_number(scale_cut=cut_short_scale())(wt_pts)),vjust=-.5,size=3,color=NAVY2,fontface="bold")+
    yrx()+scale_y_continuous(labels=label_number(scale_cut=cut_short_scale()),limits=c(0,NA),expand=expansion(mult=c(0,.1)))+
    labs(title="Number of Children Visiting JKN Services per Year · Unit: unique patients",subtitle=sprintf("Total unique children ever visiting 2015-2024 (sample): %s",fmt(A$visiting_total$n)),x=NULL,y="Children (weighted)",caption=CAP)+th()
  ## companion table
  TBLS[["b0-visiting-year"]] <<- gt::gt(vy|>transmute(Year=yr,`Children (sample)`=raw_pts,`Children (weighted)`=wt_pts))|>gt::tab_header(title=gt::md("**Table B.0: Children Visiting per Year** · _Unit: Unique patients (weighted)_"))|>gt::fmt_number(columns=2:3,decimals=0,use_seps=TRUE)|>gt::tab_source_note(gt::md(CAP))|>gfmt()
  p
}

# Entry point (overall), Figure: Children's First-Contact Entry Point to JKN. Reads A$entry_overall; writes outputs/tables/B1_entry.csv. Companion table kept in TBLS[["b1-entry"]].
ex_b1_entry <- function() {
  eo<-A$entry_overall|>mutate(entry=factor(entry,levels=names(ENTRY_COLS)))|>wcsv("B1_entry")
  p <- ggplot(eo,aes(pct,"",fill=entry))+geom_col(width=.5)+geom_text(aes(label=pc1(pct)),position=position_stack(vjust=.5),color="white",fontface="bold",size=3.3)+
    scale_fill_manual(values=ENTRY_COLS,name=NULL)+scale_x_continuous(expand=expansion(mult=c(0,.02)))+guides(fill=guide_legend(nrow=1))+labs(title="Children's First-Contact Entry Point to JKN · Unit: unique patients",subtitle="Proportion of children by facility type at the first observed contact",x="% of children",y=NULL,caption=CAP)+th()+theme(axis.text.y=element_blank())
  ## companion table
  TBLS[["b1-entry"]] <<- gt::gt(eo|>mutate(entry=str_remove(entry,"^[0-9] "))|>select(entry,raw,wt,pct))|>gt::cols_label(entry="Entry point (first contact)",raw="Children (sample)",wt="Children (weighted)",pct="%")|>gt::tab_header(title=gt::md("**Table B.1: Children's First-Contact Entry Point** · _Unit: Unique patients_"))|>gt::fmt_number(columns=c(raw,wt),decimals=0,use_seps=TRUE)|>gt::tab_source_note(gt::md(CAP))|>gfmt()
  p
}

# By age group, Figure: First-Contact Entry Point by Age Group. Reads A$entry_band; writes outputs/tables/B2_entry_band.csv. Companion table kept in TBLS[["b2-entry-band"]].
ex_b2_entry_band <- function() {
  eb<-A$entry_band|>filter(!is.na(grp))|>mutate(grp=factor(grp,levels=AB),entry=factor(entry,levels=names(ENTRY_COLS)))|>wcsv("B2_entry_band")
  p <- ggplot(eb,aes(grp,pct,fill=entry))+geom_col(width=.72)+geom_text(aes(label=ifelse(pct>=5,pc1(pct),"")),position=position_stack(vjust=.5),color="white",size=2.8,fontface="bold")+
    scale_fill_manual(values=ENTRY_COLS,name=NULL)+scale_y_continuous(expand=expansion(mult=c(0,.04)))+guides(fill=guide_legend(nrow=1))+
    labs(title="First-Contact Entry Point by Age Group · Unit: unique patients",subtitle="Infants most often enter via inpatient care (neonatal care), differing from older groups.",x=NULL,y="% of children",caption=CAP)+th()
  ## companion table
  ebt<-eb|>select(grp,entry,raw,wt,pct)|>wcsv("B2_entry_band_tab")
  TBLS[["b2-entry-band"]] <<- gt::gt(ebt)|>gt::cols_label(grp="Age group",entry="Entry point",raw="Children (sample)",wt="Weighted",pct="%")|>gt::tab_header(title=gt::md("**Table B.2: Entry Point by Age** · _Unit: Unique patients_"))|>gt::fmt_number(columns=c(raw,wt),decimals=0,use_seps=TRUE)|>gt::tab_source_note(gt::md(CAP))|>gfmt()
  p
}

# By membership segment, Figure: First-Contact Entry Point by Membership Segment. Reads A$entry_seg; writes outputs/tables/B3_entry_seg.csv. Companion table kept in TBLS[["b3-entry-seg"]].
ex_b3_entry_seg <- function() {
  es<-A$entry_seg|>mutate(entry=factor(entry,levels=names(ENTRY_COLS)),segmen=fct_reorder(segmen,pct*(entry=="1 FKTP (Primary)")))|>wcsv("B3_entry_seg")
  p <- ggplot(es,aes(segmen,pct,fill=entry))+geom_col(width=.72)+geom_text(aes(label=ifelse(pct>=5,pc1(pct),"")),position=position_stack(vjust=.5),color="white",size=2.8,fontface="bold")+
    scale_fill_manual(values=ENTRY_COLS,name=NULL)+scale_y_continuous(expand=expansion(mult=c(0,.04)))+guides(fill=guide_legend(nrow=1))+
    labs(title="First-Contact Entry Point by Membership Segment · Unit: unique patients",subtitle="Primary-access gradient across socio-economic segments (PBI = subsidised)",x=NULL,y="% of children",caption=CAP)+th()
  ## companion table
  est<-es|>select(segmen,entry,raw,wt,pct)|>wcsv("B3_entry_seg_tab")
  TBLS[["b3-entry-seg"]] <<- gt::gt(est)|>gt::cols_label(segmen="Segment",entry="Entry point",raw="Children (sample)",wt="Weighted",pct="%")|>gt::tab_header(title=gt::md("**Table B.3: Entry Point by Segment** · _Unit: Unique patients_"))|>gt::fmt_number(columns=c(raw,wt),decimals=0,use_seps=TRUE)|>gt::tab_source_note(gt::md(CAP))|>gfmt()
  p
}

# Most frequent FKTP diagnoses, Figure: Top 15 FKTP Diagnoses in Children (code + name). Reads A$fktp_dx_top; writes outputs/tables/C1_fktp_dx.csv. Companion table kept in TBLS[["c1-fktp-dx"]].
ex_c1_fktp_dx <- function() {
  fd<-A$fktp_dx_top|>filter(icd3!="",nchar(icd3)==3)|>head(15)|>addlab()|>mutate(lbl=fct_reorder(lbl,wt))|>wcsv("C1_fktp_dx")
  p <- ggplot(fd,aes(wt,lbl))+geom_col(width=.72,fill=INK)+geom_text(aes(label=fmt(wt)),hjust=-0.04,size=2.8,color=NAVY2)+scale_x_continuous(labels=label_number(scale_cut=cut_short_scale()),expand=expansion(mult=c(0,.3)))+
    labs(title="Top 15 FKTP Diagnoses in Children (code + name) · Unit: visits",subtitle="Weighted visits, Z codes excluded",x="Visits (weighted)",y=NULL,caption=CAP)+th()
  ## companion table
  TBLS[["c1-fktp-dx"]] <<- gt::gt(fd|>select(icd3,disease,raw,wt))|>gt::cols_label(icd3="ICD-10",disease="Condition",raw="Visits (sample)",wt="Visits (weighted)")|>gt::tab_header(title=gt::md("**Table C.1: Top 15 FKTP Diagnoses** · _Unit: Visits_"))|>gt::fmt_number(columns=c(raw,wt),decimals=0,use_seps=TRUE)|>gt::tab_source_note(gt::md(CAP))|>gfmt()
  p
}

# FKTP volume per year, Figure: Children's FKTP Visit Volume per Year. Reads A$fktp_year; writes outputs/tables/C2_fktp_year.csv. Companion table kept in TBLS[["c2-fktp-year"]].
ex_c2_fktp_year <- function() {
  fy<-A$fktp_year|>wcsv("C2_fktp_year")
  p <- ggplot(fy,aes(yr,wt))+geom_col(width=.7,fill=INK)+geom_text(aes(label=label_number(scale_cut=cut_short_scale())(wt)),vjust=-.5,size=2.8,color=NAVY2,fontface="bold")+
    yrx()+scale_y_continuous(labels=label_number(scale_cut=cut_short_scale()),limits=c(0,NA),expand=expansion(mult=c(0,.1)))+
    labs(title="Children's FKTP Visit Volume per Year · Unit: visits",subtitle="Weighted visits. The 2020-2021 pandemic impact is clearly visible in primary care.",x=NULL,y="Visits (weighted)",caption=CAP)+th()
  ## companion table
  TBLS[["c2-fktp-year"]] <<- gt::gt(fy|>transmute(Year=yr,`Visits (sample)`=raw,`Visits (weighted)`=wt))|>gt::tab_header(title=gt::md("**Table C.2: FKTP Visits per Year** · _Unit: Visits_"))|>gt::fmt_number(columns=2:3,decimals=0,use_seps=TRUE)|>gt::tab_source_note(gt::md(CAP))|>gfmt()
  p
}

# Service coverage, Figure: Coverage of Children's Service Settings. Reads A$coverage; writes outputs/tables/C3_coverage.csv. Companion table kept in TBLS[["c3-coverage"]].
ex_c3_coverage <- function() {
  cov<-A$coverage|>mutate(grpc=fct_reorder(grpc,wt))|>wcsv("C3_coverage")
  p <- ggplot(cov,aes(wt,grpc,fill=grpc))+geom_col(width=.66)+geom_text(aes(label=paste0(fmt(wt)," (",pc1(pct),")")),hjust=-0.03,size=3,color=NAVY2,fontface="bold")+
    scale_fill_manual(values=c("FKTP + FKRTL"=INK,"FKTP only"=GREEN,"FKRTL only"=STEEL,"Other"=LGRAY),guide="none")+scale_x_continuous(labels=label_number(scale_cut=cut_short_scale()),expand=expansion(mult=c(0,.26)))+
    labs(title="Coverage of Children's Service Settings · Unit: unique patients",subtitle="Unique children by the combination of FKTP and FKRTL ever accessed",x="Children (weighted)",y=NULL,caption=CAP)+th()
  ## companion table
  TBLS[["c3-coverage"]] <<- gt::gt(cov|>select(grpc,wt,raw,pct))|>gt::cols_label(grpc="Service coverage",wt="Children (weighted)",raw="Children (sample)",pct="%")|>gt::tab_header(title=gt::md("**Table C.3: FKTP vs FKRTL Coverage (children)** · _Unit: Unique patients_"))|>gt::fmt_number(columns=c(wt,raw),decimals=0,use_seps=TRUE)|>gt::tab_source_note(gt::md(CAP))|>gfmt()
  p
}

# Pillar D: Referral & Connectivity, Figure: Proportion of Children's Hospital Visits with an FKTP Referral per Year. Reads A$referral_rate_year; writes outputs/tables/D1_referral.csv. Companion table kept in TBLS[["d1-referral"]].
ex_d1_referral <- function() {
  rr<-A$referral_rate_year|>mutate(setting=.rc(setting,.SETMAP))|>wcsv("D1_referral")
  p <- ggplot(rr,aes(yr,pct_via_fktp,colour=setting,group=setting))+geom_line(linewidth=1)+geom_point(size=2)+scale_colour_manual(values=SET_COLS,name=NULL)+geom_text(aes(label=pc1(pct_via_fktp)),vjust=-.9,size=2.8,show.legend=FALSE,fontface="bold")+
    yrx()+scale_y_continuous(limits=c(0,NA),expand=expansion(mult=c(0,.12)))+
    labs(title="Proportion of Children's Hospital Visits with an FKTP Referral per Year · Unit: FKRTL visits",subtitle="The referral link (FKP02) only fills in consistently from ~2018; early figures are a lower bound. The inpatient link is almost never recorded.",x=NULL,y="% of visits via FKTP referral",caption=CAP)+th()
  ## companion table
  TBLS[["d1-referral"]] <<- gt::gt(rr|>transmute(Year=yr,Setting=setting,`% via FKTP referral`=pct_via_fktp))|>gt::tab_header(title=gt::md("**Table D.1: Referral-via-FKTP per Year** · _Unit: FKRTL visits_"))|>gt::fmt_number(columns=2,decimals=1)|>gt::tab_source_note(gt::md(paste(CAP,"| FKP02 under-recorded pre-2018")))|>gfmt()
  p
}

# Referrer facility type (D2), Figure: Referrer Facility Type for Children's FKRTL Visits (FKL28). Reads A$ref_type; writes outputs/tables/D2_ref_type.csv. Companion table kept in TBLS[["d2-ref-type"]].
ex_d2_ref_type <- function() {
  .reflab<-c("Puskesmas (FKTP)"="Puskesmas (FKTP)","Rumah Sakit"="Hospital","Klinik Pratama"="Primary clinic","Dokter Umum/Praktik"="GP/private practice","Klinik Utama"="Specialist clinic","Faskes lain"="Other facility","Tidak tercatat"="Unrecorded")
  rt<-A$ref_type|>filter(!is.na(referrer)&!is.na(pct)&pct>=0.2)|>mutate(referrer=ifelse(referrer %in% names(.reflab),.reflab[referrer],referrer),referrer=fct_reorder(referrer,raw))|>wcsv("D2_ref_type")
  p <- ggplot(rt,aes(raw,referrer,fill=raw))+geom_col(width=.7)+scale_fill_gradientn(colours=SEQ[3:7],guide="none")+geom_text(aes(label=paste0(fmt(raw)," (",pc1(pct),")")),hjust=-0.03,size=2.8,color=LBLC)+scale_x_continuous(labels=label_number(scale_cut=cut_short_scale()),expand=expansion(mult=c(0,.28)))+
    labs(title="Referrer Facility Type for Children's FKRTL Visits (FKL28) · Unit: FKRTL visits",subtitle="Sample episodes. Hospitals, primary clinics and Puskesmas (FKTP) are the three commonest referrers.",x="FKRTL visits (sample)",y=NULL,caption=CAP)+th()
  ## companion table
  TBLS[["d2-ref-type"]] <<- gt::gt(A$ref_type|>filter(!is.na(referrer)&!is.na(pct)&pct>=0.2)|>mutate(referrer=ifelse(referrer %in% names(.reflab),.reflab[referrer],referrer))|>transmute(`Referrer type`=referrer,Sample=raw,Weighted=wt,`%`=pct))|>gt::tab_header(title=gt::md("**Table D.2: Referrer Type (FKL28)** · _Unit: FKRTL visits_"))|>gt::fmt_number(columns=c(Sample,Weighted),decimals=0,use_seps=TRUE)|>gt::fmt_number(columns=`%`,decimals=1)|>gt::tab_source_note(gt::md(CAP))|>gfmt()
  p
}

# Referral geography (D3), Figure: Children's Referral Geography: Referrer vs Serving Facility. Reads A$ref_geo; writes outputs/tables/D3_ref_geo.csv. Companion table kept in TBLS[["d3-ref-geo"]].
ex_d3_ref_geo <- function() {
  rgeo<-data.frame(Flow=factor(c("Within same district","Cross-district (same province)","Cross-province"),levels=c("Cross-province","Cross-district (same province)","Within same district")),
    pct=c(A$ref_geo$pct_same_kab,A$ref_geo$pct_cross_kab,A$ref_geo$pct_cross_prov))|>wcsv("D3_ref_geo")
  p <- ggplot(rgeo,aes(pct,Flow,fill=Flow))+geom_col(width=.62)+geom_text(aes(label=pc1(pct)),hjust=-0.05,size=3,color=LBLC)+scale_fill_manual(values=c("Within same district"=TEAL,"Cross-district (same province)"=AMBER,"Cross-province"=CORAL),guide="none")+scale_x_continuous(limits=c(0,100),expand=expansion(mult=c(0,.12)))+
    labs(title="Children's Referral Geography: Referrer vs Serving Facility · Unit: FKRTL visits",subtitle="% of episodes with a recorded referrer. Referrer district (FKL25/26) compared with serving-facility district (FKL05/06). Most referrals stay within the same district.",x="% of FKRTL episodes (with recorded referrer)",y=NULL,caption=CAP)+th()
  ## companion table
  TBLS[["d3-ref-geo"]] <<- gt::gt(rgeo)|>gt::tab_header(title=gt::md("**Table D.3: Referral Geography (referrer vs serving)** · _Unit: FKRTL visits_"))|>gt::cols_label(Flow="Referral flow",pct="% episodes")|>gt::fmt_number(columns=pct,decimals=1)|>gt::tab_source_note(gt::md(paste(CAP,"| referrer FKL25/26 vs serving facility FKL05/06")))|>gfmt()
  p
}

# Residence vs serving facility (E1), Figure: Child Residence vs Serving-Facility District. Reads A$geo_resfac; writes outputs/tables/E1_geo_resfac.csv. Companion table kept in TBLS[["e1-geo-resfac"]].
ex_e1_geo_resfac <- function() {
  erf<-data.frame(Flow=factor(c("Treated in residence district","Cross-district (same province)","Cross-province"),levels=c("Cross-province","Cross-district (same province)","Treated in residence district")),
    pct=c(A$geo_resfac$pct_same_kab,A$geo_resfac$pct_cross_kab,A$geo_resfac$pct_cross_prov))|>wcsv("E1_geo_resfac")
  p <- ggplot(erf,aes(pct,Flow,fill=Flow))+geom_col(width=.62)+geom_text(aes(label=pc1(pct)),hjust=-0.05,size=3,color=LBLC)+scale_fill_manual(values=c("Treated in residence district"=TEAL,"Cross-district (same province)"=AMBER,"Cross-province"=CORAL),guide="none")+scale_x_continuous(limits=c(0,100),expand=expansion(mult=c(0,.12)))+
    labs(title="Child Residence vs Serving-Facility District · Unit: FKRTL visits",subtitle="% of FKRTL episodes. Serving-facility district (FKL05/06) compared with member residence district (PSTV09/10).",x="% of FKRTL episodes",y=NULL,caption=CAP)+th()
  ## companion table
  TBLS[["e1-geo-resfac"]] <<- gt::gt(erf)|>gt::tab_header(title=gt::md("**Table Geo.1: Residence vs Serving Facility (E1)** · _Unit: FKRTL visits_"))|>gt::cols_label(Flow="Service flow",pct="% episodes")|>gt::fmt_number(columns=pct,decimals=1)|>gt::tab_source_note(gt::md(paste(CAP,"| FKL05/06 vs PSTV09/10")))|>gfmt()
  p
}

# Cross-province service seeking (E2), Figure: Children's Out-of-Province Service Seeking, by Residence Island. Reads A$geo_outdistrict; writes outputs/tables/E2_geo_outdist.csv. Companion table kept in TBLS[["e2-geo-outdist"]].
ex_e2_geo_outdist <- function() {
  eod<-A$geo_outdistrict|>filter(!is.na(island))|>mutate(island=.rc(island,.ISLMAP),island=fct_reorder(island,pct_cross_prov))|>wcsv("E2_geo_outdist")
  p <- ggplot(eod,aes(pct_cross_prov,island,fill=island))+geom_col(width=.7)+geom_text(aes(label=pc1(pct_cross_prov)),hjust=-0.06,size=3,color=LBLC)+scale_fill_manual(values=ISLAND_COLS,guide="none")+scale_x_continuous(limits=c(0,NA),expand=expansion(mult=c(0,.16)))+
    labs(title="Children's Out-of-Province Service Seeking, by Residence Island · Unit: FKRTL visits",subtitle=sprintf("%% of FKRTL episodes served in a province different from residence. The highest share is among children living in %s.",as.character(eod$island[which.max(eod$pct_cross_prov)])),x="% of episodes served cross-province",y=NULL,caption=CAP)+th()
  ## companion table
  TBLS[["e2-geo-outdist"]] <<- gt::gt(A$geo_outdistrict|>filter(!is.na(island))|>mutate(island=.rc(island,.ISLMAP))|>transmute(Island=island,Episodes=n,`Cross-province`=cross_prov,`% cross-province`=pct_cross_prov))|>gt::tab_header(title=gt::md("**Table Geo.2: Cross-Province Service by Island (E2)** · _Unit: FKRTL visits_"))|>gt::fmt_number(columns=c(Episodes,`Cross-province`),decimals=0,use_seps=TRUE)|>gt::fmt_number(columns=`% cross-province`,decimals=1)|>gt::tab_source_note(gt::md(CAP))|>gfmt()
  p
}

# Child service deserts (E3), Figure: Child Service Deserts: 12 Provinces with the Lowest Served Rate. Reads A$service_deserts; writes outputs/tables/E3_deserts.csv. Companion table kept in TBLS[["e3-deserts"]].
ex_e3_deserts <- function() {
  ed<-A$service_deserts|>filter(!is.na(prov_name)&prov_name!="TT"&!is.na(per_1000)&per_1000>0)|>arrange(per_1000)|>head(12)|>mutate(island=.rc(island,.ISLMAP),prov_name=fct_reorder(prov_name,-per_1000))|>wcsv("E3_deserts")
  p <- ggplot(ed,aes(per_1000,prov_name,fill=per_1000))+geom_col(width=.72)+scale_fill_gradientn(colours=SEQ[3:7],guide="none")+geom_text(aes(label=paste0(fmt(per_1000)," (",formatC(ratio_vs_best,format="f",digits=1),"x)")),hjust=-0.04,size=2.7,color=LBLC)+scale_x_continuous(expand=expansion(mult=c(0,.3)))+
    labs(title="Child Service Deserts: 12 Provinces with the Lowest Served Rate · Unit: patients / child JKN members",subtitle="Children served per 1,000 provincial child JKN members (period-correct child denominator). Bracket = ratio to the best province. Eastern regions lag most.",x="Children served per 1,000 provincial child JKN members",y=NULL,caption=CAP)+th()
  ## companion table
  TBLS[["e3-deserts"]] <<- gt::gt(A$service_deserts|>filter(!is.na(prov_name)&prov_name!="TT"&!is.na(per_1000)&per_1000>0)|>arrange(per_1000)|>head(12)|>mutate(island=.rc(island,.ISLMAP))|>transmute(Province=prov_name,Island=island,`Served (weighted)`=served_wt,`Child JKN members`=wt,`per 1,000`=per_1000,`Ratio vs best`=ratio_vs_best))|>gt::tab_header(title=gt::md("**Table Geo.3: Child Service Deserts (12 lowest provinces, E3)** · _Unit: patients / child JKN members_"))|>gt::fmt_number(columns=c(`Served (weighted)`,`Child JKN members`),decimals=0,use_seps=TRUE)|>gt::fmt_number(columns=c(`per 1,000`,`Ratio vs best`),decimals=1)|>gt::tab_source_note(gt::md(paste(CAP,"| denominator = provincial child JKN members (period-correct)")))|>gfmt()
  p
}

# Utilisation volume per year, Figure: Children's Visit Volume by Service Level per Year. Reads A$util_year; writes outputs/tables/E1_util_year.csv. Companion table kept in TBLS[["e1-util-year"]].
ex_e1_util_year <- function() {
  uy<-A$util_year|>mutate(level=factor(level,levels=names(LVL_COLS)))|>wcsv("E1_util_year")
  p <- ggplot(uy,aes(yr,wt_visits,color=level))+geom_line(linewidth=1)+geom_point(size=1.8)+
    scale_color_manual(values=LVL_COLS,name=NULL)+yrx()+scale_y_continuous(labels=label_number(scale_cut=cut_short_scale()),limits=c(0,NA),expand=expansion(mult=c(.02,.13)))+guides(color=guide_legend(nrow=1))+
    labs(title="Children's Visit Volume by Service Level per Year · Unit: visits",x=NULL,y="Visits (weighted)",caption=CAP)+th()
  ## companion table
  uyt<-uy|>tidyr::pivot_wider(id_cols=yr,names_from=level,values_from=wt_visits)|>wcsv("E1_util_year_tab")
  TBLS[["e1-util-year"]] <<- gt::gt(uyt)|>gt::cols_label(yr="Year")|>gt::tab_header(title=gt::md("**Table E.1: Visits by Service Level per Year** · _Unit: Visits (weighted)_"))|>gt::fmt_number(columns=where(is.numeric),decimals=0,use_seps=TRUE)|>gt::tab_source_note(gt::md(CAP))|>gfmt()
  p
}

# LOS by age, Figure: Mean Length of Stay (LOS) by Age. Reads A$los_band; writes outputs/tables/E2_los_band.csv. Companion table kept in TBLS[["e2-los-band"]].
ex_e2_los_band <- function() {
  lb<-A$los_band|>filter(!is.na(grp))|>mutate(grp=factor(grp,levels=AB))|>wcsv("E2_los_band")
  p <- ggplot(lb,aes(grp,mean_los,fill=grp))+geom_col(width=.66)+geom_text(aes(label=formatC(mean_los,format="f",digits=1)),vjust=-.5,size=3,color=NAVY2,fontface="bold")+
    scale_fill_manual(values=ABAND_COLS,guide="none")+scale_y_continuous(limits=c(0,NA),expand=expansion(mult=c(0,.12)))+
    labs(title="Mean Length of Stay (LOS) by Age · Unit: inpatient episodes",subtitle="Days; LOS is longer in infants (complex neonatal care).",x=NULL,y="Mean LOS (days)",caption=CAP)+th()
  ## companion table
  TBLS[["e2-los-band"]] <<- gt::gt(lb|>select(grp,n_inp,mean_los,median_los))|>gt::cols_label(grp="Age group",n_inp="Episodes",mean_los="Mean LOS",median_los="Median LOS")|>gt::tab_header(title=gt::md("**Table E.2: Length of Stay by Age** · _Unit: Inpatient episodes_"))|>gt::fmt_number(columns=n_inp,decimals=0,use_seps=TRUE)|>gt::tab_source_note(gt::md(CAP))|>gfmt()
  p
}

# LOS by year, Figure: Children's Mean Length of Stay (LOS) per Year. Reads A$los_year; writes outputs/tables/E3_los_year.csv. Companion table kept in TBLS[["e3-los-year"]].
ex_e3_los_year <- function() {
  ly<-A$los_year|>wcsv("E3_los_year")
  p <- ggplot(ly,aes(yr,mean_los))+geom_line(linewidth=1,color=INK)+geom_point(size=2,color=INK)+geom_text(aes(label=formatC(mean_los,format="f",digits=1)),vjust=-.9,size=2.7,color=NAVY2,fontface="bold")+
    yrx()+scale_y_continuous(limits=c(0,NA),expand=expansion(mult=c(0,.14)))+
    labs(title="Children's Mean Length of Stay (LOS) per Year · Unit: inpatient episodes",subtitle="Days. LOS stability indicates a consistent inpatient-care pattern across years.",x=NULL,y="Mean LOS (days)",caption=CAP)+th()
  ## companion table
  TBLS[["e3-los-year"]] <<- gt::gt(ly|>transmute(Year=yr,Episodes=n_inp,`Mean LOS`=mean_los,`Median LOS`=median_los))|>gt::tab_header(title=gt::md("**Table E.3: Inpatient LOS per Year** · _Unit: Inpatient episodes_"))|>gt::fmt_number(columns=Episodes,decimals=0,use_seps=TRUE)|>gt::tab_source_note(gt::md(CAP))|>gfmt()
  p
}

# Inpatient severity, Figure: Composition of Children's Inpatient Severity (INA-CBG) per Year. Reads A$severity_year; writes outputs/tables/E4_severity_year.csv. Companion table kept in TBLS[["e4-severity-year"]].
ex_e4_severity_year <- function() {
  sy<-A$severity_year|>mutate(severity=factor(severity,levels=names(SEV_COLS)))|>wcsv("E4_severity_year")
  p <- ggplot(sy,aes(yr,wt,fill=severity))+geom_col(width=.72,position="fill")+scale_fill_manual(values=SEV_COLS,name=NULL)+
    yrx()+scale_y_continuous(labels=percent,expand=expansion(mult=c(0,.02)))+guides(fill=guide_legend(nrow=1))+
    labs(title="Composition of Children's Inpatient Severity (INA-CBG) per Year · Unit: episodes",subtitle="Proportion of episodes by severity level (FKL23): FKL23 code 2 = mild, 3 = moderate, 4 = severe.",x=NULL,y="% of episodes",caption=CAP)+th()
  ## companion table
  sev_ov<-A$severity|>wcsv("E4_severity")
  TBLS[["e4-severity-year"]] <<- gt::gt(sev_ov)|>gt::cols_label(severity="Severity",raw="Episodes (sample)",wt="Episodes (weighted)")|>gt::tab_header(title=gt::md("**Table E.4: Children's Inpatient Severity (overall)** · _Unit: Episodes_"))|>gt::fmt_number(columns=c(raw,wt),decimals=0,use_seps=TRUE)|>gt::tab_source_note(gt::md(CAP))|>gfmt()
  p
}

# Inpatient diagnoses, Figure: Top 15 Inpatient Diagnoses in Children (code + name). Reads A$inp_dx_top; writes outputs/tables/E5_inp_dx.csv. Companion table kept in TBLS[["e5-inp-dx"]].
ex_e5_inp_dx <- function() {
  idx<-A$inp_dx_top|>filter(icd3!="",nchar(icd3)==3)|>head(15)|>addlab()|>mutate(lbl=fct_reorder(lbl,wt))|>wcsv("E5_inp_dx")
  p <- ggplot(idx,aes(wt,lbl))+geom_col(width=.72,fill=INK)+geom_text(aes(label=fmt(wt)),hjust=-0.04,size=2.8,color=NAVY2)+scale_x_continuous(labels=label_number(scale_cut=cut_short_scale()),expand=expansion(mult=c(0,.3)))+
    labs(title="Top 15 Inpatient Diagnoses in Children (code + name) · Unit: episodes",subtitle="Weighted episodes, Z codes excluded",x="Episodes (weighted)",y=NULL,caption=CAP)+th()
  ## companion table
  TBLS[["e5-inp-dx"]] <<- gt::gt(idx|>select(icd3,disease,raw,wt))|>gt::cols_label(icd3="ICD-10",disease="Condition (child inpatient)",raw="Episodes (sample)",wt="Episodes (weighted)")|>gt::tab_header(title=gt::md("**Table E.5: Top 15 Inpatient Diagnoses** · _Unit: Episodes_"))|>gt::fmt_number(columns=c(raw,wt),decimals=0,use_seps=TRUE)|>gt::tab_source_note(gt::md(CAP))|>gfmt()
  p
}

# Hospital outpatient diagnoses, Figure: Top 15 Hospital Outpatient Diagnoses in Children (code + name). Reads A$out_dx_top; writes outputs/tables/E6_out_dx.csv. Companion table kept in TBLS[["e6-out-dx"]].
ex_e6_out_dx <- function() {
  odx<-A$out_dx_top|>filter(icd3!="",nchar(icd3)==3)|>head(15)|>addlab()|>mutate(lbl=fct_reorder(lbl,wt))|>wcsv("E6_out_dx")
  p <- ggplot(odx,aes(wt,lbl))+geom_col(width=.72,fill=INK)+geom_text(aes(label=fmt(wt)),hjust=-0.04,size=2.8,color=NAVY2)+scale_x_continuous(labels=label_number(scale_cut=cut_short_scale()),expand=expansion(mult=c(0,.3)))+
    labs(title="Top 15 Hospital Outpatient Diagnoses in Children (code + name) · Unit: visits",subtitle="Weighted FKRTL outpatient visits, Z codes excluded",x="Visits (weighted)",y=NULL,caption=CAP)+th()
  ## companion table
  TBLS[["e6-out-dx"]] <<- gt::gt(odx|>select(icd3,disease,raw,wt))|>gt::cols_label(icd3="ICD-10",disease="Condition (hospital outpatient)",raw="Visits (sample)",wt="Visits (weighted)")|>gt::tab_header(title=gt::md("**Table E.6: Top 15 Hospital Outpatient Diagnoses** · _Unit: Visits_"))|>gt::fmt_number(columns=c(raw,wt),decimals=0,use_seps=TRUE)|>gt::tab_source_note(gt::md(CAP))|>gfmt()
  p
}

# Condition prevalence, Figure: Served Prevalence of Conditions in Children (0-17). Reads A$cond_prev; writes outputs/tables/F1_cond_prev.csv. Companion table kept in TBLS[["f1-cond-prev"]].
ex_f1_cond_prev <- function() {
  cp<-A$cond_prev|>filter(n_pts>0)|>mutate(condition=fct_reorder(condition,pct))|>wcsv("F1_cond_prev")
  p <- ggplot(cp,aes(pct,condition))+geom_col(width=.72,fill=INK)+geom_text(aes(label=paste0(pc1(pct)," (",fmt(wt_pts),")")),hjust=-0.04,size=2.6,color=NAVY2)+scale_x_continuous(expand=expansion(mult=c(0,.3)),limits=c(0,NA))+
    labs(title="Served Prevalence of Conditions in Children (0-17) · Unit: unique patients",subtitle="% of served children with >=1 condition claim (primary/secondary diagnosis, FKTP+FKRTL)",x="% of served children",y=NULL,caption=CAP)+th()
  ## companion table
  TBLS[["f1-cond-prev"]] <<- gt::gt(cp|>select(condition,n_pts,wt_pts,pct))|>gt::cols_label(condition="Condition",n_pts="Children (sample)",wt_pts="Children (weighted)",pct="% of children")|>gt::tab_header(title=gt::md("**Table F.1: Served Prevalence of Child Conditions** · _Unit: Unique patients_"))|>gt::fmt_number(columns=c(n_pts,wt_pts),decimals=0,use_seps=TRUE)|>gt::tab_source_note(gt::md(CAP))|>gfmt()
  p
}

# Conditions by age, Figure: Served Prevalence of Child Conditions by Age Group. Reads A$cond_prev, A$cond_band; writes outputs/tables/F2_cond_band.csv. Companion table kept in TBLS[["f2-cond-band"]].
ex_f2_cond_band <- function() {
  top8<-A$cond_prev|>arrange(desc(n_pts))|>head(8)|>pull(key)
  cb<-A$cond_band|>filter(key %in% top8,!is.na(grp))|>mutate(condition=str_remove(condition,"\\s*\\(.*\\)"),condition=fct_reorder(condition,pct,.fun=max))|>wcsv("F2_cond_band")
  p <- ggplot(cb,aes(grp,pct,fill=grp))+geom_col(width=.72)+facet_wrap(~condition,scales="free_y",ncol=4)+
    scale_fill_manual(values=ABAND_COLS,name=NULL)+scale_y_continuous(expand=expansion(mult=c(0,.12)),limits=c(0,NA))+guides(fill=guide_legend(nrow=2))+
    labs(title="Served Prevalence of Child Conditions by Age Group · Unit: unique patients",subtitle="% of children in each age group with >=1 condition claim (8 most frequent conditions)",x=NULL,y="% of children",caption=CAP)+th(10.5)+theme(axis.text.x=element_text(angle=35,hjust=1,size=8))
  ## companion table
  cbt<-A$cond_band|>filter(key %in% top8,!is.na(grp))|>select(grp,condition,n_pts,pct)|>tidyr::pivot_wider(id_cols=condition,names_from=grp,values_from=pct)|>wcsv("F2_cond_band_tab")
  TBLS[["f2-cond-band"]] <<- gt::gt(cbt)|>gt::cols_label(condition="Condition")|>gt::tab_header(title=gt::md("**Table F.2: Condition Prevalence (%) by Age** · _Unit: Unique patients_"))|>gt::fmt_number(columns=where(is.numeric),decimals=1)|>gt::tab_source_note(gt::md(CAP))|>gfmt()
  p
}

# Conditions by sex, Figure: Served Prevalence of Child Conditions by Sex. Reads A$cond_sex; writes outputs/tables/F3_cond_sex.csv. Companion table kept in TBLS[["f3-cond-sex"]].
ex_f3_cond_sex <- function() {
  top8<-A$cond_prev|>arrange(desc(n_pts))|>head(8)|>pull(key)   # the eight most frequent conditions, as in the figure by age
  cs<-A$cond_sex|>filter(key %in% top8)|>mutate(condition=str_remove(condition,"\\s*\\(.*\\)"),condition=fct_reorder(condition,pct,.fun=max))|>wcsv("F3_cond_sex")
  p <- ggplot(cs,aes(pct,condition,fill=sex_lab))+geom_col(width=.7,position=position_dodge(width=.74))+
    geom_text(aes(label=pc1(pct)),position=position_dodge(width=.74),hjust=-0.06,size=2.5,color=NAVY2)+
    scale_fill_manual(values=c("Male"=INK,"Female"=MIST),name=NULL)+scale_x_continuous(expand=expansion(mult=c(0,.2)),limits=c(0,NA))+guides(fill=guide_legend(nrow=1))+
    labs(title="Served Prevalence of Child Conditions by Sex · Unit: unique patients",subtitle="% of children in each sex with >=1 condition claim (8 most frequent conditions)",x="% of children",y=NULL,caption=CAP)+th()
  ## companion table
  cst<-cs|>select(condition,sex_lab,n_pts,pct)|>tidyr::pivot_wider(id_cols=condition,names_from=sex_lab,values_from=pct)|>wcsv("F3_cond_sex_tab")
  TBLS[["f3-cond-sex"]] <<- gt::gt(cst)|>gt::cols_label(condition="Condition")|>gt::tab_header(title=gt::md("**Table F.3: Condition Prevalence (%) by Sex** · _Unit: Unique patients_"))|>gt::fmt_number(columns=where(is.numeric),decimals=1)|>gt::tab_source_note(gt::md(CAP))|>gfmt()
  p
}

# Neonatal/perinatal focus, Figure: Trend in Early-Life (Perinatal) Condition Claims per Year. Reads A$neonatal_year; writes outputs/tables/F4_neonatal_year.csv. Companion table kept in TBLS[["f4-neonatal-year"]].
ex_f4_neonatal_year <- function() {
  ny<-A$neonatal_year|>select(yr,wt_lbw,wt_asfiksia,wt_sepsis,wt_jaundice)|>
    tidyr::pivot_longer(-yr,names_to="condition",values_to="wt")|>mutate(condition=recode(condition,wt_lbw="Low birth weight (P07)",wt_asfiksia="Birth asphyxia (P21)",wt_sepsis="Neonatal sepsis (P36)",wt_jaundice="Neonatal jaundice (P59)"))|>wcsv("F4_neonatal_year")
  p <- ggplot(ny,aes(yr,wt,color=condition))+geom_line(linewidth=1)+geom_point(size=1.6)+
    scale_color_manual(values=c("Low birth weight (P07)"=INK,"Birth asphyxia (P21)"=STEEL,"Neonatal sepsis (P36)"=SLATE,"Neonatal jaundice (P59)"=MIST),name=NULL)+
    yrx()+scale_y_continuous(labels=label_number(scale_cut=cut_short_scale()),limits=c(0,NA),expand=expansion(mult=c(.02,.1)))+guides(color=guide_legend(nrow=2))+
    labs(title="Trend in Early-Life (Perinatal) Condition Claims per Year · Unit: visits/episodes",subtitle="Weighted perinatal burden; low birth weight (P07) as a marker of prematurity/low birth weight.",x=NULL,y="Claims (weighted)",caption=CAP)+th()
  ## companion table
  no<-A$neonatal_overall
  not<-data.frame(Condition=c("Low birth weight (P07)","Birth asphyxia (P21)","Neonatal sepsis (P36)","Neonatal jaundice (P59)"),
    `Children (sample)`=c(no$n_lbw,no$n_asfiksia,no$n_sepsis,no$n_jaundice),check.names=FALSE)|>wcsv("F4_neonatal_overall")
  TBLS[["f4-neonatal-year"]] <<- gt::gt(not)|>gt::tab_header(title=gt::md("**Table F.4: Children with Early-Life Conditions (overall)** · _Unit: Unique patients (sample)_"))|>gt::fmt_number(columns=2,decimals=0,use_seps=TRUE)|>gt::tab_source_note(gt::md(paste(CAP,"| under-captured because the household sample under-captures infants born after the snapshot")))|>gfmt()
  p
}

# Trend in child infections, Figure: Trend in Children Served for Major Infections per Year. Reads A$infect_year; writes outputs/tables/F5_infect_year.csv. Companion table kept in TBLS[["f5-infect-year"]].
ex_f5_infect_year <- function() {
  iy<-A$infect_year|>select(yr,wt_ispa,wt_pneumonia,wt_diare,wt_dengue)|>
    tidyr::pivot_longer(-yr,names_to="condition",values_to="wt")|>mutate(condition=recode(condition,wt_ispa="URTI (J00-06)",wt_pneumonia="Pneumonia (J12-18)",wt_diare="Diarrhoea (A00,A09)",wt_dengue="Dengue (A90-91)"))|>wcsv("F5_infect_year")
  p <- ggplot(iy,aes(yr,wt,color=condition))+geom_line(linewidth=1)+geom_point(size=1.6)+
    scale_color_manual(values=c("URTI (J00-06)"=INK,"Pneumonia (J12-18)"=STEEL,"Diarrhoea (A00,A09)"=SLATE,"Dengue (A90-91)"=MIST),name=NULL)+
    yrx()+scale_y_continuous(labels=label_number(scale_cut=cut_short_scale()),limits=c(0,NA),expand=expansion(mult=c(.02,.1)))+guides(color=guide_legend(nrow=1))+
    labs(title="Trend in Children Served for Major Infections per Year · Unit: unique patients",subtitle="Weighted unique children with >=1 claim per year; the URTI/diarrhoea decline in 2020-2021 reflects the pandemic.",x=NULL,y="Children (weighted)",caption=CAP)+th()
  ## companion table
  iyt<-A$infect_year|>transmute(Year=yr,URTI=wt_ispa,Pneumonia=wt_pneumonia,Diarrhoea=wt_diare,Dengue=wt_dengue,Immunisation=wt_imun)|>wcsv("F5_infect_year_tab")
  TBLS[["f5-infect-year"]] <<- gt::gt(iyt)|>gt::tab_header(title=gt::md("**Table F.5: Children Served for Infections & Immunisation per Year** · _Unit: Unique patients (weighted)_"))|>gt::fmt_number(columns=2:6,decimals=0,use_seps=TRUE)|>gt::tab_source_note(gt::md(paste(CAP,"| immunisation via Posyandu/programme is under-recorded in claims")))|>gfmt()
  p
}

# ACSC (preventable), Figure: Children's Inpatient Admissions for Ambulatory Care Sensitive Conditions (ACSC). Reads A$acsc_breakdown, A$acsc_overall; writes outputs/tables/F6_acsc.csv. Companion table kept in TBLS[["f6-acsc"]].
ex_f6_acsc <- function() {
  ab<-A$acsc_breakdown|>filter(n_adm>0)|>mutate(condition=fct_reorder(condition,n_adm))|>wcsv("F6_acsc")
  ov<-A$acsc_overall
  p <- ggplot(ab,aes(n_adm,condition))+geom_col(width=.7,fill=INK)+geom_text(aes(label=fmt(n_adm)),hjust=-0.05,size=2.9,color=NAVY2)+scale_x_continuous(labels=label_number(scale_cut=cut_short_scale()),expand=expansion(mult=c(0,.18)))+
    labs(title="Children's Inpatient Admissions for Ambulatory Care Sensitive Conditions (ACSC) · Unit: episodes",subtitle=sprintf("%s of %s children's admissions (%s) classified as ACSC",fmt(ov$n_acsc),fmt(ov$n_adm),pc1(ov$pct_acsc)),x="Inpatient episodes (sample)",y=NULL,caption=CAP)+th()
  ## companion table
  ay<-A$acsc_year|>wcsv("F6_acsc_year")
  TBLS[["f6-acsc"]] <<- gt::gt(ay|>transmute(Year=yr,`Total admissions`=n_adm,`ACSC admissions`=n_acsc,`% ACSC`=pct_acsc))|>gt::tab_header(title=gt::md("**Table F.6: Proportion of ACSC Admissions per Year** · _Unit: Episodes_"))|>gt::fmt_number(columns=c(`Total admissions`,`ACSC admissions`),decimals=0,use_seps=TRUE)|>gt::tab_source_note(gt::md(CAP))|>gfmt()
  p
}

# Vaccine-preventable admission fraction, Figure: Vaccine-Preventable Fraction of Children's Admissions. Reads A$vpd_fraction; writes outputs/tables/F8_vpd_fraction.csv. Companion table kept in TBLS[["f8-vpd-fraction"]].
ex_f8_vpd_fraction <- function() {
  vf<-A$vpd_fraction; vpdf<-data.frame(Group=factor(c("Vaccine-preventable admission","Other admission"),levels=c("Other admission","Vaccine-preventable admission")),
    n=c(vf$n_vpd,vf$n_adm-vf$n_vpd),pct=c(vf$pct_vpd,100-vf$pct_vpd))|>wcsv("F8_vpd_fraction")
  p <- ggplot(vpdf,aes(pct,"",fill=Group))+geom_col(width=.5)+geom_text(aes(label=ifelse(pct>3,pc1(pct),"")),position=position_stack(vjust=.5),size=3.2,color="white",fontface="bold")+
    scale_fill_manual(values=c("Vaccine-preventable admission"=CORAL,"Other admission"=LGRAY),name=NULL)+scale_x_continuous(expand=expansion(mult=c(0,0)))+
    labs(title=sprintf("Vaccine-Preventable Fraction of Children's Admissions: %s (ICD-code proxy, not verified vaccination status) · Unit: episodes",pc1(vf$pct_vpd)),subtitle=sprintf("%s of %s children's admissions carry a vaccine-preventable disease code. Lower bound: some preventable causes are not distinctively coded.",fmt(vf$n_vpd),fmt(vf$n_adm)),x="% of children's admissions",y=NULL,caption=CAP)+th()+theme(axis.text.y=element_blank(),legend.position="bottom")
  ## companion table
  TBLS[["f8-vpd-fraction"]] <<- gt::gt(vpdf|>transmute(Group,`Episodes (sample)`=n,`%`=pct))|>gt::tab_header(title=gt::md("**Table F.8: Vaccine-Preventable Admission Fraction (TH_vpd)** · _Unit: Episodes_"))|>gt::fmt_number(columns=`Episodes (sample)`,decimals=0,use_seps=TRUE)|>gt::fmt_number(columns=`%`,decimals=1)|>gt::tab_source_note(gt::md(paste(CAP,"| ICD-code proxy (J13-18, A33-37, B05/B06/B26, A80), not vaccination status")))|>gfmt()
  p
}

# Immunisation vs preventable-admission chain, Figure: Immunisation -> Vaccine-Preventable Admission Chain, per Year. Reads A$vpd_year; writes outputs/tables/F8_vpd_year.csv. Companion table kept in TBLS[["f8-vpd-year"]].
ex_f8_vpd_year <- function() {
  vy<-A$vpd_year|>wcsv("F8_vpd_year")|>tidyr::pivot_longer(c(wt_imun,wt_vpd_adm),names_to="series",values_to="wt")|>
    mutate(series=recode(series,wt_imun="Immunisation visits (Z23-27)",wt_vpd_adm="Vaccine-preventable admissions"))
  p <- ggplot(vy,aes(yr,wt,color=series,group=series))+geom_line(linewidth=1)+geom_point(size=1.9)+scale_color_manual(values=c("Immunisation visits (Z23-27)"=TEAL,"Vaccine-preventable admissions"=CORAL),name=NULL)+yrx()+
    scale_y_continuous(labels=label_number(scale_cut=cut_short_scale()),limits=c(0,NA),expand=expansion(mult=c(0,.12)))+
    labs(title="Immunisation -> Vaccine-Preventable Admission Chain, per Year · Unit: weighted patients/episodes",subtitle="Claimed immunisation visits (under-recorded because Posyandu/programme delivery sits outside claims) vs vaccine-preventable admissions. A wide immunisation gap tracks a burden of admissions that should be preventable.",x=NULL,y="Weighted",caption=CAP)+th()
  ## companion table
  TBLS[["f8-vpd-year"]] <<- gt::gt(A$vpd_year|>transmute(Year=yr,`Immunisation (weighted)`=wt_imun,`VP admissions (sample)`=raw_vpd_adm,`VP admissions (weighted)`=wt_vpd_adm))|>gt::tab_header(title=gt::md("**Table F.8b: Immunisation vs Vaccine-Preventable Admissions** · _Unit: weighted patients/episodes_"))|>gt::fmt_number(columns=2:4,decimals=0,use_seps=TRUE)|>gt::tab_source_note(gt::md(paste(CAP,"| claimed immunisation under-records true coverage")))|>gfmt()
  p
}

# Mortality, Figure: Children's In-Hospital Deaths per Year (FKL14=3). Reads A$mort_inhosp_year; writes outputs/tables/F7_mort_year.csv. Companion table kept in TBLS[["f7-mort-year"]].
ex_f7_mort_year <- function() {
  my<-A$mort_inhosp_year|>wcsv("F7_mort_year")
  p <- ggplot(my,aes(yr,wt_deaths))+geom_col(width=.7,fill=INK)+geom_text(aes(label=fmt(wt_deaths)),vjust=-.5,size=2.7,color=NAVY2,fontface="bold")+
    yrx()+scale_y_continuous(labels=label_number(scale_cut=cut_short_scale()),limits=c(0,NA),expand=expansion(mult=c(0,.12)))+
    labs(title="Children's In-Hospital Deaths per Year (FKL14=3) · Unit: death episodes",subtitle="In-hospital deaths only; early neonatal and community deaths are not captured (undercount).",x=NULL,y="Deaths (weighted)",caption=CAP)+th()
  ## companion table
  mb<-A$mort_band|>filter(!is.na(grp))|>mutate(grp=factor(grp,levels=AB))|>wcsv("F7_mort_band")
  TBLS[["f7-mort-year"]] <<- gt::gt(mb|>select(grp,raw_deaths,wt_deaths))|>gt::cols_label(grp="Age group",raw_deaths="Deaths (sample)",wt_deaths="Weighted")|>gt::tab_header(title=gt::md("**Table F.7: In-Hospital Deaths by Age (under-captured)** · _Unit: Death episodes_"))|>gt::fmt_number(columns=c(raw_deaths,wt_deaths),decimals=0,use_seps=TRUE)|>gt::tab_source_note(gt::md(paste(CAP,"| in-hospital deaths only")))|>gfmt()
  p
}

# Distribution of condition count, Figure: Distribution of Monitored Condition Count in Children. Reads A$ncond_dist; writes outputs/tables/G1_ncond_dist.csv. Companion table kept in TBLS[["g1-ncond-dist"]].
ex_g1_ncond_dist <- function() {
  nd<-A$ncond_dist|>mutate(ncond_cat=factor(ncond_cat,levels=c("0","1","2","3","4+")))|>wcsv("G1_ncond_dist")
  p <- ggplot(nd,aes(ncond_cat,pct,fill=ncond_cat))+geom_col(width=.7)+geom_text(aes(label=pc1(pct)),vjust=-.5,size=3.2,color=NAVY2,fontface="bold")+
    scale_fill_manual(values=c("0"=SEQ[2],"1"=SEQ[3],"2"=SEQ[4],"3"=SEQ[5],"4+"=SEQ[6]),guide="none")+scale_y_continuous(expand=expansion(mult=c(0,.12)),limits=c(0,NA))+
    labs(title="Distribution of Monitored Condition Count in Children · Unit: unique patients",subtitle="Across 23 child condition categories (see Pillar F). Weighted.",x="Number of conditions",y="% of children",caption=CAP)+th()
  ## companion table
  TBLS[["g1-ncond-dist"]] <<- gt::gt(nd|>select(ncond_cat,raw,wt,pct))|>gt::cols_label(ncond_cat="Number of conditions",raw="Children (sample)",wt="Children (weighted)",pct="%")|>gt::tab_header(title=gt::md("**Table G.1: Distribution of Condition Count** · _Unit: Unique patients_"))|>gt::fmt_number(columns=c(raw,wt),decimals=0,use_seps=TRUE)|>gt::tab_source_note(gt::md(CAP))|>gfmt()
  p
}

# By age, Figure: Mean Number of Monitored Conditions by Age. Reads A$ncond_band; writes outputs/tables/G2_ncond_band.csv. Companion table kept in TBLS[["g2-ncond-band"]].
ex_g2_ncond_band <- function() {
  nb<-A$ncond_band|>filter(!is.na(grp))|>mutate(grp=factor(grp,levels=AB))|>wcsv("G2_ncond_band")
  p <- ggplot(nb,aes(grp,mean_ncond,fill=grp))+geom_col(width=.66)+geom_text(aes(label=formatC(mean_ncond,format="f",digits=2)),vjust=-.5,size=3,color=NAVY2,fontface="bold")+
    scale_fill_manual(values=ABAND_COLS,guide="none")+scale_y_continuous(limits=c(0,NA),expand=expansion(mult=c(0,.12)))+
    labs(title="Mean Number of Monitored Conditions by Age · Unit: unique patients",subtitle="Layered burden is highest in infants (combination of early-life conditions).",x=NULL,y="Mean number of conditions",caption=CAP)+th()
  ## companion table
  TBLS[["g2-ncond-band"]] <<- gt::gt(nb|>select(grp,n,mean_ncond,pct_2plus,pct_3plus))|>gt::cols_label(grp="Age group",n="Children (sample)",mean_ncond="Mean conditions",pct_2plus=">=2 (%)",pct_3plus=">=3 (%)")|>gt::tab_header(title=gt::md("**Table G.2: Layered Burden by Age** · _Unit: Unique patients_"))|>gt::fmt_number(columns=n,decimals=0,use_seps=TRUE)|>gt::tab_source_note(gt::md(CAP))|>gfmt()
  p
}

# Child condition co-occurrence matrix (G4), Figure: Children's Condition Co-occurrence Matrix (G4). Reads A$cooccur; writes outputs/tables/G4_cooccur.csv. Companion table kept in TBLS[["g4-cooccur"]].
ex_g4_cooccur <- function() {
  co<-A$cooccur|>filter(!is.na(both_pct))
  .comap<-c("ISPA"="URTI","Diare/GE"="Diarrhoea/GE","Malnutrisi"="Malnutrition","Anemia"="Anaemia","Asma"="Asthma","Kondisi neonatal"="Neonatal condition")
  co<-co|>mutate(row=ifelse(as.character(row) %in% names(.comap),.comap[as.character(row)],as.character(row)),col=ifelse(as.character(col) %in% names(.comap),.comap[as.character(col)],as.character(col)))
  lev<-c("URTI","Pneumonia","Diarrhoea/GE","Dengue","Malnutrition","Anaemia","Asthma","Neonatal condition")
  lev<-lev[lev %in% unique(c(co$row,co$col))]
  co<-co|>mutate(row=factor(row,levels=lev),col=factor(col,levels=rev(lev)))|>wcsv("G4_cooccur")
  p <- ggplot(co,aes(row,col,fill=both_pct))+geom_tile(color="white",linewidth=.6)+geom_text(aes(label=pc1(both_pct)),size=2.7,color=ifelse(co$both_pct>25,"white",LBLC))+scale_fill_gradient(low=SEQ[1],high=TEAL,name="% children\nwith both")+
    labs(title="Children's Condition Co-occurrence Matrix (G4) · Unit: unique patients",subtitle="% of served children with BOTH conditions (weighted). Diagonal = single-condition prevalence. The infection cluster (URTI-diarrhoea-pneumonia) is tightest.",x=NULL,y=NULL,caption=CAP)+th()+theme(axis.text.x=element_text(angle=25,hjust=1),panel.grid=element_blank())
  ## companion table
  TBLS[["g4-cooccur"]] <<- gt::gt(co|>filter(as.character(row)!=as.character(col))|>arrange(desc(both_pct))|>head(12)|>transmute(`Condition A`=row,`Condition B`=col,`% both`=both_pct,`Weighted`=n_both))|>gt::tab_header(title=gt::md("**Table G.4: Top 12 Co-occurring Pairs** · _Unit: Unique patients (weighted)_"))|>gt::fmt_number(columns=Weighted,decimals=0,use_seps=TRUE)|>gt::fmt_number(columns=`% both`,decimals=1)|>gt::tab_source_note(gt::md(CAP))|>gfmt()
  p
}

# Cost of single vs multi-condition children (G3), Figure: Mean FKRTL Cost per Child: 0-1 vs 2+ Monitored Conditions (G3). Reads A$cost_split_ncond; writes outputs/tables/G3_cost_split.csv. Companion table kept in TBLS[["g3-cost-split"]].
ex_g3_cost_split <- function() {
  cs<-A$cost_split_ncond|>filter(!is.na(grp3))|>mutate(grp3=grp3)|>wcsv("G3_cost_split")
  ratio_x<-A$cost_split_ncond$mean_cost_pp[A$cost_split_ncond$grp3=="2+ conditions (multimorbid)"]/A$cost_split_ncond$mean_cost_pp[A$cost_split_ncond$grp3=="0-1 conditions"]
  p <- ggplot(cs,aes(grp3,mean_cost_pp,fill=grp3))+geom_col(width=.55)+geom_text(aes(label=paste0("Rp",fmt(mean_cost_pp))),vjust=-.5,size=3.2,color=LBLC,fontface="bold")+
    scale_fill_manual(values=c("0-1 conditions"=TINT,"2+ conditions (multimorbid)"=LEAD),guide="none")+scale_y_continuous(labels=label_number(scale_cut=cut_short_scale()),limits=c(0,NA),expand=expansion(mult=c(0,.14)))+
    labs(title="Mean FKRTL Cost per Child: 0-1 vs 2+ Monitored Conditions (G3) · Unit: unique patients",subtitle=sprintf("Children with 2+ overlapping conditions carry %.1fx the mean cost and a far higher inpatient share (%s vs %s).",ratio_x,pc1(A$cost_split_ncond$pct_inp[A$cost_split_ncond$grp3=="2+ conditions (multimorbid)"]),pc1(A$cost_split_ncond$pct_inp[A$cost_split_ncond$grp3=="0-1 conditions"])),x=NULL,y="Mean cost per child (Rp)",caption=CAP)+th()
  ## companion table
  TBLS[["g3-cost-split"]] <<- gt::gt(cs|>transmute(Group=grp3,`Children (sample)`=n,`Children (weighted)`=wt_pts,`Mean cost/child (Rp)`=mean_cost_pp,`% inpatient`=pct_inp,`Total cost (Bn Rp)`=tot_cost_bil))|>gt::tab_header(title=gt::md("**Table G.3: Cost of Children with 0-1 vs 2+ Monitored Conditions** · _Unit: Unique patients_"))|>gt::fmt_number(columns=c(`Children (sample)`,`Children (weighted)`,`Mean cost/child (Rp)`),decimals=0,use_seps=TRUE)|>gt::fmt_number(columns=c(`% inpatient`,`Total cost (Bn Rp)`),decimals=1)|>gt::tab_source_note(gt::md(paste(CAP,"| multimorbid = >=2 monitored child conditions")))|>gfmt()
  p
}

# Cost trend, Figure: JKN FKRTL Spending on Children per Year. Reads A$cost_year_std, A$cost_latest_year, A$cost_latest_proj_bil; writes outputs/tables/H1_cost_year.csv. Companion table kept in TBLS[["h1-cost-year"]].
ex_h1_cost_year <- function() {
  cy<-A$cost_year_std|>mutate(tril=cost_bil_proj/1000)|>wcsv("H1_cost_year")
  p <- ggplot(cy,aes(yr,tril))+geom_col(width=.7,fill=INK)+geom_text(aes(label=formatC(tril,format="f",digits=2)),vjust=-.5,size=2.7,color=LBLC,fontface="bold")+yrx()+scale_y_continuous(limits=c(0,NA),expand=expansion(mult=c(0,.12)))+
    labs(title="JKN FKRTL Spending on Children per Year · Unit: rupiah, trillion (verified, FKL48)",subtitle=sprintf("Weighted national projection, per-year value (single year). Latest year %d ~ Rp %s trillion.",A$cost_latest_year,formatC(A$cost_latest_proj_bil/1000,format="f",digits=1)),x=NULL,y="Trillion Rp",caption=CAP)+th()
  ## companion table
  TBLS[["h1-cost-year"]] <<- gt::gt(cy|>transmute(Year=yr,`Claims (sample)`=n_claims_raw,`In-sample (Bn Rp)`=cost_bil_insample,`National projection (Tn Rp)`=round(tril,2),`Mean cost/claim (Rp)`=mean_cost))|>gt::tab_header(title=gt::md("**Table H.1: FKRTL Spending on Children per Year (in-sample & projection)** · _Unit: Rupiah (verified, FKL48)_"))|>gt::fmt_number(columns=c(`Claims (sample)`,`In-sample (Bn Rp)`,`Mean cost/claim (Rp)`),decimals=0,use_seps=TRUE)|>gt::fmt_number(columns=`National projection (Tn Rp)`,decimals=2)|>gt::tab_source_note(gt::md(CAP))|>gfmt()
  p
}

# Cost by setting, Figure: Children's FKRTL Spending by Setting per Year. Reads A$cost_setting_year; writes outputs/tables/H2_cost_setting_year.csv. Companion table kept in TBLS[["h2-cost-setting-year"]].
ex_h2_cost_setting_year <- function() {
  csy<-A$cost_setting_year|>wcsv("H2_cost_setting_year")
  p <- ggplot(csy,aes(yr,total_bil_idr,fill=setting))+geom_col(width=.72)+scale_fill_manual(values=c("Inpatient"=INK,"Outpatient"=STEEL),name=NULL)+
    yrx()+scale_y_continuous(labels=label_number(scale_cut=cut_short_scale()),limits=c(0,NA),expand=expansion(mult=c(0,.08)))+guides(fill=guide_legend(nrow=1))+
    labs(title="Children's FKRTL Spending by Setting per Year · Unit: rupiah, billion (verified, FKL48)",subtitle="Billion Rupiah; inpatient vs outpatient composition over time.",x=NULL,y="Billion Rp",caption=CAP)+th()
  ## companion table
  csyt<-csy|>tidyr::pivot_wider(id_cols=yr,names_from=setting,values_from=total_bil_idr)|>wcsv("H2_cost_setting_tab")
  TBLS[["h2-cost-setting-year"]] <<- gt::gt(csyt)|>gt::cols_label(yr="Year")|>gt::tab_header(title=gt::md("**Table H.2: Spending by Setting per Year** · _Unit: Billion Rp_"))|>gt::fmt_number(columns=where(is.numeric),decimals=1,use_seps=TRUE)|>gt::tab_source_note(gt::md(CAP))|>gfmt()
  p
}

# Cost by age, Figure: FKRTL Cost per Capita by Age. Reads A$cost_band; writes outputs/tables/H3_cost_band.csv. Companion table kept in TBLS[["h3-cost-band"]].
ex_h3_cost_band <- function() {
  cb2<-A$cost_band|>filter(!is.na(grp))|>mutate(grp=factor(grp,levels=AB))|>arrange(grp)|>wcsv("H3_cost_band")
  p <- ggplot(cb2,aes(grp,mean_cost_pp,fill=grp))+geom_col(width=.66)+geom_text(aes(label=fmt(mean_cost_pp)),vjust=-.5,size=2.8,color=NAVY2,fontface="bold")+
    scale_fill_manual(values=ABAND_COLS,guide="none")+scale_y_continuous(labels=label_number(scale_cut=cut_short_scale()),limits=c(0,NA),expand=expansion(mult=c(0,.12)))+
    labs(title="FKRTL Cost per Capita by Age · Unit: rupiah per patient (verified, FKL48)",subtitle="Mean cost per served child (weighted); infants are the most expensive (neonatal care).",x=NULL,y="Mean cost/patient (Rp)",caption=CAP)+th()
  ## companion table
  TBLS[["h3-cost-band"]] <<- gt::gt(cb2)|>gt::cols_label(grp="Age group",n="Children (sample)",wt_pts="Children (weighted)",tot_cost_bil="Total (Bn Rp)",mean_cost_pp="Mean cost/patient (Rp)")|>gt::tab_header(title=gt::md("**Table H.3: FKRTL Cost per Capita by Age** · _Unit: Rupiah (verified, FKL48)_"))|>gt::fmt_number(columns=c(n,wt_pts,tot_cost_bil,mean_cost_pp),decimals=0,use_seps=TRUE)|>gt::tab_source_note(gt::md(CAP))|>gfmt()
  p
}

# Cost by island, Figure: Total Children's FKRTL Spending by Island. Reads A$cost_island; writes outputs/tables/H4_cost_island.csv. Companion table kept in TBLS[["h4-cost-island"]].
ex_h4_cost_island <- function() {
  ci<-A$cost_island|>filter(island!="Unknown")|>mutate(island=fct_reorder(island,tot_cost_bil))|>wcsv("H4_cost_island")
  p <- ggplot(ci,aes(tot_cost_bil,island,fill=island))+geom_col(width=.7)+geom_text(aes(label=paste0(fmt(tot_cost_bil)," Bn")),hjust=-0.04,size=3,color=NAVY2,fontface="bold")+
    scale_fill_manual(values=ISLAND_COLS,guide="none")+scale_x_continuous(labels=label_number(scale_cut=cut_short_scale()),expand=expansion(mult=c(0,.2)))+
    labs(title="Total Children's FKRTL Spending by Island · Unit: rupiah, billion (verified, FKL48)",subtitle="Billion Rupiah per island (weighted national projection, 2015-2024)",x="Total (Bn Rp)",y=NULL,caption=CAP)+th()
  ## companion table
  TBLS[["h4-cost-island"]] <<- gt::gt(ci|>select(island,wt_pts,tot_cost_bil,mean_cost_pp))|>gt::cols_label(island="Island",wt_pts="Children (weighted)",tot_cost_bil="Total (Bn Rp)",mean_cost_pp="Cost/patient (Rp)")|>gt::tab_header(title=gt::md("**Table H.4: FKRTL Spending by Island** · _Unit: Rupiah (verified, FKL48)_"))|>gt::fmt_number(columns=c(wt_pts,tot_cost_bil,mean_cost_pp),decimals=0,use_seps=TRUE)|>gt::tab_source_note(gt::md(CAP))|>gfmt()
  p
}

# INA-CBG & concentration, Figure: 12 Most Frequent INA-CBG Groups in Children. Reads A$cbg_top; writes outputs/tables/H5_cbg_top.csv. Companion table kept in TBLS[["h5-cbg-top"]].
ex_h5_cbg_top <- function() {
  cg<-A$cbg_top|>filter(!grepl("^[0-9]+$",cbg))|>head(12)|>mutate(cbg=str_to_title(cbg),cbg=fct_reorder(cbg,n_claims))|>wcsv("H5_cbg_top")
  p <- ggplot(cg,aes(n_claims,cbg))+geom_col(width=.7,fill=INK)+geom_text(aes(label=fmt(n_claims)),hjust=-0.05,size=2.6,color=NAVY2)+scale_x_continuous(labels=label_number(scale_cut=cut_short_scale()),expand=expansion(mult=c(0,.2)))+
    labs(title="12 Most Frequent INA-CBG Groups in Children · Unit: claims",subtitle="FKRTL claim frequency (weighted by cost); numeric codes without a name are excluded.",x="Claims (sample)",y=NULL,caption=CAP)+th()
  ## companion table
  pareto<-A$pareto|>wcsv("H5_pareto")
  TBLS[["h5-cbg-top"]] <<- gt::gt(pareto)|>gt::cols_label(top_pct="Top % of children (highest cost)",spend_share="Spending share (%)")|>gt::tab_header(title=gt::md("**Table H.5: Spending Concentration (Pareto)** · share of children's FKRTL spending absorbed by the top percentiles · _Unit: Unique patients_"))|>gt::tab_source_note(gt::md(CAP))|>gfmt()
  p
}

# Rate per province, Figure: Children Served per 1,000 Child Members, by Province (top 18). Reads A$served_rate_prov; writes outputs/tables/I1_served_rate.csv. Companion table kept in TBLS[["i1-served-rate"]].
ex_i1_served_rate <- function() {
  sr<-A$served_rate_prov|>filter(!is.na(rate_per1000))|>arrange(desc(rate_per1000))|>head(18)|>mutate(prov_name=fct_reorder(prov_name,rate_per1000))|>wcsv("I1_served_rate")
  p <- ggplot(sr,aes(rate_per1000,prov_name,fill=island))+geom_col(width=.72)+geom_text(aes(label=fmt(rate_per1000)),hjust=-0.06,size=2.6,color=NAVY2)+scale_fill_manual(values=ISLAND_COLS,name=NULL)+scale_x_continuous(limits=c(0,NA),expand=expansion(mult=c(0,.14)))+guides(fill=guide_legend(nrow=1))+
    labs(title="Children Served per 1,000 Child Members, by Province (top 18) · Unit: per 1,000",x="per 1,000 child members",y=NULL,caption=CAP)+th()
  ## companion table
  TBLS[["i1-served-rate"]] <<- gt::gt(sr|>select(prov_name,island,rate_per1000))|>gt::cols_label(prov_name="Province",island="Island",rate_per1000="Served /1,000")|>gt::tab_header(title=gt::md("**Table I.1: Served Rate by Province (top 18)** · _Unit: per 1,000 child members_"))|>gt::fmt_number(columns=rate_per1000,decimals=0,use_seps=TRUE)|>gt::tab_source_note(gt::md(CAP))|>gfmt()
  p
}

# Segment gradient, Figure: Children Served per 1,000 by Membership Segment. Reads A$equity_segment; writes outputs/tables/I2_equity_segment.csv. Companion table kept in TBLS[["i2-equity-segment"]].
ex_i2_equity_segment <- function() {
  eq<-A$equity_segment|>mutate(segmen=fct_reorder(segmen,served_rate_per1000))|>wcsv("I2_equity_segment")
  p <- ggplot(eq,aes(served_rate_per1000,segmen,fill=pbi))+geom_col(width=.66)+geom_text(aes(label=fmt(served_rate_per1000)),hjust=-0.05,size=3,color=NAVY2,fontface="bold")+
    scale_fill_manual(values=c("PBI (subsidised)"=SLATE,"Non-PBI"=INK),name=NULL)+scale_x_continuous(limits=c(0,NA),expand=expansion(mult=c(0,.16)))+guides(fill=guide_legend(nrow=1))+
    labs(title="Children Served per 1,000 by Membership Segment · Unit: per 1,000",subtitle="Socio-economic gradient; PBI = government-subsidised members.",x="Served per 1,000 child members",y=NULL,caption=CAP)+th()
  ## companion table
  TBLS[["i2-equity-segment"]] <<- gt::gt(eq|>select(segmen,pbi,n_pts,served_rate_per1000,mean_visits,pct_inp,mean_cost_pp))|>gt::cols_label(segmen="Segment",pbi="Group",n_pts="Children (sample)",served_rate_per1000="Served /1,000",mean_visits="Mean visits",pct_inp="% inpatient",mean_cost_pp="Cost/patient (Rp)")|>gt::tab_header(title=gt::md("**Table I.2: Utilisation & Served Rate by Segment (SES)** · _Unit: Unique patients_"))|>gt::fmt_number(columns=c(n_pts,served_rate_per1000,mean_cost_pp),decimals=0,use_seps=TRUE)|>gt::tab_source_note(gt::md(CAP))|>gfmt()
  p
}

# Utilisation & cost per island, Figure: Mean Visits per Served Child by Island. Reads A$equity_island; writes outputs/tables/I3_equity_island.csv. Companion table kept in TBLS[["i3-equity-island"]].
ex_i3_equity_island <- function() {
  ei<-A$equity_island|>filter(island!="Unknown")|>mutate(island=fct_reorder(island,mean_visits))|>wcsv("I3_equity_island")
  p <- ggplot(ei,aes(mean_visits,island,fill=island))+geom_col(width=.66)+geom_text(aes(label=formatC(mean_visits,format="f",digits=1)),hjust=-0.06,size=3,color=NAVY2,fontface="bold")+
    scale_fill_manual(values=ISLAND_COLS,guide="none")+scale_x_continuous(limits=c(0,NA),expand=expansion(mult=c(0,.12)))+
    labs(title="Mean Visits per Served Child by Island · Unit: visits/patient",subtitle="Utilisation intensity; Java highest, Maluku-Papua lowest (access).",x="Mean visits per child",y=NULL,caption=CAP)+th()
  ## companion table
  TBLS[["i3-equity-island"]] <<- gt::gt(ei|>select(island,n_pts,mean_visits,pct_inp,mean_cost_pp))|>gt::cols_label(island="Island",n_pts="Children (sample)",mean_visits="Mean visits",pct_inp="% inpatient",mean_cost_pp="Cost/patient (Rp)")|>gt::tab_header(title=gt::md("**Table I.3: Utilisation by Island** · _Unit: Unique patients_"))|>gt::fmt_number(columns=c(n_pts,mean_cost_pp),decimals=0,use_seps=TRUE)|>gt::tab_source_note(gt::md(CAP))|>gfmt()
  p
}

# Per-capita utilisation per year, Figure: Mean Claims per Visiting Child, per Year. Reads A$visits_per_child_year; writes outputs/tables/I4_visits_per_child.csv. Companion table kept in TBLS[["i4-visits-per-child"]].
ex_i4_visits_per_child <- function() {
  vpc<-A$visits_per_child_year|>wcsv("I4_visits_per_child")
  p <- ggplot(vpc,aes(yr,claims_per_child))+geom_line(linewidth=1,color=INK)+geom_point(size=2,color=INK)+geom_text(aes(label=formatC(claims_per_child,format="f",digits=2)),vjust=-.9,size=2.7,color=NAVY2,fontface="bold")+
    yrx()+scale_y_continuous(limits=c(0,NA),expand=expansion(mult=c(0,.14)))+
    labs(title="Mean Claims per Visiting Child, per Year · Unit: claims/patient",subtitle="Annual utilisation intensity per child accessing services.",x=NULL,y="Claims per child",caption=CAP)+th()
  ## companion table
  TBLS[["i4-visits-per-child"]] <<- gt::gt(vpc|>transmute(Year=yr,Claims=n_claims,`Unique children`=n_pts,`Claims/child`=claims_per_child))|>gt::tab_header(title=gt::md("**Table I.4: Claims per Child per Year** · _Unit: Claims & unique patients_"))|>gt::fmt_number(columns=c(Claims,`Unique children`),decimals=0,use_seps=TRUE)|>gt::tab_source_note(gt::md(CAP))|>gfmt()
  p
}

# Inverse care law & served rate by segment (I4), Figure: Children Served per 1,000 Child JKN Members, by Segment (SES proxy = JKN segment). Reads A$served_rate_seg, A$icl_text; writes outputs/tables/I5_served_rate_seg.csv. Companion table kept in TBLS[["i5-served-rate-seg"]].
ex_i5_served_rate_seg <- function() {
  .segm2<-c("Bukan Pekerja"="Non-worker","PPU"="PPU (wage earner)","PBPU (Mandiri)"="PBPU (self-paying)","PBI APBN"="PBI APBN (central)","PBI APBD"="PBI APBD (regional)")
  srs<-A$served_rate_seg$rate_tbl|>filter(!is.na(per_1000))|>mutate(segmen=ifelse(segmen %in% names(.segm2),.segm2[segmen],segmen),segmen=fct_reorder(segmen,per_1000),grp=ifelse(seg %in% c(2,3),"PBI (subsidised poor)","Non-PBI"))|>wcsv("I5_served_rate_seg")
  p <- ggplot(srs,aes(per_1000,segmen,fill=grp))+geom_col(width=.66)+geom_text(aes(label=formatC(per_1000,format="f",digits=1)),hjust=-0.06,size=3,color=LBLC)+scale_fill_manual(values=c("PBI (subsidised poor)"=AMBER,"Non-PBI"=TEAL),name=NULL)+scale_x_continuous(limits=c(0,NA),expand=expansion(mult=c(0,.16)))+
    labs(title="Children Served per 1,000 Child JKN Members, by Segment (SES proxy = JKN segment) · Unit: per 1,000",subtitle=A$icl_text,x="Children served per 1,000 child JKN members in segment",y=NULL,caption=CAP)+th()
  ## companion table
  TBLS[["i5-served-rate-seg"]] <<- gt::gt(A$served_rate_seg$rate_tbl|>filter(!is.na(per_1000))|>mutate(segmen=ifelse(segmen %in% names(.segm2),.segm2[segmen],segmen))|>transmute(Segment=segmen,`Served (weighted)`=served_wt,`Child JKN members`=member_wt,`per 1,000`=per_1000))|>gt::tab_header(title=gt::md("**Table I.5: Served Rate by Segment (I4)** · _Unit: patients / child JKN members_"))|>gt::fmt_number(columns=c(`Served (weighted)`,`Child JKN members`),decimals=0,use_seps=TRUE)|>gt::fmt_number(columns=`per 1,000`,decimals=1)|>gt::tab_source_note(gt::md(paste(CAP,"| denominator = same-segment child JKN members; PBPU vs PBI = inverse care law")))|>gfmt()
  p
}

# SES gradient & Concentration Index (I5-I6), Figure: Concentration Index for Child Health (SES rank proxy = JKN segment). Reads A$ci_visits, A$ci_inp, A$ci_ncond, A$ses_gradient_inp; writes outputs/tables/I6_conc_index.csv. Companion table kept in TBLS[["i6-conc-index"]].
ex_i6_conc_index <- function() {
  cid<-data.frame(Measure=c("CI utilisation (visits)","CI ever inpatient","CI condition count"),
    CI=c(A$ci_visits$CI,A$ci_inp$CI,A$ci_ncond$CI))|>filter(!is.na(CI))|>mutate(Measure=fct_reorder(Measure,CI))|>wcsv("I6_conc_index")
  p <- ggplot(cid,aes(CI,Measure,fill=CI>0))+geom_col(width=.6)+geom_vline(xintercept=0,linetype="dashed",color=GREY)+geom_text(aes(label=formatC(CI,format="f",digits=3),hjust=ifelse(CI>0,-0.2,1.2)),size=3,color=LBLC)+scale_fill_manual(values=c("TRUE"=CORAL,"FALSE"=SKY),name=NULL,labels=c("TRUE"="Pro-richer (CI>0)","FALSE"="Pro-poor (CI<0)"))+scale_x_continuous(expand=expansion(mult=c(.20,.20)))+
    labs(title="Concentration Index for Child Health (SES rank proxy = JKN segment) · Unit: index",subtitle=sprintf("CI>0 = concentrated among 'better-off' segments; CI<0 = pro-poor. Inpatient gradient test: chi2=%s, p<0.001, Cramer V=%s (weak effect).",formatC(A$ses_gradient_inp$chisq,format="f",digits=0),formatC(A$ses_gradient_inp$cramers_v,format="f",digits=3)),x="Concentration Index (CI)",y=NULL,caption=CAP)+th()
  ## companion table
  TBLS[["i6-conc-index"]] <<- gt::gt(cid)|>gt::cols_label(Measure="Outcome measure",CI="Concentration Index")|>gt::tab_header(title=gt::md("**Table I.6: Concentration Index (I6)** · _Unit: index (SES proxy = segment)_"))|>gt::fmt_number(columns=CI,decimals=3)|>gt::tab_source_note(gt::md(paste(CAP,"| CI in [-1,1]; SES rank proxy = JKN segment, NOT household wealth")))|>gfmt()
  p
}

# SES gradient & Concentration Index (I5-I6), Figure: SES Gradient: % of Children Ever Inpatient, by Segment (SES proxy = JKN segment). Reads A$ses_gradient_inp; writes outputs/tables/I6_ses_gradient.csv. Companion table kept in TBLS[["i6-ses-gradient"]].
ex_i6_ses_gradient <- function() {
  .segm3<-c("Bukan Pekerja"="Non-worker","PPU"="PPU (wage earner)","PBPU (Mandiri)"="PBPU (self-paying)","PBI APBN"="PBI APBN","PBI APBD"="PBI APBD")
  sg<-A$ses_gradient_inp$table|>mutate(seg=ifelse(seg %in% names(.segm3),.segm3[seg],seg),seg=fct_reorder(seg,pct_pos))|>wcsv("I6_ses_gradient")
  p <- ggplot(sg,aes(pct_pos,seg,fill=seg))+geom_col(width=.66)+geom_text(aes(label=pc1(pct_pos)),hjust=-0.06,size=3,color=LBLC)+scale_fill_manual(values=rep(LEAD,5),guide="none")+scale_x_continuous(limits=c(0,NA),expand=expansion(mult=c(0,.12)))+
    labs(title="SES Gradient: % of Children Ever Inpatient, by Segment (SES proxy = JKN segment) · Unit: unique patients",subtitle=sprintf("Chi-square segment x inpatient: chi2=%s (df=%s), p<0.001, Cramer V=%s. Statistically significant but weak effect.",formatC(A$ses_gradient_inp$chisq,format="f",digits=0),A$ses_gradient_inp$df,formatC(A$ses_gradient_inp$cramers_v,format="f",digits=3)),x="% of children ever inpatient (weighted)",y=NULL,caption=CAP)+th()
  ## companion table
  TBLS[["i6-ses-gradient"]] <<- gt::gt(A$ses_gradient_inp$table|>mutate(seg=ifelse(seg %in% names(.segm3),.segm3[seg],seg))|>transmute(Segment=seg,Sample=n,`% ever inpatient`=pct_pos))|>gt::tab_header(title=gt::md("**Table I.6b: SES Gradient (chi-square + Cramer V)** · _Unit: Unique patients_"))|>gt::fmt_number(columns=Sample,decimals=0,use_seps=TRUE)|>gt::fmt_number(columns=`% ever inpatient`,decimals=1)|>gt::tab_source_note(gt::md(paste(CAP,"| unweighted test; weighted % shown")))|>gfmt()
  p
}

# Age-standardised ratio (I7), Figure: Age-Standardised Burden Ratio by Segment (SP2020 standard). Reads A$age_std_seg; writes outputs/tables/I7_age_std_seg.csv. Companion table kept in TBLS[["i7-age-std-seg"]].
ex_i7_age_std_seg <- function() {
  .segm4<-c("Bukan Pekerja"="Non-worker","PPU"="PPU (wage earner)","PBPU (Mandiri)"="PBPU (self-paying)","PBI APBN"="PBI APBN","PBI APBD"="PBI APBD")
  asg<-A$age_std_seg|>filter(!is.na(std_ratio)&group!="Missing")|>mutate(group=ifelse(group %in% names(.segm4),.segm4[group],group),group=fct_reorder(group,std_ratio))|>wcsv("I7_age_std_seg")
  p <- ggplot(asg,aes(std_ratio,group,fill=std_ratio>1))+geom_col(width=.66)+geom_vline(xintercept=1,linetype="dashed",color=GREY)+geom_text(aes(label=formatC(std_ratio,format="f",digits=3),hjust=ifelse(std_ratio>1,-0.2,1.2)),size=3,color=LBLC)+scale_fill_manual(values=c("TRUE"=CORAL,"FALSE"=SKY),name=NULL,labels=c("TRUE"="Above cohort composition","FALSE"="Below cohort composition"))+scale_x_continuous(expand=expansion(mult=c(.14,.16)))+
    labs(title="Age-Standardised Burden Ratio by Segment (SP2020 standard) · Unit: ratio",subtitle="Each segment's age composition relative to the whole cohort, standardised to the 2020 Indonesia population age structure. The ratio is near 1 because the child age span (0-17) is narrow, so composition is similar across segments.",x="Age-standardised ratio (cohort=1)",y=NULL,caption=CAP)+th()
  ## companion table
  TBLS[["i7-age-std-seg"]] <<- gt::gt(A$age_std_seg|>filter(!is.na(std_ratio)&group!="Missing")|>mutate(group=ifelse(group %in% names(.segm4),.segm4[group],group))|>transmute(Segment=group,`Patients (weighted)`=crude_n,`Age-std ratio`=std_ratio))|>gt::tab_header(title=gt::md("**Table I.7: Age-Standardised Ratio (I7)** · _Unit: patients / index_"))|>gt::fmt_number(columns=`Patients (weighted)`,decimals=0,use_seps=TRUE)|>gt::fmt_number(columns=`Age-std ratio`,decimals=3)|>gt::tab_source_note(gt::md(paste(CAP,"| direct standardisation to SP2020 age structure; ratio relative to cohort composition")))|>gfmt()
  p
}

# Representation index (served vs child population) (I1), Figure: Representation Index: Served Children's Share vs Child JKN Population Share (I1). Reads A$repr_index; writes outputs/tables/I1b_repr_index.csv. Companion table kept in TBLS[["i1b-repr-index"]].
ex_i1b_repr_index <- function() {
  .rchar<-c("Jenis Kelamin"="Sex","Kelompok Usia"="Age group","Segmentasi"="Membership segment","Kelas Rawat"="Care class","Pulau"="Island")
  .rlvl<-c(.ABMAP,.SEXMAP,.SEGMAP,.ISLMAP,"Kelas I"="Class I","Kelas II"="Class II","Kelas III"="Class III")
  ri<-A$repr_index|>filter(!is.na(repr))|>mutate(char=ifelse(char %in% names(.rchar),.rchar[char],char),level=ifelse(level %in% names(.rlvl),.rlvl[level],level),lbl=paste0(char,": ",level),lbl=fct_reorder(lbl,repr))|>wcsv("I1b_repr_index")
  p <- ggplot(ri,aes(repr,lbl,fill=repr>1))+geom_col(width=.72)+geom_vline(xintercept=1,linetype="dashed",color=GREY)+geom_text(aes(label=formatC(repr,format="f",digits=2),hjust=ifelse(repr>1,-0.2,1.2)),size=2.6,color=LBLC)+scale_fill_manual(values=c("TRUE"=TEAL,"FALSE"=CORAL),name=NULL,labels=c("TRUE"="Over-represented","FALSE"="Under-represented"))+scale_x_continuous(expand=expansion(mult=c(.05,.14)))+
    labs(title="Representation Index: Served Children's Share vs Child JKN Population Share (I1) · Unit: ratio",subtitle="Ratio of Overall share to general child-population share. >1 = group over-represented among the served; <1 = under-represented (potential under-service).",x="Representation index (child population=1)",y=NULL,caption=CAP)+th()
  ## companion table
  TBLS[["i1b-repr-index"]] <<- gt::gt(ri|>transmute(Characteristic=char,Category=level,`% Served`=Overall,`% Child pop`=GeneralPop,`Representation index`=repr))|>gt::tab_header(title=gt::md("**Table I.1b: Representation Index (I1)** · _% per characteristic_"))|>gt::fmt_number(columns=c(`% Served`,`% Child pop`),decimals=1)|>gt::fmt_number(columns=`Representation index`,decimals=2)|>gt::tab_source_note(gt::md(CAP))|>gfmt()
  p
}

# Foundation: cohort, definitions, and sample design, Table L0.1: Cohort Flow (STROBE). Reads A$cohort_flow; writes outputs/tables/L0_cohort_flow.csv.
tb_cohort_flow <- function() {
  cf<-A$cohort_flow
  flow<-data.frame(Stage=c("Regular-sample members aged 0-17 (latest snapshot)","Analytic cohort 0-17 with >=1 claim","  with an FKTP claim","  with an FKRTL claim","  with >=1 inpatient stay"),
    `Patients (sample)`=c(cf$member_child,cf$analytic_cohort,cf$fktp_pts,cf$fkrtl_pts,cf$inp_pts),check.names=FALSE)|>wcsv("L0_cohort_flow")
  gt::gt(flow)|>gt::tab_header(title=gt::md("**Table L0.1: Cohort Flow (STROBE)** _Unit: Unique patients (sample)_"))|>gt::fmt_number(columns=2,decimals=0,use_seps=TRUE)|>gt::tab_source_note(gt::md(CAP))|>gfmt()
}

# Table 1 - Characteristics, Table 1: Characteristics of Served Children vs the JKN Child Population. Reads A$table1_n, A$table1; writes nothing.
tb_table1 <- function() {
  n1<-A$table1_n
  gt::gt(A$table1,groupname_col="char",rowname_col="level")|>
    gt::tab_header(title=gt::md(sprintf("**Table 1: Characteristics of Served Children vs the JKN Child Population** _%%%% per column_  ·  FKTP n=%s · FKRTL n=%s · Overall n=%s · GenPop n=%s",fmt(n1$raw[n1$kolom=="FKTP"]),fmt(n1$raw[n1$kolom=="FKRTL"]),fmt(n1$raw[n1$kolom=="Overall"]),fmt(n1$raw[n1$kolom=="GenPop"]))))|>
    gt::cols_label(FKTP="FKTP %",FKRTL="FKRTL %",Overall="Overall %",GeneralPop="General children %")|>
    gt::fmt_number(columns=c(FKTP,FKRTL,Overall,GeneralPop),decimals=1)|>gt::sub_missing(columns=everything(),missing_text="-")|>
    gt::tab_source_note(gt::md(CAP))|>gfmt()
}

# Consistency validation (QA), Table Q.1: Numeric Consistency Validator. Reads A$validator; writes outputs/tables/Q2_validator.csv.
tb_validator <- function() {
  qv<-A$validator|>wcsv("Q2_validator")
  gt::gt(qv|>select(check,observed,expected,status))|>gt::cols_label(check="Check",observed="Observed",expected="Expected",status="Status")|>gt::tab_header(title=gt::md("**Table Q.1: Numeric Consistency Validator** · _automated checks_"))|>gt::tab_style(style=gt::cell_text(weight="bold"),locations=gt::cells_body(columns=status))|>gt::tab_source_note(gt::md(CAP))|>gfmt()
}

# The pathway of a child in JKN and what claims record at each step (Conceptual framework); reads nothing; writes outputs/tables/framework_fig1.csv.
f_framework <- function() {
  wrap <- function(x, w = 17) vapply(x, function(s) paste(strwrap(s, w), collapse = "\n"), "")
  step <- c("Illness or need in the community", "Contact with primary care (FKTP)", "Referral to a hospital (FKRTL)", "Hospital care and the case-based package", "Outcome and payment")
  seen <- c("Not recorded: only the child who reaches a covered service appears", "Diagnosis, visit and immunisation at primary care; capitation, so no fee per visit",
            "Referral marker, type of the referring facility and district of referral", "Diagnoses, level of care, stay, severity and INA-CBG package", "Length of stay, discharge status and verified amount")
  hyp  <- c("H1", "H2, H3", "H3", "H4, H5", "H6, H7")
  xmin <- 1 + (0:4) * 19.8; w <- 17.8
  top  <- data.frame(x0 = xmin, x1 = xmin + w, y0 = 46, y1 = 66, lab = wrap(step), tag = hyp)
  mid  <- data.frame(x0 = xmin, x1 = xmin + w, y0 = 18, y1 = 38, lab = wrap(seen))
  out  <- data.frame(x0 = 1, x1 = 99, y0 = 3, y1 = 12,
    lab = "Outside claims: children who do not seek care, immunisation delivered by programmes and integrated health posts, anthropometry, birth weight, deaths outside hospital, household wealth, care paid out of pocket")
  wcsv(rbind(data.frame(row = "pathway", label = step), data.frame(row = "recorded in claims", label = seen), data.frame(row = "outside claims", label = out$lab)), "framework_fig1")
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
