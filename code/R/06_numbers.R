# Step 6. The number register: every number quoted in the text of the paper is computed here once and read in the text as N$key$text. The numbers
# come from the aggregate tables of list A (R/03_load.R), from the patient table, or, for numbers of the literature, from the source named in the
# comment of the line. Reads list A and the helpers of R/05_text_helpers.R; writes nothing (outputs/_numbers.csv is written at the end of the render).

fm  <- function(x, d = 0) f(x, d)                          # a count or a number with d decimals
pp  <- function(x, d = 1) pct(x, d)                        # x already in per cent
mil <- function(x, d = 1) paste(f(x / 1e6, d), "million")  # a count in millions
rg  <- function(key, value, text) invisible(num(key, value, text))
get1 <- function(df, col, ...) { w <- Reduce(`&`, list(...), TRUE); v <- df[[col]][w]; stopifnot(length(v) == 1); v }
at  <- function(df, yr, col) get1(df, col, df$yr == yr)

## ---- cohort, weights and checks ----------------------------------------------------------------------------------------
rg("n_cohort", A$cohort_flow$analytic_cohort, fm(A$cohort_flow$analytic_cohort))
rg("n_member_child", A$cohort_flow$member_child, fm(A$cohort_flow$member_child))
rg("w_cohort", sum(A$strata_patient$weighted), fm(sum(A$strata_patient$weighted)))
rg("w_min", min(A$pt$w), fm(min(A$pt$w), 1)); rg("w_max", max(A$pt$w), fm(max(A$pt$w), 0)); rg("w_med", median(A$pt$w), fm(median(A$pt$w), 1))
sc <- A$stable_sub$compare
rg("n_stable", A$stable_sub$n_stable, fm(A$stable_sub$n_stable))
rg("stab_inp", sc$any_inp[2], pp(sc$any_inp[2])); rg("stab_urti", sc$p_ispa[2], pp(sc$p_ispa[2]))
rg("all_inp", sc$any_inp[1], pp(sc$any_inp[1])); rg("all_urti", sc$p_ispa[1], pp(sc$p_ispa[1]))
rg("inp_weighted", sc$any_inp[1], pp(sc$any_inp[1])); rg("inp_sample", 100 * mean(A$pt$any_inp), pp(100 * mean(A$pt$any_inp)))
rg("raw_match", A$raw_check$matched, fm(A$raw_check$matched)); rg("raw_of", A$raw_check$of, fm(A$raw_check$of))
rg("val_ok", sum(A$validator$status == "OK"), fm(sum(A$validator$status == "OK"))); rg("val_n", nrow(A$validator), fm(nrow(A$validator)))
ly <- A$los_year
rg("inp_drop1617", 100 * (1 - at(ly, 2017, "n_inp") / at(ly, 2016, "n_inp")), pp(100 * (1 - at(ly, 2017, "n_inp") / at(ly, 2016, "n_inp"))))
ny <- A$neonatal_year
rg("lbw16", at(ny, 2016, "wt_lbw"), fm(at(ny, 2016, "wt_lbw"))); rg("lbw17", at(ny, 2017, "wt_lbw"), fm(at(ny, 2017, "wt_lbw")))
rg("lbw_drop1617", 100 * (1 - at(ny, 2017, "wt_lbw") / at(ny, 2016, "wt_lbw")), pp(100 * (1 - at(ny, 2017, "wt_lbw") / at(ny, 2016, "wt_lbw"))))
rg("lbw_lo", min(ny$wt_lbw[ny$yr >= 2017]), fm(min(ny$wt_lbw[ny$yr >= 2017]))); rg("lbw_hi", max(ny$wt_lbw[ny$yr >= 2017]), fm(max(ny$wt_lbw[ny$yr >= 2017])))
no <- A$neonatal_overall
rg("n_jaund", no$n_jaundice, fm(no$n_jaundice)); rg("n_asph", no$n_asfiksia, fm(no$n_asfiksia)); rg("n_lbw", no$n_lbw, fm(no$n_lbw)); rg("n_sepsis", no$n_sepsis, fm(no$n_sepsis))

## ---- RQ1: children served per year -------------------------------------------------------------------------------------
pyt <- A$prev_year_total
for (y in c(15, 19, 21, 24)) rg(paste0("w", y), at(pyt, 2000 + y, "wt_pts"), fm(at(pyt, 2000 + y, "wt_pts")))
rg("raw15", at(pyt, 2015, "raw_pts"), fm(at(pyt, 2015, "raw_pts"))); rg("raw24", at(pyt, 2024, "raw_pts"), fm(at(pyt, 2024, "raw_pts")))
rg("pand_drop", 100 * (1 - N$w21$value / N$w19$value), pp(100 * (1 - N$w21$value / N$w19$value)))
rg("ratio24_19", 100 * N$w24$value / N$w19$value, pp(100 * N$w24$value / N$w19$value))
rg("w_fold", N$w24$value / N$w15$value, fm(N$w24$value / N$w15$value, 1)); rg("vis_fold", at(A$visiting_year, 2024, "wt_pts") / at(A$visiting_year, 2015, "wt_pts"), fm(at(A$visiting_year, 2024, "wt_pts") / at(A$visiting_year, 2015, "wt_pts"), 1))
py <- A$prev_year
u5sh <- function(y) 100 * sum(py$wt_pts[py$yr == y & py$grp %in% AB[1:2]]) / sum(py$wt_pts[py$yr == y & !is.na(py$grp)])
rg("u5_15", u5sh(2015), pp(u5sh(2015))); rg("u5_24", u5sh(2024), pp(u5sh(2024)))

## ---- RQ2: profile and geography ------------------------------------------------------------------------------------------
t1 <- A$table1
t1v <- function(ch, lv, col) get1(t1, col, t1$char == ch, t1$level == lv)
rg("u5_cohort", t1v("Age group", AB[1], "Overall") + t1v("Age group", AB[2], "Overall"), pp(t1v("Age group", AB[1], "Overall") + t1v("Age group", AB[2], "Overall")))
rg("u5_genpop", t1v("Age group", AB[1], "GeneralPop") + t1v("Age group", AB[2], "GeneralPop"), pp(t1v("Age group", AB[1], "GeneralPop") + t1v("Age group", AB[2], "GeneralPop")))
rg("old_cohort", t1v("Age group", AB[4], "Overall") + t1v("Age group", AB[5], "Overall"), pp(t1v("Age group", AB[4], "Overall") + t1v("Age group", AB[5], "Overall")))
rg("old_genpop", t1v("Age group", AB[4], "GeneralPop") + t1v("Age group", AB[5], "GeneralPop"), pp(t1v("Age group", AB[4], "GeneralPop") + t1v("Age group", AB[5], "GeneralPop")))
rg("male_cohort", t1v("Sex", "Male", "Overall"), pp(t1v("Sex", "Male", "Overall"))); rg("male_genpop", t1v("Sex", "Male", "GeneralPop"), pp(t1v("Sex", "Male", "GeneralPop")))
rg("ppu_cohort", t1v("Membership segment", "PPU (wage earner)", "Overall"), pp(t1v("Membership segment", "PPU (wage earner)", "Overall")))
rg("ppu_genpop", t1v("Membership segment", "PPU (wage earner)", "GeneralPop"), pp(t1v("Membership segment", "PPU (wage earner)", "GeneralPop")))
rg("apbd_cohort", t1v("Membership segment", "PBI APBD (regional)", "Overall"), pp(t1v("Membership segment", "PBI APBD (regional)", "Overall")))
rg("apbd_genpop", t1v("Membership segment", "PBI APBD (regional)", "GeneralPop"), pp(t1v("Membership segment", "PBI APBD (regional)", "GeneralPop")))
rg("c3_cohort", t1v("Care class", "Class III", "Overall"), pp(t1v("Care class", "Class III", "Overall"))); rg("c3_genpop", t1v("Care class", "Class III", "GeneralPop"), pp(t1v("Care class", "Class III", "GeneralPop")))
rg("inf_cohort", t1v("Age group", AB[1], "Overall"), pp(t1v("Age group", AB[1], "Overall"))); rg("inf_genpop", t1v("Age group", AB[1], "GeneralPop"), pp(t1v("Age group", AB[1], "GeneralPop")))
rg("inf_fktp", t1v("Age group", AB[1], "FKTP"), pp(t1v("Age group", AB[1], "FKTP"))); rg("inf_fkrtl", t1v("Age group", AB[1], "FKRTL"), pp(t1v("Age group", AB[1], "FKRTL")))
rg("c1_fktp", t1v("Care class", "Class I", "FKTP"), pp(t1v("Care class", "Class I", "FKTP"))); rg("c1_fkrtl", t1v("Care class", "Class I", "FKRTL"), pp(t1v("Care class", "Class I", "FKRTL")))
rg("ppu_fktp", t1v("Membership segment", "PPU (wage earner)", "FKTP"), pp(t1v("Membership segment", "PPU (wage earner)", "FKTP")))
rg("ppu_fkrtl", t1v("Membership segment", "PPU (wage earner)", "FKRTL"), pp(t1v("Membership segment", "PPU (wage earner)", "FKRTL")))
sp <- A$strata_patient
rg("s_inf", get1(sp, "pct_w", sp$grp == AB[1]), pp(get1(sp, "pct_w", sp$grp == AB[1]))); rg("s_5_9", get1(sp, "pct_w", sp$grp == AB[3]), pp(get1(sp, "pct_w", sp$grp == AB[3]))); rg("s_10_14", get1(sp, "pct_w", sp$grp == AB[4]), pp(get1(sp, "pct_w", sp$grp == AB[4])))
pyr <- A$pyramid
a0 <- pyr[pyr$ageyr == 0, ]; rg("male_inf", 100 * a0$wt[a0$sex == 1] / sum(a0$wt), pp(100 * a0$wt[a0$sex == 1] / sum(a0$wt)))
a17 <- pyr[pyr$ageyr == 17, ]; rg("f17", a17$wt[a17$sex == 2], fm(a17$wt[a17$sex == 2])); rg("m17", a17$wt[a17$sex == 1], fm(a17$wt[a17$sex == 1]))
gi <- A$geo_island
isl <- function(k) get1(gi, "pct", gi$island == k)
rg("java_share", isl("Java"), pp(isl("Java"))); rg("mp_share", isl("Maluku-Papua"), pp(isl("Maluku-Papua"))); rg("sum_share", isl("Sumatra"), pp(isl("Sumatra")))
rg("sul_share", isl("Sulawesi"), pp(isl("Sulawesi"))); rg("kal_share", isl("Kalimantan"), pp(isl("Kalimantan"))); rg("bnt_share", isl("Bali-Nusa Tenggara"), pp(isl("Bali-Nusa Tenggara")))
gp <- A$geo_prov
j3 <- sum(gp$pct[gp$prov_name %in% c("Jawa Barat", "Jawa Tengah", "Jawa Timur")]); rg("java3_share", j3, pp(j3))
pi_ <- A$prev_island_year
fo <- function(k) get1(pi_, "wt_pts", pi_$island == k, pi_$yr == 2024) / get1(pi_, "wt_pts", pi_$island == k, pi_$yr == 2015)
rg("fold_mp", fo("Maluku-Papua"), fm(fo("Maluku-Papua"), 1)); rg("fold_java", fo("Java"), fm(fo("Java"), 1)); rg("fold_kal", fo("Kalimantan"), fm(fo("Kalimantan"), 1))
srp <- A$served_rate_prov; sd_ <- A$service_deserts
rg("rate_dki", get1(srp, "rate_per1000", srp$prov_name == "DKI Jakarta"), fm(get1(srp, "rate_per1000", srp$prov_name == "DKI Jakarta")))
rg("rate_diy", get1(srp, "rate_per1000", srp$prov_name == "DI Yogyakarta"), fm(get1(srp, "rate_per1000", srp$prov_name == "DI Yogyakarta")))
dr <- function(k) get1(sd_, "per_1000", sd_$prov_name == k)
rg("rate_papua", dr("Papua"), fm(dr("Papua"))); rg("rate_malut", dr("Maluku Utara"), fm(dr("Maluku Utara"))); rg("rate_ntt", dr("NTT"), fm(dr("NTT")))
rg("rate_kalteng", dr("Kalimantan Tengah"), fm(dr("Kalimantan Tengah"))); rg("rate_kalbar", dr("Kalimantan Barat"), fm(dr("Kalimantan Barat")))
rg("rate_sumut", dr("Sumatera Utara"), fm(dr("Sumatera Utara"))); rg("rate_riau", dr("Riau"), fm(dr("Riau")))
rg("ratio_best_papua", get1(sd_, "ratio_vs_best", sd_$prov_name == "Papua"), fm(get1(sd_, "ratio_vs_best", sd_$prov_name == "Papua"), 1))
stopifnot(identical(sort(sd_$prov_name[order(sd_$per_1000)][1:4]), sort(c("Papua", "Papua Barat", "Maluku", "Maluku Utara"))))

## ---- RQ3: pathway ----------------------------------------------------------------------------------------------------------
eo <- A$entry_overall
rg("entry_fktp", get1(eo, "pct", grepl("FKTP", eo$entry)), pp(get1(eo, "pct", grepl("FKTP", eo$entry)))); rg("entry_out", get1(eo, "pct", grepl("Outpatient", eo$entry)), pp(get1(eo, "pct", grepl("Outpatient", eo$entry))))
rg("entry_inp", get1(eo, "pct", grepl("Inpatient", eo$entry)), pp(get1(eo, "pct", grepl("Inpatient", eo$entry))))
eb <- A$entry_band; ebv <- function(g) get1(eb, "pct", eb$grp == g, grepl("Inpatient", eb$entry))
rg("inf_entry_inp", ebv(AB[1]), pp(ebv(AB[1]))); rg("u5_entry_inp", ebv(AB[2]), pp(ebv(AB[2]))); rg("c59_entry_inp", ebv(AB[3]), pp(ebv(AB[3])))
es <- A$entry_seg; esv <- function(s, k) get1(es, "pct", es$segmen == s, grepl(k, es$entry))
rg("seg_fktp_apbn", esv("PBI APBN (central)", "FKTP"), pp(esv("PBI APBN (central)", "FKTP"))); rg("seg_fktp_pbpu", esv("PBPU (self-paying)", "FKTP"), pp(esv("PBPU (self-paying)", "FKTP")))
rg("seg_inp_pbpu", esv("PBPU (self-paying)", "Inpatient"), pp(esv("PBPU (self-paying)", "Inpatient"))); rg("seg_inp_apbn", esv("PBI APBN (central)", "Inpatient"), pp(esv("PBI APBN (central)", "Inpatient")))
rg("seg_inp_ratio", esv("PBPU (self-paying)", "Inpatient") / esv("PBI APBN (central)", "Inpatient"), fm(esv("PBPU (self-paying)", "Inpatient") / esv("PBI APBN (central)", "Inpatient"), 1))
cv_ <- A$coverage; cvv <- function(g) get1(cv_, "pct", cv_$grpc == g)
rg("cov_fktp", cvv("FKTP only"), pp(cvv("FKTP only"))); rg("cov_both", cvv("FKTP + FKRTL"), pp(cvv("FKTP + FKRTL"))); rg("cov_fkrtl", cvv("FKRTL only"), pp(cvv("FKRTL only")))
rr <- A$referral_rate_year; rj <- rr[rr$setting == "Rawat Jalan", ]; ri <- rr[rr$setting == "Rawat Inap", ]
for (y in c(17, 18, 19, 24)) rg(paste0("ref_op", y), at(rj, 2000 + y, "pct_via_fktp"), pp(at(rj, 2000 + y, "pct_via_fktp")))
rg("ref_inp24", at(ri, 2024, "pct_via_fktp"), pp(at(ri, 2024, "pct_via_fktp")))
rg("ref_lo", min(rj$pct_via_fktp[rj$yr >= 2019]), pp(min(rj$pct_via_fktp[rj$yr >= 2019]))); rg("ref_hi", max(rj$pct_via_fktp[rj$yr >= 2019]), pp(max(rj$pct_via_fktp[rj$yr >= 2019])))
rn <- rj[rj$yr >= 2019, ]; rnone <- 100 - sum(rn$pct_via_fktp * rn$n) / sum(rn$n); rg("ref_none", rnone, paste0(f(round(rnone / 5) * 5, 0), "%"))
rt <- A$ref_type; rtv <- function(l) get1(rt, "pct", rt$referrer == l)
rg("ref_hosp", rtv("Rumah Sakit"), pp(rtv("Rumah Sakit"))); rg("ref_clinic", rtv("Klinik Pratama"), pp(rtv("Klinik Pratama"))); rg("ref_pusk", rtv("Puskesmas (FKTP)"), pp(rtv("Puskesmas (FKTP)")))
rg("ref_gp", rtv("Dokter Umum/Praktik"), pp(rtv("Dokter Umum/Praktik"))); rg("ref_unrec", rtv("Tidak tercatat"), pp(rtv("Tidak tercatat")))
rg("refgeo_same", A$ref_geo$pct_same_kab, pp(A$ref_geo$pct_same_kab)); rg("refgeo_cross", A$ref_geo$pct_cross_kab, pp(A$ref_geo$pct_cross_kab)); rg("refgeo_prov", A$ref_geo$pct_cross_prov, pp(A$ref_geo$pct_cross_prov))
rg("res_same", A$geo_resfac$pct_same_kab, pp(A$geo_resfac$pct_same_kab)); rg("res_cross", A$geo_resfac$pct_cross_kab, pp(A$geo_resfac$pct_cross_kab)); rg("res_prov", A$geo_resfac$pct_cross_prov, pp(A$geo_resfac$pct_cross_prov))
od <- A$geo_outdistrict; odv <- function(k) get1(od, "pct_cross_prov", od$island == k)
rg("out_mp", odv("Maluku-Papua"), pp(odv("Maluku-Papua"))); rg("out_java", odv("Jawa"), pp(odv("Jawa"))); rg("out_sul", odv("Sulawesi"), pp(odv("Sulawesi")))
rg("out_sum", odv("Sumatera"), pp(odv("Sumatera"))); rg("out_kal", odv("Kalimantan"), pp(odv("Kalimantan"))); rg("out_bnt", odv("Bali-Nusra"), pp(odv("Bali-Nusra")))
rg("out_ratio", odv("Maluku-Papua") / odv("Jawa"), fm(odv("Maluku-Papua") / odv("Jawa"), 1))

## ---- RQ4: reasons for care ---------------------------------------------------------------------------------------------------
fd <- A$fktp_dx_top; fdv <- function(k) get1(fd, "wt", fd$icd3 == k)
rg("fktp_j06", fdv("J06"), mil(fdv("J06"))); rg("fktp_j00", fdv("J00"), mil(fdv("J00"))); rg("fktp_r50", fdv("R50"), mil(fdv("R50")))
fy <- A$fktp_year
rg("fktp15", at(fy, 2015, "wt"), mil(at(fy, 2015, "wt"))); rg("fktp24", at(fy, 2024, "wt"), mil(at(fy, 2024, "wt")))
rg("fktp_fold", at(fy, 2024, "wt") / at(fy, 2015, "wt"), fm(at(fy, 2024, "wt") / at(fy, 2015, "wt"), 1))
rg("fktp_pand", 100 * (1 - at(fy, 2020, "wt") / at(fy, 2019, "wt")), pp(100 * (1 - at(fy, 2020, "wt") / at(fy, 2019, "wt"))))
uy <- A$util_year; uyv <- function(l, y) get1(uy, "wt_visits", uy$level == l, uy$yr == y)
rg("out15", uyv("FKRTL Outpatient", 2015), mil(uyv("FKRTL Outpatient", 2015), 2)); rg("out24", uyv("FKRTL Outpatient", 2024), mil(uyv("FKRTL Outpatient", 2024), 2))
rg("inp15", uyv("FKRTL Inpatient", 2015), mil(uyv("FKRTL Inpatient", 2015), 2)); rg("inp24", uyv("FKRTL Inpatient", 2024), mil(uyv("FKRTL Inpatient", 2024), 2)); rg("inp21", uyv("FKRTL Inpatient", 2021), mil(uyv("FKRTL Inpatient", 2021), 2))
rg("out_fold", uyv("FKRTL Outpatient", 2024) / uyv("FKRTL Outpatient", 2015), fm(uyv("FKRTL Outpatient", 2024) / uyv("FKRTL Outpatient", 2015), 1))
rg("inp_fold", uyv("FKRTL Inpatient", 2024) / uyv("FKRTL Inpatient", 2015), fm(uyv("FKRTL Inpatient", 2024) / uyv("FKRTL Inpatient", 2015), 1))
rg("inp_pand", 100 * (1 - uyv("FKRTL Inpatient", 2021) / uyv("FKRTL Inpatient", 2019)), pp(100 * (1 - uyv("FKRTL Inpatient", 2021) / uyv("FKRTL Inpatient", 2019))))
rg("inp24_21", uyv("FKRTL Inpatient", 2024) / uyv("FKRTL Inpatient", 2021), fm(uyv("FKRTL Inpatient", 2024) / uyv("FKRTL Inpatient", 2021), 1))
vp <- A$visits_per_child_year
for (y in c(15, 20, 23, 24)) rg(paste0("cpc", y), at(vp, 2000 + y, "claims_per_child"), fm(at(vp, 2000 + y, "claims_per_child"), 2))
rg("cpc_fold", at(vp, 2024, "claims_per_child") / at(vp, 2015, "claims_per_child"), fm(at(vp, 2024, "claims_per_child") / at(vp, 2015, "claims_per_child"), 1))
idx <- A$inp_dx_top; odx_ <- A$out_dx_top
rg("inp_r50", get1(idx, "raw", idx$icd3 == "R50"), fm(get1(idx, "raw", idx$icd3 == "R50"))); rg("inp_a09", get1(idx, "raw", idx$icd3 == "A09"), fm(get1(idx, "raw", idx$icd3 == "A09"))); rg("inp_p03", get1(idx, "raw", idx$icd3 == "P03"), fm(get1(idx, "raw", idx$icd3 == "P03")))
rg("out_r50", get1(odx_, "raw", odx_$icd3 == "R50"), fm(get1(odx_, "raw", odx_$icd3 == "R50"))); rg("out_f80", get1(odx_, "raw", odx_$icd3 == "F80"), fm(get1(odx_, "raw", odx_$icd3 == "F80"))); rg("out_g40", get1(odx_, "raw", odx_$icd3 == "G40"), fm(get1(odx_, "raw", odx_$icd3 == "G40")))
lb <- A$los_band
rg("los_inf", get1(lb, "mean_los", lb$grp == AB[1]), fm(get1(lb, "mean_los", lb$grp == AB[1]), 1)); rg("los_u5", get1(lb, "mean_los", lb$grp == AB[2]), fm(get1(lb, "mean_los", lb$grp == AB[2]), 1))
ol <- lb$mean_los[lb$grp %in% AB[3:5]]; rg("los_lo", min(ol), fm(min(ol), 1)); rg("los_hi", max(ol), fm(max(ol), 1))
stopifnot(length(unique(lb$median_los)) == 1); rg("los_med", lb$median_los[1], fm(lb$median_los[1]))
rg("losy_lo", min(ly$mean_los), fm(min(ly$mean_los), 1)); rg("losy_hi", max(ly$mean_los), fm(max(ly$mean_los), 1))
sv <- A$severity; svs <- function(k) 100 * sv$wt[grepl(k, sv$severity)] / sum(sv$wt)
rg("sev_mild", svs("Mild"), pp(svs("Mild"))); rg("sev_mod", svs("Moderate"), pp(svs("Moderate"))); rg("sev_sev", svs("Severe"), pp(svs("Severe")))
sy <- A$severity_year; mildy <- sapply(unique(sy$yr), function(y) 100 * sum(sy$wt[sy$yr == y & grepl("Mild", sy$severity)]) / sum(sy$wt[sy$yr == y]))
rg("sevy_lo", min(mildy), pp(min(mildy))); rg("sevy_hi", max(mildy), pp(max(mildy)))
cpv <- A$cond_prev; cpk <- function(k) get1(cpv, "pct", cpv$key == k)
rg("prev_urti", cpk("ispa"), pp(cpk("ispa"))); rg("prev_caries", cpk("karies"), pp(cpk("karies"))); rg("prev_diar", cpk("diare"), pp(cpk("diare"))); rg("prev_derm", cpk("dermatitis"), pp(cpk("dermatitis")))
rg("prev_neo", cpk("neonatal_other"), pp(cpk("neonatal_other"))); rg("prev_typhoid", cpk("tifoid"), pp(cpk("tifoid"))); rg("prev_dengue", cpk("dengue"), pp(cpk("dengue")))
rg("prev_pneu", cpk("pneumonia"), pp(cpk("pneumonia"))); rg("prev_imm", cpk("imunisasi"), pp(cpk("imunisasi")))
cb <- A$cond_band; cbv <- function(k, g) get1(cb, "pct", cb$key == k, cb$grp == g)
rg("urti_u5", cbv("ispa", AB[2]), pp(cbv("ispa", AB[2]))); rg("diar_u5", cbv("diare", AB[2]), pp(cbv("diare", AB[2]))); rg("diar_inf", cbv("diare", AB[1]), pp(cbv("diare", AB[1])))
rg("pneu_inf", cbv("pneumonia", AB[1]), pp(cbv("pneumonia", AB[1]))); rg("pneu_adol", cbv("pneumonia", AB[5]), pp(cbv("pneumonia", AB[5]))); rg("caries_59", cbv("karies", AB[3]), pp(cbv("karies", AB[3])))
rg("neo_inf", cbv("neonatal_other", AB[1]), pp(cbv("neonatal_other", AB[1])))
cs_ <- A$cond_sex; csv <- function(k, s) get1(cs_, "pct", cs_$key == k, cs_$sex_lab == s)
top8k <- cpv$key[order(-cpv$n_pts)][1:8]
rg("sex_maxdiff", max(sapply(top8k, function(k) abs(csv(k, "Male") - csv(k, "Female")))), fm(max(sapply(top8k, function(k) abs(csv(k, "Male") - csv(k, "Female")))), 1))
rg("diar_m", csv("diare", "Male"), pp(csv("diare", "Male"))); rg("diar_f", csv("diare", "Female"), pp(csv("diare", "Female"))); rg("pneu_m", csv("pneumonia", "Male"), pp(csv("pneumonia", "Male"))); rg("pneu_f", csv("pneumonia", "Female"), pp(csv("pneumonia", "Female")))
rg("caries_f", csv("karies", "Female"), pp(csv("karies", "Female"))); rg("caries_m", csv("karies", "Male"), pp(csv("karies", "Male")))
iy <- A$infect_year
rg("urti_fall", 100 * (1 - at(iy, 2021, "wt_ispa") / at(iy, 2019, "wt_ispa")), pp(100 * (1 - at(iy, 2021, "wt_ispa") / at(iy, 2019, "wt_ispa"))))
rg("pneu_fall", 100 * (1 - at(iy, 2021, "wt_pneumonia") / at(iy, 2019, "wt_pneumonia")), pp(100 * (1 - at(iy, 2021, "wt_pneumonia") / at(iy, 2019, "wt_pneumonia"))))
rg("diar_fall", 100 * (1 - at(iy, 2021, "wt_diare") / at(iy, 2019, "wt_diare")), pp(100 * (1 - at(iy, 2021, "wt_diare") / at(iy, 2019, "wt_diare"))))
rg("urti24", at(iy, 2024, "wt_ispa"), fm(at(iy, 2024, "wt_ispa"))); rg("pneu24", at(iy, 2024, "wt_pneumonia"), fm(at(iy, 2024, "wt_pneumonia"))); rg("diar24", at(iy, 2024, "wt_diare"), fm(at(iy, 2024, "wt_diare")))
rg("dengue16", at(iy, 2016, "wt_dengue"), fm(at(iy, 2016, "wt_dengue"))); rg("dengue24", at(iy, 2024, "wt_dengue"), fm(at(iy, 2024, "wt_dengue")))

## ---- RQ5: preventable care and deaths ------------------------------------------------------------------------------------------
ao <- A$acsc_overall; ab_ <- A$acsc_breakdown
rg("acsc_adm", ao$n_adm, fm(ao$n_adm)); rg("acsc_n", ao$n_acsc, fm(ao$n_acsc)); rg("acsc_pct", ao$pct_acsc, pp(ao$pct_acsc))
rg("acsc_diar_share", 100 * get1(ab_, "n_adm", ab_$key == "diare_dehidrasi") / ao$n_acsc, pp(100 * get1(ab_, "n_adm", ab_$key == "diare_dehidrasi") / ao$n_acsc))
rg("acsc_pneu_share", 100 * get1(ab_, "n_adm", ab_$key == "pneumonia") / ao$n_acsc, pp(100 * get1(ab_, "n_adm", ab_$key == "pneumonia") / ao$n_acsc))
for (y in c(15, 16, 17, 21, 24)) rg(paste0("acsc", y), at(A$acsc_year, 2000 + y, "pct_acsc"), pp(at(A$acsc_year, 2000 + y, "pct_acsc")))
rg("vpd_n", A$vpd_fraction$n_vpd, fm(A$vpd_fraction$n_vpd)); rg("vpd_pct", A$vpd_fraction$pct_vpd, pp(A$vpd_fraction$pct_vpd))
vy_ <- A$vpd_year
rg("imm15", at(vy_, 2015, "wt_imun"), fm(at(vy_, 2015, "wt_imun"))); rg("imm24", at(vy_, 2024, "wt_imun"), fm(at(vy_, 2024, "wt_imun")))
rg("vpda17", at(vy_, 2017, "wt_vpd_adm"), fm(at(vy_, 2017, "wt_vpd_adm"))); rg("vpda24", at(vy_, 2024, "wt_vpd_adm"), fm(at(vy_, 2024, "wt_vpd_adm")))
mb <- A$mort_band; mi <- A$mort_inhosp_year
rg("deaths_inf", get1(mb, "wt_deaths", mb$grp == AB[1]), fm(get1(mb, "wt_deaths", mb$grp == AB[1])))
rg("deaths_inf_share", 100 * get1(mb, "wt_deaths", mb$grp == AB[1]) / sum(mb$wt_deaths), pp(100 * get1(mb, "wt_deaths", mb$grp == AB[1]) / sum(mb$wt_deaths)))
rg("deaths_u5", get1(mb, "wt_deaths", mb$grp == AB[1]) + get1(mb, "wt_deaths", mb$grp == AB[2]), fm(get1(mb, "wt_deaths", mb$grp == AB[1]) + get1(mb, "wt_deaths", mb$grp == AB[2])))
for (y in c(16, 17, 24)) rg(paste0("death", y), at(mi, 2000 + y, "wt_deaths"), fm(at(mi, 2000 + y, "wt_deaths")))

## ---- RQ6: layered burden --------------------------------------------------------------------------------------------------------
nd <- A$ncond_dist; ndv <- function(k) get1(nd, "pct", nd$ncond_cat == k)
for (k in c("0", "1", "2", "3")) rg(paste0("nc", k), ndv(k), pp(ndv(k)))
rg("nc4", ndv("4+"), pp(ndv("4+"))); rg("nc2plus", ndv("2") + ndv("3") + ndv("4+"), pp(ndv("2") + ndv("3") + ndv("4+")))
nb <- A$ncond_band
rg("ncm_inf", get1(nb, "mean_ncond", nb$grp == AB[1]), fm(get1(nb, "mean_ncond", nb$grp == AB[1]), 2)); rg("ncm_adol", get1(nb, "mean_ncond", nb$grp == AB[5]), fm(get1(nb, "mean_ncond", nb$grp == AB[5]), 2))
rg("nc2p_inf", get1(nb, "pct_2plus", nb$grp == AB[1]), pp(get1(nb, "pct_2plus", nb$grp == AB[1]))); rg("nc2p_adol", get1(nb, "pct_2plus", nb$grp == AB[5]), pp(get1(nb, "pct_2plus", nb$grp == AB[5])))
cc_ <- A$cooccur; ccv <- function(r, k) get1(cc_, "both_pct", cc_$row == r, cc_$col == k)
rg("co_urti_diar", ccv("ISPA", "Diare/GE"), pp(ccv("ISPA", "Diare/GE"))); rg("co_urti_dengue", ccv("ISPA", "Dengue"), pp(ccv("ISPA", "Dengue")))
rg("co_urti_pneu", ccv("ISPA", "Pneumonia"), pp(ccv("ISPA", "Pneumonia"))); rg("co_diar_pneu", ccv("Diare/GE", "Pneumonia"), pp(ccv("Diare/GE", "Pneumonia")))
stopifnot(max(cc_$both_pct[cc_$row != cc_$col]) == ccv("ISPA", "Diare/GE"))
cn <- A$cost_split_ncond
rg("cost_1", cn$mean_cost_pp[1], fm(cn$mean_cost_pp[1])); rg("cost_2", cn$mean_cost_pp[2], fm(cn$mean_cost_pp[2])); rg("cost_ratio", cn$mean_cost_pp[2] / cn$mean_cost_pp[1], fm(cn$mean_cost_pp[2] / cn$mean_cost_pp[1], 1))
rg("inp_1", cn$pct_inp[1], pp(cn$pct_inp[1])); rg("inp_2", cn$pct_inp[2], pp(cn$pct_inp[2]))

## ---- RQ7: spending (verified amount, FKL48) --------------------------------------------------------------------------------------
cy <- A$cost_year_std
for (y in c(15, 20, 24)) rg(paste0("cost", y), at(cy, 2000 + y, "cost_bil_proj"), fm(at(cy, 2000 + y, "cost_bil_proj")))
rg("cost24_ins", at(cy, 2024, "cost_bil_insample"), fm(at(cy, 2024, "cost_bil_insample"))); rg("cost_total", sum(cy$cost_bil_proj), fm(sum(cy$cost_bil_proj)))
rg("cost_fold", at(cy, 2024, "cost_bil_proj") / at(cy, 2015, "cost_bil_proj"), fm(at(cy, 2024, "cost_bil_proj") / at(cy, 2015, "cost_bil_proj"), 1))
rg("mc15", at(cy, 2015, "mean_cost"), fm(at(cy, 2015, "mean_cost"))); rg("mc24", at(cy, 2024, "mean_cost"), fm(at(cy, 2024, "mean_cost")))
rg("claims15", at(cy, 2015, "n_claims_raw"), fm(at(cy, 2015, "n_claims_raw"))); rg("claims24", at(cy, 2024, "n_claims_raw"), fm(at(cy, 2024, "n_claims_raw")))
cst <- A$cost_setting_year; ci24 <- get1(cst, "total_bil_idr", cst$yr == 2024, cst$setting == "Inpatient"); co24 <- get1(cst, "total_bil_idr", cst$yr == 2024, cst$setting == "Outpatient")
rg("setting_inp24", 100 * ci24 / (ci24 + co24), pp(100 * ci24 / (ci24 + co24))); rg("setting_inp24_bn", ci24, fm(ci24)); rg("setting_out24_bn", co24, fm(co24))
cbn <- A$cost_band; cbv2 <- function(g, col) get1(cbn, col, cbn$grp == g)
rg("band_inf", cbv2(AB[1], "mean_cost_pp"), fm(cbv2(AB[1], "mean_cost_pp"))); rg("band_u5", cbv2(AB[2], "mean_cost_pp"), fm(cbv2(AB[2], "mean_cost_pp"))); rg("band_adol", cbv2(AB[5], "mean_cost_pp"), fm(cbv2(AB[5], "mean_cost_pp")))
rg("band_u5_tot", cbv2(AB[2], "tot_cost_bil"), fm(cbv2(AB[2], "tot_cost_bil")))
stopifnot(which.max(cbn$tot_cost_bil) == 2)
ci_ <- A$cost_island; cij <- function(k, col) get1(ci_, col, ci_$island == k)
rg("island_java", 100 * cij("Java", "tot_cost_bil") / sum(ci_$tot_cost_bil), pp(100 * cij("Java", "tot_cost_bil") / sum(ci_$tot_cost_bil))); rg("island_java_bn", cij("Java", "tot_cost_bil"), fm(cij("Java", "tot_cost_bil")))
rg("island_java_mean", cij("Java", "mean_cost_pp"), fm(cij("Java", "mean_cost_pp"))); rg("island_mp_mean", cij("Maluku-Papua", "mean_cost_pp"), fm(cij("Maluku-Papua", "mean_cost_pp")))
stopifnot(which.min(ci_$mean_cost_pp[ci_$island != "Unknown"]) == which(ci_$island[ci_$island != "Unknown"] == "Maluku-Papua"))
pa <- A$pareto; for (k in c(1, 10, 20)) rg(paste0("par", k), get1(pa, "spend_share", pa$top_pct == k), pp(get1(pa, "spend_share", pa$top_pct == k)))
rg("cbg_first_bn", A$cbg_top$total_bil_idr[1], fm(A$cbg_top$total_bil_idr[1]))

## ---- RQ8: inequality --------------------------------------------------------------------------------------------------------------
rt_ <- A$served_rate_seg$rate_tbl; rsv <- function(s) get1(rt_, "per_1000", rt_$seg == s)
rg("seg_nw", rsv(1), fm(rsv(1))); rg("seg_ppu", rsv(5), fm(rsv(5))); rg("seg_pbpu", rsv(4), fm(rsv(4))); rg("seg_apbn", rsv(2), fm(rsv(2))); rg("seg_apbd", rsv(3), fm(rsv(3)))
rg("ppu_apbd_ratio", rsv(5) / rsv(3), fm(rsv(5) / rsv(3), 1)); rg("icl_ratio", rsv(4) / mean(c(rsv(2), rsv(3))), fm(rsv(4) / mean(c(rsv(2), rsv(3))), 2))
sg <- A$ses_gradient_inp$table; sgv <- function(s) get1(sg, "pct_pos", sg$seg == s)
rg("ses_pbpu", sgv("PBPU (Mandiri)"), pp(sgv("PBPU (Mandiri)"))); rg("ses_ppu", sgv("PPU"), pp(sgv("PPU"))); rg("ses_nw", sgv("Bukan Pekerja"), pp(sgv("Bukan Pekerja")))
rg("ses_apbd", sgv("PBI APBD"), pp(sgv("PBI APBD"))); rg("ses_apbn", sgv("PBI APBN"), pp(sgv("PBI APBN")))
rg("chisq", A$ses_gradient_inp$chisq, fm(A$ses_gradient_inp$chisq)); rg("cramer", A$ses_gradient_inp$cramers_v, fm(A$ses_gradient_inp$cramers_v, 3))
rg("ci_visits", A$ci_visits$CI, fm(A$ci_visits$CI, 3)); rg("ci_inp", A$ci_inp$CI, fm(A$ci_inp$CI, 3)); rg("ci_ncond", A$ci_ncond$CI, fm(A$ci_ncond$CI, 3))
as_ <- A$age_std_seg; as_ <- as_[!is.na(as_$std_ratio) & as_$group != "Missing", ]
rg("std_lo", min(as_$std_ratio), fm(min(as_$std_ratio), 3)); rg("std_hi", max(as_$std_ratio), fm(max(as_$std_ratio), 3))
rp_ <- A$repr_index; rp_$char <- .rc(rp_$char, .T1CHARMAP); rp_$level <- .rc(rp_$level, .T1LVLMAP)   # English labels, as in the exhibit
rpv <- function(ch, lv) get1(rp_, "repr", rp_$char == ch, rp_$level == lv)
rg("ri_inf", rpv("Age group", AB[1]), fm(rpv("Age group", AB[1]), 1)); rg("ri_nw", rpv("Membership segment", "Non-worker"), fm(rpv("Membership segment", "Non-worker"), 1))
rg("ri_mp", rpv("Island", "Maluku-Papua"), fm(rpv("Island", "Maluku-Papua"), 2)); rg("ri_adol", rpv("Age group", AB[5]), fm(rpv("Age group", AB[5]), 2))
rg("ri_young_adol", rpv("Age group", AB[4]), fm(rpv("Age group", AB[4]), 2)); rg("ri_apbd", rpv("Membership segment", "PBI APBD (regional)"), fm(rpv("Membership segment", "PBI APBD (regional)"), 2))
ei <- A$equity_island; ei <- ei[ei$island != "Unknown", ]; eiv <- function(k, col) get1(ei, col, ei$island == k)
rg("vis_java", eiv("Java", "mean_visits"), fm(eiv("Java", "mean_visits"), 1)); rg("vis_mp", eiv("Maluku-Papua", "mean_visits"), fm(eiv("Maluku-Papua", "mean_visits"), 1))
rg("vis_ratio", eiv("Java", "mean_visits") / eiv("Maluku-Papua", "mean_visits"), fm(eiv("Java", "mean_visits") / eiv("Maluku-Papua", "mean_visits"), 1))
rg("isl_inp_lo", min(ei$pct_inp), pp(min(ei$pct_inp))); rg("isl_inp_hi", max(ei$pct_inp), pp(max(ei$pct_inp)))

## ---- numbers of the literature (source in the comment of each line; the source is in references.bib) -------------------------------
rg("perin_deaths", 5.30, "5.30"); rg("perin_preterm", 17.7, "17.7%"); rg("perin_lri", 13.9, "13.9%"); rg("perin_intra", 11.6, "11.6%"); rg("perin_diar", 9.1, "9.1%"); rg("perin_vpd", 21.7, "21.7%")   # Perin 2022, abstract
rg("gbd_lri_deaths", 652572, "652,572"); rg("gbd_diar_deaths", 446000, "446,000")                                                        # GBD 2016 collaborators 2018, abstracts (deaths under five in 2016)
rg("lawn_neo", 2.9, "2.9"); rg("lawn_small", 80, "80%")                                                                                  # Lawn 2014, abstract
rg("blencowe_lbw", 14.6, "14.6%"); rg("blencowe_n", 20.5, "20.5")                                                                        # Blencowe 2019, abstract
rg("gera_rr", 0.87, "0.87")                                                                                                              # Gera 2016, abstract (Bangladesh trial)
rg("solikha_irr_acute", 5.46, "5.46"); rg("solikha_irr_vpd", 5.22, "5.22")                                                               # Solikha 2026, abstract (0 to 14 years against 25 to 34 years)
rg("moy_all", 37, "37%"); rg("moy_visits", 42, "42%"); rg("moy_adm", 28, "28%"); rg("moy_countries", 20, "20")                          # Moynihan 2021, abstract
rg("nurina_pre", 83.2, "83.2%"); rg("nurina_y1", 75.0, "75.0%"); rg("nurina_y2", 88.6, "88.6%")                                          # Nurina 2026, abstract
rg("cheng_n", 31864, "31,864")                                                                                                           # Cheng 2025, abstract

write_numbers_early <- function() invisible(NULL)
