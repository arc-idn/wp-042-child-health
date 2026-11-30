# rebuilt_objects.R: tables the report reads that the engine bundle of 21 June 2026 does not hold.
# The engine run behind the published edition of 3 July 2026 also wrote these tables; the expansion code that made them was
# not kept, and the bundle on disk is the earlier run. Each table below is rebuilt from the bundle's own patient table (A$pt)
# and aggregates, with the definition that reproduces the figure printed in the published edition where one was printed:
#   Table I.5 (served rate per segment), Table I.6b (inpatient share per segment, chi-square 14,074, Cramer V 0.163),
#   Table A.5 sample sizes (527,236 and 141,835), concentration index of visits 0.057 and of ever-inpatient 0.195.
# Reads the list A (bundle) and the locked equity helpers in R/arc_equity.R; changes nothing on disk.
# The age-standardised ratios (Table I.7) cannot be rebuilt: the SP2020 weights of the original run are lost. The printed
# values are read from data/published_values.csv and labelled as such in the report.
# Not rebuilt (they need raw hospital rows that this folder does not hold): referrer type and referral geography (FKL25, FKL26,
# FKL28), residence versus serving facility (FKL05, FKL06), and the vaccine-preventable admission fraction.

rebuild_child_objects <- function(A, published_values_file = "data/published_values.csv") {
  pt   <- A$pt
  wpct <- function(flag, w) 100 * sum(w[flag %in% TRUE]) / sum(w)

  ## ---- Cost by year, in-sample and weighted projection (verified amount, FKL48) ------------------------------------
  ## cost_year holds claims, mean verified cost per claim and the weighted total; the in-sample total is claims x mean.
  if (is.null(A$cost_year_std) && !is.null(A$cost_year)) {
    cy <- A$cost_year
    A$cost_year_std <- data.frame(
      yr = cy$yr, n_claims_raw = as.numeric(cy$n_claims),
      cost_bil_insample = round(as.numeric(cy$n_claims) * cy$mean_cost / 1e9, 1),
      cost_bil_proj = cy$total_bil_idr, mean_cost = cy$mean_cost)
  }
  if (is.null(A$cost_latest_year) && !is.null(A$cost_year_std)) {
    last <- A$cost_year_std[which.max(A$cost_year_std$yr), , drop = FALSE]
    A$cost_latest_year     <- last$yr[1]
    A$cost_latest_proj_bil <- last$cost_bil_proj[1]
    A$cost_latest_insm_bil <- last$cost_bil_insample[1]
  }

  ## ---- A5: all patients against the stable subcohort (first contact by 2019, last contact from 2022) --------------
  ind  <- c("any_inp", "p_ispa", "p_pneumonia", "p_diare", "p_neonatal_other")
  prof <- function(d) vapply(ind, function(v) {
    f <- if (v == "any_inp") d$any_inp else d[[v]] > 0
    wpct(f, d$w) }, numeric(1))
  stab <- pt[pt$first_yr <= 2019 & pt$last_yr >= 2022, ]
  A$stable_sub <- list(
    n_stable = nrow(stab),
    compare  = rbind(
      data.frame(cohort = "Semua pasien", n = nrow(pt), t(prof(pt)), check.names = FALSE),
      data.frame(cohort = "Subkohort stabil (2019-2022)", n = nrow(stab), t(prof(stab)), check.names = FALSE)))

  ## ---- G4: co-occurrence of the eight commonest conditions (weighted % of children with both) -----------------------
  cc <- c(ISPA = "p_ispa", Pneumonia = "p_pneumonia", `Diare/GE` = "p_diare", Dengue = "p_dengue",
          Malnutrisi = "p_malnutrisi", Anemia = "p_anemia", Asma = "p_asma", `Kondisi neonatal` = "p_neonatal_other")
  fl <- lapply(cc, function(v) pt[[v]] > 0 & !is.na(pt[[v]]))
  A$cooccur <- do.call(rbind, lapply(names(cc), function(r) do.call(rbind, lapply(names(cc), function(k)
    data.frame(row = r, col = k, both_pct = wpct(fl[[r]] & fl[[k]], pt$w), n_both = round(sum(pt$w[fl[[r]] & fl[[k]]]))
    )))))

  ## ---- G3: mean cost and inpatient share, children with 0-1 monitored condition against 2 or more ---------------------
  ## The edition of 3 July labelled the first group "1 condition" although it holds the children with none (n = 527,236 in
  ## total); the label is corrected here, the grouping is unchanged.
  g3 <- function(d, lab) data.frame(grp3 = lab, n = nrow(d), wt_pts = sum(d$w),
    mean_cost_pp = weighted.mean(d$total_cost, d$w, na.rm = TRUE), pct_inp = wpct(d$any_inp, d$w),
    tot_cost_bil = sum(d$total_cost * d$w, na.rm = TRUE) / 1e9)
  A$cost_split_ncond <- rbind(g3(pt[pt$ncond <= 1, ], "0-1 conditions"), g3(pt[pt$ncond >= 2, ], "2+ conditions (multimorbid)"))

  ## ---- Segment tables (canonical Indonesian segment labels, which the equity helpers need) ---------------------------
  seg_lab <- c(`1` = "Bukan Pekerja", `2` = "PBI APBN", `3` = "PBI APBD", `4` = "PBPU (Mandiri)", `5` = "PPU")
  eq <- A$equity_segment                      # served_wt (patients), genpop_wt (child members ever 0-17 in the segment)
  A$served_rate_seg <- list(rate_tbl = data.frame(
    seg = eq$seg, segmen = seg_lab[as.character(eq$seg)], served_wt = eq$served_wt, member_wt = eq$genpop_wt,
    per_1000 = eq$served_wt / eq$genpop_wt * 1000))
  rt   <- A$served_rate_seg$rate_tbl
  pbi  <- rt$seg %in% c(2, 3)
  r_pbpu <- rt$per_1000[rt$seg == 4]; r_pbi <- mean(rt$per_1000[pbi])
  A$icl_text <- sprintf("PBPU (mandiri) served-rate %.2f vs PBI mean %.2f per 1,000 = %.2fx (inverse care law: subsidised-poor served LESS than self-paying)",
                        r_pbpu, r_pbi, round(r_pbpu / r_pbi, 2))

  ## ---- I5-I6: inpatient gradient by segment (chi-square on the sample) and concentration indices --------------------
  d  <- pt[pt$seg %in% 1:5, ]
  ct <- table(d$seg, d$any_inp); ch <- suppressWarnings(chisq.test(ct, correct = FALSE))
  A$ses_gradient_inp <- list(
    chisq = as.numeric(ch$statistic), df = as.integer(ch$parameter),
    cramers_v = sqrt(as.numeric(ch$statistic) / (sum(ct) * (min(dim(ct)) - 1))),
    table = do.call(rbind, lapply(unname(c(`1` = 1, `3` = 3, `2` = 2, `4` = 4, `5` = 5)), function(s) { x <- d[d$seg == s, ]   # printed order: Bukan Pekerja, PBI APBD, PBI APBN, PBPU, PPU
      data.frame(seg = seg_lab[as.character(s)], n = nrow(x), pct_pos = wpct(x$any_inp, x$w)) })))
  ## Concentration index, locked Kakwani method (R/arc_equity.R), segments in the fixed SES rank, segment patient counts as
  ## the population weight: this is the setting that returns the printed 0.057 (visits per patient) and 0.195 (ever inpatient).
  sg <- do.call(rbind, lapply(1:5, function(s) { x <- d[d$seg == s, ]
    data.frame(segmen = seg_lab[as.character(s)], served = sum(x$w), visits = weighted.mean(x$visits_total, x$w),
               inp = sum(x$w[x$any_inp]) / sum(x$w), ncond = weighted.mean(x$ncond, x$w)) }))
  ci_free <- function(rate) {              # the helper refuses a mean above 1 as a "proportion"; visits and counts are means
    s <- .arc_seg_norm(sg$segmen); o <- order(match(s, ARC_SEG_RANK))
    w <- sg$served[o] / sum(sg$served); R <- cumsum(w) - w / 2; mu <- sum(w * rate[o])
    list(CI = round(2 / mu * sum(w * rate[o] * R) - 1, 3)) }
  A$ci_visits <- ci_free(sg$visits)
  A$ci_inp    <- arc_ci(sg$segmen, sg$served, sg$inp, index = "kakwani")
  A$ci_ncond  <- ci_free(sg$ncond)

  ## ---- I7: age-standardised ratio: printed values of the edition of 3 July 2026 --------------------------------------
  if (file.exists(published_values_file)) {
    pv <- read.csv(published_values_file, stringsAsFactors = FALSE)
    A$age_std_seg <- pv[pv$table == "I7_age_std_seg", c("group", "crude_n", "std_ratio")]
  }

  ## ---- I1: representation index (share served over share of the child membership) ------------------------------------
  t1 <- A$table1[!is.na(A$table1$GeneralPop) & A$table1$GeneralPop > 0 & !is.na(A$table1$Overall), ]
  A$repr_index <- data.frame(char = as.character(t1$char), level = t1$level, Overall = t1$Overall,
                             GeneralPop = t1$GeneralPop, repr = round(t1$Overall / t1$GeneralPop, 2))

  ## ---- E3: service deserts, children served per 1,000 child members of the province (period-correct denominator) ------
  sd <- A$served_rate_prov
  sd <- sd[!is.na(sd$prov_name) & sd$prov_name != "TT" & !is.na(sd$served_wt) & sd$genpop_wt > 0, ]
  sd$per_1000 <- sd$served_wt / sd$genpop_wt * 1000
  A$service_deserts <- data.frame(prov_name = sd$prov_name, island = sd$island, served_wt = sd$served_wt, wt = sd$genpop_wt,
                                  per_1000 = sd$per_1000, ratio_vs_best = max(sd$per_1000) / sd$per_1000)

  ## ---- Q2: consistency checks on the bundle -------------------------------------------------------------------------
  sp <- A$strata_patient; t1all <- A$table1; pa <- A$pareto; cf <- A$cohort_flow
  cohortN <- A$table1_n$raw[A$table1_n$kolom == "Overall"]
  s3 <- min(sapply(c("FKTP", "FKRTL", "Overall"), function(cl) min(tapply(t1all[[cl]], t1all$char, sum), na.rm = TRUE)))
  q1 <- sum(sp$raw); q2 <- as.integer(all(sp$weighted >= sp$raw))
  q5 <- as.integer(all(pa$spend_share >= 0 & pa$spend_share <= 100) && !is.unsorted(pa$spend_share))
  q6 <- as.integer(all(A$cond_prev$pct >= 0 & A$cond_prev$pct <= 100))
  # the number of conditions counted per child cannot exceed the condition-patient pairs recorded in Table F.1
  nd <- A$ncond_dist; nk <- as.character(nd$ncond_cat)
  q7 <- sum(c(`1` = 1, `2` = 2, `3` = 3, `4+` = 4)[nk[nk != "0"]] * nd$raw[nk != "0"])
  A$validator <- data.frame(
    check    = c("Patients by stratum add up to the cohort", "Weighted counts are at least the sample counts",
                 "Percentages of each characteristic in the table of characteristics of children add up to about 100",
                 "Children in the cohort are at least the children with an inpatient stay", "Shares of spending lie between 0 and 100 and do not fall",
                 "Prevalence of every condition lies between 0 and 100",
                 "Children by number of conditions (four or more counted as four) do not exceed the child-condition pairs in the table of conditions"),
    observed = c(format(q1), as.character(q2), sprintf("%.1f", s3), format(cf$analytic_cohort), as.character(q5), as.character(q6),
                 format(q7)),
    expected = c(format(cohortN), "1", "100", format(cf$inp_pts), "1", "1", paste("<=", format(sum(A$cond_prev$n_pts)))),
    status   = c(ifelse(q1 == cohortN, "OK", "FLAG"), ifelse(q2 == 1, "OK", "FLAG"), ifelse(abs(s3 - 100) <= 1.5, "OK", "FLAG"),
                 ifelse(cf$analytic_cohort >= cf$inp_pts, "OK", "FLAG"), ifelse(q5 == 1, "OK", "FLAG"), ifelse(q6 == 1, "OK", "FLAG"),
                 ifelse(q7 <= sum(A$cond_prev$n_pts), "OK", "FLAG")),
    stringsAsFactors = FALSE)
  A
}
