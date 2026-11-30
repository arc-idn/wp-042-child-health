## ==========================================================================
## MNC-E-01  Raw mode: exhibits rebuilt from raw claim rows (data/raw/, written by R/00_extract.R)
##
## Used by the report when the raw files exist. It rebuilds the six objects behind the exhibits of the 3 July 2026 edition
## whose code was not kept: ref_type (Table D.2), ref_geo (D.3), geo_resfac (Geo.1), geo_outdistrict (Geo.2), vpd_fraction
## (F.8) and vpd_year (F.8b). The definitions follow the engine (R/sql_engine/01_engine_child_jkn.R) and the sister reports that
## kept the same code; where the edition does not say which of two readings it used, every reading is computed and
## outputs/tables/raw_candidates.csv says how many printed values each one reproduces. The reading with the most matches is
## used; outputs/tables/raw_vs_published.csv compares it, value by value, with data/published_2026-07-03_raw_exhibits.csv.
##
## Reads : data/raw/child_fkrtl_rows.csv.gz, child_fktp_immunisation.csv.gz, data/published_2026-07-03_raw_exhibits.csv
## Writes: outputs/tables/raw_vs_published.csv, outputs/tables/raw_candidates.csv
## ==========================================================================

## F.8 needs no raw rows: the vaccine-preventable admissions are the pneumonia (J13-18) and vaccine-preventable (A33-37, B05,
## B06, B26, A80) admissions of the engine's ACSC table, over all inpatient episodes.
child_vpd_from_bundle <- function(A) {
  b <- A$acsc_breakdown
  n_vpd <- sum(b$n_adm[b$key %in% c("pneumonia", "vpd")])
  list(n_vpd = n_vpd, n_adm = A$acsc_overall$n_adm, pct_vpd = round(100 * n_vpd / A$acsc_overall$n_adm, 1))
}

child_raw_apply <- function(A, raw_dir = "data/raw", pub_file = "data/published_2026-07-03_raw_exhibits.csv") {
  nz  <- function(x) { x <- trimws(x); x[!nzchar(x)] <- NA; x }
  int <- function(x) suppressWarnings(as.integer(x))
  fk  <- utils::read.csv(file.path(raw_dir, "child_fkrtl_rows.csv.gz"), colClasses = "character", na.strings = "")
  fk$w <- as.numeric(fk$w); fk$yr <- as.integer(fk$yr)
  im  <- utils::read.csv(file.path(raw_dir, "child_fktp_immunisation.csv.gz"), colClasses = c(pid = "character"))
  pub <- utils::read.csv(pub_file, colClasses = c(key = "character"), stringsAsFactors = FALSE)

  ## ---- the engine's cv columns for hospital rows -----------------------------------------------------------------------
  fk$code <- toupper(substr(dplyr::coalesce(nz(fk$fkl15a), nz(fk$fkl16), nz(fk$fkl17a), nz(fk$fkl18)), 1, 3))
  fk$inp  <- int(fk$fkl10) %in% 2L
  fac_prov <- int(fk$fkl05); fac_kab <- int(fk$fkl06); ref_prov <- int(fk$fkl25); ref_kab <- int(fk$fkl26)
  island_of <- function(p) ifelse(is.na(p), "Tidak diketahui", ifelse(p >= 11 & p <= 21, "Sumatera", ifelse(p >= 31 & p <= 36, "Jawa",
    ifelse(p >= 51 & p <= 53, "Bali-Nusra", ifelse(p >= 61 & p <= 65, "Kalimantan", ifelse(p >= 71 & p <= 76, "Sulawesi",
    ifelse(p >= 81, "Maluku-Papua", "Tidak diketahui")))))))
  VPD <- "^(J1[3-8]|A3[3-7]|B05|B06|B26|A80)"
  IMM <- "^Z2[3-7]"

  ## ---- D.2 referrer type (FKL28): all hospital rows, share of rows ---------------------------------------------------
  ref_cat <- function(x) { v <- int(x); o <- rep(NA_character_, length(v))
    # code 7 = other facility as printed; codes 6, 8-12, 99 (468 rows, under the 0.2% display cut of Table D.2) are other codes
    o[!is.na(v)] <- "Kode lain"; o[v %in% 7L] <- "Faskes lain"; o[v %in% 1L] <- "Puskesmas (FKTP)"; o[v %in% 2L] <- "Rumah Sakit"; o[v %in% 3L] <- "Klinik Pratama"
    o[v %in% 4L] <- "Dokter Umum/Praktik"; o[v %in% 5L] <- "Klinik Utama"; o[v %in% 98L] <- "Tidak tercatat"; o }
  mk_ref_type <- function(d) { g <- d |> dplyr::group_by(referrer = ref_cat(fkl28)) |>
      dplyr::summarise(raw = dplyr::n(), wt = round(sum(w)), .groups = "drop")
    g$pct <- round(100 * g$raw / sum(g$raw), 1); as.data.frame(g[order(-g$raw), ]) }
  ## ---- D.3 / Geo.1 / Geo.2 ----------------------------------------------------------------------------------------------
  flow3 <- function(same, crosskab, crossprov, w = NULL) {
    wt <- if (is.null(w)) rep(1, length(same)) else w
    tot <- sum(wt[same | crosskab | crossprov])
    list(pct_same_kab = round(100 * sum(wt[same]) / tot, 2), pct_cross_kab = round(100 * sum(wt[crosskab]) / tot, 2),
         pct_cross_prov = round(100 * sum(wt[crossprov]) / tot, 2)) }
  mk_ref_geo <- function(sel, weighted) { i <- sel & !is.na(ref_prov) & ref_prov != 98L & !is.na(fac_prov)
    same <- i & fac_prov == ref_prov & fac_kab == ref_kab; ck <- i & fac_prov == ref_prov & fac_kab != ref_kab; cp <- i & fac_prov != ref_prov
    flow3(same, ck, cp, if (weighted) fk$w else NULL) }
  res_snapshot <- list(prov = int(fk$res_prov), kab = int(fk$res_kab)); res_claim <- list(prov = int(fk$claim_prov), kab = int(fk$claim_kab))
  mk_resfac <- function(res, weighted) { i <- !is.na(res$prov) & !is.na(res$kab) & !is.na(fac_prov) & !is.na(fac_kab)
    same <- i & res$prov == fac_prov & res$kab == fac_kab; ck <- i & res$prov == fac_prov & res$kab != fac_kab; cp <- i & res$prov != fac_prov
    flow3(same, ck, cp, if (weighted) fk$w else NULL) }
  mk_outdist <- function(res) { i <- !is.na(res$prov) & !is.na(fac_prov); isl <- island_of(res$prov)
    d <- data.frame(island = isl[i], cp = res$prov[i] != fac_prov[i], stringsAsFactors = FALSE)
    g <- d[d$island != "Tidak diketahui", ] |> dplyr::group_by(island) |> dplyr::summarise(n = dplyr::n(), cross_prov = sum(cp), .groups = "drop")
    g$pct_cross_prov <- round(100 * g$cross_prov / g$n, 1); as.data.frame(g[order(-g$pct_cross_prov), ]) }
  ## ---- F.8 / F.8b ---------------------------------------------------------------------------------------------------------
  vpd_row <- fk$inp & grepl(VPD, ifelse(is.na(fk$code), "", fk$code))
  mk_vpd_fraction <- function() list(n_vpd = sum(vpd_row), n_adm = sum(fk$inp), pct_vpd = round(100 * sum(vpd_row) / sum(fk$inp), 1))
  imm_fk <- grepl(IMM, ifelse(is.na(fk$code), "", fk$code))
  sdx_imm <- grepl("(^|;)Z2[3-7]", toupper(ifelse(is.na(fk$sdx), "", fk$sdx)))
  yrs <- sort(unique(fk$yr))
  imm_year <- function(kind) vapply(yrs, function(y) switch(kind,
      rows    = round(sum(fk$w[imm_fk & fk$yr == y]) + sum(im$w[im$yr == y])),
      fktp    = round(sum(im$w[im$yr == y])),
      rows_sdx = round(sum(fk$w[(imm_fk | sdx_imm) & fk$yr == y]) + sum(im$w[im$yr == y])),
      patients = { s <- imm_fk & fk$yr == y; d <- data.frame(pid = c(fk$pid[s], im$pid[im$yr == y]), w = c(fk$w[s], im$w[im$yr == y]))
                   round(sum(d$w[!duplicated(d$pid)])) }), numeric(1))
  mk_vpd_year <- function(kind) data.frame(yr = yrs, wt_imun = imm_year(kind),
    raw_vpd_adm = vapply(yrs, function(y) sum(vpd_row & fk$yr == y), numeric(1)),
    wt_vpd_adm = vapply(yrs, function(y) round(sum(fk$w[vpd_row & fk$yr == y])), numeric(1)))

  ## ---- long form for the comparison (keys and variable names as printed in the edition) -------------------------------------
  EN_REF <- c("Puskesmas (FKTP)" = "Puskesmas (FKTP)", "Rumah Sakit" = "Hospital", "Klinik Pratama" = "Primary clinic",
              "Dokter Umum/Praktik" = "GP/private practice", "Klinik Utama" = "Specialist clinic", "Faskes lain" = "Other facility", "Kode lain" = "Other codes (6, 8-12, 99)", "Tidak tercatat" = "Unrecorded")
  EN_ISL <- c(Jawa = "Java", Sumatera = "Sumatra", Sulawesi = "Sulawesi", Kalimantan = "Kalimantan", `Bali-Nusra` = "Bali-Nusa Tenggara", `Maluku-Papua` = "Maluku-Papua")
  L <- function(exhibit, key, variable, value) data.frame(exhibit = exhibit, key = as.character(key), variable = variable, recomputed = as.numeric(value), stringsAsFactors = FALSE)
  long <- list(
    D2_ref_type = function(o) { k <- unname(EN_REF[o$referrer]); rbind(L("D2_ref_type", k, "Sample", o$raw), L("D2_ref_type", k, "Weighted", o$wt), L("D2_ref_type", k, "%", o$pct)) },
    D3_ref_geo = function(o) L("D3_ref_geo", c("Within same district", "Cross-district (same province)", "Cross-province"), "% episodes", unlist(o[c("pct_same_kab", "pct_cross_kab", "pct_cross_prov")])),
    E1_geo_resfac = function(o) L("E1_geo_resfac", c("Treated in residence district", "Cross-district (same province)", "Cross-province"), "% episodes", unlist(o[c("pct_same_kab", "pct_cross_kab", "pct_cross_prov")])),
    E2_geo_outdist = function(o) { o <- o[o$island %in% names(EN_ISL), ]; k <- unname(EN_ISL[o$island])
      rbind(L("E2_geo_outdist", k, "Episodes", o$n), L("E2_geo_outdist", k, "Cross-province", o$cross_prov), L("E2_geo_outdist", k, "% cross-province", o$pct_cross_prov)) },
    F8_vpd_fraction = function(o) rbind(L("F8_vpd_fraction", c("Vaccine-preventable admission", "Other admission"), "Episodes (sample)", c(o$n_vpd, o$n_adm - o$n_vpd)),
                                         L("F8_vpd_fraction", c("Vaccine-preventable admission", "Other admission"), "%", c(o$pct_vpd, 100 - o$pct_vpd))),
    F8b_vpd_year = function(o) rbind(L("F8b_vpd_year", o$yr, "Immunisation (weighted)", o$wt_imun), L("F8b_vpd_year", o$yr, "VP admissions (sample)", o$raw_vpd_adm),
                                      L("F8b_vpd_year", o$yr, "VP admissions (weighted)", o$wt_vpd_adm)))
  tol <- function(variable) ifelse(variable %in% c("%", "% episodes", "% cross-province"), 0.05 + 1e-9, 0.5 + 1e-9)
  score <- function(ex, o) { l <- merge(pub[pub$exhibit == ex, ], long[[ex]](o), by = c("exhibit", "key", "variable"), all.x = TRUE)
    l$diff <- l$recomputed - l$published; l$match <- !is.na(l$diff) & abs(l$diff) <= tol(l$variable); l }

  ## ---- candidates: every reading the edition leaves open ------------------------------------------------------------------
  cands <- list(
    D2_ref_type = list(`all hospital rows, share of rows` = mk_ref_type(fk)),
    D3_ref_geo = list(`all rows, share of rows` = mk_ref_geo(rep(TRUE, nrow(fk)), FALSE), `all rows, weighted` = mk_ref_geo(rep(TRUE, nrow(fk)), TRUE),
                      `inpatient rows, share of rows` = mk_ref_geo(fk$inp, FALSE), `inpatient rows, weighted` = mk_ref_geo(fk$inp, TRUE)),
    E1_geo_resfac = list(`member snapshot residence, share of rows` = mk_resfac(res_snapshot, FALSE), `claim residence, share of rows` = mk_resfac(res_claim, FALSE),
                         `member snapshot residence, weighted` = mk_resfac(res_snapshot, TRUE), `claim residence, weighted` = mk_resfac(res_claim, TRUE)),
    E2_geo_outdist = list(`member snapshot residence` = mk_outdist(res_snapshot), `claim residence` = mk_outdist(res_claim)),
    F8_vpd_fraction = list(`inpatient episodes, code field` = mk_vpd_fraction()),
    F8b_vpd_year = list(`visits (rows) FKTP + FKRTL` = mk_vpd_year("rows"), `visits (rows) FKTP only` = mk_vpd_year("fktp"),
                        `visits (rows) FKTP + FKRTL, code or SDX` = mk_vpd_year("rows_sdx"), `patients per year FKTP + FKRTL` = mk_vpd_year("patients")))
  cs <- do.call(rbind, lapply(names(cands), function(ex) do.call(rbind, lapply(names(cands[[ex]]), function(nm) {
    s <- score(ex, cands[[ex]][[nm]]); data.frame(exhibit = ex, reading = nm, matched = sum(s$match), of = nrow(s), stringsAsFactors = FALSE) }))))
  chosen <- vapply(names(cands), function(ex) { s <- cs[cs$exhibit == ex, ]; s$reading[which.max(s$matched)] }, character(1))
  cs$used <- cs$reading == chosen[cs$exhibit]
  cmp <- do.call(rbind, lapply(names(cands), function(ex) { s <- score(ex, cands[[ex]][[chosen[[ex]]]]); s$reading <- chosen[[ex]]; s }))
  dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(cs, "outputs/tables/raw_candidates.csv", row.names = FALSE)
  utils::write.csv(cmp[, c("exhibit", "key", "variable", "published", "recomputed", "diff", "match", "reading")], "outputs/tables/raw_vs_published.csv", row.names = FALSE)

  ## ---- the objects the report reads -----------------------------------------------------------------------------------------
  A$ref_type        <- cands$D2_ref_type[[chosen[["D2_ref_type"]]]]
  A$ref_geo         <- cands$D3_ref_geo[[chosen[["D3_ref_geo"]]]]
  A$geo_resfac      <- cands$E1_geo_resfac[[chosen[["E1_geo_resfac"]]]]
  A$geo_outdistrict <- cands$E2_geo_outdist[[chosen[["E2_geo_outdist"]]]]
  A$vpd_fraction    <- cands$F8_vpd_fraction[[1]]
  A$vpd_year        <- cands$F8b_vpd_year[[chosen[["F8b_vpd_year"]]]]
  A$raw_check <- list(matched = sum(cmp$match), of = nrow(cmp), readings = chosen)
  A
}
