## ==========================================================================
## MNC-E-01  Child health in JKN claims: DATABASE STEP (raw rows only, no analytic decisions)
##
## Who runs it: an authorised person, once, with read access to the BPJS Kesehatan sample database (BPJS_DB_NAME).
## The report does NOT need it: without it the report renders from the aggregate bundle (child_jkn_aggregates.rds) and
## says which exhibits wait for it. What this step adds are the raw rows from which R/child_raw.R rebuilds six exhibits of
## the 3 July 2026 edition whose code was not kept:
##   Table D.2   referrer type (FKL28)                                     Table Geo.1  residence vs serving facility (E1)
##   Table D.3   referral geography (FKL25/26 vs FKL05/06)                 Table Geo.2  cross-province service by island (E2)
##   Table F.8b  immunisation visits vs vaccine-preventable admissions per year (Table F.8 itself comes from the bundle)
## R/child_raw.R compares every rebuilt value with the value printed in the 3 July edition
## (outputs/tables/raw_vs_published.csv, from data/published_2026-07-03_raw_exhibits.csv).
##
## Run from the analysis/ folder (or from RStudio with the project open):
##     Sys.setenv(PGPASSWORD = "<ask the data steward>")    # in the console only; never in a file
##     source("R/00_extract.R")
## Connection: the BPJS Kesehatan sample database (BPJS_DB_NAME), host/port/user from BPJS_DB_HOST / BPJS_DB_PORT / BPJS_DB_USER (defaults the database host,
## $BPJS_DB_PORT, $BPJS_DB_USER). The password is read by the PostgreSQL client library from PGPASSWORD or ~/.pgpass; this script never
## reads, prints or stores it. Every statement is a SELECT: nothing is written to the database.
##
## Which rows: the engine's own child cohort (R/sql_engine/01_engine_child_jkn.R). Demographics come from the member
## snapshot (one row per member, the latest member_year, with a birth date); a claim belongs to the cohort when the member is
## 0-17 years old in the claim year (year minus birth year). ALL hospital (FKRTL) claims of the cohort 2015-2024 are written,
## so which row counts for which exhibit is decided in R. From primary care (FKTP) only the immunisation rows (ICD-10
## Z23-Z27 in the diagnosis column) are written, and the number of cohort FKTP rows per year, for the check.
##
## Writes (data/raw/, claim-level: stays in this folder, never goes to a Research Hub card):
##   child_fkrtl_rows.csv.gz        all FKRTL claims 2015-2024 of the cohort: pid, year, weight, FKL10, serving facility
##                                  FKL05/06, referrer FKL25/26/28, diagnosis fields, residence (claim PSTV09/10 and member snapshot)
##   child_fktp_immunisation.csv.gz FKTP rows of the cohort with a Z23-Z27 diagnosis: pid, year, weight
##   child_fktp_rows_by_year.csv    all FKTP rows of the cohort by year (count only)
##   extract_log.csv                what was written, row counts, md5, the date
## Expected from the engine run of 8 November 2026 (engine.log, child_jkn_aggregates.rds): 1,163,808 FKRTL claims of the
## cohort (246,878 inpatient), 4,730,109 FKTP rows (153,498 in 2015 up to 727,268 in 2024), 527,236 patients. The step stops
## if the FKRTL count by year or the FKTP count by year differs from the bundle (set ARC_ALLOW_DRIFT=1 to continue after a
## data refresh and report the new counts to the PI).
## ==========================================================================
suppressPackageStartupMessages({ library(DBI); library(RPostgres) })

## ---- work from analysis/ whatever the working directory is -----------------------------------------------------
ROOT <- local({
  d <- normalizePath(getwd())
  while (!file.exists(file.path(d, "R", "child_raw.R"))) {
    p <- dirname(d)
    if (p == d) stop("Run this from inside the analysis folder of MNC-E-01 (it holds R/).")
    d <- p
  }
  d
})
setwd(ROOT)
RAW <- file.path("data", "raw"); dir.create(RAW, recursive = TRUE, showWarnings = FALSE)
YR_LO <- 2015L; YR_HI <- 2024L

## ---- connection: no password in the call; libpq takes PGPASSWORD or ~/.pgpass ---------------------------------------
con <- dbConnect(RPostgres::Postgres(),
  dbname = Sys.getenv("BPJS_DB_NAME"), host = Sys.getenv("BPJS_DB_HOST"),
  port = as.integer(Sys.getenv("BPJS_DB_PORT")), user = Sys.getenv("BPJS_DB_USER"))
## (no on.exit here: at the top level of a sourced file it fires after this very line and closes the connection; disconnect at the end)
q <- function(sql) dbGetQuery(con, sql)
fix64 <- function(df){ for (j in seq_along(df)) if (inherits(df[[j]], "integer64")) df[[j]] <- as.numeric(df[[j]]); df }

## ---- expected counts, from the engine bundle (no database) ----------------------------------------------------------
B <- readRDS("child_jkn_aggregates.rds")
exp_fkrtl <- aggregate(raw_visits ~ yr, data = B$util_year[B$util_year$lvl != "fktp", ], FUN = sum)
exp_fktp  <- B$util_year[B$util_year$lvl == "fktp", c("yr", "raw_visits")]
allow <- nzchar(Sys.getenv("ARC_ALLOW_DRIFT"))

## ---- member snapshot: the engine's `demo` (one row per member, latest member_year, with a birth date) ---------------
DEMO <- 'SELECT DISTINCT ON ((m."PSTV01"::bigint)::text) (m."PSTV01"::bigint)::text AS pid, m."PSTV03"::date AS birth,
           m."PSTV09"::int AS res_prov, m."PSTV10"::int AS res_kab
         FROM reguler.member m WHERE m."PSTV03" IS NOT NULL
         ORDER BY (m."PSTV01"::bigint)::text, m.member_year DESC NULLS LAST'

## ---- 1. all hospital claims of the cohort ----------------------------------------------------------------------------
lg <- function(...) cat(sprintf("[%s] ", format(Sys.time(), "%H:%M:%S")), ..., "\n")
lg("FKRTL claims of the cohort")
fk <- fix64(q(sprintf('WITH demo AS (%s)
  SELECT d.pid, f.year::int AS yr, f."PSTV15"::numeric AS w, f."FKL10"::text AS fkl10,
         f."FKL05"::text AS fkl05, f."FKL06"::text AS fkl06, f."FKL25"::text AS fkl25, f."FKL26"::text AS fkl26, f."FKL28"::text AS fkl28,
         f."FKL15A"::text AS fkl15a, f."FKL16"::text AS fkl16, f."FKL17A"::text AS fkl17a, f."FKL18"::text AS fkl18, f."SDX"::text AS sdx,
         f."PSTV09"::text AS claim_prov, f."PSTV10"::text AS claim_kab, d.res_prov, d.res_kab
  FROM reguler.fkrtl f JOIN demo d ON (f."PSTV01"::bigint)::text = d.pid
  WHERE f.year BETWEEN %d AND %d AND (f.year::int - EXTRACT(YEAR FROM d.birth)::int) BETWEEN 0 AND 17', DEMO, YR_LO, YR_HI)))
got <- aggregate(pid ~ yr, data = fk, FUN = length)
chk <- merge(exp_fkrtl, got, by = "yr", all = TRUE)
if (!allow && (anyNA(chk) || any(chk$raw_visits != chk$pid)))
  stop("FKRTL claims by year differ from the bundle (child_jkn_aggregates.rds); set ARC_ALLOW_DRIFT=1 after a data refresh.\n",
       paste(capture.output(print(chk)), collapse = "\n"))
gz <- gzfile(file.path(RAW, "child_fkrtl_rows.csv.gz"), "w"); utils::write.csv(fk, gz, row.names = FALSE, na = ""); close(gz)

## ---- 2. primary-care rows: immunisation rows, and the row count by year -----------------------------------------------
tabs <- q("SELECT table_name FROM information_schema.tables WHERE table_schema = 'reguler' AND table_name LIKE 'fktp%' ORDER BY table_name")$table_name
has_col <- function(tb, col) nrow(q(sprintf("SELECT 1 FROM information_schema.columns WHERE table_schema = 'reguler' AND table_name = '%s' AND column_name = '%s'", tb, col))) > 0
imm <- list(); cnt <- list()
for (tb in tabs) {
  lg("  ", tb)
  dx <- if (has_col(tb, "FKP14A")) 'upper(left(trim(f."FKP14A"),3))' else 'upper(left(trim(f."FKP15"),3))'
  base <- sprintf('FROM reguler.%s f JOIN demo d ON (f."PSTV01"::bigint)::text = d.pid
    WHERE EXTRACT(YEAR FROM f.date_kap) BETWEEN %d AND %d
      AND (EXTRACT(YEAR FROM f.date_kap)::int - EXTRACT(YEAR FROM d.birth)::int) BETWEEN 0 AND 17', tb, YR_LO, YR_HI)
  imm[[tb]] <- fix64(q(sprintf('WITH demo AS (%s)
    SELECT d.pid, EXTRACT(YEAR FROM f.date_kap)::int AS yr, f."PSTV15"::numeric AS w %s AND %s ~ \'^Z2[3-7]\'', DEMO, base, dx)))
  cnt[[tb]] <- fix64(q(sprintf('WITH demo AS (%s)
    SELECT EXTRACT(YEAR FROM f.date_kap)::int AS yr, count(*)::int AS n %s GROUP BY 1', DEMO, base)))
}
imm <- do.call(rbind, imm); cnt <- do.call(rbind, cnt)
cnt <- aggregate(n ~ yr, data = cnt, FUN = sum)
chk2 <- merge(exp_fktp, cnt, by = "yr", all = TRUE)
if (!allow && (anyNA(chk2) || any(chk2$raw_visits != chk2$n)))
  stop("FKTP rows by year differ from the bundle; set ARC_ALLOW_DRIFT=1 after a data refresh.\n", paste(capture.output(print(chk2)), collapse = "\n"))
gz <- gzfile(file.path(RAW, "child_fktp_immunisation.csv.gz"), "w"); utils::write.csv(imm, gz, row.names = FALSE); close(gz)
utils::write.csv(cnt, file.path(RAW, "child_fktp_rows_by_year.csv"), row.names = FALSE)

## ---- log -------------------------------------------------------------------------------------------------------------
fl <- c("child_fkrtl_rows.csv.gz", "child_fktp_immunisation.csv.gz", "child_fktp_rows_by_year.csv")
utils::write.csv(data.frame(file = fl, rows = c(nrow(fk), nrow(imm), nrow(cnt)),
  md5 = unname(tools::md5sum(file.path(RAW, fl))), written = format(Sys.time(), "%Y-%m-%d %H:%M")),
  file.path(RAW, "extract_log.csv"), row.names = FALSE)
lg("done:", nrow(fk), "FKRTL claims,", nrow(imm), "immunisation rows,", sum(cnt$n), "FKTP rows")
dbDisconnect(con)
