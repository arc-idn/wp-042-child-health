# Step 8. Tables of the paper that are not companions of a figure: the headline table, the hypotheses and their reading, the reading guide, the
# named gaps, the code map, the reproduction path and the map of the exhibits of the earlier edition. Each returns a pipe table that its chunk in
# the text prints. Reads the number register of R/06_numbers.R and data/exhibit_map.csv; writes nothing except through wcsv().

# the eight findings that carry the paper; reads the register N
t_headline <- function() {
  d <- data.frame(
    Finding = c("Weighted children served in 2024", "Children whose first contact is primary care", "Infants whose first contact is an inpatient stay", "Hospital admissions for ambulatory care sensitive conditions",
                "Children with two or more monitored conditions", "Hospital spending in 2024, IDR billion (verified amount)", "Share of spending absorbed by the costliest 10% of children", "Served rate of the wage-earner segment against the regionally subsidised segment"),
    Value = c(N$w24$text, N$entry_fktp$text, N$inf_entry_inp$text, N$acsc_pct$text, N$nc2plus$text, N$cost24$text, N$par10$text, paste0(N$ppu_apbd_ratio$text, "-fold")),
    Section = c("@sec-rq1-trend", "@sec-rq3-entry", "@sec-rq3-entry", "@sec-rq5-acsc", "@sec-results-rq6", "@sec-results-rq7", "@sec-results-rq7", "@sec-rq8-segments"),
    check.names = FALSE)
  tab(wcsv(d, "T00_headline"), align = c("l", "r", "l"))
}

# hypotheses and the evidence missing from claims; no data
t_hypotheses <- function() tab(data.frame(
  Hypothesis = c("H1 Served population", "H2 Entry", "H3 Referral and travel", "H4 Reasons for care", "H5 Preventable care", "H6 Spending", "H7 Inequality"),
  Expectation = c(
    "The number of served children rises over the decade, and the pandemic lowers primary-care and hospital use in 2020 and 2021.",
    "Most children enter at primary care, and infants enter through hospital because of the care of the newborn.",
    "The recorded referral rises as recording improves, referral stays inside the district, and children of the east cross provincial borders more often.",
    "Infections dominate primary care, and conditions of the newborn and the longest stays concentrate in infants.",
    "A substantial share of admissions is for conditions that primary care and immunisation can prevent, and the share falls when infections fall.",
    "Admissions take most of the spending, spending concentrates in infants and in a small share of children, and children with several conditions cost more.",
    "Served rates are lower in the subsidised segments and in the provinces of the east."),
  `Evidence missing from claims` = c(
    "The child membership of each year, children who never seek care and children outside the scheme.",
    "The reason for the first admission and the births in hospitals that do not claim.",
    "Referrals that the field does not record, and the supply of hospitals by district.",
    "Anthropometry, birth weight and the conditions treated outside the scheme.",
    "Whether the child had sought care earlier, and the vaccination status of the child.",
    "Costs paid by families, indirect costs and the cost of medicines in primary care.",
    "Household wealth and need: the membership segment is the only proxy, and need cannot be separated from access."),
  check.names = FALSE))

# what each class of number can bear; no data
t_reading <- function() tab(data.frame(
  `Class of number` = c("Weighted counts and rupiah totals", "Rates per 1,000 child members", "Shares of sampled children or claims", "Weighted shares", "Cells with fewer than about thirty sampled children", "Series of 2015 and 2016 for diagnoses, deaths and referral", "Comparisons between segments"),
  `What the number can bear` = c("An order of magnitude on the scale of the sample, and the ordering of groups.", "The ordering of provinces and segments and the size of a gap.", "A comparison within the sample, with the sampled count beside the number.",
                                  "A comparison of groups with the weights of the scheme.", "A magnitude and an ordering.", "Reading from 2017 onward.", "The size of a difference between recorded groups."),
  `What the number cannot bear` = c("A statement of the national level.", "An annual rate, a prevalence, or a comparison with a rate of one year.", "A national share, because the sample draws some strata at a higher rate.",
                                    "A statement about children outside the scheme.", "A rate, a trend or an equity claim.", "A trend across 2016 and 2017.", "A statement of cause, or of access separated from need."),
  check.names = FALSE))

# the seven hypotheses read against the evidence; reads the register N
t_hyp_reading <- function() tab(data.frame(
  Hypothesis = c("H1 Served population", "H2 Entry", "H3 Referral and travel", "H4 Reasons for care", "H5 Preventable care", "H6 Spending", "H7 Inequality"),
  Evidence = c(
    paste0("The weighted children served rose ", N$w_fold$text, "-fold from 2015 to 2024 and fell by ", N$pand_drop$text, " from 2019 to 2021."),
    paste0(N$entry_fktp$text, " of the children enter at primary care and ", N$inf_entry_inp$text, " of the infants through an inpatient stay."),
    paste0("The recorded referral of outpatient visits rose from none to ", N$ref_op24$text, ", ", N$refgeo_same$text, " of referrals stay in the district, and ", N$out_mp$text, " of the episodes of Maluku and Papua are served in another province against ", N$out_java$text, " in Java."),
    paste0("URTI is recorded for ", N$prev_urti$text, " of the sampled children, neonatal conditions for ", N$neo_inf$text, " of the infants, and the mean stay is ", N$los_inf$text, " days for infants against ", N$los_lo$text, " to ", N$los_u5$text, " days for older children."),
    paste0(N$acsc_pct$text, " of the admissions are ACSC admissions, and the share fell from ", N$acsc17$text, " in 2017 to ", N$acsc21$text, " in 2021 with the infections."),
    paste0("Admissions take ", N$setting_inp24$text, " of the spending in 2024, infants cost the most per child, the costliest 10% absorb ", N$par10$text, ", and children with two or more conditions cost ", N$cost_ratio$text, " times as much."),
    paste0("The served rate runs from ", N$seg_apbd$text, " per 1,000 in PBI APBD to ", N$seg_nw$text, " in non-workers, and the four lowest provincial rates are in Maluku and Papua.")),
  Reading = c("Agrees; the share of children who use care and the growth of membership are not separated.", "Agrees.", "Agrees; the recorded referral before 2018 is a lower bound.", "Agrees.",
              "Agrees; an ACSC admission is a signal and not a proof of a missed contact.", "Agrees; spending is projected from the sample.", "Agrees; the segment is a proxy of position and need is not separated from access."),
  check.names = FALSE))

# the eight named gaps; no data
t_gaps <- function() tab(data.frame(
  Gap = c("Child membership of each year", "Anthropometry and birth weight", "Vaccination status", "Deaths outside hospital", "Referral link for admissions and before 2018", "Admission type and unit", "Household wealth", "Supply by district"),
  `What is missing` = c("Child members by province, segment and age for each year, with a verified source for 2020 to 2024.", "Weight and height of the child and weight at birth.", "A link between the claims and the immunisation record of the child.",
                        "Community and neonatal deaths, needed for infant and under-five mortality.", "A recorded referral for admissions, and the field before 2018.", "Emergency or planned admission, and the unit of the stay, including neonatal intensive care.",
                        "Household wealth, to replace the membership segment as the proxy of position.", "Paediatric specialists, neonatal and paediatric intensive care beds and facilities that follow the Integrated Management of Childhood Illness strategy."),
  `What it would allow` = c("Annual served rates and comparison with the membership.", "Stunting, wasting and low birthweight.", "A vaccination status in place of the proxy of codes.", "Infant and under-five mortality rates.", "A reading of gatekeeping for admissions and a series before 2018.",
                            "A split of emergency and planned care and of newborn care.", "Equity measures that do not rest on a segment.", "A reading of the served rate against supply."),
  check.names = FALSE))

# the map of the exhibits of the earlier edition; reads data/exhibit_map.csv
t_exhibit_map <- function() tab(read.csv("data/exhibit_map.csv", check.names = FALSE, stringsAsFactors = FALSE))

# the code map of the analysis folder; no data
t_code_map <- function() tab(data.frame(
  File = c("Child_Health_JKN_Analysis.qmd, sections/p01 to p11", "R/02_setup.R", "R/00_extract.R", "R/03_load.R", "R/rebuilt_objects.R, R/child_raw.R", "R/arc_equity.R", "R/04_house.R", "R/05_text_helpers.R, R/06_numbers.R", "R/07_exhibits.R", "R/08_tables.R",
           "R/09_workbook.R, R/10_revisions.R", "R/sql_engine/01_engine_child_jkn.R", "R/arc_style.R, R/arc_report_quarto.css, R/_arc/arc-report.scss, R/mobile_toc.html, R/apa.csl", "_quarto.yml, R/inline_css.R", "references.bib",
           "child_jkn_aggregates.rds, data/published_values.csv, data/published_2026-07-03_raw_exhibits.csv, data/exhibit_map.csv"),
  `What it does` = c("The paper: runs the steps below in order, draws its exhibits and writes its text", "Checks the packages, sets the options and the ARC style",
    "Database step, run once by an authorised person: reads the raw hospital rows of the children, raw rows only and no decisions",
    "Reads list A, rebuilds the tables that the bundle lacks, rebuilds five tables from the raw hospital rows, checks them against the printed values and turns the engine labels into English",
    "The tables that the bundle lacks (stable subcohort, co-occurrence, cost by number of conditions, rates by segment, concentration indices, representation index, service deserts, validator) and the five tables from the raw rows",
    "The locked concentration-index method", "Chart colours (MNC maroon), chart theme, number formats and the helper that writes the numbers behind every exhibit",
    "Number register of the text, with the figures of the literature and their sources", "Every figure of the paper and the companion table kept with it", "The tables that are not companions of a figure",
    "Companion workbook of every exhibit; the rows of the revision history", "Database engine that wrote the 73 aggregate tables (kept for the record; not run by the paper)", "Page style, contents panel, phone layout and reference style",
    "Quarto project: options of the page, and the step that inlines the theme stylesheets after rendering", "The sources cited in the text", "The aggregate tables of the engine, the printed values of the earlier edition and the map of the exhibits"),
  Reads = c("The files below", "Nothing", "The database (read only)", "child_jkn_aggregates.rds, data/raw/, data/published_*.csv", "List A, data/raw/, data/published_*.csv", "List A", "R/arc_style.R, data/icd10_3char.csv", "List A, the number register", "List A, the number register",
            "The number register, data/exhibit_map.csv", "The record of exhibits, list A", "The database (read only)", "Nothing", "Nothing", "Nothing", "Nothing"),
  Writes = c("Child_Health_JKN_Analysis.html", "outputs/ (empty folders)", "data/raw/", "outputs/tables/raw_vs_published.csv, raw_candidates.csv", "Nothing", "Nothing", "outputs/tables/\\*.csv (through the helper)", "outputs/\\_numbers.csv (at the end of the render)", "outputs/tables/\\*.csv",
             "outputs/tables/T00\\_headline.csv", "outputs/tables\\_child\\_jkn.xlsx", "child\\_jkn\\_aggregates.rds", "Nothing", "The inlined html", "Nothing", "Nothing"),
  check.names = FALSE))

# the reproduction path from the database to the paper; reads list A
t_repro <- function() tab(data.frame(
  Component = c("Engine", "Aggregate bundle", "Raw hospital rows", "Rebuilt tables", "Printed values of the earlier edition", "Variable contract and provenance lock", "This paper"),
  Location = c("R/sql_engine/01_engine_child_jkn.R", "child_jkn_aggregates.rds", "data/raw/ (written by R/00_extract.R)", "R/rebuilt_objects.R, R/child_raw.R", "data/published_2026-07-03_raw_exhibits.csv, data/published_values.csv", "data/ of the project folder (August 2026 documents)", "Child_Health_JKN_Analysis.qmd"),
  Status = c("Run on 8 November 2026; the engine reads the database and cleans and aggregates inside the database", sprintf("%d objects, %s sampled children, %s visit rows", N_OBJ, fmt(nrow(pt)), fmt(A$meta$cv_rows)),
             "Hospital rows of the cohort, 1,163,808 claims and the 14,921 immunisation rows of primary care; checked against the bundle at every render", sprintf("%d of %d printed values reproduced", A$raw_check$matched, A$raw_check$of),
             "Printed values of the shares, counts and the age-standardised ratios that cannot be recomputed", "Documents of the project; the engine of the folder differs from the engine named in the provenance lock and reproduces the definitions of edition 2", "Single source; every number in the text is computed from the bundle, the raw rows or the number register"),
  check.names = FALSE))
