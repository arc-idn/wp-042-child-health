# Child Health in Indonesia’s National Health Insurance (JKN), 2015-2024

ARC Working Paper No. 42, version 1 (29 November 2026). ARC Research Center, Maternal Neonatal Child Health. ARC Working Papers, Volume 1, Issue 3 (Mothers, children and older people).

- Paper page: https://arcinstitute.or.id/working-papers/42/
- Version 1 PDF: attached to the release [v1](https://github.com/arc-idn/wp-042-child-health/releases/tag/v1) (ARC-WP-042-v1.pdf)
- Licences: paper text and tables CC BY 4.0 (`LICENSE-text`), code MIT (`LICENSE`)

## The question

Lower respiratory infections, diarrhoea and complications of birth are leading causes of death among children under five worldwide (Perin et al., 2022). The national health insurance scheme, Jaminan Kesehatan Nasional (JKN), covers most Indonesian children. Little is known from JKN claims about how many children the scheme serves over time, how children reach care, what conditions and costs the claims record, and whether care is equal between regions and membership segments. The analysis used JKN claims from 2015 to 2024 to describe care for children aged 0 to 17 years. Eight questions covered how many children JKN served over time, who and where the children were, the care pathway, reasons for care, preventable care and deaths, layered burden, spending and inequality.

<details><summary>Abstract</summary>

Background. Lower respiratory infections, diarrhoea and complications of birth are leading causes of death among children under five worldwide (Perin et al., 2022). The national health insurance scheme, Jaminan Kesehatan Nasional (JKN), covers most Indonesian children. Little is known from JKN claims about how many children the scheme serves over time, how children reach care, what conditions and costs the claims record, and whether care is equal between regions and membership segments. The analysis used JKN claims from 2015 to 2024 to describe care for children aged 0 to 17 years. Eight questions covered how many children JKN served over time, who and where the children were, the care pathway, reasons for care, preventable care and deaths, layered burden, spending and inequality.

Methods. The analysis used the regular sample of the BPJS Kesehatan Sample Data, about one per cent of members, weighted to national projections. The cohort included 527,236 children, defined as members aged 0 to 17 years with at least one primary-care or hospital claim. The analysis described weighted children served each year, the level of care at first contact, referral, hospital travel and recorded conditions. The analysis also described admissions for ambulatory care sensitive conditions, hospital deaths, the count of monitored conditions per child, the verified amount of hospital spending, and inequality by membership segment, province and island. The descriptive analysis compares findings with the framework’s seven hypotheses.

Findings. The weighted number of children served rose from 6,752,235 in 2015 to 17,333,702 in 2024, after a fall of 33.1% from 2019 to 2021. Of the children, 78.6% entered at primary care, and 65.9% of the infants entered through an inpatient stay. Claims recorded upper respiratory infection for 52.9% of the sampled children, and 19.7% of the admissions were for ambulatory care sensitive conditions. Of the children, 30.9% carried two or more monitored conditions; children with two or more monitored conditions cost 2.3 times as much per child as children with none or one. Hospital spending on the verified amount rose from IDR 6,658 billion in 2015 to IDR 12,601 billion in 2024; admissions took 76.2% of 2024 spending, and the costliest 10% of children absorbed 52.8%. The served rate of the wage-earner segment was 1.4 times the rate of the regionally subsidised segment, and the served rate of DKI Jakarta was 5.2 times the rate of Papua. Of the hospital episodes for children in Maluku and Papua, 17.5% occurred in another province.

Interpretation. JKN pays for a rapidly growing volume of care for children. Four in five children enter through primary care. Children in the east and children in the subsidised segments are served least. The served rate is a floor under the burden because children who do not reach a facility are absent. The claims record no anthropometry, no deaths outside hospital and only part of the immunisation children receive. Referral, diagnosis and discharge status recording changed over time, so the 2015 and 2016 series require careful interpretation. The share of children who enter at primary care by segment and island, the share of outpatient hospital visits with a recorded referral, the share of admissions for ambulatory care sensitive conditions and the served rate per 1,000 child members by province and segment would show whether care for children improves.

Keywords: child health; national health insurance; claims data; primary care; hospital care; preventable hospitalisation; health care costs; health inequality; Indonesia; JKN

</details>

## This repository is the paper

This working paper is published as an open repository. Its text, the code that produces every number in it, and the aggregate tables that passed a disclosure check are here, so anyone can read, rerun, question and improve the analysis. Contributions take the place of peer review: open an issue to report an error or ask a question, or open a pull request with a correction. An ARC editor reviews and merges, and a merged contribution makes its author a co-author of the next version. Each tagged release `vK` is version K of the paper on the ARC website. See `CONTRIBUTING.md`.

## What is in the repository

| Folder | Contents |
|---|---|
| `paper/` | The Quarto source of the paper: `Child_Health_JKN_Analysis.qmd` with its chapters in `paper/sections/`, `_quarto.yml` and the reference list. The links `paper/R` point to the code it runs. |
| `code/` | The analysis code (17 scripts in R, with the style files of the render; 21 files in all). |
| `outputs/` | 12 aggregate tables behind the paper's exhibits that passed the disclosure check below. |
| `.env.example` | The names of the environment variables the code reads (paths and database settings). |

Paths to local folders and names of ARC machines in comments of the code and of the Quarto source were replaced by placeholders or environment variables; the analysis itself is unchanged.

**Not in the repository:** the restricted microdata and every file derived from individual records; 122 tables that did not pass the disclosure check (listed below); figure images, which the render draws again; workbooks that combine many tables; map boundary files; and internal working notes.

## Data access

**BPJS Kesehatan Sample Data (restricted).** The claims come from the BPJS Kesehatan Sample Data (Data Sampel BPJS Kesehatan), a sample of members of Indonesia's national health insurance scheme (JKN) with their primary care (FKTP) and hospital (FKRTL) claims, released by BPJS Kesehatan to registered researchers. Researchers apply to BPJS Kesehatan through its JKN data portal (linked from https://www.bpjs-kesehatan.go.id) or by a written request with a research proposal to the agency's public information office (PPID). The data are released under BPJS Kesehatan's terms of use, so ARC cannot share the files, and no row of them is in this repository.

## How to reproduce the paper

1. Obtain the data through the route above. Keep the files outside this repository, or under `data/`, which git ignores.
2. Install Quarto (1.4 or later); R (4.3 or later) with the packages the code loads (`DBI`, `RPostgres`, `bit64`, `dplyr`, `ggplot2`, `gt`, `jsonlite`, `knitr`, `openxlsx`, `tibble`, `tidyr`, `writexl`).
3. Copy `.env.example` to `.Renviron` in the repository folder (or export the variables) and fill in the values.
4. If you work from a PostgreSQL copy of the sample, run the extraction scripts first; they read the connection settings from the `BPJS_DB_*` variables: `code/R/00_extract.R`, `code/R/sql_engine/01_engine_child_jkn.R`.
5. The render reads intermediate files written by the analysis steps (`child_jkn_aggregates.rds`); these hold results computed from individual records and are not in the repository, so they are rebuilt from the data by the code.
6. Render the paper from the `paper/` folder: `cd paper && quarto render Child_Health_JKN_Analysis.qmd`. The header comment of `Child_Health_JKN_Analysis.qmd` describes the order of the steps. The render writes the tables behind the exhibits to `paper/outputs/`, which git ignores.
7. Compare the result with the version 1 PDF and with the tables in `outputs/`. If a number differs, open an issue.

On Windows, git may check out the folder links in `paper/` (`paper/R`) as small text files; copy the folders of the same name from `code/` into `paper/` instead.

**Round 3 suppression.** The published edition carries further suppression from the third independent disclosure review (29 November 2026) that the paper source does not make by itself: cells withheld so that a small cell cannot be recovered by subtraction, groups merged, sentences reworded, and figure bars and labels removed. After every render, `paper/disclosure/round3/apply_round3.py` applies these edits to the rendered page, before the disclosure gate (`paper/_quarto.yml`). A rerun reproduces the published exhibits only through these steps. The step fails closed: if the rerun's page no longer matches the page the suppression was written for, the render stops and the page is renamed `<name>.NOT-FOR-PUBLICATION.html`. Nothing from a rerun is republished without that review: compare the page with the published version at https://arcinstitute.or.id/working-papers/42/ and update the suppression first.

## Disclosure control in the code

No count of people, claims, episodes or deaths under 10 may reach the paper, and the code enforces the rule each time
the paper is rendered, not only in this version:

- `code/R/sdc.R` is sourced by the number register: a registered count of 1 to 9 prints as "fewer than 10" in the text
  (numbers that are not counts of people, such as medians of days or numbers of checks, are listed in `SDC_KEEP`), and
  `sdc_fold()` folds the categories of a bar chart that hold fewer than 10 into a larger category;
- `paper/disclosure/gate.py` runs after every render (post-render step in `paper/_quarto.yml`). In every table it
  writes a count under 10 as `<10`, a value computed from it as `n<10`, and a further cell as `withheld` where a total
  or another printed number would reveal the hidden count by subtraction; it then stops the render with an error when a
  count under 10 is still written in the text or in a figure label. The phrases it accepts (proportions, category labels,
  definitions) are listed in `paper/disclosure/allow.json`;
- `.github/workflows/disclosure.yml` runs the same gate on every push and pull request (`gate.py --tree .`).

The gate needs Python 3 with `beautifulsoup4` (`pip install -r paper/disclosure/requirements.txt`).

## Disclosure check of the tables

Every table of the analysis was checked before it entered `outputs/`, and anything the check could not verify was left out. A table is kept only when it holds aggregates, with no row-level or person-level column; when every row that carries a number also carries the raw number of people it describes and that number is 10 or more; when every count cell is 10 or more; when no share implies a group of fewer than 10 people; and when no cell can be recovered by subtracting it from a total or from another published number of the paper or of another table.

<details><summary>Tables in outputs/ (12)</summary>

- `outputs/tables/A1_prev_year_total.csv`
- `outputs/tables/B0_visiting_year.csv`
- `outputs/tables/F4_neonatal_overall.csv`
- `outputs/tables/I3_equity_island.csv`
- `outputs/tables/I4_visits_per_child.csv`
- `outputs/tables/framework_fig1.csv`
- `outputs/tables/A1_prev_year_total.csv`
- `outputs/tables/A3_geo_prov.csv`
- `outputs/tables/B0_visiting_year.csv`
- `outputs/tables/F3_cond_sex.csv`
- `outputs/tables/I3_equity_island.csv`
- `outputs/tables/I4_visits_per_child.csv`

</details>

<details><summary>Tables available on request under the data owner's terms (122)</summary>

These tables were withheld because the check could not verify them; they are available on request under the data owner's terms (partnership@arcinstitute.or.id).

- `_numbers.csv`
- `tables/A1_prev_year.csv`
- `tables/A2_pyramid.csv`
- `tables/A2_pyramid_tab.csv`
- `tables/A3_geo_island.csv`
- `tables/A3_geo_prov.csv`
- `tables/A4_prev_island_year.csv`
- `tables/A4_prev_island_year_tab.csv`
- `tables/A5_stable_sub.csv`
- `tables/B1_entry.csv`
- `tables/B2_entry_band.csv`
- `tables/B2_entry_band_tab.csv`
- `tables/B3_entry_seg.csv`
- `tables/B3_entry_seg_tab.csv`
- `tables/C1_fktp_dx.csv`
- `tables/C2_fktp_year.csv`
- `tables/C3_coverage.csv`
- `tables/D1_referral.csv`
- `tables/D2_ref_type.csv`
- `tables/D3_ref_geo.csv`
- `tables/E1_geo_resfac.csv`
- `tables/E1_util_year.csv`
- `tables/E1_util_year_tab.csv`
- `tables/E2_geo_outdist.csv`
- `tables/E2_los_band.csv`
- `tables/E3_deserts.csv`
- `tables/E3_los_year.csv`
- `tables/E4_severity.csv`
- `tables/E4_severity_year.csv`
- `tables/E5_inp_dx.csv`
- `tables/E6_out_dx.csv`
- `tables/F1_cond_prev.csv`
- `tables/F2_cond_band.csv`
- `tables/F2_cond_band_tab.csv`
- `tables/F3_cond_sex.csv`
- `tables/F3_cond_sex_tab.csv`
- `tables/F4_neonatal_year.csv`
- `tables/F5_infect_year.csv`
- `tables/F5_infect_year_tab.csv`
- `tables/F6_acsc.csv`
- `tables/F6_acsc_year.csv`
- `tables/F7_mort_band.csv`
- `tables/F7_mort_year.csv`
- `tables/F8_vpd_fraction.csv`
- `tables/F8_vpd_year.csv`
- `tables/G1_ncond_dist.csv`
- `tables/G2_ncond_band.csv`
- `tables/G3_cost_split.csv`
- `tables/G4_cooccur.csv`
- `tables/H1_cost_year.csv`
- `tables/H2_cost_setting_tab.csv`
- `tables/H2_cost_setting_year.csv`
- `tables/H3_cost_band.csv`
- `tables/H4_cost_island.csv`
- `tables/H5_cbg_top.csv`
- `tables/H5_pareto.csv`
- `tables/I1_served_rate.csv`
- `tables/I1b_repr_index.csv`
- `tables/I2_equity_segment.csv`
- `tables/I5_served_rate_seg.csv`
- `tables/I6_conc_index.csv`
- `tables/I6_ses_gradient.csv`
- `tables/I7_age_std_seg.csv`
- `tables/L0_cohort_flow.csv`
- `tables/L0_strata.csv`
- `tables/T00_headline.csv`
- `tables/raw_candidates.csv`
- `tables/raw_vs_published.csv`
- `tables/revision-changes.csv`
- `tables/A1_prev_year.csv`
- `tables/A2_pyramid.csv`
- `tables/A2_pyramid_tab.csv`
- `tables/A3_geo_island.csv`
- `tables/A4_prev_island_year.csv`
- `tables/A4_prev_island_year_tab.csv`
- `tables/B1_entry.csv`
- `tables/B2_entry_band.csv`
- `tables/B2_entry_band_tab.csv`
- `tables/B3_entry_seg.csv`
- `tables/B3_entry_seg_tab.csv`
- `tables/C1_fktp_dx.csv`
- `tables/C2_fktp_year.csv`
- `tables/C3_coverage.csv`
- `tables/D1_referral.csv`
- `tables/E1_util_year.csv`
- `tables/E1_util_year_tab.csv`
- `tables/E2_los_band.csv`
- `tables/E3_deserts.csv`
- `tables/E3_los_year.csv`
- `tables/E4_severity.csv`
- `tables/E4_severity_year.csv`
- `tables/E5_inp_dx.csv`
- `tables/E6_out_dx.csv`
- `tables/F1_cond_prev.csv`
- `tables/F2_cond_band.csv`
- `tables/F2_cond_band_tab.csv`
- `tables/F3_cond_sex_tab.csv`
- `tables/F4_neonatal_overall.csv`
- `tables/F4_neonatal_year.csv`
- `tables/F5_infect_year.csv`
- `tables/F5_infect_year_tab.csv`
- `tables/F6_acsc.csv`
- `tables/F6_acsc_year.csv`
- `tables/F7_mort_band.csv`
- `tables/F7_mort_year.csv`
- `tables/G1_ncond_dist.csv`
- `tables/G2_ncond_band.csv`
- `tables/H1_cost_year.csv`
- `tables/H2_cost_setting_tab.csv`
- `tables/H2_cost_setting_year.csv`
- `tables/H3_cost_band.csv`
- `tables/H4_cost_island.csv`
- `tables/H5_cbg_top.csv`
- `tables/H5_pareto.csv`
- `tables/I1_served_rate.csv`
- `tables/I1b_repr_index.csv`
- `tables/I2_equity_segment.csv`
- `tables/I5_served_rate_seg.csv`
- `tables/I6_conc_index.csv`
- `tables/I6_ses_gradient.csv`
- `tables/L0_cohort_flow.csv`
- `tables/L0_strata.csv`

</details>

## How to cite

ARC Research Center, Maternal Neonatal Child Health (2026). *Child Health in Indonesia’s National Health Insurance (JKN), 2015-2024* (ARC Working Paper No. 42, version 1). ARC Institute. https://arcinstitute.or.id/working-papers/42/

`CITATION.cff` holds the same reference in a form GitHub and reference managers read.

## Licences

The code in `code/` is released under the MIT licence (`LICENSE`). The paper text in `paper/` and the tables in `outputs/` are released under the Creative Commons Attribution 4.0 International licence (`LICENSE-text`). The data themselves belong to their owners and are not covered by either licence.
