# Step 4. House look of the exhibits: the centre palette by name (MNC = maroon), the chart theme with black x and y axes, the table style, number
# formats, the source line, and the helper wcsv() that writes the numbers behind every exhibit to outputs/tables/<name>.csv and collects them for
# the workbook. Reads R/arc_style.R (through R/02_setup.R), data/icd10_3char.csv and the objects of R/03_load.R; writes outputs/tables/*.csv as the
# exhibits run.
CODE <- "MNC-E-01"
OUT_DIR <- "outputs"; TBL <- file.path(OUT_DIR, "tables"); dir.create(TBL, recursive = TRUE, showWarnings = FALSE)
XL <- list()
wcsv <- function(df, n){
  d <- as.data.frame(df); d[] <- lapply(d, function(c) if (is.factor(c)) as.character(c) else c)
  XL[[n]] <<- d
  utils::write.csv(d, file.path(TBL, paste0(n, ".csv")), row.names = FALSE)
  invisible(df); df }
ICDLAB <- tryCatch(setNames(read.csv("data/icd10_3char.csv", stringsAsFactors = FALSE), c("icd3", "disease")),   # ICD-10 three-character names from the dictionary labels
                   error = function(e) data.frame(icd3 = character(), disease = character()))
addlab <- function(df) df|>left_join(ICDLAB, by = "icd3")|>mutate(disease = ifelse(is.na(disease) | disease == "", "(name unavailable)", disease),
  lbl = paste0(icd3, " ", ifelse(nchar(disease) > 42, paste0(substr(disease, 1, 42), "..."), disease)))
## ---- centre palette by name: lead (maroon), tint, accent, categories, severity, age bands, sequential ramp ------------
LEAD <- arc_palette(CODE, "lead"); TINT <- arc_palette(CODE, "tint"); ACC <- arc_palette(CODE, "accent")
PAL  <- arc_palette(CODE, "cat"); SEQ <- arc_palette(CODE, "seq")
INK <- LEAD; MIST <- TINT; STEEL <- PAL[3]; SLATE <- PAL[4]
TEAL <- ARC_FIX[["teal"]]; CORAL <- ARC_FIX[["rust"]]; AMBER <- ARC_FIX[["gold"]]; GREY <- ARC_FIX[["grey"]]
SKY <- TINT; LGRAY <- "#cfd5dc"; LBLC <- ARC_INK; NAVY2 <- ARC_INK
GREEN <- ARC_FIX[["green"]]; ROSE <- ARC_FIX[["orange"]]; PLUM <- ARC_FIX[["purple"]]; INDIGO <- ARC_FIX[["navy"]]; GOLD <- ARC_FIX[["gold"]]
AB <- A$meta$aband_lab
ABAND_COLS <- setNames(arc_palette(CODE, "age"), AB)
ISLAND_COLS <- c("Java"=PAL[1],"Sumatra"=PAL[2],"Sulawesi"=PAL[3],"Kalimantan"=PAL[4],"Bali-Nusa Tenggara"=PAL[5],"Maluku-Papua"=PAL[6],"Unknown"=LGRAY)
ENTRY_COLS <- c("1 FKTP (Primary)"=TEAL,"2 FKRTL Outpatient"=TINT,"3 FKRTL Inpatient"=LEAD)
LVL_COLS   <- c("FKTP (Primary)"=TEAL,"FKRTL Outpatient"=TINT,"FKRTL Inpatient"=LEAD)
SEV_COLS   <- setNames(c(arc_palette(CODE, "sev"), LGRAY), c("1 Mild","2 Moderate","3 Severe","9 Other/Unknown"))
SET_COLS   <- c("Inpatient"=LEAD,"Outpatient"=TINT)
SEX_COLS   <- c("Male"=LEAD,"Female"=ACC)
fmt <- function(x) formatC(round(as.numeric(x)), format = "d", big.mark = ","); pc1 <- function(x) paste0(formatC(x, format = "f", digits = 1), "%")
yrx <- function() scale_x_continuous(breaks = 2015:2024, labels = function(x) paste0("'", substr(x, 3, 4)))
# the title, subtitle and source of a chart are written in its caption in the text, so the chart itself carries none
th <- function(b = 12) list(theme_arc(b), labs(title = NULL, subtitle = NULL, caption = NULL))
# the title of a table is its caption in the text, so the table keeps no header of its own
gfmt <- function(g) gt_arc(gt::rm_header(g))
CAP <- "Source: BPJS Kesehatan Sample Data 2015-2024 | Note: regular (household) sample, ages 0-17, weighted by PSTV15"
TBLS <- list()                                       # tables kept while their figure is drawn, printed in Appendix A.1
