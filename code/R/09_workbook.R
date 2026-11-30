# Step 9. Companion workbook: every exhibit of the paper as one sheet (outputs/tables_child_jkn.xlsx), under the name of the table written by wcsv().
# Reads the record of exhibits XL (R/04_house.R); writes the file to outputs/.
write_workbook <- function() {
  invisible({
    sheets <- lapply(XL, as.data.frame)
    names(sheets) <- make.unique(substr(names(sheets), 1, 31), sep = "_")
    writexl::write_xlsx(sheets, file.path(OUT_DIR, "tables_child_jkn.xlsx"))
  })
}
