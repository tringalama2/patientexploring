# Study-independent derived tables, built once at load (dev spec 4.2):
# d_admissions and d_admission_dx. Rules: design spec 4.1.

.sql_in <- function(x) sub("^\\[(.*)\\]$", "(\\1)", .sql_list(x))

#' Build d_admissions and d_admission_dx from the std_* tables
#'
#' @param con a DuckDB connection holding std_encounters, std_patients and
#'   std_diagnoses
#' @return `NULL`, invisibly
#' @keywords internal
derive_admissions <- function(con) {
  vals <- list(
    death = .sql_in(PE_DEATH_DISPOSITIONS),
    death_unknown = .sql_in(PE_DISPOSITION_UNKNOWN),
    poa_present = .sql_in(PE_POA_PRESENT),
    poa_not_present = .sql_in(PE_POA_NOT_PRESENT),
    poa_elig_no = .sql_in(PE_POA_ELIG_NO)
  )
  for (nm in c("admissions", "admission_dx")) {
    sql <- glue::glue(.pe_sql(nm, "derive"), .envir = list2env(vals), .open = "{{", .close = "}}")
    DBI::dbExecute(con, sql)
  }
  invisible(NULL)
}
