# Comorbidity helpers shared by the SQL templates and the outputs.

#' Hospital Frailty Risk Score groups (Gilbert 2018: low < 5, intermediate
#' 5 to 15, high > 15). Labels match inst/sql/var/hfrs_group.sql.
#' @param score numeric HFRS
#' @return character
#' @keywords internal
hfrs_group_label <- function(score) {
  ifelse(score < PE_HFRS_CUTS[[1]], "Low (under 5)",
    ifelse(score <= PE_HFRS_CUTS[[2]], "Intermediate (5 to 15)", "High (over 15)"))
}
