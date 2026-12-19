# Spike Task 4 (throwaway): Table 1 for the fixed cohort, by in-hospital death,
# with standardized mean differences (gtsummary, as in cocci-cohort).

spike_table1 <- function(df) {
  d <- df[, c("age", "sex", "race_group", "ethnicity", "los_days", "inhospital_death")]
  d$inhospital_death <- factor(d$inhospital_death,
    levels = c(FALSE, TRUE),
    labels = c("Survived to discharge", "Died in hospital")
  )
  tbl <- gtsummary::tbl_summary(
    d,
    by = inhospital_death,
    label = list(
      age ~ "Age, years", sex ~ "Sex", race_group ~ "Race",
      ethnicity ~ "Ethnicity", los_days ~ "Length of stay, days"
    ),
    # LOS is a count of days with few distinct values in small cohorts, which
    # gtsummary would otherwise summarize as categorical.
    type = list(age ~ "continuous", los_days ~ "continuous"),
    missing_text = "Missing"
  ) |>
    gtsummary::add_overall()
  # SMDs need both groups; a tiny cohort may have no deaths at all.
  if (all(table(d$inhospital_death) > 0)) {
    tbl <- gtsummary::add_difference(tbl, test = gtsummary::everything() ~ "smd") |>
      # Table 1 reports the SMD itself (balance, not inference), so drop its CI.
      gtsummary::modify_column_hide(columns = "conf.low") |>
      gtsummary::modify_header(estimate = "**SMD**")
  }
  tbl
}
