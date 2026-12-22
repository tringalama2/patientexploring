# Test case T10 (plan M8 task 12): iron deficiency by labs decides
# who is in the study, and creatinine and heart failure readmission are
# outcomes. The answers are planted, so the right result is known. Synthetic
# patients only.
source_t10 <- function(env = parent.frame()) {
  src <- parse(file.path(pe_repo_root(), "tools", "validate", "t10_labs.R"))
  for (e in src) if (!grepl("^suppressMessages|^if \\(sys.nframe", deparse(e)[1])) eval(e, env)
}

# Heart failure patients with planted labs. ferritin and tsat may be NA (not
# measured); aki plants creatinine 1.0 then 1.6 on day 2, or 1.1.
t10_con <- function(d, env = parent.frame()) {
  con <- mem_con(env)
  day0 <- as.Date("2022-03-01")
  rows <- lapply(seq_len(nrow(d)), function(i) {
    a <- hf_stay(paste0("E", i), paste0("P", i), day0)
    if (isTRUE(d$coded[i])) a$dx <- rbind(a$dx, dxrow("E61.1", start = day0, poa = "Y", enc = paste0("E", i), pid = paste0("P", i)))
    a
  })
  again <- which(d$readmit)
  rows <- c(rows, lapply(again, function(i) hf_stay(paste0("R", i), paste0("P", i), day0 + 20)))
  pts <- data.frame(patient_id = paste0("P", seq_len(nrow(d))), patient_birth_date = as.Date("1950-01-01") - 10 * seq_len(nrow(d)),
    patient_sex = d$sex, patient_ethnicity = "Not Hispanic or Latino")
  setup(con, rows, patients = pts)
  lab <- function(i, day, loinc, name, unit, v) if (length(i)) data.frame(patient_id = paste0("P", i), lab_collection_date = day0 + day,
    lab_collection_time = "07:00", lab_common_name = name, lab_name = name, lab_unit = unit, lab_value = as.character(v), loinc_code = loinc)
  f <- which(!is.na(d$ferritin)); t <- which(!is.na(d$tsat)); k <- which(!is.na(d$aki))
  DBI::dbWriteTable(con, "std_lab", rbind(lab(f, 0, "2276-4", "Ferritin", "ng/mL", d$ferritin[f]), lab(t, 0, "2502-3", "Transferrin saturation", "%", d$tsat[t]),
    lab(k, 0, "2160-0", "Creatinine", "mg/dL", 1), lab(k, 2, "2160-0", "Creatinine", "mg/dL", ifelse(d$aki[k], 1.6, 1.1))))
  con
}
t10_data <- local({
  g <- expand.grid(ferritin = c(50, 200, 400, NA), tsat = c(10, 30, NA))
  d <- g[rep(seq_len(nrow(g)), length.out = 480), ]
  d$sex <- rep(c("Female", "Male"), each = 240)
  # planted risks: women 30%, men 15%; 24 patients with no creatinine
  d$aki <- c(rep(c(TRUE, TRUE, TRUE, rep(FALSE, 7)), 24), rep(c(rep(TRUE, 3), rep(FALSE, 17)), 12))
  d$aki[seq(1, 480, 20)] <- NA
  d$readmit <- seq_len(480) %% 6 == 0
  d$coded <- !is.na(d$ferritin) & d$ferritin == 50 & seq_len(480) %% 5 == 0
  d
})
iron <- with(t10_data, { # by hand, in R's own three-valued logic
  (ferritin < 100) | (ferritin >= 100 & ferritin <= 299 & tsat < 20)
})

test_that("T10: iron deficiency by ferritin or saturation decides who is in the study", {
  source_t10()
  con <- t10_con(t10_data)
  s <- t10_study()
  s$eligibility$require_vars <- list("custom_var_5")
  b <- build_analytic(con, s)
  expect_setequal(b$data$patient_id, paste0("P", which(iron)))
  f <- utils::tail(b$flow, 4)
  expect_equal(f$n_patients, c(480, sum(!is.na(iron)), sum(iron, na.rm = TRUE), sum(iron, na.rm = TRUE)))
  expect_match(f$reason[2], "^Not known: ")
})

test_that("T10: planted creatinine rises and readmissions are found, and the estimate matches a hand-made model", {
  source_t10()
  con <- t10_con(t10_data)
  s <- t10_study()
  s$outcome$variable <- "custom_var_6"
  r <- pe_run_study(con, s)
  expect_equal(unique(r$sensitivity$n[r$sensitivity$analysis == "Main"]), 456)
  d <- t10_data
  d$age <- floor(as.numeric(as.Date("2022-03-01") - (as.Date("1950-01-01") - 10 * seq_len(480))) / 365.25)
  hand <- stats::glm(aki ~ I(sex == "Male") + age, stats::binomial(), d)
  est <- r$model$table$estimate_adj[1]
  ref <- exp(stats::coef(hand)[[2]])
  expect_equal(min(abs(log(est) - log(ref)), abs(log(est) + log(ref))), 0, tolerance = 0.02)
  expect_equal(r$feasibility$status[r$feasibility$check == "unmeasured"], "pass")
  gaps <- r$sensitivity[r$sensitivity$rule == PE_SENS_GAPS, ]
  expect_equal(gaps$n[1], 480)
  expect_equal(gaps$events[1], sum(d$aki, na.rm = TRUE))
  it <- out_result_items(r, lib_load())
  sens <- Filter(function(x) x$key == "sensitivity", it)[[1]]
  expect_equal(sens$title, "Sensitivity Analyses")
  expect_match(sens$notes, "counts them as not having the outcome", all = FALSE)
  dir <- withr::local_tempdir()
  out_bundle(r, dir)
  expect_true("Drugs.or.labs.matched.in.the.download" %in% names(utils::read.csv(file.path(dir, "definitions.csv"))))

  s$outcome$variable <- "custom_var_7"
  b <- build_analytic(con, s)$data
  expect_equal(b$custom_var_7[order(as.integer(sub("P", "", b$patient_id)))], t10_data$readmit)
})

test_that("T10: the real-data script finds the planted answers and hides small counts", {
  source_t10()
  r <- t10_report(t10_con(t10_data))
  p <- r$patients
  n <- function(def) unlist(p[p$definition == def, c("yes", "no", "not_known")], use.names = FALSE)
  expect_equal(n("Iron deficiency by labs"), as.character(c(sum(iron, na.rm = TRUE), sum(!iron, na.rm = TRUE), sum(is.na(iron)))))
  expect_equal(n("Creatinine 1.5 times baseline within 7 days")[3], "24")
  # the planted rise is 0.6 on day 2, so either rule finds the same patients
  expect_equal(n("Either creatinine rise"), n("Creatinine 1.5 times baseline within 7 days"))
  expect_equal(r$labs$used, rep("yes", 3))
  expect_false("lab_patients" %in% names(r$labs)) # total minus the listed unit would show a rare unit
  # every row counts the same patients, so no two totals can be subtracted
  con <- t10_con(t10_data)
  DBI::dbExecute(con, "update d_admissions set inhospital_death = true where encounter_id in ('E1', 'E2', 'E3')")
  raw <- t10_report(con)$raw
  expect_length(unique(lengths(raw)), 1L)
  small <- .t10_part(c(rep(TRUE, 4), rep(FALSE, 50), rep(NA, 20)))$shown
  expect_equal(unname(small), c("<11", "50", "hidden"))
  expect_equal(.t10_part(rep(TRUE, 30), c(35, 0, 0))$shown[["yes"]], "hidden")
  # one definition inside another: 80 and 82 would show the 2 (review, finding 3)
  p <- list(all = .t10_part(rep(c(TRUE, FALSE), c(82, 100))), part = .t10_part(rep(c(TRUE, FALSE), c(80, 102))), far = .t10_part(rep(c(TRUE, FALSE), c(40, 142))))
  h <- .t10_nested(p, list(c("part", "all"), c("far", "all")))
  expect_true(all(h$part$shown == "hidden"))
  expect_equal(unname(h$all$shown), c("82", "100", "0"))
  expect_equal(unname(h$far$shown), c("40", "142", "0"))
  # every pair the report prints has a rule, by the names it prints
  expect_true(all(unlist(T10_NESTED) %in% r$patients$definition))
})

test_that("the target trial's protocol says who was kept by lab", {
  source_t10()
  l <- t10_study()
  s <- t5_study()
  s$custom_codesets <- l$custom_codesets; s$custom_variables <- l$custom_variables
  s$eligibility$require_vars <- list("custom_var_5")
  p <- out_protocol_table(s, lib_load())
  expect_match(p[["Target trial"]][1], "Only patients with \u201cIron deficiency by labs\u201d.", fixed = TRUE)
  s$time_zero$anchor <- "discharge_date"; s$outcome$variable <- "readmit_30d"
  expect_match(out_protocol_table(s, lib_load())$Emulation[1], "not measured, were not eligible")
})
