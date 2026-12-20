# Comorbidity scores and the readmission follow-up rule (plan M3 task 2).

# One PE admission for P1 on 2022-03-01 (index code I26.99 POA) plus extra
# diagnosis rows: own stay (enc E1) or earlier encounters (enc E0, day -n).
cm_setup <- function(con, extra_dx, extra_enc = NULL) {
  rows <- list(pe_adm("E1", "P1", "2022-03-01", encounterdischargedate = as.Date("2022-03-05")))
  if (!is.null(extra_enc)) rows <- c(rows, extra_enc)
  enc <- rbind_fill(lapply(rows, `[[`, "enc"))
  dx <- rbind(do.call(rbind, lapply(rows, `[[`, "dx")), extra_dx)
  patients <- data.frame(patient_id = unique(enc$patient_id), patient_birth_date = as.Date("1950-01-01"),
    patient_sex = "Female", patient_ethnicity = "Not Hispanic or Latino")
  fixture_std(con, enc, dx, patients)
}
own <- function(code, poa = "Y", ...) dxrow(code, start = "2022-03-01", poa = poa, enc = "E1", ...)
prior <- function(code, days_before) {
  dxrow(code, "Encounter Dx", start = format(as.Date("2022-03-01") - days_before), enc = "E0")
}
cm_run <- function(con, covs, outcome = "inhospital_death") {
  s <- t1_study(outcome)
  s$covariates <- as.list(covs)
  build_analytic(con, s, lib_load())$data
}

test_that("a combined AHRQ label counts toward each of its measures, with POA rules", {
  con <- mem_con()
  cm_setup(con, own("I11.0", "Y"))
  d <- cm_run(con, c("elix_hf", "elix_htn_cx"))
  expect_true(d$elix_hf)
  expect_true(d$elix_htn_cx)

  con <- mem_con()
  cm_setup(con, own("I11.0", "N"))
  d <- cm_run(con, c("elix_hf", "elix_htn_cx"))
  expect_false(d$elix_hf)          # heart failure needs POA
  expect_true(d$elix_htn_cx)       # complicated hypertension is POA-neutral
})

test_that("AHRQ hierarchy: complicated diabetes replaces uncomplicated", {
  con <- mem_con()
  cm_setup(con, rbind(own("E11.22"), own("E11.9")))
  d <- cm_run(con, c("elix_diab_cx", "elix_diab_uncx", "elix_count"))
  expect_true(d$elix_diab_cx)
  expect_false(d$elix_diab_uncx)
  expect_equal(d$elix_count, 1)
})

test_that("the admission's own principal diagnosis is not a comorbidity", {
  con <- mem_con()
  # I26.99 is the principal; make heart failure principal-flagged too
  hf <- dxrow("I50.9", "Hospital Problem", princ = TRUE, start = "2022-03-02", poa = "Y", enc = "E1")
  cm_setup(con, rbind(hf, own("I50.9", "Y")))
  d <- cm_run(con, c("elix_hf"))
  expect_false(d$elix_hf)
})

test_that("lookback counts codes from 365 days before T0, not earlier", {
  con <- mem_con()
  e0 <- list(enc = adm("E0", "P1", "2021-08-13", inpt = FALSE), dx = prior("I50.9", 200)[0, ])
  cm_setup(con, prior("I50.9", 200), list(e0))
  expect_true(cm_run(con, "elix_hf")$elix_hf)
  con <- mem_con()
  cm_setup(con, prior("I50.9", 400), list(e0))
  expect_false(cm_run(con, "elix_hf")$elix_hf)
})

test_that("Charlson: metastatic replaces any malignancy; POA=N on the stay doesn't count", {
  con <- mem_con()
  cm_setup(con, rbind(own("C78.7"), own("C18.9"), own("I21.4", "N")))
  d <- cm_run(con, c("charlson_score", "charlson_score_quan2011"))
  expect_equal(d$charlson_score, 6)
  expect_equal(d$charlson_score_quan2011, 6)
})

test_that("HFRS sums Gilbert weights once per code category and groups at 5 and 15", {
  con <- mem_con()
  cm_setup(con, rbind(own("G81.90"), own("F05"), own("F05")))
  d <- cm_run(con, c("hfrs_score", "hfrs_group"))
  expect_equal(d$hfrs_score, 4.4 + 3.2, tolerance = 1e-9)
  expect_equal(d$hfrs_group, "Intermediate (5 to 15)")
  expect_equal(hfrs_group_label(c(0, 4.9, 5, 15, 15.1)),
    c("Low (under 5)", "Low (under 5)", "Intermediate (5 to 15)", "Intermediate (5 to 15)", "High (over 15)"))
})

test_that("Elixhauser indexes sum AHRQ weights", {
  con <- mem_con()
  cm_setup(con, rbind(own("I50.9"), own("C78.7")))
  d <- cm_run(con, c("elix_mortality_index", "elix_readmission_index"))
  expect_equal(d$elix_mortality_index, 14 + 22)
  expect_equal(d$elix_readmission_index, 7 + 11)
})

test_that("a patient with no comorbidity codes gets FALSE and 0, never NA", {
  con <- mem_con()
  cm_setup(con, own("Z00.00")[0, ])
  d <- cm_run(con, c("elix_hf", "elix_count", "charlson_score", "hfrs_score", "hfrs_group"))
  expect_false(d$elix_hf)
  expect_equal(c(d$elix_count, d$charlson_score, d$hfrs_score), c(0, 0, 0))
  expect_equal(d$hfrs_group, "Low (under 5)")
})

test_that("readmission needs 30 days of follow-up after discharge", {
  con <- mem_con()
  late <- PE_DATA_END - 10
  fixture_std(con, adm("E1", "P1", format(late - 3), encounterdischargedate = late),
    rbind(dxrow("I26.99", "Billing Diagnosis", start = format(late - 3), poa = "Y")),
    data.frame(patient_id = "P1", patient_birth_date = as.Date("1950-01-01")))
  expect_equal(nrow(build_analytic(con, t1_study("readmit_30d"))$data), 0)
  expect_equal(nrow(build_analytic(con, t1_study("inhospital_death"))$data), 1)
})

test_that("comorbidity choices carry a group for the covariate screen", {
  local_draft_codesets()
  ch <- lib_choices(lib_load(), "covariate")
  expect_equal(ch$group[ch$id == "elix_hf"], "Comorbidities (Elixhauser, AHRQ)")
  expect_equal(sum(startsWith(ch$id, "elix_")), 41L)  # 38 flags + count + 2 indexes
  expect_true(all(ch$draft[startsWith(ch$id, "elix_")]))
})
