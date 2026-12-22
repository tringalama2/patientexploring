# Steve's code set review, 2026-12-20: cirrhosis, aortic stenosis and sepsis
# revised and signed off; cirrhosis carries a methods note.

signed <- c("cirrhosis_v1", "aortic_stenosis_v1", "sepsis_v1")

test_that("cirrhosis uses the Shearer 2022 consensus set without K74.3", {
  x <- lib_codeset("cirrhosis_v1")
  expect_false("K743" %in% x$code)
  expect_true(all(c("K703", "K746", "I85", "K766", "K729", "K767") %in% x$code))
  expect_equal(x$match[x$code == "I85"], "prefix") # covers I85.1x, the CM home of WHO I98.2/I98.3
  expect_equal(x$match[x$code == "K729"], "prefix")
})

test_that("aortic stenosis adds rheumatic and congenital codes", {
  x <- lib_codeset("aortic_stenosis_v1")
  expect_setequal(x$code, c("I350", "I352", "I060", "I062", "Q230"))
})

test_that("sepsis adds organism-specific and postprocedural codes", {
  x <- lib_codeset("sepsis_v1")
  want <- c("A40", "A41", "R652", "A021", "A227", "A267", "A282", "A327", "A392", "A393", "A394",
    "A427", "A5486", "B007", "B377", "A207", "A217", "A241", "T8144", "T8112")
  expect_setequal(x$code, want)
  expect_true(all(x$match[x$code %in% c("A392", "A393", "A394", "T8144", "T8112")] == "prefix"))
})

test_that("every shipped code set is signed off except the M7, M6 and M8 drafts (Steve, 2026-12-20; M5b sets 2026-12-21)", {
  cs <- lib_codesets()
  m7_drafts <- c("hf_v1", "iron_deficiency_v1", "anemia_v1", "iron_iv_v1", "iron_oral_v1")
  m6_drafts <- c("arrhythmia_quan2005_v1", "prior_mi_v1", "hyperlipidemia_v1", "tobacco_use_v1", "med_nonadherence_v1", "admission_type_v1")
  m8_drafts <- "creatinine_v1"
  expect_true(all(cs$id[cs$draft] %in% c(m7_drafts, m6_drafts, m8_drafts)))
  expect_equal(cs$version[match(signed, cs$id)], c(2L, 2L, 3L))
})

test_that("choosing cirrhosis puts the reason for its code set in the methods", {
  s <- t1_study()
  s$covariates <- list("age", "cirrhosis")
  txt <- out_methods(s, lib_load())
  expect_match(txt, "Shearer")
  expect_match(txt, "K74.3", fixed = TRUE)
  expect_false(grepl("Shearer", out_methods(t1_study(), lib_load())))
})

test_that("M7 condition sets: anemia leaves out iron deficiency and sickle-cell trait; heart failure has I50 and I11.0", {
  m <- function(id, codes) {
    x <- lib_codeset(id)
    vapply(codes, function(cd) any((x$match == "exact" & x$code == cd) | (x$match == "prefix" & startsWith(cd, x$code))), TRUE)
  }
  expect_equal(unname(m("anemia_v1", c("E611", "D509", "D649", "D573", "D571"))), c(FALSE, TRUE, TRUE, FALSE, TRUE))
  expect_equal(unname(m("hf_v1", c("I5022", "I110", "I119", "I0981"))), c(TRUE, TRUE, FALSE, TRUE))
  expect_equal(unname(m("iron_deficiency_v1", c("E611", "D509"))), c(TRUE, FALSE))
})
