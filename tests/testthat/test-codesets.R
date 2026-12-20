# Comorbidity and frailty code sets (plan M3 task 1). The counts and weights
# below were checked against two independent sources each; see
# tools/codesets/build_comorbidity.R for where they come from.

test_that("AHRQ Elixhauser Refined v2025.1 codes are complete", {
  e <- lib_codeset("elix_ahrq_v2025")
  expect_equal(nrow(e), 4542L)
  expect_equal(anyDuplicated(e$code), 0L)
  expect_equal(length(unique(e$label)), 48L)
  expect_true(all(e$match == "exact"))
  expect_true(all(e$code_type == "icd10"))
  expect_equal(e$label[e$code == "I110"], "HFHTN_CX")
  expect_equal(e$label[e$code == "B20"], "AIDS")
})

test_that("AHRQ measures carry POA rules, label expansion and index weights", {
  m <- lib_codeset("elix_ahrq_v2025_measures")
  expect_equal(nrow(m), 38L)
  # 17 measures need POA; CBVD has its own AHRQ rule
  expect_equal(sum(m$poa_required == "1"), 17L)
  expect_equal(m$rule[m$measure == "CBVD"], "cbvd")
  w <- function(meas, col) as.integer(m[[col]][m$measure == meas])
  expect_equal(c(w("HF", "w_mortality"), w("HF", "w_readmission")), c(14L, 7L))
  expect_equal(c(w("CANCER_METS", "w_mortality"), w("CANCER_METS", "w_readmission")), c(22L, 11L))
  expect_equal(c(w("OBESE", "w_mortality"), w("OBESE", "w_readmission")), c(-7L, -2L))
  # every label in the code list expands to at least one measure
  e <- lib_codeset("elix_ahrq_v2025")
  from <- unlist(strsplit(m$maps_from, ";", fixed = TRUE))
  expect_true(all(unique(e$label) %in% from))
  expect_true(grepl("HFHTN_CXRENLFL_SEV", m$maps_from[m$measure == "RENLFL_SEV"]))
})

test_that("Charlson Quan 2005 prefixes and weights", {
  ch <- lib_codeset("charlson_quan2005")
  expect_equal(nrow(ch), 289L)
  expect_equal(length(unique(ch$condition)), 17L)
  expect_equal(ch$condition[ch$code == "I21"], "mi")
  expect_true(all(ch$match == "prefix"))
  w <- lib_codeset("charlson_weights")
  expect_setequal(w$condition, unique(ch$condition))
  expect_equal(w$w_charlson[w$condition == "metacanc"], "6")
  expect_equal(w$excluded_by[w$condition == "canc"], "metacanc")
})

test_that("HFRS Gilbert 2018 codes and weights", {
  h <- lib_codeset("hfrs_gilbert2018")
  expect_equal(nrow(h), 109L)
  expect_equal(sum(as.numeric(h$weight)), 173.2, tolerance = 1e-9)
  expect_equal(h$weight[h$code == "F00"], "7.1")
  expect_equal(h$weight[h$code == "G81"], "4.4")
  expect_true(all(nchar(h$code) == 3L))
})

test_that("comorbidity code sets are upper case without dots and signed off", {
  for (id in c("elix_ahrq_v2025", "charlson_quan2005", "hfrs_gilbert2018")) {
    x <- lib_codeset(id)
    expect_true(all(grepl("^[A-Z0-9]+$", x$code)), info = id)
  }
  cs <- lib_codesets()
  ids <- c("elix_ahrq_v2025", "elix_ahrq_v2025_measures", "charlson_quan2005", "charlson_weights", "hfrs_gilbert2018")
  expect_true(all(ids %in% cs$id))
  expect_false(any(cs$draft[cs$id %in% ids]))
})
