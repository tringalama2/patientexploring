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

test_that("medication strategy sets match on fields and are signed off (Steve, 2026-12-21)", {
  cs <- lib_codesets()
  g <- cs[cs$id == "glucocorticoid_systemic_v1", ]
  expect_equal(g$kind, "medication")
  expect_equal(g$role, "strategy")
  expect_false(g$draft)
  x <- lib_codeset("glucocorticoid_systemic_v1")
  expect_setequal(names(x), c("field", "value", "match", "description"))
  expect_true(all(x$field %in% c("pharm_class", "generic_name", "route")))
  expect_true(any(x$field == "pharm_class" & toupper(x$value) == "GLUCOCORTICOIDS"))
  expect_false(any(x$field == "route" & grepl("INHAL|TOPICAL|OPHTH|INTRA-ARTIC", toupper(x$value))))
  n <- .normalize_codeset(x)
  expect_true(all(n$value == toupper(n$value)))
  expect_setequal(names(n), c("field", "value", "match"))
})

test_that("the CAP set (v2) has influenza, J17 and Legionnaires', COVID-19 and non-CAP pneumonia are exclusion sets", {
  cs <- lib_codesets()
  expect_equal(cs$role[cs$id == "cap_v1"], "condition")
  expect_false(cs$draft[cs$id == "cap_v1"])
  cap <- .normalize_codeset(lib_codeset("cap_v1"))
  hit <- function(code) any((cap$match == "prefix" & startsWith(code, cap$code)) | (cap$match == "exact" & cap$code == code))
  for (code in c("J13", "J14", "J159", "J150", "J160", "J189", "J181", "J120", "J129", "J1289",
    "J09X1", "J1000", "J1001", "J1008", "J1100", "J1108", "A481", "J17")) expect_true(hit(code), label = code)
  for (code in c("J690", "J440", "U071", "J95851", "B59", "B380")) expect_false(hit(code), label = code)
  # J12 is a prefix (Steve, v2), so J12.82 is in cap_v1; the COVID-19 set removes it
  cv <- .normalize_codeset(lib_codeset("covid19_v1"))
  expect_true(all(c("U071", "J1282") %in% cv$code))
  nc <- .normalize_codeset(lib_codeset("pneumonia_not_cap_v1"))
  nhit <- function(code) any((nc$match == "prefix" & startsWith(code, nc$code)) | (nc$match == "exact" & nc$code == code))
  for (code in c("J95851", "B59", "B250", "P239", "A150")) expect_true(nhit(code), label = code)
  expect_false(nhit("J189"))
  # every code in the three sets exists in ICD-10-CM FY2025
  cm <- do.call(rbind, lapply(1:3, function(i) utils::read.csv(system.file("codesets", sprintf("icd10cm_fy2025_%d.csv", i),
    package = "patientexploring"), colClasses = "character")))
  expect_true(all(c(cap$code, cv$code, nc$code) %in% cm$code))
})

test_that("a medication set with an unknown field or match is refused", {
  ok <- data.frame(field = c("pharm_class", "route"), value = c("GLUCOCORTICOIDS", "ORAL"),
    match = c("exact", "exact"))
  expect_silent(patientexploring:::.codeset_check_medication(ok, "x"))
  bad <- ok
  bad$field[2] <- "dose"
  expect_error(patientexploring:::.codeset_check_medication(bad, "x"), "x.*dose")
  bad <- ok
  bad$match[1] <- "prefix"
  expect_error(patientexploring:::.codeset_check_medication(bad, "x"), "prefix.*generic")
  gen <- data.frame(field = c("generic_name", "route"), value = c("IRON SUCROSE", "INTRAVENOUS"),
    match = c("prefix", "exact"))
  expect_silent(patientexploring:::.codeset_check_medication(gen, "x"))
  gen$match[2] <- "prefix"
  expect_error(patientexploring:::.codeset_check_medication(gen, "x"), "prefix.*generic")
  expect_silent(lib_codeset("glucocorticoid_systemic_v1"))
})

test_that("the steroid set matches the Fresno route labels from check 23 (Oral, Injection)", {
  x <- patientexploring:::.normalize_codeset(lib_codeset("glucocorticoid_systemic_v1"))
  expect_true(all(c("ORAL", "INJECTION") %in% x$value[x$field == "route"]))
})
