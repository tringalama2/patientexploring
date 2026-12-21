# ICD-10-CM search and custom code lists (M4 task 3).

test_that("search finds codes by code, with or without the dot, and by words", {
  r <- icd_search("I26")
  expect_gt(nrow(r), 3L)
  expect_true(all(startsWith(r$code, "I26")))
  expect_equal(r$code[1], "I26") # the category comes first
  expect_equal(icd_search("I26.0")$code, icd_search("i260")$code)
  w <- icd_search("pulmonary embolism")
  expect_true(any(startsWith(w$code, "I26")))
  expect_true(all(grepl("pulmonary", tolower(w$description)) & grepl("embolism", tolower(w$description))))
  expect_equal(nrow(icd_search("")), 0L)
  expect_equal(nrow(icd_search("   ")), 0L)
  expect_lte(nrow(icd_search("fracture")), 50L)
  expect_equal(icd_dot(c("I26", "I2699", "T8144XA")), c("I26", "I26.99", "T81.44XA"))
})

test_that("search is quick enough to run as the resident types", {
  icd_search("warm up")
  t <- system.time(for (q in c("sepsis", "K74", "heart failure with")) icd_search(q))[["elapsed"]]
  expect_lt(t / 3, 0.2)
})

test_that("the picker offers the signed-off condition sets, not the comorbidity scores", {
  x <- lib_condition_sets()
  expect_true(all(c("pe_i26_v1", "sepsis_v1", "cirrhosis_v1", "aortic_stenosis_v1") %in% x$id))
  expect_false(any(c("elix_ahrq_v2025", "charlson_quan2005", "hfrs_gilbert2018", "tavr_cpt_v1", "insurance_benefit_plan_v1") %in% x$id))
})

custom_pe <- function() {
  s <- t1_study()
  s <- study_add_custom_codeset(s, "My PE list", data.frame(code = c("I26.0", "I2699"), match = c("prefix", "exact")))
  s$eligibility$index_codeset <- s$custom_codesets[[1]]$id
  s
}

test_that("a custom list is stored in the study, validates, survives a save, and runs", {
  s <- custom_pe()
  expect_equal(s$custom_codesets[[1]]$id, "custom_1")
  expect_true(study_validate(s, lib_load())$ok)
  f <- withr::local_tempfile(fileext = ".json")
  study_write(s, f)
  s2 <- study_read(f)
  expect_equal(study_custom_codesets(s2)$custom_1$code, c("I260", "I2699"))
  n <- count_units(pe_test_con(), s2, lib_load())
  expect_gt(n[["units"]], 0)
  expect_lte(n[["units"]], count_units(pe_test_con(), t1_study(), lib_load())[["units"]])
})

test_that("the methods name a custom list as made in the app and not reviewed", {
  txt <- out_methods(custom_pe(), lib_load())
  expect_match(txt, "My PE list")
  expect_match(txt, "custom code set made in the app", fixed = TRUE)
  expect_match(txt, "I26.0 (and its subcodes), I26.99", fixed = TRUE)
})

test_that("a broken custom list is refused with a plain message", {
  s <- t1_study()
  s$custom_codesets <- list(list(id = "custom_1", title = "Empty", codes = list()))
  s$eligibility$index_codeset <- "custom_1"
  v <- study_validate(s, lib_load())
  expect_false(v$ok)
  expect_match(paste(v$errors, collapse = " "), "has no codes")
  s$custom_codesets <- list(list(id = "custom_1", title = "Bad", codes = list(list(code = "pulmonary; drop", match = "prefix"))))
  v <- study_validate(s, lib_load())
  expect_false(v$ok)
  expect_match(paste(v$errors, collapse = " "), "isn't an ICD-10-CM code")
})

test_that("the picker builds a list from search results and makes it the index condition", {
  pe_test_server(mod_codepicker_server, args = list(state = shiny::reactiveValues(study = t1_study()), target = "index"), {
    session$setInputs(q = "I26")
    session$elapse(400)
    expect_true("I26" %in% hits()$code)
    session$setInputs(tick = c("I26", "I2699"), add = 1)
    expect_equal(picked()$match, c("prefix", "exact"))
    session$setInputs(save = 1, title = "")
    expect_match(msg(), "name")
    session$setInputs(title = "My PE", save = 2)
    expect_equal(state$study$eligibility$index_codeset, "custom_1")
    expect_equal(study_custom_codesets(state$study)$custom_1$code, c("I26", "I2699"))
  })
})

test_that("using a new custom list clears results from the old cohort (review finding 2)", {
  st <- shiny::reactiveValues(study = t1_study(), results = list(x = 1), notes = character(0))
  pe_test_server(mod_codepicker_server, args = list(state = st, target = "index"), {
    session$setInputs(q = "I26")
    session$elapse(400)
    session$setInputs(tick = "I26", add = 1)
    session$setInputs(title = "My PE", save = 1)
    expect_equal(state$study$eligibility$index_codeset, "custom_1")
    expect_null(state$results)
  })
})

test_that("one-letter words are ignored and every query stays under 200 ms (review finding 5)", {
  icd_search("warm up")
  expect_equal(nrow(icd_search("e")), 0L)
  expect_gt(nrow(icd_search("a pulmonary e embolism")), 0L)
  for (q in c("e", "a b c d e", "ab", "pulmonary embolism without acute cor pulmonale")) {
    expect_lt(system.time(icd_search(q))[["elapsed"]], 0.2, label = q)
  }
})

test_that("the code list is read when the app starts, not on the first keystroke (review finding 5)", {
  rm(list = ls(.icd_env), envir = .icd_env)
  pe_test_server(app_server(), {
    session$flushReact()
    expect_false(is.null(.icd_env$t))
  })
})
