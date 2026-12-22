# The medication catalog (plan M8 task 2).

cat_con <- function(orders, env = parent.frame()) {
  con <- mem_con(env)
  DBI::dbWriteTable(con, "std_medication_orders", orders)
  con
}
.o <- function(patient_id, generic, name = NA_character_, class = "BIGUANIDES") data.frame(patient_id = patient_id,
  medication_generic_name = generic, medication_name = name, medication_therapeutic_class = "ANTIHYPERGLYCEMICS",
  medication_pharmaceutical_class = class, medication_pharmaceutical_subclass = NA_character_, medication_route = "Oral",
  medication_order_start_date = as.Date("2022-01-01"), medication_order_discontinued_date = as.Date(NA))

test_that("a drug is the order's name without strength, form and route", {
  x <- c(
    "metformin 500 mg tablet" = "METFORMIN",
    "Metformin 1,000 MG Tablet" = "METFORMIN",
    "hydrocodone 5 mg-acetaminophen 325 mg tablet" = "HYDROCODONE-ACETAMINOPHEN",
    "piperacillin-tazobactam 4.5 gram/100 mL in dextrose (iso-osm) intravenous piggyback" = "PIPERACILLIN-TAZOBACTAM",
    "ferric carboxymaltose 50 mg iron/mL intravenous solution" = "FERRIC CARBOXYMALTOSE",
    "5-fluorouracil 50 mg/mL intravenous solution" = "5-FLUOROURACIL",
    "furosemide" = "FUROSEMIDE",
    # strengths written other ways (M8 final review)
    "oxycodone-acetaminophen 5 mg-325 mg tablet" = "OXYCODONE-ACETAMINOPHEN",
    "ferrous sulfate 325 mg (65 mg iron) tablet" = "FERROUS SULFATE",
    "insulin glargine (U-100) 100 unit/mL (3 mL) subcutaneous pen" = "INSULIN GLARGINE",
    "ipratropium-albuterol 0.5 mg-3 mg (2.5 mg base)/3 mL nebulization solution" = "IPRATROPIUM-ALBUTEROL",
    "sulfamethoxazole-trimethoprim 800-160 mg tablet" = "SULFAMETHOXAZOLE-TRIMETHOPRIM",
    "heparin (porcine) (PF) 5,000 unit/0.5 mL injection" = "HEPARIN (PORCINE)",
    "sodium chloride 0.9 % intravenous solution" = "SODIUM CHLORIDE",
    "fentanyl 25 mcg/hr transdermal patch" = "FENTANYL",
    "cyanocobalamin (vitamin B-12) 1,000 mcg tablet" = "CYANOCOBALAMIN",
    "insulin nph-regular 70-30 100 unit/mL" = "INSULIN NPH-REGULAR 70-30")
  con <- cat_con(.o("p", names(x)))
  got <- DBI::dbGetQuery(con, paste("select medication_generic_name as g,", .drug_expr("m"), "as d from std_medication_orders m"))
  expect_equal(stats::setNames(got$d, got$g)[names(x)], x)
})

test_that("a blank generic name falls back to the order name", {
  con <- cat_con(.o("p", "", "HEPARIN 25,000 UNITS IN DEXTROSE 5 % IV SOLN"))
  expect_equal(DBI::dbGetQuery(con, paste("select", .drug_expr("m"), "as d from std_medication_orders m"))$d, "HEPARIN")
})

test_that("the catalog counts patients, folds rare drugs, and names a missing class", {
  con <- cat_con(rbind(.o(paste0("p", 1:12), "metformin 500 mg tablet"), .o(paste0("p", 1:3), "phenformin 25 mg tablet"),
    .o(paste0("p", 1:2), "buformin 50 mg tablet"), .o(paste0("p", 1:11), "mystery 1 mg tablet", class = NA)))
  k <- med_catalog(con)
  expect_equal(k$drug[k$pharm_class == "BIGUANIDES"], c("METFORMIN", NA))
  expect_equal(k$patients[k$drug %in% "METFORMIN"], 12)
  expect_equal(k$patients[is.na(k$drug)], 3) # patients on either rare drug, once each
  expect_true(PE_NO_CLASS %in% k$pharm_class)
  h <- med_search(k, "bigu")
  expect_equal(h$field, "pharm_class")
  expect_match(h$label, "1 listed drug")
  expect_equal(med_search(k, "metf")$value, "METFORMIN")
  expect_equal(nrow(med_search(k, "phenformin")), 0L) # rare names are never listed
  expect_equal(med_routes(con), "ORAL")
})

test_that("a preview lists the drugs a set matches and folds rare ones", {
  con <- cat_con(rbind(.o(paste0("p", 1:12), "metformin 500 mg tablet"), .o(paste0("p", 11:13), "phenformin 25 mg tablet")))
  p <- med_preview(con, data.frame(field = "pharm_class", value = "BIGUANIDES", match = "exact", include = TRUE))
  expect_equal(p$patients, 13)
  expect_equal(p$drugs$drug, c("METFORMIN", NA))
})

test_that("a download with no medication table gives an empty catalog", {
  con <- mem_con()
  expect_equal(nrow(med_catalog(con)), 0L)
  expect_length(med_routes(con), 0L)
})

test_that("the preview names similar drugs the set doesn't match", {
  con <- cat_con(rbind(.o(paste0("p", 1:12), "metoprolol tartrate 25 mg tablet"), .o(paste0("p", 1:12), "metoprolol tartrate xr 25 mg tablet")))
  p <- med_preview(con, data.frame(field = "drug", value = "METOPROLOL TARTRATE", match = "exact", include = TRUE))
  expect_equal(p$near, "METOPROLOL TARTRATE XR")
})

test_that("classes and drugs in the picker carry patient counts, small ones hidden, and rare drugs get one line", {
  con <- cat_con(rbind(.o(paste0("p", 1:12), "metformin 500 mg tablet"), .o(paste0("p", 1:3), "phenformin 25 mg tablet"),
    .o(paste0("p", 1:4), "oddity 1 mg tablet", class = "ODD CLASS"), .o(paste0("p", 9:1500), "glipizide 5 mg tablet", class = "SULFONYLUREAS")))
  k <- med_catalog(con)
  h <- med_search(k, "bigu")
  expect_match(h$label, "1 listed drug", fixed = TRUE)
  expect_match(h$label, "12 patients$")
  expect_match(med_search(k, "antihyper")$label, "1,500 patients$") # each patient once, however many classes
  expect_match(med_search(k, "glip")$label, "1,492 patients$")
  expect_match(med_search(k, "odd class")$label, "<11 patients$")
  b <- med_browse(k, "ANTIHYPERGLYCEMICS")
  expect_equal(b$value[1:3], c("ANTIHYPERGLYCEMICS", "BIGUANIDES", "METFORMIN"))
  expect_match(b$label[3], "Drug: metformin, 12 patients", fixed = TRUE)
  expect_true(attr(b, "rare"))
  expect_no_match(paste(b$label, collapse = " "), "phenformin|oddity")
})
