# Medication order fixtures (plan M8).

# One medication order; `...` overrides any column.
rx <- function(pid, start, drug = "metformin 500 mg tablet", mode = "Outpatient", enc = "CLINIC", ...) {
  o <- list(patient_id = pid, medication_orders_encounter_id = enc, medication_orders_encounter_is_inpatient = mode == "Inpatient",
    medication_order_mode = mode, medication_generic_name = drug, medication_name = NA, medication_route = "Oral",
    medication_therapeutic_class = "ANTIHYPERGLYCEMICS", medication_pharmaceutical_class = "BIGUANIDES",
    medication_pharmaceutical_subclass = NA, medication_order_start_date = start, medication_order_end_date = NA,
    medication_order_discontinued_date = NA)
  as.data.frame(utils::modifyList(o, list(...), keep.null = TRUE), stringsAsFactors = FALSE)
}
put_orders <- function(con, orders) {
  for (d in grep("_date$", names(orders), value = TRUE)) orders[[d]] <- as.Date(orders[[d]])
  for (d in setdiff(names(orders), c(grep("_date$", names(orders), value = TRUE), "medication_orders_encounter_is_inpatient"))) {
    orders[[d]] <- as.character(orders[[d]])
  }
  DBI::dbWriteTable(con, "std_medication_orders", orders, overwrite = TRUE)
}
# History that makes the download "cover" the look-back: old clinic orders of
# an unrelated drug for every patient.
hx <- function(pids) do.call(rbind, lapply(pids, function(p) rx(p, "2019-01-01", "lisinopril 10 mg tablet",
  medication_pharmaceutical_class = "ACE INHIBITORS", medication_therapeutic_class = "ANTIHYPERTENSIVES",
  medication_order_end_date = "2019-02-01")))
# A heart failure admission of six days (T10, T11).
hf_stay <- function(id, pid, date) list(enc = adm(id, pid = pid, date = as.character(date), encounterdischargedate = date + 6),
  dx = rbind(dxrow("I50.9", "Hospital Problem", TRUE, start = date, enc = id, pid = pid), dxrow("I50.9", start = date, poa = "Y", enc = id, pid = pid)))
