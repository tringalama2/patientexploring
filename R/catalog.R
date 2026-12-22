# The drugs and classes in a download (plan M8 tasks 2 and 3), for the
# medication picker, and the rule that turns an order's name into a drug.

# The words that begin a product's form or route, in PEDB generic names such
# as "metformin 500 mg tablet". Everything from the first one on is dropped.
PE_DRUG_FORM_WORDS <- paste(c("TABLETS?", "TABS?", "CAPSULES?", "CAPS?", "ORAL", "INTRAVENOUS", "INTRAMUSCULAR", "SUBCUTANEOUS",
  "INJECTION", "INJECTABLE", "INFUSION", "SOLUTION", "SUSPENSION", "SYRUP", "ELIXIR", "CREAM", "OINTMENT", "LOTION", "GEL",
  "PATCH", "TRANSDERMAL", "SUPPOSITORY", "RECTAL", "INHALER", "INHALATION", "NEBULIZATION", "AEROSOL", "NASAL", "OPHTHALMIC", "EYE",
  "OTIC", "EAR", "TOPICAL", "VAGINAL", "SUBLINGUAL", "BUCCAL", "CHEWABLE", "POWDER", "PIGGYBACK", "SYRINGE", "VIAL", "IV",
  "EXTENDED RELEASE", "DELAYED RELEASE"), collapse = "|")

#' SQL for an order's drug: its name without strength, form and route
#'
#' The generic name, or the order name when that is blank (IV and compounded
#' orders). "metformin 500 mg tablet" becomes METFORMIN. A combination keeps
#' every ingredient ("hydrocodone 5 mg-acetaminophen 325 mg tablet" becomes
#' HYDROCODONE-ACETAMINOPHEN), and a name that starts with a number keeps it.
#' @param m the alias of `std_medication_orders`
#' @keywords internal
.drug_expr <- function(m = "m") {
  unit <- "(%|(MG|MCG|G|GM|GRAMS?|KG|ML|L|MEQ|MMOL|UNITS?|IU|HR|HOURS?|ACTUATION|DOSE)\\b)"
  num <- "[\\s/-]+[0-9][0-9.,]*(-[0-9.,]+)*\\s*-?\\s*(MILLION\\s+)?"
  steps <- c(
    "\\([^()]*[0-9][^()]*\\)", "\\((PF|PRESERVATIVE.FREE)\\)", # "(65 MG IRON)", "(U-100)"
    paste0(num, unit, "(\\s+[A-Z]+)?\\s*/\\s*[0-9.,]*\\s*", unit), # "50 MG IRON/ML"
    paste0(num, unit), # "500 MG"
    "\\s+IN\\s+(DEXTROSE|SODIUM CHLORIDE|NS|D5W|STERILE WATER|WATER|ISO-?OSM)\\b.*$",
    paste0("[^A-Z0-9](", PE_DRUG_FORM_WORDS, ")\\b.*$")
  )
  x <- sprintf("upper(trim(coalesce(nullif(trim(%1$s.medication_generic_name), ''), %1$s.medication_name)))", m)
  for (re in steps) x <- paste0("regexp_replace(", x, ", '", re, "', '', 'g')")
  paste0("trim(regexp_replace(", x, ", '\\s+', ' ', 'g'), ' ,-/')")
}

#' The medications in the loaded database, for the picker
#'
#' One row per class path and drug with the number of patients. A drug
#' ordered for fewer than 11 patients is not listed by name: those fold into
#' one "rare drugs" row per class, and the investigator can still type a name.
#' @param con a connection from [pe_build_db()]
#' @return a tibble: `therapeutic_class`, `pharm_class`, `pharm_subclass`,
#'   `drug` (NA for the rare-drugs row), `patients`, and `n_therapeutic_class`,
#'   `n_pharm_class`, `n_pharm_subclass`, `n_drug`: the patients of the whole
#'   class or drug, wherever else it is filed
#' @keywords internal
med_catalog <- function(con) {
  if (!DBI::dbExistsTable(con, "std_medication_orders")) return(.empty_catalog())
  cls <- function(col) sprintf("coalesce(nullif(upper(trim(m.%s)), ''), '%s')", col, PE_NO_CLASS)
  r <- DBI::dbGetQuery(con, sprintf(paste0(
    "with o as (\n  select m.patient_id, %2$s as therapeutic_class, %3$s as pharm_class, %4$s as pharm_subclass, %5$s as drug\n",
    "  from std_medication_orders m\n",
    "  where coalesce(nullif(trim(m.medication_generic_name), ''), m.medication_name) is not null\n),\n",
    "n as (select drug, count(distinct patient_id) as pts from o group by 1),\n",
    "t as (select therapeutic_class, count(distinct patient_id)::double as n_therapeutic_class from o group by 1),\n",
    "p as (select pharm_class, count(distinct patient_id)::double as n_pharm_class from o group by 1),\n",
    "s as (select pharm_subclass, count(distinct patient_id)::double as n_pharm_subclass from o group by 1)\n",
    "select therapeutic_class, pharm_class, pharm_subclass, case when n.pts >= %1$d then o.drug end as drug,\n",
    "       count(distinct o.patient_id)::double as patients, n_therapeutic_class, n_pharm_class, n_pharm_subclass,\n",
    "       case when n.pts >= %1$d then n.pts::double end as n_drug\n",
    "from o join n using (drug) join t using (therapeutic_class) join p using (pharm_class) join s using (pharm_subclass)\n",
    "group by all order by all"),
    PE_SMALL_CELL_MAX + 1L, cls("medication_therapeutic_class"), cls("medication_pharmaceutical_class"), cls("medication_pharmaceutical_subclass"),
    .drug_expr("m")))
  tibble::as_tibble(r)
}
.empty_catalog <- function() {
  tibble::tibble(therapeutic_class = character(0), pharm_class = character(0), pharm_subclass = character(0),
    drug = character(0), patients = numeric(0), n_therapeutic_class = numeric(0), n_pharm_class = numeric(0),
    n_pharm_subclass = numeric(0), n_drug = numeric(0))
}

#' Routes in the loaded database, most common first
#' @keywords internal
med_routes <- function(con) {
  if (!DBI::dbExistsTable(con, "std_medication_orders")) return(character(0))
  DBI::dbGetQuery(con, sprintf(paste(
    "select coalesce(nullif(upper(trim(medication_route)), ''), '%s') as route from std_medication_orders",
    "group by 1 order by count(distinct patient_id) desc, 1"), PE_NO_ROUTE))$route
}

# How a class or drug reads in the picker, with its patients.
.med_label <- function(cat, field, value) {
  x <- cat[cat[[field]] %in% value, ]
  n <- x[[paste0("n_", field)]][1]
  pts <- sprintf("%s patients", if (n <= PE_SMALL_CELL_MAX) sprintf("<%d", PE_SMALL_CELL_MAX + 1L) else trimws(format(n, big.mark = ",")))
  if (field == "drug") return(sprintf("Drug: %s, %s", tolower(value), pts))
  k <- length(unique(stats::na.omit(x$drug)))
  sprintf("%s: %s (%d listed drug%s), %s", c(therapeutic_class = "Therapeutic class", pharm_class = "Class", pharm_subclass = "Subclass")[[field]],
    tolower(value), k, if (k == 1L) "" else "s", pts)
}
.med_rows <- function(cat, field, value) {
  data.frame(field = rep(field, length(value)), value = value, label = vapply(value, function(v) .med_label(cat, field, v), "", USE.NAMES = FALSE))
}

#' Search the medication catalog
#' @param cat from [med_catalog()]
#' @param q words the class or drug must contain
#' @param max the most rows to return
#' @return a data.frame: `field`, `value`, `label`; classes first
#' @keywords internal
med_search <- function(cat, q, max = 60L) {
  words <- strsplit(toupper(trimws(q %||% "")), "\\s+")[[1]]
  words <- words[nzchar(words)]
  out <- .med_rows(cat, "drug", character(0))
  if (!length(words) || !nrow(cat)) return(out)
  more <- 0L
  for (f in c("therapeutic_class", "pharm_class", "pharm_subclass", "drug")) {
    v <- sort(unique(cat[[f]][!is.na(cat[[f]])]))
    v <- v[Reduce(`&`, lapply(words, function(w) grepl(w, v, fixed = TRUE)), rep(TRUE, length(v)))]
    more <- more + base::max(0L, length(v) - (max - nrow(out)))
    out <- rbind(out, .med_rows(cat, f, utils::head(v, max - nrow(out))))
  }
  attr(out, "more") <- more # classes and drugs left off the list
  out
}

# One therapeutic class opened up: its classes, each with its drugs. The
# attribute `rare` says that some of its drugs are too rare to name.
med_browse <- function(cat, class) {
  x <- cat[cat$therapeutic_class == class, ]
  out <- .med_rows(cat, "therapeutic_class", class)
  for (cl in sort(unique(x$pharm_class))) {
    out <- rbind(out, .med_rows(cat, "pharm_class", cl), .med_rows(cat, "drug", sort(unique(stats::na.omit(x$drug[x$pharm_class == cl])))))
  }
  out <- out[!duplicated(out[c("field", "value")]), ]
  attr(out, "rare") <- anyNA(x$drug)
  out
}

#' What a custom medication set matches in the loaded database
#' @param con a connection from [pe_build_db()]
#' @param rows a data.frame of set rows (`field`, `value`, `match`, `include`)
#' @return a list: `drugs` (tibble: drug, patients; drugs under 11 patients
#'   folded into one row with `drug` NA), `patients`, and `near`: drugs that
#'   start with the name of one the set includes but aren't matched, so a
#'   form listed under a longer name isn't missed unseen
#' @keywords internal
med_preview <- function(con, rows) {
  tab <- "codeset_pe_preview"
  duckdb::duckdb_register(con, tab, .normalize_codeset(rows))
  on.exit(duckdb::duckdb_unregister(con, tab))
  o <- sprintf("select m.patient_id, %s as drug from std_medication_orders m where %s", .drug_expr("m"), .med_match_custom(tab))
  d <- DBI::dbGetQuery(con, sprintf(paste0("with o as (%s), n as (select drug, count(distinct patient_id) as pts from o group by 1)\n",
    "select case when n.pts >= %d then drug end as drug, count(distinct patient_id)::double as patients\n",
    "from o join n using (drug) group by 1 order by 2 desc, 1"), o, PE_SMALL_CELL_MAX + 1L))
  n <- DBI::dbGetQuery(con, sprintf("select count(distinct patient_id)::double as n from (%s) o", o))$n
  near <- DBI::dbGetQuery(con, sprintf(paste0(
    "with o as (select m.patient_id, %s as drug from std_medication_orders m),\n",
    "n as (select drug, count(distinct patient_id) as pts from o group by 1 having pts >= %d)\n",
    "select n.drug from n where exists (select 1 from %s c where c.field = 'drug' and c.include and starts_with(n.drug, c.value))\n",
    "  and not exists (select 1 from %s c where c.field = 'drug' and c.value = n.drug) order by 1"),
    .drug_expr("m"), PE_SMALL_CELL_MAX + 1L, tab, tab))$drug
  list(drugs = tibble::as_tibble(d), patients = n, near = setdiff(near, d$drug))
}
