# Check 24 (plan M6): can this export support NIS-style studies? Run on
# Steve's machine only, on a REAL Fresno export.
#
# Prints AGGREGATES ONLY: counts, shares and category labels. No IDs, dates or
# free text. Counts of 1 to 10 show as "<11", and rare or long labels are
# folded into one row (.fc_labels).
#
# Usage (from the repo root):
#   R_ENVIRON_USER=/dev/null PE_REAL_DATA=~/Downloads/<export> Rscript tools/validate/nis_checks.R
#
# Questions answered:
#   24a  the admission type and source labels (the elective filter maps them;
#        `read_as` shows how the app reads each type today)
#   24b  hypertrophic cardiomyopathy admissions, patients and in-hospital
#        deaths, under both diagnosis rules (Ismail 2024)
#   24c  principal hypothyroidism admissions, how many are myxedema coma
#        (E03.5), deaths in each group, and how many have no principal
#        diagnosis flag (Chen 2024)

#' Run check 24
#' @param con connection from pe_build_db()
#' @return a named list of tibbles, aggregates only
nis_checks <- function(con) {
  out <- list()
  DBI::dbExecute(con, sprintf("create or replace temp table nc_adm as
    select a.*, e.encounter_admission_type as atype, e.encounter_admission_source as asource
    from d_admissions a join std_encounters e using (encounter_id)
    where not a.is_observation and a.t0 between date '%s' and date '%s'",
    format(PE_ENROLL_START), format(PE_DATA_END)))
  on.exit(try(DBI::dbExecute(con, "drop table if exists nc_adm"), silent = TRUE), add = TRUE)

  total <- .fc_q(con, "select count(*)::double as n from nc_adm")$n
  labels <- function(col) {
    raw <- .fc_q(con, sprintf("select nullif(trim(%s), '') as label, count(*)::double as n from nc_adm group by 1", col))
    x <- .fc_labels(raw)
    x$share <- .fc_share(raw$n[match(x$label, ifelse(is.na(raw$label), "(empty)", raw$label))], total)
    x$share[is.na(x$share)] <- ""
    x
  }
  ty <- labels("atype")
  map <- lib_codeset(PE_ADMISSION_TYPE_SET)
  ty$read_as <- map$group[match(toupper(ty$label), toupper(map$label))]
  ty$read_as[is.na(ty$read_as)] <- "not known (kept)"
  out$nis_admission_type <- ty
  out$nis_admission_source <- labels("asource")

  count <- function(where) {
    r <- .fc_q(con, sprintf("select count(*)::double as adm, count(distinct patient_id)::double as pts,
      (count(*) filter (where inhospital_death))::double as deaths from nc_adm a where %s", where))
    list(.fc_small(r$adm), .fc_small(r$pts), .fc_small(r$deaths))
  }
  rows <- function(q) {
    r <- lapply(q, count)
    r <- unname(r)
    tibble::tibble(group = names(q), admissions = vapply(r, `[[`, "", 1), patients = vapply(r, `[[`, "", 2),
      in_hospital_deaths = vapply(r, `[[`, "", 3))
  }
  poa <- function(m) sprintf("exists (select 1 from d_admission_dx x where x.encounter_id = a.encounter_id and x.poa_not_no and %s)", m)
  hcm <- "(starts_with(%1$s, 'I421') or starts_with(%1$s, 'I422'))"
  thy <- "(regexp_matches(%1$s, '^E03[0-35689]') or starts_with(%1$s, 'E890'))"
  hf <- "x.encounter_id in (select x2.encounter_id from d_admission_dx x2 where x2.poa_not_no and (starts_with(x2.icd10_norm, 'I50') or x2.icd10_norm in ('I0981', 'I110', 'I130', 'I132')))"
  out$nis_hcm <- rows(c(
    `HCM (I42.1, I42.2) present on admission` = poa(sprintf(hcm, "x.icd10_norm")),
    `  of these, heart failure present on admission` = poa(paste(sprintf(hcm, "x.icd10_norm"), "and", hf)),
    `HCM as the principal diagnosis` = sprintf(hcm, "coalesce(a.principal_dx, '')")))
  p <- sprintf(thy, "coalesce(a.principal_dx, '')")
  out$nis_hypothyroid <- rows(c(
    `Hypothyroidism as the principal diagnosis` = p,
    `  of these, myxedema coma (E03.5)` = "starts_with(coalesce(a.principal_dx, ''), 'E035')",
    `  of these, any other hypothyroidism` = paste(p, "and not starts_with(a.principal_dx, 'E035')"),
    `Myxedema coma present on admission, any position` = poa("starts_with(x.icd10_norm, 'E035')"),
    `Hypothyroidism coded, admission has no principal flag` = paste(poa(sprintf(thy, "x.icd10_norm")), "and a.principal_dx is null")))
  out
}

if (sys.nframe() == 0L) {
  real <- Sys.getenv("PE_REAL_DATA")
  if (!nzchar(real)) {
    cat("Set PE_REAL_DATA to your export folder first (see the top of this file).\n")
    quit(status = 1L, save = "no")
  }
  real <- path.expand(real)
  if (startsWith(normalizePath(real, winslash = "/"), normalizePath(".", winslash = "/"))) {
    cat("PE_REAL_DATA points inside this repository. Move the data outside the repo first.\n")
    quit(status = 1L, save = "no")
  }
  suppressMessages(pkgload::load_all(".", quiet = TRUE, helpers = FALSE))
  source("tools/validate/fresno_checks.R", local = (fc <- new.env()))
  list2env(mget(c(".fc_small", ".fc_share", ".fc_q", ".fc_labels", "fc_export_files"), envir = fc), environment())
  cat("Loading (first time can take several minutes)...\n")
  con <- pe_build_db(real)
  res <- c(list(export_files = fc_export_files(con)), nis_checks(con))
  old <- options(width = 200)
  for (nm in names(res)) {
    cat("\n## ", nm, "\n", sep = "")
    print(as.data.frame(res[[nm]]), row.names = FALSE)
  }
  options(old)
  pe_close(pe_paths(real)$db)
}
