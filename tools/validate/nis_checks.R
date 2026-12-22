# Check 24 (plan M6): can this export support NIS-style studies? Run on
# Steve's machine only, on a REAL Fresno export.
#
# Prints AGGREGATES ONLY: counts, shares and category labels. No IDs, dates or
# free text. Counts of 1 to 10 show as "<11", and rare or long labels are
# folded into one row (.fc_labels). "hidden" marks a larger count that would
# give a small one away by subtraction.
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

# Counts as shown. A count of 1 to 10 is "<11". A count is "hidden" when it
# would give one away by subtraction: from a larger row it sits inside
# (`within`: for each row, the rows that contain it), or as the survivors
# behind a death count.
.nc_counts <- function(n, within) {
  small <- function(x) x >= 1 & x <= 10
  alive <- n$adm - n$deaths
  cell <- function(x, extra = NULL) {
    out <- .fc_small(x)
    for (i in seq_along(x)) {
      rest <- unlist(lapply(c(list(x), extra), function(v) v[within[[i]]] - v[i]))
      if (out[i] != "<11" && any(small(rest))) out[i] <- "hidden"
    }
    out
  }
  deaths <- cell(n$deaths, list(alive))
  deaths[deaths != "<11" & small(alive)] <- "hidden"
  tibble::tibble(admissions = cell(n$adm), patients = cell(n$pts), in_hospital_deaths = deaths)
}

# Labels with counts and shares of a known total. When the only small row
# could be worked out from the total, the next smallest is hidden too.
.nc_labels <- function(raw, total) {
  x <- .fc_labels(raw)
  n <- raw$n[match(x$label, ifelse(is.na(raw$label), "(empty)", raw$label))]
  x$share <- ifelse(is.na(n), "", .fc_share(n, rep(total, length(n))))
  if (any(x$admissions == "<11")) {
    x$share[x$admissions == "<11"] <- "hidden"
    i <- which.min(ifelse(x$admissions == "<11", NA, n))
    x$admissions[i] <- x$share[i] <- "hidden"
  }
  x
}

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
  labels <- function(col) .nc_labels(.fc_q(con, sprintf(
    "select nullif(trim(%s), '') as label, count(*)::double as n from nc_adm group by 1", col)), total)
  ty <- labels("atype")
  map <- lib_codeset(PE_ADMISSION_TYPE_SET)
  ty$read_as <- map$group[match(toupper(ty$label), toupper(map$label))]
  ty$read_as[is.na(ty$read_as)] <- "not known (kept)"
  out$nis_admission_type <- ty
  out$nis_admission_source <- labels("asource")

  count <- function(where) {
    r <- .fc_q(con, sprintf("select count(*)::double as adm, count(distinct patient_id)::double as pts,
      (count(*) filter (where inhospital_death))::double as deaths from nc_adm a where %s", where))
    r
  }
  rows <- function(q, within) {
    tibble::tibble(group = names(q)) |>
      cbind(.nc_counts(do.call(rbind, lapply(unname(q), count)), within)) |>
      tibble::as_tibble()
  }
  poa <- function(m) sprintf("exists (select 1 from d_admission_dx x where x.encounter_id = a.encounter_id and x.poa_not_no and %s)", m)
  hcm <- "(starts_with(%1$s, 'I421') or starts_with(%1$s, 'I422'))"
  thy <- "(regexp_matches(%1$s, '^E03[0-35689]') or starts_with(%1$s, 'E890'))"
  hf <- "x.encounter_id in (select x2.encounter_id from d_admission_dx x2 where x2.poa_not_no and (starts_with(x2.icd10_norm, 'I50') or x2.icd10_norm in ('I0981', 'I110', 'I130', 'I132')))"
  out$nis_hcm <- rows(c(
    `HCM (I42.1, I42.2) present on admission` = poa(sprintf(hcm, "x.icd10_norm")),
    `  of these, heart failure present on admission` = poa(paste(sprintf(hcm, "x.icd10_norm"), "and", hf)),
    `HCM as the principal diagnosis` = sprintf(hcm, "coalesce(a.principal_dx, '')")),
    within = list(NULL, 1, 1))
  p <- sprintf(thy, "coalesce(a.principal_dx, '')")
  out$nis_hypothyroid <- rows(c(
    `Hypothyroidism as the principal diagnosis` = p,
    `  of these, myxedema coma (E03.5)` = "starts_with(coalesce(a.principal_dx, ''), 'E035')",
    `Myxedema coma present on admission, any position` = poa("starts_with(x.icd10_norm, 'E035')"),
    `Hypothyroidism coded, admission has no principal flag` = paste(poa(sprintf(thy, "x.icd10_norm")), "and a.principal_dx is null")),
    within = list(NULL, c(1, 3), NULL, NULL))
  out
}

# Needs fresno_checks.R's helpers.
nis_print <- function(con) {
  res <- c(list(export_files = fc_export_files(con)), nis_checks(con))
  old <- options(width = 200)
  on.exit(options(old))
  for (nm in names(res)) {
    cat("\n## ", nm, "\n", sep = "")
    print(as.data.frame(res[[nm]]), row.names = FALSE)
  }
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
  nis_print(con)
  pe_close(pe_paths(real)$db)
}
