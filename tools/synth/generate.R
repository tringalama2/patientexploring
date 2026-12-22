# Synthetic PEDB generator (spike plan Task 2).
#
# Writes a folder of PEDB-shaped CSVs (every v1 table and column, lower-case
# headers, ISO dates, a data_source column) plus manifest.json with the counts
# the tests check against. No real data is read or needed.
#
# All the work happens inside DuckDB: each table is a SQL SELECT over range()
# (tools/synth/sql/<table>.sql), and each file is one COPY ... TO. That's why the
# ~4 GB "full" size takes minutes, not hours.
#
# CLI:
#   Rscript tools/synth/generate.R --size tiny|medium|full --out DIR [--seed N]
# sizes: tiny = 2,000 patients, medium = 50,000, full = 714,000.

synth_sizes <- c(tiny = 2000L, medium = 50000L, full = 714000L)

# Rows per patient (per encounter for diagnoses) and the planted PE rate.
# "full" is tuned so 714,000 patients come to about 4 GB of CSV (spike plan
# Task 2, step 5). "light" keeps the committed tiny set under 5 MB: fewer rows
# per patient, and PE planted 10x more often so a 2,000-patient set still has
# a cohort to test against. Medium and full use "full".
synth_profiles <- list(
  full = list(k_enc = 5L, k_dx = 3L, k_lab = 8L, k_med = 4L, k_proc = 2L, k_cov = 2L, k_vit = 2L, pe_rate = 0.015,
    sepsis_rate = 0.05, as_rate = 0.01, cap_rate = 0.02, hf_rate = 0,
    thy_rate = 0, hcm_rate = 0),
  light = list(k_enc = 2L, k_dx = 3L, k_lab = 2L, k_med = 2L, k_proc = 1L, k_cov = 1L, k_vit = 1L, pe_rate = 0.15,
    sepsis_rate = 0.15, as_rate = 0.10, cap_rate = 0.10, hf_rate = 0,
    thy_rate = 0, hcm_rate = 0)
)

# Find the repo root: $PE_REPO_ROOT, else the script's own location (Rscript),
# else the nearest folder above the working directory whose DESCRIPTION is
# this package's (tests run from tests/testthat).
.synth_is_root <- function(d) {
  desc <- file.path(d, "DESCRIPTION")
  file.exists(desc) && identical(unname(read.dcf(desc, "Package")[1, 1]), "patientexploring")
}
.synth_find_root <- function() {
  env <- Sys.getenv("PE_REPO_ROOT")
  if (nzchar(env)) {
    return(normalizePath(env, winslash = "/"))
  }
  # Rscript tools/synth/generate.R: the script's own location. (Only trusted
  # if it really is this repo: Rscript runs any file, e.g. CI's temp scripts.)
  args <- commandArgs(trailingOnly = FALSE)
  f <- sub("^--file=", "", args[grepl("^--file=", args)])
  if (length(f)) {
    d <- normalizePath(file.path(dirname(f[1]), "..", ".."), winslash = "/", mustWork = FALSE)
    if (.synth_is_root(d)) {
      return(d)
    }
  }
  d <- normalizePath(getwd(), winslash = "/")
  repeat {
    if (.synth_is_root(d)) {
      return(d)
    }
    parent <- dirname(d)
    if (parent == d) stop("can't find the patientexploring repo root; set PE_REPO_ROOT")
    d <- parent
  }
}
.synth_root <- .synth_find_root()
.synth_home <- file.path(.synth_root, "tools", "synth")

.synth_fill <- function(sql, vals) {
  for (nm in names(vals)) {
    sql <- gsub(paste0("{{", nm, "}}"), as.character(vals[[nm]]), sql, fixed = TRUE)
  }
  if (grepl("{{", sql, fixed = TRUE)) stop("unfilled placeholder in synthetic SQL")
  sql
}

.synth_read_sql <- function(name) {
  paste(readLines(file.path(.synth_home, "sql", paste0(name, ".sql")), warn = FALSE),
    collapse = "\n"
  )
}

.synth_const <- function() {
  env <- new.env()
  sys.source(file.path(.synth_root, "R", "const.R"), envir = env)
  env
}

#' Generate a synthetic PEDB export
#'
#' @param out_dir folder to write into (created if needed)
#' @param n_patients number of patients
#' @param seed integer seed; the same seed gives byte-identical files
#' @param sf_fraction share of patients written as SF ("UCSF_PEDB") rows
#' @param split_rows if not NULL, tables other than lab and diagnoses with more
#'   rows than this are split into `<table>_partNN.csv` files
#' @param profile `"full"` or `"light"` rows-per-patient profile (see synth_profiles)
#' @param overrides named list replacing profile rates (e.g. `sepsis_rate`)
#' @return the manifest (also written to `out_dir/manifest.json`)
synth_generate <- function(out_dir, n_patients, seed = 42L, sf_fraction = 0.05,
                           split_rows = NULL, profile = c("full", "light"), overrides = list()) {
  profile <- match.arg(profile)
  prof <- utils::modifyList(synth_profiles[[profile]], overrides)
  stopifnot(n_patients >= 10, sf_fraction >= 0, sf_fraction < 1)
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  out_dir <- normalizePath(out_dir, winslash = "/")
  k <- .synth_const()

  con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  vals <- c(list(
    seed = as.integer(seed), sf_fraction = sf_fraction,
    fresno_source = k$PE_FRESNO_SOURCE, n_patients = as.integer(n_patients)
  ), prof)
  macros <- strsplit(.synth_fill(.synth_read_sql("_macros"), vals), ";\\s*\n")[[1]]
  for (m in macros) {
    m <- trimws(gsub("--[^\n]*", "", m))
    if (nzchar(m)) DBI::dbExecute(con, m)
  }

  dict <- utils::read.csv(file.path(.synth_root, "inst", "dictionary", "pedb_v1_columns.csv"),
    stringsAsFactors = FALSE
  )
  tables <- unique(dict$table)

  # One view per table: the table's SQL, plus every dictionary column it
  # doesn't fill as an empty (NULL) column, in dictionary order.
  for (t in tables) {
    body <- .synth_fill(.synth_read_sql(t), vals)
    DBI::dbExecute(con, sprintf("CREATE OR REPLACE TEMP VIEW s_%s AS %s", t, body))
    have <- DBI::dbListFields(con, paste0("s_", t))
    cols <- dict$column[dict$table == t]
    extra <- setdiff(have, c("rid", cols))
    if (length(extra)) stop("synthetic SQL for ", t, " has non-dictionary columns: ", toString(extra))
    sel <- vapply(cols, function(cl) {
      if (cl %in% have) sprintf('"%s"', cl) else sprintf('NULL::VARCHAR AS "%s"', cl)
    }, "")
    DBI::dbExecute(con, sprintf(
      "CREATE OR REPLACE TEMP VIEW v_%s AS SELECT rid, %s FROM s_%s",
      t, paste(sel, collapse = ", "), t
    ))
  }

  q1 <- function(sql) DBI::dbGetQuery(con, sql)[[1]]
  rows <- list()
  sf_rows <- list()
  for (t in tables) {
    rows[[t]] <- q1(sprintf("SELECT count(*) FROM v_%s", t))
    sf_rows[[t]] <- q1(sprintf("SELECT count(*) FROM v_%s WHERE data_source = 'UCSF_PEDB'", t))
  }

  copy_file <- function(t, file, lo, hi, reverse = FALSE) {
    cols <- dict$column[dict$table == t]
    if (reverse) cols <- rev(cols)
    sql <- sprintf(
      "COPY (SELECT %s FROM v_%s WHERE rid >= %.0f AND rid < %.0f) TO '%s' (HEADER, DELIMITER ',')",
      paste0('"', cols, '"', collapse = ", "), t, lo, hi, file.path(out_dir, file)
    )
    DBI::dbExecute(con, sql)
    file
  }

  files <- character(0)
  for (t in tables) {
    n <- rows[[t]]
    if (t == "lab") {
      cuts <- floor(n * (0:3) / 3)
      for (i in 1:3) {
        files <- c(files, copy_file(t, sprintf("subset%02dlabs.csv", i), cuts[i], cuts[i + 1],
          reverse = (i == 3)
        ))
      }
    } else if (t == "diagnoses") {
      cuts <- floor(n * (0:2) / 2)
      for (i in 1:2) {
        files <- c(files, copy_file(t, sprintf("diagnoses%dof2.csv", i), cuts[i], cuts[i + 1]))
      }
    } else if (!is.null(split_rows) && n > split_rows) {
      starts <- seq(0, n - 1, by = split_rows)
      for (i in seq_along(starts)) {
        files <- c(files, copy_file(
          t, sprintf("%s_part%02d.csv", t, i), starts[i],
          min(starts[i] + split_rows, n)
        ))
      }
    } else {
      files <- c(files, copy_file(t, paste0(t, ".csv"), 0, n))
    }
  }

  # Decoy: a UCSF-only table the loader must recognize and skip.
  excl <- utils::read.csv(file.path(.synth_root, "inst", "dictionary", "pedb_excluded_columns.csv"),
    stringsAsFactors = FALSE
  )
  fcols <- excl$column[excl$table == "flowsheetrowdim"]
  decoy <- data.frame(matrix(
    paste0("x", seq_len(10 * length(fcols))),
    nrow = 10, dimnames = list(NULL, fcols)
  ))
  utils::write.csv(decoy, file.path(out_dir, "FLOWSHEETROWDIM.csv"), row.names = FALSE, quote = FALSE)
  files <- c(files, "FLOWSHEETROWDIM.csv")

  # Counts the loader and spike cohort tests check against.
  n_bad <- q1(sprintf(
    "SELECT count(*) FROM range(%d * %d) t(e)
     WHERE enc_bad_date(e) AND NOT pat_is_sf(enc_pat(e))",
    n_patients, prof$k_enc
  ))
  # Admission and PE cohort counts, computed straight from the generating
  # macros (never by running the loader). Admissions: Fresno inpatient
  # encounters with a valid date. PE cohorts (design 4.1): first admission per
  # patient with T0 in [PE_ENROLL_START, PE_DATA_END - 30] and I26 present on
  # admission in any position ("poa") or as the principal diagnosis
  # ("principal"), age >= 18 at T0.
  adm <- sprintf(
    "FROM range(%d * %d) t(e) WHERE enc_inpt(e) AND NOT enc_bad_date(e) AND NOT pat_is_sf(enc_pat(e))",
    n_patients, prof$k_enc
  )
  n_adm <- q1(paste("SELECT count(*)", adm))
  n_adm_princ <- q1(paste("SELECT count(*)", adm, "AND enc_princ(e)"))
  pe_index <- function(cond) {
    q1(sprintf(
      "WITH q AS (SELECT enc_pat(e) AS p, enc_date(e) AS d %s AND (%s)
                    AND enc_date(e) BETWEEN DATE '%s' AND DATE '%s'),
            firsts AS (SELECT p, min(d) AS d FROM q GROUP BY p)
       SELECT count(*) FROM firsts WHERE age_at(p, d) >= 18",
      adm, cond, format(k$PE_ENROLL_START), format(k$PE_DATA_END - 30)
    ))
  }
  n_pe_poa <- pe_index("(enc_pe(e) AND NOT enc_pe_hac(e)) OR enc_pe2(e)")
  n_pe_princ <- pe_index("enc_pe(e) AND enc_princ(e)")

  manifest <- list(
    generator_version = 10L,
    seed = as.integer(seed),
    n_patients = as.integer(n_patients),
    profile = profile,
    rates = prof,
    sf_fraction = sf_fraction,
    fresno_source = k$PE_FRESNO_SOURCE,
    rows = rows,
    sf_rows = sf_rows,
    n_bad_encounterdate = n_bad,
    n_admissions_fresno = n_adm,
    n_admissions_with_principal = n_adm_princ,
    n_pe_index_poa_in_window = n_pe_poa,
    n_pe_index_principal_in_window = n_pe_princ,
    files = as.list(files)
  )
  jsonlite::write_json(manifest, file.path(out_dir, "manifest.json"),
    auto_unbox = TRUE, pretty = TRUE, digits = NA
  )
  invisible(manifest)
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  get_arg <- function(flag, default = NULL) {
    i <- match(flag, args)
    if (is.na(i)) default else args[i + 1]
  }
  size <- get_arg("--size", "tiny")
  out <- get_arg("--out")
  seed <- as.integer(get_arg("--seed", "42"))
  if (is.null(out) || !size %in% names(synth_sizes)) {
    cat("Usage: Rscript tools/synth/generate.R --size tiny|medium|full --out DIR [--seed N]\n")
    quit(status = 1L, save = "no")
  }
  t0 <- Sys.time()
  m <- synth_generate(out,
    n_patients = synth_sizes[[size]], seed = seed,
    profile = if (size == "tiny") "light" else "full"
  )
  secs <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  mb <- sum(file.size(list.files(out, full.names = TRUE))) / 1024^2
  cat(sprintf(
    "Wrote %s synthetic set (%d patients) to %s in %.1f s, %.1f MB.\n",
    size, m$n_patients, out, secs, mb
  ))
}
