# Loader steps 3-6 (dev spec 4.1): build data_dir/.patientexploring/pedb.duckdb
# from the CSV folder, or reuse it if nothing changed.

.pe_sql <- function(name, dir = "load") {
  f <- system.file("sql", dir, paste0(name, ".sql"), package = "patientexploring", mustWork = TRUE)
  paste(readLines(f, warn = FALSE), collapse = "\n")
}

# Extra derived columns added to a std_ table, beyond the dictionary.
.load_extras <- list(
  diagnoses = c(
    "upper(replace(trim(icd10_code), '.', '')) AS icd10_norm",
    "pe_poa(diagnosis_present_on_admission) AS poa_code"
  )
)
.load_extras_empty <- list(
  diagnoses = c("NULL::VARCHAR AS icd10_norm", "NULL::VARCHAR AS poa_code")
)

# Columns that need their own parser instead of the one for their type.
# vitals_height: about a third of real values are feet and inches (5' 7"),
# the rest plain numbers (Task 8, 2026-12-18). Both become inches.
.col_parsers <- c(vitals_height = "pe_height(%s)")

.qi <- function(x) paste0('"', gsub('"', '""', x), '"') # quote identifier

# Typed expression for one column, from its dictionary type.
.typed_expr <- function(col, type) {
  q <- .qi(col)
  if (col %in% names(.col_parsers)) return(sprintf(.col_parsers[[col]], q))
  switch(type,
    date = sprintf("CASE WHEN pe_date(%s) >= DATE '%s' THEN pe_date(%s) END", q, format(PE_MIN_VALID_DATE), q),
    integer = sprintf("pe_int(%s)", q),
    double = sprintf("TRY_CAST(trim(%s) AS DOUBLE)", q),
    flag = sprintf("pe_flag(%s)", q),
    text = q,
    stop("unknown dictionary type: ", type)
  )
}

# Conditions that count as a load issue for one column (named by issue kind).
.issue_conds <- function(col, type) {
  q <- .qi(col)
  nb <- sprintf("nullif(trim(%s), '') IS NOT NULL", q)
  if (col %in% names(.col_parsers)) {
    return(c(cast_failed = sprintf("%s AND %s IS NULL", nb, sprintf(.col_parsers[[col]], q))))
  }
  switch(type,
    date = c(
      cast_failed = sprintf("%s AND pe_date(%s) IS NULL", nb, q),
      before_1900 = sprintf("pe_date(%s) < DATE '%s'", q, format(PE_MIN_VALID_DATE))
    ),
    integer = c(cast_failed = sprintf("%s AND pe_int(%s) IS NULL", nb, q)),
    double = c(cast_failed = sprintf("%s AND TRY_CAST(trim(%s) AS DOUBLE) IS NULL", nb, q)),
    flag = c(cast_failed = sprintf("%s AND pe_flag(%s) IS NULL AND upper(trim(%s)) NOT IN %s",
      nb, q, q, sub("^\\[(.*)\\]$", "(\\1)", .sql_list(PE_FLAG_UNKNOWN)))),
    text = character(0)
  )
}

.sql_list <- function(x) paste0("[", paste0("'", gsub("'", "''", x), "'", collapse = ", "), "]")

.create_macros <- function(con) {
  DBI::dbExecute(con, "CREATE OR REPLACE TEMP MACRO pe_date(x) AS coalesce(
      TRY_CAST(trim(x) AS DATE),
      TRY_CAST(TRY_CAST(trim(x) AS TIMESTAMP) AS DATE),
      TRY_CAST(try_strptime(trim(x), '%m/%d/%Y') AS DATE))")
  DBI::dbExecute(con, "CREATE OR REPLACE TEMP MACRO pe_int(x) AS
      TRY_CAST(regexp_replace(trim(x), '\\+$', '') AS INTEGER)")
  DBI::dbExecute(con, sprintf(
    "CREATE OR REPLACE TEMP MACRO pe_flag(x) AS CASE
       WHEN upper(trim(x)) IN %s THEN true
       WHEN upper(trim(x)) IN %s THEN false END",
    sub("^\\[(.*)\\]$", "(\\1)", .sql_list(PE_FLAG_YES)),
    sub("^\\[(.*)\\]$", "(\\1)", .sql_list(PE_FLAG_NO))
  ))
  poa <- paste(sprintf("WHEN '%s' THEN '%s'", names(PE_POA_CODES), PE_POA_CODES), collapse = " ")
  DBI::dbExecute(con, sprintf("CREATE OR REPLACE TEMP MACRO pe_poa(x) AS CASE upper(trim(x)) %s END", poa))
  # Height in inches from 5' 7", 5'7.5" or a plain number.
  DBI::dbExecute(con, paste0(
    "CREATE OR REPLACE TEMP MACRO pe_height(x) AS CASE ",
    "WHEN regexp_matches(trim(x), '^[0-9]+ *''') ",
    "THEN TRY_CAST(regexp_extract(trim(x), '^([0-9]+)', 1) AS DOUBLE) * 12 + ",
    "coalesce(TRY_CAST(nullif(regexp_extract(trim(x), ''' *([0-9]*[.]?[0-9]*)', 1), '') AS DOUBLE), 0) ",
    "ELSE TRY_CAST(trim(x) AS DOUBLE) END"
  ))
}

.file_signature <- function(data_dir, files) {
  full <- file.path(data_dir, files)
  info <- file.info(full)
  data.frame(
    file = files, bytes = as.numeric(info$size),
    mtime = as.numeric(info$mtime), stringsAsFactors = FALSE
  )
}

.meta_matches <- function(con, sig) {
  ok <- tryCatch(
    {
      tabs <- DBI::dbListTables(con)
      if (!all(c("_meta_load", "_meta_info") %in% tabs)) {
        return(FALSE)
      }
      info <- DBI::dbGetQuery(con, "SELECT key, value FROM _meta_info")
      kv <- stats::setNames(info$value, info$key)
      if (!identical(unname(kv["schema_version"]), as.character(PE_SCHEMA_VERSION))) {
        return(FALSE)
      }
      if (!identical(unname(kv["fresno_source"]), PE_FRESNO_SOURCE)) {
        return(FALSE)
      }
      if (!identical(unname(kv["complete"]), "true")) {
        return(FALSE)
      }
      old <- DBI::dbGetQuery(con, "SELECT file, bytes, mtime FROM _meta_load")
      # Match by name, not by sort order: R and DuckDB sort names differently.
      i <- match(sig$file, old$file)
      nrow(old) == nrow(sig) && !anyNA(i) &&
        all(old$bytes[i] == sig$bytes) && all(abs(old$mtime[i] - sig$mtime) < 1e-3)
    },
    error = function(e) FALSE
  )
  isTRUE(ok)
}

#' Build (or reuse) the DuckDB database for a PEDB export folder
#'
#' Reuses `data_dir/.patientexploring/pedb.duckdb` when every CSV has the same
#' name, size and modified time as at the last build, and the schema version
#' and Fresno source value are unchanged. Otherwise it rebuilds: one typed
#' `std_<table>` per v1 table holding Fresno rows only, plus `_meta_load`
#' (one row per file), `_meta_tables` (one row per table), `_meta_info`, and
#' `_load_issues` (failed casts per column, counts only).
#'
#' The build writes to a temporary file and renames it at the end, so an
#' interrupted load never leaves a half-built database that looks complete.
#'
#' @param data_dir folder holding the export
#' @param progress optional `function(done, total, label)` called per step
#' @return a DBI connection to the database, with attribute `rebuilt`
#'   (`TRUE` if it was built now)
#' @export
pe_build_db <- function(data_dir, progress = NULL) {
  p <- .pe_ensure_dirs(pe_paths(data_dir))
  scan <- load_scan(p$data_dir)
  sig <- .file_signature(p$data_dir, scan$file)

  if (file.exists(p$db)) {
    con <- .pe_registered(p$db) %||% tryCatch(
      .pe_register(p$db, db_connect(p$db)),
      error = function(e) {
        # Another app window holds the file: say so instead of rebuilding
        # (review finding 4). The message is matched, never logged.
        if (grepl("lock", conditionMessage(e), ignore.case = TRUE)) {
          phi_log(p$log_file, "load_locked")
          stop(structure(class = c("pe_db_locked", "error", "condition"), list(
            message = "This data folder is open in another PatientExploring window.", call = NULL)))
        }
        NULL
      }
    )
    if (!is.null(con) && .meta_matches(con, sig)) {
      phi_log(p$log_file, "load_reused", files = nrow(scan))
      attr(con, "rebuilt") <- FALSE
      return(con)
    }
  }
  pe_close(p$db)

  t_start <- Sys.time()
  building <- paste0(p$db, ".building")
  unlink(c(building, paste0(building, ".wal")))
  phi_log(p$log_file, "load_start",
    files = nrow(scan), files_used = sum(scan$status == "use"),
    files_excluded = sum(scan$status == "excluded_ucsf_only"),
    files_id_list = sum(scan$status == "id_list"),
    files_unknown = sum(scan$status == "unknown")
  )

  con <- db_connect(building, external_access = TRUE)
  ok <- FALSE
  on.exit(
    if (!ok) {
      try(DBI::dbDisconnect(con, shutdown = TRUE), silent = TRUE)
      unlink(c(building, paste0(building, ".wal")))
    },
    add = TRUE
  )

  result <- tryCatch(
    {
      res <- .build_tables(con, p, scan, progress)
      derive_admissions(con)
      res
    },
    error = function(e) {
      phi_log(p$log_file, "load_failed", error_class = class(e)[1])
      stop(structure(
        class = c("pe_load_error", "error", "condition"),
        list(
          message = paste(
            "The data folder could not be loaded. Check that it holds",
            "PatientExploreR CSV exports. Details are not shown because they",
            "could contain patient data."
          ),
          call = NULL, original = e
        )
      ))
    }
  )

  meta_load <- merge(sig, scan[, c("file", "table", "status")], by = "file")
  fr <- result$file_rows
  meta_load$n_rows <- if (length(fr)) unname(fr[meta_load$file]) else NA_real_
  names(meta_load)[names(meta_load) == "table"] <- "table_name"
  meta_load$schema_version <- PE_SCHEMA_VERSION
  DBI::dbWriteTable(con, "_meta_load", meta_load, overwrite = TRUE)
  DBI::dbWriteTable(con, "_meta_tables", result$tables, overwrite = TRUE)
  DBI::dbWriteTable(con, "_load_issues", result$issues, overwrite = TRUE)
  DBI::dbWriteTable(con, "_meta_sources", result$sources, overwrite = TRUE)
  DBI::dbWriteTable(con, "_meta_flag_values", result$flag_values, overwrite = TRUE)
  info <- data.frame(
    key = c(
      "schema_version", "app_version", "fresno_source", "built_at",
      "data_sources_seen", "complete"
    ),
    value = c(
      as.character(PE_SCHEMA_VERSION), .pe_version(), PE_FRESNO_SOURCE,
      format(Sys.time(), "%Y-%m-%dT%H:%M:%S"),
      paste(sort(unique(stats::na.omit(result$sources$data_source))), collapse = ";"), "true"
    ),
    stringsAsFactors = FALSE
  )
  DBI::dbWriteTable(con, "_meta_info", info, overwrite = TRUE)
  n_adm <- DBI::dbGetQuery(con, "SELECT count(*)::DOUBLE AS n FROM d_admissions")$n
  phi_log(p$log_file, "derive_done", admissions = n_adm)
  DBI::dbExecute(con, "CHECKPOINT")
  DBI::dbDisconnect(con, shutdown = TRUE)

  unlink(c(p$db, paste0(p$db, ".wal")))
  if (!file.rename(building, p$db)) stop("could not move the new database into place")
  ok <- TRUE

  secs <- as.numeric(difftime(Sys.time(), t_start, units = "secs"))
  phi_log(p$log_file, "load_done",
    seconds = round(secs, 1),
    db_mb = round(file.size(p$db) / 1024^2, 1),
    rows_kept = sum(result$tables$n_rows_kept),
    rows_dropped_non_fresno = sum(result$tables$n_dropped_non_fresno),
    load_issues = sum(result$issues$n_failed)
  )
  con <- .pe_register(p$db, db_connect(p$db))
  attr(con, "rebuilt") <- TRUE
  con
}

.pe_version <- function() {
  tryCatch(as.character(utils::packageVersion("patientexploring")), error = function(e) "dev")
}

.build_tables <- function(con, p, scan, progress) {
  .create_macros(con)
  dict <- pe_dictionary("v1")
  tables <- unique(dict$table)
  total <- length(tables)
  file_rows <- numeric(0)
  tab_rows <- list()
  issues <- list()
  sources <- list()
  flag_values <- list()

  for (i in seq_along(tables)) {
    t <- tables[i]
    if (!is.null(progress)) progress(i - 1L, total, t)
    cols <- dict[dict$table == t, ]
    files <- scan$file[scan$status == "use" & scan$table == t]
    # Real exports fold race into patients.csv; use those files for
    # patient_race when the export has no separate race file.
    if (t == "patient_race" && length(files) == 0L) {
      files <- scan$file[scan$status == "use" & scan$table == "patients" & scan$has_race]
    }
    std <- paste0("std_", t)
    extras <- .load_extras[[t]]

    if (length(files) == 0L) {
      # No file for this table: create it empty, so later SQL still runs.
      sel <- vapply(seq_len(nrow(cols)), function(j) {
        ty <- c(date = "DATE", integer = "INTEGER", double = "DOUBLE", flag = "BOOLEAN", text = "VARCHAR")[[cols$type[j]]]
        sprintf("NULL::%s AS %s", ty, .qi(cols$column[j]))
      }, "")
      if (!is.null(extras)) sel <- c(sel, .load_extras_empty[[t]])
      DBI::dbExecute(con, sprintf("CREATE TABLE %s AS SELECT %s WHERE false", std, paste(sel, collapse = ", ")))
      tab_rows[[t]] <- data.frame(
        table_name = t, n_files = 0L, n_rows_read = 0, n_rows_kept = 0,
        n_duplicate_rows = 0, n_dropped_non_fresno = 0, n_missing_columns = nrow(cols)
      )
      phi_log(p$log_file, "load_table", table = t, files = 0L, rows_kept = 0L)
      next
    }

    full <- normalizePath(file.path(p$data_dir, files), winslash = "/")
    read_sql <- function(strict) {
      glue::glue(.pe_sql("read_raw"), files = .sql_list(full), strict = strict, .open = "{{", .close = "}}")
    }
    non_strict <- FALSE
    tryCatch(DBI::dbExecute(con, read_sql("true")), error = function(e) {
      # Lenient retry; the error text is not kept (it can quote a line).
      non_strict <<- TRUE
      phi_log(p$log_file, "load_non_strict_csv", table = t)
      DBI::dbExecute(con, read_sql("false"))
    })
    # Rows per file (all rows read, before duplicates and the Fresno filter):
    # also how a file cut off at the export limit is found.
    fr <- DBI::dbGetQuery(con, "SELECT filename, count(*)::DOUBLE AS n FROM _raw GROUP BY filename")
    rel <- files[match(fr$filename, full)]
    file_rows[rel] <- fr$n
    n_read <- sum(fr$n)
    n_dup <- 0
    if (length(files) > 1L) {
      raw_cols <- setdiff(DBI::dbListFields(con, "_raw"), "filename")
      DBI::dbExecute(con, glue::glue(.pe_sql("dedup_raw"),
        cols = paste(.qi(raw_cols), collapse = ", "), .open = "{{", .close = "}}"
      ))
      n_dup <- n_read - DBI::dbGetQuery(con, "SELECT count(*)::DOUBLE AS n FROM _raw")$n
    }
    present <- tolower(DBI::dbListFields(con, "_raw"))
    fresno <- as.character(DBI::dbQuoteString(con, PE_FRESNO_SOURCE))
    # Keep Fresno rows. Patients must say their source; other tables use their
    # own data_source column when the export has one, and otherwise keep the
    # rows of Fresno patients (a patient's rows all come from one source).
    if ("data_source" %in% present) {
      keep_where <- sprintf("data_source = %s", fresno)
    } else if (t != "patients") {
      keep_where <- "patient_id IN (SELECT patient_id FROM std_patients)"
    } else {
      stop(structure(class = c("pe_no_data_source", "error", "condition"), list(
        message = "The patients table has no data_source column.", call = NULL
      )))
    }

    sel <- vapply(seq_len(nrow(cols)), function(j) {
      cl <- cols$column[j]
      if (cl %in% present) {
        paste(.typed_expr(cl, cols$type[j]), "AS", .qi(cl))
      } else {
        ty <- c(date = "DATE", integer = "INTEGER", double = "DOUBLE", flag = "BOOLEAN", text = "VARCHAR")[[cols$type[j]]]
        sprintf("NULL::%s AS %s", ty, .qi(cl))
      }
    }, "")
    if (!is.null(extras)) sel <- c(sel, extras)

    # Person-level tables: an export that repeats rows per patient (race
    # folded into patients.csv) must still give one row per distinct value.
    distinct <- if (t %in% .pe_person_tables) "DISTINCT" else ""
    DBI::dbExecute(con, glue::glue(.pe_sql("std_table"),
      std_name = std, select_list = paste(sel, collapse = ",\n       "),
      keep_where = keep_where, distinct = distinct, .open = "{{", .close = "}}"
    ))

    # data_source values with row counts, before the Fresno filter (open
    # item O2: confirms the real Fresno value). Source labels, not patient data.
    src <- if ("data_source" %in% present) {
      DBI::dbGetQuery(con, "SELECT data_source, count(*)::DOUBLE AS n_rows FROM _raw
                            GROUP BY data_source ORDER BY n_rows DESC LIMIT 50")
    } else {
      DBI::dbGetQuery(con, "SELECT '(no column: kept rows of Fresno patients)' AS data_source,
                                   count(*)::DOUBLE AS n_rows FROM _raw")
    }
    if (nrow(src)) sources[[t]] <- cbind(table_name = t, src)

    # Raw spellings of Yes/No flag columns (open item O3), all rows. Only short
    # values (up to 40 characters, enough for code labels like
    # "*Clinically Undetermined") are kept, and only the 20 most common per column.
    flag_cols <- intersect(cols$column[cols$type == "flag"], present)
    if (length(flag_cols)) {
      fv <- DBI::dbGetQuery(con, paste(sprintf(
        "SELECT '%s' AS column_name, %s AS raw_value, count(*)::DOUBLE AS n
         FROM _raw WHERE length(coalesce(%s, '')) <= 40 GROUP BY 2",
        flag_cols, .qi(flag_cols), .qi(flag_cols)
      ), collapse = " UNION ALL "))
      fv <- fv[order(fv$column_name, -fv$n), ]
      fv <- do.call(rbind, lapply(split(fv, fv$column_name), utils::head, 20))
      if (nrow(fv)) flag_values[[t]] <- cbind(table_name = t, fv)
    }

    # Load issues: counts only, never the failing values.
    conds <- unlist(lapply(seq_len(nrow(cols)), function(j) {
      cl <- cols$column[j]
      if (!cl %in% present) return(NULL)
      ic <- .issue_conds(cl, cols$type[j])
      if (length(ic) == 0L) return(NULL)
      stats::setNames(ic, paste(cl, names(ic), sep = "|"))
    }))
    n_kept <- DBI::dbGetQuery(con, sprintf("SELECT count(*)::DOUBLE AS n FROM %s", std))$n
    if (length(conds)) {
      agg <- paste(sprintf("count(*) FILTER (WHERE %s)::DOUBLE AS %s", conds, .qi(names(conds))), collapse = ",\n")
      res <- DBI::dbGetQuery(con, sprintf("SELECT %s FROM _raw WHERE %s", agg, keep_where))
      key <- names(res)
      n <- unlist(res[1, ], use.names = FALSE)
      keep <- n > 0
      if (any(keep)) {
        issues[[t]] <- data.frame(
          table_name = t,
          column_name = sub("\\|.*$", "", key[keep]),
          issue = sub("^.*\\|", "", key[keep]),
          n_failed = n[keep],
          stringsAsFactors = FALSE
        )
      }
    }
    if (non_strict) {
      issues[[paste0(t, "_csv")]] <- data.frame(
        table_name = t, column_name = "*", issue = "read_non_strict", n_failed = 1,
        stringsAsFactors = FALSE
      )
    }
    tab_rows[[t]] <- data.frame(
      table_name = t, n_files = length(files), n_rows_read = n_read,
      n_rows_kept = n_kept, n_duplicate_rows = n_dup,
      n_dropped_non_fresno = n_read - n_dup - n_kept,
      n_missing_columns = sum(!cols$column %in% present)
    )
    DBI::dbExecute(con, "DROP TABLE _raw")
    phi_log(p$log_file, "load_table",
      table = t, files = length(files), rows_read = n_read, duplicate_rows = n_dup,
      rows_kept = n_kept,
      issues = if (is.null(issues[[t]])) 0 else sum(issues[[t]]$n_failed)
    )
  }
  if (!is.null(progress)) progress(total, total, "done")

  issues_df <- if (length(issues)) {
    do.call(rbind, unname(issues))
  } else {
    data.frame(table_name = character(0), column_name = character(0), issue = character(0), n_failed = numeric(0))
  }
  list(
    file_rows = file_rows,
    tables = do.call(rbind, unname(tab_rows)),
    issues = issues_df,
    sources = if (length(sources)) do.call(rbind, unname(sources)) else
      data.frame(table_name = character(0), data_source = character(0), n_rows = numeric(0)),
    flag_values = if (length(flag_values)) do.call(rbind, unname(flag_values)) else
      data.frame(table_name = character(0), column_name = character(0), raw_value = character(0), n = numeric(0))
  )
}

#' Summary numbers for the load screen
#'
#' @param con connection from [pe_build_db()]
#' @return a list: `patients`, `admissions` (inpatient admissions, no
#'   observation stays), `admissions_in_window` (T0 in the enrollment window,
#'   design 4.1), `admissions_with_principal`, `date_min`, `date_max`,
#'   `dropped_non_fresno`, `duplicate_rows` (rows repeated across split files,
#'   counted once), `capped_files` (files at the export row limit, probably cut
#'   off), `load_issues` (aggregates only)
#' @export
pe_db_summary <- function(con) {
  q <- function(sql) DBI::dbGetQuery(con, sql)
  enc <- q("SELECT min(encounterdate) AS dmin, max(encounterdate) AS dmax FROM std_encounters")
  adm <- q(sprintf(
    "SELECT count(*)::DOUBLE AS adm,
            count(*) FILTER (WHERE t0 BETWEEN DATE '%s' AND DATE '%s')::DOUBLE AS in_window,
            count(principal_dx)::DOUBLE AS with_principal
     FROM d_admissions WHERE NOT is_observation",
    format(PE_ENROLL_START), format(PE_DATA_END)
  ))
  list(
    patients = q("SELECT count(DISTINCT patient_id)::DOUBLE AS n FROM std_patients")$n,
    admissions = adm$adm,
    admissions_in_window = adm$in_window,
    admissions_with_principal = adm$with_principal,
    date_min = as.Date(enc$dmin),
    date_max = as.Date(enc$dmax),
    dropped_non_fresno = q("SELECT coalesce(sum(n_dropped_non_fresno), 0)::DOUBLE AS n FROM _meta_tables")$n,
    duplicate_rows = q("SELECT coalesce(sum(n_duplicate_rows), 0)::DOUBLE AS n FROM _meta_tables")$n,
    capped_files = length(.capped_files(with(
      q("SELECT file, n_rows FROM _meta_load WHERE n_rows IS NOT NULL"), stats::setNames(n_rows, file)
    ))),
    load_issues = q("SELECT coalesce(sum(n_failed), 0)::DOUBLE AS n FROM _load_issues")$n
  )
}

# Files whose row count sits at the PatientExploreR export limit: the export
# was probably cut off there. One row either side allows for a counted header.
.capped_files <- function(n_rows) {
  hit <- !is.na(n_rows) & abs(n_rows - PE_EXPORT_ROW_CAP) <= 1
  names(n_rows)[hit] %||% character(0)
}
