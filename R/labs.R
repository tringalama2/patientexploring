# Lab results in definitions an investigator builds (plan M8 part 2, design
# sections 5.3 and 6): finding a lab, reading its value, and the rules a value
# can be tested against. A result is read as a range, so "<5" is 0 to 5 and is
# used only where it settles the question.

# Fields of a custom lab set. `loinc` finds results by code; `name` finds
# results that have no code, by their lab name; `unit` is the one unit used.
PE_CUSTOM_LAB_FIELDS <- c("loinc", "name", "unit")
PE_NO_UNIT <- "(no unit recorded)"
# LOINC's own grouping of labs, broadest first, and what labs without one are
# listed under.
PE_LAB_GROUP_FIELDS <- c("loinc_level_1", "loinc_level_2", "loinc_level_3")
PE_NO_LAB_GROUP <- "No group recorded"

# The choices the builder offers, as shown.
PE_LAB_STATS <- c("Highest" = "highest", "Lowest" = "lowest", "First" = "first", "Last" = "last")
PE_LAB_CUTOFFS <- c("Below" = "below", "Above" = "above", "Between" = "between")

.lab_name_sql <- function(l = "l") {
  sprintf("coalesce(nullif(trim(%1$s.lab_common_name), ''), nullif(trim(%1$s.lab_name), ''))", l)
}
.lab_unit_sql <- function(l = "l") sprintf("coalesce(nullif(upper(trim(%s.lab_unit)), ''), '%s')", l, toupper(PE_NO_UNIT))

# Where-clauses for lab results (alias l) that are one of the set's labs, and
# that are in its unit.
.lab_match <- function(set) {
  sprintf(paste0("exists (select 1 from %s c where (c.field = 'loinc' and c.value = upper(trim(l.loinc_code)))\n",
    "      or (c.field = 'name' and nullif(trim(l.loinc_code), '') is null and c.value = upper(%s)))"), set, .lab_name_sql())
}
.lab_unit_match <- function(set) sprintf("exists (select 1 from %s c where c.field = 'unit' and c.value = %s)", set, .lab_unit_sql())

# A clock time stored as text ("08:15:00", "8:15 PM", or a full date and time).
.clock_sql <- function(col) {
  sprintf(paste0("coalesce(try_cast(%1$s as time), try_cast(try_strptime(upper(trim(%1$s)), ",
    "['%%I:%%M %%p', '%%I:%%M:%%S %%p', '%%m/%%d/%%Y %%H:%%M', '%%m/%%d/%%Y %%I:%%M %%p']) as time))"), col)
}

# One result's value as a range: `lo` to `hi`, `lo_open` / `hi_open` when the
# end itself is left out. A plain number has lo = hi. "<5" is 0 to 5, since a
# "less than" result is an amount too small to measure. Text has no range.
.lab_range_sql <- function(val = "l.lab_value") {
  v <- sprintf("(case when regexp_matches(trim(%1$s), '^[<>=\\s]*[0-9]{1,3}(,[0-9]{3})+(\\.[0-9]+)?$') then replace(trim(%1$s), ',', '') else trim(%1$s) end)", val)
  re <- "'^([<>]=?)?\\s*(-?[0-9]*\\.?[0-9]+)$'"
  op <- sprintf("regexp_extract(%s, %s, 1)", v, re)
  x <- sprintf("try_cast(regexp_extract(%s, %s, 2) as double)", v, re)
  list(
    lo = sprintf("case when starts_with(%1$s, '<') then case when %2$s > 0 then 0 else '-infinity'::double end else %2$s end", op, x),
    hi = sprintf("case when starts_with(%1$s, '>') then 'infinity'::double else %2$s end", op, x),
    lo_open = sprintf("%s = '>'", op), hi_open = sprintf("%s = '<'", op), known = sprintf("%s is not null", x))
}

.num_sql <- function(x) {
  if (!is.numeric(x) || length(x) != 1L || !is.finite(x)) stop("not a number")
  format(x, digits = 15, scientific = FALSE, trim = TRUE)
}

# The rule as SQL: true, false, or null when the value (alias v, and the
# baseline b for a change) doesn't settle it. Products and differences are
# rounded, so 1.3 - 1.0 counts as a rise of 0.3.
.lab_rule_sql <- function(rule) {
  n <- function(x) .num_sql(as.numeric(x))
  yes_no <- function(yes, no) sprintf("case when %s then true when %s then false end", yes, no)
  if (identical(rule$type, "cutoff")) {
    below <- function(c, e = "") sprintf("(v.hi < %1$s or (v.hi = %1$s and v.hi_open))", c)
    above <- function(c) sprintf("(v.lo > %1$s or (v.lo = %1$s and v.lo_open))", c)
    a <- n(rule$value)
    return(switch(rule$op,
      below = yes_no(below(a), sprintf("v.lo >= %s", a)),
      above = yes_no(above(a), sprintf("v.hi <= %s", a)),
      between = {
        b <- n(rule$value2)
        yes_no(sprintf("v.lo >= %s and v.hi <= %s", a, b), sprintf("%s or %s", below(a), above(b)))
      },
      stop("unknown lab rule")))
  }
  r6 <- function(x) sprintf("round(%s, 6)", x)
  rise <- identical(rule$op, "rise")
  if (!rise && !identical(rule$op, "fall")) stop("unknown lab rule")
  if (identical(rule$measure, "amount")) {
    a <- n(rule$value)
    return(if (rise) yes_no(sprintf("%s >= %s", r6("v.lo - b.hi"), a), sprintf("%s < %s", r6("v.hi - b.lo"), a)) else
      yes_no(sprintf("%s >= %s", r6("b.lo - v.hi"), a), sprintf("%s < %s", r6("b.hi - v.lo"), a)))
  }
  k <- switch(rule$measure, ratio = as.numeric(rule$value),
    percent = 1 + (if (rise) 1 else -1) * as.numeric(rule$value) / 100, stop("unknown lab rule"))
  k <- n(k)
  end <- function(e) r6(sprintf("%s * b.%s", k, e))
  # A baseline of 0 has no ratio. One below what can be measured ("<0.01") has
  # a range, so a clear rise from it still counts, but not a fall.
  body <- if (rise) yes_no(sprintf("%s >= %s", r6("v.lo"), end("hi")), sprintf("%s < %s", r6("v.hi"), end("lo"))) else
    yes_no(sprintf("b.lo > 0 and %s <= %s", r6("v.hi"), end("lo")), sprintf("%s > %s", r6("v.lo"), end("hi")))
  sprintf("case when b.lo >= 0 and b.hi > 0 then %s end", body)
}

# The value an outcome is judged by, as a range, from the window's results.
# The highest result is at least the highest `lo` and at most the highest `hi`.
.lab_stat_sql <- function(stat) {
  first <- function(dir) sprintf("arg_min({'lo': lo, 'hi': hi, 'lo_open': lo_open, 'hi_open': hi_open}, rn_%s)", dir)
  switch(stat,
    first = first("first"), last = first("last"),
    highest = , lowest = {
      f <- if (stat == "highest") "max" else "min"
      sprintf(paste0("{'lo': %1$s({'v': lo, 'o': lo_open}).v, 'hi': %1$s({'v': hi, 'c': not hi_open}).v,\n",
        "          'lo_open': %1$s({'v': lo, 'o': lo_open}).o, 'hi_open': not %1$s({'v': hi, 'c': not hi_open}).c}"), f)
    },
    stop("unknown lab value"))
}

# Day-0 results collected after the first treatment order aren't baseline
# (rule 7). No treatment in an association question.
.lab_first_treatment_sql <- function(study) {
  none <- "select null::varchar as encounter_id, null::time as tx_time where false"
  if (!identical(study$pathway, "tte") || is.null(study$strategies$treat)) return(none)
  arms <- c(study$strategies$treat, if (.active_comparator(study)) study$strategies$control)
  m <- vapply(arms, function(a) sprintf("(%s)", .med_match_for(study, a)), "")
  sprintf(paste0("select m.medication_orders_encounter_id as encounter_id, min(%s) as tx_time\n",
    "  from std_medication_orders m join {{units}} u on u.encounter_id = m.medication_orders_encounter_id\n",
    "  where m.medication_order_start_date = u.t0 and (%s)\n  group by 1"),
    .clock_sql("m.medication_order_start_time"), paste(m, collapse = "\n    or "))
}

# Slots of the lab templates.
.lab_slots <- function(study, p, units) {
  set <- .cs_table(p$codeset)
  r <- .lab_range_sql()
  rows <- .fill(.pe_sql("lab_rows", "study"), list(units = units, lookback = PE_LOOKBACK_DAYS,
    lab_match = .lab_match(set), unit_match = .lab_unit_match(set), clock = .clock_sql("l.lab_collection_time"),
    lo = r$lo, hi = r$hi, lo_open = r$lo_open, hi_open = r$hi_open, known = r$known,
    first_treatment = sub("{{units}}", units, .lab_first_treatment_sql(study), fixed = TRUE)))
  change <- identical(p$rule$type, "change")
  list(
    lab_rows = rows,
    # only a change can already have happened before counting starts; a cut-off
    # is a level, which a patient may have had all along
    early_rule = if (change) .lab_rule_sql(p$rule) else "false",
    lab_rule = if (!is.null(p$rule)) .lab_rule_sql(p$rule) else "",
    lab_stat = if (!is.null(p$rule$stat)) .lab_stat_sql(p$rule$stat) else "",
    from_day = as.integer(p$from_day %||% 1L),
    window_end = if (is.null(p$days)) "u.discharge_date" else sprintf("u.t0 + %d", as.integer(p$days))
  )
}

#' The labs in a download, for the lab picker
#'
#' One row per lab and unit. Results with a LOINC code are grouped by code,
#' under the name most patients have (the code itself when no name has 11
#' patients: a rare name can be free text); results without one are listed by name. A unit
#' with results from fewer than 11 patients is not listed; the attribute `rare`
#' says how many labs have no unit left to list.
#' @param con a connection from [pe_build_db()]
#' @return a tibble: `field` (loinc or name), `value`, `label`, `unit`,
#'   `patients` (with a result in that unit), `lab_patients` (in any unit) and
#'   `group` (upper case, NA when none is recorded), most common first
#' @keywords internal
lab_catalog <- function(con) {
  if (!DBI::dbExistsTable(con, "std_lab")) return(lab_catalog_empty())
  lv <- ifelse(PE_LAB_GROUP_FIELDS %in% DBI::dbListFields(con, "std_lab"), sprintf("nullif(upper(trim(l.%s)), '')", PE_LAB_GROUP_FIELDS), "null::varchar")
  lab <- sprintf(paste0(
    "with l as (\n  select l.patient_id, nullif(upper(trim(l.loinc_code)), '') as loinc, %s as name,\n",
    "         coalesce(nullif(trim(l.lab_unit), ''), '%s') as unit, %s\n  from std_lab l\n),\n",
    "k as (select *, case when loinc is null then 'name' else 'loinc' end as field, coalesce(loinc, upper(name)) as value from l),\n",
    "nc as (select field, value, name, count(distinct patient_id) as pts from k where value is not null group by all),\n",
    "nl as (select field, value, arg_max(name, (pts, name)) as label from nc where pts >= ", PE_SMALL_CELL_MAX + 1L, " group by 1, 2),\n",
    "nm as (select field, value, count(distinct patient_id)::double as lab_patients,\n",
    "              mode(g1) as g1, mode(g2) as g2, mode(g3) as g3 from k where value is not null group by 1, 2)\n"),
    .lab_name_sql(), PE_NO_UNIT, paste(lv, c("as g1", "as g2", "as g3"), collapse = ", "))
  r <- DBI::dbGetQuery(con, sprintf(paste0(lab,
    "select k.field, k.value, coalesce(any_value(nl.label), k.value) as label, mode(k.unit) as unit, count(distinct k.patient_id)::double as patients,\n",
    "       any_value(nm.lab_patients) as lab_patients, any_value(nm.g1) as g1, any_value(nm.g2) as g2, any_value(nm.g3) as g3\n",
    "from k join nm using (field, value) left join nl using (field, value)\n",
    "group by k.field, k.value, upper(k.unit) having count(distinct k.patient_id) >= %d order by 6 desc, 3, 2, 5 desc, 4"),
    PE_SMALL_CELL_MAX + 1L))
  if (!nrow(r)) return(lab_catalog_empty())
  # the broadest level that tells labs apart
  use <- Find(function(g) length(unique(stats::na.omit(r[[g]]))) > 1L, c("g1", "g2", "g3"))
  r$group <- if (is.null(use)) NA_character_ else r[[use]]
  r <- tibble::as_tibble(r[setdiff(names(r), c("g1", "g2", "g3"))])
  attr(r, "rare") <- as.integer(DBI::dbGetQuery(con, paste0(lab, "select count(*)::int as n from nm"))$n) - nrow(unique(r[c("field", "value")]))
  r
}
lab_catalog_empty <- function() {
  tibble::tibble(field = character(0), value = character(0), label = character(0), unit = character(0), patients = numeric(0),
    lab_patients = numeric(0), group = character(0))
}

# The groups to browse by, "no group" last; none when the download has none.
lab_groups <- function(cat) {
  g <- sort(unique(stats::na.omit(cat$group)))
  if (!length(g)) return(character(0))
  c(g, if (anyNA(cat$group)) toupper(PE_NO_LAB_GROUP))
}

#' Search or browse the lab catalog
#' @param cat from [lab_catalog()]
#' @param q words the name or LOINC code must contain; blank lists the labs
#'   most patients have
#' @param group one of `lab_groups()`, or blank for all
#' @keywords internal
lab_search <- function(cat, q, group = "", max = 40L) {
  if (nzchar(group %||% "")) cat <- cat[ifelse(is.na(cat$group), toupper(PE_NO_LAB_GROUP), cat$group) == group, ]
  w <- strsplit(toupper(trimws(q %||% "")), "\\s+")[[1]]
  w <- w[nzchar(w)]
  hay <- toupper(paste(cat$label, cat$value))
  x <- cat[Reduce(`&`, lapply(w, function(x) grepl(x, hay, fixed = TRUE)), rep(TRUE, nrow(cat))), ]
  key <- paste(x$field, x$value)
  out <- x[key %in% utils::head(unique(key), max), ]
  attr(out, "more") <- length(unique(key)) - min(length(unique(key)), max) # labs left off the list
  out
}

# One line per lab, whatever its units: "Ferritin (LOINC 2276-4), ng/mL or
# ug/L: 1,215 patients".
lab_lines <- function(x) {
  key <- paste(x$field, x$value)
  first <- x[!duplicated(key), ]
  units <- vapply(unique(key), function(k) {
    u <- x$unit[key == k]
    paste(ifelse(toupper(u) == toupper(PE_NO_UNIT), "no unit recorded", u), collapse = " or ")
  }, "")
  first$text <- sprintf("%s (%s), %s: %s patients", first$label, ifelse(first$field == "loinc", paste("LOINC", first$value), "no LOINC code"),
    units, trimws(format(first$lab_patients, big.mark = ",")))
  first
}

#' What a custom lab set matches in the loaded database
#' @param con a connection from [pe_build_db()]
#' @param rows a data.frame of set rows (`field`, `value`)
#' @return a list: `labs` (lab names, rare ones left out), `patients`,
#'   `other_unit` (results left out for their unit), `text` (results in the
#'   unit that aren't numbers), `results`
#' @keywords internal
lab_preview <- function(con, rows) {
  tab <- "codeset_pe_preview"
  duckdb::duckdb_register(con, tab, .normalize_codeset(rows))
  on.exit(duckdb::duckdb_unregister(con, tab))
  o <- sprintf("select l.patient_id, %s as name, %s as unit_ok, %s as is_num from std_lab l where %s",
    .lab_name_sql(), .lab_unit_match(tab), .lab_range_sql()$known, .lab_match(tab))
  n <- DBI::dbGetQuery(con, sprintf(paste("select count(*)::double as results, count(distinct patient_id) filter (where unit_ok and is_num)::double as patients,",
    "count(*) filter (where not unit_ok)::double as other_unit, count(*) filter (where unit_ok and not coalesce(is_num, false))::double as txt from (%s) o"), o))
  d <- DBI::dbGetQuery(con, sprintf("select name from (%s) o where unit_ok group by 1 having count(distinct patient_id) > %d order by count(distinct patient_id) desc, 1",
    o, PE_SMALL_CELL_MAX))
  list(labs = d$name, patients = n$patients, other_unit = n$other_unit, text = n$txt, results = n$results)
}

#' A lab set in words
#' @param df from [study_custom_codesets()]
#' @keywords internal
labset_words <- function(df) {
  lab <- df[df$field != "unit", ]
  one <- ifelse(lab$field == "loinc", ifelse(nzchar(lab$label), sprintf("%s (LOINC %s)", lab$label, lab$value), paste("LOINC", lab$value)),
    sprintf("%s (no LOINC code)", ifelse(nzchar(lab$label), lab$label, lab$value)))
  sprintf("%s, in %s", .fmt_list(one), .lab_unit_words(df))
}
.lab_unit_words <- function(df) {
  u <- df$value[df$field == "unit"]
  if (!length(u) || identical(toupper(u[1]), toupper(PE_NO_UNIT))) "results with no unit recorded" else u[1]
}

# A lab rule in words: "was below 100 ng/mL", "rose by at least 50% from ...".
.lab_rule_words <- function(rule, df) {
  u <- df$value[df$field == "unit"]
  u <- if (!length(u) || identical(toupper(u[1]), toupper(PE_NO_UNIT))) "" else paste0(" ", u[1])
  x <- function(v) format(as.numeric(v), digits = 15, trim = TRUE, scientific = FALSE)
  if (identical(rule$type, "cutoff")) {
    return(switch(rule$op, below = sprintf("was below %s%s", x(rule$value), u), above = sprintf("was above %s%s", x(rule$value), u),
      between = sprintf("was from %s to %s%s", x(rule$value), x(rule$value2), u)))
  }
  rise <- identical(rule$op, "rise")
  switch(rule$measure,
    amount = sprintf("was at least %s%s %s than the baseline result", x(rule$value), u, if (rise) "higher" else "lower"),
    percent = sprintf("was at least %s%% %s than the baseline result", x(rule$value), if (rise) "higher" else "lower"),
    ratio = sprintf("was %s %s times the baseline result", if (rise) "at least" else "at most", x(rule$value)))
}

# Plain-language problems with a lab rule; `outcome` rules also pick a value
# and may be a change.
.lab_rule_problems <- function(rule, name, outcome) {
  num <- function(x) is.numeric(x) && length(x) == 1L && is.finite(x)
  if (!is.list(rule) || !.is_id(rule$type) || !rule$type %in% c("cutoff", if (outcome) "change")) return(sprintf("%s has no rule for the result.", name))
  if (outcome && !(rule$stat %||% "") %in% PE_LAB_STATS) return(sprintf("%s doesn't say which result to use.", name))
  if (identical(rule$type, "cutoff")) {
    if (!(rule$op %||% "") %in% PE_LAB_CUTOFFS) return(sprintf("%s has no rule for the result.", name))
    if (!num(rule$value) || (identical(rule$op, "between") && !num(rule$value2))) return(sprintf("%s needs a number to compare the result with.", name))
    if (identical(rule$op, "between") && rule$value > rule$value2) return(sprintf("%s has a range whose first number is above its second.", name))
    return(NULL)
  }
  if (!(rule$op %||% "") %in% c("rise", "fall") || !(rule$measure %||% "") %in% c("amount", "percent", "ratio")) return(sprintf("%s has no rule for the result.", name))
  if (!num(rule$value) || rule$value <= 0) return(sprintf("%s needs a change above 0.", name))
  if (identical(rule$measure, "ratio") && (if (rule$op == "rise") rule$value <= 1 else rule$value >= 1)) {
    return(sprintf(if (rule$op == "rise") "%s: a rise must be more than 1 times the baseline." else "%s: a fall must be less than 1 times the baseline.", name))
  }
  if (identical(rule$measure, "percent") && rule$op == "fall" && rule$value > 100) return(sprintf("%s: a result can't fall by more than 100%%.", name))
  NULL
}
