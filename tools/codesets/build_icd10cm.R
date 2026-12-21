# Builds inst/codesets/icd10cm_fy2025_<n>.csv, the ICD-10-CM list behind the
# code search on the eligibility screen (plan M4 task 3).
#
# Source: CMS ICD-10-CM FY2025 code titles (public domain), as packaged in the
# CRAN package medicalcoder 0.10.0 (get_icd_codes(with.descriptions = TRUE),
# src == "cms"). cms.gov isn't reachable from the build environment, so the
# CRAN copy is used; medicalcoder's 2025 codes matched the AHRQ Elixhauser
# list exactly (milestone 3).
#
# Usage: Rscript tools/codesets/build_icd10cm.R [lib path holding medicalcoder]

args <- commandArgs(trailingOnly = TRUE)
if (length(args)) .libPaths(c(args[1], .libPaths()))
stopifnot(packageVersion("medicalcoder") == "0.10.0")
x <- medicalcoder::get_icd_codes(with.descriptions = TRUE)
x <- x[x$src == "cms" & x$icdv == 10L & x$dx == 1L & x$known_end >= 2025L & x$desc_end >= 2025L, ]
x <- x[order(x$code), ]
out <- data.frame(
  code = x$code,
  billable = ifelse(!is.na(x$assignable_end) & x$assignable_end >= 2025L, "1", "0"),
  description = x$desc
)
out <- out[!duplicated(out$code), ]
# Several files of at most about 3.5 MiB each, cut in code order, because no
# committed file may exceed 5 MB (tools/check_data_guard.R). icd_search()
# reads every icd10cm_fy2025_*.csv.
unlink(Sys.glob(file.path("inst", "codesets", "icd10cm_fy2025*.csv")))
row_bytes <- nchar(out$code, "bytes") + nchar(out$description, "bytes") + 12
part <- floor(cumsum(row_bytes) / (3.5 * 1024^2)) + 1
for (p in sort(unique(part))) {
  f <- file.path("inst", "codesets", sprintf("icd10cm_fy2025_%d.csv", p))
  utils::write.csv(out[part == p, ], f, row.names = FALSE, fileEncoding = "UTF-8")
  cat(f, sum(part == p), "codes,", round(file.size(f) / 1024^2, 2), "MiB\n")
}
cat(nrow(out), "codes,", sum(out$billable == "1"), "billable\n")
