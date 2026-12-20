# Build the comorbidity and frailty code sets in inst/codesets/ from their
# published sources. Run by hand when a source releases a new version; the
# sources themselves are not committed.
#
#   Rscript tools/codesets/build_comorbidity.R <src_dir>
#
# <src_dir> must hold:
#   PSI_HOSP_Comorb_Format_v2025.sas  AHRQ Elixhauser Comorbidity Software
#   PSI_HOSP_Comorb_Code_v2025.sas    Refined for ICD-10-CM v2025.1, from
#       https://raw.githubusercontent.com/AHRQ/AHRQ-Quality-Indicators/master/PSI/Macros/
#       (AHRQ's own repository; the files say "CMR v2025-1").
#   CMR_Index_Program_v2023-1.sas     AHRQ mortality/readmission index
#       weights, as redistributed in
#       https://raw.githubusercontent.com/yubin-park/hcuppy/master/hcuppy/data/
#       (weights equal medicalcoder 0.10.0 elixhauser_ahrq2025).
#   hfrs_mapping.py                   comorbidipy 0.8.0 (MIT, PyPI),
#       comorbidipy/codemaps/mapping.py: Gilbert 2018 HFRS weights.
# and the CRAN package `comorbidity` (1.1.0, Gasparini 2018) must be
# installed: its internal Quan 2005 ICD-10 Charlson map is used.
#
# Cross-checks done on 2026-12-20 (see /channel memory, M3 plan):
#   AHRQ codes == medicalcoder elixhauser_ahrq2025 (4,542 codes, 48 labels);
#   Charlson prefixes cover all 4,211 medicalcoder charlson_quan2005 codes;
#   HFRS agrees with an independent published table on 104 of 109 codes.

args <- commandArgs(trailingOnly = TRUE)
src <- if (length(args)) args[[1]] else stop("usage: build_comorbidity.R <src_dir>")
out <- file.path("inst", "codesets")
wcsv <- function(df, name) {
  utils::write.csv(df, file.path(out, name), row.names = FALSE, quote = TRUE, na = "")
  cat(name, nrow(df), "rows\n")
}

# --- AHRQ Elixhauser Refined: codes ------------------------------------
fmt <- readLines(file.path(src, "PSI_HOSP_Comorb_Format_v2025.sas"))
codes <- character(0); labels <- character(0); pending <- character(0)
for (l in fmt) {
  m <- regmatches(l, regexec('^\\s*"([A-Z0-9]+)"\\s*(,|=\\s*"([A-Z_0-9]+)")?', l))[[1]]
  if (length(m) && nzchar(m[1])) {
    pending <- c(pending, m[2])
    if (nzchar(m[4])) {
      codes <- c(codes, pending); labels <- c(labels, rep(m[4], length(pending))); pending <- character(0)
    }
  }
}
stopifnot(length(pending) == 0L, !anyDuplicated(codes))
wcsv(data.frame(code = codes, code_type = "icd10", match = "exact", label = labels), "elix_ahrq_v2025.csv")

# --- AHRQ measures: titles, POA rule, label expansion, hierarchy, weights --
prog <- readLines(file.path(src, "PSI_HOSP_Comorb_Code_v2025.sas"))
lab <- regmatches(prog, regexec("^\\s*CMR_([A-Z_]+)\\s*=\\s*'([^']+)'", prog))
lab <- do.call(rbind, Filter(length, lab))
titles <- stats::setNames(lab[, 3], lab[, 2])
# POA-required labels: the VALPOA array in the mapping program
valpoa <- paste(prog[grep("ARRAY VALPOA", prog):(grep("ARRAY VALPOA", prog) + 3)], collapse = " ")
poa_labels <- regmatches(valpoa, gregexpr('"[A-Z_]+"', valpoa))[[1]]
poa_labels <- gsub('"', "", poa_labels)
stopifnot(length(poa_labels) == 19L)
idx <- readLines(file.path(src, "CMR_Index_Program_v2023-1.sas"))
w <- do.call(rbind, Filter(length, regmatches(idx, regexec("^\\s*(rw|mw)([A-Z_]+)\\s*=\\s*(-?[0-9]+)", idx))))
measures <- unique(w[, 3])
stopifnot(length(measures) == 38L)
# Combined labels, as assigned in the AHRQ mapping program
combined <- list(
  DRUG_ABUSEPSYCHOSES = c("DRUG_ABUSE", "PSYCHOSES"),
  HFHTN_CX = c("HF", "HTN_CX"),
  HTN_CXRENLFL_SEV = c("HTN_CX", "RENLFL_SEV"),
  HFHTN_CXRENLFL_SEV = c("HF", "HTN_CX", "RENLFL_SEV"),
  ALCOHOLLIVER_MLD = c("ALCOHOL", "LIVER_MLD"),
  VALVE_AUTOIMMUNE = c("AUTOIMMUNE", "VALVE"),
  CBVD_SQLAPARALYSIS = c("PARALYSIS", "CBVD"),
  LIVER_MLD_NEURO = c("LIVER_MLD", "NEURO_OTH"),
  NEURO_OTH_SEIZ = c("NEURO_OTH", "NEURO_SEIZ"),
  CBVD_POA = "CBVD", CBVD_SQLA = "CBVD"
)
excluded_by <- c(DIAB_UNCX = "DIAB_CX", HTN_UNCX = "HTN_CX", CANCER_SOLID = "CANCER_METS",
  CANCER_NSITU = "CANCER_METS;CANCER_SOLID", LIVER_MLD = "LIVER_SEV", RENLFL_MOD = "RENLFL_SEV")
mdf <- do.call(rbind, lapply(measures, function(m) {
  from <- c(if (m %in% labels) m, names(combined)[vapply(combined, function(x) m %in% x, TRUE)])
  data.frame(
    measure = m,
    title = unname(titles[m]),
    # CBVD has its own AHRQ rule (cbvd): on admission, or a sequela without
    # a CBVD code that was not present on admission.
    poa_required = as.integer(m %in% poa_labels),
    rule = if (m == "CBVD") "cbvd" else "standard",
    maps_from = paste(from, collapse = ";"),
    excluded_by = unname(ifelse(is.na(excluded_by[m]), "", excluded_by[m])),
    w_mortality = as.integer(w[w[, 2] == "mw" & w[, 3] == m, 4]),
    w_readmission = as.integer(w[w[, 2] == "rw" & w[, 3] == m, 4])
  )
}))
stopifnot(all(unique(labels) %in% unlist(strsplit(mdf$maps_from, ";"))))
wcsv(mdf, "elix_ahrq_v2025_measures.csv")

# --- Charlson, Quan 2005 ICD-10 ------------------------------------------
cq <- comorbidity:::.maps$charlson_icd10_quan
wcsv(do.call(rbind, lapply(names(cq), function(n) {
  data.frame(code = cq[[n]], code_type = "icd10", match = "prefix", condition = n)
})), "charlson_quan2005.csv")
cw <- comorbidity:::.weights$charlson_icd10_quan
ctitle <- c(mi = "Myocardial infarction", chf = "Congestive heart failure",
  pvd = "Peripheral vascular disease", cevd = "Cerebrovascular disease", dementia = "Dementia",
  cpd = "Chronic pulmonary disease", rheumd = "Rheumatic disease", pud = "Peptic ulcer disease",
  mld = "Mild liver disease", diab = "Diabetes without chronic complication",
  diabwc = "Diabetes with chronic complication", hp = "Hemiplegia or paraplegia",
  rend = "Renal disease", canc = "Any malignancy, except skin",
  msld = "Moderate or severe liver disease", metacanc = "Metastatic solid tumor", aids = "AIDS/HIV")
cex <- c(diab = "diabwc", mld = "msld", canc = "metacanc")
wcsv(data.frame(condition = names(cw$charlson), title = unname(ctitle[names(cw$charlson)]),
  w_charlson = as.integer(cw$charlson), w_quan2011 = as.integer(cw$quan),
  excluded_by = unname(ifelse(is.na(cex[names(cw$charlson)]), "", cex[names(cw$charlson)]))),
  "charlson_weights.csv")

# --- HFRS, Gilbert 2018 ----------------------------------------------------
py <- readLines(file.path(src, "hfrs_mapping.py"))
start <- grep("^hfrs_mapping = \\{", py)
end <- start + which(grepl("^\\}", py[start:length(py)]))[1] - 1
h <- do.call(rbind, Filter(length, regmatches(py[start:end], regexec('"([A-Z][0-9]{2})":\\s*([0-9.]+)', py[start:end]))))
stopifnot(nrow(h) == 109L, abs(sum(as.numeric(h[, 3])) - 173.2) < 1e-9)
wcsv(data.frame(code = h[, 2], code_type = "icd10", match = "prefix", weight = h[, 3]), "hfrs_gilbert2018.csv")
