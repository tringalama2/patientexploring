# Synthetic data for the tests: one tiny generated export per test session,
# in a temp folder whose name has a space and a non-ASCII character (spike
# review focus 5: "~/OneDrive - UCSF/PEDB exports/" style paths).
withr::with_envvar(
  c(PE_REPO_ROOT = pe_repo_root()),
  source(file.path(pe_repo_root(), "tools", "synth", "generate.R"), local = TRUE)
)

.synth_cache <- new.env()

pe_test_dir <- function() {
  if (is.null(.synth_cache$dir)) {
    d <- file.path(tempdir(), "pe data \u00e9 tiny")
    unlink(d, recursive = TRUE)
    dir.create(d)
    synth_generate(d, n_patients = 2000, seed = 42, profile = "light")
    .synth_cache$dir <- d
  }
  .synth_cache$dir
}
pe_test_manifest <- function() jsonlite::read_json(file.path(pe_test_dir(), "manifest.json"))
pe_test_con <- function() pe_build_db(pe_test_dir())
