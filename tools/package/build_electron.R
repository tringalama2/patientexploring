# Package the app as a desktop app with shinyelectron (spike Task 6, then v1
# milestone 4),
# "bundled" runtime strategy (dev-environment 3.1, Option A).
#
# Why "bundled": it ships a portable R inside the app, so residents need no R
# install and no admin rights. shinyelectron's default, "shinylive", runs R
# as WebAssembly in the browser, which the design spec (section 5) rules out
# because WebAssembly caps memory at 4 GB.
#
# Usage (from the repo root, on the OS you're building for; needs Node.js >= 22):
#   Rscript tools/package/build_electron.R [--out dist] [--platform mac|win] [--arch arm64|x64]
#
# What it does:
#   1. stages the app (inst/app/app.R) in <out>/app-src/,
#      because shinyelectron copies everything in the app folder into the app;
#   2. writes _shinyelectron.yml there: bundled strategy, the app's CRAN
#      packages, and this repo as a local package (installed from source into
#      the bundled R library);
#   3. calls shinyelectron::export() and prints where the installer is.

# The portable R download is ~85 MB, and R gives up on any download after 60 s
# by default, which a home connection can hit. Allow 30 minutes.
options(timeout = max(1800, getOption("timeout")))

args <- commandArgs(trailingOnly = TRUE)
get_arg <- function(flag, default = NULL) {
  i <- match(flag, args)
  if (is.na(i)) default else args[i + 1]
}
out <- normalizePath(get_arg("--out", "dist"), winslash = "/", mustWork = FALSE)
platform <- get_arg("--platform", NULL)
arch <- get_arg("--arch", NULL)

root <- normalizePath(".", winslash = "/")
stopifnot(file.exists(file.path(root, "DESCRIPTION")), file.exists(file.path(root, "inst", "app", "app.R")))
version <- read.dcf(file.path(root, "DESCRIPTION"), fields = "Version")[1, 1]

app_src <- file.path(out, "app-src")
unlink(app_src, recursive = TRUE)
dir.create(app_src, recursive = TRUE)
file.copy(file.path(root, "inst", "app", "app.R"), app_src)

# Packages the app needs at run time (besides patientexploring itself).
# Listed explicitly (auto_detect off) so the bundle holds exactly these.
# Every Imports package of patientexploring, so the bundled library can load it.
imports <- read.dcf(file.path(root, "DESCRIPTION"), fields = "Imports")[1, 1]
imports <- trimws(sub("\\(.*", "", strsplit(imports, ",")[[1]]))
base_pkgs <- rownames(installed.packages(priority = "base"))
pkgs <- setdiff(imports[nzchar(imports)], base_pkgs)

yml <- c(
  "app:",
  '  name: "PatientExploring"',
  '  slug: "patientexploring"',
  sprintf('  version: "%s"', sub("\\.9000$", "", version)),
  '  description: "Local, no-code research questions from PatientExploreR exports "',
  "build:",
  '  runtime_strategy: "bundled"',
  "dependencies:",
  "  auto_detect: false",
  "  r:",
  "    packages:",
  paste0('      - "', pkgs, '"'),
  "    repos:",
  '      - "https://cloud.r-project.org"',
  "    local_packages:",
  sprintf('      - "%s"', root)
)
writeLines(yml, file.path(app_src, "_shinyelectron.yml"))

cat("Staged app in ", app_src, "\n", sep = "")
t0 <- Sys.time()
res <- shinyelectron::export(
  appdir = app_src,
  destdir = file.path(out, "electron"),
  app_name = "PatientExploring",
  runtime_strategy = "bundled",
  platform = platform,
  arch = arch,
  overwrite = TRUE,
  build = TRUE,
  verbose = TRUE
)
secs <- as.numeric(difftime(Sys.time(), t0, units = "secs"))

installers <- list.files(file.path(out, "electron", "electron-app", "dist"),
  pattern = "\\.(dmg|exe|AppImage)$", full.names = TRUE
)
cat(sprintf("\nBuild took %.0f s. Installers:\n", secs))
for (f in installers) cat(sprintf("  %s  (%.0f MB)\n", f, file.size(f) / 1024^2))
if (length(installers) == 0L) {
  cat("No installer found under ", file.path(out, "electron"), "\n", sep = "")
  quit(status = 1L, save = "no")
}
