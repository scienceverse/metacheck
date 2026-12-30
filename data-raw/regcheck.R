# Copies RegCheck's own code into inst/regcheck/backend/, for the local RegCheck
# server (see ?regcheck_start_local). Run it by hand, from the package folder,
# to take up a newer version of RegCheck; then build the server and run a
# comparison, because RegCheck may have changed the functions that
# inst/regcheck/local_server.py calls.
#
# RegCheck, https://github.com/JamieCummins/regcheck, is the work of Jamie
# Cummins and others (AGPL-3.0; see inst/COPYRIGHTS). Its files are copied
# without any change. The commit they come from is kept in
# inst/regcheck/UPSTREAM.
#
# Taken: only the files that a comparison needs. Left out: the website, the
# accounts, the database, the queue and the storage in the cloud.
# metacheck's own files are local_server.py, requirements.txt, Dockerfile and
# docker-compose.yml.

repo <- "JamieCummins/regcheck"
sha <- jsonlite::fromJSON(sprintf("https://api.github.com/repos/%s/commits/HEAD", repo))$sha

services <- c(
  "__init__", "comparisons", "cost_tracking", "ctis", "dimensions", "documents",
  "embeddings", "eudract", "evidence", "ictrp", "isrctn", "llm", "pdf_parsers",
  "registries", "registry_versions", "report_artifacts", "rr_alignment",
  "saved_registration", "study_labels", "text_normalize", "trials"
)
files <- c(
  "LICENSE",
  "backend/__init__.py",
  "backend/core/__init__.py",
  "backend/core/logging.py",
  "backend/core/storage.py",
  "backend/data/discipline_dimensions.json",
  sprintf("backend/services/%s.py", services)
)

to <- file.path("inst", "regcheck")
unlink(file.path(to, "backend"), recursive = TRUE)
for (f in files) {
  dir.create(dirname(file.path(to, f)), recursive = TRUE, showWarnings = FALSE)
  utils::download.file(
    sprintf("https://raw.githubusercontent.com/%s/%s/%s", repo, sha, f),
    file.path(to, f), quiet = TRUE, mode = "wb"
  )
}
writeLines(c(
  paste0("repository: https://github.com/", repo),
  paste0("commit: ", sha),
  paste0("copied: ", Sys.Date())
), file.path(to, "UPSTREAM"))
