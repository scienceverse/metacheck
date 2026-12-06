# A small list of the repositories registered at re3data.org, of the shape of
# inst/extdata/repo_registry.tsv (#755, #660), put in place of the real one
# until the test ends, so that the tests do not change when the list is
# refreshed. Returns the list.
local_registry <- function(env = parent.frame()) {
  tbl <- data.frame(
    id = c("r3d1", "r3d2", "r3d3", "r3d4"),
    name = c("RCSB Protein Data Bank", "Cambridge Structural Database", "UK Data Service", "Example Service"),
    url = c("https://www.rcsb.org/", "https://www.ccdc.cam.ac.uk/solutions/software/csd/",
            "https://ukdataservice.ac.uk/", "https://www.example.edu/data"),
    host = c("rcsb.org", "ccdc.cam.ac.uk", "ukdataservice.ac.uk", "example.edu"),
    path = c(NA, "/solutions/software/csd", NA, "/data"),
    names = c("RCSB Protein Data Bank|Protein Data Bank|RCSB PDB", "Cambridge Structural Database|CCDC",
              "UK Data Service|UKDS", ""),
    access = c("open", "open|restricted", "restricted", "open"), type = "disciplinary")
  cache <- metacheck:::.repo_registry_cache
  old_tbl <- cache$table
  old_rx <- cache$names_rx
  assign("table", tbl, envir = cache)
  if (exists("names_rx", envir = cache, inherits = FALSE)) rm("names_rx", envir = cache)
  withr::defer({
    if (is.null(old_tbl)) rm("table", envir = cache) else assign("table", old_tbl, envir = cache)
    if (exists("names_rx", envir = cache, inherits = FALSE)) rm("names_rx", envir = cache)
    if (!is.null(old_rx)) assign("names_rx", old_rx, envir = cache)
  }, envir = env)
  tbl
}
