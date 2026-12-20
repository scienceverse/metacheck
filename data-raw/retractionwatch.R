## code to prepare the built-in `retractionwatch` table
##
## Crossref's Retraction Watch file on GitLab, at its last commit, summarised
## by .rw_summarise() into one row per DOI: the same function and the same
## file that retractionwatch() uses when it finds a newer copy online, and that
## the snapshots' databases/publish.R uses for metacheck's daily summary. The
## table's date is the day of that commit.

devtools::load_all(".")

src <- Filter(\(s) s$kind == "gitlab", .rw_sources())[[1]]
retractionwatch <- .rw_from_gitlab(src$url, src$api, current = NULL)
stopifnot(is.data.frame(retractionwatch), nrow(retractionwatch) > 60000)

dplyr::count(retractionwatch, retractionwatch, sort = TRUE) |> head(10)
attributes(retractionwatch)[c("date", "source", "source_sha256")]

saveRDS(retractionwatch, "inst/databases/retractionwatch.Rds", compress = "xz")
