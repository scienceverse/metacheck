## code to prepare `retractionwatch` dataset goes here

devtools::load_all(".")

# download newest RW update
options(timeout=300)
tmp <- tempfile(fileext = ".csv")
url <- paste0("https://api.labs.crossref.org/data/retractionwatch?", email())
# when Crossref has retired the Labs API, use its copy on GitLab (#305):
# url <- "https://gitlab.com/crossref/retraction-watch-data/-/raw/main/retraction_watch.csv"
download.file(url, destfile = tmp)

# tmp <- "../retractions.csv"

# the same summary as rw_update(): one row per DOI, with the natures of its
# notes and the date of each (#716)
retractionwatch <- .rw_summarise(utils::read.csv(tmp))

dplyr::count(retractionwatch, retractionwatch)

attr(retractionwatch, "date") <- Sys.Date()

#usethis::use_data(retractionwatch, overwrite = TRUE, compress = "xz")

saveRDS(retractionwatch, "inst/databases/retractionwatch.Rds", compress = "xz")
