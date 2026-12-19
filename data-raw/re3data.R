# The research data repositories registered at re3data.org (#755, #660):
# the list and one record each, from re3data's public interface, written to
# data-raw/repo_tables/re3data.csv. R/repo-registry.R is then generated from
# that table by data-raw/repo_registry.R. Run from the package folder:
#   Rscript data-raw/re3data.R [folder for the raw records] [table]
# One request a second; about an hour for the 3,500 records. The raw records
# are kept in the given folder (default: a folder under tempdir()), so a run
# that stops can go on where it was. With "table" as the second argument
# nothing is fetched: the table is written from the records the folder holds.
suppressMessages(library(httr2))
suppressMessages(library(xml2))
raw_dir <- commandArgs(TRUE)[1]
if (is.na(raw_dir)) raw_dir <- file.path(tempdir(), "re3data")
dir.create(raw_dir, showWarnings = FALSE, recursive = TRUE)
out <- "data-raw/repo_tables/re3data.csv"
base <- "https://www.re3data.org/api/v1/"

ask <- function(path) {
  r <- request(paste0(base, path)) |>
    req_user_agent("metacheck (R package; data-raw/re3data.R)") |>
    req_retry(max_tries = 4, backoff = \(i) 5 * i) |>
    req_error(is_error = \(resp) FALSE) |>
    req_perform()
  if (resp_status(r) != 200) return(NULL)
  resp_body_string(r)
}

# the list: id and name of every repository
list_file <- file.path(raw_dir, "repositories.xml")
if (!file.exists(list_file)) writeLines(ask("repositories"), list_file)
lst <- read_xml(list_file)
ids <- xml_text(xml_find_all(lst, "//repository/id"))
message(length(ids), " repositories listed")

# one record each
fetch <- !identical(commandArgs(TRUE)[2], "table")
for (i in if (fetch) seq_along(ids) else integer(0)) {
  f <- file.path(raw_dir, paste0(ids[[i]], ".xml"))
  if (file.exists(f) && file.size(f) > 0) next
  x <- ask(paste0("repository/", ids[[i]]))
  if (is.null(x)) { message("no answer for ", ids[[i]]); next }
  writeLines(x, f)
  if (i %% 100 == 0) message(i, " of ", length(ids))
  Sys.sleep(1)
}

# the table
field <- function(doc, name, all = FALSE) {
  v <- xml_text(xml_find_all(doc, paste0("//*[local-name()='", name, "']")))
  v <- trimws(v[nzchar(trimws(v))])
  if (all) paste(unique(v), collapse = " | ") else if (length(v)) v[[1]] else NA_character_
}
rows <- lapply(ids, function(id) {
  f <- file.path(raw_dir, paste0(id, ".xml"))
  if (!file.exists(f) || file.size(f) == 0) return(NULL)
  doc <- tryCatch(read_xml(f), error = function(e) NULL)
  if (is.null(doc)) return(NULL)
  data.frame(
    id = id,
    name = field(doc, "repositoryName"),
    additional_names = field(doc, "additionalName", all = TRUE),
    url = field(doc, "repositoryURL"),
    type = field(doc, "type", all = TRUE),
    provider = field(doc, "providerType", all = TRUE),
    upload = field(doc, "dataUploadType", all = TRUE),
    access = field(doc, "dataAccessType", all = TRUE),
    subjects = field(doc, "subject", all = TRUE),
    keywords = field(doc, "keyword", all = TRUE),
    content = field(doc, "contentType", all = TRUE),
    software = field(doc, "softwareName", all = TRUE),
    pid = field(doc, "pidSystem", all = TRUE),
    start = field(doc, "startDate"),
    end = field(doc, "endDate"),
    size = field(doc, "size"),
    institutions = field(doc, "institutionName", all = TRUE),
    countries = field(doc, "institutionCountry", all = TRUE),
    updated = field(doc, "lastUpdate")
  )
})
tbl <- do.call(rbind, rows)
dir.create(dirname(out), showWarnings = FALSE)
write.csv(tbl, out, row.names = FALSE, na = "")
message(nrow(tbl), " records written to ", out)
