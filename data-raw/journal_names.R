# Journal names that look like conferences (see .journal_names_query() in
# R/db-journals.R for what the list holds and why): the built-in copy that
# ref_accuracy uses when it has no newer one. Built from the English names of
# the Wikidata items that have an ISSN (CC0), queried through QLever's copy of
# Wikidata, with the same function the snapshots' databases/publish.R uses for
# the daily copy online.

devtools::load_all(".")

titles <- .journal_names_query(tries = 6)
stopifnot(length(titles) > 10000)
saveRDS(.journal_names_list(titles, Sys.Date()), "inst/databases/journal_names.Rds", compress = "xz")
