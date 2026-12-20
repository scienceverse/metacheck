# Former and later names of journals (see .journal_successions_query() in
# R/db-journals.R for what the list holds and why): the built-in copy that
# ref_accuracy uses when it has no newer one. Built from Wikidata (CC0),
# queried through QLever's copy of Wikidata, which follows Wikidata's edits,
# with the same function the snapshots' databases/publish.R uses for the daily
# copy online.

devtools::load_all(".")

s <- .journal_successions_query(tries = 6)
stopifnot(nrow(s$names) > 40000)
saveRDS(.journal_successions_list(s$names, s$links, Sys.Date()),
        "inst/databases/journal_successions.Rds", compress = "xz")
