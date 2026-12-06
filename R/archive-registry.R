# The research data repositories registered at re3data.org (#755, #660):
# about 3,500 repositories with their names, abbreviations and web addresses,
# in inst/extdata/repo_registry.tsv (made by data-raw/re3data.R and
# data-raw/repo_registry.R). A paper that names one of them, or links to
# one, shares its data in a repository, also when metacheck cannot read that
# repository: the Protein Data Bank, ClinVar, ProteomeXchange, the Cambridge
# Crystallographic Data Centre, a university's data archive. Before, only a
# repository on open_practices's list of words or one of repo_check's
# finders counted, and a real deposit in any other repository did not.
# The list holds data providers that authors can deposit in (upload open or
# restricted); a source that holds only data of others (a statistical
# office, a national registry) is not on it, so that such data stay
# "third_party" in open_practices. Repositories that another finder reads
# (Zenodo, the OSF, Figshare, the Dataverse, DSpace and EPrints installations,
# GEO, ...) are left off the list, and a link found by another finder is not
# listed again (.repository_links()).

# The table, read once per session: id, name, host (without "www."), path
# (the part of the address after the host when the repository is a part of a
# site, else NA), names (the forms that count in a sentence, "|"-separated),
# access ("open", "restricted", ... as re3data gives them, "|"-separated)
.repo_registry_cache <- new.env(parent = emptyenv())
.repo_registry <- function() {
  if (exists("table", envir = .repo_registry_cache, inherits = FALSE))
    return(get("table", envir = .repo_registry_cache))
  f <- system.file("extdata", "repo_registry.tsv", package = "metacheck")
  tbl <- if (nzchar(f)) utils::read.delim(f, colClasses = "character", quote = "", na.strings = "",
                                           encoding = "UTF-8", check.names = FALSE)
         else data.frame(id = character(0), name = character(0), host = character(0),
                         path = character(0), names = character(0), access = character(0))
  assign("table", tbl, envir = .repo_registry_cache)
  tbl
}

# The registry rows whose address each link is on: the host itself or a
# subdomain of it ("files.pdbe.org" for "pdbe.org"), and, when the
# repository is a part of a site, under its path. Returns the row index per
# link, NA when none.
.registry_match_hosts <- function(href, registry = .repo_registry()) {
  out <- rep(NA_integer_, length(href))
  if (!length(href) || !nrow(registry)) return(out)
  host <- tolower(sub("^www\\.", "", sub("^(?:https?://)?([^/?#]+).*$", "\\1", href, perl = TRUE)))
  rest <- tolower(sub("^(?:https?://)?[^/?#]+", "", href, perl = TRUE))
  rest <- sub("/+$", "", rest)
  for (i in seq_along(href)) {
    if (is.na(href[[i]]) || !nzchar(host[[i]])) next
    k <- which(registry$host == host[[i]] | endsWith(host[[i]], paste0(".", registry$host)))
    if (!length(k)) next
    with_path <- !is.na(registry$path[k])
    ok <- !with_path | startsWith(paste0(rest[[i]], "/"), paste0(tolower(registry$path[k]), "/"))
    k <- k[ok]
    if (!length(k)) next
    # the most specific entry: a path over the whole host, a longer host over
    # a shorter one
    k <- k[order(-nchar(ifelse(is.na(registry$path[k]), "", registry$path[k])), -nchar(registry$host[k]))]
    out[[i]] <- k[[1]]
  }
  out
}

# The names as a word index: each name split into its words (small letters
# for a name of several words, which is matched whatever its capitals,
# "protein data bank"; capitals kept for an abbreviation, "PDB" and not
# "pdb"). A sentence is a candidate for a name only when it holds every word
# of the name, which few sentences do; the name is then matched on those
# sentences alone, as whole words in their order. Returns a list(names, rows,
# abbr, words, rx): the names, their registry rows, whether each is an
# abbreviation, the words of each and the expression that confirms it.
.registry_names_index <- function(registry = .repo_registry()) {
  if (exists("names_rx", envir = .repo_registry_cache, inherits = FALSE))
    return(get("names_rx", envir = .repo_registry_cache))
  nm <- strsplit(registry$names %||% character(0), "|", fixed = TRUE)
  rows <- rep(seq_len(nrow(registry)), lengths(nm))
  nm <- unlist(nm)
  keep <- !is.na(nm) & nzchar(nm)
  nm <- nm[keep]; rows <- rows[keep]
  esc <- function(x) gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", x)
  abbr <- !grepl(" ", nm, fixed = TRUE)
  words <- .registry_words(ifelse(abbr, nm, tolower(nm)))
  rx <- paste0("(?", ifelse(abbr, "-i", "i"), ":\\b", esc(nm), "\\b)")
  out <- list(names = nm, rows = rows, abbr = abbr, words = words, rx = rx)
  assign("names_rx", out, envir = .repo_registry_cache)
  out
}

# The distinct words of each text (letters and digits; case as given)
.registry_words <- function(text) {
  lapply(strsplit(text, "[^[:alnum:]]+"), function(w) unique(w[nzchar(w)]))
}

# The registry row each text names: a data frame (k = text index, row, name);
# a text that names several repositories gives several rows. A name that is a
# part of a longer matched name of another repository in the same text
# ("Data Bank" in "Protein Data Bank") does not count.
.registry_match_names <- function(text, registry = .repo_registry()) {
  none <- data.frame(k = integer(0), row = integer(0), name = character(0))
  if (!length(text) || !nrow(registry)) return(none)
  ix <- .registry_names_index(registry)
  if (!length(ix$names)) return(none)
  # the candidates: text k holds every word of name i. Words of the texts in
  # small letters match the words of the names of several words; words with
  # their case match the abbreviations
  all_words <- unlist(ix$words, use.names = FALSE)
  by_word <- split(rep(seq_along(ix$names), lengths(ix$words)), factor(all_words, levels = unique(all_words)))
  n_words <- lengths(ix$words)
  # every (text, name) pair with a word in common, then the pairs where the
  # count of words in common is the count of words of the name. The texts are
  # split into words once; the words in small letters go with the names of
  # several words, the words as written with the abbreviations
  n_names <- length(ix$names)
  cand <- function(k, w, abbr) {
    keep <- w %in% names(by_word)
    k <- k[keep]; w <- w[keep]
    if (!length(k)) return(NULL)
    i <- by_word[w]
    k <- rep(k, lengths(i)); i <- unlist(i, use.names = FALSE)
    keep <- ix$abbr[i] == abbr
    k <- k[keep]; i <- i[keep]
    if (!length(k)) return(NULL)
    key <- k * (n_names + 1) + i
    u <- !duplicated(key)
    cnt <- tabulate(match(key, key[u]), nbins = sum(u))
    full <- cnt == n_words[i[u]]
    data.frame(k = k[u][full], i = i[u][full])
  }
  words <- .registry_words(text)
  k <- rep(seq_along(words), lengths(words))
  w <- unlist(words, use.names = FALSE)
  low <- tolower(w)
  # "Data" and "data" in one text are one word in small letters
  wid <- match(low, unique(low))
  once <- !duplicated(k * (max(wid) + 1) + wid)
  pairs <- rbind(cand(k[once], low[once], FALSE), cand(k, w, TRUE))
  if (is.null(pairs) || !nrow(pairs)) return(none)
  # the words in their order, as whole words
  # (a name of several words followed by a further capitalised word is a
  # longer name of something else: "NCBI Gene Expression Omnibus",
  # "Encyclopedia of Life Sciences")
  ok <- vapply(seq_len(nrow(pairs)), function(j) {
    rx <- ix$rx[[pairs$i[[j]]]]; s <- text[[pairs$k[[j]]]]
    grepl(rx, s, perl = TRUE) &&
      (ix$abbr[[pairs$i[[j]]]] || !grepl(paste0(rx, "\\s+[A-Z][a-z]+"), s, perl = TRUE))
  }, logical(1))
  pairs <- pairs[ok, , drop = FALSE]
  if (!nrow(pairs)) return(none)
  out <- data.frame(k = pairs$k, row = ix$rows[pairs$i], name = ix$names[pairs$i])
  # a name inside a longer matched name of the same text, of another row
  drop <- vapply(seq_len(nrow(out)), function(j) {
    same <- out$k == out$k[[j]] & out$row != out$row[[j]]
    any(nchar(out$name[same]) > nchar(out$name[[j]]) &
          grepl(paste0("\\b", gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", out$name[[j]]), "\\b"),
                out$name[same], ignore.case = TRUE, perl = TRUE))
  }, logical(1))
  out <- out[!drop, , drop = FALSE]
  out <- out[order(out$k), , drop = FALSE]
  out <- out[!duplicated(out[c("k", "row")]), , drop = FALSE]
  rownames(out) <- NULL
  out
}

# The data were put in a named repository, or a reader fetches them there:
# "deposited in", "are available at", "can be found in the ... under
# accession". Not "data from X" or "obtained from X", which is use of X's
# data (#755).
.registry_deposit_rx <- paste0(
  "\\bdeposit|\\b(submitted|uploaded|added|contributed) to\\b",
  "|\\b(available|accessible|archived|stored|hosted|released|published|found)",
  "\\s+(freely |publicly |openly )?(in|at|on|through|via|from|with)\\b",
  "|\\b(are|is|were) (held |stored |archived )?(in|at|on|with) the\\b|\\baccession\\b")

# Which rows of a text table (with paper_id and section_id) are in a section
# other than the references, acknowledgements and funding; TRUE when the paper
# does not say
.registry_text_kept <- function(tx, paper) {
  if (!nrow(tx) || !"section_id" %in% names(tx)) return(rep(TRUE, nrow(tx)))
  se <- tryCatch(paper_table(paper, "section", cols = c("section_id", "section_type")), error = function(e) NULL)
  if (!is.data.frame(se) || !all(c("section_id", "section_type") %in% names(se))) return(rep(TRUE, nrow(tx)))
  if (!"paper_id" %in% names(se)) se$paper_id <- rep(tx$paper_id[[1]], nrow(se))
  type <- se$section_type[match(paste(tx$paper_id, tx$section_id), paste(se$paper_id, se$section_id))]
  !type %in% c("references", "acknowledgement", "acknowledgements", "funding")
}

#' Find links to, and names of, the repositories registered at re3data
#'
#' The research data repositories registered at re3data.org that metacheck
#' does not read with a finder of its own: a link on one of their web
#' addresses, or a sentence that names one (its name, or an abbreviation of
#' four letters or more written with its capitals), is a deposit in a
#' repository. Such a deposit is listed, not read: `repo_check` names the
#' repository and says that it cannot check it, and `open_practices` counts
#' the sentence as sharing in a repository. The list (see
#' `inst/extdata/repo_registry.tsv`) holds repositories that authors can
#' deposit in; a repository another finder reads is not on it.
#'
#' @param paper a paper object or paperlist object
#'
#' @returns a data frame with a row for each repository a paper links to or
#'   names: `paper_id`, `href` (the link, or the repository's address when
#'   only its name is given), `repo_type` ("registry"), `registry_id` (the
#'   re3data id), `registry_name`, `access` (re3data's data access types,
#'   "|"-separated), `named` (TRUE when found by name alone), `link` (as the
#'   paper writes it, NA when named) and `text_id`
#' @export
#'
#' @examples
#' paper <- test_paper(text = "Atomic coordinates have been deposited in the Protein Data Bank.")
#' registry_links(paper)
registry_links <- function(paper) {
  none <- data.frame(paper_id = character(0), href = character(0), repo_type = character(0),
                     registry_id = character(0), registry_name = character(0), access = character(0),
                     named = logical(0), link = character(0), text_id = integer(0))
  reg <- .repo_registry()
  if (!nrow(reg)) return(none)
  ids <- paper_id(paper)
  # links, by their address
  links <- .paper_links(paper)
  if (!"paper_id" %in% names(links)) links$paper_id <- rep(ids[1] %||% NA_character_, nrow(links))
  if (!"text_id" %in% names(links)) links$text_id <- rep(NA_integer_, nrow(links))
  k <- .registry_match_hosts(links$href, reg)
  by_link <- if (any(!is.na(k))) data.frame(
    paper_id = as.character(links$paper_id[!is.na(k)]), href = sub("[.,;:]+$", "", links$href[!is.na(k)]),
    row = k[!is.na(k)], named = FALSE, link = links$href[!is.na(k)], text_id = as.integer(links$text_id[!is.na(k)]))
    else NULL
  # names, in the sentences
  # names, in the sentences of the text, not of the references,
  # acknowledgements or funding (a paper cited or a funder is no deposit), and
  # only where the sentence puts the data in the repository or has a reader
  # fetch them there (.registry_deposit_rx): "data from OpenStreetMap" and
  # "cells were obtained from ATCC" are use of what the repository holds
  tx <- paper_table(paper, "text", cols = c("text", "text_id", "section_id"))
  if (!"paper_id" %in% names(tx)) tx$paper_id <- rep(ids[1] %||% NA_character_, nrow(tx))
  tx <- tx[.registry_text_kept(tx, paper), , drop = FALSE]
  tx <- tx[grepl(.registry_deposit_rx, tx$text, ignore.case = TRUE, perl = TRUE), , drop = FALSE]
  hits <- .registry_match_names(tx$text, reg)
  by_name <- if (nrow(hits)) data.frame(
    paper_id = as.character(tx$paper_id[hits$k]), href = reg$url[hits$row], row = hits$row,
    named = TRUE, link = NA_character_, text_id = as.integer(tx$text_id[hits$k]))
    else NULL
  out <- rbind(by_link, by_name)
  if (is.null(out) || !nrow(out)) return(none)
  # one row per paper and repository: a link before a name, and the first of
  # each; papers in their order, sentences in theirs
  out <- out[order(match(out$paper_id, ids), out$named, out$text_id), , drop = FALSE]
  out <- out[!duplicated(out[c("paper_id", "row")]), , drop = FALSE]
  res <- data.frame(paper_id = out$paper_id, href = out$href, repo_type = "registry",
                    registry_id = reg$id[out$row], registry_name = reg$name[out$row],
                    access = reg$access[out$row], named = out$named, link = out$link,
                    text_id = out$text_id)
  rownames(res) <- NULL
  res
}
