# The study registries whose registration numbers prereg_check finds, besides
# the OSF and AsPredicted, which it reads: the WHO's primary clinical trial
# registries, ClinicalTrials.gov, the EU registers, and the registries of
# systematic reviews, the social sciences and animal research. One row per
# form of number, in inst/extdata/prereg_registries.tsv (made by
# data-raw/prereg_registries.R, which describes the columns).

# The table, read once per session
.prereg_registries_cache <- new.env(parent = emptyenv())
.prereg_registries <- function() {
  if (exists("table", envir = .prereg_registries_cache, inherits = FALSE))
    return(get("table", envir = .prereg_registries_cache))
  f <- system.file("extdata", "prereg_registries.tsv", package = "metacheck")
  tbl <- if (nzchar(f)) utils::read.delim(f, colClasses = "character", quote = "", na.strings = "",
                                           encoding = "UTF-8", check.names = FALSE)
         else data.frame(registry = character(0), name = character(0), pattern = character(0),
                         canonical = character(0), context = character(0), example = character(0),
                         url = character(0), read_via = character(0), field = character(0))
  # a number is a whole word: not part of a longer number or name
  tbl$rx <- paste0("(?<![A-Za-z0-9])", tbl$pattern, "(?![A-Za-z0-9])")
  assign("table", tbl, envir = .prereg_registries_cache)
  tbl
}

# The address of the record of each number of a registry row: {id} is the
# number, {digits} its digits, {num} its digits without leading zeros
.prereg_registry_url <- function(template, id) {
  out <- template
  digits <- gsub("[^0-9]", "", id)
  num <- sub("^0+(?=.)", "", digits, perl = TRUE)
  for (k in which(!is.na(template))) {
    out[[k]] <- sub("{id}", id[[k]], out[[k]], fixed = TRUE)
    out[[k]] <- sub("{digits}", digits[[k]], out[[k]], fixed = TRUE)
    out[[k]] <- sub("{num}", num[[k]], out[[k]], fixed = TRUE)
  }
  as.character(out)
}

# The registration numbers in a set of texts (sentences or link addresses):
# one row per number found, with the row of the text it is in
.prereg_numbers_in <- function(text, registries = .prereg_registries()) {
  empty <- data.frame(i = integer(0), pos = integer(0), registry = character(0), id = character(0))
  if (!length(text)) return(empty)
  found <- lapply(seq_len(nrow(registries)), \(r) {
    m <- gregexpr(registries$rx[[r]], text, perl = TRUE)
    hits <- regmatches(text, m)
    n <- lengths(hits)
    if (!sum(n)) return(NULL)
    i <- rep(seq_along(text), n)
    pos <- unlist(lapply(m, \(x) x[x > 0]))
    ctx <- registries$context[[r]]
    keep <- if (is.na(ctx)) rep(TRUE, length(i)) else
      grepl(ctx, text[i], ignore.case = TRUE, perl = TRUE)
    if (!any(keep)) return(NULL)
    data.frame(i = i[keep], pos = pos[keep], registry = registries$registry[[r]],
               id = sub(registries$pattern[[r]], registries$canonical[[r]],
                        unlist(hits)[keep], perl = TRUE))
  })
  out <- do.call(rbind, found)
  if (is.null(out)) return(empty)
  # in the order of the texts, and in a text in the order they are written
  out[order(out$i, out$pos), , drop = FALSE]
}

#' Find Registration Numbers of Study Registries in Papers
#'
#' Finds the registration numbers of clinical trial registries and other study
#' registries in the text and the links of a paper: ClinicalTrials.gov (NCT),
#' ISRCTN, the EU registers (EudraCT, CTIS), the WHO's primary registries
#' (ANZCTR, ChiCTR, DRKS, CTRI, jRCT and UMIN, PACTR, IRCT, the Netherlands
#' Trial Register, ReBEC, CRiS, TCTR and others), PROSPERO and INPLASY for
#' systematic reviews, the AEA RCT Registry, EGAP and RIDIE for the social
#' sciences, and PreclinicalTrials.eu and the Animal Study Registry for animal
#' research. The OSF and AsPredicted have finders of their own
#' ([osf_links()], [aspredicted_links()]).
#'
#' A number whose form alone is too general (an EudraCT number, "NL" and four
#' digits, an EGAP number) is only counted when the sentence or the link also
#' names its registry. The list of registries is in
#' `system.file("extdata", "prereg_registries.tsv", package = "metacheck")`.
#'
#' @param paper a paper object or paperlist object
#'
#' @returns a table with one row per registration number per paper: the
#'   paper_id, the number in its usual form (`id`), the `registry` (a short
#'   key) and its name (`registry_name`), the address of the record (`url`, NA
#'   when it cannot be made from the number), `read_via` (how the record
#'   could be read; metacheck does not read these registries yet), the
#'   `field`, and where the number was found (`source`, "text" or "link",
#'   with its `text_id` and the sentence or link as `text`)
#' @export
#'
#' @examples
#' paper <- test_paper("The trial was registered at ClinicalTrials.gov (NCT01234567).")
#' registration_ids(paper)
registration_ids <- function(paper) {
  if (!.is_paper(paper) && !.is_paper_list(paper))
    stop("paper must be a paper or paperlist object.")
  registries <- .prereg_registries()
  cols <- c("paper_id", "id", "registry", "registry_name", "url", "read_via",
            "field", "source", "text_id", "text")
  empty <- as.data.frame(stats::setNames(rep(list(character(0)), length(cols)), cols))
  empty$text_id <- integer(0)
  if (!nrow(registries)) return(empty)

  # the sentences that may hold a number, found in one search of all forms
  any_rx <- paste(registries$rx, collapse = "|")
  sentences <- text_search(paper, any_rx, return = "sentence", ignore.case = FALSE, perl = TRUE)
  links <- .paper_links(paper)
  where <- data.frame(
    paper_id = c(as.character(sentences$paper_id), as.character(links$paper_id)),
    source = rep(c("text", "link"), c(nrow(sentences), nrow(links))),
    text_id = c(as.integer(sentences$text_id), as.integer(links$text_id)),
    text = c(as.character(sentences$text), as.character(links$href))
  )
  found <- .prereg_numbers_in(where$text, registries)
  if (!nrow(found)) return(empty)

  r <- match(found$registry, registries$registry)
  out <- data.frame(
    paper_id = where$paper_id[found$i],
    id = found$id,
    registry = found$registry,
    registry_name = registries$name[r],
    url = .prereg_registry_url(registries$url[r], found$id),
    read_via = registries$read_via[r],
    field = registries$field[r],
    source = where$source[found$i],
    text_id = where$text_id[found$i],
    text = where$text[found$i]
  )
  # each number once per paper, where it is first found in the text
  out <- out[order(match(out$paper_id, unique(where$paper_id)), out$source != "text", out$text_id), , drop = FALSE]
  out <- out[!duplicated(paste(out$paper_id, out$id)), , drop = FALSE]
  rownames(out) <- NULL
  out
}
