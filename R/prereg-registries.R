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
                         url = character(0), read_via = character(0), field = character(0),
                         kind = character(0), pad = character(0))
  # a number is a whole word: not part of a longer number or name
  tbl$rx <- paste0("(?<![A-Za-z0-9])", tbl$pattern, "(?![A-Za-z0-9])")
  # what a sentence must hold to be looked at: the number, or for a record
  # link its host (the pattern up to the first "/"), which is much faster to
  # search all sentences for than the whole address
  link <- tbl$kind %in% "link"
  tbl$prefilter <- tbl$rx
  tbl$prefilter[link] <- sub("/.*$", "", sub("^\\(\\?i:", "", tbl$pattern[link]))
  # a record link is matched with its scheme and subdomains, so the address
  # found in a sentence is the whole address
  tbl$rx[link] <- paste0("(?<![A-Za-z0-9])(?i:(?:https?://)?(?:[a-z0-9-]+\\.)*)", tbl$pattern[link],
                         "(?![A-Za-z0-9])")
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
  empty <- data.frame(i = integer(0), pos = integer(0), registry = character(0), id = character(0),
                      match = character(0))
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
    m <- unlist(hits)[keep]
    # the id from the number itself, without the scheme and host a record
    # link is matched with
    core <- regmatches(m, regexpr(registries$pattern[[r]], m, perl = TRUE))
    id <- sub(registries$pattern[[r]], registries$canonical[[r]], core, perl = TRUE)
    # the digits of the id to a fixed width (a record link's "trials/1234"
    # as the AEA's "AEARCTR-0001234")
    pad <- suppressWarnings(as.integer(registries$pad[[r]]))
    if (!is.na(pad)) {
      d <- sub("^.*?(\\d+)$", "\\1", id, perl = TRUE)
      id <- paste0(substr(id, 1, nchar(id) - nchar(d)),
                   formatC(as.numeric(d), width = pad, flag = "0", format = "d"))
    }
    data.frame(i = i[keep], pos = pos[keep], registry = registries$registry[[r]], id = id, match = m)
  })
  out <- do.call(rbind, found)
  if (is.null(out)) return(empty)
  # in the order of the texts, and in a text in the order they are written
  out[order(out$i, out$pos), , drop = FALSE]
}

# Whether a number is the paper's own registration or a trial it mentions
# ("a previous phase II trial (NCT02735291)", a review's list of trials): the
# sentence speaks of registration (registered, registry, identifier, trial
# number, protocol) or describes the paper's own study ("We conducted a ...
# trial"), is in a section on registration, or holds little besides the number
# and its registry ("ClinicalTrials.gov, number NCT04939922."). Checked on PLOS
# Medicine, BMC Medicine and medRxiv papers (2,625 papers, 808 numbers).
.prereg_role <- function(sentence, header, match) {
  says <- grepl("regist|identifier|trial (number|no\\b|id\\b)|\\bprotocol\\b|\\bUTN\\b",
                sentence, ignore.case = TRUE, perl = TRUE)
  # the paper describes its own study: "We conducted a ... trial (ACTRN...)",
  # "this review (PROSPERO CRD...)"
  own <- grepl(paste0("\\bwe (conducted|performed|carried out|ran|designed|did|undertook)\\b|",
                      "\\b(this|the present|the current|our) (\\w+ ){0,3}(study|trial|review|meta-analysis)\\b"),
               sentence, ignore.case = TRUE, perl = TRUE)
  says <- says | own
  in_section <- grepl("regist", header %||% NA_character_, ignore.case = TRUE) %in% TRUE
  # what is left without addresses, the number and the registry's words
  rest <- gsub("(?:https?://|www\\.)\\S+", " ", sentence, perl = TRUE)
  rest <- mapply(\(s, m) gsub(m, " ", s, fixed = TRUE), rest, match, USE.NAMES = FALSE)
  rest <- gsub("\\b(clinicaltrials|gov|number|no|id|registry|register|trial|trials|clinical|the|and|at|in|with|on|of)\\b",
               " ", tolower(rest), perl = TRUE)
  n_words <- lengths(regmatches(rest, gregexpr("[a-z]{2,}", rest)))
  ifelse(says | in_section | n_words <= 3, "registration", "mentioned")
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
#'   when it cannot be made from the number), `read_via` (the reader
#'   metacheck uses for the record, such as "ctgov" for [ctgov_info()]; "none"
#'   when it has none), the `field`, the `role` ("registration" when a
#'   sentence it is in speaks of
#'   registration or holds little besides the number, so that it is the
#'   paper's own registration; "mentioned" for a trial the paper only names,
#'   such as an earlier trial or the trials of a review), and where the number
#'   was first found (`source`, "text" or "link", with its `text_id` and the
#'   sentence as `text`)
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
            "field", "role", "source", "text_id", "text")
  empty <- as.data.frame(stats::setNames(rep(list(character(0)), length(cols)), cols))
  empty$text_id <- integer(0)
  if (!nrow(registries)) return(empty)

  # the sentences that may hold a number, found in one search of all forms of
  # number (with case) and one of the hosts of record links (without case):
  # in one search, the parts without case made it four times slower
  link <- registries$kind %in% "link"
  sentences <- text_search(paper, paste(registries$prefilter[!link], collapse = "|"),
                           return = "sentence", ignore.case = FALSE, perl = TRUE)
  if (any(link)) {
    hosts <- text_search(paper, paste(unique(registries$prefilter[link]), collapse = "|"),
                         return = "sentence", ignore.case = TRUE, perl = TRUE)
    sentences <- rbind(sentences, hosts[!paste(hosts$paper_id, hosts$text_id) %in%
                                          paste(sentences$paper_id, sentences$text_id), , drop = FALSE])
  }
  links <- .paper_links(paper)
  where <- data.frame(
    paper_id = c(as.character(sentences$paper_id), as.character(links$paper_id)),
    source = rep(c("text", "link"), c(nrow(sentences), nrow(links))),
    text_id = c(as.integer(sentences$text_id), as.integer(links$text_id)),
    text = c(as.character(sentences$text), as.character(links$href)),
    header = c(as.character(sentences$header %||% rep(NA_character_, nrow(sentences))),
               rep(NA_character_, nrow(links)))
  )
  found <- .prereg_numbers_in(where$text, registries)
  if (!nrow(found)) return(empty)

  # the sentence each number is in: for a link, the sentence that holds it
  sentence <- where$text[found$i]
  in_link <- where$source[found$i] == "link"
  if (any(in_link)) {
    txt <- paper_table(paper, "text", c("text", "text_id"))
    k <- match(paste(where$paper_id[found$i][in_link], where$text_id[found$i][in_link]),
               paste(txt$paper_id, txt$text_id))
    sentence[in_link] <- ifelse(is.na(k), sentence[in_link], as.character(txt$text[k]))
  }
  role <- .prereg_role(sentence, where$header[found$i], found$match)

  r <- match(found$registry, registries$registry)
  url <- .prereg_registry_url(registries$url[r], found$id)
  # a record link: the address itself
  own <- url %in% "{match}"
  url[own] <- sub("^(?!https?://)", "https://", found$match[own], perl = TRUE)
  out <- data.frame(
    paper_id = where$paper_id[found$i],
    id = found$id,
    # the registry, without "_record" / "_search" of a record link's row
    registry = sub("_(record|search)$", "", found$registry),
    registry_name = registries$name[r],
    url = url,
    read_via = registries$read_via[r],
    field = registries$field[r],
    role = role,
    source = where$source[found$i],
    text_id = where$text_id[found$i],
    text = sentence
  )
  # a link to a PROSPERO record by its record number ("PROSPERO record
  # 89581") is the same registration as its CRD number (CRD42018089581)
  # when the paper gives both
  pr <- which(out$registry %in% "prospero")
  if (length(pr) > 1) {
    pkey <- paste(out$paper_id[pr], .prospero_key(out$id[pr]))
    crd <- grepl("^CRD", out$id[pr])
    same <- !crd & pkey %in% pkey[crd]
    if (any(same)) {
      to <- pr[crd][match(pkey[same], pkey[crd])]
      out$id[pr[same]] <- out$id[to]
      out$url[pr[same]] <- out$url[to]
    }
  }
  # each number once per paper, where it is first found in the text; it is
  # the paper's registration when any of the sentences it is in says so
  key <- paste(out$paper_id, out$id)
  is_reg <- tapply(out$role == "registration", key, any)
  out$role <- ifelse(as.vector(is_reg[key]), "registration", "mentioned")
  out <- out[order(match(out$paper_id, unique(where$paper_id)), out$source != "text", out$text_id), , drop = FALSE]
  out <- out[!duplicated(paste(out$paper_id, out$id)), , drop = FALSE]
  rownames(out) <- NULL
  out
}
