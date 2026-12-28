#' The study each section of a paper belongs to
#'
#' Papers that report several studies give each study its own sections
#' ("Study 1", "Experiment 2: ...", "Method (Study 3)"). This function reads the
#' section headers in the order of the paper and gives every section the code
#' of the study it belongs to, in the codes of [data_study_roster()] (`ex1`,
#' `ex2a`, `pilot1`), or `NA` when the section belongs to the paper as a whole
#' (introduction, general discussion, references).
#'
#' A header that names a study starts that study, and the sections after it
#' belong to it until another study starts or a header for the whole paper
#' follows ("General Discussion", "Overview of the studies", "Internal
#' meta-analysis", the references and the statements at the end). After the
#' last study, a second discussion or a conclusion is for the whole paper. A
#' header that only refers to a study ("Differences from Experiment 1",
#' "Comparison of Study 1 and Study 2") starts nothing. When no header names a
#' study but the text names two or more, a paragraph that opens with the name
#' of a study ("Experiment 2. Participants were ...") starts that study.
#'
#' @param paper a paper object
#'
#' @returns a data frame with one row per section: `section_id`, `header`,
#'   `study` (the code, several codes joined by `+` for a section that reports
#'   studies together, or `NA`) and `how` (`header`: the header names the
#'   study; `inherit`: the section follows such a header; `text`: a paragraph
#'   names the study; `general`: a header for the whole paper; `before`: before
#'   the first study; `between`: after the discussion of one study and before
#'   the next study; `implied`: the first study, which has no header of its own, before
#'   the header of the second; `none`: the paper has no separate studies)
#' @export
#' @keywords internal
#' @examples
#' study_sections(demopaper())
study_sections <- function(paper) {
  none <- data.frame(section_id = integer(0), header = character(0),
                     study = character(0), how = character(0))
  if (!.is_paper(paper)) return(none)
  sec <- paper$section
  if (is.null(sec) || !nrow(sec)) return(none)
  header <- as.character(sec$header)
  header[is.na(header)] <- ""
  type <- if ("section_type" %in% names(sec)) as.character(sec$section_type) else rep(NA_character_, nrow(sec))
  type[is.na(type)] <- ""
  n <- nrow(sec)

  named <- lapply(header, .study_header_code)
  word <- vapply(named, function(x) if (length(x)) attr(x, "word") else "", character(1))
  # a paper that numbers studies and, inside them, experiments (or the other
  # way round): the word that comes first names the studies
  if (all(c("study", "experiment") %in% word)) {
    outer <- word[word %in% c("study", "experiment")][1]
    named[word %in% setdiff(c("study", "experiment"), outer)] <- list(character(0))
  }
  numbered <- any(word %in% c("study", "experiment"))
  named <- lapply(named, as.character)
  # a header in the end matter (an appendix) starts no study
  named[type %in% .study_end_types()] <- list(character(0))
  # studies with a name in place of a number ("Behavioral Experiment",
  # "Registered Study"): two or more such headers, in a paper without
  # numbered studies, are the studies in their order
  if (!numbered) {
    by_name <- .study_header_name(header) & !type %in% .study_end_types() & lengths(named) == 0
    names_seen <- unique(tolower(.study_header_clean(header[by_name])))
    # each name once: names that come back are parts of one study ("Lab
    # experiment" and "Web experiment" under each step of the method)
    if (length(names_seen) >= 2 && !anyDuplicated(tolower(.study_header_clean(header[by_name])))) {
      named[by_name] <- as.list(paste0("ex", match(tolower(.study_header_clean(header[by_name])), names_seen)))
      word[by_name] <- "name"
    }
  }
  # a pilot, a pretest or a main study is a study of its own only in a paper
  # with two or more studies; a follow-up or a replication implies a first one
  if (length(unique(unlist(named))) < 2 &&
      !any(unlist(named) %in% c("followup", "replication"))) {
    named[word == "plain"] <- list(character(0))
  }
  starts <- lengths(named) > 0
  general <- .study_header_general(header) | type %in% .study_end_types()
  weak <- .study_header_weak(header)
  closing <- grepl("^(?:general\\s+|overall\\s+|interim\\s+|brief\\s+)?discussion\\b|^summary\\b|^conclusions?\\b",
                   .study_header_clean(header), ignore.case = TRUE, perl = TRUE)

  ends <- grepl("^(?:interim\\s+|brief\\s+|short\\s+)?(?:discussion|conclusions?)\\b",
                .study_header_clean(header), ignore.case = TRUE, perl = TRUE)
  whole <- grepl("^(?:general|overall|joint)\\s+(?:discussion|conclusions?)\\b",
                 .study_header_clean(header), ignore.case = TRUE, perl = TRUE)

  study <- rep(NA_character_, n)
  how <- rep("none", n)

  if (!any(starts)) {
    # no header names a study: read the opening words of the paragraphs
    by_text <- .study_from_paragraphs(paper, sec$section_id)
    if (is.null(by_text)) {
      return(data.frame(section_id = sec$section_id, header = sec$header,
                        study = study, how = how))
    }
    study <- by_text
    how <- ifelse(is.na(study), "before", "text")
    seen <- !is.na(study)
    how[!seen & cumsum(seen) > 0] <- "general"
    reset <- general & !seen
    study[reset] <- NA_character_
    return(data.frame(section_id = sec$section_id, header = sec$header,
                      study = study, how = how))
  }

  # a paper ordered by part, with the studies inside each part ("Method:
  # Study 1, Study 2; Results: Study 1, Study 2"): a study starts more than
  # once (here: every study), and a header of a part then belongs to no single
  # study
  first_code <- vapply(named, function(x) if (length(x)) x[1] else NA_character_, character(1))
  runs <- rle(first_code[starts])
  by_part <- length(runs$values) > 1 && all(table(runs$values) > 1)
  part_header <- grepl(paste0("^(?:general\\s+)?(?:materials?\\s+and\\s+methods?|methods?|results?|discussion|",
                              "results\\s+and\\s+discussion|participants|procedure|materials?|measures|design|",
                              "data\\s+analys[ei]s|statistical\\s+analys[ei]s|analys[ei]s)\\.?$"),
                       .study_header_clean(header), ignore.case = TRUE, perl = TRUE)

  # a header at the level of the study headers ends a study: in capitals
  # when the study headers are in capitals and other headers are not, or
  # with a section number that is as short as theirs ("5 Discussion" after
  # "4 Study 2")
  caps <- grepl("[A-Z]", header) & !grepl("[a-z]", header)
  depth <- nchar(gsub("[^.]", "", sub("\\.$", "", regmatches(header, regexpr("^\\s*[0-9]+(?:\\.[0-9]+)*\\.?(?=\\s)", header, perl = TRUE))[
    match(seq_len(n), which(grepl("^\\s*[0-9]+(?:\\.[0-9]+)*\\.?\\s", header, perl = TRUE)))])))
  top <- rep(FALSE, n)
  if (all(caps[starts]) && any(!caps[!starts] & nzchar(header[!starts]))) top <- top | (caps & !starts)
  if (any(!is.na(depth[starts]))) {
    least <- min(depth[starts], na.rm = TRUE)
    top <- top | (!starts & !is.na(depth) & (depth < least | (least == 0 & depth == 0 & !part_header)))
  }
  # the studies have a discussion each: then a discussion after the last
  # study is its own
  own_discussion <- FALSE
  joint <- character(0)
  member_part <- FALSE

  last_start <- max(which(starts))
  current <- NA_character_
  closed <- FALSE
  for (i in seq_len(n)) {
    # inside a numbered study, a pilot or a main study is a part of it
    if (starts[i] && word[i] == "plain" && numbered && !is.na(current) && !closed &&
        !current %in% c("pilot", "pretest", "preliminary", "main", "followup", "replication")) {
      study[i] <- current
      how[i] <- "inherit"
      next
    }
    # ordered by part: the header just before a new round of the studies
    # ("Results" before a second "Study 1") belongs to no single study
    if (by_part && !starts[i] && i < n && starts[i + 1L] &&
        identical(first_code[i + 1L], first_code[starts][1]) &&
        any(first_code[seq_len(i)] %in% first_code[i + 1L])) {
      current <- NA_character_
      how[i] <- "general"
      next
    }
    if (top[i] && !general[i] && !is.na(current)) {
      current <- NA_character_
      how[i] <- if (i > last_start) "general" else "between"
      closed <- FALSE
      next
    }
    if (top[i] && !general[i] && is.na(current) && any(starts[seq_len(i)])) {
      how[i] <- if (i > last_start) "general" else "between"
      next
    }
    # studies reported together and then one by one: a header of a part
    # after the last of them is again about all of them
    if (!starts[i] && length(joint) > 1 && member_part && !is.na(current) && current %in% joint &&
        grepl("^(?:results|discussion)\\b", .study_header_clean(header[i]), ignore.case = TRUE, perl = TRUE)) {
      current <- paste(joint, collapse = "+")
    }
    # a comparison of studies inside a study ("Experiments 1 and 2 compared")
    if (!starts[i] && !is.na(current) && !general[i] &&
        grepl("(?i)\\b(?:stud(?:y|ies)|experiments?)\\s+[0-9]+[a-z]?\\s*(?:,|and|&|vs\\.?|versus|-|\u2013)\\s*(?:(?:study|experiment)\\s+)?[0-9]", .study_header_clean(header[i]), perl = TRUE)) {
      how[i] <- "general"
      next
    }
    if (starts[i]) {
      if (length(named[[i]]) > 1) {
        joint <- named[[i]]
      } else if (!all(named[[i]] %in% joint)) {
        joint <- character(0)
      } else {
        # "Method: Experiment 1" is a part of the joint report; "Experiment 1:
        # Ratings" is a report of its own
        member_part <- grepl("^(?:methods?|materials|participants|procedure|design)\\b", .study_header_clean(header[i]), ignore.case = TRUE, perl = TRUE)
      }
      current <- paste(named[[i]], collapse = "+")
      closed <- ends[i] || grepl("(?i)\\b(?:discussion|conclusions?)\\s*$", header[i], perl = TRUE)
      study[i] <- current
      how[i] <- "header"
      next
    }
    if (is.na(current)) {
      how[i] <- if (!any(starts[seq_len(i)])) "before" else if (how[max(1L, i - 1L)] == "between") "between" else "general"
      next
    }
    # a header for the whole paper ends the study; after the last study so do
    # a conclusion, the limitations and a second discussion
    if (general[i] || (i > last_start && (weak[i] || (closing[i] && closed) ||
                                           (ends[i] && !own_discussion && sum(starts) > 1 &&
                                            length(unique(first_code[starts])) > 1)))) {
      current <- NA_character_
      how[i] <- "general"
      next
    }
    # after the discussion of a study, a section under another header stands
    # between the studies (the introduction to the next one)
    if (closed && !closing[i] && i < last_start) {
      how[i] <- "between"
      next
    }
    if (ends[i]) {
      closed <- TRUE
      own_discussion <- TRUE
    }
    study[i] <- current
    how[i] <- "inherit"
  }

  # the only discussion after the last study is for the whole paper when it
  # speaks about two or more of the studies
  tail_sec <- which(seq_len(n) > last_start & how == "inherit" & closing)
  if (length(tail_sec) && length(unique(unlist(named))) > 1 && !any(whole)) {
    first <- tail_sec[1]
    txt <- .study_section_text(paper, sec$section_id[first])
    m <- .data_study_mentions(txt)
    if (nrow(m) && length(unique(m$num)) > 1) {
      rest <- which(seq_len(n) >= first & how == "inherit")
      study[rest] <- NA_character_
      how[rest] <- "general"
    }
  }

  # the first study has no header of its own ("Method ... Experiment 2"): it
  # runs from the first method section to the header of the second study
  codes <- unique(unlist(named))
  plain_second <- !numbered && any(codes %in% c("followup", "replication")) &&
    !any(codes %in% c("main", "ex1"))
  if ((any(grepl("^ex2[a-z]?$", codes)) && !any(grepl("^ex1[a-z]?$", codes))) || plain_second) {
    first_named <- min(which(starts & (grepl("^ex", first_code) | first_code %in% c("followup", "replication"))))
    from <- which(type == "method" & seq_len(n) < first_named & how == "before")
    if (length(from)) {
      rows <- seq(min(from), first_named - 1L)
      rows <- rows[how[rows] == "before"]
      study[rows] <- if (plain_second) "main" else "ex1"
      how[rows] <- "implied"
    }
  }

  # the next study has no header of its own: it starts at the section whose
  # first sentence opens with it ("For Study 3, the sample comprised ...")
  opens <- .study_opening_code(paper, sec$section_id)
  number <- function(code) suppressWarnings(as.integer(sub("^ex(\\d+).*$", "\\1", code)))
  i <- 1L
  while (i <= n) {
    here <- study[i]
    if (how[i] == "inherit" && !is.na(here) && grepl("^ex\\d+[a-z]?$", here) &&
        !is.na(opens[i]) && number(opens[i]) == number(here) + 1L) {
      # not when the next header that starts a study is the header of this one
      later <- which(seq_len(n) > i & how == "header")
      if (!length(later) || !identical(study[later[1]], opens[i])) {
        j <- i
        while (j <= n && how[j] == "inherit" && identical(study[j], here)) j <- j + 1L
        rows <- seq(i, j - 1L)
        study[rows] <- opens[i]
        how[rows] <- "text"
        i <- j
        next
      }
    }
    i <- i + 1L
  }

  data.frame(section_id = sec$section_id, header = sec$header,
             study = study, how = how)
}

# The study that the first sentence of each section opens with ("In
# Experiment 2, we ...", "For Study 3, the sample ..."), as a code, or NA.
.study_opening_code <- function(paper, section_ids) {
  out <- rep(NA_character_, length(section_ids))
  tx <- paper$text
  if (is.null(tx) || !nrow(tx)) return(out)
  first <- tx[!duplicated(tx$section_id) & !is.na(tx$text), , drop = FALSE]
  pattern <- "^\\s*(?:(?:In|For|During)\\s+)?(?:Study|Experiment)\\s?([0-9]{1,2}[a-z]?)\\b(?!\\s*(?:and|&|,|to|-|\u2013)\\s*[0-9])"
  hit <- regmatches(first$text, regexec(pattern, first$text, perl = TRUE, ignore.case = TRUE))
  code <- vapply(hit, function(x) if (length(x) == 2) paste0("ex", tolower(x[2])) else NA_character_, character(1))
  at <- match(first$section_id, section_ids)
  out[at[!is.na(at)]] <- code[!is.na(at)]
  out
}

# Section types that never belong to one study.
.study_end_types <- function() {
  c("references", "acknowledgment", "funding", "author_contributions",
    "data_availability", "coi", "abstract", "appendix")
}

# A header without its number ("2.1 Study 1" -> "Study 1") and with the forms
# of a study number that are not digits written as digits ("Study One",
# "Experiment II", "Exp. 2").
.study_header_clean <- function(header) {
  h <- trimws(gsub("\\s+", " ", header))
  h <- sub("^(?:[0-9]+(?:\\.[0-9]+)*\\.?|[IVX]+\\.)\\s+(?=\\S)", "", h, perl = TRUE)
  # a header that the conversion wrote twice ("Experiment 1 Experiment 1")
  h <- sub("^(.{4,}?)\\s+\\1$", "\\1", h, perl = TRUE)
  h <- gsub("\\bExpt?s?\\.?\\s*(?=[0-9IVX#])", "Experiment ", h, perl = TRUE)
  h <- gsub("(?i)\\b(stud(?:y|ies)|experiments?|pilots?)\\s*(?:#|no\\.?|number)\\s*(?=[0-9])", "\\1 ", h, perl = TRUE)
  word <- c(one = 1, two = 2, three = 3, four = 4, five = 5, six = 6,
            seven = 7, eight = 8, nine = 9)
  for (w in names(word)) {
    h <- gsub(paste0("(?i)\\b(stud(?:y|ies)|experiments?|pilots?)\\s+", w, "\\b"),
              paste0("\\1 ", word[[w]]), h, perl = TRUE)
  }
  roman <- c(VIII = 8, VII = 7, VI = 6, IV = 4, IX = 9, III = 3, II = 2, V = 5, I = 1)
  for (r in names(roman)) {
    h <- gsub(paste0("\\b((?i:stud(?:y|ies)|experiments?|pilots?))\\s+", r, "(?=[a-b]?\\b)"),
              paste0("\\1 ", roman[[r]]), h, perl = TRUE)
    # the later numbers of a list ("Experiments 1 and II")
    h <- gsub(paste0("(\\b[0-9]\\s*(?:,|and|&|-)\\s*)", r, "\\b"),
              paste0("\\1", roman[[r]]), h, perl = TRUE)
  }
  h
}

# The study a header names, as codes, or character(0). The header names a
# study when the name stands at its start, after at most the name of a part
# ("Method Study 2", "Results of Experiment 1"), or at its end, in brackets
# or after a dash ("Method (Study 2)", "Results - Experiment 1").
.study_header_code <- function(header) {
  h <- .study_header_clean(header)
  if (!nzchar(h) || nchar(h) > 200) return(character(0))

  # studies without a number
  plain <- c(pilot = "^(?:the\\s+)?pilot(?:\\s+(?:study|experiment|test(?:ing)?|data))?(?:\\s+(?:methods?|results|discussion))?\\s*(?:[:.\u2013\u2014-].*)?$",
             pretest = "^(?:the\\s+)?pre-?(?:test(?:\\s+(?:study|experiment))?|study)(?:\\s+(?:methods?|results|discussion))?\\s*(?:[:.\u2013\u2014-].*)?$",
             preliminary = "^(?:the\\s+)?preliminary\\s+(?:study|experiment)(?:\\s+(?:methods?|results|discussion))?\\s*(?:[:.\u2013\u2014-].*)?$",
             main = "^(?:the\\s+)?main\\s+(?:study|experiment)(?:\\s+(?:methods?|results|discussion))?\\s*(?:[:.\u2013\u2014-].*)?$",
             followup = "^(?:the\\s+)?follow-?up\\s+(?:study|experiment)(?:\\s+(?:methods?|results|discussion))?\\s*(?:[:.\u2013\u2014-].*)?$",
             replication = "^(?:the\\s+)?replication\\s+(?:study|experiment)(?:\\s+(?:methods?|results|discussion))?\\s*(?:[:.\u2013\u2014-].*)?$")
  for (code in names(plain)) {
    if (grepl(plain[[code]], h, ignore.case = TRUE, perl = TRUE)) return(structure(code, word = "plain"))
  }

  one <- "[0-9]{1,2}[a-z]?"
  name <- paste0("(?i)\\b(?:simulation\\s+)?(?:pilot\\s+)?(?:stud(?:y|ies)|experiments?|pilots?|simulations?)\\s?", one,
                 "(?:\\s*(?:,|&|\\band\\b|-|\u2013|\u2014|\\bto\\b)\\s*(?:and\\s+)?(?:(?:stud(?:y|ies)|experiments?)\\s?)?", one, ")*")
  pos <- regexpr(name, h, perl = TRUE)
  if (pos < 0) return(character(0))
  hit <- substring(h, pos, pos + attr(pos, "match.length") - 1L)
  before <- substring(h, 1L, pos - 1L)
  after <- substring(h, pos + attr(pos, "match.length"))

  part <- paste0("(?:general\\s+|brief\\s+|interim\\s+|short\\s+|preregistered\\s+|pre-registered\\s+)?",
                 "(?:materials?\\s+and\\s+methods?|methods?|results?|discussion|summary|overview|design|",
                 "procedure|findings|hypothes[ei]s|introduction|rationale|aims?|participants|",
                 "data\\s+analys[ei]s|analys[ei]s|preregistration|conclusions?|power\\s+analysis|sample)")
  lead <- paste0("^(?i)(?:(?:studies|experiments)\\s+)?(?:the\\s+)?(?:", part, "(?:\\s*(?:,|and|&)\\s*", part, ")*",
                 "\\s*(?:[:.,(\u2013\u2014-]|\\b(?:of|for|to|in)\\b)?\\s*(?:the\\s+)?)?",
                 "(?:(?:online|lab|laboratory|field|preregistered|pre-registered|main|replication|conceptual|direct|behaviou?ral|fmri|eeg)\\s+)*$")
  at_start <- grepl(lead, before, perl = TRUE)
  at_end <- grepl("[(:\u2013\u2014-]\\s*$", before, perl = TRUE) &&
    grepl("^\\s*\\)?\\s*\\.?$", after, perl = TRUE)
  if (!at_start && !at_end) return(character(0))
  # a study of a cited paper ("Experiment 2 of Kosch et al. (2022)")
  if (grepl("^\\s*,?\\s*(?:of|in|from|by)\\s+[A-Z][^.;()]{0,60}?(?:\\bet al|\\(?(?:19|20)[0-9]{2})",
            after, perl = TRUE)) return(character(0))

  low <- tolower(hit)
  kind <- if (grepl("simulation", low)) "sim" else if (grepl("pilot", low)) "pilot" else "ex"
  num <- regmatches(low, gregexpr(one, low, perl = TRUE))[[1]]
  nr <- as.integer(sub("[a-z]$", "", num))
  letter <- sub("^[0-9]+", "", num)
  if (any(nr == 0 | nr > 30)) return(character(0))
  # a range between two plain numbers ("Studies 1-3")
  if (length(num) == 2 && all(letter == "") && nr[2] > nr[1] && nr[2] - nr[1] <= 8 &&
      grepl("[0-9]\\s*(?:-|\u2013|\u2014|to\\b)\\s*(?:(?:stud(?:y|ies)|experiments?)\\s?)?[0-9]", low, perl = TRUE)) {
    nr <- seq(nr[1], nr[2]); letter <- rep("", length(nr))
  }
  code <- unique(paste0(kind, nr, letter))
  # an overview or a comparison of several studies starts no study
  if (length(unique(nr)) > 1 &&
      (grepl("(?i)overview|summary|compar|general|across|combined|pooled|meta", before, perl = TRUE) ||
       grepl("(?i)^\\s*(?:compared|combined|pooled|together|taken together)", after, perl = TRUE))) {
    return(character(0))
  }
  structure(code, word = if (kind != "ex") kind else if (grepl("stud", low)) "study" else "experiment")
}

# A header that names a study without a number: one to three words and then
# "study" or "experiment" ("Tone detection experiment", "Method FLIP Study").
.study_header_name <- function(header) {
  h <- sub("^(?:methods?|results|discussion)\\s+", "", .study_header_clean(header), ignore.case = TRUE, perl = TRUE)
  grepl("(?i)^(?:[A-Za-z][\\w-]*\\s+){1,4}(?:study|experiment)\\.?$", h, perl = TRUE) &
    !grepl(paste0("(?i)^(?:the|this|our|a|an)\\s+(?:study|experiment)|\\b(?:present|current|case|previous|prior|future|pilot|",
                  "original|overview|limitations|aims?|goals?|purpose|design|rationale|summary|of|in|for|to|and)\\b"),
           h, perl = TRUE)
}

# Headers of sections about the whole paper.
.study_header_general <- function(header) {
  h <- .study_header_clean(header)
  grepl(paste0("(?i)^(?:general|overall|joint|combined|pooled|integrated|integrative)\\s+",
               "(?:discussion|methods?|procedure|results|conclusions?|analys[ei]s|summary|introduction)\\b",
               "|^(?:overview|summary)\\s+of\\s+(?:the\\s+)?(?:present\\s+|current\\s+)?(?:studies|experiments|research)\\b",
               "|^the\\s+(?:present|current)\\s+(?:studies|research|experiments|work|investigation)\\b",
               "|\\b(?:internal|mini|small-scale|within-paper|single-paper|pooled|combined|integrative)\\s+(?:meta-?analy|analys)",
               "|\\bmeta-?analy\\w+\\s+(?:across|of)\\s+(?:all\\s+|the\\s+)?(?:studies|experiments)\\b",
               "|\\b(?:across|between|comparing|comparison\\s+of)\\s+(?:all\\s+|the\\s+)?(?:studies|experiments)\\b",
               "|\\bcross-(?:experiment|study)\\b",
               "|^(?:references?|bibliography|acknowledge?ments?|funding|author\\s+(?:note|contributions?)|",
               "data\\s+availability|open\\s+practices\\s+statement|declarations?|conflicts?\\s+of|competing\\s+interests?|",
               "appendi(?:x|ces)|supplement(?:ary|al)?\\b|notes?$|footnotes?$|constraints\\s+on\\s+generality)"),
        h, perl = TRUE)
}

# Headers that close the paper only when no study follows them.
.study_header_weak <- function(header) {
  h <- .study_header_clean(header)
  grepl(paste0("(?i)^(?:conclusions?|concluding\\s+(?:remarks|comments)|limitations?|implications|",
               "future\\s+(?:directions|research|work)|strengths\\s+and\\s+limitations|",
               "theoretical\\s+implications|practical\\s+implications|summary\\s+and\\s+conclusions?)\\b"),
        h, perl = TRUE)
}

# The text of one section, as one string per paragraph.
.study_section_text <- function(paper, section_id) {
  tx <- paper$text
  if (is.null(tx) || !nrow(tx)) return(character(0))
  as.character(tx$text[!is.na(tx$section_id) & tx$section_id == section_id])
}

# For a paper without headers that name a study: the study of each section
# from paragraphs that open with the name of a study ("Experiment 2.",
# "Study 1: Method"), or NULL when the text does not name two studies in this
# way. A section takes the study that the last such paragraph before or in it
# named.
.study_from_paragraphs <- function(paper, section_ids) {
  tx <- paper$text
  if (is.null(tx) || !nrow(tx)) return(NULL)
  roster <- data_study_roster(paper)
  if (length(roster) < 2) return(NULL)
  first <- !duplicated(paste(tx$section_id, tx$paragraph_id))
  has <- first & grepl(
    "^\\s*(?:Study|Experiment|Pilot(?:\\s+Study)?)\\s?[0-9]{1,2}[a-z]?(?=\\s*(?:[.:]|\u2013|\u2014|$))",
    tx$text, perl = TRUE)
  if (sum(has) < 2) return(NULL)
  low <- tolower(regmatches(tx$text[has], regexpr(
    "(?:Study|Experiment|Pilot(?:\\s+Study)?)\\s?[0-9]{1,2}[a-z]?", tx$text[has], perl = TRUE)))
  code <- paste0(ifelse(grepl("^pilot", low), "pilot", "ex"), sub("^[^0-9]+", "", low))
  ok <- code %in% roster
  if (length(unique(code[ok])) < 2) return(NULL)
  at <- which(has)[ok]
  code <- code[ok]
  sec_of <- tx$section_id[at]
  # a list of the studies in one section says nothing about the sections
  if (length(unique(sec_of[!duplicated(code)])) < 2) return(NULL)
  out <- rep(NA_character_, length(section_ids))
  for (i in seq_along(section_ids)) {
    upto <- which(sec_of <= section_ids[i])
    if (length(upto)) out[i] <- code[max(upto)]
  }
  out
}

#' The study each paragraph of a paper belongs to
#'
#' Gives every paragraph the study of its section (see [study_sections()]).
#' A paragraph in a section that belongs to no single study, or to several
#' studies together, takes the study that the paragraph itself names when it
#' names exactly one study of the paper ("For Experiment 2, the sample size
#' was ...").
#'
#' @param paper a paper object
#'
#' @returns a data frame with one row per paragraph: `section_id`,
#'   `paragraph_id`, `study` (a code or `NA`) and `how` (the `how` of
#'   [study_sections()], or `mention` when the paragraph names the study)
#' @export
#' @keywords internal
#' @examples
#' head(study_paragraphs(demopaper()))
study_paragraphs <- function(paper) {
  none <- data.frame(section_id = integer(0), paragraph_id = integer(0),
                     study = character(0), how = character(0))
  if (!.is_paper(paper)) return(none)
  tx <- paper$text
  if (is.null(tx) || !nrow(tx)) return(none)
  sec <- study_sections(paper)
  key <- paste(tx$section_id, tx$paragraph_id)
  first <- !duplicated(key)
  out <- data.frame(section_id = tx$section_id[first], paragraph_id = tx$paragraph_id[first])
  m <- match(out$section_id, sec$section_id)
  out$study <- sec$study[m]
  out$how <- sec$how[m]
  out$how[is.na(out$how)] <- "none"

  roster <- data_study_roster(paper)
  open <- which(is.na(out$study) | grepl("+", out$study, fixed = TRUE))
  if (length(roster) > 1 && length(open)) {
    para <- tapply(tx$text, factor(key, unique(key)), paste, collapse = " ")
    for (i in open) {
      mm <- .data_study_mentions(para[[i]])
      if (!nrow(mm)) next
      code <- unique(paste0(ifelse(mm$word == "pilot", "pilot", "ex"), mm$num, mm$letter))
      code <- intersect(code, roster)
      # in a joint section only one of its own studies counts
      if (!is.na(out$study[i])) code <- intersect(code, strsplit(out$study[i], "+", fixed = TRUE)[[1]])
      if (length(code) == 1) {
        out$study[i] <- code
        out$how[i] <- "mention"
      }
    }
  }
  out
}

# A study code of study_sections() in words, for a report: "ex1" is "Study
# 1", "ex2a" is "Study 2a", "ex1a+ex1b" is "Studies 1a and 1b", "pilot1" is
# "Pilot 1", "sim2" is "Simulation 2". The paper's own word (study or
# experiment) is not kept in the code, so "Study" is used for both.
.study_label <- function(code) {
  one <- function(x) {
    if (is.na(x)) return(NA_character_)
    parts <- strsplit(x, "+", fixed = TRUE)[[1]]
    numbered <- grepl("^ex\\d", parts)
    if (length(parts) > 1 && all(numbered)) {
      ids <- sub("^ex", "", parts)
      return(paste("Studies", paste(paste(ids[-length(ids)], collapse = ", "),
                                    ids[length(ids)], sep = " and ")))
    }
    names <- c(pilot = "Pilot", pretest = "Pretest", preliminary = "Preliminary study",
               main = "Main study", followup = "Follow-up", replication = "Replication",
               sim = "Simulation", ex = "Study")
    label <- vapply(parts, function(p) {
      word <- sub("\\d.*$", "", p)
      id <- substr(p, nchar(word) + 1, nchar(p))
      trimws(paste(if (word %in% names(names)) names[[word]] else word, id))
    }, character(1))
    paste(label, collapse = " and ")
  }
  vapply(as.character(code), one, character(1), USE.NAMES = FALSE)
}
