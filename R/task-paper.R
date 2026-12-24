# The tasks a paper names, for the tasks found in its trial-level files
# (.repo_metadata_tasks()). Few files carry the name of their task ("exp1",
# "sbj_03", "data_RT"), while the paper mostly says what the participants
# did. Two sources are read from the paper's sentences: the names of the
# dictionary of tasks (.task_dictionary()), and the paper's own words before
# "task" or "paradigm" ("the heart rate discrimination task"), which also
# catch tasks the dictionary does not list.

# Words that make a phrase the name of a task.
.task_paper_words <- c("task", "test", "paradigm", "procedure", "game")
# Names of the dictionary that end like this are questionnaires, not tasks.
.task_paper_not_task <- "(inventory|scales?|questionnaire|profile|index|survey|checklist|interview|battery)$"
# Whether a name of the dictionary is one of these or a measure ("Reaction Time").
.task_name_no_task <- function(name) {
  name <- sub("\\s*\\([^)]*\\)\\s*$", "", name)   # (an acronym in brackets is not part of it)
  grepl(.task_paper_not_task, name, ignore.case = TRUE) | tolower(name) %in% .task_name_not_tasks
}
# After "task", these make another term ("task load", "task switching").
.task_paper_not_after <- c("load", "switch", "difficult", "demand", "performance", "instruction", "set\\b", "force",
                           "order", "type", "condition", "version", "block", "rule", "goal", "relevan", "irrelevan",
                           "engagement", "structure", "design", "domain", "context", "completion", "duration",
                           "requirement")
# Words that do not belong to the name of a task: the paper's own name for a
# task is the words between the last of these and "task" ("in the *visual
# search* task"), so "the same task" and "each participant's task" give none.
.task_paper_stop <- c(
  "the", "a", "an", "this", "that", "these", "those", "each", "every", "both", "all", "any", "no", "one", "two", "three",
  "four", "our", "their", "its", "his", "her", "your", "my", "some", "either", "neither", "whose",
  "in", "of", "on", "at", "to", "for", "from", "by", "with", "during", "after", "before", "between", "across", "within",
  "into", "than", "as", "via", "per", "about", "over", "under", "through", "without", "throughout", "versus", "vs",
  "and", "or", "but", "if", "while", "when", "where", "whether", "because", "since", "although", "though", "so", "then",
  "which", "who", "what", "how", "whereas",
  "is", "are", "was", "were", "be", "been", "being", "has", "have", "had", "do", "does", "did", "can", "could", "may",
  "might", "will", "would", "should", "must", "not", "they", "we", "it", "he", "she", "there", "here", "i", "e", "g",
  "ie", "eg", "cf", "see",
  "same", "main", "current", "present", "experimental", "first", "second", "third", "last", "final", "next",
  "previous", "new", "novel", "whole", "entire", "other", "another", "different", "similar", "single", "given",
  "specific", "particular", "respective", "respectively", "actual", "original", "standard", "classic", "classical",
  "simple", "complex", "easy", "difficult", "hard", "primary", "secondary", "subsequent", "following", "above",
  "below", "additional", "critical", "key", "relevant", "irrelevant", "real", "online", "computerized",
  "computerised", "modified", "adapted", "typical", "common", "various", "several", "many", "such", "only", "also",
  "just", "used", "using", "use", "performed", "completed", "complete", "perform", "performing", "completing",
  "based", "called", "named", "entitled", "termed", "employed", "established", "existing", "identical",
  "conventional", "chosen", "unchosen", "selected", "expected", "separate", "earlier", "later", "familiar",
  "everyday", "well-established", "challenging", "monotonous", "underlying", "perceived", "initial", "core",
  "non", "pre", "post", "dual", "multi", "multiple", "behavioral", "behavioural", "cognitive", "lab", "laboratory",
  "computer", "participants", "participant", "subjects", "subject", "children", "adults", "infants",
  "experimenter", "researcher", "overall", "total", "general", "short", "long", "brief", "full", "half", "low",
  "high", "more", "less", "most", "least", "better", "worse", "good", "poor", "performance", "accuracy", "trial",
  "trials", "block", "blocks", "session", "sessions", "condition", "conditions", "study", "experiment",
  "experiments", "phase", "data", "time", "times", "instruction", "instructions", "irrespective", "regardless",
  "training", "practice", "unrelated", "related", "concurrent", "demanding", "interest", "switching", "on-task",
  "off-task", "off", "task-based", "taskbased", "task", "tasks", "test", "tests", "explicit", "implicit", "direct",
  "indirect", "self", "own", "repeat", "partial", "external", "internal", "visual", "auditory", "verbal",
  "perceptual", "motor", "manual", "target", "distractor", "filler", "control", "baseline", "nasa")

# The words of a name, in lower case, without an acronym in brackets after it.
.task_paper_tokens <- function(name) {
  t <- unlist(strsplit(tolower(sub("\\s*\\([^)]*\\)\\s*$", "", name)), "[^a-z0-9]+"))
  t[nzchar(t)]
}
# The same without the words that make it a task ("task", "tests").
.task_paper_core <- function(name) {
  t <- .task_paper_tokens(name)
  t[!sub("s$", "", t) %in% .task_paper_words]
}

# The sentences of `paper`, without the reference list and the like.
.task_paper_sentences <- function(paper) {
  tx <- paper$text
  if (!is.data.frame(tx) || !nrow(tx)) return(character(0))
  header <- rep("", nrow(tx))
  if (is.data.frame(paper$section) && nrow(paper$section) && "header" %in% names(paper$section) &&
      "section_id" %in% names(tx))
    header <- tolower(as.character(paper$section$header)[match(tx$section_id, paper$section$section_id)])
  header[is.na(header)] <- ""
  not_text <- "^(references?|bibliography|acknowledge?ments?|funding|author (note|contributions?)|conflicts? of interest|declarations?)"
  as.character(tx$text)[!grepl(not_text, trimws(header))]
}

# For each name of the dictionary: its own words (`core`) and the patterns
# that find it in a sentence. `pat`: the words in order, then a task word
# ("vigilance" is a task only as "vigilance task"); `plain`: a name of three
# or more words of its own, without a task word after it ("sustained
# attention to response"). NA for a name that is no task.
.task_paper_index <- local({
  cached <- NULL
  function(dict = .task_dictionary()) {
    if (!is.null(cached) && identical(cached$names, dict$name)) return(cached)
    core <- lapply(dict$name, .task_paper_core)
    no_task <- .task_name_no_task(dict$name) | lengths(core) == 0
    words <- vapply(core, paste, "", collapse = "[^a-z0-9]{0,3}")
    pat <- paste0("(?<![a-z])", words, "s?[^a-z0-9]{1,3}(?:[a-z]+[^a-z0-9]{1,2})?(?:",
                  paste(.task_paper_words, collapse = "|"), ")s?(?![a-z])")
    plain <- ifelse(lengths(core) >= 3, paste0("(?<![a-z])", words, "(?![a-z])"), NA_character_)
    pat[no_task] <- NA_character_
    plain[no_task] <- NA_character_
    cached <<- list(names = dict$name, core = core, pat = pat, plain = plain)
    cached
  }
})

# The tasks `paper` names, most named first: `name`, `n` (the number of
# sentences that have it), `listed` (a name of the dictionary) and `i` (its
# row there). The paper's own name for a task is given as "<words> task". A
# name whose words are part of a longer name in the same sentence is not
# counted there; an abbreviation ("IB task") counts for the name it is the
# initials of ("inattentional blindness task"). NULL without sentences.
.task_paper_tasks <- function(paper, dict = .task_dictionary()) {
  sent <- tolower(.task_paper_sentences(paper))
  if (!length(sent)) return(NULL)
  sent <- gsub("[\u2010-\u2015]", "-", sent)
  idx <- .task_paper_index(dict)
  # (the longest word of each name first, as plain text: fast)
  longest <- vapply(idx$core, function(t) if (length(t)) t[which.max(nchar(t))] else "", "")
  text <- paste(sent, collapse = " \n ")
  cand <- which(!is.na(idx$pat) & nzchar(longest))
  cand <- cand[vapply(longest[cand], function(w) grepl(w, text, fixed = TRUE), logical(1))]
  hits <- lapply(cand, function(i) which(grepl(idx$pat[i], sent, perl = TRUE) |
                                           (!is.na(idx$plain[i]) & grepl(idx$plain[i], sent, perl = TRUE))))
  cand <- cand[lengths(hits) > 0]; hits <- hits[lengths(hits) > 0]
  for (a in seq_along(cand)) for (b in seq_along(cand)) {
    ca <- idx$core[[cand[a]]]; cb <- idx$core[[cand[b]]]
    if (a != b && length(cb) > length(ca) && all(ca %in% cb)) hits[[a]] <- setdiff(hits[[a]], hits[[b]])
  }
  listed <- data.frame(name = dict$name[cand], n = as.integer(lengths(hits)), listed = rep(TRUE, length(cand)),
                       i = cand)
  listed <- listed[listed$n > 0, ]

  # the paper's own words before "task" or "paradigm"
  own_pat <- paste0("((?:[a-z0-9][a-z0-9'/-]*\\s+){1,4})(?:task|paradigm)s?(?![a-z-])(?!\\s+(?:",
                    paste(.task_paper_not_after, collapse = "|"), "))")
  phrases <- unlist(lapply(regmatches(sent, gregexpr(own_pat, sent, perl = TRUE)), function(found) {
    unique(unlist(lapply(found, function(ph) {
      w <- unlist(strsplit(trimws(ph), "\\s+"))
      w <- w[-length(w)]
      stop_at <- which(w %in% .task_paper_stop | nchar(w) < 2 | grepl("^[0-9]+$", w) | grepl("'s$|s'$", w))
      if (length(stop_at)) w <- w[-seq_len(max(stop_at))]
      if (length(w)) paste(w, collapse = " ")
    })))
  }))
  own <- listed[0, ]
  if (length(phrases)) {
    n <- table(phrases)
    own <- data.frame(name = paste(names(n), "task"), n = as.integer(n), listed = rep(FALSE, length(n)),
                      i = rep(NA_integer_, length(n)))
    # words that a listed name of the paper has are that name
    if (nrow(listed)) {
      covered <- vapply(own$name, function(nm) {
        t <- .task_paper_core(nm)
        any(vapply(idx$core[listed$i], function(k) all(t %in% k), logical(1)))
      }, logical(1))
      own <- own[!covered, ]
    }
  }
  out <- rbind(listed, own)
  if (nrow(out) > 1) {
    words <- lapply(out$name, .task_paper_core)
    initials <- vapply(words, function(t) paste(substr(t, 1, 1), collapse = ""), "")
    short <- which(!out$listed & lengths(words) == 1 & nchar(vapply(words, paste, "", collapse = "")) %in% 2:5)
    for (a in short) {
      full <- which(lengths(words) >= 2 & initials == words[[a]])
      if (!length(full)) next
      b <- full[order(!out$listed[full], -out$n[full])][1]
      out$n[b] <- out$n[b] + out$n[a]
      out$n[a] <- 0L
    }
    out <- out[out$n > 0, ]
  }
  out <- out[order(-out$n, !out$listed), ]
  rownames(out) <- NULL
  out
}

# The one task of the paper, of .task_paper_tasks(): the name in at least
# `min_n` sentences and `ratio` times as many as any other task that is not a
# variant of it (a name with the same words and more, or fewer). NULL when
# the paper names no task that often, or several.
.task_paper_main <- function(paper_tasks, min_n = 3, ratio = 2) {
  if (!is.data.frame(paper_tasks) || !nrow(paper_tasks) || paper_tasks$n[1] < min_n) return(NULL)
  top <- .task_paper_core(paper_tasks$name[1])
  rest <- paper_tasks[-1, ]
  variant <- vapply(rest$name, function(nm) {
    t <- .task_paper_core(nm)
    all(t %in% top) || all(top %in% t)
  }, logical(1))
  rest <- rest[!variant, ]
  if (nrow(rest) && rest$n[1] * ratio > paper_tasks$n[1]) return(NULL)
  paper_tasks[1, ]
}

# The words in the names a task has from its files: its name, the names of
# its files and of their folders, in lower case, with words written together
# with capitals set apart ("DFStroop", "StroopTask"). `tokens` are the words,
# `joined` the same text without anything between the words, `names` the
# words that the names themselves set apart with a separator ("ds" in
# "ds_testblock.csv", not the "op" of "opSpanLong.csv").
.task_paper_file_words <- function(name, files) {
  stems <- unique(tools::file_path_sans_ext(basename(files)))
  folders <- unique(basename(dirname(files)))
  whole <- unlist(strsplit(tolower(c(name, utils::head(stems, 50), utils::head(folders, 20))), "[^a-z0-9]+"))
  whole <- unique(c(whole, sub("[0-9]+$", "", whole)))
  text <- paste(c(name, utils::head(stems, 50), utils::head(folders, 20)), collapse = " | ")
  text <- gsub("([a-z])([A-Z])", "\\1 \\2", gsub("([A-Z]+)([A-Z][a-z])", "\\1 \\2", text))
  text <- tolower(text)
  tokens <- unique(unlist(strsplit(text, "[^a-z0-9]+")))
  # (the digits of a participant or a version are no part of a word: "ds2", "corsi01")
  tokens <- unique(c(tokens, sub("[0-9]+$", "", tokens)))
  list(tokens = tokens[nzchar(tokens)], joined = gsub("[^a-z0-9|]+", "", text), names = whole[nzchar(whole)])
}

# Which of the tasks the paper names (`paper_tasks`, .task_paper_tasks()) the
# files of one task are named after: the row of the name, or NA. A name fits
# when every word of its own is a word in the names of the files ("corsi" in
# "corsi_task.csv" for the paper's "Corsi task"), when its words written
# together are in them ("visualsearch_p1.csv"), or when a word there is its
# initials, with or without the "t" of "task" ("ds", "MBRT" for "digit span
# task", "mental body rotation task"); initials of two letters only when the
# name sets them apart itself ("ds_testblock.csv", not the "op" of
# "opSpanLong.csv", which fitted "object perception task"). The paper's own names count from
# `min_n` sentences. Of several names that fit, the one with the most words,
# then a name of the dictionary, then the one the paper has most.
.task_paper_match <- function(name, files, paper_tasks, min_n = 2) {
  if (!is.data.frame(paper_tasks) || !nrow(paper_tasks)) return(NA_integer_)
  words <- .task_paper_file_words(name, files)
  fits <- vapply(seq_len(nrow(paper_tasks)), function(k) {
    if (!paper_tasks$listed[k] && paper_tasks$n[k] < min_n) return(0L)
    core <- .task_paper_core(paper_tasks$name[k])
    if (!length(core)) return(0L)
    whole <- all(core %in% words$tokens) && any(nchar(core) >= 4)
    together <- length(core) >= 2 && nchar(paste(core, collapse = "")) >= 6 &&
      grepl(paste(core, collapse = ""), words$joined, fixed = TRUE)
    initials <- paste(substr(core, 1, 1), collapse = "")
    short <- length(core) >= 2 && any(c(initials, paste0(initials, "t")) %in%
                                        (if (length(core) == 2) words$names else words$tokens))
    if (whole || together || short) length(core) else 0L
  }, integer(1))
  if (!any(fits > 0)) return(NA_integer_)
  order(-fits, !paper_tasks$listed, -paper_tasks$n)[1]
}
