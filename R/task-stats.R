# The experimental tasks in a repository's data files (a Stroop task, a
# go/no-go task), for the RO-Crate: what a scale's record is for a
# questionnaire (see .repo_metadata_scales()), a task's record is for the
# trial-by-trial files of a task.
#
# A task is found in any table of trials: a table with a column of response
# times and many rows per participant, whatever wrote it. Most such tables in
# shared repositories are made by the authors themselves (a csv, Excel, R or
# SPSS file with columns such as rt, correct, trial, block and condition);
# the rest are written by experiment software (PsychoPy, jsPsych, Inquisit,
# Gorilla, E-Prime, lab.js, OpenSesame, Behaverse), whose column names are
# known here as well. The columns are found by .task_roles(), on top of
# .detect_task_columns(). Experiment software mostly writes one file per
# participant, so the files of one task are put together first
# (.repo_metadata_tasks()), and the task is described from all of them
# (.task_stats()): how many participants and trials, whether response times
# and accuracy were recorded, their mean and standard deviation over
# participants, and the split-half reliability of each, which is for a task
# what Cronbach's alpha is for a scale.
#
# The columns are read here from the source table as a whole, and not from
# the Behaverse rows convert_behaverse() makes (R/behaverse-convert.R): those
# keep only the Behaverse fields, and the column that holds the condition of
# a trial (congruent or incongruent) is a column of the researcher's own that
# Behaverse has no field for.

# The columns every task table gets, whatever wrote it.
.task_std_cols <- c(".participant", ".block", ".trial", ".rt", ".correct",
                    ".response", ".stimulus", ".kind")

# The fewest trials a participant has (the median over participants) in a
# table that is described as a task, and the longest median response time, in
# milliseconds: a questionnaire shown by experiment software has a few rows
# per participant, each of which took minutes.
.task_min_trials <- 10
.task_max_median_rt <- 30000

# A column that names the participant, by its name.
.task_participant_re <- paste0(
  "subj|sbj|partic|^pp(n|t|id)?$|^vp(n|id)?$|pid$|^s?id$|ssid|worker|prolific|",
  "respondent|^user|run_id|observer|private.?id|public.?id|^agent_id$|^ppt|",
  "^sub$|^sub[._ ]?(id|no|num|nr|number)$|^parti|^id[._ ]?(no|num|number|nr)$|",
  "^pp[._ ]?(nr|no|num|number)$|^part[._ ]?(numb?|no|nr|id)$|^pt[._ ]?(num|id)$|",
  "^(child|infant|personal|rater|player|patient|student|listener|reader|learner)[._ ]?id$|",
  "^unique[._ ]?id$|^uin$|^sujet|^session[._ ]?id$|^recording_session_label$|^person$|^study[._ ]?id$")
# A column with a participant's name that is something said of the
# participant ("subjResponse", "subject_age", "participant_status").
.task_participant_not_re <- paste0(
  "resp|rating|age|gender|sex|status|group|cond|device|browser|os$|date|time|session(?![._ ]?(id|label))|",
  "(^|[._ ])rt$|trial|index|order|viewport|size|count")
# Names of a participant that are second choices: a session's, a study's or
# a run's number, Gorilla's public ID, and the numbers recruitment sites give
# (a participant's or subject's number is taken before them).
.task_participant_weak_re <- "session|study|^run|public|prolific|worker|mturk|sona"
# Names that can be a participant's and can be something else (a serial
# number, the name of a picture): taken only when no column has a clearer
# name and each value has the trials of a participant
# (.task_participant_unclear()).
.task_participant_unclear_re <- "^[ps][._ ]?(no|nr|num|number)$|^name$|^num$"
# The experiment a column belongs to, at the start of its name, in a table
# with the experiments beside each other ("Experiment 1: ID").
.task_experiment_prefix_re <- "^(exp|expt|experiment|study)[._ ]?[0-9]+[a-z]? *[:._-] *"
# A response-time column that is not the time of one answer: a transformed
# or averaged one, or the time of a second answer (a confidence rating).
.task_rt_not_re <- paste0(
  "log|^z|_z$|mean|avg|average|median|(^|[._])sd([._]|$)|total|sum|conf|rating|cumul|",
  "elapsed|^d_|deadline|limit|max|min|criterion|cutoff|threshold|trim|outlier|eligible|within|",
  # (E-Prime's "<object>.RTTime" is the clock time of the answer, not its
  # duration, which is "<object>.RT")
  "[.]rttime$")
# Words of a column name (.task_name_words()) that say it holds right and
# wrong answers; words that, right after such a word, make it the right
# answer itself ("correct response", "corr_ans"); and words that make it a
# count or share of right answers, or something else.
.task_acc_words <- c("acc", "accuracy", "correct", "corr", "correctness", "crct", "iscorrect",
                     "corrects", "hit", "error", "errors", "iserror", "incorrect")
.task_answer_words <- c("resp", "response", "responses", "key", "keys", "ans", "answer", "button",
                        "side", "choice", "option", "word", "image", "stim", "stimulus", "location",
                        "position", "path", "action", "state", "item", "value", "letter")
.task_acc_not_words <- c("rate", "prop", "proportion", "pct", "percent", "perc", "mean", "avg",
                         "average", "total", "sum", "count", "n", "num", "number", "feedback",
                         "eligible", "sd", "trials")
# A column of wrong answers (1 is an error), by its name (including camelCase
# names such as isError / trialError, U297).
.task_error_re <- "(^|[^a-z]|^(?:is|trial|resp|response|choice|key))(error|errors|incorrect)([^a-z]|$)"
.task_is_error_col <- function(nm) {
  if (!length(nm) || is.na(nm)) return(FALSE)
  any(.task_name_words(nm)[[1]] %in% c("error", "errors", "incorrect", "iserror")) ||
    grepl(.task_error_re, tolower(trimws(nm)), perl = TRUE)
}
.task_trial_re <- paste0(
  "^(trial|trials)([._ ]?(n|nr|num|number|no|index|idx|id|count|counter|in[._ ]?block))?$|",
  "^trialnum|thisn$|^event[._ ]index$|^count_trial")
.task_block_re <- "^block([._ ]?(n|nr|num|number|no|index|id|code|name|type))?$|^blockcode$|^blocknum$"
.task_response_re <- "^(response|responses|resp|key_?press|choice|answer|key|button_pressed)$|[.](keys|resp)$"
.task_stimulus_re <- "^(stimulus|stim|item|word|image|picture|target|stimulusitem1|stimulus_description)$"
# Columns that say what kind of row a row is (a trial, a screen of
# instructions), in the software's own words.
.task_kind_cols <- c("trial_type", "trialcode", "procedure", "procedure[trial]", "display",
                     "screen name", "screen.name", "zone type", "zone.type", "sender",
                     "running", "block_type", "stimulus_type")
# Columns that name the task a row belongs to: a table can hold several.
.task_task_cols <- c("task", "task_name", "task name", "task.name", "taskname", "experiment",
                     "expname", "experimentname", "instrument_id", "exp")
# Columns that name the part of the study a row belongs to, which is a task
# of its own when the table has several.
.task_stage_cols <- c("phase", "stage", "task_type", "tasktype", "task type", "task.type",
                      "exp_part", "exp.part", "experiment_part", "trialphase", "trial_phase",
                      "experiment_phase", "study_phase", "section")

# A row that is no trial: a screen of instructions, a fixation cross, a
# questionnaire page. Matched against what the software calls the kind of
# row (jsPsych's trial_type, Inquisit's trialcode, E-Prime's Procedure) and
# against a column that names the part of a trial.
.task_not_trial_re <- paste0(
  "instruct|intro|welcome|consent|debrief|fixat|feedback|^iti$|inter.?trial|break|pause|",
  "thank|ready|^end|[^a-z]end([^a-z]|$)|^start|survey|demograph|fullscreen|preload|browser|call-function|",
  "external-html|^blank|^mask$|questionnaire")

# A part of the study that is no task, by its name in a column that names
# the parts: pages of questions ("VMIQ2_questions", "sex_question") and
# checks that the instructions were understood.
.task_not_task_re <- "(^|[^a-z])questions?([^a-z]|$)|comprehension.?check|attention.?check"

# A lone table without a participant column and without the marks of an
# experiment program is described as a task from this number of rows on.
.task_min_lone_rows <- 250L

# Words that name a phase of one task (its learning and its test, encoding
# and retrieval), not a task: a column of parts whose values are made of
# these words alone lists the phases of one task (Daniel, 2026-12-21).
.task_phase_words <- c(
  "phase", "stage", "part", "block", "blocks", "trial", "trials", "main", "experimental",
  "study", "learning", "learn", "relearning", "relearn", "encoding", "encode", "acquisition", "training", "train",
  "exposure", "familiarization", "familiarisation", "habituation", "conditioning", "extinction",
  "test", "testing", "retrieval", "recall", "recognition", "generalization", "generalisation",
  "generalize", "generalise", "transfer", "probe", "baseline", "pretest", "posttest", "pre", "post",
  "practice", "critical", "retention", "delay", "delayed", "immediate", "reversal", "exploration",
  "explore", "exploitation", "exploit", "sampling", "sample", "feedback", "final", "initial",
  "first", "second", "third", "early", "late")

# Whether the values `v` of a column of parts name phases of one task: each
# is made of phase words (.task_phase_words), numbers and single letters.
.task_phase_values <- function(v) {
  v <- unique(tolower(stats::na.omit(v)))
  if (length(v) < 2) return(FALSE)
  words <- unlist(strsplit(v, "[^a-z]+"))
  words <- words[nchar(words) > 1]
  length(words) > 0 && all(words %in% .task_phase_words)
}

# A file or folder that by its name holds no data of participants: simulated
# or made-up data, what a model predicts, and tables made for a figure.
.task_not_data_re <- paste0(
  "(^|[/_. -])(simulated|simulations?|synthetic|fake|faux|dummy|(model|gam|fit|posterior)[_ -]?predictions?|posteriors?|",
  "bootstrap(ped)?|permutations?|plot_df)([/_. -]|$)")

# A practice trial, by the name of its block or kind.
# ("familiarisation", not "familiar": "SocialFamiliar" and "Unfamiliar" are
# conditions)
.task_practice_re <- "prac|train|demo|example|warm.?up|familiari[sz]"

# Columns that name the part of a trial a row is (jsPsych's own tutorial
# marks its rows with `task`: "fixation" or "response").
.task_part_cols <- c("task", "test_part", "phase", "part", "trial_part", "screen",
                     "trial_name", "trialcode")

# Values of a task column that name the part of a trial, not a task.
.task_part_words <- c("response", "fixation", "practice", "test", "instructions",
                      "instruction", "feedback", "trial", "cue", "stimulus", "prime",
                      "target", "mask", "blank", "iti", "survey", "main")

# A condition column, by its name and by its values.
.task_condition_name_re <- paste0(
  "cond|congru|compat|valid|trial.?type|^type$|cue|go.?no|switch|load|soa|prime|",
  "target|distract|flank|stim.?type|categor|manip|level|difficult|set.?size|",
  "^trialcode$|^procedure$")
.task_condition_value_re <- paste0(
  "^(in)?congruent$|^(in)?compatible$|^(no.?)?go$|^(in)?valid$|^neutral$|^switch$|",
  "^repeat$|^stay$|^lure$|^standard$|^deviant$|^old$|^new$|^easy$|^hard$|^same$|",
  "^different$|^con$|^inc$|^incon$")
# A column that cannot be the condition, by its name: what was answered,
# when, and by whom.
.task_condition_not_re <- paste0(
  "^rt$|_rt$|^correct|^acc|resp|^key|answer|time|date|onset|duration|latency|",
  "^trial.?(num|index|n|nr|number|id)?$|^block.?(num|n|nr|index|id)?$|^order$|",
  "session|^run|^age$|gender|^sex$|^id$|subject|participant|worker|prolific")
# Values that are the names of jsPsych's kinds of screen, not conditions.
.task_plugin_value_re <- "-response|^survey|^html-|^instructions$|^preload$|^fullscreen$|^call-function$"

# TRUE or FALSE for a column of right and wrong answers (1/0, true/false,
# correct/incorrect), NA for a missing answer; NA for every value when the
# column is not one.
.task_as_correct <- function(x) {
  if (is.logical(x)) return(x)
  # (from its different values: the answer depends on these alone)
  if (.task_few_values(x)) {
    u <- unique(x)
    return(.task_as_correct_values(u)[match(x, u)])
  }
  .task_as_correct_values(x)
}
.task_as_correct_values <- function(x) {
  v <- tolower(trimws(as.character(x)))
  v[!nzchar(v) | v %in% c("na", "null", "nan", "none")] <- NA
  out <- rep(NA, length(v))
  out[v %in% c("1", "1.0", "true", "correct", "yes", "hit", "right")] <- TRUE
  out[v %in% c("0", "0.0", "false", "incorrect", "no", "wrong", "miss", "error")] <- FALSE
  # (one number that stands for no answer, beside both 1 and 0: -1, 99, 999)
  other <- unique(v[!is.na(v) & is.na(out)])
  if (length(other) == 1 && other %in% .task_no_answer_codes && any(out %in% TRUE) && any(out %in% FALSE))
    return(out)
  if (length(other)) return(rep(NA, length(v)))
  out
}

# Numbers that stand for "no answer" in a column of right and wrong answers.
.task_no_answer_codes <- c("-1", "-1.0", "9", "99", "999", "9999", "-9", "-99", "-999", "-9999")

# Numbers; of a list of numbers as PsychoPy writes the times of several key
# presses ("[0.53, 0.91]"), the first.
.task_as_number <- function(x) {
  if (is.numeric(x)) return(as.numeric(x))
  if (.task_few_values(x)) {
    u <- unique(x)
    return(.task_as_number(u)[match(x, u)])
  }
  v <- trimws(as.character(x))
  listed <- startsWith(v, "[") & !is.na(v)
  if (any(listed)) v[listed] <- sub("^\\[\\s*([^],]*).*$", "\\1", v[listed])
  suppressWarnings(as.numeric(v))
}

# Whether a column has so few different values that a conversion is faster
# on those values, with each row given the result of its value: the
# conversions of whole columns (trimws() above all) took a quarter of the
# time of the eight slowest of 268 studies, and half the time of a study
# with hundreds of small PsychoPy files, whose columns are converted for
# each part of each file.
.task_few_values <- function(x) {
  if (!is.atomic(x) || is.object(x) && !is.factor(x) || length(x) < 40) return(FALSE)
  if (is.factor(x)) return(TRUE)
  first <- x[seq_len(min(length(x), 1000))]
  length(unique(first)) <= length(first) / 2
}

# Text, with NA for an empty value.
.task_as_text <- function(x) {
  if (.task_few_values(x)) {
    u <- unique(x)
    return(.task_as_text(u)[match(x, u)])
  }
  # (a number or TRUE/FALSE as text has no spaces around it and is not empty)
  if ((is.numeric(x) || is.logical(x)) && !is.object(x)) return(as.character(x))
  v <- trimws(as.character(x))
  v[!nzchar(v) | toupper(v) %in% c("NA", "NULL", "NONE", "[]")] <- NA
  v
}

# What a group of file names has in common, as a name for the task they
# hold: the start they share, without the numbers and separators of a
# participant or a date at its end. NULL when that is shorter than 3
# characters. Files named as BIDS names them ("sub-01_task-stroop_beh.tsv")
# give the task they all state.
.task_name_from_files <- function(paths) {
  stems <- tools::file_path_sans_ext(basename(paths))
  # (a group, not a lookbehind: a lookbehind for "task-" after either the
  # start or "_" has two lengths inside a group, which PCRE2 accepts only from
  # version 10.43; on the metacheck server's older PCRE2 it was an error, so
  # no task was found there and its RO-Crates failed)
  bids <- regmatches(stems, regexec("(^|_)task-([A-Za-z0-9]+)", stems))
  bids <- unique(vapply(bids, function(m) if (length(m) == 3) m[3] else NA_character_, ""))
  if (length(bids) == 1 && !is.na(bids)) return(bids)
  shared <- stems[1]
  for (s in stems[-1]) {
    n <- min(nchar(shared), nchar(s))
    a <- strsplit(substr(shared, 1, n), "")[[1]]
    b <- strsplit(substr(s, 1, n), "")[[1]]
    same <- which(a != b)
    shared <- substr(shared, 1, if (length(same)) same[1] - 1L else n)
  }
  shared <- sub("([_ .-]*(raw|summary|data|results?|subject|sub|participant|pp|s))?([_ .-]*[0-9]*)*$", "",
                shared, ignore.case = TRUE)
  shared <- sub("[_ .-]+$", "", shared)
  if (nchar(shared) >= 3) shared
}

# The software that wrote a table of trials, by its column names; NA for a
# table the authors made themselves.
.task_software <- function(df) {
  nm <- names(df)
  low <- tolower(nm)
  if (data_check_is_jspsych(df)) return("jsPsych")
  if (data_check_is_inquisit(df)) return("Inquisit")
  if (data_check_is_psychopy(df)) return("PsychoPy")
  if (data_check_is_behaverse(df) && "instrument_id" %in% nm) return("Behaverse")
  if (any(c("zone type", "zone.type", "tree node key", "tree.node.key") %in% low)) return("Gorilla")
  if (all(c("sender", "ended_on", "duration") %in% low)) return("lab.js")
  if ("subject_nr" %in% low && any(startsWith(low, "count_"))) return("OpenSesame")
  if (any(grepl("[.]RT$", nm)) && any(grepl("[.](ACC|RESP|OnsetTime)$", nm))) return("E-Prime")
  NA_character_
}

# Whether each column name in `nm` is a response time by its name: the
# names .detect_task_columns() knows (.RT_NAME_RE), "RT" written in capitals
# within a name ("TagRT", "RTRecog", "quest.RT"), and "rts"; not a name of
# .task_rt_not_re.
.task_rt_name <- function(nm) {
  words <- .task_name_words(nm)
  pair <- vapply(words, function(w) {
    nxt <- c(w[-1], "")
    any(w %in% c("reaction", "response", "resp", "answer", "reading", "decision") & nxt == "time") ||
      any(w %in% c("reactiontime", "responsetime", "rt", "rts"))
  }, logical(1))
  low <- tolower(trimws(nm))
  (grepl(.RT_NAME_RE, low, perl = TRUE) | grepl("(^|[a-z0-9_.])RTs?($|[A-Z0-9_.])", nm, perl = TRUE) |
     pair) & !grepl(.task_rt_not_re, low, perl = TRUE)
}

# The words of each column name in `nm`, in lower case: split at anything
# that is not a letter or digit, and where a capital follows a small letter
# ("choiceCorrect", "RTraw").
.task_name_words <- function(nm) {
  x <- gsub("([a-z0-9])([A-Z])", "\\1 \\2", nm, perl = TRUE)
  x <- gsub("(^|[^A-Za-z])(RT)(?=[a-z])", "\\1\\2 ", x, perl = TRUE)
  lapply(strsplit(tolower(x), "[^a-z0-9]+"), function(w) w[nzchar(w)])
}

# Whether each column name in `nm` is a column of right and wrong answers by
# its words: it has a word of .task_acc_words, not followed by a word of
# .task_answer_words (that is the right answer itself), and no word of
# .task_acc_not_words.
.task_acc_name <- function(nm) {
  vapply(.task_name_words(nm), function(w) {
    w <- sub("(?<=[a-z])[0-9]+$", "", w, perl = TRUE)
    at <- which(w %in% .task_acc_words)
    if (!length(at) || any(w %in% .task_acc_not_words)) return(FALSE)
    nxt <- c(w[-1], "")[at]
    any(!nxt %in% .task_answer_words)
  }, logical(1))
}

# Whether the values of `x` can be response times: at least 10 values that
# are numbers, 10 of them different, of which at least 90% are 0 or more. A
# trial without a response is often left empty, "null" or -1, so missing
# values, and a single negative number that many rows repeat (a code for no
# response), do not count against a column, as they do in .looks_like_rt()
# (which rejected 26 response-time columns of the jsPsych and Inquisit files
# of the evaluation for that reason).
.task_rt_values_ok <- function(x) {
  v <- .task_as_number(x)
  v <- v[is.finite(v)]
  if (length(unique(v[v < 0])) == 1) v <- v[v >= 0]
  length(v) >= 10 && length(unique(v)) >= 10 && mean(v >= 0) >= .9
}

# Which column of a table of trials holds what: a named vector with, for
# each standard column (.task_std_cols), the name of its source column, or NA.
# The response time is a column with such a name (.task_rt_name()) and such
# values (.task_rt_values_ok()); the accuracy a column of right and wrong
# answers by its name (.task_acc_name()) and values; of several, the one with a
# value in the most rows, and for the accuracy the one that goes with the
# response time ("key_resp.corr" with "key_resp.rt"). The participant is
# the column with a participant's name (.task_participant_re) and the most
# different values. `error` is TRUE when the accuracy column counts errors.
.task_roles <- function(df, software = NA_character_) {
  nm <- names(df)
  low <- tolower(trimws(nm))
  roles <- stats::setNames(rep(NA_character_, length(.task_std_cols)), .task_std_cols)
  filled <- function(j) sum(!is.na(.task_as_text(df[[j]])))
  most <- function(js) if (length(js)) js[which.max(vapply(js, filled, numeric(1)))] else integer(0)
  # (of several, the first in the table that is filled in at least half as
  # many rows as the fullest: versions of one experiment that ask two
  # questions in turn choose the same column, where the fullest changes)
  steady <- function(js) {
    if (length(js) < 2) return(js)
    n <- vapply(js, filled, numeric(1))
    js[n >= max(n) / 2][1]
  }
  # (the column of a practice screen only when there is no other: E-Prime
  # and PsychoPy record practice with objects of its own)
  not_practice <- function(js) {
    test <- js[!grepl(.task_practice_re, low[js], perl = TRUE)]
    if (length(test)) test else js
  }
  rt <- which(.task_rt_name(nm))
  rt <- rt[vapply(rt, function(j) .task_rt_values_ok(df[[j]]), logical(1))]
  # the response time of a rating (or a confidence judgement) only when
  # there is no other: then the rating is the task
  if (!length(rt)) {
    rt <- which(.task_rt_name(gsub("rating|confidence|conf", "", nm, ignore.case = TRUE)))
    rt <- rt[vapply(rt, function(j) .task_rt_values_ok(df[[j]]), logical(1))]
  }
  # lab.js names the time a screen was shown `duration`
  if (!length(rt) && identical(software, "lab.js")) rt <- which(low == "duration")
  # (a screen left with one key, "space" to go on, is no answer: its
  # response time only when there is no other)
  one_key <- vapply(rt, function(j) {
    keys <- paste0(sub("[._]rt$", "", low[j]), c(".keys", ".resp", ".response", "_keys"))
    k <- match(keys, low)
    k <- k[!is.na(k)]
    length(k) > 0 && length(unique(stats::na.omit(.task_as_text(df[[k[1]]])))) == 1
  }, logical(1))
  if (any(!one_key)) rt <- rt[!one_key]
  rt <- steady(not_practice(rt))
  if (length(rt)) roles[[".rt"]] <- nm[rt]

  # (OpenSesame names the accuracy of a response item `correct_<item>`)
  acc_named <- which(.task_acc_name(nm) | grepl("^correct_[a-z0-9_]*response$", low))
  scores_answers <- function(j, values = 2L) {
    v <- .task_as_correct(df[[j]])
    sum(!is.na(v)) >= 10 && length(unique(stats::na.omit(v))) == values
  }
  acc <- acc_named[vapply(acc_named, scores_answers, logical(1))]
  # (a column of answers that are all right, or all wrong, is taken as the
  # accuracy column only when other files of the task score both in it:
  # .task_adopt_correct(), #914)
  acc_one_value <- if (!length(acc))
    steady(not_practice(acc_named[vapply(acc_named, scores_answers, logical(1), values = 1L)]))
  if (length(acc) > 1 && length(rt)) {
    stem <- function(x) sub("[._ ]?(rt|acc|corr|correct|accuracy)$", "", x)
    paired <- acc[stem(low[acc]) == stem(low[rt])]
    if (length(paired)) acc <- paired
  }
  acc <- steady(not_practice(acc))
  if (length(acc)) roles[[".correct"]] <- nm[acc]

  prefix <- regexpr(.task_experiment_prefix_re, low, perl = TRUE)
  prefix <- ifelse(prefix > 0, substr(low, 1, attr(prefix, "match.length")), "")
  own_name <- substring(low, nchar(prefix) + 1L)
  who <- which((grepl(.task_participant_re, low, perl = TRUE) | grepl(.task_participant_re, own_name, perl = TRUE)) &
                 !grepl(.task_participant_not_re, low, perl = TRUE))
  who <- who[vapply(who, filled, numeric(1)) > 0]
  # (numbers with three or more decimals are a participant's mean or
  # standard deviation, or a clock time: "subjM", "subj_q_txt.started")
  who <- who[!vapply(who, function(j)
    mean(grepl("^-?[0-9]*[.][0-9]{3,}(e-?[0-9]+)?$", stats::na.omit(.task_as_text(df[[j]])))) > .5, logical(1))]
  # (experiments beside each other in one table: the participant of the
  # experiment of the response time)
  if (length(rt) && any(prefix[who] == prefix[rt])) who <- who[prefix[who] == prefix[rt]]
  if (length(who)) {
    k <- vapply(who, function(j) length(unique(stats::na.omit(.task_as_text(df[[j]])))), numeric(1))
    # (a column that differs in every row names no participant of a table of
    # trials: such a table has a row per participant)
    per_person <- nrow(df) > 1 && all(k == nrow(df))
    who <- who[k < nrow(df) | nrow(df) == 1]; k <- k[k < nrow(df) | nrow(df) == 1]
    # (a column that is empty in most of the trials, the rows with a response
    # time, names no participant of those trials when another is filled in
    # them: a recruitment code written once per participant beside
    # `participant`; its empty rows would count as one participant)
    if (length(who) > 1) {
      trials <- if (is.na(roles[[".rt"]])) rep(TRUE, nrow(df)) else !is.na(.task_as_text(df[[roles[[".rt"]]]]))
      n <- vapply(who, function(j) sum(!is.na(.task_as_text(df[[j]])[trials])), numeric(1))
      who <- who[n >= max(n) / 2]; k <- k[n >= max(n) / 2]
    }
    # (a column with two rows per value numbers something else, such as the
    # trials, when another has the rows of a participant: `id` beside
    # `Parti_ID`)
    per_value <- nrow(df) / k
    if (any(per_value >= .task_min_trials)) { who <- who[per_value >= 3]; k <- k[per_value >= 3] }
    if (length(who)) {
      strong <- which(!grepl(.task_participant_weak_re, low[who], perl = TRUE))
      if (length(strong)) { who <- who[strong]; k <- k[strong] }
      roles[[".participant"]] <- nm[who[which.max(k)]]
    }
    attr(roles, "per_participant") <- per_person
  }
  if (is.na(roles[[".participant"]])) {
    j <- .task_participant_unclear(df)
    if (length(j)) roles[[".participant"]] <- nm[j]
  }
  # without a participant's name: a column whose values each fill one
  # stretch of rows, as when the files of single participants are joined
  if (is.na(roles[[".participant"]])) {
    j <- .task_participant_runs(df, c(roles[[".rt"]], roles[[".correct"]]))
    if (length(j)) roles[[".participant"]] <- nm[j]
  }
  first <- function(re, not = integer(0)) {
    j <- setdiff(which(grepl(re, low, perl = TRUE)), not)
    j <- j[vapply(j, filled, numeric(1)) > 0]
    if (length(j)) nm[j[1]] else NA_character_
  }
  roles[[".trial"]] <- first(.task_trial_re)
  roles[[".block"]] <- first(.task_block_re)
  resp <- setdiff(which(grepl(.task_response_re, low, perl = TRUE)), c(rt, acc))
  if (length(resp) > 1 && length(rt)) {
    stem <- function(x) sub("[._ ]?(rt|keys|resp)$", "", x)
    paired <- resp[stem(low[resp]) == stem(low[rt])]
    if (length(paired)) resp <- paired
  }
  resp <- most(resp)
  if (length(resp)) roles[[".response"]] <- nm[resp]
  roles[[".stimulus"]] <- first(.task_stimulus_re, c(rt, acc, resp))
  kind <- which(low %in% .task_kind_cols)
  kind <- kind[vapply(kind, filled, numeric(1)) > 0]
  if (length(kind)) roles[[".kind"]] <- nm[kind[1]]
  attr(roles, "error") <- length(acc) > 0 && .task_is_error_col(nm[acc])
  if (length(acc_one_value)) attr(roles, "correct_one_value") <- nm[acc_one_value]
  roles
}

# Whether the columns of a text file are separated by spaces: as
# .csv_is_space_separated() says, or when its first lines (up to 6) hold no
# other separator outside quotes and each row has as many values as the
# first line has names (at least 3), or one more: R's write.table() starts
# each row with a row name that the line of names lacks.
.task_is_space_separated <- function(path) {
  if (isTRUE(.csv_is_space_separated(path))) return(TRUE)
  lines <- tryCatch(.utf8_lines(readLines(path, n = 20, warn = FALSE)), error = function(e) character(0))
  lines <- trimws(lines)
  lines <- utils::head(lines[nzchar(lines) & !startsWith(lines, "#")], 6)
  if (length(lines) < 2 || any(grepl("[,;\t|]", gsub("\"[^\"]*\"", "", lines)))) return(FALSE)
  n <- vapply(lines, function(l) length(tryCatch(
    scan(text = l, what = "", quote = "\"", quiet = TRUE, na.strings = character(0)),
    error = function(e) character(0))), integer(1), USE.NAMES = FALSE)
  n[1] >= 3 && (all(n[-1] == n[1]) || all(n[-1] == n[1] + 1L))
}

# Inquisit 3 writes a line with its version ("Inq.3.0.2.0") into its data
# file at the start of each session, between the rows of trials: with such
# a line as its second, the file is read without its line of column names.
# Returns the path of a temporary copy of the text file `path` without
# these lines, or `path` itself when its first 50 lines hold none.
.task_without_version_lines <- function(path) {
  ext <- tolower(tools::file_ext(path))
  if (!ext %in% c("dat", "txt", "iqdat")) return(path)
  re <- "^Inq\\.[0-9]+(\\.[0-9]+)*\\s*$"
  first <- tryCatch(suppressWarnings(readLines(path, n = 50L, warn = FALSE)), error = function(e) character(0))
  if (!any(grepl(re, first, useBytes = TRUE))) return(path)
  lines <- readLines(path, warn = FALSE)
  out <- tempfile(fileext = paste0(".", ext))
  writeLines(lines[!grepl(re, lines, useBytes = TRUE)], out, useBytes = TRUE)
  out
}

# The table of a data file, read whole with the reader of the data checks
# (.data_read_head_impl()). That reader takes a text file whose columns are
# separated by spaces as one column (see .csv_is_space_separated()); such a
# file is read here with spaces as the separator.
.task_read_table <- function(path) {
  ext <- tolower(tools::file_ext(path))
  clean <- .task_without_version_lines(path)
  cleaned <- !identical(clean, path)
  if (cleaned) {
    on.exit(unlink(clean), add = TRUE)
    path <- clean
  }
  if (ext %in% c("csv", "txt", "dat", "tab", "table") && .task_is_space_separated(path)) {
    df <- tryCatch(utils::read.table(path, header = .detect_header(path, " "), quote = "\"", fill = TRUE,
                                     comment.char = "", check.names = FALSE), error = function(e) NULL)
    if (is.data.frame(df) && ncol(df) >= 3) return(df)
  }
  # (the table the data checks read earlier in this run, when there is one)
  if (cleaned) return(suppressWarnings(.data_read_head_impl(path, n_rows = Inf)))
  .session_file_cached("data_read_head", path, list(n_rows = Inf, sheet = NULL)) %||%
    suppressWarnings(.data_read_head_impl(path, n_rows = Inf))
}

# The table of trials a JSON file holds, or NULL: an array of objects (as
# jsPsych saves its data), one object or one array per line (JSON lines, as
# JATOS saves one participant per line), or an object with such an array
# among its members. A member that is itself an object becomes columns
# ("response.key"); a member that is an array becomes text. A file of more
# than `max_bytes` is not read.
.task_json_table <- function(path, max_bytes = 50 * 1024^2) {
  if (is.na(file.size(path)) || file.size(path) > max_bytes) return(NULL)
  txt <- tryCatch(readLines(path, warn = FALSE, encoding = "UTF-8"), error = function(e) character(0))
  txt <- txt[nzchar(trimws(txt))]
  if (!length(txt)) return(NULL)
  txt[1] <- sub("^\ufeff", "", txt[1])
  parse <- function(s) tryCatch(jsonlite::fromJSON(s, flatten = TRUE), error = function(e) NULL)
  x <- parse(paste(txt, collapse = "\n"))
  # (one value per line)
  if (is.null(x) && length(txt) > 1) x <- parse(paste0("[", paste(sub(",\\s*$", "", txt), collapse = ","), "]"))
  .task_json_frame(x)
}

# The table in the parsed JSON `x` (see .task_json_table()), or NULL.
.task_json_frame <- function(x, depth = 0L) {
  if (is.data.frame(x)) {
    if (!nrow(x) || !ncol(x)) return(NULL)
    # (an array in a cell: its values as text)
    x[] <- lapply(x, function(col) if (is.list(col)) vapply(col, function(v)
      if (!length(v)) NA_character_ else paste(unlist(v), collapse = ", "), "") else col)
    return(x)
  }
  if (!is.list(x) || !length(x) || depth > 2L) return(NULL)
  parts <- Filter(Negate(is.null), lapply(x, .task_json_frame, depth = depth + 1L))
  if (!length(parts)) return(NULL)
  if (is.null(names(x))) {
    # an array of arrays: the rows of each (a participant, a session), numbered
    for (i in seq_along(parts)) parts[[i]]$json_record <- i
    cols <- unique(unlist(lapply(parts, names)))
    # (joined as text, as a member can be a number in one part and text
    # in another, and then given the type its values have)
    all_rows <- do.call(rbind, lapply(parts, function(d) {
      for (cn in setdiff(cols, names(d))) d[[cn]] <- NA
      d <- d[cols]
      d[] <- lapply(d, as.character)
      d
    }))
    all_rows[] <- lapply(all_rows, utils::type.convert, as.is = TRUE)
    return(all_rows)
  }
  # an object: its member with the most rows
  parts[[which.max(vapply(parts, nrow, integer(1)))]]
}

# The tables of trials a MATLAB file holds, by the names of its variables,
# or NULL. A structure is a table when its fields hold one value per trial:
# lists of the same length (the most common one, of at least `min_rows`),
# or matrices of the same size, as Psychtoolbox programs keep blocks by
# trials (the cells of each matrix are the rows, numbered in `mat_row` and
# `mat_column`); so is a structure array with one element per trial. A
# matrix outside a structure has no column names and is not read. Needs the
# package R.matlab, which reads files up to MATLAB version 7 (not 7.3). A
# file of more than `max_bytes` is not read.
# (the two columns that number the cells of the matrices: they fill
# stretches of rows as a participant's do, and name none)
.task_mat_index_cols <- c("mat_row", "mat_column")
.task_mat_frames <- function(path, min_rows = 10L, max_bytes = 50 * 1024^2) {
  if (!requireNamespace("R.matlab", quietly = TRUE)) return(NULL)
  if (is.na(file.size(path)) || file.size(path) > max_bytes) return(NULL)
  x <- tryCatch(suppressWarnings(R.matlab::readMat(path)), error = function(e) NULL)
  if (!is.list(x)) return(NULL)
  Filter(Negate(is.null), lapply(x, function(s) tryCatch(.task_mat_frame(s, min_rows), error = function(e) NULL)))
}

# The table in one structure `s` of a MATLAB file as R.matlab reads it (a
# list with its fields along the first dimension), or NULL.
.task_mat_frame <- function(s, min_rows = 10L) {
  fields <- dimnames(s)[[1]]
  if (!is.list(s) || is.null(fields) || !length(fields)) return(NULL)
  # the value of a field as one column or one matrix, or NULL when it is none
  column <- function(v) {
    while (is.list(v) && length(v) == 1) v <- v[[1]]
    if (is.list(v)) {
      one <- vapply(v, function(e) {
        while (is.list(e) && length(e) == 1) e <- e[[1]]
        is.atomic(e) && length(e) <= 1
      }, logical(1))
      if (!all(one)) return(NULL)
      return(unlist(lapply(v, function(e) { e <- unlist(e); if (length(e)) e else NA })))
    }
    if (!is.atomic(v)) return(NULL)
    if (is.character(v) || is.null(dim(v)) || min(dim(v)) == 1) return(as.vector(v))
    if (length(dim(v)) == 2) v else NULL
  }
  cols <- if (prod(dim(s)[-1]) == 1) {
    lapply(stats::setNames(seq_along(fields), fields), function(i) column(s[[i]]))
  } else {
    # a structure array: one element per trial, each field one value
    m <- matrix(s, nrow = length(fields))
    lapply(stats::setNames(seq_along(fields), fields), function(i) column(m[i, ]))
  }
  cols <- Filter(Negate(is.null), cols)
  if (!length(cols)) return(NULL)
  shape <- vapply(cols, function(v) if (is.matrix(v)) paste(dim(v), collapse = "x") else as.character(length(v)), "")
  enough <- vapply(cols, length, integer(1)) >= min_rows
  if (!any(enough)) return(NULL)
  most <- names(which.max(table(shape[enough])))
  cols <- cols[shape == most]
  if (length(cols) < 2) return(NULL)
  if (is.matrix(cols[[1]])) {
    at <- stats::setNames(list(as.vector(row(cols[[1]])), as.vector(col(cols[[1]]))), .task_mat_index_cols)
    cols <- c(at, lapply(cols, as.vector))
  }
  as.data.frame(cols, check.names = FALSE)
}

# The tables of a file that can hold several, by name: the sheets of a
# spreadsheet and the data frames of an R workspace (.RData, .rda, or an
# .rds made with save()), of which the reader of the data checks reads one
# (the first sheet, the largest data frame). NULL for a file of another
# kind, with one sheet or data frame, or that cannot be read: its one table
# is read by .task_file_tables(). At most `max_tables` tables; a sheet of
# notes (.sheet_is_notes()) is left out. With `min_tables` 1, the one data
# frame of an R workspace is returned too, so that the workspace is loaded
# once; so are the table of a JSON file (.task_json_table(); also a text
# file that holds JSON) and the tables of a MATLAB file
# (.task_mat_frames()), which no other reader reads.
.task_json_exts <- c("json", "jsonl", "ndjson")
.task_file_frames <- function(path, max_tables = 30L, min_tables = 2L) {
  ext <- tolower(tools::file_ext(path))
  if (ext %in% c("xlsx", "xls")) {
    sheets <- tryCatch(.excel_sheets_safe(path), error = function(e) character(0))
    sheets <- utils::head(sheets[!.sheet_is_notes(sheets)], max_tables)
    if (length(sheets) < 2) return(NULL)
    frames <- lapply(stats::setNames(nm = sheets), function(sh)
      .session_file_cached("data_read_head", path, list(n_rows = Inf, sheet = sh)) %||%
        tryCatch(suppressWarnings(.data_read_head_impl(path, n_rows = Inf, sheet = sh)), error = function(e) NULL))
  } else if (ext %in% c("rdata", "rda") || (ext == "rds" && isTRUE(tryCatch(.rds_is_workspace(path), error = function(e) FALSE)))) {
    # in a separate process: restoring a workspace can stop R (see
    # .read_rdata_isolated())
    frames <- tryCatch(.run_memory_guarded(function(path) {
      con <- file(nullfile(), open = "wt"); sink(con, type = "message")
      e <- new.env()
      ok <- tryCatch({ load(path, envir = e); TRUE }, error = function(x) FALSE)
      sink(type = "message"); close(con)
      if (!ok) return(list())
      lapply(Filter(is.data.frame, as.list(e)), function(d) as.data.frame(d))
    }, list(path = path), what = basename(path)), error = function(e) list())
    if (length(frames) < min_tables) return(NULL)
    frames <- utils::head(frames[order(names(frames))], max_tables)
  } else if (ext == "mat") {
    frames <- utils::head(.task_mat_frames(path), max_tables)
    if (length(frames) < min_tables) return(NULL)
  } else if (min_tables <= 1 && (ext %in% .task_json_exts || isTRUE(.text_holds_json(path)))) {
    frames <- list(json = .task_json_table(path))
  } else return(NULL)
  frames <- Filter(function(d) is.data.frame(d) && nrow(d) > 0 && ncol(d) > 0, frames)
  if (!length(frames)) return(NULL)
  lapply(frames, function(d) tryCatch(.plain_table(d), error = function(e) d))
}

# The column names of a data file, read from as little of it as its format
# allows (the first line of a delimited text file); character(0) when it
# cannot be read.
.task_file_columns <- function(path) {
  ext <- tolower(tools::file_ext(path))
  if (ext %in% c("csv", "tsv", "dat", "iqdat", "txt", "tab")) {
    return(tryCatch(suppressWarnings({
      # (a UTF-16 file, as E-Prime writes, from a UTF-8 copy)
      path <- .utf16_as_utf8(path)
      con <- file(path, encoding = "UTF-8-BOM")
      on.exit(close(con), add = TRUE)
      line <- .utf8_lines(readLines(con, n = 1L, warn = FALSE))
      if (!length(line)) character(0) else {
        seps <- c(",", "\t", ";")
        sep <- if (ext == "iqdat") "\t" else seps[which.max(vapply(seps, function(s)
          sum(gregexpr(s, line, fixed = TRUE)[[1]] > 0L), integer(1)))]
        cols <- scan(text = line, what = "", sep = sep, quote = "\"", quiet = TRUE, na.strings = character(0))
        # (columns separated by spaces)
        if (length(cols) == 1 && ext != "iqdat" && .task_is_space_separated(path))
          cols <- scan(text = line, what = "", quote = "\"", quiet = TRUE, na.strings = character(0))
        cols
      }
    }), error = function(e) character(0)))
  }
  df <- tryCatch(suppressWarnings(.data_read_head_impl(path, n_rows = 5)), error = function(e) NULL)
  if (is.data.frame(df)) names(df) else character(0)
}

# Whether a file with the column names `columns` can be a table of trials:
# one of them is a response time or an accuracy by its name.
.task_columns_screen <- function(columns) {
  low <- tolower(columns)
  any(.task_rt_name(columns)) ||
    # (the response time of a rating, as .task_roles() takes it)
    any(.task_rt_name(gsub("rating|confidence|conf", "", columns, ignore.case = TRUE))) ||
    any(.task_acc_name(columns)) ||
    all(c("sender", "ended_on", "duration") %in% low)
}

# The trials of one data file as tables: `tables`, one per task the file
# holds, named by the task's name in the file ("" when the file names none);
# `label_source`, where those names are from; `software`, what wrote the
# file (NA for a table the authors made); `roles`, the source column of each
# standard column (.task_roles()). Each table has the file's own columns and
# the standard ones (.task_std_cols). NULL for a file that has neither
# response times nor right and wrong answers, or cannot be read. With `df`,
# a table of the file that was read already (.task_file_frames()), the
# file is not read.
.task_file_tables <- function(path, df = NULL) {
  ext <- tolower(tools::file_ext(path))
  experiment <- NA_character_
  eprime <- is.null(df) && ext %in% c("txt", "edat", "edat2") && .eprime_is_export(path)
  if (!is.null(df)) {
    # (one of several tables of the file, read by .task_file_frames())
  } else if (eprime) {
    # an E-Prime text export: a block of "Field: value" lines per trial
    parsed <- tryCatch(.bh_parse_eprime(path), error = function(e) NULL)
    if (is.null(parsed) || !length(parsed$trials)) return(NULL)
    fields <- unique(unlist(lapply(parsed$trials, names)))
    df <- as.data.frame(lapply(stats::setNames(fields, fields), function(f)
      vapply(parsed$trials, function(t) as.character(t[[f]] %||% NA_character_)[1], character(1))),
      check.names = FALSE)
    df$Subject <- as.character(parsed$header[["Subject"]] %||% NA_character_)
    experiment <- as.character(parsed$header[["Experiment"]] %||% NA_character_)
  } else if (ext == "iqdat") {
    df <- tryCatch(.read_delim_fast(path, "\t", header = TRUE), error = function(e) NULL)
  } else {
    df <- tryCatch(.task_read_table(path), error = function(e) NULL)
  }
  if (!is.data.frame(df) || !nrow(df) || !ncol(df)) return(NULL)
  df <- tryCatch(.plain_table(df), error = function(e) df)
  df[] <- lapply(df, function(x) if (is.factor(x)) as.character(x) else x)
  software <- if (eprime) "E-Prime" else .task_software(df)
  roles <- .task_roles(df, software)
  if (is.na(roles[[".rt"]]) && is.na(roles[[".correct"]])) return(NULL)
  # a table with a row per participant holds their summaries, not trials
  if (isTRUE(attr(roles, "per_participant"))) return(NULL)
  if (is.na(roles[[".participant"]]) && is.na(roles[[".rt"]]) && is.na(software) && .task_is_survey(df)) return(NULL)
  # (files joined with their headings: a row that repeats the names of the
  # columns is no trial, and its "subject" no participant)
  if (!is.na(roles[[".participant"]])) {
    heading <- .task_as_text(df[[roles[[".participant"]]]]) %in% trimws(roles[[".participant"]])
    if (any(heading) && !all(heading)) df <- df[!heading, , drop = FALSE]
  }
  df <- .task_standardise(df, roles)

  phases <- NULL
  out <- function(tables, source) list(software = software, roles = roles, tables = tables,
                                       label_source = source, phases = phases)
  # each part of a divided table has the columns of its own rows: PsychoPy
  # writes the response time of each routine in that routine's own column
  out_parts <- function(tables, source) {
    parts <- lapply(tables, function(tbl) .task_part_roles(tbl, roles, software))
    parts <- Filter(Negate(is.null), parts)
    if (!length(parts)) return(NULL)
    res <- out(lapply(parts, `[[`, "table"), source)
    res$table_roles <- lapply(parts, `[[`, "roles")
    res
  }
  if (!is.na(experiment))
    return(out(stats::setNames(list(df), experiment), "the experiment's name in the E-Prime file"))
  # a column that names the task, or the part of the study, a row belongs
  # to: a table can hold several tasks. A column that divides the table
  # names the tasks (by its values, with the column's name before a number,
  # and after the name of a task column with one value); else a task column
  # with one value names the table's one task.
  cand <- names(df)[tolower(names(df)) %in% c(.task_task_cols, .task_stage_cols)]
  if (identical(software, "PsychoPy")) {
    df$.loop <- .task_psychopy_loop(df)
    if (any(!is.na(df$.loop))) cand <- c(cand, ".loop")
  }
  source_of <- function(cn) if (cn == ".loop") "PsychoPy's loops" else paste("the column", cn)
  split_by <- lapply(cand, function(cn) .task_split_values(.task_as_text(df[[cn]]), df$.participant))
  n_values <- vapply(split_by, function(t) length(unique(stats::na.omit(t))), integer(1))
  one <- which(n_values == 1 & tolower(cand) %in% .task_task_cols)[1]
  # a column of parts that lists phases (learning, test) does not divide the
  # table: the phases belong to one task, and are listed with it
  # (by the column's own values: practice and test are phases too)
  phase_like <- tolower(cand) %in% .task_stage_cols &
    vapply(cand, function(cn) cn != ".loop" && .task_phase_values(.task_as_text(df[[cn]])), logical(1))
  if (any(phase_like)) phases <- sort(unique(stats::na.omit(.task_as_text(df[[cand[which(phase_like)[1]]]]))))
  several <- which(n_values > 1 & !phase_like)[1]
  if (!is.na(several)) {
    task <- split_by[[several]]
    numbered <- grepl("^[0-9.]+$", task)
    task[numbered] <- paste(cand[several], task[numbered])
    if (!is.na(one)) task <- paste(stats::na.omit(split_by[[one]])[1], task)[seq_along(task)]
    task[is.na(split_by[[several]])] <- NA
    # (rows without a task are no trials of any task)
    keep <- !is.na(task)
    return(out_parts(split(df[keep, , drop = FALSE], task[keep]), source_of(cand[several])))
  }
  if (!is.na(one)) {
    keep <- !is.na(split_by[[one]])
    return(out(split(df[keep, , drop = FALSE], split_by[[one]][keep]), source_of(cand[one])))
  }
  out(stats::setNames(list(df), ""), NULL)
}

# A column that numbers the occasions of one participant (a session, a run,
# a day), by its name: its values fill stretches of rows as a participant's
# do, but name no participant.
.task_occasion_re <- "^(session|sess|run|day|visit|wave|time[._ ]?point|occasion)s?[._ ]?(nr|no|num|number|index)?$"

# The column of `df` that names its participants by how the rows are
# ordered (its position, or integer(0)): each of its values fills one
# unbroken stretch of rows, of at least .task_min_trials rows (median), and
# it has at least 3 values. A column named as a block, trial, condition,
# stimulus, response, part of the study or occasion (.task_occasion_re) is
# none; nor one of at most 12
# words without digits (blocked conditions: "happy", "sad", "neutral").
# Of several, the one with the most values. `not`: the names of columns
# already given another role.
.task_participant_runs <- function(df, not = character(0)) {
  if (nrow(df) < 3 * .task_min_trials) return(integer(0))
  low <- tolower(trimws(names(df)))
  skip <- names(df) %in% not | grepl(.task_block_re, low, perl = TRUE) |
    grepl(.task_trial_re, low, perl = TRUE) | grepl(.task_condition_name_re, low, perl = TRUE) |
    grepl(.task_stimulus_re, low, perl = TRUE) | grepl(.task_response_re, low, perl = TRUE) |
    low %in% c(.task_kind_cols, .task_task_cols, .task_stage_cols, .task_part_cols) |
    grepl(.task_occasion_re, low, perl = TRUE) | low %in% .task_mat_index_cols |
    .task_rt_name(names(df)) | .task_acc_name(names(df))
  best <- integer(0); most <- 0
  for (j in which(!skip)) {
    v <- df[[j]]
    if (is.numeric(v) && any(v != round(v), na.rm = TRUE)) next
    v <- .task_as_text(v)
    if (anyNA(v)) next
    runs <- rle(v)$lengths
    n <- length(unique(v))
    if (n < 3 || length(runs) != n || stats::median(runs) < .task_min_trials) next
    if (n <= 12 && !any(grepl("[0-9]", v))) next
    if (any(grepl(.task_condition_value_re, unique(v), perl = TRUE))) next
    if (n > most) { best <- j; most <- n }
  }
  best
}

# The column of `df` that names its participants by a name that can also be
# something else (.task_participant_unclear_re; its position, or
# integer(0)): it has at least 2 values, with at least .task_min_trials rows
# each (the median). The values of a column called only "name" or "num" must
# also each fill one or two stretches of rows (on average), as when the
# files of participants are joined: the names of pictures change from trial
# to trial.
.task_participant_unclear <- function(df) {
  low <- tolower(trimws(names(df)))
  js <- which(grepl(.task_participant_unclear_re, low, perl = TRUE))
  js <- js[order(low[js] %in% c("name", "num"))]
  for (j in js) {
    v <- .task_as_text(df[[j]])
    v <- v[!is.na(v) & v != names(df)[j]]
    n <- length(unique(v))
    if (n < 2 || stats::median(table(v)) < .task_min_trials) next
    if (low[j] %in% c("name", "num") && length(rle(v)$lengths) > 2 * n) next
    return(j)
  }
  integer(0)
}

# Whether the table `df`, in which no participant and no response time was
# found, is a table with a row per person or per item: it has columns that
# Qualtrics writes, or an identifier that differs in nearly every row (a
# column called an ID, not that of a trial or an item shown; or a first
# column without a name that holds text). Its "correct" column is then the
# answer to a question of a survey, or something said of the item.
.task_is_survey <- function(df) {
  low <- gsub("[^a-z]+", "", tolower(names(df)))
  qualtrics <- c("startdate", "enddate", "recordeddate", "responseid", "durationinseconds",
                 "distributionchannel", "userlanguage", "progress")
  if (sum(qualtrics %in% low) >= 3) return(TRUE)
  differs <- function(x) {
    v <- .task_as_text(x)
    v <- v[!is.na(v)]
    length(v) >= .95 * nrow(df) && length(unique(v)) >= .95 * nrow(df)
  }
  words <- .task_name_words(names(df))
  id <- vapply(words, function(w) any(w %in% c("id", "ids")) &&
    !any(w %in% c("trial", "stim", "stimulus", "item", "event", "node", "image", "row", "index")), logical(1))
  if (any(vapply(df[id], differs, logical(1)))) return(TRUE)
  names(df)[1] %in% c("", "V1", "X", "...1", "Unnamed: 0") && !is.numeric(df[[1]]) &&
    all(is.na(.task_as_number(df[[1]]))) && differs(df[[1]])
}

# The table `df` with the standard columns (.task_std_cols) taken from its
# columns `roles` (.task_roles()).
.task_standardise <- function(df, roles) {
  get <- function(s) if (is.na(roles[[s]])) rep(NA, nrow(df)) else df[[roles[[s]]]]
  correct <- .task_as_correct(get(".correct"))
  if (isTRUE(attr(roles, "error"))) correct <- !correct
  df$.participant <- .task_as_text(get(".participant"))
  df$.block <- .task_as_text(get(".block"))
  df$.trial <- .task_as_text(get(".trial"))
  df$.rt <- .task_as_number(get(".rt"))
  # (-1 and the like: no response)
  df$.rt[!is.na(df$.rt) & df$.rt < 0] <- NA
  df$.correct <- correct
  df$.response <- .task_as_text(get(".response"))
  df$.stimulus <- .task_as_text(get(".stimulus"))
  df$.kind <- .task_as_text(get(".kind"))
  df
}

# One part of a divided table (.task_file_tables()) with the roles of the
# columns filled in its own rows, as `list(table, roles)`; the participant
# column stays the whole table's (`roles`). NULL for a part with neither
# response times nor right and wrong answers.
.task_part_roles <- function(tbl, roles, software) {
  own <- setdiff(names(tbl), c(.task_std_cols, ".file", ".loop"))
  filled <- own[vapply(own, function(cn) any(!is.na(.task_as_text(tbl[[cn]]))), logical(1))]
  part <- .task_roles(tbl[filled], software)
  part[[".participant"]] <- roles[[".participant"]]
  if (is.na(part[[".rt"]]) && is.na(part[[".correct"]])) return(NULL)
  if (identical(unname(part[c(".rt", ".correct")]), unname(roles[c(".rt", ".correct")])))
    return(list(table = tbl, roles = roles))
  list(table = .task_standardise(tbl, part), roles = part)
}

# Tables of files of one task as one table: the columns of all of them, NA
# where a file does not have a column.
.task_bind <- function(tables) {
  if (length(tables) == 1) return(tables[[1]])
  cols <- unique(unlist(lapply(tables, names)))
  # column by column: rbind() of hundreds of tables took a fifth of the time
  # of a task of 345 files (not for a column that is a list or has a class,
  # which rbind() joins in its own way)
  plain <- all(vapply(tables, function(d) all(vapply(d, function(x) is.atomic(x) && (!is.object(x) || is.factor(x)),
                                                     logical(1))), logical(1)))
  if (plain) {
    n <- vapply(tables, nrow, integer(1))
    out <- lapply(stats::setNames(cols, cols), function(cn) unlist(lapply(seq_along(tables), function(i) {
      x <- tables[[i]][[cn]]
      if (is.null(x)) return(rep(NA, n[i]))
      # (a column of numbers in one file and of text in another)
      if (cn == ".rt") as.numeric(x) else if (is.factor(x) || is.numeric(x)) as.character(x) else x
    }), use.names = FALSE))
    return(structure(out, class = "data.frame", row.names = .set_row_names(sum(n))))
  }
  do.call(rbind, lapply(tables, function(d) {
    for (cn in setdiff(cols, names(d))) d[[cn]] <- NA
    d <- d[cols]
    # (a column of numbers in one file and of text in another)
    d[] <- lapply(d, function(x) if (is.factor(x) || is.numeric(x)) as.character(x) else x)
    d$.rt <- as.numeric(d$.rt)
    d
  }))
}

# The task of each row, from the values `task` of a column that names the
# task or the part of the study (.task_file_tables()), for the rows of the
# participants `who`; NULL when the column does not divide the table into
# tasks. A value that names practice or a part of a trial gives its rows to
# the task that follows it for that participant (else the one before it), so
# practice stays with its task; the rows of an instruction or end screen
# belong to no task. The column
# divides the table when it has at most 12 tasks, none of them a condition
# (congruent, valid), and the tasks come one after another: a task that
# changes from trial to trial (task switching) is a condition of one task,
# so a participant's rows of the same task in a row must be at least
# .task_min_trials on average (the median over participants).
.task_split_values <- function(task, who) {
  lv <- tolower(task)
  # (an instruction or end screen belongs to no task, nor does a part of
  # questions or a check of the instructions)
  task[grepl(.task_not_trial_re, lv, perl = TRUE) | grepl(.task_not_task_re, lv, perl = TRUE)] <- NA
  minor <- !is.na(task) & (lv %in% .task_part_words | grepl(.task_practice_re, lv))
  # blocks of one task ("block1", "block2"): values that differ only by a
  # number at the end and that the same participant has are one task
  # (between participants, "experiment 1" and "experiment 2" stay apart)
  base <- sub("[_ .-]*[0-9]+$", "", task)
  numbered <- !is.na(task) & !minor & base != task & nzchar(base)
  if (any(numbered)) {
    w <- who; w[is.na(w)] <- ""
    per <- tapply(task[numbered], paste(w[numbered], base[numbered]), function(x) length(unique(x)))
    if (stats::median(per) > 1) task[numbered] <- base[numbered]
  }
  values <- unique(task[!is.na(task) & !minor])
  if (!length(values) || length(values) > 12) return(NULL)
  if (any(grepl(.task_condition_value_re, tolower(values), perl = TRUE))) return(NULL)
  major <- !is.na(task) & !minor
  who[is.na(who)] <- ""
  by_who <- split(seq_along(task), factor(who, levels = unique(who)))
  run_length <- vapply(by_who, function(i) {
    x <- task[i][major[i]]
    if (length(x)) length(x) / length(rle(x)$lengths) else NA_real_
  }, numeric(1))
  if (length(values) > 1 && stats::median(run_length, na.rm = TRUE) < .task_min_trials) return(NULL)
  if (any(minor)) {
    task[minor] <- NA
    for (i in by_who) {
      x <- task[i]
      nxt <- rev(.task_carry(rev(x)))
      fill <- ifelse(is.na(nxt), .task_carry(x), nxt)
      task[i][minor[i]] <- fill[minor[i]]
    }
  }
  task
}

# The PsychoPy loop each row of the table `df` was written in: the innermost
# loop (of those whose `<loop>.thisN` is filled in the row, the one with the
# fewest rows), without a number at the end of its name ("trials_2" is
# "trials"); loops that take turns count as one, named by the largest. NA
# for a row written outside every loop.
.task_psychopy_loop <- function(df) {
  cols <- grep("[.]thisN$", names(df), value = TRUE)
  loop <- rep(NA_character_, nrow(df))
  if (!length(cols)) return(loop)
  filled <- vapply(cols, function(cn) !is.na(.task_as_text(df[[cn]])), logical(nrow(df)))
  if (is.null(dim(filled))) filled <- matrix(filled, nrow = nrow(df))
  for (j in order(colSums(filled), decreasing = TRUE)) loop[filled[, j]] <- cols[j]
  loop <- sub("[.]thisN$", "", loop)
  loop <- sub("[_ .-]*[0-9]+$", "", loop)
  # loops that take turns (a trial loop and the loop that repeats a wrong
  # answer, rating questions after each film clip) are one part: loops
  # that follow each other at least twice per participant on average are
  # put together when they record the same response (a column of response
  # times, keys or right answers filled in both), under the name of the one
  # with the most rows
  who <- df$.participant %||% rep("", nrow(df))
  who[is.na(who)] <- ""
  pairs <- unlist(lapply(split(loop, factor(who, levels = unique(who))), function(x) {
    x <- rle(x[!is.na(x)])$values
    if (length(x) > 1) paste(pmin(x[-length(x)], x[-1]), pmax(x[-length(x)], x[-1]), sep = "\x01")
  }))
  turns <- table(pairs)
  turns <- names(turns)[turns >= 2 * length(unique(who))]
  # (and that record the same response, or that both run in stretches too
  # short to be a task, as two rating questions that follow each clip: a
  # loop of eye-tracker checks between long stretches of trials, with a
  # response of its own, is a part of its own)
  answer_cols <- names(df)[.task_rt_name(names(df)) | grepl("[.](corr|keys|resp|response)$", names(df))]
  answers <- lapply(split(seq_len(nrow(df)), factor(loop)), function(i)
    answer_cols[vapply(answer_cols, function(cn) any(!is.na(.task_as_text(df[[cn]][i]))), logical(1))])
  stretches <- do.call(rbind, lapply(split(loop, factor(who, levels = unique(who))), function(x) {
    r <- rle(x[!is.na(x)])
    data.frame(loop = r$values, rows = r$lengths)
  }))
  short <- if (length(stretches)) tapply(stretches$rows, stretches$loop, stats::median) < .task_min_trials
  turns <- Filter(function(pr) {
    ab <- strsplit(pr, "\x01")[[1]]
    length(intersect(answers[[ab[1]]], answers[[ab[2]]])) > 0 || all(short[ab] %in% TRUE)
  }, turns)
  if (length(turns)) {
    group <- stats::setNames(unique(stats::na.omit(loop)), unique(stats::na.omit(loop)))
    for (pr in strsplit(turns, "\x01")) {
      a <- group[[pr[1]]]; b <- group[[pr[2]]]
      group[group == b] <- a
    }
    size <- table(loop)
    # (named by what their names share, "questions" of "questions1" and
    # "questions2", so that versions of the experiment get one name; else
    # by the largest)
    named <- vapply(split(names(group), group), function(g) {
      big <- g[size[g] >= max(size[g]) / 4]
      if (length(big) > 1) {
        ch <- strsplit(big, "")
        k <- 0
        while (k < min(lengths(ch)) && length(unique(vapply(ch, `[`, "", k + 1))) == 1) k <- k + 1
        common <- sub("[_ .-]*[0-9]*$", "", substr(big[1], 1, k))
        if (nchar(common) >= 3) return(common)
      }
      g[which.max(size[g])]
    }, "")
    loop <- unname(named[group[loop]])
  }
  loop
}

# Each missing value of `x` replaced by the last value before it.
.task_carry <- function(x) {
  ok <- !is.na(x)
  if (!any(ok)) return(x)
  idx <- cumsum(ok)
  out <- x[ok][pmax(idx, 1)]
  out[idx == 0] <- NA
  out
}

# A short text that two task tables with the same trials share: the number
# of rows and participants, and the sums of the response times and of the
# right answers.
.task_fingerprint <- function(d) {
  paste(nrow(d), length(unique(d$.participant)),
        signif(sum(d$.rt, na.rm = TRUE), 10), sum(d$.correct, na.rm = TRUE))
}

# Which rows of a task table are trials (`trial`), and which of those are
# practice (`practice`). A trial has an answer that was scored (when the
# file scores answers) or a response time (when it does not), and is no
# screen of instructions, fixation cross or questionnaire page; in Gorilla
# data it is a response event; and its kind of row repeats (at least three
# times per participant, the median).
.task_trial_rows <- function(d) {
  # whether a value of any of the columns `cols` matches `re`, per row
  any_match <- function(cols, re) {
    out <- rep(FALSE, nrow(d))
    for (cn in cols[!is.na(cols)]) out <- out | grepl(re, tolower(as.character(d[[cn]])), perl = TRUE)
    out
  }
  low <- tolower(names(d))
  part_cols <- c(".kind", names(d)[low %in% .task_part_cols])
  not_trial <- any_match(part_cols, .task_not_trial_re)
  scored <- !is.na(d$.correct)
  trial <- (if (any(scored)) scored else !is.na(d$.rt)) & !not_trial
  # Gorilla writes a row per event of a screen: a trial is a response event
  response_type <- names(d)[low %in% c("response type", "response.type", "response_type")]
  zone_type <- names(d)[low %in% c("zone type", "zone.type", "zone_type")]
  event <- if (length(response_type)) tolower(.task_as_text(d[[response_type[1]]])) == "response" else
    if (length(zone_type)) grepl("^response", tolower(.task_as_text(d[[zone_type[1]]])))
  if (!is.null(event) && any(trial & event %in% TRUE)) trial <- trial & event %in% TRUE
  # a kind of row (in the software's own words: jsPsych's plugin and the
  # researcher's name for the part, Inquisit's trialcode, E-Prime's
  # procedure) is a kind of trial only when it repeats: a screen that comes
  # once or twice per participant is no trial, even with a response time
  kind_cols <- names(d)[low %in% c(.task_kind_cols, .task_part_cols, ".loop")]
  if (length(kind_cols) && any(trial)) {
    kind <- do.call(paste, c(lapply(d[kind_cols], as.character), sep = "\x01"))
    who <- d$.participant
    who[is.na(who)] <- ""
    if (length(unique(kind[trial])) <= 30) {
      n <- tapply(trial, list(kind, who), sum)
      n[n == 0] <- NA
      typical <- apply(n, 1, stats::median, na.rm = TRUE)
      practice_kind <- grepl(.task_practice_re, tolower(names(typical)), perl = TRUE)
      repeats <- names(typical)[typical >= 3 | practice_kind]
      if (any(trial & kind %in% repeats)) trial <- trial & kind %in% repeats
    }
  }
  practice_col <- names(d)[tolower(names(d)) %in% c("practice", "is_practice", "ispractice")]
  flagged <- rep(FALSE, nrow(d))
  for (cn in practice_col) flagged <- flagged | (.task_as_correct(d[[cn]]) %in% TRUE)
  practice <- trial & (flagged | any_match(c(part_cols, ".block"), .task_practice_re))
  # when every trial is practice by its name, that part is the task itself:
  # the training phase of a learning task, whose test is not scored
  if (any(trial) && all(practice[trial])) practice[] <- FALSE
  list(trial = trial, practice = practice)
}

# The column that holds the condition of a trial (congruent or incongruent,
# go or no-go), found among the file's own columns in the rows `rows`, the
# trials. A condition column has 2 to 12 values that each take at least 2%
# of the trials, is filled in for at least half of them, and changes within
# a participant. Each such column gets points (.task_condition_points()),
# and the one with the most is the condition when it has at least
# .task_condition_min points; NULL when none has. A task often has two or
# three factors: the next columns with enough points are the attribute
# `others` of the name (at most 3, the best first). `cols` are the source
# columns of the standard columns, which cannot be the condition, except
# the kind of row. `code_words`: the names the authors' scripts use
# (.task_code_words()), with those they divide the data by.
.task_condition_column <- function(d, rows, cols, format = NULL, code_words = NULL) {
  taken <- unname(cols[setdiff(names(cols), ".kind")])
  candidates <- setdiff(names(d), c(.task_std_cols, taken[!is.na(taken)]))
  candidates <- candidates[!.bh_is_machinery_col(candidates, tolower(format %||% ""))]
  candidates <- setdiff(candidates, ".file")
  if (!length(candidates) || !any(rows)) return(NULL)
  who <- d$.participant[rows]
  scores <- numeric(0)
  for (cn in candidates) {
    # (a column with many values is no condition: found on the values as
    # they are, since making text of every column of a table of a million
    # rows took 5 of the 10 minutes one deposit needed; a few more ways to
    # write "no value" are allowed for)
    x <- d[[cn]][rows]
    if (is.list(x)) next
    u <- unique(x)
    if (length(u) > 16) next
    v <- .task_as_text(u)[match(x, u)]
    missing <- mean(is.na(v))
    if (missing > .5) next
    share <- table(v) / sum(!is.na(v))
    if (length(share) < 2 || length(share) > 12 || any(share < .02)) next
    if (any(grepl(.task_plugin_value_re, tolower(names(share)), perl = TRUE))) next
    within <- mean(tapply(v, who, function(x) length(unique(stats::na.omit(x))) > 1)) >= .5
    if (!within) next
    balanced <- mean(tapply(v, who, function(x) {
      n <- table(factor(x, levels = names(share)))
      n[[1]] > 0 && all(n == n[[1]])
    })) >= .8
    scores[[cn]] <- .task_condition_points(cn, names(share), min(share), missing, balanced, code_words)
  }
  scores <- scores[scores >= .task_condition_min]
  if (!length(scores)) return(NULL)
  # (the first of the columns with the highest score)
  ranked <- names(scores)[order(-scores, seq_along(scores))]
  best <- ranked[1]
  others <- utils::head(ranked[-1], 3)
  if (length(others)) attr(best, "others") <- others
  best
}

# The points of a column as the condition of a task. The weights are those
# of a logistic regression on the columns of 401 labelled tasks in 127
# studies (which columns the label names as a condition), rounded: a name
# that says condition (.task_condition_name_re, 2), values that do
# (.task_condition_value_re, 2), a name the authors' scripts divide the
# data by (1.25) or use at all (0.5), as many trials of each value for 80%
# of the participants (`balanced`, 0.75), 4 times the share of the rarest
# value (`min_share`: the values of a condition take even parts of the
# trials), filled in for 90% of the trials (1), at most 8 values (1); a
# name that says what was answered, when or by whom
# (.task_condition_not_re, -2), two values (-0.5), numbers as values
# (-0.25). Scored on studies left out of the regression, the column with
# the most points was one the label names in 62% of the tasks (the rule
# before: 53%).
.task_condition_min <- 3
.task_condition_points <- function(cn, values, min_share, missing, balanced, code_words = NULL) {
  low <- tolower(cn)
  2 * grepl(.task_condition_name_re, low, perl = TRUE) +
    2 * any(grepl(.task_condition_value_re, tolower(values), perl = TRUE)) +
    1.25 * .task_named_in_code(cn, attr(code_words, "groupings")) +
    .5 * .task_named_in_code(cn, code_words) +
    .75 * balanced + 4 * min_share + (missing <= .1) + (length(values) <= 8) -
    2 * grepl(.task_condition_not_re, low, perl = TRUE) -
    .5 * (length(values) == 2) -
    .25 * !anyNA(suppressWarnings(as.numeric(values)))
}

# The correlation between the two halves of each participant's trials,
# corrected to the full number of trials with the Spearman-Brown formula
# (2r / (1 + r)): `a` and `b` are the participants' scores on the two
# halves. NULL for fewer than `min_n` participants with both scores, when
# the scores do not vary, or when the corrected coefficient would be below
# -1 (a correlation of the halves below -1/3: the correction then gives a
# number outside the range of a correlation, -12 for halves with almost no
# variance, #914).
.task_split_half <- function(a, b, min_n = 10L) {
  ok <- is.finite(a) & is.finite(b)
  if (sum(ok) < min_n) return(NULL)
  r <- suppressWarnings(stats::cor(a[ok], b[ok]))
  if (!is.finite(r) || r < -1 / 3) return(NULL)
  list(coefficient = round(2 * r / (1 + r), 3), n = sum(ok))
}

# Mean and standard deviation of the participants' scores `x`, as a list
# (mean, sd, n), or NULL when no participant has a score.
.task_mean_sd <- function(x, digits = 2) {
  x <- x[is.finite(x)]
  if (!length(x)) return(NULL)
  Filter(Negate(is.null), list(
    mean = round(mean(x), digits),
    sd = if (length(x) > 1) round(stats::sd(x), digits),
    n = length(x)))
}

#' What the trials of one task say about it
#'
#' Computed on the trials that are not practice (see .task_trial_rows()).
#'
#' * Response times are given in milliseconds. A file whose median response
#'   time is below 20 is taken to record seconds (`recorded_unit`).
#' * `response_time` is the mean and standard deviation, over participants,
#'   of each participant's mean response time on the trials answered
#'   correctly (on all trials when the file does not score answers).
#' * `accuracy` is the mean and standard deviation, over participants, of
#'   each participant's proportion of correct answers. `chance` is one
#'   divided by the number of different responses given, and `near_chance`
#'   says that the mean is at most .05 above it.
#' * `reliability` is the split-half reliability: each participant's trials
#'   are divided into the odd and the even ones (within each condition, in
#'   the order of the file), the participants' scores on the two halves are
#'   correlated, and the correlation is corrected with the Spearman-Brown
#'   formula. It is given for the response time, the accuracy and, for a
#'   condition column with two values, the difference in response time
#'   between the two conditions (the slower minus the faster).
#' * `quality`: the share of trials without a response time, and the share
#'   of response times below 200 milliseconds.
#'
#' @param d a task table (see .task_file_tables())
#' @param cols the source columns of the standard columns
#' @param format the software that wrote the files (see .task_software())
#' @param code_words the names the authors' scripts use (.task_code_words())
#' @returns a list, or NULL when the table has no trials
#' @noRd
.task_stats <- function(d, cols, format = NULL, code_words = NULL) {
  rows <- .task_trial_rows(d)
  test <- rows$trial & !rows$practice
  if (!any(test)) return(NULL)
  # a table of trials has many trials per participant, each answered within
  # seconds: a questionnaire shown by experiment software has neither
  per_person <- as.numeric(table(d$.participant[test]))
  timed_rt <- d$.rt[test & !is.na(d$.rt) & d$.rt > 0]
  if (stats::median(per_person) < .task_min_trials) return(NULL)
  if (length(timed_rt) && stats::median(timed_rt) > .task_max_median_rt) return(NULL)
  n_practice <- tapply(rows$practice, d$.participant, sum)
  condition <- .task_condition_column(d, test, cols, format, code_words)
  other_conditions <- attr(condition, "others")
  if (!is.null(condition)) condition <- as.vector(condition)
  t <- d[test, , drop = FALSE]
  who <- t$.participant
  ids <- unique(who)

  # seconds or milliseconds
  answered <- !is.na(t$.rt) & t$.rt > 0
  unit <- if (any(answered)) { if (stats::median(t$.rt[answered]) < 20) "s" else "ms" }
  rt <- if (identical(unit, "s")) t$.rt * 1000 else t$.rt
  scored <- any(!is.na(t$.correct))
  # the trials a participant's mean response time is of
  timed <- answered & (if (scored) t$.correct %in% TRUE else TRUE)
  # each participant's f() of x over the rows `keep`, in the order of `ids`
  per <- function(x, keep, f = mean)
    unname(vapply(split(x[keep], factor(who[keep], levels = ids)), function(v)
      if (length(v)) f(v) else NA_real_, numeric(1)))

  cond <- if (!is.null(condition)) .task_as_text(t[[condition]])
  # the odd and the even trials of each participant, within each condition
  stratum <- paste(who, if (is.null(cond)) "" else cond, sep = "\x01")
  half <- stats::ave(seq_along(who), stratum, FUN = function(i) seq_along(i) %% 2)
  halves <- function(x, keep) list(per(x, keep & half == 1), per(x, keep & half == 0))

  rel <- list()
  h <- halves(rt, timed)
  rel$response_time <- .task_split_half(h[[1]], h[[2]])
  if (scored) {
    h <- halves(as.numeric(t$.correct), !is.na(t$.correct))
    rel$accuracy <- .task_split_half(h[[1]], h[[2]])
  }
  levels <- if (!is.null(cond)) names(sort(table(cond), decreasing = TRUE))
  conditions <- lapply(levels, function(l) {
    at <- cond %in% l
    Filter(Negate(is.null), list(
      name = l,
      trials_per_participant = stats::median(per(rep(1, length(at)), at, sum), na.rm = TRUE),
      response_time = .task_mean_sd(per(rt, timed & at)),
      accuracy = if (scored) .task_mean_sd(per(as.numeric(t$.correct), !is.na(t$.correct) & at), 4)))
  })
  if (length(levels) == 2) {
    m <- vapply(levels, function(l) mean(rt[timed & cond %in% l]), numeric(1))
    if (all(is.finite(m))) {
      slow <- levels[which.max(m)]; fast <- levels[which.min(m)]
      if (!identical(slow, fast)) {
        diff_of <- function(k) per(rt, timed & half == k & cond %in% slow) -
          per(rt, timed & half == k & cond %in% fast)
        sh <- .task_split_half(diff_of(1), diff_of(0))
        both <- per(rt, timed & cond %in% slow) - per(rt, timed & cond %in% fast)
        rel$condition_difference <- c(
          list(contrast = paste(slow, "minus", fast)),
          list(response_time = .task_mean_sd(both)), sh)
      }
    }
  }

  n_trials <- as.numeric(table(factor(who, levels = ids)))
  responses <- unique(stats::na.omit(t$.response))
  n_options <- if (length(responses) >= 2 && length(responses) <= 10) length(responses)
  acc <- if (scored) .task_mean_sd(per(as.numeric(t$.correct), !is.na(t$.correct)), 4)
  if (!is.null(acc) && !is.null(n_options)) {
    acc$chance <- round(1 / n_options, 4)
    acc$near_chance <- acc$mean <= acc$chance + .05
  }
  blocks <- if (any(!is.na(t$.block)))
    stats::median(tapply(t$.block, who, function(b) length(unique(stats::na.omit(b)))))
  stimuli <- length(unique(stats::na.omit(t$.stimulus)))
  src <- function(s) if (!is.na(cols[[s]])) unname(cols[[s]])

  Filter(Negate(is.null), list(
    participants = length(ids),
    participant_column = src(".participant"),
    trials = list(median = stats::median(n_trials), min = min(n_trials), max = max(n_trials)),
    practice_trials = if (any(rows$practice)) stats::median(n_practice),
    blocks = blocks,
    stimuli = if (stimuli > 0) stimuli,
    response_options = n_options,
    response_time_column = if (!is.null(unit)) src(".rt"),
    accuracy_column = if (scored) src(".correct"),
    condition_column = condition,
    other_condition_columns = other_conditions,
    conditions = if (length(conditions)) conditions,
    response_time = if (!is.null(unit)) c(.task_mean_sd(per(rt, timed)), list(
      unit = "ms", recorded_unit = unit,
      trials = if (scored) "answered correctly" else "all")),
    accuracy = acc,
    reliability = if (length(rel)) c(
      list(method = "split-half (odd and even trials), Spearman-Brown corrected"), rel),
    quality = Filter(Negate(is.null), list(
      no_response = if (!is.null(unit)) round(mean(!answered), 4),
      faster_than_200_ms = if (any(answered)) round(mean(rt[answered] < 200), 4)))))
}

# The time stamp that ends the name PsychoPy gives the files of a session
# ("01_stroop_2026-03-06_15h07.09.142", older: "01_stroop_2020_May_19_1620").
.task_psychopy_stamp <- "_[0-9]{4}[-_](?:[0-9]{2}|[A-Za-z]{3})[-_][0-9]{2}_[0-9]{2}h?[0-9]{2}(?:[.][0-9]{2}[.][0-9]{3})?"

# PsychoPy saves a session in several forms under one name: a .csv with every
# trial, a workbook with a sheet per loop ("<name>.xlsx") and a file per loop
# ("<name>_trials.csv", "<name>_trials_2.csv"). For each of `paths`, the
# position of the session's .csv when the file is another form of it, else
# NA.
.task_session_forms <- function(paths) {
  out <- rep(NA_integer_, length(paths))
  stem <- tools::file_path_sans_ext(basename(paths))
  session <- regmatches(stem, regexpr(paste0("^.*?", .task_psychopy_stamp), stem, perl = TRUE), invert = NA)
  session <- vapply(session, function(m) if (length(m) > 1) m[2] else NA_character_, "")
  # (regmatches(invert = NA) gives the text before, the match and the text after)
  whole <- !is.na(session) & session == stem & tolower(tools::file_ext(paths)) == "csv"
  if (!any(whole)) return(out)
  id <- paste(dirname(paths), session, sep = "/")
  main <- match(id, id[whole])
  out[!whole & !is.na(session)] <- which(whole)[main[!whole & !is.na(session)]]
  out
}

# What a PsychoPy Builder program (.psyexp, an XML file) declares: the
# experiment's `name` (its "expName" setting, else the file's name) and its
# `loops`, one row per loop: `name`, `repetitions` (nReps), `trials` (whether
# PsychoPy counts its rounds as trials), `conditions_file`, and `variables`,
# the names of the columns of the loop's conditions, separated by a tab.
# NULL for a file that cannot be read.
.task_psychopy_program <- function(path) {
  doc <- tryCatch(xml2::read_xml(path), error = function(e) NULL)
  if (is.null(doc)) return(NULL)
  param <- function(node, name) {
    p <- xml2::xml_find_first(node, sprintf("./Param[@name='%s']", name))
    if (inherits(p, "xml_missing")) NA_character_ else xml2::xml_attr(p, "val")
  }
  settings <- xml2::xml_find_first(doc, "//Settings")
  name <- if (inherits(settings, "xml_missing")) NA_character_ else param(settings, "expName")
  if (is.na(name) || !nzchar(name)) name <- tools::file_path_sans_ext(basename(path))
  loops <- xml2::xml_find_all(doc, "//Flow/LoopInitiator")
  variables <- vapply(loops, function(l) {
    rows <- param(l, "conditions")
    if (is.na(rows)) return("")
    # (the conditions are written as Python dictionaries: {'gaze': 'a.png', 'target': 0})
    keys <- regmatches(rows, gregexpr("(?<=[{,] ?['\"])[^'\"]+(?=['\"]: )", rows, perl = TRUE))[[1]]
    paste(unique(keys), collapse = "\t")
  }, "")
  list(name = name, loops = data.frame(
    name = xml2::xml_attr(loops, "name"),
    repetitions = suppressWarnings(as.numeric(vapply(loops, param, "", name = "nReps"))),
    trials = vapply(loops, param, "", name = "isTrials") %in% "True",
    conditions_file = vapply(loops, param, "", name = "conditionsFile"),
    variables = variables))
}

# The program among `programs` (.task_psychopy_program() of each .psyexp file
# of the deposit, named by their paths) that wrote a task with the name
# `label`: the one whose experiment name, or file name, is the label or
# begins it ("stroop" for the label "stroop trials"). NA when none or more
# than one fits.
.task_program_of <- function(label, programs) {
  if (!length(programs) || is.null(label) || is.na(label) || !nzchar(label)) return(NA_character_)
  low <- tolower(label)
  fits <- vapply(names(programs), function(p) {
    nm <- tolower(unique(c(programs[[p]]$name, tools::file_path_sans_ext(basename(p)))))
    any(low == nm | startsWith(low, paste0(nm, " ")))
  }, logical(1))
  if (sum(fits) == 1) names(programs)[fits] else NA_character_
}

# The name of a task without the counterbalancing list, version, order,
# set or form that the software's name for it can end in or hold
# ("DELONG_LIST_1_random" and "DELONG_LIST_2_random" are one task: "DELONG_random").
# A number after another word stays ("Experiment 1" and "Experiment 2" are
# two tasks). The name itself when nothing else would be left.
.task_label_stem <- function(label) {
  if (is.null(label) || is.na(label) || !nzchar(label)) return("")
  stem <- gsub("(^|[_ .-])(list|version|vers|ver|v|cb|order|set|form)[_ .-]?[0-9]+[a-z]?(?=$|[_ .-])", "",
               label, ignore.case = TRUE, perl = TRUE)
  stem <- sub("^[_ .-]+", "", stem)
  if (nzchar(stem)) stem else label
}

# The entries `read` of .repo_metadata_tasks() (one per table of trials:
# table, file, label, roles, key, frame) in which a file whose participant
# made no error, or only errors, has the accuracy column of the other files
# of its task (#914). .task_roles() takes a column as the accuracy column
# only when the table has both right and wrong answers in it, so such a
# file had none, got another key and was described as a second task without
# accuracy. Its column with one value (`correct_one_value` of its roles) is
# taken when the key it then has is the key of a table that scores both.
.task_adopt_correct <- function(read) {
  scored <- vapply(read, function(r) !is.na(r$roles[[".correct"]]), logical(1))
  keys <- unique(vapply(read[scored], `[[`, "", "key"))
  for (i in which(!scored)) {
    r <- read[[i]]
    cn <- attr(r$roles, "correct_one_value")
    if (is.null(cn) || !cn %in% names(r$table)) next
    key <- paste(dirname(r$file), .task_key_column(r$roles[[".rt"]]), .task_key_column(cn),
                 .task_label_stem(r$label), r$frame, sep = "\x01")
    if (!key %in% keys) next
    correct <- .task_as_correct(r$table[[cn]])
    error <- .task_is_error_col(cn)
    r$table$.correct <- if (error) !correct else correct
    r$roles[[".correct"]] <- cn
    attr(r$roles, "error") <- error
    r$key <- key
    read[[i]] <- r
  }
  read
}

# A response-time or accuracy column as part of a task's key: without its
# numbers ("quest1.ACC" as "quest.ACC", "key_resp_2.rt" as "key_resp.rt";
# "NA" for none).
.task_key_column <- function(column) {
  if (is.null(column) || is.na(column)) return("NA")
  gsub("[_ ]?[0-9]+", "", column)
}

# The family of a file of trials: its name without its numbers, in which the
# files of one task agree and those of another differ ("stroop_01",
# "flanker_01").
# With `who`, the one participant of the file by its table, the participant's
# own code is left out as well: a part of the name that is the code, or that
# starts with it as a number before at most two letters, the initials
# ("a15j42m6ec7y1k"; "01mg" of participant 1).
.task_file_family <- function(path, who = NULL) {
  stem <- tolower(tools::file_path_sans_ext(basename(path)))
  who <- tolower(who)
  if (length(who) == 1 && nzchar(who)) {
    parts <- strsplit(stem, "(?<=[_ .-])|(?=[_ .-])", perl = TRUE)[[1]]
    own <- parts == who
    if (grepl("^[0-9]+$", who)) own <- own | grepl(paste0("^0*", sub("^0+(?=.)", "", who, perl = TRUE), "[a-z]{0,2}$"), parts)
    if (nchar(who) >= 4 && !any(own)) parts <- gsub(who, "#", parts, fixed = TRUE)
    parts[own] <- "#"
    stem <- paste(parts, collapse = "")
  }
  # (BIDS names the participant with letters too: "sub-5d87a3c_task-risk_run-1")
  stem <- sub("^sub-[a-z0-9]+(?=_)", "sub-#", stem, perl = TRUE)
  gsub("[0-9]+", "#", stem)
}

# The tasks in the data files of the repository folder `full`, one record
# per task, for the RO-Crate. `paths` are the files of the folder (from its
# top). A file that metacheck can read as a table and that has a
# response-time column by its name (.task_columns_screen()) is read in
# full. The files of one task are put together: files in the same folder
# with the same response-time and accuracy columns that name the same task,
# and, when their names fall into a few families ("stroop_01", "flanker_01":
# the names without their numbers), of the same family. Files that each hold
# several participants, mostly the same ones (sessions), are separate tasks;
# a file with the same trials as another (a copy in another format) is
# listed with its task, but its trials are not counted again. Each task is
# described by .task_stats(), and is kept when its participants have at
# least .task_min_trials trials (the median) and its median response time is
# at most .task_max_median_rt. A record has the task's `name` and
# `name_source` (the name the files give it, else what their file names
# share, else none), the `software`, its `files` (paths from the top of the
# folder), and the fields of .task_stats(). A file larger than `max_bytes`
# is not read. A task of more than `max_rows` rows of trials is described
# from the files read until then (see below): `files` lists them all and
# `files_read` is the number that was read. In the order of the first file
# of each task.
# Where the files `paths` of the deposit are on disk: in the folder `full`,
# or, when `full` carries the places of its files (attribute "where", by
# path: the files that a report has on disk lie in several folders, those of
# an unpacked archive elsewhere), at those places.
.task_at <- function(full, paths) {
  where <- attr(full, "where")
  if (is.null(where)) file.path(full, paths) else unname(where[paths])
}

.repo_metadata_tasks <- function(full, paths, max_bytes = 200 * 1024^2, summaries = TRUE, max_rows = 2e6) {
  paths <- sort(unique(paths[!is.na(paths)]))
  all_paths <- paths
  ext <- tolower(tools::file_ext(paths))
  paths <- paths[ext %in% c(.readable_extensions, "iqdat", "edat", "edat2", .task_json_exts, "mat")]
  # (simulated data and a model's predictions are no data of participants)
  paths <- paths[!grepl(.task_not_data_re, tolower(tools::file_path_sans_ext(paths)), perl = TRUE)]
  at <- .task_at(full, paths)
  size <- file.size(at)
  keep <- !is.na(size) & size > 0 & size <= max_bytes
  paths <- paths[keep]; at <- at[keep]
  if (!length(paths)) return(list())
  json <- .text_holds_json(at)
  # another form of a PsychoPy session (.task_session_forms()) is read only
  # when the session's own file gives no trials; else it is listed with it
  form_of <- .task_session_forms(paths)
  gave <- rep(FALSE, length(paths))
  listed <- rep(FALSE, length(paths))
  # what one file holds: its tables of trials (none for a file without),
  # and in `seen` its columns, NA for a file that could not be read
  seen <- rep(NA_character_, length(paths))
  done <- vector("list", length(paths))
  read_one <- function(i) {
    # the sheets of a spreadsheet and the data frames of an R workspace are
    # each a table of their own; another file holds one
    frames <- tryCatch(.task_file_frames(at[i], min_tables = 1L), error = function(e) NULL)
    results <- list()
    if (length(frames)) {
      seen[i] <<- paste(vapply(frames, function(d) paste(names(d), collapse = "\t"), ""), collapse = "\n")
      for (f in names(frames)) {
        if (!.task_columns_screen(names(frames[[f]]))) next
        res <- tryCatch(.task_file_tables(at[i], frames[[f]]), error = function(e) NULL)
        if (is.null(res)) next
        res$frame <- f
        results[[length(results) + 1L]] <- res
      }
    } else {
      # (JSON without a table, and a MATLAB file without one: no other
      # reader reads them)
      if (json[i] || tolower(tools::file_ext(at[i])) %in% c(.task_json_exts, "mat")) return(list())
      is_eprime <- tolower(tools::file_ext(at[i])) %in% c("txt", "edat", "edat2") &&
        isTRUE(tryCatch(.eprime_is_export(at[i]), error = function(e) FALSE))
      # (an .rds file is loaded whole to know its columns: it is read once)
      whole <- if (!is_eprime && tolower(tools::file_ext(at[i])) == "rds")
        tryCatch(.task_read_table(at[i]), error = function(e) NULL)
      if (is_eprime) seen[i] <<- "E-Prime" else {
        columns <- if (is.data.frame(whole)) names(whole) else .task_file_columns(at[i])
        # (an R workspace without columns holds no data frame)
        if (length(columns) || tolower(tools::file_ext(at[i])) %in% c("rdata", "rda"))
          seen[i] <<- paste(columns, collapse = "\t")
        if (!.task_columns_screen(columns)) return(list())
      }
      res <- tryCatch(.task_file_tables(at[i], if (is.data.frame(whole)) whole), error = function(e) NULL)
      if (!is.null(res)) results <- list(res)
    }
    # (one table of a file with several is named by its sheet or data frame)
    several <- length(results) > 1
    entries <- list()
    for (res in results) for (j in seq_along(res$tables)) {
      # (by position: a table without a name has the name "")
      label <- names(res$tables)[j]
      label_source <- res$label_source
      # (PsychoPy saves a workbook with a sheet per loop, and a sheet for each
      # further time the loop ran: "trials", "trials1", "trials2" are one loop)
      frame <- res$frame
      # (a sheet named as its file names no task: one file per participant,
      # "ac1510.xlsx" with the sheet "ac1510")
      if (several && identical(tolower(frame), tolower(tools::file_path_sans_ext(basename(paths[i]))))) frame <- ""
      if (several && grepl("^xls", tolower(tools::file_ext(at[i]))) &&
          any(grepl("[.](rt|corr|keys)_(raw|mean|std)$", names(res$tables[[j]]))))
        frame <- sub("(?<=[a-z])[_ ]?[0-9]+$", "", frame, perl = TRUE, ignore.case = TRUE)
      if (several && !nzchar(label)) {
        label <- frame
        label_source <- if (grepl("^xls", tolower(tools::file_ext(at[i])))) "the name of the sheet" else
          "the name of the data frame in the R file"
      }
      tbl <- res$tables[[j]]
      roles <- if (!is.null(res$table_roles)) res$table_roles[[j]] else res$roles
      tbl$.file <- paths[i]
      who <- unique(stats::na.omit(tbl$.participant))
      entries[[length(entries) + 1L]] <- list(
        table = tbl, file = paths[i], label = label, label_source = label_source,
        software = res$software, roles = roles, phases = res$phases,
        # (the files of one task can differ in the number of the object
        # that took the answer, "quest.ACC" and "quest1.ACC", and in the
        # list or version in the name the software gives the task)
        key = paste(dirname(paths[i]), .task_key_column(roles[[".rt"]]), .task_key_column(roles[[".correct"]]),
                    .task_label_stem(label), if (several) frame else "", sep = "\x01"),
        frame = if (several) frame else "", sheet = if (several) res$frame else "",
        columns = paste(setdiff(names(tbl), c(.task_std_cols, ".file", ".loop")), collapse = "\t"),
        family = .task_file_family(paths[i]),
        family_own = .task_file_family(paths[i], if (length(who) == 1) who))
    }
    entries
  }
  entries_of <- function(i) {
    if (is.null(done[[i]])) done[[i]] <<- list(entries = read_one(i))
    done[[i]]$entries
  }
  # Many files of one kind in one folder, as the data checks treat them
  # (R/similar-files.R: the same groups, the same sample, the same option
  # to read every file): a sample of each group is read first, and when the
  # sampled files have the same columns and none holds trials, the others
  # are not read (the results of a simulation, thousands of files). When
  # the sample holds trials every file is read, as each can be a
  # participant: a limit of 200 files cut the 1,172 participants of one
  # study to 196, while no file takes long to read.
  unread <- rep(FALSE, length(paths))
  if (.sample_similar_on() && length(paths) > 1) {
    listing <- data.frame(file_name = basename(paths), file_path = paths, file_size = size[keep])
    like <- tryCatch(.similar_plan(listing, seq_along(paths), function(idx) vapply(idx, function(i) {
      n <- length(entries_of(i))
      if (is.na(seen[i])) NA_character_ else paste(n > 0, seen[i], sep = "\n")
    }, "")), error = function(e) rep(NA_integer_, length(paths)))
    for (g in unique(stats::na.omit(like))) if (!length(entries_of(g))) unread[like %in% g] <- TRUE
  }
  # The tables of one task (the same folder, columns and name) are kept
  # until they hold `max_rows` rows of trials; the tables of its further
  # files are not kept (`dropped`), and the task is described from the files
  # read until then: 345 simulated data sets of up to 500,000 rows took 15
  # minutes and 28 GB to join, while the largest task of several files in
  # 268 labelled studies has 240,000 rows.
  read <- list()
  dropped <- list()
  rows_read <- new.env()
  for (i in c(which(is.na(form_of)), which(!is.na(form_of)))) {
    if (unread[i]) next
    if (!is.na(form_of[i]) && gave[form_of[i]]) {
      listed[i] <- TRUE
      next
    }
    entries <- entries_of(i)
    done[i] <- list(NULL)
    gave[i] <- length(entries) > 0
    for (e in entries) {
      n <- rows_read[[e$key]] %||% 0
      if (n >= max_rows) {
        dropped[[length(dropped) + 1L]] <- e[c("file", "key", "family", "family_own")]
        next
      }
      rows_read[[e$key]] <- n + nrow(e$table)
      read[[length(read) + 1L]] <- e
    }
  }
  if (!length(read)) return(list())
  # (a participant without a wrong answer belongs to the task of the others)
  read <- .task_adopt_correct(read)
  key <- vapply(read, `[[`, "", "key")
  family <- vapply(read, `[[`, "", "family")
  family_own <- vapply(read, `[[`, "", "family_own")
  # one folder per participant ("data/01/", "data/02/"): tables that would be
  # one task in one folder are one task across folders beside each other,
  # when there are at least three such folders and most hold one participant
  # (the median; folders of experiments or sessions hold several)
  # The participant's folder can be further up, with the same folders under
  # each ("sub-01/beh/", "sub-02/beh/", as BIDS has it; "S1/session1/"): the
  # folders that differ in one part of their path, the last part first.
  folder <- vapply(read, function(r) dirname(r$file), "")
  parts <- strsplit(folder, "/", fixed = TRUE)
  rest <- substring(key, nchar(folder) + 1L)
  moved <- character(0)
  for (up in 0:3) {
    # (the folder with the part `up` steps from its end left out)
    without <- vapply(parts, function(p) {
      at <- length(p) - up
      if (at < 1) return(NA_character_)
      # (also where another part repeats the participant's code, "sub-19/
      # sub-19.results/", and an archive of its own per participant)
      own <- p[at]
      p[at] <- "\x02"
      if (nchar(own) >= 3 && grepl("[0-9]", own)) p <- gsub(own, "\x02", p, fixed = TRUE)
      archive <- which(p == ".archive_members") + 1L
      p[archive[archive <= length(p)]] <- "\x02"
      paste(p, collapse = "/")
    }, "")
    across <- paste0(without, "\x01", rest)
    for (a in unique(across[!is.na(without) & !key %in% moved])) {
      at_a <- which(across == a & !key %in% moved)
      beside <- unique(folder[at_a])
      if (length(beside) < 3) next
      who <- vapply(beside, function(d) length(unique(unlist(lapply(read[at_a[folder[at_a] == d]], function(r)
        unique(stats::na.omit(r$table$.participant)))))), 0L)
      # (tables that name no participant: four or more files of a folder whose
      # names, without numbers, are in none of the other folders are the files
      # of as many participants, and the folder that of an experiment)
      if (all(who == 0)) {
        named_in <- unique(data.frame(folder = folder[at_a], family = family[at_a]))
        only_here <- !named_in$family %in% named_in$family[duplicated(named_in$family)]
        files_of <- vapply(beside, function(d) sum(only_here[named_in$folder == d]), 0L)
        who <- ifelse(files_of >= 4, files_of, who)
      }
      if (stats::median(who) > 1) next
      moved[unique(key[at_a])] <- a
      key[at_a] <- a
    }
  }
  # the same for the data frames of an R workspace or the sheets of a
  # workbook that name their task themselves: one per participant is one task
  frame <- vapply(read, function(r) r$frame %||% "", "")
  own <- nzchar(frame) & endsWith(key, paste0("\x01", frame)) &
    vapply(read, function(r) !identical(r$label, r$frame), logical(1))
  without <- ifelse(own, substring(key, 1L, nchar(key) - nchar(frame) - 1L), key)
  for (a in unique(without[own])) {
    at_a <- which(without == a & own)
    part <- paste(vapply(read[at_a], `[[`, "", "file"), frame[at_a], sep = "\x01")
    if (length(unique(part)) < 3) next
    who <- vapply(unique(part), function(u) length(unique(unlist(lapply(read[at_a[part == u]], function(r)
      unique(stats::na.omit(r$table$.participant)))))), 0L)
    if (stats::median(who) > 1) next
    moved[unique(key[at_a])] <- a
    key[at_a] <- a
  }
  # a workbook with a sheet per participant, or an R file with a data frame
  # per participant: at least five sheets with the same columns, each named
  # with a number or code ("001DAT", "P12") and none after an experiment or
  # session, are one task, which the file names
  for (f in unique(vapply(read[nzchar(frame)], `[[`, "", "file"))) {
    at_f <- which(vapply(read, `[[`, "", "file") == f & nzchar(frame) &
                    vapply(read, function(r) identical(r$label, r$frame), logical(1)))
    for (cols in unique(vapply(read[at_f], function(r) r$columns %||% "", ""))) {
      at_c <- at_f[vapply(read[at_f], function(r) r$columns %||% "", "") == cols]
      names_c <- frame[at_c]
      if (length(unique(names_c)) < 5 || !all(grepl("[0-9]", names_c)) ||
          any(grepl("^(exp|experiment|study|session|sess|day|block|part|phase)[_ .-]?[0-9]+$", names_c, ignore.case = TRUE)))
        next
      r <- read[[at_c[1]]]
      new <- paste(dirname(f), .task_key_column(r$roles[[".rt"]]), .task_key_column(r$roles[[".correct"]]),
                   "\x03sheets", sep = "\x01")
      moved[unique(key[at_c])] <- new
      key[at_c] <- new
      for (i in at_c) read[[i]]$label <- ""
    }
  }
  # the sheets or data frames of one file that are named after the phases of
  # a task ("learning", "relearning", "test") and have the same response-time
  # column are one task, with its phases listed
  for (f in unique(vapply(read[nzchar(frame)], `[[`, "", "file"))) {
    at_f <- which(vapply(read, `[[`, "", "file") == f & nzchar(frame) &
                    vapply(read, function(r) identical(r$label, r$frame), logical(1)))
    rt_f <- vapply(read[at_f], function(r) .task_key_column(r$roles[[".rt"]]), "")
    for (rt in unique(rt_f)) {
      at_p <- at_f[rt_f == rt]
      at_p <- at_p[vapply(frame[at_p], function(x) {
        words <- unlist(strsplit(tolower(x), "[^a-z]+"))
        words <- words[nchar(words) > 1]
        length(words) > 0 && all(words %in% .task_phase_words)
      }, logical(1))]
      if (length(unique(frame[at_p])) < 2) next
      new <- paste(f, rt, "\x03phases", sep = "\x01")
      moved[unique(key[at_p])] <- new
      key[at_p] <- new
      for (i in at_p) {
        read[[i]]$phases <- unique(c(read[[i]]$phases, frame[i]))
        read[[i]]$label <- ""
      }
    }
  }
  # a few families of file names in one folder are different tasks; as many
  # families as files are the participants' own file names
  # (files that name their task themselves, as PsychoPy's do with the name of
  # the experiment, are one task whatever they are called)
  named <- vapply(read, function(r) nzchar(r$label) &&
    !grepl("^the name of the (sheet|data frame)", r$label_source %||% ""), logical(1))
  for (k in unique(key)) {
    at_k <- which(key == k)
    if (all(named[at_k])) next
    # (without the participants' own codes when the names then fall into
    # fewer families)
    if (length(unique(family_own[at_k])) < length(unique(family[at_k]))) family[at_k] <- family_own[at_k]
    fam <- unique(family[at_k])
    if (length(fam) > 1 && length(fam) <= max(3, length(at_k) / 2))
      key[at_k] <- paste(k, family[at_k], sep = "\x01")
  }
  # (the files whose tables were not kept, by the task they belong to)
  dropped_key <- vapply(dropped, function(d) {
    if (d$key %in% names(moved)) d$key <- moved[[d$key]]
    own <- paste(d$key, c(d$family, d$family_own), sep = "\x01")
    c(own[own %in% key], d$key)[1]
  }, "")
  dropped_file <- vapply(dropped, `[[`, "", "file")
  # a table with the same trials as another of its task (one table saved as
  # .csv and as .rds) is a copy: its trials count once, its file is listed
  copy_of <- rep(NA_integer_, length(read))
  for (k in unique(key)) {
    at_k <- which(key == k)
    fp <- vapply(read[at_k], function(r) .task_fingerprint(r$table), "")
    copy_of[at_k[duplicated(fp)]] <- at_k[match(fp[duplicated(fp)], fp)]
  }
  # also the same table in another folder, under another name or with other
  # column names ("exp 1 (as csv).csv" and "fer1_exp1.csv"), when it has
  # response times: then their sum makes the fingerprint its own
  fp <- vapply(read, function(r) .task_fingerprint(r$table), "")
  timed <- vapply(read, function(r) isTRUE(sum(r$table$.rt, na.rm = TRUE) > 0), logical(1))
  for (i in which(is.na(copy_of) & timed)) {
    j <- which(seq_along(read) < i & is.na(copy_of) & timed & fp == fp[i])
    if (length(j)) copy_of[i] <- j[1]
  }
  # and a table of a file with the same bytes as an earlier file (a second
  # download of the project, a copy in another folder)
  read_files <- unique(vapply(read, `[[`, "", "file"))
  sums <- tryCatch(tools::md5sum(.task_at(full, read_files)), error = function(e) rep(NA_character_, length(read_files)))
  same_as <- stats::setNames(read_files[match(sums, sums)], read_files)
  same_as[is.na(sums)] <- read_files[is.na(sums)]
  part_of <- paste(same_as[vapply(read, `[[`, "", "file")], vapply(read, function(r) r$sheet %||% "", ""),
                   vapply(read, `[[`, "", "label"), sep = "\x01")
  for (i in which(is.na(copy_of))) {
    j <- which(seq_along(read) < i & is.na(copy_of) & part_of == part_of[i])
    if (length(j)) copy_of[i] <- j[1]
  }
  # files that each hold several participants, the same ones, are sessions
  # or parts of a study, each a task of its own (one file per participant
  # holds one participant), named by its file
  sessions <- character(0)
  for (k in unique(key)) {
    at_k <- which(key == k & is.na(copy_of))
    if (length(at_k) < 2) next
    who <- lapply(read[at_k], function(r) unique(stats::na.omit(r$table$.participant)))
    if (any(lengths(who) < 2)) next
    seen <- table(unlist(who))
    if (mean(seen > 1) > .5) {
      key[at_k] <- paste(k, vapply(read[at_k], `[[`, "", "file"), sep = "\x01")
      sessions <- c(sessions, key[at_k])
    }
  }
  copies <- !is.na(copy_of)
  # (a folder of which at least half of the files are copies of the files of
  # one task is a second download of that task: its other files, as of a
  # participant the first download lacks, belong to the task too)
  first_key <- key
  key[copies] <- key[copy_of[copies]]
  for (k in unique(first_key[copies])) {
    at_k <- which(first_key == k)
    to <- table(key[at_k][copies[at_k]])
    if (length(to) == 1 && sum(copies[at_k]) >= length(at_k) / 2 && !k %in% sessions) key[at_k] <- names(to)
  }
  # the names the authors' scripts use: a column they name is a condition
  code_paths <- tryCatch(.task_code_files(full, all_paths), error = function(e) character(0))
  code_words <- tryCatch(.task_code_words(code_paths), error = function(e) character(0))
  # the PsychoPy programs of the deposit, by their paths
  programs <- all_paths[tolower(tools::file_ext(all_paths)) == "psyexp"]
  programs <- Filter(Negate(is.null), lapply(stats::setNames(programs, programs), function(p)
    tryCatch(.task_psychopy_program(.task_at(full, p)), error = function(e) NULL)))
  tasks <- list(); tables <- list()
  for (k in unique(key[!copies])) {
    files <- unique(vapply(read[key == k], `[[`, "", "file"))
    g <- read[key == k & !copies]
    d <- .task_bind(lapply(g, `[[`, "table"))
    # a file that names no participant, or the same one as every other file,
    # is one participant's file; so is each of 4 or more files that name one
    # participant each when one name is in more than half of them (a number
    # the software fills in when none is given, as OpenSesame's subject_nr)
    one_each <- if (length(files) >= 4) {
      per_file <- tapply(d$.participant, d$.file, function(x) length(unique(stats::na.omit(x))))
      first <- tapply(d$.participant, d$.file, function(x) stats::na.omit(x)[1])
      all(per_file == 1) && max(table(first)) > length(per_file) / 2
    }
    # (a file of one table that names no participant, has fewer rows than
    # .task_min_lone_rows and was not written by an experiment program is
    # mostly a table of one row per participant, per model or per run: of 27
    # such tables in 268 labelled studies, 1 held trials)
    if (length(files) == 1 && length(g) == 1 && !nzchar(g[[1]]$frame %||% "") && all(is.na(d$.participant)) && is.na(g[[1]]$software) && nrow(d) < .task_min_lone_rows) next
    if (all(is.na(d$.participant)) || (length(g) > 1 && length(unique(stats::na.omit(d$.participant))) == 1) || isTRUE(one_each)) {
      d$.participant <- d$.file
      g[[1]]$roles[[".participant"]] <- NA_character_
    }
    d$.participant[is.na(d$.participant)] <- "unknown"
    software <- g[[1]]$software
    # the program that wrote the task: the columns of its conditions are
    # names the authors use
    program <- if (identical(software, "PsychoPy")) .task_program_of(g[[1]]$label, programs) else NA_character_
    declared <- if (!is.na(program))
      tolower(unique(unlist(strsplit(programs[[program]]$loops$variables, "\t", fixed = TRUE))))
    # (the columns of the program's conditions are what the task is divided by)
    named <- structure(c(code_words, declared), groupings = c(attr(code_words, "groupings"), declared))
    stats <- tryCatch(.task_stats(d, g[[1]]$roles, software, named), error = function(e) NULL)
    if (is.null(stats)) next
    not_read <- setdiff(unique(dropped_file[dropped_key == k]), files)
    label <- g[[1]]$label
    # (tables whose names differ in their list or version: the name they share)
    if (length(unique(vapply(g, `[[`, "", "label"))) > 1 && nzchar(.task_label_stem(label)))
      label <- .task_label_stem(label)
    name <- if (nzchar(label)) label else if (k %in% sessions)
      tools::file_path_sans_ext(basename(files[1])) else .task_name_from_files(files)
    tasks[[length(tasks) + 1L]] <- c(Filter(Negate(is.null), list(
      name = name,
      name_source = if (nzchar(label)) g[[1]]$label_source else if (!is.null(name)) "the names of the files",
      software = if (!is.na(software)) software,
      program = if (!is.na(program)) program,
      # (with the files of the task that were not read, and the other forms
      # of its sessions)
      files = c(files, not_read, paths[listed & paths[form_of] %in% files]),
      files_read = if (length(not_read)) length(files),
      phases = unique(unlist(lapply(g, `[[`, "phases"))))), stats)
    tables[[length(tasks)]] <- list(d = d, roles = g[[1]]$roles, software = software)
  }
  # a task that its files do not name is named by its folder, when the tasks
  # of the deposit lie in folders beside each other ("Ospan/Data",
  # "Cspan/Data"): the part of the path in which they differ
  tasks <- .task_names_from_folders(tasks)
  # the same trials in several versions (raw files, a processed table, a
  # table after exclusions) are one task, described from the version with
  # the most rows; the files of the others are its `versions`
  # (first a second download of a task's files: at least half of the files
  # of a task with three or more have the same bytes as files of a larger
  # task. Of many similar files only some are read, and not the same ones
  # in both folders, so their trials cannot be compared)
  if (length(tasks) > 1) {
    in_tasks <- table(unlist(lapply(tasks, function(t) unique(t$files))))
    own <- lapply(tasks, function(t) setdiff(unique(t$files), names(in_tasks)[in_tasks > 1]))
    sums <- lapply(own, function(f) if (length(f) >= 3 && length(f) <= 5000)
      stats::na.omit(tryCatch(unname(tools::md5sum(.task_at(full, f))), error = function(e) NA_character_)) else character(0))
    copy <- seq_along(tasks)
    by_size <- order(-lengths(own), seq_along(tasks))
    for (a in seq_along(by_size)) {
      large <- by_size[a]
      if (copy[large] != large || !length(sums[[large]])) next
      for (small in by_size[-seq_len(a)]) {
        if (copy[small] != small || length(sums[[small]]) < 3) next
        if (mean(sums[[small]] %in% sums[[large]]) >= .5) copy[small] <- large
      }
    }
    for (i in which(copy != seq_along(tasks)))
      tasks[[copy[i]]]$versions <- unique(c(tasks[[copy[i]]]$versions, tasks[[i]]$files, tasks[[i]]$versions))
    tables <- tables[copy == seq_along(tasks)]
    tasks <- tasks[copy == seq_along(tasks)]
  }
  if (length(tasks) > 1) {
    keep <- .task_versions(lapply(tables, `[[`, "d"), stems = vapply(tasks, .task_own_stem, ""))
    for (i in which(keep$of != seq_along(tasks))) {
      # (a table that is the sum of several tasks is a version of each)
      for (to in unique(c(keep$of[i], which(vapply(keep$also, function(a) i %in% a, logical(1))))))
        tasks[[to]]$versions <- unique(c(tasks[[to]]$versions, tasks[[i]]$files, tasks[[i]]$versions))
    }
    tasks <- tasks[keep$of == seq_along(tasks)]
    tables <- tables[keep$of == seq_along(tables)]
    # (another table of a file of the task itself is no other file)
    tasks <- lapply(tasks, function(t) {
      if (!is.null(t$versions)) t$versions <- setdiff(t$versions, t$files)
      if (!length(t$versions)) t$versions <- NULL
      t
    })
  }
  # the summaries of the tasks in the deposit's other tables (a table of
  # summaries has response-time columns too, and was read above)
  if (summaries && length(tasks)) {
    used <- unique(unlist(lapply(tasks, `[[`, "files")))
    others <- .task_other_tables(full, all_paths, used)
    code <- if (length(others)) {
      rt_names <- unique(unlist(lapply(tables, function(x) x$roles[[".rt"]])))
      c(tryCatch(.task_code_bounds(code_paths, rt_names), error = function(e) NULL), list(words = code_words))
    }
    keys <- new.env()
    for (i in seq_along(tasks)) {
      if (!length(others)) break
      found <- tryCatch(.task_summaries(tables[[i]]$d, tables[[i]]$roles, tables[[i]]$software, others,
                                        code, keys),
                        error = function(e) list())
      if (length(found)) tasks[[i]]$summaries <- found
    }
  }
  tasks
}

# What the study itself calls a task (its name, else the names of its
# files), without numbers and without the words for an experiment, a
# session or a version of the data: the same for the same task run again.
.task_own_stem <- function(t) {
  own <- t[["name"]] %||% .task_name_from_files(t[["files"]]) %||% ""
  own <- gsub("([a-z])([A-Z])", "\\1 \\2", own)
  words <- unlist(strsplit(tolower(own), "[^a-z]+"))
  words <- words[!words %in% c("", "exp", "experiment", "expt", "study", "session", "sess", "part", "pilot", "main",
                               "raw", "clean", "cleaned", "processed", "final", "data", "dat", "trials", "trial",
                               "results", "result", "all", "long", "df", "task", "a", "b", "c", "d", "e")]
  paste(words, collapse = " ")
}

# A folder that by its name holds a participant's files, or data of any task.
.task_folder_not_name_re <- paste0(
  "^((sub|subj|subject|s|p|pp|ppt|participant|id|vp)[-_ ]?[0-9a-f]+|[0-9]+|",
  "(raw|processed|preprocessed|clean|cleaned|derivatives?|source)?[-_ ]?(data|files?|results?|output|outputs|csv|beh|",
  "behaviou?r(al)?|logs?|analys[ie]s|trials?)([-_ ]?(raw|processed|clean|files?))?|",
  # (a stage of the data alone, as a folder raw/ beside the processed data)
  "raw|processed|preprocessed|clean|cleaned|derivatives?|source|",
  # (an unpacked archive, a repository's own folder, a kind of recording, a stage of the study)
  ".*[.]contents|[.]archive_members|osf[.]io_.*|doi[.]org_.*|eeg|meg|fmri|mri|pilot|main|full[-_ ]?dataset|raw[-_ ]?session[-_ ]?data)$")

# The task records `tasks` with a `name` for those without one, taken from
# the folder of the task's files: the part of the path in which the folders
# of two or more tasks differ while the rest of the path is the same. A
# part that names a participant or data in general, and a part in which the
# files of the task itself differ, is no name.
.task_names_from_folders <- function(tasks) {
  unnamed <- which(vapply(tasks, function(t) is.null(t$name), logical(1)))
  if (!length(unnamed) || length(tasks) < 2) return(tasks)
  folders <- lapply(tasks, function(t) unique(dirname(t$files)))
  first <- lapply(folders, function(f) strsplit(f[1], "/", fixed = TRUE)[[1]])
  # (the positions of its path in which all the files of a task agree)
  steady <- lapply(folders, function(f) {
    p <- strsplit(f, "/", fixed = TRUE)
    n <- min(lengths(p))
    vapply(seq_len(n), function(k) length(unique(vapply(p, `[`, "", k))) == 1, logical(1))
  })
  for (i in unnamed) {
    p <- first[[i]]
    for (at in rev(seq_along(p))) {
      if (at > length(steady[[i]]) || !steady[[i]][at]) next
      if (grepl(.task_folder_not_name_re, tolower(p[at]), perl = TRUE)) next
      beside <- which(vapply(first, function(q) length(q) == length(p) && all(q[-at] == p[-at]), logical(1)))
      if (length(unique(vapply(first[beside], `[`, "", at))) < 2) next
      tasks[[i]]$name <- p[at]
      tasks[[i]]$name_source <- "the name of the folder"
      break
    }
  }
  # (the name before the other fields, as for a task that its files name)
  lapply(tasks, function(t) t[c(intersect(c("name", "name_source"), names(t)), setdiff(names(t), c("name", "name_source")))])
}

# Which of the task tables `ds` (the trials of each task, with the standard
# columns) hold the same trials as a larger one: `of`, for each table the
# position of the table that describes it (its own when it is no version).
# Two tables hold the same trials when at least 80% of the response times of
# the smaller are in the larger for the same participant; or, when the
# participants are named otherwise (a file per participant against a table
# of all, codes made anonymous), when at least 80% of the participants of
# the smaller have 80% of their response times in one participant of the
# larger. Response times that often repeat (seconds with one decimal) are
# compared as pairs of trials that follow each other, since single values
# would then agree by chance. Without response times, two tables hold the
# same trials when at least 80% of the participants of the smaller have the
# same number of rows and of right answers in the larger.
# A table whose parts are other tables that the same participants did (a
# file of all tasks beside a file per task) is a version of none: its parts
# stay, and it stays too. Tables of which one holds the other are one part.
.task_versions <- function(ds, min_share = .8, min_trials = 20L, stems = NULL) {
  n <- length(ds)
  of <- seq_len(n)
  also <- vector("list", n)
  rows <- vapply(ds, nrow, 0L)
  timed <- lapply(ds, function(d) {
    ok <- !is.na(d$.rt) & d$.rt > 0
    who <- d$.participant[ok]
    who[is.na(who)] <- ""
    # (in milliseconds: a table in seconds, of which the median is below 20,
    # times 1000, as a processed table often has the other unit; and with 6
    # digits, as a processed table is often rounded)
    ms <- d$.rt[ok]
    if (length(ms) && stats::median(ms) < 20) ms <- ms * 1000
    rt <- as.character(signif(ms, 6))
    # (the response time of a trial with that of the next trial of the participant)
    by_who <- split(seq_along(rt), who)
    two <- unlist(lapply(by_who, function(i) if (length(i) > 1) paste(rt[i[-length(i)]], rt[i[-1]]) else character(0)),
                  use.names = FALSE)
    two_who <- rep(names(by_who), pmax(lengths(by_who) - 1L, 0L))
    list(who = who, rt = rt, two = two, two_who = two_who, key = paste(who, rt), two_key = paste(two_who, two),
         fine = length(rt) > 0 && length(unique(rt)) / length(rt) >= .3)
  })
  marks <- lapply(ds, function(d) {
    who <- d$.participant
    who[is.na(who)] <- ""
    paste(names(table(who)), as.vector(table(who)), as.vector(tapply(d$.correct %in% TRUE, who, sum)))
  })
  # (the values as whole numbers, the same number for the same text in every
  # table, and for the larger table of a comparison which numbers it has:
  # looking texts up for every pair of tables took minutes in large deposits)
  for (kind in c("rt", "two", "key", "two_key")) {
    all_values <- unique(unlist(lapply(timed, `[[`, kind), use.names = FALSE))
    for (i in seq_len(n)) timed[[i]][[paste0(kind, "_id")]] <- match(timed[[i]][[kind]], all_values)
    timed[[1]][[paste0(kind, "_n")]] <- length(all_values)
  }
  has_of <- new.env()
  has <- function(large, kind) {
    if (!identical(has_of$large, large)) {
      rm(list = ls(has_of), envir = has_of)
      has_of$large <- large
    }
    if (is.null(has_of[[kind]])) {
      there <- logical(timed[[1]][[paste0(kind, "_n")]])
      there[timed[[large]][[paste0(kind, "_id")]]] <- TRUE
      has_of[[kind]] <- there
    }
    has_of[[kind]]
  }
  # (who of a table has each value: made once for a table, as it is slow)
  holders_of <- new.env()
  holders <- function(large, fine) {
    id <- paste(large, fine)
    if (is.null(holders_of[[id]])) {
      l <- timed[[large]]
      holders_of[[id]] <- if (fine) split(l$who, l$rt) else split(l$two_who, l$two)
    }
    holders_of[[id]]
  }
  same <- function(small, large) {
    s <- timed[[small]]; l <- timed[[large]]
    if (length(s$rt) >= min_trials && length(l$rt)) {
      fine <- s$fine && l$fine
      s_who <- if (fine) s$who else s$two_who; s_val <- if (fine) s$rt else s$two
      if (length(s_val) < min_trials) return(FALSE)
      if (mean(has(large, if (fine) "key" else "two_key")[if (fine) s$key_id else s$two_key_id]) >= min_share) return(TRUE)
      # (participants named otherwise: each participant of the smaller
      # against the participant of the larger who has most of their values;
      # only when enough participants have their values in the larger at all)
      first <- !duplicated(if (fine) s$key_id else s$two_key_id)
      by_who <- split(s_val[first], s_who[first])
      in_large <- split(has(large, if (fine) "rt" else "two")[(if (fine) s$rt_id else s$two_id)[first]], s_who[first])
      enough <- lengths(by_who) >= 10
      by_who <- by_who[enough]
      if (!length(by_who)) return(FALSE)
      there <- vapply(in_large[enough], mean, numeric(1)) >= min_share
      if (mean(there) < min_share) return(FALSE)
      held <- holders(large, fine)
      found <- vapply(by_who, function(v) {
        votes <- table(unlist(held[v], use.names = FALSE))
        length(votes) > 0 && max(votes) / length(v) >= min_share
      }, logical(1))
      return(mean(found) >= min_share)
    }
    if (length(s$rt) || length(l$rt)) return(FALSE)
    length(marks[[small]]) >= 3 && rows[small] >= min_trials && mean(marks[[small]] %in% marks[[large]]) >= min_share
  }
  by_size <- order(-rows, seq_len(n))
  for (a in seq_along(by_size)) {
    large <- by_size[a]
    if (of[large] != large) next
    inside <- integer(0)
    for (small in by_size[-seq_len(a)]) {
      if (of[small] != small) next
      if (isTRUE(tryCatch(same(small, large), error = function(e) FALSE))) inside <- c(inside, small)
    }
    if (!length(inside)) next
    # (parts that the same participants did are tasks of their own; a part
    # that is itself inside another part, as a table after exclusions inside
    # the table before them, is no part of its own)
    parts <- inside[1]
    for (small in inside[-1])
      if (!any(vapply(parts, function(p) isTRUE(tryCatch(same(small, p), error = function(e) FALSE)), logical(1))))
        parts <- c(parts, small)
    if (length(parts) > 1) {
      who <- lapply(ds[parts], function(d) unique(stats::na.omit(d$.participant)))
      shared <- table(unlist(who))
      # (parts that the study names alike are one task in several files, as
      # its conditions or sessions, and the larger table holds them all;
      # parts with other names are tasks, and a larger table that they fill
      # is only their sum: it is a version of each of them)
      alike <- !is.null(stems) && length(unique(stems[parts])) == 1 && all(nzchar(stems[parts]))
      if (mean(shared > 1) > .5 && !alike) {
        if (!is.null(stems) && sum(rows[parts]) >= min_share * rows[large] && sum(rows[parts]) <= rows[large] / min_share) {
          of[large] <- parts[1]
          for (p in parts) also[[p]] <- c(also[[p]], large)
          of[setdiff(inside, parts)] <- NA
          for (small in setdiff(inside, parts)) for (p in parts)
            if (is.na(of[small]) && isTRUE(tryCatch(same(small, p), error = function(e) FALSE))) of[small] <- p
          of[is.na(of)] <- which(is.na(of))
        }
        next
      }
    }
    of[inside] <- large
  }
  list(of = of, also = also)
}

# The tables of the deposit at `full` (files `paths`) that are not files of
# trials (`trial_files`), read whole, by path: at most `max_files` files of
# at most `max_bytes` each, and of at most `max_rows` rows.
.task_other_tables <- function(full, paths, trial_files, max_files = 200,
                               max_bytes = 20 * 1024^2, max_rows = 1e5) {
  paths <- setdiff(paths, trial_files)
  paths <- paths[tolower(tools::file_ext(paths)) %in% .readable_extensions]
  at <- file.path(full, paths)
  size <- file.size(at)
  keep <- !is.na(size) & size > 0 & size <= max_bytes
  paths <- utils::head(paths[keep], max_files); at <- utils::head(at[keep], max_files)
  if (!length(at)) return(list())
  json <- .text_holds_json(at)
  out <- list()
  for (i in which(!json)) {
    df <- tryCatch(.task_read_table(at[i]), error = function(e) NULL)
    if (!is.data.frame(df) || !nrow(df) || nrow(df) > max_rows) next
    df <- tryCatch(.plain_table(df), error = function(e) df)
    out[[paths[i]]] <- df
  }
  out
}

# The standard name of a task, from the dictionary of tasks (`tasks`, the
# Cognitive Atlas; .task_dictionary()), as codebook_check names the tasks it
# finds in column names (.identify_tasks_rules()). The name a task has from
# its files (.repo_metadata_tasks()) is what the authors called their files
# ("DFStroop", "stroopmaster"); the standard name says which task that is
# ("Stroop task"). A name of the dictionary counts when its words, without
# "task", "test" and the like, stand in that order in the task's name, the
# names of its files or of their folders, with or without separators
# ("gonogo", "Visual Search", "lexical_decision").
.task_name_generic <- c("task", "test", "paradigm", "procedure", "the", "a", "an", "of", "for", "and", "with", "in")
# One-word names that no other kind of file would carry: a coined word or a
# person's name. The other one-word names of the dictionary ("recall test",
# "fixation task", "Shift Task") are ordinary words in file names, and count
# only when the paper has the full name.
.task_name_coined <- c("stroop", "simon", "oddball", "cyberball", "fitts")
# Names of the dictionary that are a measure, not a task.
.task_name_not_tasks <- c("reaction time", "video games")
# Other spellings in file names, by the dictionary's name.
.task_name_aliases <- c("(?<![a-z])flanker" = "Eriksen flanker task", "(?<![a-z0-9])[0-9][^a-z0-9]?back(?![a-z])" = "n-back task",
                        "nback(?![a-z])|(?<![a-z])n[^a-z0-9]back(?![a-z])" = "n-back task",
                        "(?<![a-z])posner" = "Posner cueing task", "(?<![a-z])corsi" = "Corsi Blocks")
.task_name_index <- local({
  cached <- NULL
  function(dict = .task_dictionary()) {
    if (!is.null(cached) && identical(cached$names, dict$name)) return(cached)
    # (an acronym in brackets after the name is not part of it: "Ultimatum Game (UG)")
    all_toks <- lapply(tolower(sub("\\s*\\([^)]*\\)\\s*$", "", dict$name)), function(nm) {
      t <- unlist(strsplit(nm, "[^a-z0-9]+")); t[nzchar(t)]
    })
    toks <- lapply(all_toks, function(t) t[!t %in% .task_name_generic])
    pat <- vapply(all_toks, function(t) {
      content <- which(!t %in% .task_name_generic)
      if (!length(content)) return(NA_character_)
      t <- t[min(content):max(content)]
      # (a word such as "task" inside the name may be left out: "voluntary task switching")
      part <- ifelse(t %in% .task_name_generic, paste0("(?:", t, "[^a-z0-9]*)?"), paste0(t, "[^a-z0-9]*"))
      part[length(part)] <- t[length(t)]
      paste0("(?<![a-z])", paste(part, collapse = ""), if (length(content) == 1 && nchar(t[1]) < 6) "(?![a-z])" else "")
    }, "")
    cached <<- list(names = dict$name, toks = toks, pat = pat)
    cached
  }
})
# The entry of the dictionary for one task with the name `name` and the files
# `files`: its `standard_name`, `atlas_id`, `url` and `confidence`
# ("high" when the text of the paper, `paper_text`, has the full name, else
# "medium"), or NULL. Of several names that fit, the one with the most words
# wins over those whose words are part of it; of several that remain, the one
# the paper has, else the plain name they share when the dictionary has it
# ("Stroop task" for several kinds of Stroop task).
.task_standard_name <- function(name, files, paper_text = "", dict = .task_dictionary()) {
  idx <- .task_name_index(dict)
  stems <- unique(tools::file_path_sans_ext(basename(files)))
  folders <- unique(basename(dirname(files)))
  text <- paste(c(name, utils::head(stems, 50), utils::head(folders, 20)), collapse = " | ")
  # (words written together with capitals are set apart: "DFStroop", "StroopTask")
  text <- gsub("([a-z])([A-Z])", "\\1 \\2", gsub("([A-Z]+)([A-Z][a-z])", "\\1 \\2", text))
  text <- tolower(text)
  in_paper <- function(i) nzchar(paper_text) && isTRUE(tryCatch(
    grepl(.scale_text_pattern(dict$name[i], NA_character_), paper_text, perl = TRUE, ignore.case = TRUE), error = function(e) FALSE))
  ok <- !is.na(idx$pat) & !tolower(dict$name) %in% .task_name_not_tasks
  first <- vapply(idx$toks, function(t) if (length(t)) t[which.max(nchar(t))] else "", "")
  cand <- which(ok & vapply(first, function(w) nzchar(w) && grepl(w, text, fixed = TRUE), logical(1)))
  cand <- cand[vapply(cand, function(i) grepl(idx$pat[i], text, perl = TRUE), logical(1))]
  # (a one-word name that is an ordinary word: only with the paper)
  cand <- cand[vapply(cand, function(i) length(idx$toks[[i]]) > 1 || idx$toks[[i]] %in% .task_name_coined || in_paper(i),
                      logical(1))]
  alias <- names(.task_name_aliases)[vapply(names(.task_name_aliases), grepl, logical(1), x = text, perl = TRUE)]
  cand <- union(cand, match(tolower(.task_name_aliases[alias]), tolower(dict$name)))
  # an acronym of the dictionary as a whole word, when the paper has the full name
  words <- unique(unlist(strsplit(text, "[^a-z0-9]+")))
  acr <- which(nchar(dict$acronym) >= 3 & tolower(dict$acronym) %in% words)
  cand <- union(cand, acr[vapply(acr, in_paper, logical(1))])
  cand <- cand[!is.na(cand)]
  if (!length(cand)) return(NULL)
  # the more specific name wins over one whose words are part of it
  part_of_other <- vapply(cand, function(i) any(vapply(setdiff(cand, i), function(j)
    length(idx$toks[[j]]) > length(idx$toks[[i]]) && all(idx$toks[[i]] %in% idx$toks[[j]]), logical(1))), logical(1))
  specific <- cand[!part_of_other]
  pick <- NA_integer_
  if (length(specific) == 1) pick <- specific else {
    named <- specific[vapply(specific, in_paper, logical(1))]
    if (length(named) == 1) pick <- named else {
      # several variants: the plain name they share, when the dictionary has it
      shared <- Reduce(intersect, idx$toks[specific])
      plain <- which(vapply(idx$toks, function(t) length(t) > 0 && setequal(t, shared), logical(1)))
      if (length(plain) == 1) pick <- plain
    }
  }
  if (is.na(pick)) return(NULL)
  list(standard_name = dict$name[pick], atlas_id = dict$atlas_id[pick], url = dict$url[pick],
       confidence = if (in_paper(pick)) "high" else "medium")
}

# Words in the columns of a task that fit certain tasks (the name of the
# condition column, its values, the response-time and accuracy columns). They
# do not name the task by themselves ("congruent" fits a Stroop, a Simon and
# a flanker task), so the paper decides among the tasks that fit.
.task_name_signatures <- list(
  "non[^a-z]?words?|pseudo[^a-z]?words?|lexicality" = c("lexical decision task"),
  "congruen|compatib" = c("Stroop task", "Simon task", "Eriksen flanker task", "Implicit Association Task", "stimulus-response compatibility task"),
  "no[^a-z]?go" = c("go/no-go task", "sustained attention to response task"),
  "invalid" = c("Posner cueing task"),
  "set[^a-z]?size" = c("visual search task", "Change Detection Task", "Sternberg Item Recognition Task")
)
# The entry of the dictionary for a task whose columns fit one or more tasks
# (.task_name_signatures): the fitting task that most of the `sentences` of
# the paper name, when at least `min_sentences` do and no other fitting task
# is named as often; else NULL. Its confidence is "medium".
.task_name_from_columns <- function(task, sentences, dict = .task_dictionary(), min_sentences = 2L) {
  if (!length(sentences)) return(NULL)
  levels <- unlist(lapply(task[["conditions"]], function(l) if (is.list(l)) l[["name"]] else l))
  text <- tolower(paste(c(task[["condition_column"]], levels, task[["response_time_column"]], task[["accuracy_column"]]), collapse = " | "))
  if (!nzchar(text)) return(NULL)
  fit <- unique(unlist(.task_name_signatures[vapply(names(.task_name_signatures), grepl, logical(1), x = text, perl = TRUE)]))
  at <- match(tolower(fit), tolower(dict$name)); at <- at[!is.na(at)]
  if (!length(at)) return(NULL)
  n <- vapply(at, function(i) sum(grepl(.scale_text_pattern(dict$name[i], NA_character_), sentences, perl = TRUE, ignore.case = TRUE)), 0L)
  top <- which(n >= min_sentences & n == max(n))
  if (length(top) != 1) return(NULL)
  list(standard_name = dict$name[at[top]], atlas_id = dict$atlas_id[at[top]], url = dict$url[at[top]], confidence = "medium")
}

# The tasks of .repo_metadata_tasks() with their standard names
# (.task_standard_name(), else .task_name_from_columns()): `standard_name`,
# `standard_name_url` (the task's page in the Cognitive Atlas, when it has
# one) and `standard_name_confidence`, for the tasks that have one. `paper`
# is the paper the files belong to, if known. A task that is still without a
# name gets the one task the paper names (.task_paper_main()) as
# `name_in_paper`, and as its standard name, with the confidence "low", when
# that is a name of the dictionary: the files do not say that this task is
# that one, only the paper says that the study is about it. Not when another
# task of the study has that name: the unnamed one is then most likely
# another task. Nor when several tasks are without a name and the study's
# own names for them differ (.task_own_stem()): they are different tasks. Before that, a task whose files are named after one of the
# tasks of the paper gets that one (.task_paper_match()), with the
# confidence "medium": this is how the tasks of a study with several are
# told apart.
.task_standard_names <- function(tasks, paper = NULL) {
  if (!length(tasks)) return(tasks)
  sentences <- if (.is_paper(paper) && !is.null(paper$text) && nrow(paper$text) > 0)
    as.character(paper$text$text) else character(0)
  text <- paste(sentences, collapse = " \n ")
  tasks <- lapply(tasks, function(t) {
    found <- tryCatch(.task_standard_name(t[["name"]], t[["files"]], text), error = function(e) NULL)
    if (is.null(found)) found <- tryCatch(.task_name_from_columns(t, sentences), error = function(e) NULL)
    if (is.null(found)) return(t)
    t$standard_name <- found$standard_name
    # (a task that is not in the Cognitive Atlas has no page there)
    if (isTRUE(nzchar(found$url))) t$standard_name_url <- found$url
    t$standard_name_confidence <- found$confidence
    t
  })
  named <- vapply(tasks, function(t) !is.null(t[["standard_name"]]), logical(1))
  if (all(named) || !length(sentences)) return(tasks)
  dict <- .task_dictionary()
  paper_tasks <- tryCatch(.task_paper_tasks(paper, dict), error = function(e) NULL)
  # the name of the paper that `t` gets, with the confidence of a name of the
  # dictionary
  with_name <- function(t, row, confidence) {
    t$name_in_paper <- row$name
    if (isTRUE(row$listed)) {
      t$standard_name <- row$name
      if (isTRUE(nzchar(dict$url[row$i]))) t$standard_name_url <- dict$url[row$i]
      t$standard_name_confidence <- confidence
    }
    t
  }
  # first the task of the paper that the files of a task are named after
  # (.task_paper_match()): the files and the paper agree, so "medium"
  tasks <- lapply(tasks, function(t) {
    if (!is.null(t[["standard_name"]])) return(t)
    at <- tryCatch(.task_paper_match(t[["name"]], t[["files"]], paper_tasks), error = function(e) NA_integer_)
    if (is.na(at)) t else with_name(t, paper_tasks[at, ], "medium")
  })
  # then the one task the paper names, for the tasks still without a name
  main <- tryCatch(.task_paper_main(paper_tasks), error = function(e) NULL)
  if (is.null(main)) return(tasks)
  have <- unlist(lapply(tasks, function(t) c(t[["standard_name"]], t[["name_in_paper"]])))
  if (main$name %in% have) return(tasks)
  # several tasks without a name get it only when they are the same task
  # again (the experiments or sessions of a study, whose own names differ in
  # nothing but a number): of 15 different tasks of one study, the paper's
  # one task would name 14 wrongly
  open <- vapply(tasks, function(t) is.null(t[["standard_name"]]) && is.null(t[["name_in_paper"]]), logical(1))
  if (sum(open) > 1 && length(unique(vapply(tasks[open], .task_own_stem, ""))) > 1) return(tasks)
  lapply(tasks, function(t) {
    if (!is.null(t[["standard_name"]]) || !is.null(t[["name_in_paper"]])) return(t)
    with_name(t, main, "low")
  })
}
