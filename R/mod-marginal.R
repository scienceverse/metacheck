# Internal helpers for the marginal module (compiled into package namespace).
#
# The terms were chosen by reading samples of sentences from 50,651 papers in 34
# collections, and are based on the blog post by Matthew Hankins. Many of his terms are
# left out, because they mostly mean something else in papers ("weakly
# significant", "potentially significant") or report a non-significant result as such
# ("fell short of significance").

# Pattern of all terms ----

.marginal_pattern <- function() {
  stat <- "(?:statistical(?:ly)?[-\\s]+)?"
  sig <- "(?:non-?|in)?signi(?:fi|\ufb01)can\\w*"
  # words that can stand before "significance": "reach the conventional level of"
  level <- paste0(
    "(?:(?:the|a|an|any|be|being|to|of|for|reach(?:ed|ing)?|achiev(?:e|ed|ing)|attain(?:ed|ing)?|meet(?:ing)?|",
    "conventional|traditional|standard|accepted|acceptable|usual|nominal|formal|two-tailed|",
    "threshold|criterion|cut-?off|levels?|limits?|boundary|margin)\\s+){0,6}")

  # "significan..." has to follow the trigger word closely (#695, point 9): the
  # pattern allowed up to five words between them, so "approach is a significant
  # contribution", "almost certainly significant", "trends were significant" and
  # "margins had significantly" were found
  words <- c(
    paste0("(?<!sub)marginal(?:ly)?[-\\s]+(?:(?:above\\s+the\\s+threshold\\s+for|failed\\s+to\\s+(?:be|reach)|",
           "and\\s+probably\\s+not|short\\s+of|or\\s+not|or\\s+non-?|but\\s+not|and\\s+not|above|below|over|",
           "under|outside|not)\\s*)?(?:the\\s+)?(?:levels?\\s+of\\s+)?", stat, "(?:non-?)?significan\\w*"),
    # "(marginally) significant"
    "\\(marginal(?:ly)?\\)\\s+significan\\w*",
    paste0("\\btrend(?:s|ed|ing)?\\s+(?:towards?|to)\\s+", stat, "significan\\w*"),
    paste0("\\b(?:a|the)\\s+trend\\s+(?:of|for)\\s+", stat, "significan\\w*"),
    paste0("\\btrend(?:-|\\s)?level\\s+", stat, "significan\\w*"),
    paste0("\\btrending[-\\s]+(?:towards?\\s+)?", stat, "significan\\w*"),
    paste0("\\bapproach(?:ed|ing)\\s+(?:a\\s+|the\\s+)?(?:(?:conventional|nominal|genome-?wide|traditional)\\s+)?",
           "(?:levels?\\s+of\\s+)?", stat, "significan\\w*"),
    paste0("\\bapproach(?:es)?\\s+(?:(?:the\\s+)?(?:conventional|nominal|traditional|standard|accepted)\\s+(?:levels?\\s+of\\s+)?)?",
           stat, "significance\\b(?!\\s+test)"),
    # "approached, but did not reach, significance"
    paste0("\\bapproach(?:e[ds]|ing)?,?\\s+(?:or\\s+reach(?:ed|ing)?|(?:but|yet|although|though|without)\\s+[^.;]{0,30}?",
           "\\b(?:reach|achiev|attain|me[et]t|cross|surpass)\\w*),?\\s+", level, stat, "significan\\w*"),
    paste0("\\bapproached,?\\s+but\\s+(?:was|were|did)?\\s*not\\s+", stat, "significan\\w*"),
    paste0("\\bborderline[-\\s]+(?:of\\s+)?(?:the\\s+)?", stat, "(?:non-?)?significan\\w*"),
    paste0("\\bborder(?:ed|ing)?\\s+(?:on|at|of|to)\\s+(?:the\\s+)?(?:level\\s+of\\s+)?", stat, "significan\\w*"),
    paste0("\\bborder(?:ed|ing)\\s+", stat, "significance\\b"),
    paste0("\\balmost[-\\s]+(?:reach(?:ed|ing)?\\s+|achiev(?:ed|ing)\\s+|attain(?:ed|ing)\\s+)?", stat, "significan\\w*"),
    paste0("\\bclose[-\\s]+to[-\\s]+(?:reaching\\s+|achieving\\s+|being\\s+|be\\s+)?(?:the\\s+)?", stat, "significan\\w*"),
    paste0("(?:", paste(c(
      "\\bclose\\s+to(?=\\s+(?:reaching|attaining|achieving|conventional|traditional|standard|the))",
      "\\bnear(?:ly|ing|ed|s)?",
      "\\b(?:verge|brink|cusp|edge|fringes?|margins?)\\s+of",
      "\\bverg(?:ed|es|ing)\\s+on",
      paste0("\\b(?:just|narrowly|barely|slightly|closely|only)\\s+(?:short\\s+of|shy\\s+of|miss(?:ed|es|ing)|",
             "fail(?:ed|s|ing)|escaped|outside(?:\\s+of)?|above|beyond)"),
      "(?:\\bnot|n't)\\s+quite"), collapse = "|"), ")[-\\s]+", level, stat, sig),
    # not "tended to be significantly larger"
    paste0("\\btend(?:ency|encies|ed|ing)\\s+(?:towards?|to)\\s+(?:be\\s+)?", stat, "significan(?:ce|t)\\b(?=\\s*[.,;()])"),
    "\\bnon-?\\s?significant\\)?\\s+(?:(?!linear|quadratic|cubic)\\w+\\s+)?(?:trends?\\s+(?:towards?|for|to|in\\s+the)|tendenc(?:y|ies))\\b",
    "\\bnon-?\\s?significant\\)?\\s+trend\\b",
    paste0("\\b(?:just|barely)\\s+(?:not|non-?)\\s*", stat, "significan\\w*"),
    "\\bmarginally\\s+(?:\\w+ly\\s+)?(?:associated|correlated|predict(?:s|ed|ing)?|interact(?:s|ed|ing)?|moderated|mediated)\\b",
    # words of a statistical test, so that "marginal" does not mean "small"
    paste0("(?<!sub)(?<!average\\s)\\b(?:marginal|borderline)\\s+(?:(?:two|three|four|[234])-way\\s+)?",
           "(?:main\\s+effects?|simple\\s+effects?|interactions?)\\b(?!\\s+components?)"),
    paste0("\\b(?:effects?|interactions?|differences?|contrasts?|correlations?|associations?)(?!\\s+sizes?)\\s+(?:\\w+\\s+){0,6}?",
           "(?:was|were|being)\\s+(?:(?:only|also|again|just|at\\s+best|statistically)\\s+)?(?:marginal|borderline)\\b(?!\\s+(?:in|to|for|compared|given)\\b)")
  )

  # words that mean many other things ("marginal effect" in economics): only
  # when the first p-value after them is from .05 to .10
  with_p <- c(
    "(?<!sub)(?<!average\\s)\\bmarginal(?:ly)?\\b(?!\\s*(?:=|(?:\\([^)]*\\)\\s*)?and\\s+conditional))(?!\\s+(?:means?|r2|r\u00b2|distributions?|likelihood|posterior|homogeneity|estimated\\s+means?)\\b)",
    "\\bborderline\\b(?!\\s+(?:personality|disorder|cases?|patients?))",
    # not a "linear trend" or a "trend over time" that is tested
    paste0("(?<!linear\\s)(?<!quadratic\\s)(?<!cubic\\s)(?<!time\\s)(?<!temporal\\s)(?<!significant\\s)(?<!general\\s)",
           "(?<!overall\\s)(?<!for\\s)\\btrends?\\b(?!\\s+(?:analys|tests?|lines?|over|(?:was|were)\\s+significant))"),
    "\\btrend(?:ed|ing)\\s+(?:towards?|to|in)\\b",
    "\\btrending\\b",
    "\\btrend[-\\s]level\\b",
    # not "their tendency to share", which is what was measured
    "\\btended\\s+(?:to|towards?|for|\\()",
    "\\b(?:a|only|slight|weak|clear|statistical|similar)\\s+tendency\\b(?!\\s+(?:to|for|towards?)\\b)",
    paste0("(?<!\\bthe\\s)(?<!\\btheir\\s)(?<!\\bhis\\s)(?<!\\bher\\s)(?<!\\bits\\s)(?<!\\bour\\s)(?<!['\u2019]\\s)",
           "(?<!\\bgeneral\\s)(?<!\\bgreater\\s)\\btendency\\s+(?:to|towards?|for)\\b"),
    "\\b(?:was|show(?:ed|s)?)\\s+the\\s+tendency\\s+(?:to|towards?|for)\\b",
    "\\bmiss(?:ed|es)\\s+(?:[\\w-]+\\s+){0,5}?significance\\b"
  )

  paste(c(words, paste0("(?:", paste(with_p, collapse = "|"), ")", .marginal_p_follows())),
        collapse = "|")
}

# the first p-value after a term is from .05 to .10; a p after a squared sign
# is that of a partial eta squared
.marginal_p_follows <- function() {
  p <- "(?<!\u00b2)(?<!\u00b2\\s)\\bp(?:s|[-\\s]*values?|[-_]?(?:adj|corr|fdr|fwe|bonf|holm|tukey))?\\s*"
  any_p <- paste0(p, "(?:=|<|>|\u2264|\u2265|of|was)\\s*0?\\s?\\.\\s?\\d")
  range <- "(?:0[6-9]\\d*|05\\d*[1-9]\\d*|10*)(?!\\d)"
  # not "* p < .10", which only explains a symbol
  no_star <- "(?<![*\u2217\u204e\u2020\u2021+#])(?<![*\u2217\u204e\u2020\u2021+#]\\s)"
  # in the same sentence: a caption is one text, with the p-value of something else
  new_sentence <- "(?-i:(?:\\w{4}|\\))\\.\\s+[A-Z])"
  paste0("(?:(?!", any_p, "|", new_sentence, ").)*?", no_star, p,
         "(?:(?:=|\u2264|of|was)\\s*0?\\s?\\.\\s?(?:050*(?!\\d)|", range, ")|<\\s*0?\\s?\\.\\s?", range, ")")
}

# Denials ----

# TRUE for a text in which every term is denied: "no other effects approached
# significance", "was not even marginally significant"
.marginal_denied <- function(text, pattern = .marginal_pattern()) {
  if (length(text) == 0) return(logical(0))
  found <- gregexpr(pattern, text, ignore.case = TRUE, perl = TRUE)
  mapply(function(txt, start) {
    if (start[[1]] < 1) return(FALSE)
    term <- substring(txt, start, start + attr(start, "match.length") - 1)
    before <- substring(txt, 1, start - 1)
    all(.marginal_term_denied(before, term) | .marginal_tend_not_sig(before, substring(txt, start)))
  }, text, found, USE.NAMES = FALSE)
}

# whether the words before a term deny it, only looking at its own clause
.marginal_term_denied <- function(before, term) {
  before <- gsub("\\([^()]*\\)", "", before)
  # a term inside brackets is not denied by the words before the bracket,
  # except in "no significant (or near-significant) effects"
  clause <- sub("^.*(?:\\((?!or\\s)|[;:.,]\\s|\\b(?:but|although|though|however|while|whereas|except|other\\s+than|yet|only)\\b)", "",
                before, ignore.case = TRUE, perl = TRUE)

  # "none of the interactions approached significance", not "effects that were
  # not significant approached significance"
  nearly <- grepl("^(?:approach|clos|near|verg|brink|cusp|edge|fringe|margins?\\s+of|border\\w*\\s+(?:on|at|of|to)|almost)",
                  term, ignore.case = TRUE, perl = TRUE)
  # not the name of a condition ("the no-task condition")
  no <- paste0("\\b(?:(?<!\\bfor\\s)(?<!\\bthe\\s)(?<!\\ba\\s)(?:none|no)(?!-)|neither|nor|never|nothing|nowhere|without(?=\\s+(?:\\S+\\s+){0,3}$)|fail(?:ed|s|ing)?\\s+to|far\\s+from)\\b|",
               "(?:(?<!\\bor\\s)\\bnot|n['\u2019]t)\\b(?!\\s+(?:only|just|merely|simply|", "(?:statistically\\s+)?significant))")

  # the other terms can follow a denial of something else ("there was no main
  # effect and a marginally significant interaction")
  even <- paste0("\\b(?:not|not\\s+even|none\\s+(?:was|were)\\s+even|or\\s+even|never|no\\s+longer|(?:no|not|neither)\\b.{0,40}\\b",
                 "significant\\s+n?or)\\s+$|\\b(?:no|none|never|nor|neither)\\b.{0,80}\\beven\\s+$|",
                 "\\b(?:not|never|none|neither|nor|no|fail(?:ed|s|ing)?\\s+to)\\b.{0,60}\\breach(?:ed|es|ing)?\\s+",
                 "(?:the\\s+)?(?:level\\s+of\\s+)?$|",
                 "\\bno\\s+longer\\s+an?\\s+$|",
                 # "no reliable tendency to"
                 "\\b(?:no|without|nor|neither)\\s+(?:(?:an?|any|other|reliable|significant|clear|overall|consistent|further)\\s+)*$")

  (nearly & grepl(no, clause, ignore.case = TRUE, perl = TRUE)) |
    grepl(even, clause, ignore.case = TRUE, perl = TRUE)
}

# "women tended to score higher, but this was not significant" describes the
# means: whether "tended to" or "tendency" is followed (or directly preceded) by
# the statement that this same result was not significant
.marginal_tend_not_sig <- function(before, after) {
  sig <- "signi(?:fi|\ufb01)can\\w*"
  not_sig <- paste0("(?:(?:not|n['\u2019]t|never)\\s+(?!only\\b|differ)(?:(?!differ)[\\w-]+\\s+){0,6}?", sig,
                    "|fail(?:ed|s|ing)?\\s+to\\s+(?:[\\w-]+\\s+){1,6}?", sig,
                    "|(?:statistically\\s+)?(?:non-?\\s?|in)", sig, ")")
  # not "but no other effect was significant" or "but the effect of age was not"
  same <- paste0("(?:(?:it|they|this|these|that|the|such)\\s+(?:(?!of\\b|for\\b|in\\b|between\\b|other\\b)[\\w-]+\\s+){0,2}?)?",
                 "(?:(?:was|were|is|are|did|does|do|had|has|have|could)\\s*)?")
  # not "but non-significant by items", which is a second test
  second <- "(?!\\s+(?:by|in|for|between)\\b)"
  follows <- paste0("^(?:(?!(?-i:(?:\\w{4}|\\))\\.\\s+[A-Z])).)*?\\b(?:but|although|though|however|yet|albeit|which),?\\s+",
                    same, not_sig, second)
  # "although women tended to score higher, this was not significant"
  opposed <- "\\b(?:although|though|while|whereas)\\s[^.;,]*$"
  then <- paste0("^[^.;]*?,\\s+(?=(?:this|these|the)\\s)", same, not_sig, second)
  precedes <- paste0("\\b(?:although|though|while|albeit|but)\\s+", same, not_sig, ",?\\s+(?:[\\w-]+\\s+){0,6}$")

  tend <- grepl("^(?:(?:a|only|slight|weak|clear|statistical|similar)\\s+|(?:was|show(?:ed|s)?)\\s+the\\s+)?tend(?:ed|ency)\\b",
                after, ignore.case = TRUE, perl = TRUE)
  # "tended towards significance", and a sentence that also calls it marginal
  claim <- grepl(paste0("^(?:\\w+\\s+){0,2}?tend\\w*\\s+(?:towards?|to)\\s+(?:be\\s+|but\\b|a\\s+)?(?:statistical(?:ly)?\\s+)?(?:", sig, "|(?<=but)\\s)|",
                        "\\b(?:marginal|borderline|approach(?:ed|ing)\\b|near(?:ed|ly|ing)?\\b|almost\\b|verge\\b|not\\s+quite\\b)"),
                 after, ignore.case = TRUE, perl = TRUE)

  tend & !claim & (grepl(follows, after, ignore.case = TRUE, perl = TRUE) |
                     grepl(precedes, before, ignore.case = TRUE, perl = TRUE) |
                     (grepl(opposed, before, ignore.case = TRUE, perl = TRUE) &
                        grepl(then, after, ignore.case = TRUE, perl = TRUE)))
}

# Flags ----

# "red" for a sentence that gives a p-value from .05 to .10, "yellow" for any
# other: of the listed sentences that were read, 98% and 88% described a result
# as marginally significant
.marginal_flag <- function(text) {
  p <- "\\bp(?:s|[-\\s]*values?|[-_]?(?:adj|corr|fdr))?\\s*"
  exact <- paste0(p, "(?:=|\u2264|of|was)\\s*0?\\s?\\.\\s?(?:050*(?!\\d)|0[6-9]\\d*|05\\d*[1-9]\\d*|10*(?!\\d))")
  below <- paste0(p, "<\\s*0?\\s?\\.\\s?(?:0[6-9]|10)")
  red <- grepl(exact, text, ignore.case = TRUE, perl = TRUE) |
    grepl(below, text, ignore.case = TRUE, perl = TRUE)
  c("yellow", "red")[red + 1]
}
