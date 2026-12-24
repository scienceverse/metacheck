#' Sentences about random assignment
#'
#' Finds the sentences of a paper that describe random assignment to
#' conditions, with regular expressions. Sentences about random effects,
#' random sampling, a randomized order of trials or randomized trials in
#' general ("randomized controlled trials are needed") are left out, as are
#' negated statements ("not randomized"). The regular expressions can miss
#' statements about randomization, or take a sentence for one that is not.
#'
#' @param paper a paper object or paperlist object
#'
#' @returns a data frame of sentences, with the columns of [text_search()]
#' @export
#'
#' @examples
#' paper <- demopaper()
#' randomization_sentences(paper)
randomization_sentences <- function(paper) {
  random_sentences <- text_search(paper, "random")

  ## define match patterns ----
  include_re <- "(?ix)(
    \\brandom(?:ly)?\\s+assign(?:ed|ment)\\b
  | \\bassign(?:ed)?\\s+at\\s+random\\b
  | \\bassign(?:ed)?\\s+random(?:ly)?\\b
  | \\brandomi[sz](?:e|ed|ation)\\b
  | \\brandom(?:ly)?\\s+allocat(?:ed|ion)\\b
  | \\brandom(?:ly)?\\s+divid(?:e|ed)\\b
  | \\brandom(?:ly)?\\s+split\\b
  | \\bstratified\\s+random\\s+assign(?:ment|ed)\\b
)"

  exclude_re <- "(?ix)(
    \\brandom\\s+effects?\\b
  | \\brandom\\s+intercepts?\\b
  | \\brandom\\s+slopes?\\b
  | \\brandom\\s+factors?\\b
  | \\brandom\\s+coefficients?\\b
  | \\brandom\\s+error\\b
  | \\brandom\\s+fields?\\b
  | \\brandom\\s+generator\\b

  # order / trial / block randomized (either side of the word)
  # ('randomised to groups in order to compare them' is no order)
  | (?:(?<!\\bin\\s)\\border\\b[^\\n]{0,60}\\brandom(?:ly|i[sz]ed)?\\b)|(?:\\border\\b(?!\\s+to\\b)[^\\n]{0,60}\\brandom(?:ly|i[sz]ed)?\\b)
  | (?:\\brandom(?:ly|i[sz]ed)?\\b[^\\n]{0,60}(?:(?<!\\bin\\s)\\border\\b|\\border\\b(?!\\s+to\\b)))
  | (?:\\btrial\\b[^\\n]{0,60}\\brandom(?:ly|ized)?\\b)|(?:\\brandom(?:ly|ized)?\\b[^\\n]{0,60}\\btrial\\b)
  | (?:\\bblock\\b[^\\n]{0,60}\\brandom(?:ly|ized)?\\b)|(?:\\brandom(?:ly|ized)?\\b[^\\n]{0,60}\\bblock\\b)
  | \\brandom\\s+jitter(?:ed|ing)?\\b
  | \\brandom\\s+noise\\b
  | \\brandom\\s+pixels?\\b|\\brandom\\-pixel\\b
  | \\bpseudo\\-?random(?:ly|i[sz]ed)?\\b

  # sampling / lotteries / non-arm selection
  | \\brandom\\s+digit\\-?dial(?:ing)?\\b
  | \\brandom\\s+samples?\\b|\\brandom\\s+sampling\\b|\\brandom\\s+sampled\\b
  | \\brandom\\s+lotter(y|ies)\\b|\\brandom\\s+offer\\b
  | \\brandom\\s+distribut(?:ion|ed)\\b
  | \\brandom\\s+locations?\\b
  | \\brandom(?:ly)?\\s+intermixed\\b

  # trials in the plural: those of others, or those that are needed ('patients
  # were randomized in both trials' and 'we ran two randomized trials' stay)
  | \\bwe\\s+(?:conducted|ran|performed|carried\\s+out|report(?:ed)?)\\s+(?:(?!of\\b)[\\w-]+\\s+){0,5}randomi[sz]ed\\b(*SKIP)(*FAIL)
  | \\brandomi[sz]ed(?:[\\s,-]+(?!(?:in|to|into|across|for|by|at|between|within|from|over|with|on|and|or|before|after|during)\\b)[\\w-]+){0,4}[\\s,-]+(?:trials|studies|RCTs|evidence)\\b

  # diagnostic mentions rather than the assignment sentence itself
  | \\bsuccessful\\s+random\\s+assignment\\b
)"

  # a negated statement is not one of randomisation (U85)
  negated_re <- "(?ix)(
    \\b(?:not|never)\\s+(?:been\\s+)?randomi[sz]ed\\b
  | \\bnon\\-?randomi[sz]ed\\b
  | \\bwithout\\s+random(?:isation|ization|\\s+assignment)\\b
)"

  ## get matches ----
  # An exclusion removes only its own words: a sentence was dropped whole, so
  # "randomly assigned ... random intercepts" did not count (U85).
  kept_text <- gsub(exclude_re, " ", random_sentences$text, perl = TRUE)
  inc <- grepl(include_re, kept_text, perl = TRUE)
  neg <- grepl(negated_re, random_sentences$text, perl = TRUE)
  random_assignment_subset <- random_sentences[inc & !neg, , drop = FALSE]

  random_assignment_subset
}
