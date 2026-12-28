# Internal helpers for the stat_p_nonsig module (compiled into package namespace).
#
# The prompt, the type specification and the rules that turn the answers into a
# verdict are version 5w of the check developed and validated in the repository
# Lakens/llm_p_ci_interpretation (folder validation_report). They were compared
# with 924 sentences that we coded, using gpt-oss:120b at low reasoning
# effort. Do not change their wording without validating them again.
# Two rules were added after 5w: .p_nonsig_not_reliable() and .p_nonsig_denial().

# Words that show that a phrase is about statistical significance
.p_nonsig_sig_words <- "signific|statistic|reliab|robust|reject"

# Percentage of the flags that a person also classified as a misinterpretation, in
# the 924 sentences of the validation with gpt-oss:120b (339 of 359 red flags, 74 of
# 93 yellow ones)
.p_nonsig_flags_right <- c(red = 94, yellow = 80)

# Prompt ----

.p_nonsig_prompt <- r"---(<task>
You check a scientific text for researchers who misinterpret a non-significant effect as the absence of an effect, or no difference (nonsig_absence). You give a verdict based on a set of criteria. You quote the relevant words and classify the form of the claim; the verdict follows from your answers.
</task>

<input>
The input has three parts. <statistic_of_interest> names the statistic to judge; each p value in it is labelled [significant] or [nonsignificant] at the .05 level. <sentence> is the sentence that reports it: this is the first sentence. <next_sentence> is the sentence after it, and can be empty.
</input>

<scope>
Judge only claims about the statistic of interest, and only when it is nonsignificant (a p value labelled [nonsignificant]). The statistical test is in the first sentence, but the second sentence can contain the misinterpretation as it summarizes or interprets the test. The text can contain minor typos.

The sentences often report multiple statistical tests. Find every phrase that describes the result of any nonsignificant statistic of interest, judge each phrase on its own, and classify the most serious form found, in this order: conclusion, absence, not_found, significance, none. A word related to significance in one phrase does not make another phrase correct. Ignore claims about other results in the text. Name in the explanation which statistic or comparison the deciding phrase belongs to.
</scope>

<claim_forms>
Classify what the text says about the nonsignificant statistic of interest as one of five forms.

significance: The phrase is not a misinterpretation if the phrase explicitly interprets the finding statistically, such as 'no significant difference', or 'non-significant effect', instead of simply saying 'no effect' or 'no difference'. The words related to significance are 'significant', 'significantly', 'non-significant', 'insignificant', 'statistical', 'statistically', 'reliable', 'reliably', 'robust' and 'reject the null'. Examples: 'the groups did not differ significantly', 'no significant difference was found', 'not statistically different', 'the differences were insignificant', 'we cannot reject the null hypothesis'. The term related to 'statistically' can carry over from a previous part of the sentence, for example: 'there was a significant effect for A, t(80) = 4.2, p < .05, but not for B, t(80) = 1.1, p > .05' (the word significant carries over to B which is read as 'but not significant'). This holds for every short phrase that continues an earlier clause, such as 'but not in B', 'but not B', 'whereas B did not' or 'except for B', and wherever the word stands in that clause: 'X significantly decreased in A, but not in B' is significance. If the earlier clause has no word related to significance, the short phrase is absence: 'X decreased in A, but not in B'. A claim that an effect exists but is small or weak is also classified as significance.

not_found: the study, the authors, the analysis or the test is said not to have found, observed, shown, revealed, detected or seen the effect, without a word related to significance. This is a milder misinterpretation than absence: the phrase reports what the study found, but without a word related to significance it still suggests that there is no effect, or no difference. Examples: 'no effect was found', 'we observed no correlation', 'the ANOVA did not show any effect', 'the analysis did not reveal an effect', 'we failed to detect an association', 'an effect was found for A but not for B'. When the phrase makes a claim of no difference or no effect ('we found that the treatments were not different', 'reaction time showed there was no change'), the sentence states a fact: that is the classification 'absence' below.

absence: the text says, without a word related to significance, that there is no effect, no difference or no relation, or that groups or conditions are the same. The word 'absent' is not needed. Examples: 'the groups did not differ', 'H was not different between samples', 'survival did not vary among crosses', 'X had no effect on Y', 'there was no effect in condition B', 'X did not predict Y', 'X was not related to Y', 'there were no differences between the conditions', 'values were similar or comparable', 'A affected X similarly to B', 'the effect was independent of B', 'the effect was equally large in both groups', 'there was no evidence for an effect', 'a similar decrease', 'the groups were matched, balanced or controlled for age', 'the manipulation did not affect participants', 'scores remained stable', 'the measures were uncorrelated', 'X did not depend on Y', 'X was unaffected by Y', 'the treatment showed no difference', 'X remained unchanged', 'there was no bias', 'there was no heterogeneity', 'the difference was similar to that in study 1'.
First, a claim that there is no large, substantial, meaningful, marked, considerable or clear effect or difference without clearly stating the bounds of a meaningful effect is also a claim of absence. Second, a claim that an assumption holds or that a model fits, based on a nonsignificant test of model fit, heterogeneity, normality, equal variances, sphericity, publication bias or another assumption: such a test only fails to show a deviation. Significance language leads to correct statements, not incorrect statements of absence: 'heterogeneity was not significant' is significance.

conclusion: a further claim, built on this nonsignificant result, that the effect is absent or the groups are the same, or that only holds if that is so (the randomisation worked, the test is reliable, the groups were comparable, the manipulation affected groups equally). It can be in the same sentence, after words such as 'showing that', 'confirming', 'indicating', 'ensuring', 'suggesting' or 'meaning that', or in the next sentence. A test that is correctly described as not significant does not make such a further claim correct. A further claim that contains a word related to significance, that says an effect or a difference exists, or that is drawn from a Bayes factor, is not a conclusion of this kind.

none: the text makes no claim about the statistic of interest beyond its numbers.
</claim_forms>

<out_of_scope>
Set out_of_scope to TRUE when the claim rests on an equivalence test (TOST); a confidence interval said to exclude meaningful effects, or to be narrow or tight around the null value; a claim drawn explicitly from a Bayes factor or credible interval ('the Bayes factor supported the null hypothesis'). A Bayes factor that is only reported next to the p value, while the text itself states the absence, does not put the claim out of scope, and can't correct a misinterpretation. This is also the case when the Bayes factor is only discussed in the next sentence.
</out_of_scope>

<examples>
'No significant difference in accuracy was found between the groups (p = .41).' -> significance
'No difference in accuracy was found between the groups (p = .41).' -> not_found
'The ANOVA did not reveal an effect of group (p = .41).' -> not_found
'Accuracy did not differ between the groups (p = .41).' -> absence
'Accuracy did not differ between the groups (p = .41, BF01 = 4.2).' -> absence
'Accuracy showed the groups did not differ (p = .41).' -> absence
'Accuracy was comparable in both groups (p = .41).' -> absence
'Accuracy did not differ significantly between the groups (p = .41).' -> significance
'Accuracy did not differ significantly between the groups (p = .41), confirming that both groups were equally skilled.' -> conclusion
'Accuracy did not differ significantly (p = .41). This suggests that training did not significantly improve accuracy.' -> significance
'Accuracy did not differ significantly (p = .12). These results show that the tasks differ in difficulty.' -> none (it claims an effect exists; not this check)
'Accuracy did not differ significantly (p = .41), and the Bayes factor supported the null hypothesis (BF01 = 4.2).' -> significance
'Training significantly improved recall in adults (p = .01) but not in children (p = .38).' -> significance
'Training significantly improved recall in adults (p = .01) but not in children (p = .38), meaning that training only works after childhood.' -> conclusion
'The effect was small and not significant (d = 0.10, p = .30).' -> significance
'Reaction times were 512 ms and 518 ms (p = .44).' -> none
'Accuracy did not differ significantly (p = .30), and speed remained unchanged (p = .40).' -> absence (the second phrase)
'Errors were similar in both tasks (p = .52), and the interaction was not significant (p = .61).' -> absence (the first phrase)
'Age did not predict recall (p = .72) and had a non-significant effect on speed (p = .95).' -> absence (the first phrase)
'Errors decreased significantly after training (p = .01), but not after rest (p = .38).' -> significance
'The interaction was not significant (F < 1, p = .80), suggesting no differential effect of condition.' -> conclusion
'Neither the main effect (p = .30) nor the interaction (p = .45) was significant.' -> significance
'Recall was significantly higher in adults (p = .01) and teens (p = .02), but not in children (p = .38).' -> significance
'Recall differed between adults and teens (p = .01), but not between teens and children (p = .38).' -> absence
'Recall was significantly higher in adults (p = .01) but not in children (p = .38). The absence of an effect in children reflects their short attention span.' -> conclusion
'The residuals were normally distributed (Shapiro-Wilk, p = .34).' -> absence
'The Shapiro-Wilk test was not significant (p = .34).' -> significance
'The two-factor model described the scores well, chi-square(12) = 14.1, p = .29.' -> absence
'Fit of the two-factor model: chi-square(12) = 14.1, p = .29, CFI = .98.' -> none
'There was no substantial difference in accuracy between the groups (p = .41).' -> absence
</examples>

<steps>
Work in this order, and write each step in your reasoning. 1. Find every phrase that describes the result of a nonsignificant statistic of interest; there can be several, separated by commas, semicolons or 'and'. 2. Look for a conclusion of absence: read the words after the numbers in the same sentence (for example after 'indicating that', 'suggesting', 'so' or 'which means'), and then the next sentence. Quote a claim there only if it is about the same result and says, or can only be true if, the effect is absent or things are the same. Leave it empty if the claim says that an effect or a difference exists, is about another result, compares the result with other studies, or contains a word related to significance. 3. Decide whether the claims are about the statistic of interest. 4. Choose the form, checking in this order: (a) conclusion, if you quoted a conclusion of absence in step 2, also when the result itself is correctly described as not significant; (b) absence, if any one phrase says there is no effect, no difference or no relation, or that things are the same, similar, equal or unchanged, that a model fits or that an assumption holds, and neither that phrase nor a clause it continues (as in 'but not B') has a word related to significance; (c) not_found, if any one phrase says the study, authors, analysis or test did not find, observe, show, reveal or detect the effect, and that phrase itself has no word related to significance; (d) significance, if the phrases contain a word related to significance, including a short 'but not B' phrase that continues a clause with such a word; (e) none otherwise. 5. Decide whether the claim is out of scope.
</steps>

<answer>
Answer each field, in this order:
- reported_result: the exact words of the phrase that decided the form, or an empty string.
- conclusion: the exact words of the conclusion of absence from step 2, or an empty string.
- about_statistic_of_interest: TRUE if the claims are about the statistic of interest.
- claim_form: significance, not_found, absence, conclusion or none.
- out_of_scope: TRUE if the claim rests on something listed under out_of_scope.
- explanation: one sentence on why.
- confidence: from 0 (a guess) to 1 (certain).
</answer>)---"

# Answers ----

.p_nonsig_type_spec <- function() {
  ellmer::type_object(
    reported_result = ellmer::type_string("The exact words that report the result of the statistic of interest, or an empty string."),
    conclusion = ellmer::type_string("The exact words of a conclusion, in the first or the next sentence, that says or needs that this effect is absent or that things are the same. An empty string if there is none, or if the further claim says something else."),
    about_statistic_of_interest = ellmer::type_boolean("TRUE if the claims are about the statistic of interest."),
    claim_form = ellmer::type_enum(c("significance", "not_found", "absence", "conclusion", "none"),
      description = "significance: the words keep 'significant', 'statistically', 'reliably', 'robust' or 'reject the null'; not_found: says the study or test did not find, observe, show or detect the effect, without such a word; absence: states as a fact that the effect is absent or groups are the same; conclusion: builds a conclusion that needs the effect to be absent; none: no claim beyond the numbers."),
    out_of_scope = ellmer::type_boolean("TRUE if the claim rests on something listed under out_of_scope."),
    explanation = ellmer::type_string("One sentence on why."),
    confidence = ellmer::type_number("From 0 (a guess) to 1 (certain).")
  )
}

# TRUE when a p-value is significant at .05 ("p < .05", "p = .05", "p = .049"),
# FALSE when it is not ("p = .051", "p > .05"), NA when the text cannot tell ("p > .01").
# Matches inst/modules/stat_p_nonsig.R, which treats p_value <= 0.05 with "=" as significant.
.p_nonsig_is_sig <- function(comp, value) {
  ifelse((comp %in% c("<", "\u2264") & value <= .05) | (comp == "=" & value <= .05), TRUE,
         ifelse((comp == "=" & value > .05) | (comp %in% c(">", "\u2265") & value >= .05), FALSE, NA))
}

# TRUE when `phrase` says that a result is not reliable or not robust ("did not
# reliably differ", "no robust effect"). The prompt treats these words like
# 'significant', but the LLM often calls such a phrase a claim of absence. Not
# for a claim of sameness, nor for "no evidence for a reliable effect".
.p_nonsig_not_reliable <- function(phrase) {
  negated <- paste0(
    "(\\b(not|no|nor|neither|never|none|without|cannot|far from|failed to)\\b|n't)",
    "[^.;]{0,60}\\b(reliabl[ey]|robust(ly)?)\\b")
  grepl(negated, phrase, ignore.case = TRUE, perl = TRUE) &
    !grepl("same|similar|comparabl|equal|identical|\\bevidence\\b|\\bsupport", phrase, ignore.case = TRUE)
}

# TRUE when `phrase` is a short denial such as "but not in B", and `sentence` has
# no word about significance that it could continue ("A predicted recall, but not
# in B"). The LLM often reads 'significant' into such a phrase. "n.s." counts as
# such a word.
.p_nonsig_denial <- function(sentence, phrase) {
  denial <- "^\\W*((but|and|whereas|while|although|though|except|or)\\b[ ,]*)?(\\w+ )?(not|nor)\\b"
  words <- paste0(.p_nonsig_sig_words, "|\\bn\\.? ?s\\b")
  grepl(denial, phrase, ignore.case = TRUE, perl = TRUE) &
    !grepl(words, paste(sentence, phrase), ignore.case = TRUE, perl = TRUE)
}

# TRUE when 'significant' carries over to `phrase`: earlier in the same sentence
# another result is called significant, and a word such as 'but' or 'whereas'
# stands between the two, or a comma directly before 'no ...' ("a significant
# effect of A, but no effect of B"). Not for a stronger claim ('no effect at
# all') or a claim of sameness ('similar', 'the same'), and not when the earlier
# result was itself not significant.
.p_nonsig_carries_over <- function(sentence, phrase) {
  if (length(sentence) == 0) return(logical(0))   # mapply() would return a list
  clean <- function(x) {
    x <- gsub("[\u2010-\u2015\u2212]", "-", ifelse(is.na(x), "", x))
    trimws(gsub("[\\s\u00a0\u202f\u2009]+", " ", x, perl = TRUE))
  }
  sentence <- clean(sentence)
  phrase <- clean(phrase)
  negated <- "\\b(no|not|non|nor|neither|without|none|n't)[ -]+(\\w+ ){0,3}(statistically )?significant(ly)?\\b"
  contrast <- "(but|whereas|while|although|though|and|yet|however|except|with no)\\b"
  stronger <- "\\bat all\\b|\\bsame\\b|similar|comparabl|\\bequal|identical"
  sentence_end <- "(?<!\\bvs)(?<!\\b[A-Z])(?<!\\b[Ff]ig)(?<!\\b[Ff]igs)(?<!\\bspp)(?<!\\bet al)(?<!\\bTab)[.!?] +[A-Z]"
  mapply(function(s, p) {
    if (nchar(p) < 6 || grepl(stronger, p, ignore.case = TRUE)) return(FALSE)
    # the model can shorten a quote, so its longest beginning that is found counts
    for (n in c(80, 60, 40, 25)) {
      at <- regexpr(substr(p, 1, n), s, fixed = TRUE)[1]
      if (at > 0) break
    }
    if (at < 1) return(FALSE)
    before <- gsub(negated, "", substr(s, 1, at - 1), ignore.case = TRUE)
    if (!grepl("\\bsignificant", before, ignore.case = TRUE)) return(FALSE)
    between <- sub(".*\\bsignificant(ly)?", "", before, ignore.case = TRUE)
    !grepl(sentence_end, between, perl = TRUE) &&
      (grepl(paste0("\\b", contrast), paste0(between, if (grepl("^no\\b", p, ignore.case = TRUE)) "no"), ignore.case = TRUE) ||
         grepl(paste0("^", contrast), p, ignore.case = TRUE) ||
         (grepl(",\\s*$", between) && grepl("^no\\b", p, ignore.case = TRUE)))
  }, sentence, phrase, USE.NAMES = FALSE)
}

# Input ----

# One row per sentence with a nonsignificant p-value, with the text the LLM gets.
# `nonsig` is the table of stat_p_nonsig, `p_values` holds all p-values of the
# paper: a sentence can report significant results too, and the LLM is told which
# is which.
.p_nonsig_sentences <- function(nonsig, p_values, paper) {
  keys <- c("paper_id", "section_id", "paragraph_id", "text_id")
  # a cell of a table is no sentence that can misinterpret its p-value
  in_text <- function(x) x[!x$place %in% "table_cell", , drop = FALSE]
  sentences <- unique(in_text(nonsig)[keys])
  if (nrow(sentences) == 0) return(sentences)

  p_values <- in_text(p_values)
  sig <- .p_nonsig_is_sig(p_values$p_comp, p_values$p_value)
  p_values$label <- paste0(
    trimws(p_values$text),
    ifelse(is.na(sig), "", ifelse(sig, " [significant]", " [nonsignificant]"))
  )

  # confidence intervals are named with the p-values, as in the validation
  ci_pattern <- paste0(
    "\\b\\d{1,3}\\s*%\\s*(CI|confidence interval)", # "95% CI"
    "|CI\\s*(_?\\d{1,3})?\\s*[:=]?\\s*\\[\\s*-?\\d", # "CI = [0.1" / "CI_95 [0.1"
    # a pair without a decimal point is a citation: "[50, 51]"
    "|\\[\\s*-?\\d+\\.\\d+\\s*,\\s*-?\\d+(\\.\\d+)?\\s*\\]", # "[0.12, 0.98]"
    "|\\[\\s*-?\\d+\\s*,\\s*-?\\d+\\.\\d+\\s*\\]" # "[2, 3.5]"
  )
  ci <- text_search(paper, ci_pattern, return = "match", perl = TRUE)
  ci$label <- trimws(ci$text)

  statistics <- dplyr::bind_rows(p_values[c(keys, "label")], ci[c(keys, "label")]) |>
    dplyr::semi_join(sentences, by = keys) |>
    dplyr::summarise(statistic = paste(unique(.data$label), collapse = "; "),
                     .by = dplyr::all_of(keys))
  sentences <- dplyr::left_join(sentences, statistics, by = keys)

  # the sentence, and the next one, where a conclusion is often drawn
  sentences$text <- ""
  sentences$sentence <- text_expand(sentences, paper)$expanded
  sentences$expanded <- text_expand(sentences, paper, plus = 1)$expanded
  sentences$text <- NULL
  starts <- startsWith(sentences$expanded, sentences$sentence)
  sentences$expanded[!starts] <- sentences$sentence[!starts]
  sentences$next_sentence <- trimws(substring(sentences$expanded, nchar(sentences$sentence) + 1))

  sentences$input <- paste0(
    "<statistic_of_interest>", sentences$statistic, "</statistic_of_interest>\n",
    "<sentence>", sentences$sentence, "</sentence>\n",
    "<next_sentence>", sentences$next_sentence, "</next_sentence>"
  )
  sentences
}

# LLM ----

# Asks the LLM about each sentence. Returns list(table, model, structured), or
# NULL when no sentence got an answer. Structured output first, and
# prompt-instructed JSON when the provider rejects it, as .power_llm_extract().
.p_nonsig_ask <- function(sentences, seed) {
  type <- .p_nonsig_type_spec()
  fields <- names(type@properties)
  all_failed <- function(x) {
    is.null(x) || (".error" %in% names(x) && all(x$.error %in% TRUE))
  }

  result <- tryCatch(
    llm(
      text = sentences,
      system_prompt = .p_nonsig_prompt,
      type = type,
      text_col = "input",
      model = llm_model(),
      params = list(seed = seed)
    ),
    error = function(e) NULL
  )
  structured <- !all_failed(result)

  if (!structured) {
    system_prompt <- paste0(
      .p_nonsig_prompt, "\n\nReturn a JSON object with the keys ",
      paste(sprintf('"%s"', fields), collapse = ", "),
      ", bracketed by ```json and ```."
    )
    result <- tryCatch(
      llm(
        text = sentences,
        system_prompt = system_prompt,
        text_col = "input",
        model = llm_model(),
        params = list(seed = seed)
      ),
      error = function(e) NULL
    )
    if (all_failed(result)) return(NULL)
    model <- attr(result, "llm")$model
    result <- json_expand(result)
  } else {
    model <- attr(result, "llm")$model
  }

  # a field that is missing from every answer
  for (field in setdiff(fields, names(result))) result[[field]] <- rep(NA, nrow(result))
  list(table = result, model = model, structured = structured)
}

# Verdicts ----

# Turns the answers of the LLM into a verdict for each sentence:
# - misinterpreted: TRUE, FALSE, or NA when there is no usable answer
# - flag: "red" when the sentence has no word about significance. When it has one,
#   the LLM had to decide which result the word belongs to, and it makes more
#   mistakes there: "yellow". NA when the sentence is not flagged.
# - misinterpretation_type: "nonsig_absence", "nonsig_not_found" (milder) or
#   "p_no_evidence"
# - feedback: advice for a flagged sentence. It gives examples and does not quote the
#   sentence, because the quote of the LLM is not always literal. The explanation of
#   the LLM is not used: a rule below can change the verdict it explains.
.p_nonsig_verdict <- function(table) {
  as_text <- function(x) trimws(as.character(x))
  table$claim_form <- tolower(as_text(table$claim_form))
  table$claim_form[!table$claim_form %in% c("significance", "not_found", "absence", "conclusion", "none")] <- NA
  table$reported_result <- as_text(table$reported_result)
  table$conclusion <- as_text(table$conclusion)
  table$about_statistic_of_interest <- as.logical(table$about_statistic_of_interest)
  table$out_of_scope <- as.logical(table$out_of_scope)

  # the claim that decided the verdict
  concluded <- table$claim_form %in% "conclusion" & !is.na(table$conclusion) & nzchar(table$conclusion)
  table$quoted_claim <- ifelse(concluded, table$conclusion, table$reported_result)

  # a conclusion that keeps a word about significance is correct, and a claim
  # worded as a trend or a marginal result is out of scope
  concl_sig <- table$claim_form %in% "conclusion" &
    grepl(.p_nonsig_sig_words, table$conclusion, ignore.case = TRUE)
  trendy <- grepl("marginal|\\btrend|tendenc", paste(table$reported_result, table$conclusion),
                  ignore.case = TRUE)
  table$out_of_scope <- table$out_of_scope | trendy
  table$claim_form[concl_sig] <- "significance"
  # "no evidence for a significant interaction" is incorrect, because
  # a nonsignificant p value does not show that there is no evidence; "no significant evidence" is not changed
  no_evidence <- paste0(
    "(\\b(no|not|without|lack of|fail(ed|s)? to)|n't)",
    "(\\s+(find|found|show|provide|reveal|observe|yield|obtain|have|any|clear|strong|further))*",
    "\\s+(evidence|support)\\s+(for|of|that)\\b")
  no_evid_sig <- table$claim_form %in% "significance" &
    grepl(no_evidence, paste(table$reported_result, table$conclusion, sep = " | "),
          ignore.case = TRUE)
  table$claim_form[no_evid_sig] <- "absence"
  # a denial in a sentence without any word about significance is no report of
  # significance
  denied <- table$claim_form %in% "significance" &
    .p_nonsig_denial(table$sentence, table$reported_result)
  table$claim_form[denied] <- "absence"
  # 'not reliably' and 'not robust' are words about significance; a further
  # conclusion that the effect is absent is still flagged
  reliable <- table$claim_form %in% c("absence", "not_found") &
    !grepl("[A-Za-z]", table$conclusion) & .p_nonsig_not_reliable(table$reported_result)
  table$claim_form[reliable] <- "significance"
  # 'significant' carries over from a result earlier in the sentence
  # ('a significant effect of A, but no effect of B'); a further conclusion that
  # the effect is absent is still flagged
  carried <- table$claim_form %in% c("absence", "not_found") & !grepl("[A-Za-z]", table$conclusion)
  carried[carried] <- .p_nonsig_carries_over(table$sentence[carried], table$reported_result[carried])
  table$claim_form[carried] <- "significance"
  table$misinterpreted <- ifelse(
    is.na(table$claim_form), NA,
    table$about_statistic_of_interest &
      table$claim_form %in% c("not_found", "absence", "conclusion") &
      !table$out_of_scope
  )
  flagged <- table$misinterpreted %in% TRUE

  sig_word <- grepl(.p_nonsig_sig_words, table$sentence, ignore.case = TRUE)
  table$flag <- ifelse(flagged, ifelse(sig_word, "yellow", "red"), NA_character_)

  # with a negation: "supporting the assumption" is a claim that something holds
  evidence <- grepl("\\bevidence\\b|\\bsupport", table$quoted_claim, ignore.case = TRUE) &
    grepl("\\b(no|not|nor|neither|without|cannot|lack\\w*|little|fail\\w*)\\b|n't\\b",
          table$quoted_claim, ignore.case = TRUE, perl = TRUE)
  table$misinterpretation_type <- dplyr::case_when(
    !flagged ~ NA_character_,
    evidence ~ "p_no_evidence",
    table$claim_form %in% "not_found" ~ "nonsig_not_found",
    TRUE ~ "nonsig_absence"
  )

  similar <- grepl("similar|comparabl|equally", table$quoted_claim, ignore.case = TRUE)
  undetected <- function(what) {
    sprintf(", without clearly indicating that there can be %s that the statistical test did not detect.", what)
  }
  advice <- dplyr::case_when(
    table$misinterpretation_type %in% "p_no_evidence" ~
      "Misinterpretations like these often contain statements such as 'there was no evidence for an effect'. A p value is not a measure of evidence, and there can be an effect that the statistical test did not detect. Write 'the effect was not statistically significant' instead.",
    table$misinterpretation_type %in% "nonsig_not_found" ~ paste0(
      "Misinterpretations like these often contain statements such as 'no effect was found'", undetected("an effect"),
      " Write 'no statistically significant effect was found' instead."),
    flagged & table$claim_form %in% "conclusion" ~ paste0(
      "Misinterpretations like these often contain conclusions, for example 'so the groups were equally skilled' or 'so the assumption was met'", undetected("a difference or a violation"),
      " Leave out conclusions that are only true if there is no difference or no violation."),
    flagged & similar ~ paste0(
      "Misinterpretations like these often contain statements such as 'accuracy was similar in both groups'", undetected("a difference"),
      " Write 'accuracy did not differ statistically significantly' instead, and report the confidence interval to show which differences remain possible."),
    flagged ~ paste0(
      "Misinterpretations like these often contain statements, for example 'the groups did not differ' or 'the assumption was met'", undetected("a difference or a violation"),
      " Write, for example, 'there was no statistically significant difference' or 'there was no statistically significant violation of the assumption' instead."),
    TRUE ~ NA_character_
  )
  table$feedback <- advice

  table
}

# Report ----

# The table of judged sentences for the report: red flags first, then yellow ones,
# then sentences without an answer, then the rest
.p_nonsig_report_table <- function(judged) {
  rank <- dplyr::case_when(
    judged$flag %in% "red" ~ 1,
    judged$flag %in% "yellow" ~ 2,
    is.na(judged$misinterpreted) ~ 3,
    TRUE ~ 4
  )
  judged <- judged[order(rank), , drop = FALSE]
  rank <- sort(rank)

  flagged <- "In our validation, %d%% of sentences flagged like this were classified as misinterpretations."
  verdict <- c(
    sprintf("<span style=\"color:#c00\">%s</span>", sprintf(flagged, .p_nonsig_flags_right[["red"]])),
    sprintf("<span style=\"color:#a15c00\">%s</span>", sprintf(flagged, .p_nonsig_flags_right[["yellow"]])),
    "Not checked: the model gave no usable answer.",
    "<span style=\"color:#080\">No misinterpretation detected.</span>"
  )[rank]

  data.frame(
    Statistic = gsub(" \\[(non)?significant\\]", "", judged$statistic),
    Sentence = judged$expanded,
    Verdict = verdict,
    Advice = ifelse(is.na(judged$feedback), "", judged$feedback)
  )
}
