test_that(".text_acronym_definitions finds the abbreviations a text defines", {
  tx <- c("We used the Positive and Negative Affect Schedule (PANAS; Watson et al., 1988) and the Montreal Cognitive Assessment (MoCA).",
          "Depression was measured with the Beck Depression Inventory-II [BDI-II], and the PHQ (Patient Health Questionnaire).",
          "the Center for Epidemiologic Studies Depression Scale (CES-D) and the State-Trait Anxiety Inventory (STAI).",
          "a standard deviation (SD = 1.2), see Table 1 (Study 2) and the PANAS (Positive and Negative Affect Schedule).")
  d <- metacheck:::.text_acronym_definitions(tx)
  expect_equal(d$base, c("PANAS", "MoCA", "BDI", "CESD", "STAI", "PHQ"))
  expect_equal(d$name, c("Positive and Negative Affect Schedule", "Montreal Cognitive Assessment",
                         "Beck Depression Inventory-II", "Center for Epidemiologic Studies Depression Scale",
                         "State-Trait Anxiety Inventory", "Patient Health Questionnaire"))
  expect_equal(d$abbreviation[3], "BDI-II")
  expect_equal(nrow(metacheck:::.text_acronym_definitions(c(NA, ""))), 0)
  # the letters must be the starts of the words in order
  expect_equal(nrow(metacheck:::.text_acronym_definitions("the first trial block (XYZ) was")), 0)
})

test_that(".scale_names_from_text names a set by the abbreviation its columns begin with", {
  paper <- test_paper("x")
  paper$text <- data.frame(text_id = 1:2, text = c(
    "Flexibility was measured with the Acceptance and Action Questionnaire-II [AAQ-II; Bond, 2011].",
    "Distress with the Depression Anxiety Stress Scales (DASS-21). The BIS (Behavioral Inhibition System) and the BIS (Barratt Impulsiveness Scale)."))
  g <- data.frame(source_file = rep("f.csv", 5))
  g$columns <- I(list(paste0("AAQ_", 1:7), paste0("DASS_Stress_", c(1, 6, 8)), paste0("dassAnxiety", 1:3),
                      paste0("BIS", 1:4), c("age", "sex")))
  out <- metacheck:::.scale_names_from_text(g, NULL, paper)
  # the words after the abbreviation are the subscale (with hunspell)
  sub_s <- if (requireNamespace("hunspell", quietly = TRUE)) c(": Stress", ": Anxiety") else c("", "")
  expect_equal(out$scale, c("Acceptance and Action Questionnaire-II",
                            paste0("Depression Anxiety Stress Scales", sub_s), NA, NA))
  expect_equal(out$scale_source, c("manuscript", "manuscript", "manuscript", NA, NA))
  # a set named before keeps its name; without a paper nothing changes
  g$scale <- c("Mine", NA, NA, NA, NA)
  expect_equal(metacheck:::.scale_names_from_text(g, NULL, paper)$scale[1], "Mine")
  expect_identical(metacheck:::.scale_names_from_text(g, NULL, NULL), g)
})

test_that(".scale_names_from_text adds the subscale the column names give", {
  skip_if_not_installed("hunspell")
  paper <- test_paper("Validating the Big Five Aspect Scales (BFAS) in German.")
  g <- data.frame(source_file = rep("f.csv", 3))
  g$columns <- I(list(sprintf("bfas_compassion_%02d", 1:10), sprintf("bfas_xqz_%02d", 1:3),
                      c("bfas_intellect_01", "bfas_openness_01")))
  expect_equal(metacheck:::.scale_names_from_text(g, NULL, paper)$scale,
               c("Big Five Aspect Scales: Compassion", "Big Five Aspect Scales", "Big Five Aspect Scales"))
})

test_that(".scale_names_from_text finds the abbreviation later in the names and without punctuation", {
  paper <- test_paper(c(
    "Gambling was measured with the Problem Gambling Severity Index (PGSI).",
    "Depression with the Center for Epidemiologic Studies Depression Scale (CES-D).",
    "Avoidance with the Situational Pathogen Avoidance Scale (SPA; Makhanova, 2021).",
    "Higher Situational Pathogen Avoidance (SPA) scores mean more avoidance.",
    "Means and standard deviations (SD) are given; trust in artificial intelligence (AI) was rated."))
  g <- data.frame(source_file = rep("f.csv", 5))
  g$columns <- I(list(paste0("T0_pgsi_", c("chasing", "tolerance", "health")), paste0("CES.D_", 1:4, "_index"),
                      sprintf("SPA%02d", 1:5), paste0("asd_sd_", 1:3), paste0("trust_ai_0", 1:3)))
  out <- metacheck:::.scale_names_from_text(g, NULL, paper)
  # a later part of 2 letters (sd, ai) is not taken for the abbreviation
  expect_equal(out$scale, c("Problem Gambling Severity Index", "Center for Epidemiologic Studies Depression Scale",
                            "Situational Pathogen Avoidance Scale", NA, NA))
  expect_equal(metacheck:::.acronym_pick_name(c("Situational Pathogen Avoidance", "Situational Pathogen Avoidance Scale")),
               "Situational Pathogen Avoidance Scale")
  expect_true(is.na(metacheck:::.acronym_pick_name(c("Behavioral Inhibition System", "Barratt Impulsiveness Scale"))))
  p <- metacheck:::.column_name_parts("CES.D_1_index")
  expect_true("cesd" %in% p$start)
  expect_equal(metacheck:::.column_name_parts("cognpre_MFC1")$later, "mfc")
  # a name that begins with an abbreviation of its own: its later parts are codes
  expect_length(metacheck:::.column_name_parts("AGQ2_PAG")$later, 0)
})

test_that(".scale_names_from_columns names a set by the words its columns begin with", {
  skip_if_not_installed("hunspell")
  g <- data.frame(source_file = rep("f.csv", 5))
  g$columns <- I(list(paste0("National_Identification_", 1:3), paste0("lwai_ac", 1:3),
                      paste0("POLKNOW_Q", 1:3), paste0("item_", 1:3), paste0("jobDemands", 1:3)))
  out <- metacheck:::.scale_names_from_columns(g)
  expect_equal(out$scale, c("National Identification", NA, NA, NA, "Job Demands"))
  expect_equal(out$scale_source, c("column_names", NA, NA, NA, "column_names"))
  expect_equal(out$confidence[1], "low")
})

test_that(".scale_items_scored_correct marks answers scored correct or incorrect", {
  cdf <- data.frame(source_file = "f.csv",
                    column_name = c(paste0("POLKNOW_Q", 7:9, "_corr"), paste0("acc", 1:3), paste0("yes", 1:3),
                                    paste0("r", 1:3), paste0("k", 1:3)),
                    min = 0, max = c(rep(1, 9), 1, 5, 5, rep(1, 3)))
  lab <- data.frame(source_file = "f.csv", column_name = paste0("k", 1:3),
                    label = c("Item 1 (1 = correct)", NA, NA))
  sc <- function(cols, l = NULL) metacheck:::.scale_items_scored_correct(cols, "f.csv", cdf, l)
  expect_true(sc(paste0("POLKNOW_Q", 7:9, "_corr")))
  expect_true(sc(paste0("acc", 1:3)))
  expect_false(sc(paste0("yes", 1:3)))          # 0/1, but nothing says correct
  expect_false(sc(paste0("r", 1:3)))            # not 0/1
  expect_false(sc(paste0("k", 1:3)))
  expect_true(sc(paste0("k", 1:3), lab))        # the codebook says correct
  expect_false(sc("acc1"))
})

test_that(".scale_names_llm names the sets from the model's answer", {
  sent <- NULL
  fake_llm <- function(text, text_col, ...) {
    sent <<- text[[text_col]][1]
    df <- data.frame(sets.id = paste0("S", 1:6),
                     sets.name = c("Acceptance and Action Questionnaire (AAQ)", "political knowledge", "",
                                   "Effort-Reward Imbalance Scale", "FFMQ", "lit_"),
                     sets.subscale = c("Avoidance", "", "", "", "Observing", "information literacy"),
                     sets.named_in = c("paper", "column names", "none", "paper", "paper", "column names"),
                     sets.confidence = c("high", "medium", "low", "high", "high", "low"))
    class(df) <- c("metacheck_llm", "data.frame")
    df
  }
  testthat::local_mocked_bindings(llm = fake_llm, llm_use = function(...) TRUE)
  g <- data.frame(source_file = rep("f.csv", 7), prefix = c("AAQ", "POLKNOW", "x", "DASS", "ERI", "FFMQ", "lit"),
                  scale = c(NA, NA, NA, "Depression Anxiety Stress Scales", NA, NA, NA),
                  scale_source = c(NA, NA, NA, "manuscript", NA, NA, NA))
  g$columns <- I(list(paste0("AAQ_", 1:3), paste0("POLKNOW_", 1:3), paste0("x", 1:3), paste0("DASS_", 1:3),
                      paste0("ERI_", 1:3), paste0("FFMQ_", 1:3), paste0("lit_", 1:3)))
  cdf <- data.frame(source_file = "f.csv", column_name = unlist(g$columns),
                    min = c(1, 1, 1, 0, 0, 0, 1, 1, 1, 0, 0, 0, 1, 1, 1, 1, 1, 1, 1, 1, 1),
                    max = c(7, 7, 7, 1, 1, 1, 5, 5, 5, 3, 3, 3, 5, 5, 5, 5, 5, 5, 5, 5, 5))
  lab <- data.frame(source_file = "f.csv", column_name = "AAQ_1", label = "I am afraid of my feelings")
  paper <- test_paper(c("Flexibility was measured with the Acceptance and Action Questionnaire, seven items.",
                        "Mindfulness was measured with the Five Facet Mindfulness Questionnaire (FFMQ).",
                        "The FFMQ subscale Observing had eight items."))
  out <- metacheck:::.scale_names_llm(g, cdf, lab, paper)
  # a paper name not in the text sent (ERI) is dropped, as is a subscale not
  # in it (Avoidance); an abbreviation the paper defines takes its full name
  # (FFMQ); a column name is not a name (lit_)
  expect_equal(out$scale, c("Acceptance and Action Questionnaire (AAQ)", "political knowledge", NA,
                            "Depression Anxiety Stress Scales", NA,
                            "Five Facet Mindfulness Questionnaire: Observing", NA))
  expect_equal(out$scale_source, c("manuscript", "self_generated", NA, "manuscript", NA, "manuscript", NA))
  # the model does not decide whether the items are scored correct or incorrect
  expect_false("item_scoring" %in% names(out))
  # the request lists the sets not named from the paper, with item wording
  expect_match(sent, "S1: 3 columns: AAQ_1, AAQ_2, AAQ_3; answers 1 to 7; item wording: I am afraid", fixed = TRUE)
  expect_false(grepl("DASS_1", sent, fixed = TRUE))
  expect_length(attr(out, "llm_answers"), 1)
  # with the language model off nothing changes
  testthat::local_mocked_bindings(llm_use = function(...) FALSE)
  expect_identical(metacheck:::.scale_names_llm(g, cdf, lab, paper), g)
})

test_that(".acronym_expand_name gives the paper's full name of an abbreviation", {
  defs <- metacheck:::.text_acronym_definitions(c(
    "We used the Patient Health Questionnaire (PHQ-9).", "Mindfulness: Five Facet Mindfulness Questionnaire (FFMQ)."))
  ex <- function(x) metacheck:::.acronym_expand_name(x, defs)
  expect_equal(ex("FFMQ"), "Five Facet Mindfulness Questionnaire")
  expect_equal(ex("ffmq: Observing"), "Five Facet Mindfulness Questionnaire: Observing")
  expect_equal(ex("PHQ\u20119"), "Patient Health Questionnaire")   # with a non-breaking hyphen
  expect_equal(ex("PHQ"), "Patient Health Questionnaire")
  expect_equal(ex("BDI-II"), "BDI-II")                           # not defined
  expect_equal(ex("mindfulness"), "mindfulness")
  expect_equal(metacheck:::.acronym_expand_name("FFMQ", NULL), "FFMQ")
})

test_that(".scale_name_key compares names apart from capitals, punctuation, plurals and 'version' (#850)", {
  key <- metacheck:::.scale_name_key
  expect_equal(key("Big Five Aspects Scale"), key("big five aspect scales"))
  expect_equal(key("Generalized Self Efficacy Scale"), key("Generalized Self-Efficacy Scale"))
  expect_equal(key("Patient Health Questionnaire 8"), key("Patient Health Questionnaire-8"))
  expect_equal(key("Raven's Matrices"), key("Ravens Matrices"))
  expect_equal(key("Short Grit Scale version"), key("Short Grit Scale"))
  # numbers and words for another form stay
  expect_false(key("Big Five Inventory-2") == key("Big Five Inventory"))
  expect_false(key("Revised Life Orientation Test") == key("Life Orientation Test"))
  # a word ending in ss keeps its s
  expect_equal(key("Perceived Stress Scale"), "perceived stress scale")
  expect_equal(key(c(NA, "")), c(NA, ""))
})

test_that(".scale_standard_names gives names the instrument list's spelling (#850)", {
  dict <- list(data.frame(name = c("Social Dominance Orientation", "Generalized Self-Efficacy Scale",
                                   "Big Five Inventory", "boston naming test", "Boston Naming Test")))
  std <- function(x) metacheck:::.scale_standard_names(x, dict)
  expect_equal(std(c("social dominance orientation", "Generalized Self Efficacy Scale",
                     "Big Five Inventory-2", "Depression Anxiety Stress Scales: Stress", NA, "")),
               c("Social Dominance Orientation", "Generalized Self-Efficacy Scale",
                 "Big Five Inventory-2", "Depression Anxiety Stress Scales: Stress", NA, ""))
  # a list with two spellings of one name: the one with the most capitals
  expect_equal(std("boston naming tests"), "Boston Naming Test")
  expect_equal(metacheck:::.scale_standard_names(character(0), dict), character(0))
  # with the package's own lists
  expect_equal(metacheck:::.scale_standard_names("Alcohol Use Disorders Identification test"),
               "Alcohol Use Disorders Identification Test")
})

test_that(".osd_code_and_provenance finds a list name spelled otherwise (#850)", {
  dict <- data.frame(name = "Generalized Self-Efficacy Scale", acronym = "GSE", code = "GSE", source = "curated")
  cp <- metacheck:::.osd_code_and_provenance("generalized self efficacy scales", "gse", "manuscript", dict)
  expect_equal(cp$source, "dictionary")
  cp <- metacheck:::.osd_code_and_provenance("Generalized Efficacy Scale", "gse", "manuscript", dict)
  expect_equal(cp$source, "manuscript")
})

test_that(".scale_name_is_topic tells a topic from an instrument (#850)", {
  topic <- metacheck:::.scale_name_is_topic
  # the issue's names: what is measured, not the instrument
  expect_equal(topic(c("artificial intelligence", "attention deficit hyperactivity disorder",
                       "cardiac output: Base")), c(TRUE, TRUE, TRUE))
  # a word for a kind of instrument, also in the plural and before a subscale
  expect_equal(topic(c("Big Five Aspect Scales: Compassion", "Beck Depression Inventory-II",
                       "Sibling Type Questionnaire", "Power of Food Scale")), rep(FALSE, 4))
  # a name in metacheck's lists without such a word
  expect_false(topic("Social Dominance Orientation"))
  expect_false(topic("social dominance orientations"))
  expect_equal(topic(c(NA, "")), c(FALSE, FALSE))
})

test_that(".scale_source_topics marks only names from the paper (#850)", {
  out <- metacheck:::.scale_source_topics(
    c("artificial intelligence", "artificial intelligence", "Need Scale", NA, "artificial intelligence"),
    c("manuscript", "self_generated", "manuscript", "manuscript", NA))
  expect_equal(out, c("topic", "self_generated", "manuscript", "manuscript", NA))
  expect_equal(metacheck:::.scale_source_topics(character(0), character(0)), character(0))
})

test_that(".scale_names_llm replaces a topic only with an instrument named in the paper (#850)", {
  answer <- NULL
  fake_llm <- function(text, text_col, ...) {
    df <- data.frame(sets.id = paste0("S", 1:3), sets.name = answer$name, sets.subscale = "",
                     sets.named_in = answer$named_in, sets.confidence = "high")
    class(df) <- c("metacheck_llm", "data.frame")
    df
  }
  testthat::local_mocked_bindings(llm = fake_llm, llm_use = function(...) TRUE)
  g <- data.frame(source_file = "f.csv", prefix = c("AI", "AT", "ADHD"),
                  scale = c("artificial intelligence", "artificial intelligence",
                            "attention deficit hyperactivity disorder"),
                  scale_source = "topic", confidence = "high")
  g$columns <- I(list(paste0("ai_", 1:3), paste0("at_", 1:3), paste0("adhd_", 1:3)))
  cdf <- data.frame(source_file = "f.csv", column_name = unlist(g$columns), min = 1, max = 5)
  paper <- test_paper(c("Attitudes were measured with the General Attitudes towards Artificial Intelligence Scale.",
                        "Symptoms of attention deficit hyperactivity disorder (ADHD) were reported by parents."))
  answer <- list(name = c("General Attitudes towards Artificial Intelligence Scale", "attitudes to AI",
                          "attention deficit hyperactivity disorder"),
                 named_in = c("paper", "column names", "paper"))
  out <- metacheck:::.scale_names_llm(g, cdf, NULL, paper)
  # an instrument from the paper replaces the topic; a name the model made
  # up, or a topic again, does not
  expect_equal(out$scale, c("General Attitudes towards Artificial Intelligence Scale",
                            "artificial intelligence", "attention deficit hyperactivity disorder"))
  expect_equal(out$scale_source, c("manuscript", "topic", "topic"))
})

test_that("a topic is recorded as a topic in the scale record (#850)", {
  cp <- metacheck:::.osd_code_and_provenance("artificial intelligence", "ai", "topic",
                                             data.frame(name = character(0)))
  expect_equal(cp$source, "topic")
  expect_match(cp$provenance, "NOT a recognised instrument", fixed = TRUE)
})

test_that(".scale_names_from_text uses abbreviations written as parts joined by dashes", {
  paper <- test_paper(c(
    "Depression with the Quick Inventory of Depressive Symptomatology (QIDS); here the QIDS-SR16.",
    "Motor signs with the Movement Disorders Society-Unified Parkinson's Disease Rating Scale (MDS-UPDRS).",
    "Autonomic symptoms with the SCOPA-AUT; trust in artificial intelligence (AI) with the WADD-AI."))
  g <- data.frame(source_file = rep("f.csv", 5))
  g$columns <- I(list(paste0("t1_qidssr16_", 1:16), paste0("updrs", 1:3, "_score"),
                      paste0("scopa_", c("gi", "ur", "cv")), paste0("wadd_", 1:3), paste0("Q", 1:3)))
  out <- metacheck:::.scale_names_from_text(g, NULL, paper)
  # a part of the abbreviation that the paper defines gives the name; a part
  # of 2 letters (AI) does not; without a definition the abbreviation as written
  expect_equal(out$scale, c("Quick Inventory of Depressive Symptomatology",
                            "Movement Disorders Society-Unified Parkinson's Disease Rating Scale",
                            "SCOPA-AUT", "WADD-AI", NA))
  expect_equal(out$scale_source, c(rep("manuscript", 4), NA))
  # two such abbreviations with different names: no name
  paper2 <- test_paper("We used the SCOPA-AUT and the SCOPA-COG.")
  expect_true(is.na(metacheck:::.scale_names_from_text(g[3, ], NULL, paper2)$scale))
  ab <- metacheck:::.text_dash_abbreviations(c("The QIDS-SR16 and QIDS-SR16, the COVID-19 and Hyposmia-DEB.",
                                                 "Items SDR2-SDR4 were reversed."))
  expect_equal(vapply(ab, function(t) t$token, ""), "QIDS-SR16")
  expect_equal(ab[[1]]$keys, c("qidssr", "qids"))
  # such an abbreviation names an instrument, not a topic
  expect_equal(metacheck:::.scale_name_is_topic(c("TABS-R", "COVID-19", "SDR2-SDR4", "sense of coherence")),
               c(FALSE, TRUE, TRUE, TRUE))
  expect_equal(metacheck:::.is_dash_abbreviation(c("MDS-UPDRS", "QIDS-C16", "DSM-5-TR", "Q1-Q5", "SDR2-SDR4", NA)),
               c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE))
})
