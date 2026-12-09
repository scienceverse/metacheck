test_that("forensic_check tests GRIM, GRIMMER, DEBIT, and SD range accurately", {
  # GRIM + GRIMMER pass: N=10, M=3.00, SD=0.47 (eight 3s, one 2, one 4 => SD=0.4714)
  p_ok <- test_paper(text = "Participants scored M = 3.00, SD = 0.47, N = 10 on the task.")
  r_ok <- module_run(p_ok, "forensic_check")
  expect_equal(r_ok$traffic_light, "green")
  expect_true(r_ok$table$grim[1])
  expect_true(r_ok$table$grimmer[1])

  # GRIM fail: M=3.45 with N=12 is impossible for integer data (41/12=3.42, 42/12=3.50)
  p_grim <- test_paper(text = "In the small group, M = 3.45, SD = 1.10, N = 12.")
  r_grim <- module_run(p_grim, "forensic_check")
  expect_equal(r_grim$traffic_light, "yellow")
  expect_false(r_grim$table$grim[1])
  expect_equal(r_grim$summary_table$n_grim_failed[1], 1L)

  # GRIMMER parity fail: N=10, M=3.00 (S=30 even), SD=0.33 requires Q=91 (odd!)
  p_grimmer <- test_paper(text = "Scores averaged M = 3.00, SD = 0.33, N = 10.")
  r_grimmer <- module_run(p_grimmer, "forensic_check")
  expect_equal(r_grimmer$traffic_light, "yellow")
  expect_true(r_grimmer$table$grim[1])
  expect_false(r_grimmer$table$grimmer[1])

  # DEBIT pass vs fail on binary variable (N=10, k=5 => M=0.50, SD=sqrt(25/90)=0.527 -> 0.53)
  p_deb_ok <- test_paper(text = "Binary accuracy was M = 0.50, SD = 0.53, N = 10.")
  r_deb_ok <- module_run(p_deb_ok, "forensic_check")
  expect_true(r_deb_ok$table$debit[1])

  p_deb_bad <- test_paper(text = "Binary accuracy was M = 0.50, SD = 0.12, N = 10.")
  r_deb_bad <- module_run(p_deb_bad, "forensic_check")
  expect_equal(r_deb_bad$traffic_light, "yellow")
  expect_false(r_deb_bad$table$debit[1])

  # SD range fail on 1-5 Likert scale (max possible SD for M=3.00, N=50 is ~2.02)
  p_sd <- test_paper(text = "Rated on a 1-5 Likert scale, M = 3.00, SD = 3.50, N = 50.")
  r_sd <- module_run(p_sd, "forensic_check")
  expect_equal(r_sd$traffic_light, "yellow")
  expect_false(r_sd$table$sd_range[1])

  # No stats -> na
  expect_equal(module_run(test_paper(text = "No descriptive statistics here."), "forensic_check")$traffic_light, "na")
})

test_that("prereg_dates compares preregistration, data collection, and ethics dates", {
  p_pro <- test_paper(text = c(
    "Ethics approval was granted by the institutional review board on December 1, 2023.",
    "The study was preregistered on OSF on January 15, 2024.",
    "Data were collected between March 2024 and May 2024."
  ))
  r_pro <- module_run(p_pro, "prereg_dates")
  expect_equal(r_pro$traffic_light, "green")
  expect_equal(r_pro$summary_table$timeline_status[1], "prospective")
  expect_false(r_pro$summary_table$ethics_after_data[1])

  p_retro <- test_paper(text = c(
    "Data were collected from January 1, 2024 to February 20, 2024.",
    "The study was preregistered on 2024-04-10."
  ))
  r_retro <- module_run(p_retro, "prereg_dates")
  expect_equal(r_retro$traffic_light, "red")
  expect_equal(r_retro$summary_table$timeline_status[1], "retrospective_after")

  p_during <- test_paper(text = c(
    "Data were collected from January 1, 2024 to March 30, 2024.",
    "The protocol was preregistered on February 15, 2024."
  ))
  r_during <- module_run(p_during, "prereg_dates")
  expect_equal(r_during$traffic_light, "yellow")
  expect_equal(r_during$summary_table$timeline_status[1], "retrospective_during")

  p_eth <- test_paper(text = c(
    "Data were collected in January 2024.",
    "Ethical approval was obtained in April 2024."
  ))
  r_eth <- module_run(p_eth, "prereg_dates")
  expect_equal(r_eth$traffic_light, "yellow")
  expect_true(r_eth$summary_table$ethics_after_data[1])

  expect_equal(module_run(test_paper(text = "No dates mentioned."), "prereg_dates")$traffic_light, "na")
})

test_that("author_screen screens offline rw_authors and online OpenAlex/RW/PubPeer with disambiguation", {
  p <- test_paper(text = "A short replication paper.")
  p$author <- data.frame(
    given = c("Alice", "Bob"),
    family = c("Smith", "Jones"),
    orcid = c("0000-0001-2345-6789", NA_character_),
    stringsAsFactors = FALSE
  )

  # Disabled by default -> na
  expect_equal(module_run(p, "author_screen")$traffic_light, "na")

  # Offline rw_authors clean -> green
  rw_clean <- data.frame(
    Author = "Someone Else; Another Person",
    OriginalPaperDOI = "10.1234/other",
    Title = "Unrelated paper",
    RetractionNature = "Retraction",
    stringsAsFactors = FALSE
  )
  expect_equal(module_run(p, "author_screen", rw_authors = rw_clean)$traffic_light, "green")

  # Offline rw_authors hit -> yellow with name_only homonym caveat
  rw_hit <- data.frame(
    Author = "Alice Smith; Co Author",
    OriginalPaperDOI = "10.1234/retracted",
    Title = "Prior retracted study",
    RetractionNature = "Retraction",
    stringsAsFactors = FALSE
  )
  r_hit <- module_run(p, "author_screen", rw_authors = rw_hit)
  expect_equal(r_hit$traffic_light, "yellow")
  expect_equal(r_hit$table$match_type[1], "name_only")
  expect_true(grepl("homonyms", r_hit$summary_text, ignore.case = TRUE))

  # Online lookup mocked via OpenAlex ORCID -> bundled Wakefield retracted DOI
  p_orc <- test_paper(text = "A paper.")
  p_orc$author <- data.frame(
    given = "Alice", family = "Smith", orcid = "0000-0001-2345-6789",
    stringsAsFactors = FALSE
  )
  httr2::local_mocked_responses(function(req) {
    if (grepl("api\\.openalex\\.org/works", req$url)) {
      httr2::response_json(body = list(
        results = list(
          list(doi = "https://doi.org/10.1016/S0140-6736(97)11096-0", title = "Prior retracted work")
        )
      ))
    } else {
      httr2::response(status_code = 404)
    }
  })
  r_oa <- module_run(p_orc, "author_screen", online_lookup = TRUE, check_pubpeer = FALSE)
  expect_equal(r_oa$traffic_light, "yellow")
  expect_equal(r_oa$table$match_type[1], "orcid")
  expect_equal(r_oa$table$source[1], "retractionwatch")
})

test_that("duplicate_text detects internal duplication and optional Europe PMC overlap", {
  p_clean <- test_paper(text = c(
    "Participants completed a computerized lexical decision task measuring reaction times across sixty English words.",
    "Statistical analyses were conducted using hierarchical Bayesian linear mixed effects models with weakly informative priors."
  ))
  r_clean <- module_run(p_clean, "duplicate_text")
  expect_equal(r_clean$traffic_light, "green")
  expect_equal(r_clean$summary_table$n_internal_duplicates[1], 0L)

  dup_sent <- "Participants completed a computerized lexical decision task measuring reaction times across sixty English words in a quiet room."
  p_dup <- test_paper(text = c(
    dup_sent,
    "Statistical analyses were conducted using hierarchical Bayesian linear mixed effects models with weakly informative priors.",
    dup_sent
  ))
  r_dup <- module_run(p_dup, "duplicate_text")
  expect_equal(r_dup$traffic_light, "yellow")
  expect_equal(r_dup$summary_table$n_internal_duplicates[1], 1L)
  expect_equal(r_dup$table$match_type[1], "internal")
  expect_gte(r_dup$table$similarity[1], 0.99)

  # Optional Europe PMC external check (mocked)
  httr2::local_mocked_responses(function(req) {
    if (grepl("ebi\\.ac\\.uk/europepmc", req$url)) {
      httr2::response_json(body = list(
        resultList = list(result = list(
          list(doi = "10.9999/external.paper", title = "External Published Study")
        ))
      ))
    } else {
      httr2::response(status_code = 404)
    }
  })
  r_ext <- module_run(p_clean, "duplicate_text", check_online = TRUE, max_queries = 1L)
  expect_equal(r_ext$traffic_light, "yellow")
  expect_equal(r_ext$summary_table$n_external_matches[1], 1L)
  expect_equal(r_ext$table$external_doi[1], "10.9999/external.paper")
})
