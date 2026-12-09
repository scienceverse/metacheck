test_that("credit_check verifies structured credit_roles metadata", {
  p <- test_paper(text = "We conducted a replication study.")
  p$author <- data.frame(
    given = c("Alice", "Bob"),
    family = c("Smith", "Jones"),
    stringsAsFactors = FALSE
  )
  p$author$credit_roles <- list(
    c("Conceptualization", "Methodology"),
    c("Software", "Writing - review & editing")
  )
  res <- module_run(p, "credit_check")
  expect_equal(res$traffic_light, "green")
  expect_true(res$summary_table$consistent[1])
  expect_equal(res$summary_table$n_authors_missing_roles[1], 0L)
  expect_equal(res$summary_table$n_credited_not_authors[1], 0L)
})

test_that("credit_check parses author-first and role-first CRediT statements", {
  p1 <- test_paper(
    text = "Author contributions: Alice Smith: Conceptualization (lead), Formal analysis - supporting. Bob Jones: Software, Writing - review & editing."
  )
  p1$author <- data.frame(given = c("Alice", "Bob"), family = c("Smith", "Jones"), stringsAsFactors = FALSE)
  r1 <- module_run(p1, "credit_check")
  expect_equal(r1$traffic_light, "green")
  expect_true(r1$summary_table$consistent[1])

  p2 <- test_paper(
    text = "CRediT authorship contribution statement: Conceptualization: A.S., B.J.; Software: B.J."
  )
  p2$author <- data.frame(given = c("Alice", "Bob"), family = c("Smith", "Jones"), stringsAsFactors = FALSE)
  r2 <- module_run(p2, "credit_check")
  expect_equal(r2$traffic_light, "green")
  expect_equal(r2$summary_table$n_authors_with_roles[1], 2L)
})

test_that("credit_check flags missing author roles, extra credited names, and absent statements", {
  p_miss <- test_paper(
    text = "Author contributions: Alice Smith: Conceptualization, Methodology. Charlie Brown: Validation."
  )
  p_miss$author <- data.frame(given = c("Alice", "Bob"), family = c("Smith", "Jones"), stringsAsFactors = FALSE)
  r_miss <- module_run(p_miss, "credit_check")
  expect_equal(r_miss$traffic_light, "yellow")
  expect_false(r_miss$summary_table$consistent[1])
  expect_equal(r_miss$summary_table$n_authors_missing_roles[1], 1L)
  expect_equal(r_miss$summary_table$n_credited_not_authors[1], 1L)
  expect_true("missing_role" %in% r_miss$table$status)
  expect_true("not_an_author" %in% r_miss$table$status)

  p_none <- test_paper(text = "This manuscript reports an experiment with no contribution statement.")
  p_none$author <- data.frame(given = "Alice", family = "Smith", stringsAsFactors = FALSE)
  r_none <- module_run(p_none, "credit_check")
  expect_equal(r_none$traffic_light, "red")
  expect_false(r_none$summary_table$statement_found[1])
})

test_that("repo_archival_info and archival_check distinguish non-commercial archival repos", {
  info <- repo_archival_info(
    c("zenodo", "researchdata4tu", "psycharchives", "github", "figshare", "file_share", "osf", "osf"),
    c(
      "https://zenodo.org/records/12345",
      "https://data.4tu.nl/datasets/abcd",
      "https://psycharchives.org/handle/20.500.12034/1",
      "https://github.com/org/repo",
      "https://figshare.com/articles/dataset/1234",
      "https://drive.google.com/file/d/abc/view",
      "https://osf.io/abc12/",
      "https://osf.io/registrations/xyz99/"
    )
  )
  expect_equal(info$governance, c("non_commercial", "non_commercial", "non_commercial",
                                  "commercial", "commercial", "commercial",
                                  "non_commercial", "non_commercial"))
  expect_equal(info$archival, c(TRUE, TRUE, TRUE, FALSE, TRUE, FALSE, FALSE, TRUE))

  p_green <- test_paper(text = "Data archived at https://zenodo.org/records/1234567 and https://doi.org/10.4121/6ec9e536-afd3-468a-9ca3-8a5b5ad3c199.")
  expect_equal(module_run(p_green, "archival_check")$traffic_light, "green")

  p_red <- test_paper(text = "Code is on https://github.com/user/proj and data on https://drive.google.com/file/d/abc123/view.")
  r_red <- module_run(p_red, "archival_check")
  expect_equal(r_red$traffic_light, "red")
  expect_equal(r_red$summary_table$n_meets_standards[1], 0L)

  p_mix <- test_paper(text = "Development code is at https://github.com/user/proj and archived at https://zenodo.org/records/999999.")
  r_mix <- module_run(p_mix, "archival_check")
  expect_equal(r_mix$traffic_light, "yellow")
  expect_equal(r_mix$summary_table$n_meets_standards[1], 1L)

  p_fig <- test_paper(text = "Data at https://figshare.com/articles/dataset/demo/123456.")
  expect_equal(module_run(p_fig, "archival_check", require_non_commercial = TRUE)$traffic_light, "red")
  expect_equal(module_run(p_fig, "archival_check", require_non_commercial = FALSE)$traffic_light, "green")

  p_empty <- test_paper(text = "No links in this short note.")
  expect_equal(module_run(p_empty, "archival_check")$traffic_light, "na")
})
