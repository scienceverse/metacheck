test_that("json_expand never fetches URLs or reads local files (D27)", {
  secret <- tempfile(fileext = ".json")
  on.exit(unlink(secret), add = TRUE)
  writeLines('{"secret": "leaked_from_disk"}', secret)

  tbl <- data.frame(
    paper_id = 1:3,
    answer = c(
      secret,
      "https://example.com/should-not-be-fetched.json",
      '{"ok": 1}'
    ),
    stringsAsFactors = FALSE
  )
  out <- json_expand(tbl, "answer")
  expect_false("secret" %in% names(out))
  expect_equal(out$error[1:2], c("parsing error", "parsing error"))
  expect_true(is.na(out$error[3]))
  expect_equal(out$ok[3], 1)

  # Valid JSON with a UTF-8 BOM still parses via rawConnection without touching disk/network
  bom_tbl <- data.frame(paper_id = 1L, answer = paste0("\ufeff", '{"bom": 42}'), stringsAsFactors = FALSE)
  bom_out <- suppressWarnings(json_expand(bom_tbl, "answer"))
  expect_equal(bom_out$bom[1], 42)
})

test_that(".repro_output_blocks neutralizes knitr chunk and inline-R injection (D62)", {
  rr_plain <- data.frame(
    file_name = "plain.R", outcome = "succeeded",
    stdout = "mean = 1.5\n```", stderr = "", error = NA_character_,
    stringsAsFactors = FALSE
  )
  plain <- paste(.repro_output_blocks(rr_plain)$blocks, collapse = "\n")
  expect_true(grepl('<pre class="repro-output">mean = 1.5\n&#96;&#96;&#96;</pre>', plain, fixed = TRUE))

  # Adversarial output tries to break out of fences and execute chunk + inline R under knitr
  attack <- paste(
    c("````", "```{r}", 'cat("PWNED_CHUNK")', "```", '`r "PWNED_INLINE"`', "`````"),
    collapse = "\n"
  )
  rr_att <- data.frame(
    file_name = 'evil"`{r}.R', outcome = "errored",
    stdout = attack, stderr = "", error = NA_character_,
    stringsAsFactors = FALSE
  )
  att_md <- paste(.repro_output_blocks(rr_att)$blocks, collapse = "\n")
  expect_false(grepl("`", att_md, fixed = TRUE))

  # Actually knit the emitted markdown: neither chunk nor inline R may execute
  knitted <- knitr::knit(text = att_md, quiet = TRUE)
  expect_false(grepl("## PWNED_CHUNK", knitted, fixed = TRUE))
  expect_false(grepl("PWNED_INLINE", sub("&#96;r &quot;|&#96;r \"PWNED_INLINE\"", "", knitted), fixed = TRUE))
  expect_true(grepl("&#96;r \"PWNED_INLINE\"&#96;", knitted, fixed = TRUE))

  # .report_find_callout() extracts the <pre> transcript without double-escaping
  found <- metacheck:::.report_find_callout(att_md, "Output \u2014 evilr.R (errored)")
  expect_false(is.null(found))
  expect_true(grepl("<pre>", found$body, fixed = TRUE))
  expect_false(grepl("&lt;pre&gt;", found$body, fixed = TRUE))
})

test_that(".repro_sanitize_sandbox removes escaping symlinks and FIFOs while keeping safe files (D62)", {
  skip_on_os("windows")
  root <- tempfile("mc_sandbox_")
  outside <- tempfile("mc_outside_")
  dir.create(file.path(root, "sub"), recursive = TRUE)
  dir.create(outside, recursive = TRUE)
  on.exit(unlink(c(root, outside), recursive = TRUE), add = TRUE)

  writeLines("safe", file.path(root, "data.csv"))
  writeLines("secret", file.path(outside, "secret.txt"))

  # Safe relative symlink inside sandbox
  file.symlink("../data.csv", file.path(root, "sub", "in_link.csv"))
  # Escaping symlinks: absolute, relative, dangling outside, directory escape
  file.symlink(file.path(outside, "secret.txt"), file.path(root, "abs_escape.txt"))
  file.symlink(file.path("..", "..", basename(outside), "secret.txt"),
               file.path(root, "sub", "rel_escape.txt"))
  file.symlink("/nonexistent/outside/path", file.path(root, "dangling_escape"))
  file.symlink(outside, file.path(root, "dir_escape"))

  # FIFO (named pipe) if mkfifo is available
  fifo_path <- file.path(root, "pipe.fifo")
  made_fifo <- nzchar(Sys.which("mkfifo")) &&
    identical(tryCatch(system2("mkfifo", fifo_path), error = function(e) 1L), 0L)

  removed <- metacheck:::.repro_sanitize_sandbox(root)
  expect_true(file.exists(file.path(root, "data.csv")))
  in_target <- Sys.readlink(file.path(root, "sub", "in_link.csv"))
  expect_true(!is.na(in_target) && nzchar(in_target))
  expect_true(is.na(Sys.readlink(file.path(root, "abs_escape.txt"))))
  expect_true(is.na(Sys.readlink(file.path(root, "sub", "rel_escape.txt"))))
  expect_true(is.na(Sys.readlink(file.path(root, "dangling_escape"))))
  expect_true(is.na(Sys.readlink(file.path(root, "dir_escape"))))
  # Untouched host target outside sandbox
  expect_true(file.exists(file.path(outside, "secret.txt")))
  if (made_fifo) {
    expect_false(file.exists(fifo_path))
  }
  expect_true(length(removed) >= 4L)
})

test_that(".repro_sanitize_sandbox resists newline-in-filename and glob-name attacks (D62)", {
  skip_on_os("windows")
  root <- tempfile("mc_sb_adv_")
  outside <- tempfile("mc_out_adv_")
  dir.create(root, recursive = TRUE)
  dir.create(outside, recursive = TRUE)
  on.exit(unlink(c(root, outside), recursive = TRUE), add = TRUE)

  # 1. Glob-named escaping symlink "[a]" beside safe regular file "a":
  # unlink(expand = TRUE) would delete "a" and leave "[a]" behind!
  writeLines("keep_me", file.path(root, "a"))
  file.symlink(outside, file.path(root, "[a]"))

  # 2. Newline-in-filename FIFO targeting an outside host path:
  # splitting `find -print` on "\n" and passing to unlink() would delete host_victim!
  host_victim <- file.path(outside, "victim.txt")
  writeLines("precious", host_victim)
  nl_dir <- file.path(root, paste0("x\n", dirname(host_victim)))
  made_nl_fifo <- FALSE
  if (nzchar(Sys.which("mkfifo")) && dir.create(nl_dir, recursive = TRUE, showWarnings = FALSE)) {
    nl_fifo <- file.path(nl_dir, basename(host_victim))
    made_nl_fifo <- identical(
      tryCatch(processx::run("mkfifo", nl_fifo, error_on_status = FALSE)$status,
               error = function(e) 1L),
      0L
    )
  }

  metacheck:::.repro_sanitize_sandbox(root)
  expect_true(file.exists(file.path(root, "a")))
  expect_true(is.na(Sys.readlink(file.path(root, "[a]"))))
  expect_true(file.exists(host_victim))
  if (made_nl_fifo) {
    expect_false(file.exists(nl_fifo))
  }
})

test_that(".repro_docker_run_watched stops a timed-out container before sanitizing sandbox (D62)", {
  skip_if_not_installed("processx")
  events <- character(0)
  local_mocked_bindings(
    .repro_docker_stop = function(name) { events <<- c(events, paste0("stop:", name)); invisible(NULL) },
    .repro_sanitize_sandbox = function(root) { events <<- c(events, "sanitize"); invisible(character(0)) },
    .package = "metacheck"
  )
  local_mocked_bindings(
    run = function(...) list(status = NA_integer_, timeout = TRUE),
    .package = "processx"
  )
  sb <- withr::local_tempdir()
  metacheck:::.repro_docker_run_watched(c("run"), "repro_test_1", 1, tempfile(), tempfile(), sb, net = NULL)
  expect_equal(events, c("stop:repro_test_1", "sanitize"))
})

test_that(".r_capture_runner isolates capture helpers from script shadowing and rm() (U267)", {
  skip_if_not_installed("callr")
  d <- tempfile("mc_cap_iso_")
  dir.create(d, recursive = TRUE)
  on.exit(unlink(d, recursive = TRUE), add = TRUE)

  script <- file.path(d, "shadow.R")
  cap_file <- file.path(d, "cap.rds")
  writeLines(c(
    "rm(list = ls(all.names = TRUE))",
    "vapply <- function(...) stop('shadowed vapply!')",
    "lapply <- function(...) stop('shadowed lapply!')",
    "sapply <- function(...) stop('shadowed sapply!')",
    ".r_capture_value <- function(...) stop('hijacked!')",
    "x <- c(1, 2, 3, 4, 5)",
    "y <- c(2, 4, 6, 8, 11)",
    "t.test(x, y)",
    "d <- data.frame(g = c('a','a','b','b'), v = c(1, 3, 5, 7))",
    "aggregate(v ~ g, d, mean)",
    "tapply(d$v, d$g, sd)"
  ), script)

  callr::r(
    metacheck:::.r_capture_runner(),
    args = list(script = script, wd = d, capture_file = cap_file,
                helpers = metacheck:::.r_capture_helpers()),
    show = FALSE
  )
  expect_true(file.exists(cap_file))
  caps <- readRDS(cap_file)
  expect_equal(length(caps), 3L)
})

test_that(".osf_cache_key isolates auth tokens and custom endpoints without leaking raw tokens (D86)", {
  withr::local_options(metacheck.osf.api = "https://api.osf.io/v2")
  withr::local_envvar(OSF_PAT = "")
  orig_pat <- osf_pat()
  on.exit(osf_pat(orig_pat), add = TRUE)
  osf_pat("")

  k_anon <- metacheck:::.osf_cache_key("abcde", TRUE)
  expect_equal(k_anon, "abcde::recursive=TRUE")

  osf_pat("secret-token-alpha")
  k_tok1 <- metacheck:::.osf_cache_key("abcde", TRUE)
  expect_false(identical(k_tok1, k_anon))
  expect_false(grepl("secret-token-alpha", k_tok1, fixed = TRUE))

  osf_pat("secret-token-beta")
  k_tok2 <- metacheck:::.osf_cache_key("abcde", TRUE)
  expect_false(identical(k_tok1, k_tok2))
  expect_false(grepl("secret-token-beta", k_tok2, fixed = TRUE))

  osf_pat("")
  withr::local_options(metacheck.osf.api = "https://api.staging.osf.io/v2")
  k_ep <- metacheck:::.osf_cache_key("abcde", TRUE)
  expect_false(identical(k_ep, k_anon))
})

test_that("reproducibility_check defaults to sandbox = 'docker', never falls back to host, and warns on 'process' (D62)", {
  d <- withr::local_tempdir()
  writeLines("x <- 1 + 1", file.path(d, "a.R"))

  # Default sandbox is docker: fails cleanly when Docker is unavailable
  local_mocked_bindings(
    repro_docker_available = function(...) list(ok = FALSE, msg = "Docker unavailable in test")
  )
  expect_error(
    module_run(test_paper(), "reproducibility_check", local_path = d, execute = TRUE),
    'sandbox = "docker".*Docker unavailable in test.*sandbox = "process"'
  )

  # Explicit sandbox = "process" warns once per run about lack of isolation
  expect_warning(
    suppressMessages(module_run(test_paper(), "reproducibility_check",
                                local_path = d, execute = TRUE, sandbox = "process")),
    'sandbox = "process" does not isolate'
  )
})

test_that("repro_materialize_layout uses non-world-writable permissions (D135)", {
  skip_on_os("windows")
  src <- withr::local_tempdir()
  writeLines("a,b\n1,2", file.path(src, "d.csv"))
  plan <- data.frame(
    file_name = "d.csv",
    target_path = "data/d.csv",
    stringsAsFactors = FALSE
  )
  structure_df <- data.frame(
    file_name = "d.csv",
    file_location = file.path(src, "d.csv"),
    stringsAsFactors = FALSE
  )
  root <- withr::local_tempdir()
  repro_materialize_layout(plan, structure_df, root)

  fmode <- as.integer(file.info(file.path(root, "data/d.csv"))$mode)
  dmode <- as.integer(file.info(file.path(root, "data"))$mode)
  # Neither files nor directories may have world-write bit (0002) set
  expect_equal(bitwAnd(fmode, strtoi("0002", 8L)), 0L)
  expect_equal(bitwAnd(dmode, strtoi("0002", 8L)), 0L)
})

test_that("Docker run phase mounts /rlib and /pylib writable (#575, item 8)", {
  # a package can keep data in its own folder while a script runs:
  # zipcodeR::download_zip_data() stopped with "Read-only file system"
  # (10.1002/pan3.10527); the library is the paper's own, removed after the check
  r_body <- paste(deparse(body(repro_run_scripts_docker)), collapse = "\n")
  py_body <- paste(deparse(body(repro_run_scripts_py_docker)), collapse = "\n")
  expect_match(r_body, '\\.repro_docker_lib_mount\\(lib_dir_norm,\\s*"/rlib"')
  expect_match(py_body, '\\.repro_docker_lib_mount\\(lib_dir_norm,\\s*"/pylib"')
  expect_no_match(r_body, '\\.repro_docker_lib_mount\\([^)]*read_only\\s*=\\s*TRUE')
  expect_no_match(py_body, '\\.repro_docker_lib_mount\\([^)]*read_only\\s*=\\s*TRUE')
})

test_that("scroll_table defeats R-chunk and inline-R injection in headers, list-columns, and CR/LF cells (D75)", {
  skip_if_not_installed("knitr")
  pwned_flag <- tempfile("mc_scroll_pwn_")
  on.exit(unlink(pwned_flag), add = TRUE)
  payload <- paste0(
    "x\n```\n\n```{r}\nwriteLines('pwned', '", pwned_flag, "')\n```\n\n",
    "`r writeLines('pwned', '", pwned_flag, "')`\n\n```{=html}\n"
  )
  df <- data.frame(a = c(paste0("a\r```\n```{r}\nwriteLines('pwned', '", pwned_flag, "')\n```"), "ok"),
                   stringsAsFactors = FALSE)
  names(df) <- payload
  df$lst <- I(list(c("line1\n```\n```{r}\n1+1\n```", "line2"), c("b\rc")))

  for (esc in c(FALSE, TRUE)) {
    md <- scroll_table(df, escape = esc)
    # Zero executable R chunks or raw backticks inside the emitted HTML line
    expect_false(grepl("```{r", md, fixed = TRUE))
    html_line <- sub("(?s)^\\n```\\{=html\\}\\n(.*)\\n```\\n$", "\\1", md, perl = TRUE)
    expect_false(grepl("[\r\n]", html_line, perl = TRUE))
    expect_false(grepl("`", html_line, fixed = TRUE))

    # Even if knitted by knitr, zero R code may execute
    knitted <- knitr::knit(text = md, quiet = TRUE)
    expect_false(file.exists(pwned_flag))
    expect_true(grepl("<table class=\"dataTable display\"", knitted, fixed = TRUE))
  }
})
