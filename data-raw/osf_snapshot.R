# A snapshot of the public registrations on the OSF, so metacheck can look
# registrations up without asking the OSF each time, and as a lasting copy.
# Made with the OSF API (v2/registrations), 100 registrations a request and
# without a personal token, identified as metacheck. An earlier download, up
# to 25 May 2024 (registration_data.RData: a list with a data frame of 10
# registrations for each page), gives the registrations that the OSF no
# longer lists.
#
#   Rscript data-raw/osf_snapshot.R fetch   # every registration (1-2 days; resumes)
#   Rscript data-raw/osf_snapshot.R update  # those made since the last fetch or update
#   Rscript data-raw/osf_snapshot.R import <registration_data.RData>
#   Rscript data-raw/osf_snapshot.R templates     # the questions of each template version
#   Rscript data-raw/osf_snapshot.R contributors  # contributor lists too long for a page
#   Rscript data-raw/osf_snapshot.R build   # one table of all registrations, one of all questions
#
# The files go to getOption("metacheck.snapshot.dir") or the environment
# variable METACHECK_SNAPSHOT_DIR (default ~/metacheck_snapshots), under osf/:
# api/<new|old>/page_<n>.json.gz (the API's answers as they are),
# raw/part_<n>.json.gz (one registration per line, as the API gave it; items
# without a value are left out), templates/<id>.json, contributors/<id>.json.gz,
# parts_v2/<file>.rds (the rows made from each), questions.rds (the wording of
# each template version's questions, by the key of the answer in
# responses_json), and table/osf_<first>-<last>.parquet: the table, with each
# registration once (as the API gives it now, or else as it was in the earlier
# download), in files by the first character of the id, sorted by id; the
# snapshots' publish.R reads it a group of registrations at a time. All steps
# resume where they stopped.

args <- commandArgs(TRUE)
step <- if (length(args)) args[1] else "build"
dir <- Sys.getenv("METACHECK_SNAPSHOT_DIR", getOption("metacheck.snapshot.dir", "~/metacheck_snapshots"))
dir <- file.path(path.expand(trimws(dir)), "osf")
dir.create(file.path(dir, "raw"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(dir, "parts_v2"), showWarnings = FALSE)
log_line <- function(...) cat(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), ..., "\n")

# the day the last page of the earlier download was made
import_date <- "2024-05-25"

# The sample size as a number, when the whole answer is one count: digits
# only, or digits in groups of three with a comma, full stop or space between
# them (a count has no decimals, so such a mark separates thousands), with or
# without a full stop at the end. Up to 7 digits; anything else stays text.
# The rule is metacheck's, so the snapshot and prereg_check agree (#889).
sample_count <- function(text) asNamespace("metacheck")$.prereg_sample_count(text)

# Every registration, in the order they were made, in two passes: those made
# since the earlier download, then all before. The API can filter and sort on
# date_created only. Each request asks for those made from the last date of
# the page before, so registrations that are added or removed meanwhile do
# not shift the pages; the overlap is taken out in the build step.
#
# update: the pass of the newest registrations goes on from where it ended, so
# it adds those made since. It does not see later changes to registrations
# that are already here (withdrawn, edited, embargo ended): for those, fetch
# everything again into an empty api folder.
if (step %in% c("fetch", "update")) {
  passes <- list(new = c("2024-05-25", "2100-01-01"), old = c("2000-01-01", "2024-05-26"))
  # pages fetched before contributors and identifiers were asked for are
  # fetched again, up to the date in api/again_to.txt
  again <- file.path(dir, "api", "again_to.txt")
  if (file.exists(again)) passes$again <- c("2024-05-25", readLines(again, warn = FALSE)[1])
  if (step == "update") {
    if (!file.exists(file.path(dir, "api", "new", "next.txt"))) stop("nothing to update: run the fetch step first")
    passes <- passes["new"]
  }
  max_pages <- if (length(args) > 1) as.integer(args[2]) else Inf
  get_page <- function(url) {
    httr2::request(url) |>
      httr2::req_user_agent("metacheck (https://www.scienceverse.org/metacheck/)") |>
      httr2::req_retry(max_tries = 40, backoff = \(i) min(30 * i, 900), retry_on_failure = TRUE,
                       is_transient = \(resp) httr2::resp_status(resp) %in% c(429, 500, 502, 503, 504)) |>
      httr2::req_timeout(300) |>
      httr2::req_perform()
  }
  for (pass in names(passes)) {
    out <- file.path(dir, "api", pass)
    dir.create(out, recursive = TRUE, showWarnings = FALSE)
    if (step == "fetch" && file.exists(file.path(out, "done.txt"))) next
    n <- length(list.files(out, "^page_\\d+\\.json\\.gz$"))
    from <- passes[[pass]][1]
    repeat_page <- 1 # the page of the same start, when one date fills a page
    if (file.exists(file.path(out, "next.txt"))) {
      state <- readLines(file.path(out, "next.txt"), warn = FALSE)
      from <- state[1]
      repeat_page <- as.integer(state[2])
    }
    while (n < max_pages) {
      url <- paste0("https://api.osf.io/v2/registrations/?filter%5Bdate_created%5D%5Bgte%5D=", from,
                    "&filter%5Bdate_created%5D%5Blt%5D=", passes[[pass]][2],
                    "&sort=date_created&page%5Bsize%5D=100&embed=contributors&embed=identifiers&page=", repeat_page)
      # the OSF sometimes sends an answer that breaks off: it is asked again
      for (wait in c(60, 300, 900, 1800, NA)) {
        raw <- httr2::resp_body_raw(get_page(url))
        body <- tryCatch(jsonlite::fromJSON(rawToChar(raw), simplifyVector = FALSE), error = \(e) NULL)
        if (!is.null(body$data)) break
        if (is.na(wait)) stop("no registrations in the answer to ", url)
        log_line(pass, "page", n + 1, "- incomplete answer, asked again in", wait, "seconds")
        Sys.sleep(wait)
      }
      n <- n + 1
      path <- file.path(out, sprintf("page_%05d.json.gz", n))
      con <- gzfile(paste0(path, ".tmp"), "wb")
      writeBin(raw, con)
      close(con)
      last <- if (length(body$data)) body$data[[length(body$data)]]$attributes$date_created else from
      total <- body$links$meta$total %||% body$meta$total
      if (identical(last, from)) repeat_page <- repeat_page + 1 else repeat_page <- 1
      # the page is kept before where to go on: a stop in between fetches a
      # page twice, and never skips one
      file.rename(paste0(path, ".tmp"), path)
      writeLines(c(last, repeat_page), file.path(out, "next.txt"))
      log_line(pass, "page", n, "-", length(body$data), "registrations, to", last, "-", total, "from here on")
      if (is.null(body$links[["next"]])) {
        writeLines(format(Sys.time()), file.path(out, "done.txt"))
        break
      }
      from <- last
      Sys.sleep(1)
    }
  }
  log_line("done")
}

# The templates: every version that a downloaded registration uses, as the API
# gives it, with the wording of the questions
if (step == "templates") {
  out <- file.path(dir, "templates")
  dir.create(out, showWarnings = FALSE)
  files <- c(list.files(file.path(dir, "api"), "^page_\\d+\\.json\\.gz$", recursive = TRUE, full.names = TRUE),
             list.files(file.path(dir, "raw"), "^part_\\d+\\.json\\.gz$", full.names = TRUE))
  ids <- unique(unlist(lapply(files, \(f) {
    text <- readLines(f, warn = FALSE, encoding = "UTF-8")
    found <- unlist(regmatches(text, gregexpr("schemas/registrations/[0-9a-f]{24}", text, useBytes = TRUE)))
    unique(sub("^.*/", "", found))
  })))
  for (id in ids) {
    path <- file.path(out, paste0(id, ".json"))
    if (file.exists(path)) next
    resp <- httr2::request(paste0("https://api.osf.io/v2/schemas/registrations/", id, "/")) |>
      httr2::req_user_agent("metacheck (https://www.scienceverse.org/metacheck/)") |>
      httr2::req_retry(max_tries = 10, retry_on_failure = TRUE,
                       is_transient = \(resp) httr2::resp_status(resp) %in% c(429, 500, 502, 503, 504)) |>
      httr2::req_perform()
    raw <- httr2::resp_body_raw(resp)
    if (is.null(jsonlite::fromJSON(rawToChar(raw), simplifyVector = FALSE)$data$attributes$schema))
      stop("no questions in the answer for template ", id)
    writeBin(raw, path)
    Sys.sleep(1)
  }
  log_line(length(ids), "template versions in", out)
}

# A page holds the first contributors of each registration: the full list of
# those with more
if (step == "contributors") {
  out <- file.path(dir, "contributors")
  dir.create(out, showWarnings = FALSE)
  files <- list.files(file.path(dir, "api"), "^page_\\d+\\.json\\.gz$", recursive = TRUE, full.names = TRUE)
  n <- 0
  for (f in files) {
    text <- paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    for (r in jsonlite::fromJSON(text, simplifyVector = FALSE)$data) {
      url <- r$embeds$contributors$links[["next"]]
      path <- file.path(out, paste0(r$id, ".json.gz"))
      if (is.null(url) || file.exists(path)) next
      people <- list()
      url <- paste0("https://api.osf.io/v2/registrations/", r$id, "/contributors/?page%5Bsize%5D=100")
      while (!is.null(url)) {
        resp <- httr2::request(url) |>
          httr2::req_user_agent("metacheck (https://www.scienceverse.org/metacheck/)") |>
          httr2::req_retry(max_tries = 10, retry_on_failure = TRUE,
                           is_transient = \(resp) httr2::resp_status(resp) %in% c(429, 500, 502, 503, 504)) |>
          httr2::req_error(is_error = \(resp) !httr2::resp_status(resp) %in% c(200, 403, 404, 410)) |>
          httr2::req_perform()
        Sys.sleep(1)
        # made private or withdrawn since: the first contributors are kept
        if (httr2::resp_status(resp) != 200) break
        body <- httr2::resp_body_json(resp, simplifyVector = FALSE)
        people <- c(people, body$data)
        url <- body$links[["next"]]
      }
      if (!length(people)) next
      con <- gzfile(paste0(path, ".tmp"), "wb")
      writeLines(enc2utf8(as.character(jsonlite::toJSON(people, auto_unbox = TRUE, null = "null"))), con, useBytes = TRUE)
      close(con)
      file.rename(paste0(path, ".tmp"), path)
      n <- n + 1
    }
  }
  log_line(n, "longer lists of contributors fetched")
}

# Row i of a column that jsonlite simplified, as the API gave it: a data
# frame is an object, a matrix holds lists of equal length
row_value <- function(col, i) {
  if (is.data.frame(col)) {
    out <- lapply(col, row_value, i = i)
    out <- out[!vapply(out, is.null, logical(1))]
    return(if (length(out)) out else NULL)
  }
  if (length(dim(col)) == 2) return(as.list(col[i, ]))
  if (length(dim(col)) > 2) {
    v <- asplit(col, 1)[[i]]
    return(lapply(seq_len(dim(v)[1]), \(j) as.list(v[j, ])))
  }
  if (is.list(col)) {
    v <- col[[i]]
    if (is.data.frame(v)) return(if (nrow(v)) lapply(seq_len(nrow(v)), \(j) row_value(v, j)) else NULL)
    if (!length(v)) return(NULL)
    return(if (is.list(v)) v else as.list(v))
  }
  v <- col[[i]]
  if (is.na(v)) NULL else v
}

if (step == "import") {
  env <- new.env()
  log_line("loading", args[2])
  load(args[2], envir = env)
  pages <- env$registration_data
  rm(env)
  ids <- unlist(lapply(pages, \(p) p$id))
  at <- data.frame(page = rep(seq_along(pages), vapply(pages, nrow, integer(1))),
                   row = unlist(lapply(pages, \(p) seq_len(nrow(p)))), id = ids)
  # pages downloaded twice: the last download of a registration
  at <- at[!duplicated(at$id, fromLast = TRUE), ]
  log_line(length(ids), "records,", nrow(at), "registrations")
  for (part in split(at, (seq_len(nrow(at)) - 1) %/% 2000 + 1)) {
    n <- (match(part$id[1], at$id) - 1) %/% 2000 + 1
    path <- file.path(dir, "raw", sprintf("part_%03d.json.gz", n))
    if (file.exists(path)) next
    lines <- vapply(seq_len(nrow(part)), \(k) {
      rec <- row_value(pages[[part$page[k]]], part$row[k])
      as.character(jsonlite::toJSON(rec, auto_unbox = TRUE, null = "null", digits = NA))
    }, character(1))
    con <- gzfile(paste0(path, ".tmp"), "wb")
    writeLines(enc2utf8(lines), con, useBytes = TRUE)
    close(con)
    file.rename(paste0(path, ".tmp"), path)
    log_line("part", n, "-", nrow(part), "registrations")
  }
  log_line("done")
}

# One table: the columns of the registries' snapshots, and the fields
# osf_prereg_extract() reads each template's answers into
if (step == "build") {
  mc_path <- Sys.getenv("METACHECK_PATH", "")
  if (nzchar(mc_path)) suppressMessages(devtools::load_all(mc_path, quiet = TRUE))
  mc <- asNamespace("metacheck")
  schema_fields <- names(mc$prereg_schema)
  # the API's answers first, then the earlier download
  # (pages fetched again, with contributors, before the pages they replace)
  api <- list.files(file.path(dir, "api"), "^page_\\d+\\.json\\.gz$", recursive = TRUE, full.names = TRUE)
  api <- api[order(match(basename(dirname(api)), c("again", "new", "old")), api)]
  files <- c(api,
             sort(list.files(file.path(dir, "raw"), "^part_\\d+\\.json\\.gz$", full.names = TRUE)))
  from_api <- grepl("/api/(again|new|old)/page_", files)
  part_file <- file.path(dir, "parts_v2", paste0(ifelse(from_api, paste0(basename(dirname(files)), "_"), ""),
                                              sub("\\.json\\.gz$", ".rds", basename(files))))

  # a template whose labels can't be read would lose its answers silently
  known <- character(0)
  check_template <- function(info) {
    id <- info$relationships$registration_schema$data$id %||% "none"
    if (id %in% known) return(invisible())
    if (id != "none" && !id %in% names(mc$osf_special_handlers())) {
      # labels that were read are kept for the session; the OSF sometimes
      # does not answer, so it is asked again before the build stops
      for (wait in c(0, 10, 30, 60, 180)) {
        Sys.sleep(wait)
        if (length(mc$osf_schema_labels(info))) break
      }
      if (!length(mc$osf_schema_labels(info)))
        stop("the labels of template ", id, " (", info$attributes$registration_supplement, ") could not be read")
    }
    known <<- c(known, id)
  }
  one <- \(v) if (length(v)) paste(unlist(v), collapse = "\n") else NA_character_
  # the names of the licences
  path <- file.path(dir, "licenses.json")
  if (!file.exists(path)) {
    all <- httr2::request("https://api.osf.io/v2/licenses/?page%5Bsize%5D=100") |> httr2::req_retry(max_tries = 10) |>
      httr2::req_perform() |> httr2::resp_body_json(simplifyVector = FALSE)
    names <- lapply(all$data, \(l) l$attributes$name)
    names(names) <- vapply(all$data, \(l) l$id, character(1))
    # two the list leaves out
    for (id in c("5ad7979bc69830002d8190e2", "5ad7979bc69830002d8190e3")) {
      names[[id]] <- (httr2::request(paste0("https://api.osf.io/v2/licenses/", id, "/")) |> httr2::req_retry(max_tries = 10) |>
        httr2::req_perform() |> httr2::resp_body_json(simplifyVector = FALSE))$data$attributes$name
    }
    jsonlite::write_json(names, path, auto_unbox = TRUE)
  }
  license_names <- unlist(jsonlite::read_json(path))

  # the questions of each template version, with the key their answers have;
  # metacheck's own labels are given too, as they decide the column
  questions <- dplyr::bind_rows(lapply(list.files(file.path(dir, "templates"), "\\.json$", full.names = TRUE), \(f) {
    t <- jsonlite::read_json(f)$data
    schema <- t$attributes$schema
    rows <- list()
    text <- \(v) { v <- one(v); if (is.na(v) || !nzchar(trimws(v))) NA_character_ else v }
    if (length(schema$blocks)) {
      section <- label <- help <- example <- NA_character_
      for (i in seq_along(schema$blocks)) {
        bl <- schema$blocks[[i]]
        type <- bl$block_type
        if (type %in% c("page-heading", "section-heading", "subsection-heading")) section <- text(bl$display_text)
        if (type == "question-label") {
          label <- text(bl$display_text); help <- text(bl$help_text); example <- text(bl$example_text)
        }
        if (grepl("-input$", type)) {
          rows[[length(rows) + 1]] <- list(position = i - 1L, key = bl$registration_response_key %||% as.character(i - 1L),
            section = section, question = label, help = help, example = example, type = type, options = NA_character_,
            label = label)
        }
        if (type == "select-input-option" && length(rows)) {
          k <- length(rows)
          rows[[k]]$options <- paste(c(if (!is.na(rows[[k]]$options)) rows[[k]]$options, text(bl$display_text)), collapse = "\n")
        }
      }
    } else {
      labels <- mc$osf_pages_labels(schema$pages)
      add <- function(q, key, section, main = NULL) {
        rows[[length(rows) + 1]] <<- list(position = length(rows), key = key, section = section,
          question = text(q$title %||% q$nav %||% main), help = text(q$description), example = text(q$help %||% q$example),
          type = one(q$type), options = text(lapply(q$options, \(o) if (is.list(o)) o$text %||% unlist(o)[1] else o)),
          label = if (key %in% names(labels)) labels[[key]] else NA_character_)
        # questions made of several parts
        if (is.list(q$properties)) for (part in q$properties) if (length(part$id %||% part$qid))
          add(part, paste0(key, ".", part$id %||% part$qid), section, q$title %||% q$nav %||% main)
      }
      for (page in schema$pages) for (q in page$questions) if (length(q$qid)) add(q, q$qid, text(page$title))
    }
    out <- dplyr::bind_rows(lapply(rows, tibble::as_tibble))
    out$column <- vapply(out$label, \(l) if (is.na(l)) NA_character_ else mc$osf_label_to_field(l), character(1), USE.NAMES = FALSE)
    out$label <- NULL
    cbind(template_id = t$id, template_name = t$attributes$name, template_version = t$attributes$schema_version, out)
  }))
  saveRDS(questions, file.path(dir, "questions.rds"))
  log_line(nrow(questions), "questions of", length(unique(questions$template_id)), "template versions")


  squish <- \(v) unique(gsub("\\s+", " ", trimws(as.character(unlist(v)))))

  # the people named as authors of a registration, in their order
  authors <- function(info) {
    path <- file.path(dir, "contributors", paste0(info$id, ".json.gz"))
    people <- if (file.exists(path)) {
      jsonlite::fromJSON(paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n"), simplifyVector = FALSE)
    } else info$embeds$contributors$data
    people <- Filter(\(p) isTRUE(p$attributes$bibliographic), people)
    people <- people[order(vapply(people, \(p) as.numeric(p$attributes$index %||% NA), numeric(1)))]
    data.frame(
      name = vapply(people, \(p) as.character(p$attributes$unregistered_contributor %||%
                                                p$embeds$users$data$attributes$full_name %||% NA), character(1)),
      id = vapply(people, \(p) as.character(p$embeds$users$data$id %||% NA), character(1)))
  }

  record_row <- function(info) {
    ra <- info$attributes
    rel <- info$relationships
    who <- authors(info)
    registrant <- one(rel$registered_by$data$id)
    contact <- who$name[match(registrant, who$id)]
    doi <- unlist(lapply(info$embeds$identifiers$data, \(d) if (identical(d$attributes$category, "doi")) d$attributes$value))
    # the older form of the answers: those with text that the answers do not
    # have, such as an earlier wording, or where an attached file came from
    now <- c(squish(ra$registration_responses), "")
    older <- Filter(\(m) {
      m <- unlist(m)
      length(setdiff(squish(m[!grepl("(^|[.])nodeId$", names(m) %||% rep("", length(m)))]), now)) > 0
    }, as.list(ra$registered_meta))
    if (length(ra$registration_responses) && !isTRUE(ra$withdrawn)) check_template(info)
    row <- lapply(mc$osf_prereg_extract(info), one)
    row <- row[!is.na(row) & nzchar(trimws(row))]
    # answers without a field in metacheck's schema keep their question's name
    row$date_registered <- substr(row$date_registered %||% NA, 1, 10)
    row$url <- row$link
    row$link <- NULL
    # osf_prereg_extract() gives the answer as sample_size_text; sample_size,
    # a number as in the other registries, is made from it below (#889)
    if (is.null(row$description)) row$description <- one(ra$description)
    subjects <- unlist(lapply(ra$subjects, \(s) unlist(s)))
    row <- c(row, list(
      registry = "osf", source = "osf",
      status = if (isTRUE(ra$withdrawn)) "withdrawn" else if (isTRUE(ra$embargoed)) "embargoed" else "public",
      date_last_update = substr(ra$date_modified %||% NA, 1, 10),
      date_withdrawn = one(ra$date_withdrawn),
      withdrawal_justification = one(ra$withdrawal_justification),
      osf_description = one(ra$description),
      osf_category = one(ra$category),
      tags = one(ra$tags),
      subjects = one(subjects),
      article_doi = one(ra$article_doi),
      contact = if (is.na(contact)) NA_character_ else paste0(contact, ", https://osf.io/", registrant),
      contributors = if (nrow(who)) paste(who$name, collapse = "; ") else NA_character_,
      contributor_ids = if (nrow(who)) paste(ifelse(is.na(who$id), "", who$id), collapse = "; ") else NA_character_,
      doi = one(doi),
      license = unname(license_names[one(rel$license$data$id)]),
      license_year = one(ra$node_license$year),
      copyright_holders = one(ra$node_license$copyright_holders),
      custom_citation = one(ra$custom_citation),
      storage_region = one(rel$region$data$id),
      original_response_id = one(rel$original_response$data$id),
      latest_response_id = one(rel$latest_response$data$id),
      registered_by = registrant,
      registered_from = one(rel$registered_from$data$id),
      root_id = one(rel$root$data$id),
      parent_id = one(rel$parent$data$id),
      provider = one(rel$provider$data$id),
      template_id = one(rel$registration_schema$data$id),
      has_data = ra$has_data %||% NA,
      has_materials = ra$has_materials %||% NA,
      has_analytic_code = ra$has_analytic_code %||% NA,
      has_papers = ra$has_papers %||% NA,
      has_supplements = ra$has_supplements %||% NA,
      # every answer as given, under the template's own question keys
      responses_json = if (length(ra$registration_responses))
        as.character(jsonlite::toJSON(ra$registration_responses, auto_unbox = TRUE)) else NA_character_,
      registered_meta_json = if (length(older)) as.character(jsonlite::toJSON(older, auto_unbox = TRUE)) else NA_character_
    ))
    # items left empty
    lapply(row, \(v) if (is.character(v) && !is.na(v) && !nzchar(trimws(v))) NA_character_ else v)
  }

  for (k in seq_along(files)) {
    if (file.exists(part_file[k])) next
    lines <- readLines(files[k], warn = FALSE, encoding = "UTF-8")
    records <- if (from_api[k]) {
      jsonlite::fromJSON(paste(lines, collapse = "\n"), simplifyVector = FALSE)$data
    } else {
      lapply(lines, jsonlite::fromJSON, simplifyVector = FALSE)
    }
    if (!length(records)) next
    rows <- dplyr::bind_rows(lapply(records, \(r) tibble::as_tibble(record_row(r))))
    rows$snapshot_date <- if (from_api[k]) format(file.mtime(files[k]), "%Y-%m-%d") else import_date
    rows$listed_by_osf <- from_api[k]
    saveRDS(rows, part_file[k])
    log_line(basename(part_file[k]), "-", nrow(rows), "registrations,", length(known), "templates")
  }

  # The table, as Parquet files in osf/table/, each with the registrations
  # whose id starts with some characters, sorted by id. The whole table (8 GB
  # in memory) is never held at once: the parts are read once for the ids and
  # the columns, then once for each file.
  parts <- part_file[file.exists(part_file)]
  info <- lapply(parts, \(f) { r <- readRDS(f); list(id = r$id, type = vapply(r, \(v) class(v)[1], character(1))) })
  ids <- unlist(lapply(info, \(i) i$id))
  # each registration once: the first part that has it (see the order above)
  keep <- split(!duplicated(ids), rep(seq_along(parts), vapply(info, \(i) length(i$id), integer(1))))
  log_line(sum(duplicated(ids)), "duplicates taken out")
  ids <- ids[!duplicated(ids)]
  # the columns in the order they first appear, then the fields of metacheck's
  # schema no registration has; text where any part has text
  types <- unlist(lapply(info, \(i) i$type))
  columns <- unique(c(names(types), setdiff(schema_fields, names(types))))
  type <- vapply(columns, \(col) {
    t <- unique(types[names(types) == col])
    if (!length(t) || "character" %in% t) "character" else if (all(t == "logical")) "logical" else setdiff(t, "logical")[1]
  }, character(1))
  type["sample_size"] <- "integer"
  rm(info, types)
  # files of about 40,000 registrations, by the first character of the id
  counts <- table(substr(ids, 1, 1))
  counts <- counts[sort(names(counts), method = "radix")]
  group <- stats::setNames(cumsum(!duplicated(c(0, cumsum(counts)[-length(counts)]) %/% 40000)), names(counts))
  table_dir <- file.path(dir, "table")
  new_dir <- paste0(table_dir, "_new")
  unlink(new_dir, recursive = TRUE)
  dir.create(new_dir)
  for (g in unique(group)) {
    first <- names(group)[group == g]
    rows <- dplyr::bind_rows(lapply(seq_along(parts), \(k) {
      r <- readRDS(parts[k])
      r[keep[[k]] & substr(r$id, 1, 1) %in% first, , drop = FALSE]
    }))
    for (col in columns) {
      v <- if (col %in% names(rows)) rows[[col]] else rep(NA, nrow(rows))
      rows[[col]] <- switch(type[[col]], character = as.character(v), logical = as.logical(v),
                            integer = as.integer(v), numeric = as.numeric(v), v)
    }
    rows <- as.data.frame(rows)[, columns, drop = FALSE]
    rows$sample_size <- sample_count(rows$sample_size_text)
    rows <- rows[order(rows$id, method = "radix"), , drop = FALSE]
    path <- file.path(new_dir, sprintf("osf_%s-%s.parquet", first[1], first[length(first)]))
    arrow::write_parquet(rows, path, compression = "zstd", chunk_size = 10000)
    log_line(basename(path), "-", nrow(rows), "registrations")
  }
  unlink(table_dir, recursive = TRUE)
  file.rename(new_dir, table_dir)
  log_line(length(ids), "registrations,", length(columns), "columns written to", table_dir)
}
