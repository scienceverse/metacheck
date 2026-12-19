# Default number of items per LLM classification call. Sized for reliable
# structured-array responses on small models (e.g. Groq's gpt-oss-20b): input
# tokens are not the binding constraint here -- the limit is how many array items
# the model returns complete and correctly indexed. ~50 keeps responses reliable
# while cutting call count ~50x versus one-call-per-item. Used by every batched
# classifier in data_check so batch size is tuned in one place.
.data_check_llm_batch <- 50L

# Default sampler seed for the study-group pass. Fixed (not random) so repeated
# runs of the same paper ask the provider for the same sampling path; callers can
# override via params$seed. Best-effort -- see .data_group_llm_impl().
.data_group_seed <- 8675309L

# Write a per-paper file manifest (JSON) recording every repository file and
# whether it was downloaded -- the provenance needed to audit a corpus or rebuild
# a data archive without re-querying every repo. `files` is data_check's finalised
# `all_files`; `want` is the logical vector of files this run tried to download;
# `gated` is the download gate table (repos refused by the size caps);
# `oversize` / `failed` are download_repo_files()'s "oversize_skipped" and
# "failed" attributes; `zip_peek` the per-row zip-peek skip reasons; `model` the
# LLM model string the run used.
#
# Every file not downloaded is classified as **intentional** (a policy decision:
# download mode, skip_types, zip peek, the size caps -- re-running changes
# nothing unless the settings change) or **unintentional** (the run wanted the
# file and could not fetch it: transient download failure, missing URL -- a
# re-run with the same settings retries exactly these, since cached files are
# reused). The top-level `not_downloaded` block separates the two and sets
# `rerun_recommended`, so a corpus audit can find incomplete papers mechanically.
#
# The `provenance` block records what is needed to reproduce the archive: the
# metacheck version, R version and platform, the production timestamp, and the
# LLM model (when LLM assistance was on). Field names map onto DDI-Codebook 2.5
# elements and the mapping ships inside the manifest (provenance$ddi_mapping) so
# the JSON is self-describing.
#
# Sizes are completed here: a downloaded file's real size comes from disk, and a
# wanted file the listing left unsized (OSF returns NA for some files, often the
# large ones) is resolved with a cheap HEAD probe -- so the manifest carries a
# real size for choosing the archive's size ceiling. Only NA-sized wanted files
# are probed, and only when a manifest is requested, so normal runs pay nothing.
.data_check_write_manifest <- function(manifest, files, want, gated,
                                       paper_id, download,
                                       max_file_size, max_download_size,
                                       skip_types = NULL,
                                       oversize = NULL, failed = NULL,
                                       zip_peek = NULL, model = NULL) {
  n <- nrow(files)
  # `files` can grow after zip expansion; normalize `want` so all logical
  # operations below are length-stable and NA-free.
  if (length(want) == 0) {
    want <- rep(FALSE, n)
  } else if (length(want) != n) {
    want <- rep_len(want, n)
  }
  want <- as.logical(want)
  want[is.na(want)] <- FALSE

  loc <- files$file_location %||% rep(NA_character_, n)
  downloaded <- !is.na(loc) & nzchar(loc) & file.exists(loc %||% "")
  gated_urls <- if (!is.null(gated) && nrow(gated) > 0) gated$repo_url else character(0)

  # Complete the sizes. A downloaded file's real size is on disk. For a wanted
  # file the listing left unsized (OSF returns NA for some files -- exactly the
  # large ones), resolve it with a cheap HEAD probe so the manifest carries a
  # real size for ceiling planning. This runs only when a manifest is requested
  # (opt-in) and only for the NA-sized wanted files, so normal runs pay nothing.
  file_size <- as.numeric(files$file_size)
  on_disk_size <- ifelse(downloaded, suppressWarnings(file.size(loc)), NA_real_)
  file_size <- ifelse(!is.na(on_disk_size), on_disk_size, file_size)

  url <- files$file_url %||% rep(NA_character_, n)
  probe <- which(is.na(file_size) & want &
                   !is.na(url) & nzchar(url) & !downloaded)
  if (length(probe) > 0) {
    pb_probe <- pb(length(probe),
                   "Sizing files (HEAD) [:bar] :current/:total")
    on.exit(pb_probe$terminate(), add = TRUE)
    for (i in probe) {
      file_size[i] <- .remote_size(url[i])
      pb_probe$tick()
    }
  }

  # Why was a file not downloaded? Ordered from most to least specific, and
  # classified: intentional = a policy decision (re-running changes nothing
  # unless settings change); unintentional = wanted but not fetched (a re-run
  # with the same settings retries exactly these).
  dtype <- files$data_type %||% rep(NA_character_, n)
  if (is.null(zip_peek) || length(zip_peek) != n)
    zip_peek <- c(zip_peek, rep(NA_character_, n))[seq_len(n)]
  over_key <- if (!is.null(oversize) && nrow(oversize) > 0)
    paste(oversize$repo_url, oversize$file_name) else character(0)
  fail_err <- if (!is.null(failed) && nrow(failed) > 0)
    stats::setNames(sub("\n.*", "", failed$error),
                    paste(failed$repo_url, failed$file_name)) else character(0)
  archive_url <- files$archive_url %||% rep(NA_character_, n)
  in_archive <- !is.na(archive_url) & nzchar(archive_url)
  restricted <- (files$file_restricted %||% rep(FALSE, n)) %in% TRUE
  similar <- files$similar_to %||% rep(NA_character_, n)

  reason      <- rep(NA_character_, n)
  intentional <- rep(NA, n)
  for (i in which(!downloaded)) {
    key <- paste(files$repo_url[i], files$file_name[i])
    url <- files$file_url[i] %||% NA_character_
    if (identical(download, "none")) {
      reason[i] <- "download = \"none\""; intentional[i] <- TRUE
    } else if (!is.null(skip_types) && dtype[i] %in% skip_types) {
      reason[i] <- sprintf("excluded type '%s' (linked, not mirrored)", dtype[i])
      intentional[i] <- TRUE
    } else if (!is.na(zip_peek[i]) && nzchar(zip_peek[i])) {
      reason[i] <- zip_peek[i]; intentional[i] <- TRUE
    } else if (!isTRUE(want[i]) && !is.na(similar[i])) {
      # many files of one kind, of which a sample was read (#864)
      reason[i] <- "like the files sampled from its group, which had the same columns (#864)"
      intentional[i] <- TRUE
    } else if (!isTRUE(want[i])) {
      reason[i] <- "not a data/codebook/README file (use download = \"all\")"
      intentional[i] <- TRUE
    } else if (restricted[i]) {
      reason[i] <- "access restricted by the depositor"; intentional[i] <- TRUE
    } else if (key %in% over_key) {
      reason[i] <- sprintf("exceeds max_file_size (%s MB): skipped by the per-file cap",
                           .cap_num(max_file_size))
      intentional[i] <- TRUE
    } else if (key %in% names(fail_err)) {
      reason[i] <- paste0("download failed: ", fail_err[[key]])
      intentional[i] <- FALSE
    } else if ((is.na(url) || !nzchar(url)) && !in_archive[i]) {
      # A file inside an archive never has a URL of its own, so this says
      # nothing about it: it is fetched through its archive.
      reason[i] <- "no download URL in the listing"; intentional[i] <- FALSE
    } else if (files$repo_url[i] %in% gated_urls) {
      reason[i] <- "repository refused by the size caps"; intentional[i] <- TRUE
    } else {
      reason[i] <- "download failed"; intentional[i] <- FALSE
    }
  }
  status <- ifelse(downloaded, "downloaded",
                   ifelse(intentional %in% TRUE, "skipped", "failed"))

  generated <- format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")

  # Reproducibility metadata. Identical for every paper in this batch (it
  # describes the RUN, not any one paper), so computed once. Field names map
  # onto DDI-Codebook 2.5 elements; ddi_mapping documents the correspondence
  # inside the manifest itself.
  provenance <- list(
    software  = list(name = "metacheck", version = tryCatch(
      as.character(utils::packageVersion("metacheck")),
      error = function(e) NA_character_)),
    r_version = R.version.string,
    platform  = R.version$platform,
    prod_date = generated,
    llm       = if (isTRUE(.data_llm_classify()))
      list(used = TRUE, model = model %||% llm_model())
    else list(used = FALSE),
    ddi_mapping = list(
      "provenance.software"  = "docDscr/citation/prodStmt/software (@version)",
      "provenance.prod_date" = "docDscr/citation/prodStmt/prodDate",
      "files[].file_name"    = "fileDscr/fileTxt/fileName",
      "files[].file_url"     = "fileDscr/@URI",
      "files[].data_type"    = "fileDscr/fileTxt/fileCont",
      "files[].status"       = "fileDscr/fileTxt/ProcStat",
      "files[].skip_reason"  = "fileDscr/notes"
    )
  )

  # ── Split by paper and write one manifest per paper ─────────────────────────
  # data_check() is called ONCE per module_run() -- for a paperlist (e.g. one
  # batch of a corpus run) that means `files` holds every paper's rows
  # together, not one paper's. Group by `files$paper_id` when repo_check
  # attached one (the normal case); fall back to the `paper_id` ARGUMENT,
  # used verbatim as the set of ids to write, when `files` has no such column
  # -- covers both a single-paper caller with no paper_id column, and the
  # zero-files case (files has 0 rows, so its own paper_id column, even if
  # present, carries no information; the caller passes the batch's full id
  # list instead so every paper -- not just the first -- still gets a
  # (empty) manifest. See the empty-files call site in data_check()).
  pids <- if ("paper_id" %in% names(files) && n > 0) {
    files$paper_id
  } else {
    rep(if (length(paper_id)) paper_id[[1]] else NA_character_, n)
  }
  all_pids <- if (n > 0) {
    unique(pids)
  } else {
    u <- unique(paper_id)
    if (length(u) == 0) NA_character_ else u
  }

  paths <- character(0)
  for (pid_i in all_pids) {
    idx <- if (n > 0) which(pids %in% pid_i) else integer(0)

    # Resolve this paper's output path: a directory -> "<paper_id>.manifest.json"
    # inside it; a ".json" path is used verbatim (a single-paper caller, e.g. a
    # direct call with manifest = "x.manifest.json", where every row goes into
    # that one file regardless of paper_id).
    path <- manifest
    if (!grepl("\\.json$", path, ignore.case = TRUE)) {
      dir.create(path, recursive = TRUE, showWarnings = FALSE)
      pid_label <- if (!is.na(pid_i) && nzchar(pid_i %||% "")) pid_i else "manifest"
      path <- file.path(path, paste0(pid_label, ".manifest.json"))
    } else {
      dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    }

    entries <- lapply(idx, function(i) {
      Filter(Negate(is.null), list(
        file_name    = files$file_name[i],
        file_path    = files$file_path[i] %||% files$file_name[i],
        repo_url     = files$repo_url[i],
        file_url     = files$file_url[i] %||% NA_character_,
        # Storage provider (osfstorage / dropbox / github / ...), from repo_check.
        # Recorded so a re-run reconstructing rows from the manifest keeps the
        # Waterbutler-zip eligibility that download_repo_files() keys on. NULL for
        # non-OSF hosts (they have their own zip/file-by-file paths).
        provider     = if (!is.null(files$provider) && !is.na(files$provider[i]))
                         files$provider[i] else NULL,
        file_size    = if (!is.na(file_size[i])) file_size[i] else NULL,
        data_type    = files$data_type[i] %||% NA_character_,
        data_format  = files$data_format[i] %||% NA_character_,
        downloaded   = downloaded[i],
        status       = status[i],
        skip_reason  = if (downloaded[i]) NULL else reason[i],
        skip_intentional = if (downloaded[i]) NULL else intentional[i]
      ))
    })

    unint  <- idx[!downloaded[idx] & intentional[idx] %in% FALSE]
    intent <- idx[!downloaded[idx] & intentional[idx] %in% TRUE]

    doc <- list(
      paper_id  = if (!is.na(pid_i)) pid_i else NA_character_,
      generated = generated,
      download  = download,
      skip_types = if (length(skip_types)) as.list(skip_types) else NULL,
      caps      = list(max_file_size_mb = max_file_size,
                       max_download_size_mb = max_download_size),
      provenance   = provenance,
      n_files      = length(idx),
      n_downloaded = sum(downloaded[idx]),
      not_downloaded = list(
        intentional_n   = length(intent),
        unintentional_n = length(unint),
        # The unintentional list is the re-run signal: these are the files a
        # re-run with the same settings will retry (cache reuse skips the rest).
        unintentional_files = lapply(unint, function(i) list(
          file_name = files$file_name[i],
          repo_url  = files$repo_url[i],
          reason    = reason[i])),
        rerun_recommended = length(unint) > 0
      ),
      files        = entries
    )
    doc <- Filter(Negate(is.null), doc)

    # Merge (not overwrite): the manifest is a shared metacheck file. data_check
    # owns every key it builds here; code_check owns a separate `code` section
    # (packages). Each writer passes only its own keys, so a re-run of one module
    # never drops the other's section (see manifest_merge()).
    manifest_merge(path, doc)
    paths <- c(paths, path)
  }

  invisible(paths)
}

#' Merge fields into a metacheck manifest, preserving other sections
#'
#' The per-paper `*.manifest.json` is written by more than one module:
#' `data_check` records the files/provenance, and `code_check` records the
#' packages the code loads (a `code` section). Because each module rebuilds only
#' its own part of the document, a plain overwrite would let whichever module ran
#' last erase the other's section. This helper reads any existing manifest,
#' overlays `patch` at the top level (each key in `patch` replaces that key
#' wholesale; keys not in `patch` are kept untouched), and writes it back.
#'
#' The rule that makes this safe against run order: each writer's `patch` must
#' contain only the keys it owns. `data_check` patches everything except `code`;
#' `code_check` patches only `code`. Overlapping keys would still clobber.
#'
#' @param path the manifest file path (`*.manifest.json`)
#' @param patch a named list of top-level keys to set
#'
#' @returns (invisibly) the manifest path
#' @author Daniel Lakens and Levi Baruch
#' @export
#' @examples
#' path <- tempfile(fileext = ".manifest.json")
#' writeLines("{}", path)
#' manifest_merge(path, list(paper_id = "stroop_effect"))
#' readLines(path)
manifest_merge <- function(path, patch) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  existing <- list()
  if (file.exists(path)) {
    existing <- tryCatch(
      jsonlite::fromJSON(path, simplifyVector = FALSE),
      error = function(e) list())
    if (!is.list(existing)) existing <- list()
  }
  # Overlay each patched key; a NULL value removes that key.
  for (nm in names(patch)) existing[[nm]] <- patch[[nm]]
  # digits = NA: the default 4 significant digits wrote 0.000012345 as 0; null
  # = "null": a null read back as NULL was rewritten as {} on every merge (U62)
  json <- jsonlite::toJSON(existing, auto_unbox = TRUE, pretty = TRUE,
                           na = "null", null = "null", digits = NA)
  writeLines(json, path, useBytes = TRUE)
  invisible(path)
}

# Classify a vector of items with an LLM in index-mapped batches. Each batch
# sends a numbered listing of `item_texts` and expects an object-wrapped array
# of {index, value} objects back; results are mapped to positions by index, so a
# dropped or reordered entry never misaligns the others. Returns a character
# vector the same length as `item_texts` (NA where the LLM gave no valid value).
#
# `system_prompt` should instruct the model to return one {index, value} per
# input line; `value_desc` documents the `value` field; `valid` optionally
# restricts accepted values (others become NA). Runs only when llm_use(TRUE).
# BLOCKED (#893): the three LLM classifications of repo_check and data_check
# do not add enough to run them currently, so they are switched off here,
# whatever llm_use() or a module's `llm` argument says:
#   1. study groups ("Assigning study groups", .data_group_llm_impl(); in
#      repo_check and in data_check): the rules already give every file a
#      study, and the model was asked only about the files they could not
#      place, from their names alone;
#   2. file types ("Classifying file types", data_check): from a file's name
#      and extension, the model could only answer documentation, materials,
#      output or unknown, never data or code;
#   3. column concepts and measurement levels ("Classifying column concepts",
#      data_check): they fill a column of the variables table.
# They only add labels to the report (no traffic light, count or download
# depends on them), their answers were never compared with the rules', and
# they cost hundreds of model calls for a repository with many files (268 for
# one paper of the Glasgow SPN corpus, which ran out of time). The code of
# each step is kept: to run them again, return llm_use() here.
.data_llm_classify <- function() {
  FALSE
}

.llm_classify_batched <- function(item_texts, system_prompt, value_desc,
                                  valid = NULL, batch_size = .data_check_llm_batch,
                                  model = llm_model(), params = list(),
                                  phase = NULL) {
  n <- length(item_texts)
  out <- rep(NA_character_, n)
  if (n == 0) return(out)

  # Object-wrapped array: some providers (Groq's gpt-oss-20b) 400 on a bare
  # top-level array; nesting under a field is accepted and llm() unwraps it.
  type_spec <- ellmer::type_object(
    results = ellmer::type_array(
      ellmer::type_object(
        index = ellmer::type_integer("The item's number in the list"),
        value = ellmer::type_string(value_desc)
      )
    )
  )

  batches <- split(seq_len(n), ceiling(seq_len(n) / batch_size))
  model_used <- NA_character_
  unanswered <- integer(0)   # items no request (or retry) gave a usable value

  # The answer's length limit: the caller's own, else the session's, else
  # llm()'s default. A cut-off answer is asked again with four times it (#673):
  # a reasoning model (gpt-oss) can spend the whole limit reasoning before it
  # answers, while the answer for 50 items needs about a fifth of 4,096.
  limit <- params$max_tokens %||% llm_max_tokens() %||% 4096
  raised <- utils::modifyList(params, list(max_tokens = limit * 4))

  # Ask about one batch of items; returns the items left without a usable
  # value, and whether the answer was cut off at the length limit. llm()'s own
  # note on a failed answer is not shown: the item is asked again, and what is
  # still unanswered at the end is counted (attribute "llm_unanswered") and
  # reported once below.
  ask <- function(rows, prm) {
    listing <- paste(seq_along(rows), item_texts[rows], sep = ". ",
                     collapse = "\n")
    resp <- tryCatch(
      withCallingHandlers(
        llm(text = data.frame(text = listing), text_col = "text",
            system_prompt = system_prompt, type = type_spec, model = model,
            params = prm, phase = phase),
        warning = function(w) {
          if (startsWith(conditionMessage(w), "Note (not fatal)"))
            invokeRestart("muffleWarning")
        }),
      error = function(e) NULL
    )
    cut <- is.data.frame(resp) && ".error_msg" %in% names(resp) &&
      any(grepl("max_tokens", resp$.error_msg, fixed = TRUE))
    resp <- .strip_llm_wrapper(resp, "results")
    if (is.null(resp) || nrow(resp) == 0 ||
        !all(c("index", "value") %in% names(resp)))
      return(list(left = rows, cut = cut))
    if (is.na(model_used)) model_used <<- attr(resp, "llm")$model %||% NA_character_
    idx <- suppressWarnings(as.integer(resp$index))
    val <- tolower(trimws(as.character(resp$value)))
    good <- !is.na(idx) & idx >= 1 & idx <= length(rows) & nzchar(val)
    if (!is.null(valid)) good <- good & val %in% valid
    if (any(good)) out[rows[idx[good]]] <<- val[good]
    list(left = rows[setdiff(seq_along(rows), idx[good])], cut = cut)
  }

  for (rows in batches) {
    a <- ask(rows, params)
    # cut off at the length limit: once more with the higher limit, unless the
    # caller set the limit itself
    if (a$cut && length(a$left) && is.null(params$max_tokens))
      a <- ask(a$left, raised)
    left <- a$left
    # ONE retry at half the batch size, as .llm_assign_groups() does: a
    # shorter list is less to reason about and a shorter answer
    if (length(left) > 1L) {
      halves <- split(left, ceiling(seq_along(left) / ceiling(length(left) / 2)))
      left <- unlist(lapply(halves, function(h) ask(h, params)$left), use.names = FALSE)
    }
    unanswered <- c(unanswered, left)
  }
  if (length(unanswered))
    warning(sprintf("%s: %d of %d item%s got no usable answer from the model, also when asked again in smaller batches, and %s left to the rules.",
                    phase %||% "LLM classification", length(unanswered), n, plural(n),
                    if (length(unanswered) == 1) "was" else "were"),
            call. = FALSE)
  attr(out, "llm_model") <- model_used
  attr(out, "llm_unanswered") <- sort(unique(as.integer(unanswered)))
  out
}

#' Assign a study group to each file with an LLM
#'
#' Classifies every file in a repository into a study group from its path
#' (folder + name) context, so a multi-study repository can be split into
#' `study-<group>/` directories (used by `psychds_check`). Group codes follow
#' datacheck's scheme: `ex1`, `ex2a`, `pilot1`, ... . Every file resolves to
#' exactly one study -- there is no `"shared"` group. The only files that stay
#' collection-level (never grouped, `group` left `NA`) are the root README and
#' the root `ro-crate-metadata.json` (see `.data_doc_role()`), which callers
#' must exclude BEFORE calling this function (see `data_check.R`). Only
#' meaningful with an LLM for the residual cases the deterministic passes leave
#' unresolved; callers get a fully deterministic grouping when `llm_use(FALSE)`.
#'
#' Only files that will actually be analysed or placed (data, documentation,
#' code, materials) are sent to the model; every one of them must end up with a
#' real study code -- a materials or documentation file reused across multiple
#' studies is still assigned to exactly ONE owning study (whichever the
#' deterministic passes or the model placed it in first); every other study
#' that reuses it gets a reference recorded separately (see `referenced_by` in
#' `data_check.R`), not a second group membership. Paths that name their study
#' outright ("Experiment 1/", "study2a_data.csv") are grouped by a
#' deterministic regex first and skip the model entirely; LLM-returned codes
#' are normalized and validated against the scheme, so a malformed code can
#' never become a study directory name. The sent files are batched (see
#' `.data_check_llm_batch`) so large repositories do not exceed the model's
#' request/output limits.
#'
#' @param files a data.frame of files (needs `file_path` or `file_name`; an
#'   optional `data_type` column limits which files are sent to the model --
#'   see Details)
#' @param model the LLM model name
#' @param params a named list passed to `llm()`
#' @param batch_size number of files per LLM call
#'
#' @returns a data.frame with `group`, `referenced_by` and `by_repo` columns
#'   (one row per input file, same order; `by_repo` is `TRUE` when the group
#'   rests on the repository split alone) and
#'   `"model"`/`"roster"`/`"roster_check"`/`"unresolved"` attributes, or
#'   `NULL` only when `files` is empty/NULL.
#'   Every placeable file resolves to a real study group -- there is no
#'   `"shared"` value and no partial-failure NULL return.
#' @export
#' @keywords internal
#' @examples
#' \dontrun{
#' # needs an LLM (see llm_use())
#' files <- local_files(demofile("repo"), recursive = TRUE)
#' data_group_llm(files)
#' }
data_group_llm <- function(files, model = llm_model(), params = list(),
                           batch_size = .data_check_llm_batch, paper = NULL) {
  return(.data_group_llm_impl(files, model, params, batch_size, paper))
}

#' Study roster named in a paper's text
#'
#' Reads the manuscript for the studies it names -- "Experiment 1", "Study 2a",
#' "Pilot 2" -- and returns them as normalised group codes (`ex1`, `ex2a`,
#' `pilot2`). This is the AUTHORITATIVE list of a paper's studies: the authors
#' say how many there are and what they are called, so it both names the groups
#' and gives a count to validate any file grouping against (see
#' `.data_group_check_roster`). Deterministic and free -- a regex over text we
#' already extracted -- so it runs BEFORE any LLM.
#'
#' Only mentions of the form `<word><optional space/punct><number><optional
#' single letter>` count; a bare "the experiment" names no specific study and is
#' ignored. After a plural a list or a range is read ("Studies 1, 2 and 3",
#' "Experiments 1-3"). Sorted by number then letter, so the order is stable.
#'
#' A number is left out when it is not a study of this paper: a percentage, a
#' decimal or a section number ("the study 25%", "experiment2.4.1."), a study
#' of a cited paper ("Experiment 2 of Kosch et al. (2022)"), and a number that
#' does not continue the paper's numbers from 1 on ("a previous study 37",
#' where 37 is a reference number). Beyond a gap a number still counts when the
#' paper names it with a capital at least twice ("Study 3").
#'
#' @param paper a paper object
#' @param words the words that name a study; by default study, experiment and
#'   pilot. Give one word to learn which numbers the paper uses for that word
#'   only (used to read short labels such as `E1A` in file names).
#'
#' @returns a character vector of group codes, or `character(0)` when the text
#'   names no numbered study.
#' @export
#' @keywords internal
#' @examples
#' paper <- demopaper()
#' paper$text$text[1] <- "We report Study 1, Study 2a and a pilot (Pilot 1)."
#' data_study_roster(paper)
#' data_study_roster(paper, words = "pilot")
data_study_roster <- function(paper, words = c("study", "experiment", "pilot")) {
  if (!.is_paper(paper)) return(character(0))
  .session_memo("study_roster", paper, function() {
    # the sentences that hold a candidate; .data_study_mentions() then reads
    # each mention with the text around it
    hits <- tryCatch(
      text_search(paper, "\\b(?:stud(?:y|ies)|experiments?|pilots?)[ ._-]?[0-9]",
                  return = "sentence", ignore.case = TRUE, perl = TRUE),
      error = function(e) NULL)
    if (is.null(hits) || !nrow(hits)) return(character(0))
    .data_study_roster_text(as.character(hits$text), words)
  }, extra = as.character(words))
}

# The roster of the given words from a vector of text. A study number counts
# when it continues the numbers from 1 on: a paper's own studies are
# numbered 1, 2, 3, while "a previous study 37" (a reference number) or
# "Study 4" of a cited paper stand alone. The numbers of studies and
# experiments are one series (both are "ex"), whatever word is asked for;
# pilots are their own series.
.data_study_roster_text <- function(text, words = c("study", "experiment", "pilot")) {
  m <- .data_study_mentions(text)
  if (!nrow(m)) return(character(0))
  pilot <- m$word == "pilot"
  keep <- rep(FALSE, nrow(m))
  for (series in list(pilot, !pilot)) {
    have <- unique(m$num[series])
    last <- 0L
    while ((last + 1L) %in% have) last <- last + 1L
    # beyond a gap, a number below 10 that the paper writes with a capital at
    # least twice ("Study 3 ... Study 3") still counts when the paper has a
    # Study 1: the study between may be named in a way that is not read
    often <- table(m$num[series & m$capital & m$num < 10L])
    often <- as.integer(names(often)[often >= 2L])
    keep[series] <- m$num[series] <= last | (last > 0L & m$num[series] %in% often)
  }
  m <- m[keep & m$word %in% tolower(words), , drop = FALSE]
  if (!nrow(m)) return(character(0))
  code <- unique(paste0(ifelse(m$word == "pilot", "pilot", "ex"), m$num, m$letter))
  # Stable order: by number, then by sub-study letter.
  .data_group_sort(code)
}

# Every mention of a numbered study in a vector of text, as a table with the
# word (study, experiment or pilot), the number, the sub-study letter and
# whether the word had a capital. "Study 2a", "Experiment 1", "Pilot 2"; a
# plural only with a list or a range ("Studies 1, 2 and 3", "Experiments 1a
# and 1b", "Studies 1-3"; "the included studies 7" is no mention). After a
# singular only the one number is read: in "In Study 1, 2 participants were
# excluded" the 2 is no study. "Pilot Study 1" is a pilot.
# Not a mention of the paper's own study:
# - the number 0, a percentage, a decimal or a section number ("the study
#   25% ...", "that pilot 0.5 s", "this study 4.88", "experiment2.4.1.")
# - an item of a numbered list ("Included studies 1) intervened ...")
# - a study of a cited paper ("Experiment 2 of Kosch et al. (2022)",
#   "Nadarevic et al., 2021 Study 3", "(2024, Experiment 2", "Burnett et
#   al.'s (1998) experiments 1 and 2", "their Study 1")
.data_study_mentions <- function(text) {
  none <- data.frame(word = character(0), num = integer(0), letter = character(0),
                     capital = logical(0))
  text <- as.character(text)
  text <- text[!is.na(text) & nzchar(text)]
  if (!length(text)) return(none)
  one <- "[0-9]{1,2}[a-z]?"
  sep <- "\\s*(?:,|;|&|\\band\\b|\\bor\\b|-|\u2013|\u2014|\\bto\\b|\\bthrough\\b)\\s*(?:(?:and|or)\\s+)?"
  pat <- paste0("(?i)\\b(?:(?:study|experiment|pilot)[ ._-]?", one,
                "|(?:studies|experiments|pilots)[ ._-]?", one,
                "(?:", sep, one, ")+)\\b")
  pos <- gregexpr(pat, text, perl = TRUE)
  n <- vapply(pos, function(p) sum(p > 0), integer(1))
  if (!sum(n)) return(none)
  row <- rep(seq_along(text), n)
  start <- unlist(lapply(pos, function(p) p[p > 0]))
  len <- unlist(lapply(pos, function(p) attr(p, "match.length")[p > 0]))
  hit <- substring(text[row], start, start + len - 1L)
  before <- substring(text[row], pmax(1L, start - 40L), start - 1L)
  after <- substring(text[row], start + len, start + len + 90L)
  # "(Study 1)" closes a bracket that the text before opened; "studies 1)" is
  # an item of a numbered list
  opened <- vapply(gregexpr("[()]", before), function(p)
    length(p) && p[length(p)] > 0, logical(1)) &
    grepl("\\([^()]*$", before, perl = TRUE)
  not_own <-
    grepl("^\\s?%|^[.,][0-9]", after, perl = TRUE) |
    (grepl("^\\)", after, perl = TRUE) & !opened) |
    grepl(paste0("^\\s*,?\\s*(?i:of|in|from|by)\\s+(?i:the\\s+)?[A-Z][^.;()]{0,60}?",
                 "(?:\\bet al|\\(?(?:19|20)[0-9]{2})"), after, perl = TRUE) |
    grepl("(?i)(?:\\bet al\\.?|\\b(?:19|20)[0-9]{2}[a-z]?\\)?)\\s*[,;:]?\\s*\\(?\\s*$|\\b(?:their|his|her)\\s+$",
          before, perl = TRUE)
  capital <- grepl("^[A-Z]", hit)[!not_own]
  is_pilot <- grepl("(?i)\\bpilot\\s+$", before[!not_own], perl = TRUE)
  hit <- tolower(hit[!not_own])
  if (!length(hit)) return(none)
  word <- sub("^(stud|experiment|pilot).*$", "\\1", hit)
  word[word == "stud"] <- "study"
  word[is_pilot] <- "pilot"
  plural <- grepl("^(studies|experiments|pilots)", hit)
  rest <- sub("^[a-z]+[ ._-]?", "", hit)
  out <- lapply(seq_along(hit), function(i) {
    num <- regmatches(rest[i], gregexpr(one, rest[i], perl = TRUE))[[1]]
    n <- as.integer(sub("[a-z]$", "", num))
    l <- sub("^[0-9]+", "", num)
    # a range between two plain numbers ("Studies 1-3", "Experiments 2 to 4")
    if (plural[i] && length(num) == 2 && all(l == "") && n[2] > n[1] &&
        n[2] - n[1] <= 8 &&
        grepl("^[0-9]+\\s*(?:-|\u2013|\u2014|to\\b|through\\b)", rest[i], perl = TRUE)) {
      n <- seq(n[1], n[2]); l <- rep("", length(n))
    }
    data.frame(word = word[i], num = n, letter = l, capital = capital[i])
  })
  out <- do.call(rbind, out)
  out[out$num > 0, , drop = FALSE]
}

# Stable sort for study group codes: by leading number, then by trailing
# sub-study letter. Shared by data_study_roster()'s display order and the
# grouping fallback that picks the lexicographically-first study when a
# reused/unplaced file has no other evidence to go on (see
# .data_group_llm_impl()).
.data_group_sort <- function(codes) {
  if (!length(codes)) return(codes)
  num <- suppressWarnings(as.integer(sub("^(ex|pilot)([0-9]{1,2})[a-z]?$", "\\2", codes)))
  suf <- sub("^(ex|pilot)[0-9]{1,2}([a-z]?)$", "\\2", codes)
  codes[order(num, suf)]
}

# Compare a file grouping to the manuscript's study roster and report the
# agreement. The roster is what the AUTHORS say exists; the grouping is what we
# inferred from the files. A mismatch means the structure we are about to write
# contradicts the paper -- worth surfacing rather than silently emitting. Returns
# list(roster, found, missing, extra, agrees).
.data_group_check_roster <- function(groups, roster) {
  found <- unique(groups[!is.na(groups)])
  list(roster  = roster,
       found   = found,
       missing = setdiff(roster, found),   # named in the paper, not in the files
       extra   = setdiff(found, roster),   # in the files, not named in the paper
       agrees  = length(roster) > 0 && setequal(roster, found))
}

# Data files referenced by a code file. A script names the data it reads and
# writes -- read_csv("raw/x.csv"), readRDS("../data/processed/y.rds"),
# write_csv(df, "processed/z.csv") -- which is HARD evidence that the script and
# those files belong to the same study: no guessing, no LLM. Returns the
# referenced paths' basenames (lowercased), or character(0).
#
# Matching on basenames deliberately ignores the relative prefix: a script's
# "../data/processed/trial_level.csv" and the repository's
# "processed/trial_level.csv" are the same file seen from different working
# directories, and reconciling those prefixes reliably is not worth it when the
# basename already identifies the file within its repository.
.CODE_READ_FNS <- paste(
  "read_csv2?", "read\\.csv2?", "read_tsv", "read_delim", "read\\.delim",
  "read_table2?", "read\\.table", "readRDS", "read_rds", "read_excel",
  "read_xlsx", "read_xls", "read_sav", "read_dta", "read_sas", "read_spss",
  "fread", "read_json", "fromJSON", "read_feather", "read_parquet",
  "write_csv2?", "write\\.csv2?", "write_tsv", "write_delim", "saveRDS",
  "write_rds", "write_xlsx", "write_sav", "write_dta", "write_feather",
  "write_parquet", "load", "save",
  sep = "|")

.data_code_refs <- function(path, max_bytes = 2e6) {
  if (is.na(path) || !nzchar(path) || !file.exists(path)) return(character(0))
  # file.size() can still return NA here even after file.exists() passed (a
  # broken symlink, a permissions/race edge case) -- treat that as unreadable
  # rather than letting `if (NA > max_bytes)` error out the whole grouping
  # pass. Newly reachable now that repo_check() also calls into this code path
  # with files that were never actually downloaded (file_location may point at
  # something that doesn't survive a size check even though it "exists").
  sz <- file.size(path)
  if (is.na(sz) || sz > max_bytes) return(character(0))   # not a script
  txt <- tryCatch(paste(.utf8_lines(readLines(path, warn = FALSE)), collapse = "\n"),
                  error = function(e) NULL)
  if (is.null(txt) || !nzchar(txt)) return(character(0))
  # A script saved in another encoding (an older Stata .do file is often
  # Latin-1) is not valid UTF-8, and gregexpr() below then warns "input string
  # 1 is invalid UTF-8" -- seen 2026-10-13 in test-module-code_check.R's
  # stata_latin1.do fixture. Invalid bytes are replaced by their "<xx>" code,
  # as code_read() does; the file references this looks for are ASCII anyway.
  if (!validUTF8(txt)) txt <- iconv(txt, to = "UTF-8", sub = "byte")
  if (is.na(txt)) return(character(0))
  # <fn>( ... "<path>"  -- the first quoted string of a read/write call. Allows
  # arguments before the path (write_csv(df, "out.csv")).
  pat <- paste0("(?:", .CODE_READ_FNS, ")\\s*\\([^)\"']*[\"']([^\"']+)[\"']")
  m <- regmatches(txt, gregexpr(pat, txt, perl = TRUE, ignore.case = TRUE))[[1]]
  if (!length(m)) return(character(0))
  refs <- sub(paste0("^.*?[\"']([^\"']+)[\"'].*$"), "\\1", m)
  refs <- refs[grepl("\\.[A-Za-z0-9]{1,6}$", refs)]   # must look like a file
  unique(tolower(basename(gsub("\\\\", "/", refs))))
}

# Deterministically derive a study group from a file path, or NA when the path
# names no study. Filenames and folder names very often carry the study label
# verbatim -- "Experiment 1/", "study2a_data.csv", even smashed together without
# separators ("...dataexperiment1creplication...") -- and a regex reads those
# more reliably than a small LLM, which has misread exactly such names. The
# filename is searched first, then the enclosing folders from innermost to
# outermost. The short prefixes ("ex", "exp") must not be preceded by a letter
# (so "index1"/"flex2" don't match), while the full words match even embedded
# in smashed-together names. A trailing letter counts as a sub-study suffix
# only when it ends its token ("study2a_data" -> ex2a), not when the next word
# merely starts with a letter ("experiment3explicit" -> ex3).
# The number must end there and not run on into a code (#648, K7): "study104"
# (an id) was study 10, "study03032026" (a date) study 3 and "STUDY-20-00338"
# (a protocol number) study 20. And a pilot named before its study word,
# "Pilot Study 1A", is a pilot, not study 1A.
.data_group_from_path <- function(paths) {
  # five digits or more after it: a protocol or record number, not a year
  # ("study2_2019.csv" stays study 2) and not a date of eight digits, the
  # year first or last ("study1_20230512.csv" stays study 1)
  dm <- "(?:(?:0[1-9]|[12][0-9]|3[01])(?:0[1-9]|1[0-2])|(?:0[1-9]|1[0-2])(?:0[1-9]|[12][0-9]|3[01]))"
  date8 <- paste0("(?:(?:19|20)[0-9]{2}", dm, "|", dm, "(?:19|20)[0-9]{2})(?![0-9])")
  num_end <- paste0("(?![0-9])(?![ ._-]?(?!", date8, ")[0-9]{5,})")
  ex_pat <- paste0(
    "(?:experiment|study|(?<![a-z])expt?|(?<![a-z])ex)",
    "[ ._-]?([0-9]{1,2})", num_end, "([a-z](?![a-z]))?"
  )
  pilot_study_pat <- paste0("(?<![a-z])pilot[ ._-]?(?:study|experiment|expt?)?[ ._-]?([0-9]{1,2})",
                            num_end, "([a-z](?![a-z]))?")
  pilot_pat <- "(?<![a-z])pilot[ ._-]?([0-9]{1,2})?"
  # Only a path with "pilot", or a study word followed by a digit, can match
  # one of the patterns below; one test over all paths finds those, and each
  # distinct one is read once. Before, every path went through the patterns
  # one part at a time: 14 minutes for 369,548 files, four times per paper
  # (#702).
  out <- rep(NA_character_, length(paths))
  low <- tolower(paths)
  cand <- !is.na(paths) & nzchar(paths) &
    grepl("pilot|(?:experiment|study|(?<![a-z])expt?|(?<![a-z])ex)[ ._-]?[0-9]", low, perl = TRUE)
  if (!any(cand)) return(out)
  todo <- unique(paths[cand])
  found <- vapply(todo, function(path) {
    if (is.na(path) || !nzchar(path)) return(NA_character_)
    parts <- rev(strsplit(tolower(path), "/", fixed = TRUE)[[1]])
    for (part in parts) {
      m <- regmatches(part, regexec(pilot_study_pat, part, perl = TRUE))[[1]]
      if (length(m) > 0) return(paste0("pilot", m[2], m[3]))
      m <- regmatches(part, regexec(ex_pat, part, perl = TRUE))[[1]]
      if (length(m) > 0) return(paste0("ex", m[2], m[3]))
      m <- regmatches(part, regexec(pilot_pat, part, perl = TRUE))[[1]]
      if (length(m) > 0)
        return(paste0("pilot", if (nzchar(m[2])) m[2] else "1"))
    }
    NA_character_
  }, character(1), USE.NAMES = FALSE)
  out[cand] <- found[match(paths[cand], todo)]
  out
}

# Read a one-letter study label in a file path, "Shift_E1A.csv" (Experiment 1A)
# or "df_s1.csv" (Study 1), as a study code, or NA (#648). One letter is
# ambiguous: "s1" is also session 1, subject 1 or supplementary file 1, and
# "e1" an electrode. So a letter is read as a study only when the paper itself
# settles it:
#   * E stands for "experiment" and S for "study", and the paper names numbered
#     studies with that word;
#   * every label with that letter in the deposit is a study the paper names
#     (one s9 in a paper with Studies 1 and 2 means the letter counts something
#     else, and then no file is placed by it);
#   * for S, the paper names no numbered session and does not use S<n> itself
#     ("Table S1", "S2 Fig" label supplementary material).
# The filename is searched first, then its folders from the innermost out, as
# in .data_group_from_path(); a file extension is never read as a label.
.data_group_from_short_label <- function(paths, paper = NULL) {
  out <- rep(NA_character_, length(paths))
  if (!length(paths) || is.null(paper) || !.is_paper(paper)) return(out)
  tok <- "(?<![a-z0-9])%s([0-9]{1,2})([a-z]?)(?![a-z0-9])"
  low <- tolower(gsub("\\\\", "/", paths))
  # Each distinct path that can hold the label is read once, and the folder
  # and file names of all paths are searched together (as in
  # .data_group_from_path(), #702): for each path and letter separately this
  # took two minutes for 100,000 files.
  label_of <- function(letter) {
    lab <- rep(NA_character_, length(paths))
    cand <- !is.na(paths) & nzchar(paths) &
      grepl(sprintf(tok, letter), low, perl = TRUE)
    if (!any(cand)) return(lab)
    todo <- unique(low[cand])
    parts <- strsplit(todo, "/", fixed = TRUE)
    len <- lengths(parts)
    flat <- unlist(parts, use.names = FALSE)
    path_i <- rep(seq_along(parts), len)
    pos <- sequence(len)
    is_file <- pos == len[path_i]
    flat[is_file] <- tools::file_path_sans_ext(flat[is_file])
    m <- regmatches(flat, regexec(sprintf(tok, letter), flat, perl = TRUE))
    hit <- which(lengths(m) > 0)
    # the file name first, then its folders from the innermost out
    hit <- hit[order(path_i[hit], -pos[hit])]
    hit <- hit[!duplicated(path_i[hit])]
    found <- rep(NA_character_, length(todo))
    found[path_i[hit]] <- vapply(m[hit], function(x)
      paste0("ex", as.integer(x[2]), x[3]), character(1))
    lab[cand] <- found[match(low[cand], todo)]
    lab
  }
  text <- tryCatch(paste(paper$text$text, collapse = " "), error = function(e) "")
  for (kind in list(c(letter = "e", word = "experiment"),
                    c(letter = "s", word = "study"))) {
    lab <- label_of(kind[["letter"]])
    if (all(is.na(lab))) next
    if (kind[["letter"]] == "s" &&
        grepl("(?i)\\bsessions? ?[0-9]|\\bS[0-9]{1,2}[a-z]?\\b", text, perl = TRUE))
      next
    roster <- data_study_roster(paper, words = kind[["word"]])
    if (!length(roster) || !all(lab[!is.na(lab)] %in% roster)) next
    out[is.na(out)] <- lab[is.na(out)]
  }
  out
}

# Normalize an LLM-returned study-group code to the documented scheme and
# reject anything outside it (NA). The model occasionally answers in prose
# variants ("Experiment 1", "study 2a") or with a bare "pilot"; anything that
# still doesn't fit ex<N><letter?>/pilot<N> after normalization is a
# hallucination and must not leak into study directory names. "shared" is not
# a legal code: every file belongs to exactly one study (see
# .data_group_llm_impl()).
.data_group_normalize <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x <- gsub("[ ._-]", "", x)
  x <- sub("^(experiment|study|expt|exp)(?=[0-9])", "ex", x, perl = TRUE)
  x[x == "pilot"] <- "pilot1"
  ifelse(grepl("^(ex|pilot)[0-9]{1,2}[a-z]?$", x), x, NA_character_)
}

# When a structured schema wraps its array in a single object field (needed
# because some providers 400 on a bare top-level array), ellmer returns the
# inner fields prefixed with "<wrapper>." (e.g. assignments.index). Strip that
# prefix so consumers can read the un-prefixed column names either way.
.strip_llm_wrapper <- function(df, wrapper) {
  if (is.null(df) || !is.data.frame(df)) return(df)
  pref <- paste0(wrapper, ".")
  hit <- startsWith(names(df), pref)
  if (any(hit)) names(df)[hit] <- sub(pref, "", names(df)[hit], fixed = TRUE)
  df
}

# Separate a paper's files into studies BY SOURCE REPOSITORY. A paper often links
# several independent repositories (multiple OSF components, a Zenodo archive, a
# GitHub repo); when those repos hold DIFFERENT files, each is a distinct study --
# a far more reliable signal than the file paths, which frequently name only a
# processing stage ("raw/", "processed/") and no study at all. Returns a per-file
# base study code (`ex1`, `ex2`, ... by first appearance of each qualifying repo),
# or all-NA when there is only one repository or the repos are mirrors of each
# other (near-identical file sets -- not separate studies).
#
# The "files differ" guard compares each pair of repos' basename sets by Jaccard
# overlap; repos that overlap >= `mirror_overlap` are treated as one study (the
# earlier slot), so a duplicated/mirrored component does not spawn a bogus study.
.data_group_from_repo <- function(repo, paths, mirror_overlap = 0.9) {
  n <- length(paths)
  if (n == 0) return(character(0))
  repo <- as.character(repo)
  repo[is.na(repo) | !nzchar(repo)] <- NA_character_
  distinct <- unique(repo[!is.na(repo)])
  if (length(distinct) < 2) return(rep(NA_character_, n))   # single (or no) repo

  base <- tolower(basename(gsub("\\\\", "/", paths)))
  files_of <- lapply(distinct, function(r) unique(base[!is.na(repo) & repo == r]))
  names(files_of) <- distinct

  # Assign each distinct repo a study slot, merging repos that mirror an earlier
  # one (near-identical file sets) into that earlier slot.
  slot_of <- stats::setNames(rep(NA_integer_, length(distinct)), distinct)
  next_slot <- 0L
  for (r in distinct) {
    merged_into <- NA_integer_
    for (prev in distinct) {
      if (identical(prev, r) || is.na(slot_of[prev])) next
      a <- files_of[[r]]; b <- files_of[[prev]]
      inter <- length(intersect(a, b)); uni <- length(union(a, b))
      if (uni > 0 && inter / uni >= mirror_overlap) { merged_into <- slot_of[prev]; break }
    }
    if (!is.na(merged_into)) slot_of[r] <- merged_into
    else { next_slot <- next_slot + 1L; slot_of[r] <- next_slot }
  }
  if (max(slot_of, na.rm = TRUE) < 2) return(rep(NA_character_, n))  # all one study

  out <- rep(NA_character_, n)
  have <- !is.na(repo)
  out[have] <- paste0("ex", slot_of[repo[have]])
  out
}

# Report label for a group: "repo N" when it rests on the repository alone.
.data_group_label <- function(group, by_repo = NULL) {
  if (is.null(by_repo)) return(group)
  ifelse(by_repo %in% TRUE & !is.na(group), sub("^ex", "repo ", group), group)
}

.data_group_llm_impl <- function(files, model = llm_model(), params = list(),
                                 batch_size = 30, paper = NULL) {
  if (is.null(files) || nrow(files) == 0) return(NULL)
  # Pin the sampler unless the caller chose otherwise. llm() already defaults to
  # temperature 0, but on a SERVED model that alone does not guarantee a
  # reproducible answer (request batching, KV-cache state and GPU floating-point
  # non-associativity all perturb the logits), and study groups decide the
  # dataset's directory structure -- a run-to-run flip silently reshapes the
  # output. Providers document `seed` as best-effort rather than a promise, so
  # this narrows the variance, it does not eliminate it; the deterministic passes
  # above are what actually make the common cases reproducible.
  if (is.null(params$seed)) params$seed <- .data_group_seed
  paths <- if ("file_path" %in% names(files)) files$file_path else files$file_name
  paths <- ifelse(is.na(paths) | !nzchar(paths), files$file_name, paths)
  paths <- gsub("\\\\", "/", paths)
  repo  <- if ("repo_url" %in% names(files)) files$repo_url else
           if ("repo_name" %in% names(files)) files$repo_name else
           rep(NA_character_, length(paths))

  # Only group files that will actually be analysed or placed into a study
  # directory: data, documentation, materials, code. When no data_type column
  # is present we fall back to grouping everything. Note: the collection-level
  # root readme / root ro-crate-metadata.json must already have been EXCLUDED
  # from `files` by the caller (data_check.R) before this function runs -- they
  # are never assigned a study and never reach this function at all.
  placeable <- c("data", "documentation", "materials", "code")
  dtype <- if ("data_type" %in% names(files))
    tolower(as.character(files$data_type)) else rep(NA_character_, length(paths))
  send <- if (all(is.na(dtype))) rep(TRUE, length(paths)) else dtype %in% placeable

  # Base group by SOURCE REPOSITORY: a paper that links several repos with
  # different files is multi-study, one study per repo (see .data_group_from_repo).
  # This seeds the default so unrecognised files fall to their repo's study.
  # NA (single repo / mirrors) keeps `group` unresolved (NA) for now -- every
  # remaining pass below tries to fill it, and the final fallback (no file is
  # ever left unresolved) guarantees a real study code by the time this
  # function returns.
  repo_grp <- .data_group_from_repo(repo, paths)
  multi_repo <- any(!is.na(repo_grp))
  group <- repo_grp

  # Deterministic pre-pass: a path that names its study outright ("Experiment
  # 1/", "study2a_data.csv", "...experiment1creplication...") overrides the repo
  # base -- an explicit study name in the path is more specific than "which repo".
  # The regex is exact where a small LLM has misread such names. Files still
  # ambiguous AFTER both repo and path passes go to the LLM.
  pre <- .data_group_from_path(paths)
  # A one-letter label ("Shift_E1A", "df_s1") counts only where the paper's own
  # study names confirm it (see .data_group_from_short_label()).
  short <- .data_group_from_short_label(paths, paper)
  pre[is.na(pre)] <- short[is.na(pre)]
  fixed <- send & !is.na(pre)
  group[fixed] <- pre[fixed]

  # CODE-REFERENCE pass: a script names the data it reads and writes, so every
  # file it references belongs to the script's study. This is hard evidence (no
  # guessing) and rescues data files whose own path names no study -- the common
  # case, where paths describe a processing stage ("raw/", "processed/") rather
  # than a study. Only fills files still unplaced by the repo/path passes, and
  # only from scripts that ARE placed, so it propagates a known group outward
  # rather than inventing one.
  #
  # This is also the ONLY signal metacheck has for cross-study reuse: when a
  # script belonging to a DIFFERENT study than the file's current owner also
  # references it, that other study is recorded in `referenced_by` (a list
  # column, one entry per file) instead of overwriting `group` -- the file keeps
  # its single owning study, and the other study gets a reference written into
  # its own metadata later (see .psychds_dataset_description() /
  # .psychds_rocrate_json() in psychds-convert.R). Reuse that is never named in
  # any script's code (e.g. two studies described in prose as using "the same
  # stimuli") is NOT detected -- this is a known, accepted limitation, not a bug.
  loc <- if ("file_location" %in% names(files)) files$file_location else
    rep(NA_character_, length(paths))
  is_code <- dtype %in% c("code", "materials")
  placed  <- !is.na(group)
  script_i <- which(is_code & placed & !is.na(loc))
  referenced_by <- vector("list", length(paths))
  if (length(script_i)) {
    base_of <- tolower(basename(paths))
    for (si in script_i) {
      refs <- .data_code_refs(loc[si])
      if (!length(refs)) next
      hit <- base_of %in% refs
      if (!any(hit)) next
      # Files this script references that are still UNPLACED -> the script's
      # group (propagating known structure outward, as before).
      newly_placed <- hit & is.na(group)
      if (any(newly_placed)) group[newly_placed] <- group[si]
      # Files this script references that ALREADY belong to a DIFFERENT study
      # -> cross-study reuse. Record the script's group as an additional
      # referencing study, without changing the file's own group.
      reused <- hit & !is.na(group) & group != group[si]
      for (ri in which(reused))
        referenced_by[[ri]] <- union(referenced_by[[ri]], group[si])
    }
  }

  # When the repository already separates studies, trust it: only send files the
  # repo pass could NOT place (single-repo case) to the LLM. This avoids the LLM
  # re-scattering repo-separated files to a generic slot.
  send <- send & is.na(pre) & (!multi_repo | is.na(repo_grp)) & is.na(group)

  # The LLM is the LAST resort: it only sees files the deterministic passes
  # (repository, path regex, code references) could not place. When they placed
  # everything -- the common case for a multi-repo paper -- no call is made at all.
  # NB: this must not return early; the roster relabelling and the "every file
  # gets a real study" guard below still have to run.
  prompt <- paste(
    "You are grouping the files of a psychology research repository by study.",
    "Many repositories contain multiple studies (Experiment 1, Study 2a, a",
    "pilot, ...). Assign each numbered file to a study group using these codes:",
    "'ex1','ex2','ex2a',... for experiments/studies, 'pilot1','pilot2',... for",
    "pilots. Infer groups from folder names and filenames. EVERY file belongs",
    "to exactly one study -- there is no 'shared' option. If the whole",
    "repository is a single study, put every file in 'ex1'. If a file (e.g. a",
    "shared codebook or a materials file) genuinely serves multiple studies,",
    "assign it to whichever single study it is most closely associated with by",
    "folder or filename, or to the first study by number if there is no such",
    "association.",
    "Return one entry per input file, in the same order."
  )
  # Wrap the array in a single-field object. Some providers (notably Groq's
  # gpt-oss-20b) reject a top-level bare JSON array schema with HTTP 400
  # json_validate_failed; nesting it under an object field is accepted, and
  # llm()'s .unnest_result() unwraps the single-field object back into rows.
  type_spec <- ellmer::type_object(
    assignments = ellmer::type_array(
      ellmer::type_object(
        index = ellmer::type_integer("The file's number in the list"),
        group = ellmer::type_string("Study group code: ex1/ex2a/pilot1")
      )
    )
  )

  # Batch the files to keep each request (and its structured array response)
  # within the model's limits. Each batch is numbered 1..n within itself so the
  # model returns small indices; we map them back via the batch's global rows.
  send_rows <- which(send)
  # With LLM use switched off, nothing is sent: llm() refuses ("Set
  # llm_use(TRUE) to use LLM functions"), and that refusal used to be caught
  # here like a failed request, so every file was reported as "the model
  # request failed" -- on the hosted apps, which never switch LLM use on, for
  # every run (found 2026-10-14). The files go straight to the fallback rules
  # below, as this function's documentation already promised.
  # The same now holds for every run: this LLM classification is blocked, see
  # .data_llm_classify() (#893).
  if (!.data_llm_classify()) send_rows <- integer(0)
  batches <- split(send_rows, ceiling(seq_along(send_rows) / batch_size))

  any_ok <- FALSE
  used_model <- NA_character_
  unresolved <- integer(0)   # rows no batch (or retry) ever answered for

  # Ask the model about one batch of rows; returns the rows it could NOT place.
  # A batch can fail outright (network error, HTTP 400 json_validate_failed --
  # providers reject a structured response they cannot validate, which happens
  # more often on LONG arrays) or come back partial. Either way the rows left
  # over are reported back so the caller can retry them in smaller pieces rather
  # than silently leaving them at their default -- the old behaviour, which made
  # an intermittent provider error look exactly like "the model said 'shared'"
  # and was the main source of run-to-run instability.
  ask_batch <- function(rows) {
    listing <- paste(seq_along(rows), paths[rows], sep = ". ", collapse = "\n")
    resp <- tryCatch(
      llm(text = data.frame(text = listing), text_col = "text",
          system_prompt = prompt, type = type_spec, model = model,
          params = params, phase = "Assigning study groups"),
      error = function(e) NULL
    )
    resp <- .strip_llm_wrapper(resp, "assignments")
    if (is.null(resp) || nrow(resp) == 0 ||
        !all(c("index", "group") %in% names(resp))) return(rows)
    idx <- suppressWarnings(as.integer(resp$index))
    # Normalize the model's codes to the documented scheme and drop anything
    # that still doesn't fit (a hallucinated code like "pilot" for a file whose
    # name says "experiment3" must not become a study directory name).
    grp <- .data_group_normalize(resp$group)
    ok  <- !is.na(idx) & idx >= 1 & idx <= length(rows) & !is.na(grp)
    if (any(ok)) {
      group[rows[idx[ok]]] <<- grp[ok]
      any_ok <<- TRUE
    }
    if (is.na(used_model))
      used_model <<- attr(resp, "llm")$model %||% NA_character_
    rows[setdiff(seq_along(rows), idx[ok])]   # rows still unanswered
  }

  for (rows in batches) {
    left <- ask_batch(rows)
    # ONE retry, at half the batch size. A provider that rejects a batch usually
    # does so because the structured response was too long, and halving fixes
    # that; if the halves still fail the request itself is the problem and
    # splitting further will not help. Deliberately bounded: retrying down to
    # single files would cost ~2n calls per failed batch (~100 for a 50-file
    # batch) to place files the fallback rules below place for free.
    if (length(left) > 1L) {
      chunks <- split(left, ceiling(seq_along(left) / max(1L, length(left) %/% 2L)))
      left <- unlist(lapply(chunks, ask_batch), use.names = FALSE)
      if (is.null(left)) left <- integer(0)
    }
    if (length(left) > 0) unresolved <- c(unresolved, left)
  }
  # Unlike the old scheme, there is no "give up and return NULL" case here: a
  # NULL return would leave the caller's `group` at its NA default for every
  # file, which is no longer a valid outcome -- every placeable file MUST
  # resolve to a real study group (there is no 'shared' escape hatch), even
  # when every deterministic pass and every LLM batch failed. The fallback
  # immediately below guarantees this unconditionally, so this function always
  # returns a real data.frame from this point on, never NULL.

  # EVERY placeable file must resolve to a real study group -- there is no
  # 'shared' fallback. Generalizes the old "data is never shared" guarantee
  # (previously data-only) to documentation, materials, and code as well: a
  # file that reaches this point still unresolved (nothing placed it, and no
  # LLM answer stuck) falls back, in order, to (1) its own repo's study when
  # the repo pass placed it, (2) the sole study when exactly one exists, (3)
  # 'ex1' when no study exists at all (a single-study repo), (4) the
  # lexicographically-first study code when several studies exist and nothing
  # else resolved it -- e.g. a repo-root materials/ folder no script happens to
  # reference. This runs BEFORE the roster relabelling below so it works with
  # the raw slot labels.
  is_placeable <- dtype %in% placeable
  study_codes <- unique(group[grepl("^(ex|pilot)[0-9]", group)])
  # No real evidence anywhere in this file set: no repo split, no path/code
  # reference, no LLM answer ever produced a study code before reaching this
  # fallback. Distinct from the "sole study" / "several studies" branches
  # below, where AT LEAST ONE file had real evidence -- just not this
  # particular one. Exposed as an attribute so callers (psychds_check) can
  # tell "grouped with real evidence" from "grouped by blanket default" rather
  # than treating every non-NA group the same way.
  no_evidence_at_all <- length(study_codes) == 0L
  stray <- is_placeable & is.na(group)
  if (any(stray)) {
    group[stray & !is.na(repo_grp)] <- repo_grp[stray & !is.na(repo_grp)]
    still <- is_placeable & is.na(group)
    if (any(still) && length(study_codes) == 1L) group[still] <- study_codes[[1]]
    still <- is_placeable & is.na(group)
    if (any(still) && length(study_codes) == 0L) group[still] <- "ex1"
    still <- is_placeable & is.na(group)
    if (any(still) && length(study_codes) > 1L)
      group[still] <- .data_group_sort(study_codes)[[1]]
  }

  # RELABEL from the manuscript's study roster. The authors say what their
  # studies are called ("Experiment 1, 2a, 2b, 3"); our partition may be
  # structurally right but named by slot (ex1..ex4 from four repositories). When
  # the partition has exactly as many groups as the paper names studies, adopt
  # the authors' labels -- the paper is authoritative for naming.
  #
  # Groups already carrying a roster label (a path that literally said
  # "Experiment 2a") are left alone and their label is taken out of the pool, so
  # only the slot-named groups are renamed. Mapping is by first appearance, which
  # matches how both lists are ordered (repo order / study order) but is a
  # heuristic: when the counts differ we do NOT rename at all, and the roster
  # check below reports the disagreement instead of guessing.
  roster <- if (!is.null(paper)) data_study_roster(paper) else character(0)
  if (length(roster)) {
    found <- unique(group[!is.na(group)])
    already <- intersect(found, roster)              # correctly named already
    to_name <- setdiff(found, roster)                # slot-named (ex1, ex2, ...)
    avail   <- setdiff(roster, already)
    if (length(to_name) > 0 && length(to_name) == length(avail)) {
      # Order both by first appearance so the mapping is stable.
      ord <- to_name[order(match(to_name, group[!is.na(group)]))]
      map <- stats::setNames(avail, ord)
      hit <- !is.na(group) & group %in% ord
      group[hit] <- unname(map[group[hit]])
      # The roster relabelling can rename the very group a reused file's
      # referencing studies point at, and code-referenced study codes in
      # `referenced_by` (built above, from the pre-relabel slot names) must be
      # relabelled the same way so they still match `group`'s final values.
      referenced_by <- lapply(referenced_by, function(r) {
        if (is.null(r)) return(r)
        hit_r <- r %in% ord
        r[hit_r] <- unname(map[r[hit_r]])
        r
      })
    }
  }
  # Per group: "repo N" when a repository placed the group and no file's own
  # path named its study. Files without a repository don't count. Also when
  # the paper names two or more studies: that the first repository holds
  # Study 1 would be a guess from the order of the links.
  repo_only <- setdiff(unique(group[!is.na(repo_grp) & !is.na(group)]),
                       group[fixed])
  by_repo <- !is.na(group) & group %in% repo_only
  out <- data.frame(group = group)
  out$referenced_by <- referenced_by
  out$by_repo <- by_repo
  attr(out, "model") <- used_model
  attr(out, "roster") <- roster
  # A group that rests on the repository alone names no study, so it is left
  # out of the comparison with the paper (the reader sees it as "repo N", not
  # as a study code). Such a group may hold a study the paper names, so with
  # one present no study of the paper is reported as without files.
  roster_check <- .data_group_check_roster(group[!by_repo], roster)
  if (any(by_repo)) {
    roster_check$missing <- character(0)
    roster_check$agrees <- FALSE
  }
  attr(out, "roster_check") <- roster_check
  # TRUE when no file's path, repository split, code reference, or LLM answer
  # ever named a real study anywhere in this file set -- every group came from
  # the blanket "ex1" default, not actual evidence. psychds_check uses this to
  # warn that the grouping is a guess rather than implying real structure was
  # detected.
  attr(out, "no_evidence") <- no_evidence_at_all
  # Files the model never answered for, even after retries. They keep whatever
  # default they had (the fallback above still guarantees a real study group),
  # but the caller is told so an intermittent provider failure is visible
  # instead of masquerading as a confident verdict.
  attr(out, "unresolved") <- if (length(unresolved))
    paths[sort(unique(unresolved))] else character(0)
  out
}

