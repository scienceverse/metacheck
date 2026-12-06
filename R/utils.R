# manually add batch queries to mocking - req_perform_parallel doesn't add them
# httptest2::start_capturing()
# for (url in urls) {
#   httr2::request(url) |>
#     httr2::req_headers(Accept = "application/json") |>
#     httr2::req_perform()
# }
# httptest2::stop_capturing()


# Decision log (throttle_capacity/throttle_fill_time_s, added after PR #326):
# PR #326 hardcoded req_throttle(capacity = 8, fill_time_s = 1) here for every
# caller, to fix CrossRef 429s. But .batch_query() is shared by CrossRef,
# DataCite, OSF, Zenodo and doi.org, each with different (or undocumented)
# limits, so one hardcoded number was CrossRef-specific logic silently applied
# to hosts it was never derived for. Checked each host's published limit
# (Aug 2026): CrossRef polite pool is 10 req/s for single-record lookups, 3
# req/s for list/search queries (changed 2025-12-01, so the PR's blended 8/s no
# longer matches either figure); DataCite is ~3.3 req/s (1000/5min,
# identified); OSF is 10,000/day authenticated; Zenodo's only published number
# (30/min) is for its search endpoint, not the single-record GET used here;
# doi.org has no confirmed public number. Only CrossRef's volume/limit ratio
# makes proactive throttling worth its cost, so throttling is now opt-in
# (default NULL = off) and only the CrossRef call sites in R/db-crossref.R
# pass a value, split by endpoint type. Every other host relies on the
# existing req_retry() backoff for the rare 429 rather than a guessed number.
#
# `delay` (the flat Sys.sleep between batches, below) stays unconditional
# rather than being skipped when a throttle is set. For throttled calls it's a
# small extra courtesy gap on top of req_throttle's per-request pacing
# (negligible next to network round-trip time); for unthrottled calls it is
# the only pacing they have. Making it conditional on throttle_capacity would
# silently change delay's effect for any future caller that sets both, which
# is a worse trade than the redundancy it would remove.
# One column of a data frame, coerced to character and guaranteed to be
# `nrow(df)` long.
#
# `as.character(NULL)` is `character(0)`, so a column that is absent silently
# becomes a zero-length vector. Building a data.frame() with that alongside an
# n-row column then throws "arguments imply differing number of rows: n, 0",
# which is a crash several steps away from the shape that caused it -- exactly
# what a real corpus run recorded for Zenodo (see .zenodo_unread() in
# archive-zenodo.R for the trigger), so callers extracting optional columns
# should go through this rather than calling as.character() on the column
# directly.
.col_chr <- function(df, col, default = NA_character_) {
  n <- nrow(df)
  if (n == 0) return(character(0))

  x <- df[[col]]
  if (is.null(x)) return(rep_len(default, n))

  # A plain atomic column: as.character() on the whole vector at once is safe
  # and cheap, and its length already has to equal n (data.frame() enforces
  # this for every column it holds).
  if (!is.list(x)) return(as.character(x))

  # A list column (e.g. `license = list(NULL)`, `list(character(0))`, ...) has
  # to be coerced ELEMENT BY ELEMENT: as.character() on the list as a whole
  # does not error on an element it cannot sensibly flatten to one string --
  # e.g. as.character(list(character(0))) returns the literal TEXT
  # "character(0)", the same length as a genuinely one-per-row column, so a
  # length check alone cannot tell the two apart. Only an element that is
  # itself already length 1 (after coercion) is a usable single value;
  # anything else (NULL, length 0, length > 1) means "no usable value" here.
  vapply(x, function(el) {
    if (is.null(el) || length(el) != 1) return(default)
    val <- tryCatch(as.character(el), error = \(e) NULL)
    if (is.null(val) || length(val) != 1) default else val
  }, character(1))
}

# A deposit's descriptive fields, one text value per row of an *_info() table,
# for repo_check's repo_metadata: who made the deposit, when, under what title
# and description. These tell a paper's own deposit from one it reuses (#634);
# the info functions fetch them anyway, in the request that lists the files.
#
# `cols` are the column names to try, first found used; `fun` turns one
# cell (a value, a vector, a list of people, a data frame of people) into one
# string. A row whose cell cannot be read gets NA.
.meta_col <- function(df, cols, fun) {
  n <- nrow(df)
  if (n == 0) return(character(0))
  col <- intersect(cols, names(df))[1]
  if (is.na(col)) return(rep(NA_character_, n))
  x <- df[[col]]
  vapply(seq_len(n), function(i) {
    v <- if (is.list(x) && !is.data.frame(x)) x[[i]] else x[i]
    out <- tryCatch(fun(v), error = \(e) NA_character_)
    if (length(out) != 1 || is.na(out) || !nzchar(out)) NA_character_ else as.character(out)
  }, character(1))
}

# People (creators, authors, contributors) as "Name; Name". A person may be a
# name, or a list or data frame with `name`, `full_name`, `fullName`, or
# `firstName` and `lastName` (Zenodo, Dryad, Dataverse and Figshare differ).
.meta_people <- function(x) {
  if (is.null(x) || !length(x)) return(NA_character_)
  one <- function(p) {
    if (is.null(p)) return(NA_character_)
    if (is.atomic(p)) return(paste(p[!is.na(p)], collapse = " "))
    nm <- p$name %||% p$full_name %||% p$fullName
    if (is.null(nm) && (!is.null(p$firstName) || !is.null(p$lastName)))
      nm <- paste(p$firstName %||% "", p$lastName %||% "")
    if (is.null(nm)) NA_character_ else paste(unlist(nm), collapse = " ")
  }
  v <- if (is.data.frame(x)) {
    vapply(seq_len(nrow(x)), \(i) one(as.list(x[i, , drop = FALSE])), character(1))
  } else if (is.list(x)) {
    vapply(x, one, character(1))
  } else {
    as.character(x)
  }
  v <- trimws(v[!is.na(v)])
  v <- v[nzchar(v)]
  if (length(v)) paste(unique(v), collapse = "; ") else NA_character_
}

# The ORCID iDs anywhere in a cell of people, as "id; id"
.meta_orcids <- function(x) {
  s <- paste(unlist(x), collapse = " ")
  ids <- regmatches(s, gregexpr("\\d{4}-\\d{4}-\\d{4}-\\d{3}[0-9X]", s, perl = TRUE))[[1]]
  if (length(ids)) paste(unique(ids), collapse = "; ") else NA_character_
}

# A deposit's related works as "relation:identifier | ...", from a list of
# records naming each work's relation and identifier under the field names
# `rel` and `id` (Zenodo: relation/identifier; Dryad: relationship/
# identifier; Dataverse: publication type/ID). NA when there is none.
.meta_related <- function(items, rel, id) {
  if (is.null(items) || !length(items) || !is.list(items)) return(NA_character_)
  v <- vapply(items, function(r) {
    if (!is.list(r)) return(NA_character_)
    i <- r[[id]]
    if (is.list(i)) i <- i$value
    if (is.null(i) || !length(i) || !nzchar(as.character(i[[1]]))) return(NA_character_)
    k <- r[[rel]]
    if (is.list(k)) k <- k$value
    paste0(if (is.null(k) || !length(k)) "related" else as.character(k[[1]]), ":", as.character(i[[1]]))
  }, character(1))
  v <- v[!is.na(v)]
  if (length(v)) paste(unique(v), collapse = " | ") else NA_character_
}

# Text without HTML tags, entities or runs of spaces, at most `n` characters.
# A missing value stays missing: it was pasted into the text as "NA", so a
# record that could not be read had the title "NA".
.meta_text <- function(x, n = 1000) {
  v <- unlist(x)
  if (length(v) && all(is.na(v))) return(NA_character_)
  s <- paste(v[!is.na(v)], collapse = " ")
  s <- gsub("<[^>]+>", " ", s)
  s <- gsub("&nbsp;", " ", s, fixed = TRUE)
  s <- gsub("&[a-z]+;|&#[0-9]+;", " ", s, perl = TRUE)
  s <- trimws(gsub("\\s+", " ", s))
  if (nchar(s) > n) s <- paste0(substr(s, 1, n - 3), "...")
  s
}

# Decode %-codes ("%20" -> " ") in each value of `x`. utils::URLdecode() given
# a "%" that does not start a two-digit hexadecimal code ("50%", "a%2",
# "bad%zz.png") warns, and then drops characters ("50%" became "50", "a%2"
# became "a") or stops ("embedded nul in string"), as "%00" does too. Here
# such a "%" is kept as written, and a value that still cannot be decoded is
# returned as given. NA stays NA. A result may be invalid UTF-8 ("%FF"); a
# caller that needs text checks with validUTF8().
.url_decode <- function(x) {
  vapply(as.character(x), function(s) {
    if (is.na(s) || !grepl("%", s, fixed = TRUE)) return(s)
    kept <- gsub("%(?![0-9A-Fa-f]{2})", "%25", s, perl = TRUE)
    tryCatch(utils::URLdecode(kept), error = function(e) s)
  }, character(1), USE.NAMES = FALSE)
}

# A request with a stall guard (#473): curl gives up when the connection
# moves less than 1 KB/s for `low_speed_time` seconds, or cannot connect
# within 30 s. Without one, a connection that stalled without closing (a
# Zenodo range request that slowed to ~7 KB/s and then stopped) kept
# repo_check waiting, with no output and no CPU, for 40+ minutes. It is not a
# limit on total time, so a large download that keeps moving is never cut
# off. Not for requests where the server works before it answers (LLM calls,
# GROBID and bibr conversions, uploads): those send nothing for a long time
# on purpose and have timeouts of their own. A stall is an ordinary request
# error, so callers that retry or record failures do so for a stall too.
#
# The address is encoded first, so a space in a repository's file path does
# not stop the request (#667); an address already encoded is left as it is.
.mc_request <- function(url, low_speed_time = 60) {
  httr2::request(utils::URLencode(url)) |>
    httr2::req_options(low_speed_limit = 1024L,
                       low_speed_time = as.integer(low_speed_time),
                       connecttimeout = 30L)
}

#' Batch query
#'
#' @param urls A vector of URLs
#' @param batch_size Size of each batch
#' @param msg Message to show in progress bar - set to NULL to omit progressbar
#' @param delay Courtesy delay between batches (in seconds)
#' @param accept The header type to accept
#' @param throttle_capacity requests per `throttle_fill_time_s` to allow, or
#'   NULL (default) for no throttling. Only set this for a host known to
#'   rate-limit (e.g. CrossRef); for others, req_retry's backoff already
#'   handles the rare 429 and a proactive throttle would just slow things down
#'   for no benefit.
#' @param throttle_fill_time_s time window (seconds) `throttle_capacity`
#'   applies to. Ignored when `throttle_capacity` is NULL.
#' @param timeout_s per-request timeout (seconds). req_perform_sequential()
#'   is a single blocking call with no timeout of its own, so a connection the
#'   remote accepts but then stalls on (no error, no close, just silence)
#'   blocks forever -- confirmed live 2026-09-07 (Cooper corpus rerun) via
#'   zenodo_info()'s call here, hanging on a Zenodo record lookup for over an
#'   hour with near-zero CPU and one open connection. Unlike a file download,
#'   a metadata/listing response has no meaningful "expected size" to scale
#'   against (see download_repo_files()'s size-scaled timeout for that case),
#'   so this is a flat default generous enough for a slow-but-real API
#'   response while still bounding a truly stalled connection.
#'
#' @returns a list of responses
#' @keywords internal
.batch_query <- function(urls,
                         batch_size = 5,
                         msg = "Batch Query",
                         delay = 0.5,
                         accept = "application/json",
                         req_func = \(req) {req},
                         throttle_capacity = NULL,
                         throttle_fill_time_s = 1,
                         timeout_s = 60) {
  if (length(urls) == 0) return(list())

  # set up requests from urls
  reqs <- lapply(urls, \(url) {
    tryCatch({
      req <- httr2::request(utils::URLencode(url)) |>
        httr2::req_headers(Accept = accept) |>
        httr2::req_timeout(timeout_s) |>
        req_func()
      if (!is.null(throttle_capacity)) {
        # Throttle to stay under the host's rate limit; exceeding it returns
        # 429 and, in bursts, the retries get 429'd too. httr2 shares one
        # token bucket across requests (by host), so this paces the whole
        # batch. req_perform_sequential (below) is what makes this effective:
        # req_perform_parallel does not honour req_throttle.
        req <- req |> httr2::req_throttle(capacity = throttle_capacity,
                                          fill_time_s = throttle_fill_time_s)
      }
      req |>
        # retry transient statuses and connection-level failures (timeouts,
        # dropped connections). retry_on_failure covers the latter, which a
        # status-only is_transient would otherwise miss.
        #
        # getOption("metacheck.skip_on_api_limit"): this LISTING path (every
        # *_info()/*_links() call across archive-*.R -- Dryad, Zenodo, OSF,
        # Dataverse, Figshare, Mendeley, DataONE, ReShare -- all share this one
        # function) is completely separate from download_repo_files()'s own
        # skip_on_api_limit parameter, and has no parameter of its own to
        # thread one through from each of those ~10 call sites individually.
        # A session-scoped option, set once by reproducibility_check() around
        # its whole per-paper run (same temporary-override pattern already
        # used here for llm_use()) and read here, gives every caller the same
        # skip behaviour without a signature change fanning out across every
        # archive backend. Confirmed live: without this, a NEW (not yet
        # listing-cached) Dryad repository's plain dryad_info() lookup, made
        # during repo_check() -- well before any file download -- blocked for
        # 5+ hours on Dryad's daily quota reset even with skip_on_api_limit =
        # TRUE requested throughout the reproducibility_check -> data_check ->
        # download_repo_files() chain, because that chain never reaches this
        # function at all.
        httr2::req_retry(
          max_tries = 5,
          retry_on_failure = TRUE,
          is_transient = \(resp) {
            status <- httr2::resp_status(resp)
            if (isTRUE(getOption("metacheck.skip_on_api_limit", FALSE)) && status == 429L) {
              return(FALSE)
            }
            status %in% c(429, 500, 502, 503, 504)
          }
        ) |>
        httr2::req_error(is_error = \(resp) FALSE)
    }, error = \(e) {
      warning("Bad URL: ", url, call. = FALSE)
      return(NULL)
    })
  })

  # batch to avoid rate limiting
  n <- length(reqs)
  resps <- vector("list", n)

  batches <- split(seq_len(n), ceiling(seq_len(n) / batch_size))

  if (!is.null(msg)) {
    format <- sprintf("%s [:bar] :current/:total", msg)
    pb <- pb(n, format = format)
  }

  # set to false during mocking capture
  mocking <- isTRUE(Sys.getenv("MOCK_CAPTURE") == "TRUE")
  if (!mocking) {
    for (b in seq_along(batches)) {
      idx <- batches[[b]]
      valid_idx <- !sapply(reqs[idx], is.null) # skip errors

      # sequential rather than parallel: req_perform_parallel does not honour
      # req_throttle, so parallel bursts exceed the API rate limit and get 429s.
      # req_perform_sequential respects the throttle, keeping us under the limit.
      resps[idx][valid_idx] <- httr2::req_perform_sequential(
        reqs[idx][valid_idx],
        on_error = "continue",
        progress = FALSE
      )
      if (!is.null(msg)) { pb$tick(length(idx)) }

      # courtesy delay BETWEEN batches only. Sleeping after the final (or
      # only) batch paced nothing -- no further request follows it from here
      # -- and cost every single-URL caller (each *_info() record lookup goes
      # through this one URL at a time) a flat extra `delay` (0.5 s) per
      # record (found in a 2026-10-13 survey of request costs). The gap
      # between batches stays, since it is the only pacing an unthrottled
      # host gets (Figshare's docs ask for no more than 1 request/second).
      if (b < length(batches)) Sys.sleep(delay)
    }
  } else { # non-parallel for mocking - workaround
    for (idx in seq_along(reqs)) {
      if (is.null(reqs[[idx]])) next # skip errors

      resps[[idx]] <- httr2::req_perform(
        reqs[[idx]]
      )
      if (!is.null(msg)) { pb$tick(1) }

      # courtesy delay between requests, not after the last one (see above)
      if (idx < length(reqs)) Sys.sleep(delay)
    }
  }

  # req_error(is_error = \(resp) FALSE) above suppresses httr2's usual error
  # on a bad HTTP STATUS, so a real response always comes back for those.
  # A connection-level failure (timeout, DNS, dropped connection) is a
  # different thing entirely: req_perform_sequential's on_error = "continue"
  # still returns one, but as an httr2_failure condition object, not a
  # response -- every caller across archive-*.R checks is.null(resp) before
  # calling httr2::resp_status(resp), which crashes ("resp must be an HTTP
  # response object") when given an httr2_failure instead. Normalizing that
  # to NULL here, once, means every existing is.null(resp) check across all
  # ~10 callers already does the right thing without each needing its own
  # is_response() guard.
  resps <- lapply(resps, \(r) if (is.null(r) || inherits(r, "httr2_response")) r else NULL)

  resps
}




#' Set or get email
#'
#' Get or set the contact email metacheck sends with requests to external
#' APIs (e.g. Crossref's polite pool), so a host that needs to reach you
#' about your usage can do so. Call with no argument to read the current
#' value; call with a valid email address to set it for the rest of the
#' session. Defaults to `"metacheck@scienceverse.org"` when never set.
#'
#' @param email if a string, sets the email
#'
#' @returns the current option value (character)
#' @export
#'
#' @examples
#' email()
email <- function(email = NULL) {
  if (is.null(email)) {
    email <- getOption("metacheck.email") %||% "metacheck@scienceverse.org"
    return(email)
  } else if (is.character(email) && grepl(".+@.+\\..+$", email)) {
    options(metacheck.email = email)
    invisible(getOption("metacheck.email"))
  } else {
    stop("Set email with a valid email address")
  }
}



#' Sanitize File Path
#'
#' Make sure user-input file names are not problematic.
#'
#' @param path the path to sanitize (can be a vector of paths)
#' @param replacement the character to replace invalid characters with
#' @param remove_whitespace whether to include whitespace as a problem
#' @param keep_sep whether to keep the path separator /
#'
#' @returns the sanitized vector
#' @export
#'
#' @examples
#' path <- "/My Files/x><y.pdf"
#' path_sanitize(path)
#' path_sanitize(path, replacement = "~")
#' path_sanitize(path, remove_whitespace = FALSE)
#' path_sanitize(path, keep_sep = FALSE)
path_sanitize <- function(path, replacement = "_",
                          remove_whitespace = TRUE,
                          keep_sep = TRUE) {
  # the replacement is escaped where it is searched for: "+" or "(" made the
  # pattern invalid, and "." replaced every character
  rep_esc <- .regex_escape(replacement)
  rep_plus <- paste0("(", rep_esc, ")+")
  invalid <- '[\\:*?"<>|]'
  sep <- ifelse(keep_sep, rep_esc, "\\/")
  ws <- ifelse(remove_whitespace, "\\s", rep_esc)

  path |>
    trimws() |>
    gsub("[[:cntrl:]]", "", x = _) |>      # remove control chars
    gsub(invalid, replacement, x = _) |>   # replace invalid chars
    gsub(sep, replacement, x = _) |>       # replace sep
    gsub(ws, replacement, x = _) |>        # replace whitespace
    gsub(rep_plus, replacement, x = _) |>  # condense replacements
    trimws()                               # trim spaces
}



# bind_rows <- function(..., .id = NULL) {
#   # try to bind and try to fix if error
#   df <- tryCatch(
#     dplyr::bind_rows(..., .id = .id),
#     error = \(e) {}
#   )
#
#   if (!is.null(df)) return(df)
#
#   dfs <- list(...)
#
#   if (length(dfs > 2)) stop("Data frames are imcompatible for binding.")
#   x <- dfs[[1]]
#   y <- dfs[[2]]
#
#   # find data types for all shared columns
#   x_types <- flatten(x) |> sapply(typeof)
#   y_types <- flatten(y) |> sapply(typeof)
#   share <- intersect(names(x_types), names(y_types))
#   mismatch <- x_types[share] != y_types[share]
#
#   find_var <- function(df, flat_name) {
#     path <- strsplit(flat_name, "\\.")[[1]]
#     Reduce(function(acc, name) acc[[name]], path, init = df)
#   }
#
#   change_type <- function(df, flat_name, type) {
#     fname <- paste0("as.", type)
#     if (!exists(fname, mode = "function")) {
#       warning(type)
#       return(df)
#     }
#     f <- get(fname, mode = "function")
#
#     new_var <- find_var(df, flat_name) |> f()
#
#     path <- strsplit(flat_name, "\\.")[[1]]
#
#     if (length(path) == 1) {
#       df[[path[[1]]]] <- new_var
#     } else if (length(path) == 2) {
#       df[[path[[1]]]][[path[[2]]]] <- new_var
#     } else if (length(path) == 3) {
#       df[[path[[1]]]][[path[[2]]]][[path[[3]]]] <- new_var
#     } else if (length(path) == 4) {
#       df[[path[[1]]]][[path[[2]]]][[path[[3]]]][[path[[4]]]] <- new_var
#     } else if (length(path) == 5) {
#       df[[path[[1]]]][[path[[2]]]][[path[[3]]]][[path[[4]]]][[path[[5]]]] <- new_var
#     } else {
#       warning("Path too long:", length(path))
#     }
#
#     df
#   }
#
#   for (flat_name in names(mismatch[mismatch])) {
#     #flat_name <- names(mismatch[mismatch])[[1]]
#     x_var <- find_var(x, flat_name)
#     y_var <- find_var(y, flat_name)
#     newtype <- typeof(c(x_var, y_var))
#
#     x <- change_type(x, flat_name, newtype)
#     y <- change_type(y, flat_name, newtype)
#   }
#
#   dplyr::bind_rows(x, y, .id = .id)
# }

# Conservative maximum ABSOLUTE path length metacheck will write to. Windows'
# classic MAX_PATH is 260; long-path support is unreliable to detect, so we keep
# a safe margin. On other platforms the effective limit is far higher (per-
# component 255), so we only guard the total on Windows but still cap absurd
# single components everywhere.
# For each of `paths` (files on disk), the size a Git LFS pointer states (-1
# when it states none), or NA when the file is no such pointer. A repository that keeps a file in Git
# LFS holds a small text file in its place ("version
# https://git-lfs.github.com/spec/v1", "oid sha256:...", "size 734003200"),
# and so do GitHub's archives and a Zenodo copy made from one: the file itself
# was never deposited. reproducibility_check, data_check and code_check tell
# such a pointer from the file it stands for (#568, #700).
.lfs_pointer_size <- function(paths) {
  out <- rep(NA_real_, length(paths))
  ok <- !is.na(paths) & file.exists(paths %||% "")
  size <- rep(NA_real_, length(paths))
  size[ok] <- file.size(paths[ok])
  for (i in which(ok & !is.na(size) & size < 1024)) {
    l <- tryCatch(.utf8_lines(readLines(paths[[i]], n = 3, warn = FALSE)),
                  error = function(e) character(0))
    if (!length(l) || !startsWith(l[1], "version https://git-lfs.github.com/spec/")) next
    s <- suppressWarnings(as.numeric(sub("^size ", "", grep("^size [0-9]+$", l, value = TRUE)[1])))
    # a pointer that states no size is still a pointer
    out[i] <- if (is.na(s)) -1 else s
  }
  out
}

# The report section and summary sentence for files that are Git LFS pointers
# (.lfs_pointer_size()), for data_check and code_check: `names` are the files'
# paths in the repository, `sizes` the sizes their pointers state. Returns
# list(report, summary), NULL when there are none.
.lfs_pointer_text <- function(names, sizes) {
  none <- list(report = NULL, summary = NULL)
  if (!length(names)) return(none)
  n <- length(names)
  stated <- ifelse(is.na(sizes) | sizes < 0, "",
                   sprintf(" (the file itself is %s)", vapply(sizes, .cap_size_str, "")))
  sent <- sprintf(paste0("%d file%s %s a Git LFS pointer: the repository holds a small text file ",
                         "in place of the file itself, which was not deposited, so the checks did not see %s"),
                  n, plural(n), plural(n, "is", "are"), plural(n, "it", "them"))
  list(report = c("#### Files kept in Git LFS", paste0(sent, ":"), "",
                  sprintf("- `%s`%s", names, stated)),
       summary = paste0(sent, "."))
}

.max_path_chars <- if (.Platform$OS.type == "windows") 250L else 4000L
.max_component_chars <- 255L    # per-directory / filename limit on all platforms

# Make the parts of a path usable on every operating system. A name that is fine
# on one can stop a run on another: a colon or * in a deposit's folder or file
# name cannot be written on Windows, which also drops a final dot or space and
# reserves names like CON and NUL. The same change is made on every system, so a
# result does not depend on the computer it came from. "." and ".." are left for
# the caller, which refuses a path that leaves its folder.
.portable_name <- function(x) {
  bad_enc <- !is.na(x) & !validEnc(x)
  x[bad_enc] <- iconv(x[bad_enc], "latin1", "UTF-8")
  dots <- x %in% c(".", "..")
  out <- gsub("[<>:\"|?*[:cntrl:]]", "_", x)
  out[!dots] <- sub("[. ]+$", "", out[!dots])
  reserved <- grepl("^(con|prn|aux|nul|com[1-9]|lpt[1-9])([.].*)?$", out, ignore.case = TRUE)
  out[reserved] <- paste0("_", out[reserved])
  # a name of only dots or spaces has nothing left
  out[!dots & !is.na(x) & nzchar(x) & !nzchar(out)] <- "_"
  out
}

# .portable_name() for each part of relative paths; NA stays NA.
.portable_path <- function(path) {
  vapply(path, function(p) {
    if (is.na(p)) return(NA_character_)
    paste(.portable_name(strsplit(gsub("\\\\", "/", p), "/", fixed = TRUE)[[1]]), collapse = "/")
  }, character(1), USE.NAMES = FALSE)
}

# Make a path safe to write: if its ABSOLUTE form (or any single component)
# exceeds the filesystem limit, shorten the over-long component(s) by truncating
# and appending a short hash of the original, so the result stays unique and
# collisions between two long names cannot happen. Warns once per shortened path,
# naming the original so the change is visible. Directories/filename are shortened
# but the parent structure is preserved; the extension is kept on the leaf.
#
# Returns the (possibly shortened) path. Callers should use the RETURNED path for
# both dir.create and the write, and record it as the file's location, so the
# on-disk name and the recorded name always agree.
#
# `root`, when given, is a folder whose names are kept (a repository's
# download folder): only the part of the path below it is shortened, unless
# that is not enough.
.safe_write_path <- function(path, root = NULL) {
  if (is.null(path) || length(path) != 1 || is.na(path) || !nzchar(path))
    return(path)

  # Short deterministic hash (dependency-free), 8 hex chars, so two different
  # long names never collide after truncation. A polynomial rolling hash kept in
  # double precision (exact for integers < 2^53), reduced modulo a large prime so
  # it never overflows R's numeric range.
  short_hash <- function(s) {
    b <- as.numeric(charToRaw(s))
    m <- 2147483647                       # 2^31 - 1 (Mersenne prime)
    h <- 0
    for (x in b) h <- (h * 131 + x) %% m
    sprintf("%08x", as.integer(h))
  }

  shorten_component <- function(comp, budget) {
    # budget = max chars allowed for this component. Keep an extension on files.
    if (nchar(comp) <= budget) return(comp)
    ext <- sub("^.*(\\.[A-Za-z0-9]{1,8})$", "\\1", comp)
    if (identical(ext, comp)) ext <- ""            # no extension
    h <- paste0("-", short_hash(comp))
    keep <- max(1L, budget - nchar(h) - nchar(ext))
    paste0(substr(comp, 1, keep), h, ext)
  }

  parts <- strsplit(path, "[/\\\\]")[[1]]
  # the drive of an absolute Windows path keeps its colon
  is_drive <- seq_along(parts) == 1L & grepl("^[A-Za-z]:$", parts)
  parts[!is_drive] <- .portable_name(parts[!is_drive])
  changed <- FALSE

  # Per-component cap first (cheap, platform-wide): shorten any single directory
  # or filename that is itself too long.
  parts <- vapply(parts, function(p) {
    if (nzchar(p) && nchar(p) > .max_component_chars) { changed <<- TRUE
      shorten_component(p, .max_component_chars) } else p
  }, character(1), USE.NAMES = FALSE)

  # Total absolute-length cap. When the absolute path is over the limit, shorten
  # over-long components (directory or leaf) — several deep components can each
  # contribute (the scale case has a long directory AND a long filename). We cap
  # every component longer than `long_comp` first, then, if still over, keep
  # tightening the longest one. A floor keeps a component from collapsing below a
  # usable stub+hash.
  long_comp <- 40L
  min_comp  <- 16L
  abs_len <- function() tryCatch(
    nchar(normalizePath(paste(parts, collapse = "/"), winslash = "/", mustWork = FALSE)),
    error = function(e) nchar(paste(parts, collapse = "/")))
  # The folders of `root` are kept as they are, when the path lies below it:
  # a repository's folder shortened like any other put the files taken out of
  # its archives in a second folder beside it (github.com_Lakens_metacheck-dow-
  # 2eda7281 next to github.com_Lakens_metacheck-download-test), where the
  # repository's download budget, which counts its own folder, did not see
  # them (#699). Only when the path cannot be made short enough below `root`
  # are the folders of `root` shortened as well.
  n_fixed <- 0L
  if (!is.null(root) && length(root) == 1 && !is.na(root) && nzchar(root)) {
    rp <- strsplit(root, "[/\\\\]")[[1]]
    rp_drive <- seq_along(rp) == 1L & grepl("^[A-Za-z]:$", rp)
    rp[!rp_drive] <- .portable_name(rp[!rp_drive])
    if (length(rp) < length(parts) && identical(parts[seq_along(rp)], rp))
      n_fixed <- length(rp)
  }
  shorten <- function(free) {
    for (j in which(free)) {
      if (nchar(parts[j]) > long_comp) {
        parts[j] <<- shorten_component(parts[j], long_comp); changed <<- TRUE
      }
    }
    # Still over (very deep tree of moderate components): tighten the longest.
    while (abs_len() > .max_path_chars && any(free)) {
      j <- which(free)[which.max(nchar(parts[free]))]
      if (nchar(parts[j]) <= min_comp) break
      parts[j] <<- shorten_component(parts[j], nchar(parts[j]) - 1L)
      changed <<- TRUE
    }
  }
  if (abs_len() > .max_path_chars) {
    shorten(seq_along(parts) > n_fixed)
    if (abs_len() > .max_path_chars && n_fixed > 0L) shorten(rep(TRUE, length(parts)))
  }
  new_path <- paste(parts, collapse = "/")

  still_over <- abs_len() > .max_path_chars
  if (still_over) {
    # Could not get under the limit (e.g. a very deeply nested tree of moderate
    # names). Warn strongly — the write may fail — so the cause is not a cryptic
    # "cannot open file" error. Callers keep the shortened path (best effort).
    warning("Path is still too long after shortening and the write may fail: ",
            new_path, " (absolute length ", abs_len(), " > ", .max_path_chars,
            "). This usually means a very deeply nested output/repo tree; ",
            "use a shorter output directory or a path outside OneDrive.",
            call. = FALSE)
  } else if (changed) {
    warning("Path too long for the filesystem; shortened it (a hash keeps it ",
            "unique). Original: ", path, " -> ", new_path,
            ". Deeply nested repos or very long names on OneDrive/Windows hit ",
            "the ~260-character limit.", call. = FALSE)
  }
  new_path
}

# Why an R package cannot be used on this computer, or NA when it loads. A
# package can be installed and still not load: a copy of stringi built for
# Ubuntu 22.04 needs libicui18n.so.70, which Ubuntu 24.04 does not have, so
# every call to it failed while installed.packages() listed it (#620).
# require() and requireNamespace() return FALSE in both cases, which made
# "is not installed" the message for both.
.pkg_problem <- function(pkg) {
  err <- tryCatch({ loadNamespace(pkg); NULL },
                  error = function(e) conditionMessage(e))
  if (is.null(err)) return(NA_character_)
  where <- find.package(pkg, quiet = TRUE)
  if (!length(where)) return(sprintf("the R package '%s' is not installed", pkg))
  err <- trimws(gsub("\\s+", " ", err))
  if (nchar(err) > 300) err <- paste0(substr(err, 1, 299), intToUtf8(8230L))   # an ellipsis
  # a compiled part that does not load: built for another system
  hint <- if (grepl("shared object|dyn\\.load|DLL", err))
    "; it was probably built for another version of the operating system, and installing it again from source may fix this"
  else "; installing it again may fix this"
  sprintf("the R package '%s' is installed (in %s) but cannot be loaded on this computer: %s%s",
          pkg, dirname(where[[1]]), err, hint)
}

# A module names a package in its @import or @importFrom line as "pkg", or as
# "owner/pkg" for a package only on GitHub (#223); this is the package's name
.pkg_name <- function(x) sub("^.*/", "", x)

# How to install a package named "owner/pkg" that is not installed, to add to
# .pkg_problem()'s message; "" for any other package
.pkg_github_hint <- function(x) {
  if (!grepl("/", x) || nzchar(system.file(package = .pkg_name(x)))) return("")
  sprintf("; install it from GitHub with remotes::install_github(\"%s\")", x)
}

# A text made safe to paste into a regular expression: a backslash is put
# before every character that has a meaning there, so the text matches only
# itself. Folder paths, package names and DOIs routinely hold "." and "(".
.regex_escape <- function(x) gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", x)
