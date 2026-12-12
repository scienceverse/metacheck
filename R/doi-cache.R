# Optional persistent on-disk + in-memory cache for scholarly DOI metadata
# records (Crossref, OpenAlex, DataCite).
#
# Opt-in via `options(metacheck.doi.cache = TRUE)` (default FALSE so runs and
# CRAN checks never write unexpected files). Stored under
# `.metacheck_doi_cache` inside `.metacheck_cache_root()` (overrideable via
# `options(metacheck.doi_cache.dir = ...)` or `options(metacheck.cache.dir = ...)`),
# using atomic temp-file writes (.cache_rds_put()). Only successful metadata
# records are cached (never 404s or network errors).

.doi_cache_mem <- new.env(parent = emptyenv())
.DOI_CACHE_DEFAULT_TTL <- 30 * 24 * 3600
.DOI_CACHE_MEM_MAX <- 4096L

.doi_cache_enabled <- function() {
  isTRUE(getOption("metacheck.doi.cache", FALSE))
}

.doi_cache_dir <- function() {
  .metacheck_cache_subdir(
    ".metacheck_doi_cache",
    override = getOption("metacheck.doi_cache.dir")
  )
}

.doi_cache_ttl <- function() {
  val <- suppressWarnings(as.numeric(getOption("metacheck.doi.cache_ttl", .DOI_CACHE_DEFAULT_TTL)))
  if (length(val) != 1L || is.na(val) || !is.finite(val)) return(.DOI_CACHE_DEFAULT_TTL)
  max(0, val)
}

.doi_cache_key <- function(service, doi_lower) {
  raw_key <- paste0(service, "\r", doi_lower)
  # Base64url-safe filename key (base64enc is in Imports; R >= 4.3 safe)
  b64 <- base64enc::base64encode(charToRaw(raw_key))
  b64 <- gsub("+", "-", b64, fixed = TRUE)
  b64 <- gsub("/", "_", b64, fixed = TRUE)
  b64 <- gsub("=+$", "", b64)
  if (nchar(b64) > 120L) {
    # Deterministic 64-bit-ish folding suffix so very long DOIs stay short
    bytes <- as.integer(charToRaw(raw_key))
    h1 <- 2166136261
    h2 <- 5381
    for (b in bytes) {
      h1 <- (h1 * 16777619 + b) %% 4294967296
      h2 <- (h2 * 33 + b) %% 4294967296
    }
    b64 <- sprintf("%s_%08x%08x", substr(b64, 1L, 80L), as.integer(h1 %% 2147483647), as.integer(h2 %% 2147483647))
  }
  paste0(service, "_", b64)
}

.doi_cache_path <- function(service, doi_lower) {
  file.path(.doi_cache_dir(), paste0(.doi_cache_key(service, doi_lower), ".rds"))
}

.doi_cache_get <- function(service, doi_lower, required_fields = NULL) {
  if (!.doi_cache_enabled()) return(NULL)
  if (!is.character(doi_lower) || length(doi_lower) != 1L || is.na(doi_lower) || !nzchar(doi_lower)) {
    return(NULL)
  }
  ttl <- .doi_cache_ttl()
  now <- as.numeric(Sys.time())
  mkey <- paste0(service, "\r", doi_lower)

  entry <- NULL
  if (exists(mkey, envir = .doi_cache_mem, inherits = FALSE)) {
    cand <- get(mkey, envir = .doi_cache_mem, inherits = FALSE)
    ts <- cand$ts %||% 0
    if (ttl == 0 || (now - ts) <= ttl) {
      entry <- cand
    } else {
      rm(list = mkey, envir = .doi_cache_mem)
    }
  }

  if (is.null(entry)) {
    cand <- .cache_rds_get(.doi_cache_path(service, doi_lower))
    if (!is.list(cand) || is.null(cand$item)) return(NULL)
    ts <- as.numeric(cand$ts %||% 0)
    if (ttl > 0 && (now - ts) > ttl) return(NULL)
    entry <- cand
    if (length(ls(.doi_cache_mem, all.names = TRUE)) >= .DOI_CACHE_MEM_MAX) {
      rm(list = ls(.doi_cache_mem, all.names = TRUE), envir = .doi_cache_mem)
    }
    assign(mkey, entry, envir = .doi_cache_mem)
  }

  if (!is.null(entry$fields)) {
    if (is.null(required_fields) || !all(required_fields %in% entry$fields)) {
      return(NULL)
    }
  }
  entry$item
}

.doi_cache_put <- function(service, doi_lower, item, fields = NULL) {
  if (!.doi_cache_enabled() || is.null(item)) return(invisible(NULL))
  if (!is.character(doi_lower) || length(doi_lower) != 1L || is.na(doi_lower) || !nzchar(doi_lower)) {
    return(invisible(NULL))
  }
  entry <- list(
    ts = as.numeric(Sys.time()),
    fields = if (is.null(fields)) NULL else as.character(fields),
    item = item
  )
  mkey <- paste0(service, "\r", doi_lower)
  if (length(ls(.doi_cache_mem, all.names = TRUE)) >= .DOI_CACHE_MEM_MAX) {
    rm(list = ls(.doi_cache_mem, all.names = TRUE), envir = .doi_cache_mem)
  }
  assign(mkey, entry, envir = .doi_cache_mem)
  .cache_rds_put(.doi_cache_path(service, doi_lower), entry)
  invisible(NULL)
}

.doi_cache_clear <- function() {
  rm(list = ls(.doi_cache_mem, all.names = TRUE), envir = .doi_cache_mem)
  .cache_rds_clear(.doi_cache_dir())
}
