# The parts of an RO-Crate (ro-crate-metadata.json): what each source of
# information gave for it, kept apart in one file, so that the crate can be
# written again when one part changes without making the others again.
#
# A crate is written from several sources that take very different amounts of
# time: the checks that read every data file (repo_check, data_check,
# codebook_check), the list of files with their hashes, and what is known
# from elsewhere (the paper, the addresses of the files, the licences). Kept
# as parts, a change to the paper's references, or to how the crate is laid
# out, needs only a new writing of the crate, in seconds and without the
# files; a change to a check needs that check again and nothing else.
#
# The parts are a list with
#   format   the layout of this list (1)
#   name     the name of what the crate describes (a repository folder)
#   parts    a named list, one entry per part: its `value`, the version of
#            metacheck that made it (`metacheck`) and when (`made`)
# and are stored as one .rds file. Which parts there are, and what each
# holds, is decided by the function that writes the crate from them (for a
# repository folder: .repo_metadata_from_parts() in repo-file-metadata.R). A
# new kind of information is a new part: the parts a function does not know
# are kept as they are.

# New, empty parts for the crate of `name`.
.rocrate_parts_new <- function(name = NULL) {
  list(format = 1L, name = name, parts = list())
}

# The parts stored in the file `path`; NULL when there is no such file or it
# does not hold parts.
.rocrate_parts_read <- function(path) {
  if (is.null(path) || !file.exists(path)) return(NULL)
  parts <- tryCatch(readRDS(path), error = function(e) NULL)
  if (!is.list(parts) || !is.list(parts$parts)) return(NULL)
  parts
}

# Store the parts in the file `path`. They are written to a file beside it
# first, so that a run that stops while writing leaves the earlier file whole.
.rocrate_parts_save <- function(parts, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- paste0(path, ".tmp")
  saveRDS(parts, tmp)
  if (!suppressWarnings(file.rename(tmp, path))) {
    file.copy(tmp, path, overwrite = TRUE)
    unlink(tmp)
  }
  invisible(path)
}

# Give the part `name` the value `value`, noting the version of metacheck
# and the time. A `value` of NULL removes the part.
.rocrate_part_set <- function(parts, name, value) {
  if (is.null(value)) {
    parts$parts[[name]] <- NULL
    return(parts)
  }
  parts$parts[[name]] <- list(value = value,
                              metacheck = as.character(utils::packageVersion("metacheck")),
                              made = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"))
  parts
}

# The value of the part `name`; NULL when the parts do not have it.
.rocrate_part <- function(parts, name) {
  parts$parts[[name]]$value
}

# Which parts there are: one row per part, with the version of metacheck
# that made it and when. With this, a later run can decide which parts are
# older than the change it wants to apply.
.rocrate_parts_info <- function(parts) {
  names <- names(parts$parts) %||% character(0)
  field <- function(f) vapply(names, function(n) as.character(parts$parts[[n]][[f]] %||% NA_character_),
                              character(1), USE.NAMES = FALSE)
  data.frame(part = names, metacheck = field("metacheck"), made = field("made"))
}
