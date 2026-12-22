#' Choose the downloaded files to store
#'
#' Which files of a folder of downloads are needed to run metacheck's checks
#' on them again without downloading anything: the files a check downloads,
#' and the files the code reads. The folder is metacheck's session folder of
#' downloads (`getOption("metacheck.repo_cache.session_dir")`) or the
#' downloaded-repository cache (see [repo_cache_dir()]), with a folder per
#' repository. Left out are:
#'
#' * images, sound, video and documents that the code does not name, other
#'   than readmes and codebooks. They come with a repository that is
#'   downloaded as one archive (GitHub, GitLab, Dryad, a GitHub repository
#'   connected to an OSF project) or with an archive in a repository; from a
#'   host that sends files one by one they are downloaded only when the code
#'   names them. A name in a call that saves a file does not count, as the
#'   code makes that file itself (`ggsave("Figure1.png")`).
#' * files a program adds (macOS's `__MACOSX` copies, `.DS_Store`, version
#'   control) and installed software (`node_modules`, `site-packages`,
#'   `renv/library` and similar folders), which no check reads, as
#'   [repo_archive_pack()] leaves them out.
#' * the whole copy of an archive in `.archive_members/` when the files
#'   unpacked from it are there (`.archive_members/<name>.contents/`): a later
#'   run uses the unpacked files and does not need the copy.
#' * the files unpacked into `<archive>.contents/` from an archive that is
#'   there itself: a later run unpacks the archive again, where without it the
#'   archive would be downloaded again.
#'
#' Nothing is removed: the function only says which files to store.
#'
#' @param dir a folder of downloads
#'
#' @returns a data frame with one row per file: `path` (relative to `dir`),
#'   `size` (bytes), `store` (`TRUE` for a file to store) and `reason` (why a
#'   file is left out; `NA` for a file to store)
#' @seealso [repo_archive_pack()], which stores one repository folder in a
#'   compact archive by rules of its own
#' @export
#' @examples
#' dir <- file.path(tempdir(), "downloads")
#' dir.create(file.path(dir, "osf.io_abcde", "figures"), recursive = TRUE)
#' writeLines('d <- read.csv("data.csv")\nggsave("figures/fig1.png")',
#'            file.path(dir, "osf.io_abcde", "analysis.R"))
#' writeLines("x,y\n1,2", file.path(dir, "osf.io_abcde", "data.csv"))
#' file.create(file.path(dir, "osf.io_abcde", "figures", "fig1.png"))
#' repo_files_to_store(dir)
#' unlink(dir, recursive = TRUE)
repo_files_to_store <- function(dir) {
  if (!is.character(dir) || length(dir) != 1 || !dir.exists(dir))
    stop("`dir` must be a folder", call. = FALSE)
  path <- list.files(dir, recursive = TRUE, all.files = TRUE, no.. = TRUE)
  out <- data.frame(path = path, size = file.size(file.path(dir, path)), store = rep(TRUE, length(path)),
                    reason = rep(NA_character_, length(path)))
  if (!nrow(out)) return(out)
  leave <- function(rows, why) {
    rows <- rows & out$store
    out$store[rows] <<- FALSE
    out$reason[rows] <<- why
  }

  # an archive and the folder of the files unpacked from it
  unpacked <- list.dirs(dir, full.names = FALSE, recursive = TRUE)
  unpacked <- unpacked[grepl("[.]contents$", unpacked)]
  archive <- sub("[.]contents$", "", unpacked)
  both <- archive %in% path
  copy <- both & basename(dirname(archive)) == ".archive_members"
  leave(path %in% archive[copy], "a copy of an archive whose unpacked files are stored")
  for (u in unpacked[both & !copy])
    leave(startsWith(path, paste0(u, "/")), "unpacked from an archive that is stored")

  kind <- .useless_file_kind(path)
  junk <- out$store & !is.na(kind)
  out$store[junk] <- FALSE
  out$reason[junk] <- paste0("not for a repository (", kind[junk], ")")
  leave(.in_installed_software_folder(path), "installed software (a folder such as node_modules)")

  # (not basename(), which turns a leading "~" into the home folder)
  name <- sub("^.*/", "", path)
  media <- out$store & grepl(.media_file_re, name, ignore.case = TRUE) &
    !.data_doc_role(name) %in% c("readme", "codebook")
  if (any(media)) {
    # the code of all files, those of a stored archive's unpacked folder too
    is_code <- !is.na(code_lang(name)) & is.na(kind) & !.in_installed_software_folder(path)
    code <- unlist(lapply(file.path(dir, path[is_code]), function(f)
      tryCatch(suppressWarnings(code_read(f)), error = function(e) character(0))))
    read <- logical(length(path))
    read[media] <- .repro_code_names(name[media], code)
    leave(media & !read, "image, sound, video or document the code does not read")
  }
  out
}
