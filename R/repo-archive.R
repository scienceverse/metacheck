# A compact archive of the downloaded-repository file cache (see
# repo-download.R). The cache keeps every file as it was downloaded, which is
# what the modules read but takes far more space than the data needs: on a
# cache of 168 GB, files that are not data or code, archives kept beside their
# own unpacked contents, and text stored without compression made up most of it.
# The archive holds each data or code file once: an archive file (.zip, tar) is
# unpacked and its files are stored, never the archive itself. A .7z or .rar
# file is unpacked (with the optional package 'archive') only when it holds
# files that are not stored, such as pictures; else it is stored whole, because
# it is already compressed about as strongly as a block of this archive.
#
# An archive of one repository is a folder with
#   contents.tsv     one row per file of the repository: its path, size, SHA-256
#                    hash and class, whether it is stored, and where
#   block_0001.zst.. the stored files, written one after another and compressed
#                    together with zstd (through the 'archive' package, on every
#                    core; .xz when compressed with base R's xz, the only form
#                    before 0.5.2.9, see #775), so that small and similar files
#                    share a compression stream
#   ro-crate-metadata.json  (optional) a description of every file and of the
#                    variables in the data tables, see repo-file-metadata.R
# With compression = "xz" only base R is used (xz and gzip are built in), so
# such an archive can be made and restored on any computer with R; a zstd
# archive needs the 'archive' package.
#
# A file is stored in one of these forms (column `form`):
#   plain          its bytes as they are
#   gzip           a gzip-wrapped file (.rds, .RData, .rda, .gz) stored without
#                  its wrapping. Only used when wrapping the content again in R
#                  gives back the original file byte for byte, which is checked
#                  for every file before it is stored this way.
#   gzip-content   (only with rewrap = "content") a gzip-wrapped file that R
#                  cannot wrap identically. Its content is stored and restored
#                  byte for byte; the restored file differs in the bytes of its
#                  wrapping only.
#   tif-content    (only with rewrap = "content", and when the sf package is
#                  installed) a .tif grid of measurements stored without the
#                  compression inside it, as GDAL copies it. The restored file
#                  holds the same cell values and description; with sf its
#                  compression is put back, without sf it is a valid .tif that
#                  takes more space than the original.
#   mat-content    (only with rewrap = "content") a MATLAB .mat file stored
#                  with its variables decompressed. The restored file holds the
#                  same variables, compressed again by R.

# File extensions that are images, sound or video. These are never stored.
# .tif/.tiff is decided per file by .tif_is_map_grid(): a grid of measurements
# with coordinates is data, a picture is not.
.archive_media_ext <- c(
  "png", "jpg", "jpeg", "gif", "bmp", "svg", "eps", "ps", "ico", "webp", "heic",
  "nef", "cr2", "arw", "dng", "raw", "psd", "ai",
  "wav", "mp3", "flac", "ogg", "m4a", "aac", "wma", "aif", "aiff",
  "mp4", "avi", "mov", "mkv", "wmv", "webm", "m4v", "mpg", "mpeg")

# The types of metacheck::file_types that are a picture, sound, video, font or
# 3D model. A file of the class "materials" (data_classify_files()) with one
# of these types is not stored.
.archive_media_types <- c("image", "audio", "video", "font", "3D")

# Whether a file is left out because of what it is: a file of the class
# "materials" that is a picture, sound, video, font or 3D model. Every other
# file is stored. The whole class "materials" was left out before, and with it
# files that code needs to run: settings files a script reads (phyluce.conf,
# c3p0.properties, .env), compiled modules it loads (.pyd, .so, .dll, .jar,
# .mexw64), makefile parts, and the .gitkeep that is the only file of a folder
# the scripts write their results to. "unknown" is stored because it holds
# data in formats the classifier has no rule for (.lfmm, .img, .nexus).
.archive_left_out <- function(path, type) {
  ft <- metacheck::file_types$type[match(tolower(tools::file_ext(path)), metacheck::file_types$ext)]
  type %in% "materials" & ft %in% .archive_media_types
}

# The tags of the first image directory of a .tif file, as a numeric vector
# named by tag number. A value is given for a tag that holds one short or long
# whole number (such as 259, the compression); the others are NA. NULL when
# `path` is not a TIFF file or cannot be read. Reads the directory only.
.tif_directory <- function(path) {
  tryCatch({
    con <- file(path, "rb")
    on.exit(close(con), add = TRUE)
    head <- readBin(con, "raw", 16)
    if (length(head) < 8) return(NULL)
    little <- if (identical(head[1:2], charToRaw("II"))) TRUE
              else if (identical(head[1:2], charToRaw("MM"))) FALSE else return(NULL)
    int <- function(x) {
      x <- as.numeric(as.integer(if (little) x else rev(x)))
      sum(x * 256^(seq_along(x) - 1))
    }
    magic <- int(head[3:4])
    if (magic == 42) {
      seek(con, int(head[5:8]))
      n <- int(readBin(con, "raw", 2))
      entry <- 12
    } else if (magic == 43 && length(head) >= 16) {
      seek(con, int(head[9:16]))
      n <- int(readBin(con, "raw", 8))
      entry <- 20
    } else return(NULL)
    if (is.na(n) || n < 1 || n > 4096) return(NULL)
    dir <- readBin(con, "raw", n * entry)
    n <- length(dir) %/% entry
    at <- entry - if (entry == 12) 4 else 8   # where the value of an entry starts
    out <- vapply(seq_len(n), function(i) {
      e <- dir[(i - 1) * entry + seq_len(entry)]
      type <- int(e[3:4])
      c(int(e[1:2]), if (type == 3) int(e[at + 1:2]) else if (type == 4) int(e[at + 1:4]) else NA_real_)
    }, numeric(2))
    stats::setNames(out[2, ], out[1, ])
  }, error = function(e) NULL, warning = function(w) NULL)
}

# Whether a .tif file is a grid of measurements with coordinates (a GeoTIFF or
# a file written by GDAL) and not a picture: its first image directory has one
# of the tags that place the grid on a map (33550 pixel scale, 33922 tie
# points, 34264 transformation, 34735 GeoKey directory) or GDAL's own tags
# (42112 metadata, 42113 no-data value).
.tif_is_map_grid <- function(path) {
  tags <- .tif_directory(path)
  any(names(tags) %in% c("33550", "33922", "34264", "34735", "42112", "42113"))
}

# The compression inside a .tif file that can be taken off and put back
# without loss, as GDAL names it, or NA: for a file without compression, with
# a compression that loses detail (JPEG), or with one not known here.
.tif_compression <- function(path) {
  tags <- .tif_directory(path)
  code <- as.character(tags[["259"]] %||% NA)
  unname(c("5" = "LZW", "8" = "DEFLATE", "32946" = "DEFLATE", "32773" = "PACKBITS",
           "50000" = "ZSTD", "34925" = "LZMA")[code])
}

# SHA-256 hash of the cell values of a grid file: GDAL writes them, as they
# are stored and without their description, to a plain binary file (the ENVI
# format), which is hashed. NA when GDAL cannot do that. Needs the sf package.
.tif_values_hash <- function(path, tmp_dir = tempdir()) {
  raw <- tempfile("values_", tmpdir = tmp_dir)
  on.exit(unlink(c(raw, paste0(raw, c(".hdr", ".aux.xml")))), add = TRUE)
  ok <- tryCatch({
    sf::gdal_utils("translate", path, raw, options = c("-of", "ENVI"), quiet = TRUE)
    TRUE
  }, error = function(e) FALSE, warning = function(w) TRUE)
  if (!ok || !file.exists(raw)) return(NA_character_)
  .sha256_file(raw)
}

# What GDAL reports about a grid file, without what differs between two files
# that hold the same grid: the file's name, how its bytes are laid out, and
# the wording of its map projection (compared separately, see
# .tif_same_description()).
.tif_description <- function(path) {
  j <- jsonlite::fromJSON(sf::gdal_utils("info", path, options = "-json", quiet = TRUE),
                          simplifyVector = FALSE)
  wkt <- j$coordinateSystem$wkt
  j$description <- NULL
  j$files <- NULL
  j$stac <- NULL
  j$coordinateSystem$wkt <- NULL
  j$metadata$IMAGE_STRUCTURE <- NULL
  if (!length(j$metadata)) j$metadata <- NULL
  for (i in seq_along(j$bands)) {
    j$bands[[i]]$block <- NULL
    j$bands[[i]]$metadata$IMAGE_STRUCTURE <- NULL
    if (!length(j$bands[[i]]$metadata)) j$bands[[i]]$metadata <- NULL
  }
  list(fields = j, wkt = wkt)
}

# Whether two grid files have the same description: every field GDAL reports,
# and the same map projection (two wordings of one projection count as equal).
.tif_same_description <- function(a, b) {
  x <- .tif_description(a)
  y <- .tif_description(b)
  same_projection <- identical(x$wkt, y$wkt) ||
    (!is.null(x$wkt) && !is.null(y$wkt) && isTRUE(sf::st_crs(x$wkt) == sf::st_crs(y$wkt)))
  same_projection && isTRUE(all.equal(x$fields, y$fields, tolerance = 1e-12))
}

# Take the compression off the grid inside the .tif file `path`: GDAL copies
# the file to `tmp_dir` without compression, which xz then compresses far
# better than the file as it is. Returns NULL when that cannot be done (no sf
# package, no compression to take off, GDAL cannot read the file) or when the
# copy does not hold the same cell values and the same description as the
# original; else a list with `file`, `size`, `compression` (what
# .archive_tif_rewrap() puts back) and `content_hash` (of the cell values).
.archive_tif_unwrap <- function(path, tmp_dir = tempdir()) {
  if (!requireNamespace("sf", quietly = TRUE)) return(NULL)
  compression <- .tif_compression(path)
  if (is.na(compression)) return(NULL)
  tags <- .tif_directory(path)
  predictor <- tags[["317"]] %||% NA
  if (!is.na(predictor) && predictor > 1) compression <- paste0(compression, ";PREDICTOR=", predictor)
  if ("322" %in% names(tags)) compression <- paste0(compression, ";TILED=YES")
  out <- tempfile("grid_", tmpdir = tmp_dir, fileext = ".tif")
  ok <- tryCatch({
    sf::gdal_utils("translate", path, out, quiet = TRUE,
                   options = c("-co", "COMPRESS=NONE", "-co", "BIGTIFF=IF_SAFER",
                               "-co", "COPY_SRC_OVERVIEWS=YES",
                               if (grepl("TILED=YES", compression)) c("-co", "TILED=YES")))
    hash <- .tif_values_hash(path, tmp_dir)
    !is.na(hash) && identical(hash, .tif_values_hash(out, tmp_dir)) &&
      .tif_same_description(path, out) && !file.exists(paste0(out, ".aux.xml"))
  }, error = function(e) FALSE, warning = function(w) FALSE)
  if (!isTRUE(ok)) {
    unlink(c(out, paste0(out, ".aux.xml")))
    return(NULL)
  }
  list(file = out, size = file.size(out), compression = compression, content_hash = hash)
}

# Put the compression `compression` (as .archive_tif_unwrap() recorded it)
# back on the restored .tif file `path`, so that it takes about the space of
# the original. Without the sf package, or when GDAL fails, the file is left
# as it is: a valid .tif without compression. Returns whether it was done.
.archive_tif_rewrap <- function(path, compression, tmp_dir = tempdir()) {
  if (is.na(compression) || !requireNamespace("sf", quietly = TRUE)) return(FALSE)
  parts <- strsplit(compression, ";", fixed = TRUE)[[1]]
  options <- c(paste0("COMPRESS=", parts[1]), parts[-1], "BIGTIFF=IF_SAFER", "COPY_SRC_OVERVIEWS=YES")
  new <- tempfile("grid_", tmpdir = tmp_dir, fileext = ".tif")
  ok <- tryCatch({
    sf::gdal_utils("translate", path, new, options = c(rbind("-co", options)), quiet = TRUE)
    file.exists(new) && file.size(new) > 0
  }, error = function(e) FALSE, warning = function(w) FALSE)
  if (ok) ok <- file.copy(new, path, overwrite = TRUE)
  unlink(new)
  ok
}

# Whether `source` is a 7-Zip or a RAR file, by its first bytes.
.archive_is_7z_rar <- function(source) {
  magic <- tryCatch(readBin(source, "raw", 6), error = function(e) raw(0))
  identical(magic, as.raw(c(0x37, 0x7a, 0xbc, 0xaf, 0x27, 0x1c))) ||
    identical(magic, as.raw(c(0x52, 0x61, 0x72, 0x21, 0x1a, 0x07)))
}

# The files inside the 7-Zip or RAR file `source`: a data frame with `path`
# and `size`, without the entries that are folders. NULL when the 'archive'
# package is not installed, the file cannot be read, or a name inside it would
# leave the folder it is unpacked into.
.archive_7z_rar_files <- function(source) {
  if (!requireNamespace("archive", quietly = TRUE)) return(NULL)
  m <- tryCatch(as.data.frame(archive::archive(source)), error = function(e) NULL, warning = function(w) NULL)
  if (is.null(m) || !nrow(m)) return(NULL)
  path <- gsub("[\\\\]", "/", m$path)
  if (any(grepl("(^|/)[.][.](/|$)", path) | grepl("^(/|[A-Za-z]:)", path))) return(NULL)
  folder <- grepl("/$", path) | vapply(path, function(x) any(startsWith(path, paste0(x, "/"))), logical(1))
  data.frame(path = path[!folder], size = as.numeric(m$size[!folder]), stringsAsFactors = FALSE)
}

# Whether unpacking the 7-Zip or RAR file `source` makes the archive smaller:
# it holds a file that is not stored (an image, sound, video, font or 3D
# model), or a .tif file, which is a picture or a grid that is
# stored without its compression. A file with only data and code is left
# whole: it is compressed about as strongly as a block of this archive, and
# unpacking it to compress it again costs much time for nothing.
.archive_7z_rar_worth_unpacking <- function(source) {
  m <- .archive_7z_rar_files(source)
  if (is.null(m)) return(FALSE)
  ext <- tolower(tools::file_ext(m$path))
  type <- data_classify_files(basename(m$path), file_path = m$path)
  any(ext %in% c(.archive_media_ext, "tif", "tiff") | .archive_left_out(m$path, type))
}

# Whether the file `source` (path `rel` in the repository) is an archive that
# is unpacked instead of stored: a zip file named .zip or downloaded into
# ".archive_members" (where a zip may have no extension), a tar archive, or a
# 7-Zip or RAR file that holds files that are not stored (see
# .archive_7z_rar_worth_unpacking()). Not every zip file: .xlsx, .docx and
# .jar files are zip files too, and are files in their own right.
.archive_is_unpackable <- function(source, rel) {
  size <- file.size(source)
  if (is.na(size) || size < 22) return(FALSE)
  if (.is_tar_archive(rel)) return(TRUE)
  if (.archive_is_7z_rar(source)) return(.archive_7z_rar_worth_unpacking(source))
  named_zip <- grepl("[.]zip$", rel, ignore.case = TRUE) ||
    identical(basename(dirname(rel)), ".archive_members")
  if (!named_zip) return(FALSE)
  magic <- tryCatch(readBin(source, "raw", 4), error = function(e) raw(0))
  identical(magic, as.raw(c(0x50, 0x4b, 0x03, 0x04)))
}

# Whether the file at path `rel` can be an archive by its name: a tar
# archive, a .zip, .7z or .rar file, a file without an extension, or one
# downloaded into ".archive_members" (where a zip may have no extension).
# Only such a file is opened by .archive_is_unpackable(); opening every file
# of a large repository took minutes (#756).
.archive_maybe_archive <- function(rel) {
  if (!length(rel)) return(logical(0))
  ext <- tolower(tools::file_ext(rel))
  .is_tar_archive(rel) | ext %in% c("zip", "7z", "rar") | !nzchar(ext) |
    basename(dirname(rel)) == ".archive_members"
}

# Whether the file at path `rel` is never stored: a file a program adds
# (.useless_file_kind()) or one in a folder of installed software
# (.in_installed_software_folder()), so an archive there is not unpacked.
.archive_not_stored <- function(rel) {
  !is.na(.useless_file_kind(rel)) | .in_installed_software_folder(rel)
}

# Whether a member of an archive, by its name alone, may be stored or must be
# opened to decide: not a file a program adds or installed software, not an
# image, sound or video, not a picture, font or 3D model among the materials;
# or an archive inside the archive, or a .tif (a grid or a picture). Only
# these members are unpacked from a zip (#771): on ResearchBox box 7922,
# 32,000 of the 32,227 files of the box's zips were written to disk and
# deleted again without being stored, 128 of the 173 seconds of packing.
.archive_member_wanted <- function(path) {
  if (!length(path)) return(logical(0))
  ext <- tolower(tools::file_ext(path))
  type <- data_classify_files(basename(path), file_path = path)
  never <- .archive_not_stored(path)
  must_open <- (.archive_maybe_archive(path) | ext %in% c("tif", "tiff")) & !never
  may_store <- !never & !ext %in% .archive_media_ext & !.archive_left_out(path, type)
  must_open | may_store
}

# Unpack the archive `source` into the new folder `dir`. Returns a data frame
# with one row per file of the archive: `path` (relative to `dir`), `source`
# (the unpacked file, NA for a member of a zip that is not unpacked because
# it would not be stored, see .archive_member_wanted()) and `size`; or NULL
# when R cannot unpack the archive (damaged, protected by a password, a name
# that leaves the folder). A tar, 7-Zip or RAR archive is unpacked whole.
.archive_unpack_to <- function(source, rel, dir) {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  listed <- NULL
  reason <- NULL
  ok <- tryCatch({
    if (.is_tar_archive(rel)) {
      names <- utils::untar(source, list = TRUE, tar = "internal")
      if (any(grepl("(^|/)\\.\\.(/|$)", names) | grepl("^(/|[A-Za-z]:)", names))) stop("unsafe name")
      names <- names[!grepl("/$", names)]
      .archive_check_room(source, dir, NA)
      # only regular files, never links: a link to a file elsewhere on the
      # computer would put that file in the archive that is made. An archive
      # with a link is stored whole.
      missed <- .tar_read_members(source, names, file.path(dir, names))
      if (!all(is.na(missed))) stop(missed[!is.na(missed)][1])
      # every member must be on disk: two names that differ only in case are
      # one file on Windows, and the second overwrote the first (#777)
      written <- list.files(dir, recursive = TRUE, all.files = TRUE, no.. = TRUE)
      .archive_check_written(names, written)
    } else if (.archive_is_7z_rar(source)) {
      # Everything is unpacked, not the listed files only: the list of a RAR
      # file the 'archive' package cannot read to its end stops early without
      # an error, and only unpacking the whole file reports that. The files
      # written must be exactly the listed ones, each with its listed size.
      listing <- .archive_7z_rar_files(source)
      if (is.null(listing)) stop("cannot be read")
      .archive_check_room(source, dir, sum(as.numeric(listing$size), na.rm = TRUE))
      suppressMessages(archive::archive_extract(source, dir = dir))
      written <- list.files(dir, recursive = TRUE, all.files = TRUE, no.. = TRUE)
      got <- file.size(file.path(dir, listing$path))
      if (length(written) != nrow(listing) || anyNA(got) || !all(got == listing$size))
        stop("not every file could be unpacked")
    } else {
      # as the modules unpack a zip (.unzip_all()): a name in the old DOS
      # characters taken out by its position, a name that starts with "/"
      # written without it (#756), and a ".." folder or a drive letter never
      # written. Every file must be written, or the zip is stored whole.
      # Only the members that may be stored, or must be opened to decide, are
      # unpacked (#771); the others are listed with the size the zip records.
      entries <- .unzip_list(source)
      if (is.null(entries)) stop("not a zip")
      entries <- entries[!grepl("/$", entries$Name), , drop = FALSE]
      member <- .zip_member_path(entries$Name)
      if (any(.zip_unsafe_path(member))) stop("a path leads outside the folder")
      disk <- .archive_disk_path(member)
      wanted <- .archive_member_wanted(disk)
      .archive_check_room(source, dir, sum(as.numeric(entries$Length[wanted]), na.rm = TRUE))
      got <- .unzip_all(source, dir, files = entries$Name[wanted])
      if (is.null(got) || anyNA(got$path)) stop("not every file could be unpacked")
      # .unzip_all() counts a member as written when a file is at its path:
      # with two names that differ only in case, Windows has one file for
      # both (#777)
      .archive_check_written(disk[wanted], list.files(dir, recursive = TRUE, all.files = TRUE, no.. = TRUE))
      src <- rep(NA_character_, length(disk))
      src[wanted] <- got$path[match(entries$Name[wanted], got$name)]
      size <- as.numeric(entries$Length)
      size[wanted] <- file.size(src[wanted])
      listed <- data.frame(path = disk, source = src, size = size)
    }
    TRUE
  }, error = function(e) {
    reason <<- conditionMessage(e)
    FALSE
  }, warning = function(w) {
    reason <<- conditionMessage(w)
    FALSE
  })
  if (!ok) {
    unlink(dir, recursive = TRUE)
    # a string: why the archive is stored whole, which the caller records (#777)
    return(reason %||% "could not be unpacked")
  }
  if (!is.null(listed)) return(listed)
  written <- list.files(dir, recursive = TRUE, all.files = TRUE, no.. = TRUE)
  data.frame(path = written, source = file.path(dir, written), size = file.size(file.path(dir, written)))
}

# Stop unless every member of an archive is a file of its own on disk:
# `members` are the paths the archive lists, `written` those found in the
# folder after unpacking. Windows does not tell apart names that differ only
# in case, so "A.csv" and "a.csv" are one file there, and the second
# overwrote the first; before, such a zip was dropped with one of the two
# files stored "instead" (#777).
.archive_check_written <- function(members, written) {
  fold <- function(x) if (.Platform$OS.type == "windows") tolower(x) else x
  if (anyDuplicated(members)) stop("a name appears twice")
  m <- fold(members)
  if (anyDuplicated(m)) stop("two names differ only in case")
  if (!all(m %in% fold(written))) stop("not every file could be unpacked")
  invisible(TRUE)
}

# Stop when the folder `dir` has not room for `bytes` (the unpacked size the
# archive lists; NA when unknown, then the archive's own size times eight is
# taken): an unpack that fills the disk fails half-way, and before, the
# archive was then stored whole with no reason given (#777: a 5.2 GB zip of
# 32.6 GB unpacked). Unknown free space (no df or PowerShell) passes.
.archive_check_room <- function(source, dir, bytes) {
  if (is.na(bytes)) bytes <- file.size(source) * 8
  free <- .archive_free_space(dir)
  if (!is.na(free) && bytes > free)
    stop(sprintf("not enough room to unpack: %.1f GB needed, %.1f GB free in %s",
                 bytes / 1024^3, free / 1024^3, dir))
  invisible(TRUE)
}

# Free bytes on the disk that holds `dir`, NA when they cannot be found.
.archive_free_space <- function(dir) {
  tryCatch({
    dir <- normalizePath(dir, mustWork = TRUE)
    # asked once a minute at most: the command takes half a second on
    # Windows, and a repository can hold hundreds of archives
    key <- if (.Platform$OS.type == "windows") toupper(substr(dir, 1, 2)) else dir
    seen <- .archive_free_space_cache[[key]]
    now <- as.numeric(Sys.time())
    if (!is.null(seen) && now - seen$at < 60) return(seen$free)
    free <- if (.Platform$OS.type == "windows") {
      if (!grepl("^[A-Za-z]:$", key)) return(NA_real_)
      # the last line of a folder listing: "19 Dir(s)   5.778.284.544 bytes free"
      # (PowerShell's Get-PSDrive took 6 seconds a call, fsutil needs an
      # administrator)
      out <- system2("cmd", c("/c", "dir", paste0(key, "\\")), stdout = TRUE, stderr = FALSE)
      last <- out[length(out)]
      as.numeric(gsub("[^0-9]", "", regmatches(last, regexpr("[0-9][0-9.,]*\\s+bytes", last))))
    } else {
      out <- system2("df", c("-kP", shQuote(dir)), stdout = TRUE, stderr = FALSE)
      as.numeric(strsplit(trimws(out[length(out)]), "\\s+")[[1]][4]) * 1024
    }
    .archive_free_space_cache[[key]] <- list(free = free, at = now)
    free
  }, error = function(e) NA_real_, warning = function(w) NA_real_)
}
.archive_free_space_cache <- new.env(parent = emptyenv())

# The files of one repository folder and what is done with each: `keep` and,
# for a file that is not stored, the `reason`. `source` is where the bytes of a
# file are read from.
#
# An archive (see .archive_is_unpackable()) is not stored: it is unpacked into
# a folder under `tmp_dir` and its files are listed in its place, at the path
# "<archive>.contents/<file>" -- where the modules unpack an archive in the
# cache. A file the cache already has at that path is used as it is, so a file
# is never listed twice. An archive inside an archive is unpacked too (three
# levels deep). An archive R cannot unpack is stored as it is. The folders
# written under `tmp_dir` are the attribute "tmp" of the result; the caller
# removes them.
.archive_select <- function(repo_dir, tmp_dir = tempdir()) {
  rel <- list.files(repo_dir, recursive = TRUE, all.files = TRUE, no.. = TRUE)
  out <- data.frame(path = rel, source = file.path(repo_dir, rel), stringsAsFactors = FALSE)
  out$size <- file.size(out$source)
  out$reason <- rep("", nrow(out))
  tmp <- character(0)
  failed <- character(0)   # archives stored whole: path -> why (#777)

  tried <- character(0)
  for (depth in 1:3) {
    todo <- setdiff(out$path[out$reason == ""], tried)
    # only a file that can be an archive by its name is opened to see what it
    # is, and none that is not stored anyway (#756: the 30,123 files of one
    # unpacked jsPsych project were each opened, at each depth)
    todo <- todo[.archive_maybe_archive(todo) & !.archive_not_stored(todo)]
    src <- out$source[match(todo, out$path)]
    todo <- todo[vapply(seq_along(todo), function(k) .archive_is_unpackable(src[k], todo[k]),
                        logical(1), USE.NAMES = FALSE)]
    if (!length(todo)) break
    for (p in todo) {
      tried <- c(tried, p)
      dir <- tempfile("archive_", tmpdir = tmp_dir)
      members <- .archive_unpack_to(out$source[out$path == p], p, dir)
      if (is.character(members)) {
        # stored whole, and the list of contents says why (#777)
        failed[p] <- members
        next
      }
      tmp <- c(tmp, dir)
      out$reason[out$path == p] <- "archive: its files are stored instead"
      new <- data.frame(path = paste0(p, ".contents/", members$path), source = members$source,
                        size = members$size, reason = "", stringsAsFactors = FALSE)
      # a copy the cache already has at that path (where the modules unpack
      # an archive) is used only when it has the member's size: an unpack
      # that was interrupted leaves a copy cut short (#777)
      have <- match(new$path, out$path)
      stale <- !is.na(have) & !is.na(new$size) & out$size[have] != new$size
      stale[is.na(stale)] <- FALSE
      out <- out[!(out$path %in% new$path[stale]), , drop = FALSE]
      out <- rbind(out, new[is.na(have) | stale, , drop = FALSE])
    }
  }

  out$type <- if (nrow(out)) data_classify_files(basename(out$path), file_path = out$path) else character(0)
  ext <- tolower(tools::file_ext(out$path))
  unpacked <- out$reason != ""

  out$keep <- !.archive_left_out(out$path, out$type) & !unpacked
  out$reason[!out$keep & !unpacked] <- "image, sound, video, font or 3D model"
  # files a program adds (macOS's __MACOSX copies, .DS_Store, version
  # control) and installed software (node_modules) are not stored: of the
  # 3,623 files stored from one ResearchBox box, 1,800 were __MACOSX copies
  # and 2,698 were in node_modules (#756)
  kind <- .useless_file_kind(out$path)
  junk <- !unpacked & !is.na(kind)
  out$keep[junk] <- FALSE
  out$reason[junk] <- paste0("not for a repository (", kind[junk], ")")
  soft <- !unpacked & !junk & .in_installed_software_folder(out$path)
  out$keep[soft] <- FALSE
  out$reason[soft] <- "installed software (a folder such as node_modules)"

  is_tif <- ext %in% c("tif", "tiff") & !unpacked & !junk & !soft
  if (any(is_tif)) {
    grid <- vapply(out$source[is_tif], .tif_is_map_grid, logical(1), USE.NAMES = FALSE)
    out$keep[is_tif] <- grid
    out$reason[is_tif] <- ifelse(grid, "", "picture (.tif without coordinates)")
    out$type[is_tif][grid & out$type[is_tif] == "materials"] <- "data"
  }

  media <- ext %in% .archive_media_ext & !unpacked & !junk & !soft
  out$keep[media] <- FALSE
  out$reason[media] <- "image, sound or video"

  # an archive that could not be unpacked is stored whole; the list of
  # contents says why, which before was left empty (#777)
  whole <- match(names(failed), out$path)
  out$reason[whole[!is.na(whole)]] <- paste0("archive: stored whole, ", failed[!is.na(whole)])

  out <- out[, c("path", "size", "type", "keep", "reason", "source")]
  attr(out, "tmp") <- tmp
  out
}

# Number of bytes of the gzip header at the start of `b` (RFC 1952): 10, plus
# the optional extra field, file name, comment and header checksum. NA when `b`
# does not start with a gzip header.
.gz_header_length <- function(b) {
  if (length(b) < 18 || b[1] != as.raw(0x1f) || b[2] != as.raw(0x8b)) return(NA_integer_)
  flags <- as.integer(b[4])
  p <- 10L
  zero_after <- function(p) {
    z <- which(b[(p + 1L):min(length(b), p + 65536L)] == as.raw(0))
    if (length(z)) p + z[1] else NA_integer_
  }
  if (bitwAnd(flags, 4L)) p <- p + 2L + as.integer(b[p + 1L]) + 256L * as.integer(b[p + 2L])
  if (!is.na(p) && bitwAnd(flags, 8L)) p <- zero_after(p)
  if (!is.na(p) && bitwAnd(flags, 16L)) p <- zero_after(p)
  if (!is.na(p) && bitwAnd(flags, 2L)) p <- p + 2L
  if (is.na(p) || p + 8L >= length(b)) return(NA_integer_)
  p
}

# The content of gzip-wrapped bytes.
.gunzip_raw <- function(b) {
  con <- gzcon(rawConnection(b))
  on.exit(close(con), add = TRUE)
  out <- list()
  repeat {
    chunk <- readBin(con, "raw", 16 * 1024^2)
    if (!length(chunk)) break
    out[[length(out) + 1L]] <- chunk
  }
  if (length(out)) unlist(out, use.names = FALSE) else raw(0)
}

# `content` wrapped in gzip at compression `level` by R (zlib), as raw bytes.
# The first 10 bytes are R's own header; what follows depends on the content
# and the level only.
.gzip_raw <- function(content, level = 6L) {
  f <- tempfile()
  on.exit(unlink(f), add = TRUE)
  con <- gzfile(f, "wb", compression = level)
  writeBin(content, con)
  close(con)
  readBin(f, "raw", file.size(f))
}

# A gzip-wrapped file rebuilt from its original header, its content and the
# compression level.
.gz_rebuild <- function(header, content, level) {
  c(header, .gzip_raw(content, level)[-(1:10)])
}

# Take the gzip wrapping off the file `path`. Returns NULL when the file is not
# gzip-wrapped or cannot be stored without its wrapping, else a list: `content`,
# `header` (the original header bytes), `level` and `exact` -- TRUE when
# wrapping `content` again gives the original file byte for byte.
#
# With rewrap = "exact" only such files are unwrapped. With rewrap = "content"
# a file R cannot wrap identically is unwrapped too, when the checksum and
# length the file itself records for its content match what was read: that
# excludes a file of several gzip parts, of which only the first would be read.
.archive_gz_unwrap <- function(path, rewrap = "exact", max_size = 32 * 1024^2) {
  size <- file.size(path)
  if (is.na(size) || size < 18 || size > max_size) return(NULL)
  tryCatch({
    b <- readBin(path, "raw", size)
    h <- .gz_header_length(b)
    if (is.na(h)) return(NULL)
    content <- suppressWarnings(.gunzip_raw(b))
    if (!length(content)) return(NULL)
    header <- b[seq_len(h)]
    body <- b[-seq_len(h)]
    for (level in c(6L, 9L)) {
      again <- .gzip_raw(content, level)[-(1:10)]
      if (identical(again, body))
        return(list(content = content, header = header, level = level, exact = TRUE))
    }
    if (identical(rewrap, "content") &&
        identical(utils::tail(again, 8), utils::tail(body, 8)))
      return(list(content = content, header = header, level = 6L, exact = FALSE))
    NULL
  }, error = function(e) NULL)
}

# A four-byte whole number of a MATLAB file, read and written in the byte order
# of that file.
.mat_int <- function(b, big) sum(as.numeric(as.integer(if (big) rev(b) else b)) * 256^(0:3))
.mat_raw <- function(n, big) {
  r <- as.raw((n %/% 256^(0:3)) %% 256)
  if (big) rev(r) else r
}

# Walk the variables of a MATLAB file of the older format (version 5, as
# save() writes without "-v7.3"): a 128-byte header, then one element per
# variable, each an 8-byte tag (type, number of bytes) and its bytes. MATLAB
# stores a variable compressed with zlib as an element of type 15.
#
# decompress = TRUE gives the file with every compressed variable decompressed
# (its tag keeps type 15 and holds the decompressed number of bytes);
# decompress = FALSE reads such bytes and compresses those variables again.
# NULL when `b` is not such a file, has no compressed variable, or cannot be
# read to its end.
.mat_recode <- function(b, decompress) {
  if (length(b) < 136 || !identical(b[1:10], charToRaw("MATLAB 5.0"))) return(NULL)
  big <- identical(b[127:128], charToRaw("MI"))
  parts <- list(b[1:128])
  pos <- 128
  found <- FALSE
  while (pos < length(b)) {
    if (pos + 8 > length(b)) return(NULL)
    type <- .mat_int(b[pos + 1:4], big)
    len <- .mat_int(b[pos + 5:8], big)
    if (pos + 8 + len > length(b)) return(NULL)
    body <- b[pos + 8 + seq_len(len)]
    if (type == 15) {
      new <- tryCatch(if (decompress) memDecompress(body, "gzip") else memCompress(body, "gzip"),
                      error = function(e) NULL)
      if (is.null(new) || length(new) >= 2^32) return(NULL)
      parts[[length(parts) + 1L]] <- c(b[pos + 1:4], .mat_raw(length(new), big), new)
      found <- TRUE
    } else {
      parts[[length(parts) + 1L]] <- b[pos + seq_len(8 + len)]
    }
    pos <- pos + 8 + len
  }
  if (!found) return(NULL)
  unlist(parts, use.names = FALSE)
}

# Take the compression off the variables of the MATLAB file `path`. Returns
# NULL when that cannot be done (see .mat_recode()), else a list with
# `content`. R compresses a variable to other bytes than MATLAB did, so the
# restored file is not byte for byte the original: its variables are, which is
# checked here by compressing and decompressing `content` once more.
.archive_mat_unwrap <- function(path, max_size = 64 * 1024^2) {
  size <- file.size(path)
  if (is.na(size) || size > max_size) return(NULL)
  tryCatch({
    content <- .mat_recode(readBin(path, "raw", size), decompress = TRUE)
    if (is.null(content)) return(NULL)
    again <- .mat_recode(.mat_recode(content, decompress = FALSE), decompress = TRUE)
    if (!identical(again, content)) return(NULL)
    list(content = content)
  }, error = function(e) NULL)
}

# Copy all bytes that can be read from the open connection `from` to the open
# connection `to`, 16 MB at a time. Returns the number of bytes copied.
.copy_stream <- function(from, to, n = Inf) {
  done <- 0
  while (done < n) {
    chunk <- readBin(from, "raw", min(n - done, 16 * 1024^2))
    if (!length(chunk)) break
    writeBin(chunk, to)
    done <- done + length(chunk)
  }
  done
}

# Take the gzip wrapping off a large file without holding it in memory: its
# content is written to a file in `tmp_dir`. Returns NULL when `path` is not
# gzip-wrapped or its content cannot be read whole, else a list with `file`
# (the content) and `size`. The length the gzip file records for its content
# (its last four bytes) must be the length read; that excludes a damaged file
# and a file of several gzip parts.
.archive_gz_stream <- function(path, tmp_dir = tempdir()) {
  size <- file.size(path)
  if (is.na(size) || size < 18) return(NULL)
  out <- tempfile("content_", tmpdir = tmp_dir)
  ok <- tryCatch({
    src <- file(path, "rb")
    magic <- readBin(src, "raw", 2)
    seek(src, size - 4)
    recorded <- sum(as.numeric(as.integer(readBin(src, "raw", 4))) * 256^(0:3))
    close(src)
    if (!identical(magic, as.raw(c(0x1f, 0x8b)))) stop("not gzip")
    from <- gzfile(path, "rb")
    to <- file(out, "wb")
    n <- tryCatch(.copy_stream(from, to), finally = { close(from); close(to) })
    if (n %% 2^32 != recorded) stop("length differs")
    n
  }, error = function(e) NULL, warning = function(w) NULL)
  if (is.null(ok)) {
    unlink(out)
    return(NULL)
  }
  list(file = out, size = ok)
}

# The stored form of the file `path`, when it is not stored as it is: NULL, or
# a list with `form` and the content -- as raw bytes in `content`, or for a
# large gzip-wrapped file as the file `file` of `size` bytes in `tmp_dir` --
# and, for a gzip-wrapped file rebuilt from its own header, `header` and
# `level`.
.archive_unwrap <- function(path, rewrap = "content", tmp_dir = tempdir()) {
  gz <- .archive_gz_unwrap(path, rewrap = rewrap)
  if (!is.null(gz)) {
    gz$form <- if (gz$exact) "gzip" else "gzip-content"
    return(gz)
  }
  # a gzip-wrapped file too large to check in memory
  if (identical(rewrap, "content") && isTRUE(file.size(path) > 32 * 1024^2)) {
    big <- .archive_gz_stream(path, tmp_dir)
    if (!is.null(big)) {
      big$form <- "gzip-content"
      return(big)
    }
  }
  if (identical(rewrap, "content") && grepl("[.]tiff?$", path, ignore.case = TRUE)) {
    tif <- .archive_tif_unwrap(path, tmp_dir)
    if (!is.null(tif)) {
      tif$form <- "tif-content"
      return(tif)
    }
  }
  if (identical(rewrap, "content") && grepl("[.]mat$", path, ignore.case = TRUE)) {
    mat <- .archive_mat_unwrap(path)
    if (!is.null(mat)) {
      mat$form <- "mat-content"
      return(mat)
    }
  }
  NULL
}

# SHA-256 hash of the content of a restored file of a "-content" form, taken
# as it was stored: what is compared with the recorded hash to show that the
# content is the original's. NA when the content cannot be read.
.archive_content_hash <- function(path, form, tmp_dir = tempdir()) {
  if (form == "tif-content") {
    if (!requireNamespace("sf", quietly = TRUE)) return(NA_character_)
    return(.tif_values_hash(path, tmp_dir))
  }
  if (form == "gzip-content") {
    got <- .archive_gz_stream(path, tmp_dir)
    if (is.null(got)) return(NA_character_)
    on.exit(unlink(got$file), add = TRUE)
    return(.sha256_file(got$file))
  }
  content <- tryCatch(.mat_recode(readBin(path, "raw", file.size(path)), decompress = TRUE),
                      error = function(e) NULL)
  if (is.null(content)) NA_character_ else .sha256_raw(content)
}

# SHA-256 hash of raw bytes (through a temporary file, see .sha256_file()).
.sha256_raw <- function(x) {
  f <- tempfile()
  on.exit(unlink(f), add = TRUE)
  writeBin(x, f)
  .sha256_file(f)
}

# Read exactly `n` bytes from a connection, or fewer at its end.
.read_bytes <- function(con, n) {
  out <- list()
  left <- n
  while (left > 0) {
    chunk <- readBin(con, "raw", min(left, 64 * 1024^2))
    if (!length(chunk)) break
    out[[length(out) + 1L]] <- chunk
    left <- left - length(chunk)
  }
  if (length(out)) unlist(out, use.names = FALSE) else raw(0)
}

# Read and discard `n` bytes from a connection; returns how many were read
# (fewer at its end).
.archive_skip <- function(con, n) {
  done <- 0
  while (done < n) {
    chunk <- readBin(con, "raw", min(n - done, 16 * 1024^2))
    if (!length(chunk)) break
    done <- done + length(chunk)
  }
  done
}

# The xz level for a block of `bytes` bytes. Levels 7 to 9 differ from level 6
# only in how far back xz looks for repeated content (16, 32 and 64 MB against
# 8 MB), and need up to seven times the memory to compress (674 MB at level 9
# against 94 MB). A block of 8 MB or less is therefore no smaller at a level
# above 6, and is compressed at level 6.
.archive_xz_level <- function(level, bytes) {
  if (level > 6 && bytes <= 8 * 1024^2) 6L else as.integer(level)
}

.archive_contents_file <- function(archive_dir) file.path(archive_dir, "contents.tsv")

# The file of block `block`: "block_0001.zst" (zstd) or "block_0001.xz" (xz,
# the only compression before 0.5.2.9). When reading, the one that exists.
.archive_block_file <- function(archive_dir, block, compression = c("zstd", "xz")) {
  stem <- file.path(archive_dir, sprintf("block_%04d.", as.integer(block)))
  if (missing(compression)) {
    for (ext in c("zst", "xz")) if (file.exists(paste0(stem, ext))) return(paste0(stem, ext))
    stop("Block ", block, " is missing from ", archive_dir, call. = FALSE)
  }
  paste0(stem, if (match.arg(compression) == "zstd") "zst" else "xz")
}

# The compression of a block file by its extension.
.archive_block_compression <- function(path) if (grepl("[.]zst$", path)) "zstd" else "xz"

# The compression level when none is given: 3 for zstd and 3 for xz. The
# xz levels 4 to 9 use xz's slow mode (about 1-2 MB/s on one core, see #775)
# and 0 to 3 its fast mode; zstd 3 is its own default and packs at 60-170 MB/s
# on all cores, for an archive 1-26% larger than xz 9 on text and mixed
# repositories (up to twice as large on binary numeric files).
.archive_default_level <- function(compression) 3L

# Whether the 'archive' package is installed at a version that writes
# correctly: 1.1.13 and earlier read the files of archive_write_dir() and
# archive_write_files() in text mode on Windows, so a binary file was cut off
# at its first 0x1A byte and padded with zeros, with no warning (#782;
# r-lib/archive#98). CRAN's Windows binary for R 4.4 is still 1.1.13. The
# blocks here are written through file_write(), which is not affected, but
# every writing path asks this, so that code written later cannot hit it.
.archive_pkg_version <- "1.1.14"
.archive_pkg_ok <- function() {
  requireNamespace("archive", quietly = TRUE) &&
    utils::packageVersion("archive") >= .archive_pkg_version
}
.archive_pkg_advice <- function() {
  paste0("install archive ", .archive_pkg_version, " or later (install.packages(\"archive\"); ",
         "on Windows from source when CRAN's binary is older, ",
         "install.packages(\"archive\", type = \"source\"))")
}

# An open connection to write (`mode = "wb"`) or read (`"rb"`) a block. zstd
# goes through the 'archive' package on every core, xz through base R on one.
# Reading asks only that the package is installed: file_read() is not
# affected by the bug .archive_pkg_ok() guards against.
.archive_block_connection <- function(path, mode = c("wb", "rb"), level = 3L) {
  mode <- match.arg(mode)
  if (.archive_block_compression(path) == "zstd") {
    ok <- if (mode == "wb") .archive_pkg_ok() else requireNamespace("archive", quietly = TRUE)
    if (!ok)
      stop("The archive package is needed for zstd blocks: ", .archive_pkg_advice(),
           ", or use compression = \"xz\"", call. = FALSE)
    con <- if (mode == "wb") {
      archive::file_write(path, filter = "zstd",
                          options = sprintf("compression-level=%d,threads=0", as.integer(level)))
    } else {
      # the filter is named: left to guess, libarchive took a zstd block
      # whose content starts with gzip's magic bytes for a gzip file
      archive::file_read(path, filter = "zstd")
    }
    open(con, mode)
    con
  } else {
    xzfile(path, mode, compression = as.integer(level))
  }
}

#' Store a downloaded repository as a compact archive
#'
#' Writes the files of one repository folder of the downloaded-repository cache
#' (see [repo_cache_dir()]) to a compact archive: a list of contents and a few
#' files compressed with zstd (or xz). Images, sound, video, fonts and 3D models are
#' left out, and so are files a program adds (macOS's `__MACOSX` copies,
#' `.DS_Store`, version control; see repo_check) and installed software
#' (`node_modules`, `site-packages`, `renv/library` and similar folders);
#' every other file is stored, also settings files and compiled programs
#' that the code of the repository may need to run, and
#' [repo_archive_unpack()] restores it. `repo_dir` is only read.
#'
#' An archive (a `.zip` or tar file) is never stored itself. It is unpacked,
#' and the files in it are stored at the path `<archive>.contents/<file>`,
#' where the modules unpack an archive in the cache; an archive inside an
#' archive is unpacked too. Only an archive R cannot unpack is stored as it is.
#' A member whose name starts with "/" is stored without it.
#'
#' A file wrapped in gzip (`.rds`, `.RData`, `.rda`, `.gz`) is stored without
#' its wrapping, which lets the block compress it far better, when wrapping it again
#' gives back the original file byte for byte. This is checked for every such
#' file; a file that fails the check is stored without its wrapping and
#' restored with identical content but different wrapping bytes
#' (`rewrap = "content"`), or stored as it is (`rewrap = "exact"`).
#'
#' @param repo_dir folder of one repository in the cache
#' @param archive_dir folder to write the archive to (created; must be empty)
#' @param rewrap `"content"` (default): a file that holds compressed content R
#'   cannot compress to the same bytes again is stored with that content
#'   decompressed, and restored with identical content compressed anew. This
#'   applies to gzip-wrapped files, MATLAB `.mat` files and, when the sf
#'   package is installed, `.tif` grids. The list of contents marks these files
#'   (`form` ends in `"-content"`) and holds the hash of their content. `"exact"`: such
#'   a file is stored as it is, so every restored file is byte for byte the
#'   original, at the cost of a larger archive.
#' @param compression `"zstd"` (default; needs the archive package) or `"xz"`
#'   (base R). zstd compresses on every core and packs at 60 to 170 MB per
#'   second at the default level, 40 to 150 times faster than xz at level 9,
#'   and restores 3 to 7 times faster, for an archive 1 to 26 percent larger
#'   on text and mixed repositories and up to twice as large on binary numeric
#'   files (SPSS, Stata, EEG). xz at level 9 packs at 1 to 2 MB per second on
#'   one core. The blocks are standard `.zst` or `.xz` files.
#' @param level compression level; default 3 for both. zstd: 1 to 19, where 3
#'   is zstd's own default, 9 packs at 15 to 70 MB per second for an archive
#'   about a tenth smaller, and 19 packs as slowly as xz 9 for about the same
#'   size. xz: 0 to 9; levels 0 to 3 use xz's fast mode (3 to 20 MB per
#'   second), 4 to 9 its slow mode (1 to 3 MB per second), which gives an
#'   archive 1 to 43 percent smaller. Compressing with xz at level 9 takes
#'   about 700 MB of memory; a block of 8 MB or less is then compressed at
#'   level 6, which gives the same size with a seventh of the memory.
#' @param block_size files are compressed together until a block holds this
#'   many MB; a larger file gets a block of its own
#' @param tmp_dir folder in which archives are unpacked while the function
#'   runs; needs room for the unpacked files of the largest archive
#' @param metadata if `TRUE`, also write `ro-crate-metadata.json` into
#'   `archive_dir`: a description of every file and of the variables in the
#'   data tables (see [repo_file_metadata()]). It reads every data file, which
#'   takes time for a large repository, so it is off by default.
#' @param quiet if `FALSE` (default), report each block's size and speed, and
#'   the sizes at the end
#'
#' @returns the list of contents (a data.frame with one row per file of the
#'   repository), invisibly. Columns: `path`, `size`, `sha256`, `type` (from
#'   [data_classify_files()]), `keep`, `reason` (why a file is not stored),
#'   `form`, `block`, `offset`, `stored_size`, `gz_level`, `gz_header`,
#'   `content_sha256`, `tif_compression`.
#' @seealso [repo_archive_unpack()], [repo_cache_archive()]
#' @export
#' @keywords internal
#' @examples
#' repo <- file.path(tempdir(), "repo_example")
#' dir.create(repo)
#' write.csv(iris, file.path(repo, "data.csv"))
#' saveRDS(iris, file.path(repo, "data.rds"))
#' arc <- file.path(tempdir(), "repo_example_archive")
#' contents <- repo_archive_pack(repo, arc)
#' contents[, c("path", "size", "form")]
#' restored <- repo_archive_unpack(arc, file.path(tempdir(), "repo_example_restored"))
#' restored$identical
repo_archive_pack <- function(repo_dir, archive_dir, rewrap = c("content", "exact"),
                              compression = c("zstd", "xz"), level = NULL,
                              block_size = 64, tmp_dir = tempdir(),
                              metadata = FALSE, quiet = FALSE) {
  rewrap <- match.arg(rewrap)
  asked <- !missing(compression)
  compression <- match.arg(compression)
  if (compression == "zstd" && !.archive_pkg_ok()) {
    # zstd asked for by name: stop; the default: xz does, more slowly
    if (asked)
      stop("The archive package is needed to compress with zstd: ", .archive_pkg_advice(),
           ", or use compression = \"xz\"", call. = FALSE)
    if (!quiet)
      message("The archive package is not installed, or older than ", .archive_pkg_version,
              ": compressing with xz, which is slower (for zstd, ", .archive_pkg_advice(), ")")
    compression <- "xz"
  }
  if (is.null(level)) level <- .archive_default_level(compression)
  if (!dir.exists(repo_dir)) stop("`repo_dir` is not a folder: ", repo_dir, call. = FALSE)
  if (dir.exists(archive_dir) && length(list.files(archive_dir, all.files = TRUE, no.. = TRUE)))
    stop("`archive_dir` is not empty: ", archive_dir, call. = FALSE)
  # without a way to hash, every file would be "unreadable" and the archive
  # empty, with only a warning to say so (#777)
  if (is.na(.sha256_raw(as.raw(0L))))
    stop("SHA-256 hashes need R 4.5 or the digest package (install.packages(\"digest\"))",
         call. = FALSE)
  dir.create(archive_dir, showWarnings = FALSE, recursive = TRUE)

  x <- .archive_select(repo_dir, tmp_dir = tmp_dir)
  on.exit(unlink(attr(x, "tmp"), recursive = TRUE), add = TRUE)
  full <- x$source
  x$source <- NULL
  # (rep(): a folder without files has no rows to give one value to)
  x$sha256 <- rep(NA_character_, nrow(x))
  x$sha256[x$keep] <- .sha256_file(full[x$keep])
  x$form <- rep(NA_character_, nrow(x))
  x$block <- rep(NA_integer_, nrow(x))
  x$offset <- rep(NA_real_, nrow(x))
  x$stored_size <- rep(NA_real_, nrow(x))
  x$gz_level <- rep(NA_integer_, nrow(x))
  x$gz_header <- rep(NA_character_, nrow(x))
  x$content_sha256 <- rep(NA_character_, nrow(x))
  x$tif_compression <- rep(NA_character_, nrow(x))

  # a file that cannot be read is reported, never left out without a word
  unreadable <- x$keep & is.na(x$sha256)
  x$form[unreadable] <- "unreadable"

  # similar files next to each other: by extension, then by path
  todo <- which(x$keep & !unreadable)
  todo <- todo[order(tolower(tools::file_ext(x$path[todo])), x$path[todo])]

  block <- 0L
  con <- NULL
  in_block <- 0
  started <- NULL
  close_block <- function() {
    if (is.null(con)) return(invisible())
    close(con)
    con <<- NULL
    if (!quiet) {
      s <- as.numeric(proc.time()[["elapsed"]]) - started
      mb <- in_block / 1024^2
      message(sprintf("block %d: %.1f MB in %.1f s (%.0f MB/s)", block, mb, s, mb / max(s, 0.05)))
    }
  }
  on.exit(close_block(), add = TRUE)
  limit <- block_size * 1024^2
  changed <- logical(nrow(x))

  for (k in seq_along(todo)) {
    i <- todo[k]
    gz <- .archive_unwrap(full[i], rewrap = rewrap, tmp_dir = tmp_dir)
    stored <- if (is.null(gz)) x$size[i] else if (is.null(gz$file)) length(gz$content) else gz$size
    if (is.null(con) || (in_block > 0 && in_block + stored > limit)) {
      close_block()
      block <- block + 1L
      # the bytes this block will hold, counted from the files that follow
      ahead <- cumsum(c(stored, x$size[todo[-seq_len(k)]]))
      ahead <- max(ahead[c(TRUE, ahead[-1] <= limit)])
      con <- .archive_block_connection(
        .archive_block_file(archive_dir, block, compression), "wb",
        level = if (compression == "xz") .archive_xz_level(level, ahead) else level)
      in_block <- 0
      started <- as.numeric(proc.time()[["elapsed"]])
    }
    x$block[i] <- block
    x$offset[i] <- in_block
    x$stored_size[i] <- stored
    # exactly `stored` bytes go into the block, whatever the file holds by
    # now: a file that grew or shrank between its hash and its writing
    # misaligned every file after it in the block, without a word (#777). Such
    # a file is padded or cut to `stored`, and not kept.
    written <- 0
    if (is.null(gz)) {
      x$form[i] <- "plain"
      src <- file(full[i], "rb")
      written <- .copy_stream(src, con, stored)
      close(src)
    } else {
      x$form[i] <- gz$form
      if (!is.null(gz$header)) {
        x$gz_level[i] <- gz$level
        x$gz_header[i] <- paste(as.character(gz$header), collapse = "")
      }
      if (is.null(gz$file)) {
        # also for the form "gzip", so that a file another zlib wraps to
        # other bytes can still be shown to hold the original content (#777)
        x$content_sha256[i] <- .sha256_raw(gz$content)
        writeBin(gz$content, con)
        written <- length(gz$content)
      } else {
        x$content_sha256[i] <- gz$content_hash %||% .sha256_file(gz$file)
        if (!is.null(gz$compression)) x$tif_compression[i] <- gz$compression
        src <- file(gz$file, "rb")
        written <- .copy_stream(src, con, stored)
        close(src)
        unlink(gz$file)
      }
    }
    if (written < stored) writeBin(raw(stored - written), con)
    if (written != stored || (is.null(gz) && isTRUE(file.size(full[i]) != stored))) {
      changed[i] <- TRUE
      x$keep[i] <- FALSE
      x$reason[i] <- "changed while it was packed"
    }
    in_block <- in_block + stored
  }
  close_block()

  # written whole under another name first: a folder with blocks and no
  # contents.tsv is one an interrupted run left, which repo_cache_archive()
  # starts anew (#777)
  contents <- .archive_contents_file(archive_dir)
  utils::write.table(x, paste0(contents, ".part"), sep = "\t", quote = TRUE,
                     qmethod = "double", row.names = FALSE, na = "NA",
                     fileEncoding = "UTF-8")
  file.rename(paste0(contents, ".part"), contents)

  if (any(unreadable))
    warning(sum(unreadable), " file", if (sum(unreadable) > 1) "s", " of ", repo_dir,
            " could not be read and ", if (sum(unreadable) > 1) "are" else "is",
            " not in the archive: ", paste(utils::head(x$path[unreadable], 3), collapse = ", "),
            call. = FALSE)
  if (any(changed))
    warning(sum(changed), " file", if (sum(changed) > 1) "s", " of ", repo_dir,
            " changed while being packed and ", if (sum(changed) > 1) "are" else "is",
            " not in the archive: ", paste(utils::head(x$path[changed], 3), collapse = ", "),
            call. = FALSE)
  if (!quiet) {
    mb <- function(b) format(round(sum(b, na.rm = TRUE) / 1024^2, 1), nsmall = 1)
    message(sprintf("%s: %d files (%s MB); %d stored (%s MB); archive %s MB",
                    basename(repo_dir), nrow(x), mb(x$size), sum(x$keep & !unreadable),
                    mb(x$size[x$keep & !unreadable]), mb(.metacheck_dir_size(archive_dir))))
  }
  if (isTRUE(metadata)) repo_file_metadata(repo_dir, archive_dir, contents = x, quiet = quiet)
  invisible(x)
}

# The list of contents of an archive.
.archive_read_contents <- function(archive_dir) {
  f <- .archive_contents_file(archive_dir)
  if (!file.exists(f)) stop("No list of contents (contents.tsv) in ", archive_dir, call. = FALSE)
  x <- utils::read.table(f, sep = "\t", header = TRUE, quote = "\"", comment.char = "",
                         stringsAsFactors = FALSE, fileEncoding = "UTF-8",
                         colClasses = c(path = "character", sha256 = "character",
                                        gz_header = "character", content_sha256 = "character",
                                        reason = "character", form = "character",
                                        tif_compression = "character"))
  # a file named "NA" is a file, not a missing path (#777): the path column
  # is read again with no string standing for a missing value; the other
  # columns keep "NA" as missing
  path <- utils::read.table(f, sep = "\t", header = TRUE, quote = "\"", comment.char = "",
                            stringsAsFactors = FALSE, fileEncoding = "UTF-8",
                            na.strings = character(0),
                            colClasses = c("character", rep("NULL", ncol(x) - 1L)))
  x$path <- path[[1]]
  x
}

#' Restore a repository from a compact archive
#'
#' Writes the files stored by [repo_archive_pack()] back to a folder, with
#' their original paths, and compares the SHA-256 hash of every restored file
#' with the hash of the original recorded in the list of contents.
#'
#' @param archive_dir folder of the archive
#' @param dest_dir folder to restore to (created)
#' @param verify if `TRUE` (default), compare every restored file with the
#'   recorded hash of the original
#' @param quiet if `FALSE` (default), report the result
#'
#' @returns a data.frame with one row per stored file, invisibly: `path`,
#'   `form`, `restored` (the file was written whole) and `identical` -- `TRUE` when
#'   the restored file is byte for byte the original; for a file of a form
#'   that is restored from its content (`"gzip"`, `"gzip-content"`,
#'   `"mat-content"`, `"tif-content"`) that is not, `content_identical` tells
#'   whether its content is. `identical` is `NA` with `verify = FALSE`.
#' @seealso [repo_archive_pack()]
#' @export
#' @keywords internal
#' @examples
#' repo <- file.path(tempdir(), "repo_example2")
#' dir.create(repo)
#' write.csv(iris, file.path(repo, "data.csv"))
#' arc <- file.path(tempdir(), "repo_example2_archive")
#' repo_archive_pack(repo, arc, quiet = TRUE)
#' repo_archive_unpack(arc, file.path(tempdir(), "repo_example2_restored"))
repo_archive_unpack <- function(archive_dir, dest_dir, verify = TRUE, quiet = FALSE) {
  x <- .archive_read_contents(archive_dir)
  x <- x[x$keep & !is.na(x$block), , drop = FALSE]
  # a backslash is a folder separator on Windows, and allowed in a name on
  # Linux: "..\\escaped.csv" was written outside `dest_dir` (#777)
  x$path <- gsub("\\\\", "/", x$path)
  bad <- .zip_unsafe_path(x$path)
  if (any(bad)) stop("The list of contents has a path outside the archive: ",
                     x$path[which(bad)[1]], call. = FALSE)
  dir.create(dest_dir, showWarnings = FALSE, recursive = TRUE)
  # (rep(): an archive of a folder without files has no rows)
  n_files <- nrow(x)
  out <- data.frame(path = x$path, form = x$form, restored = rep(FALSE, n_files),
                    identical = rep(NA, n_files), content_identical = rep(NA, n_files),
                    stringsAsFactors = FALSE)

  for (b in sort(unique(x$block))) {
    rows <- which(x$block == b)
    rows <- rows[order(x$offset[rows])]
    block_file <- .archive_block_file(archive_dir, b)
    con <- .archive_block_connection(block_file, "rb")
    pos <- 0   # bytes read from the block so far
    for (i in rows) {
      # The files of a block follow one another; a file that is not restored
      # (one not kept, or one that failed) left its bytes in the stream, and
      # every file after it was written with the wrong bytes and reported
      # restored (#777). Each file now starts at its recorded offset: the
      # bytes before it are read past, and after a failure the block is
      # opened again, because how many bytes the failure took is unknown.
      if (is.na(pos) || pos > x$offset[i]) {
        close(con)
        con <- .archive_block_connection(block_file, "rb")
        pos <- 0
      }
      if (pos < x$offset[i]) pos <- pos + .archive_skip(con, x$offset[i] - pos)
      if (pos != x$offset[i]) {
        # the block ends before this file: nothing more can be restored from it
        pos <- NA
        next
      }
      target <- file.path(dest_dir, x$path[i])
      dir.create(dirname(target), showWarnings = FALSE, recursive = TRUE)
      dst <- NULL
      taken <- NA_real_
      ok <- tryCatch({
        if (x$form[i] == "plain") {
          dst <- file(target, "wb")
          taken <- .copy_stream(con, dst, x$stored_size[i])
          close(dst)
          dst <- NULL
          taken == x$stored_size[i]
        } else if (x$form[i] == "tif-content") {
          # the grid without compression; its compression is put back when sf is there
          dst <- file(target, "wb")
          taken <- .copy_stream(con, dst, x$stored_size[i])
          close(dst)
          dst <- NULL
          .archive_tif_rewrap(target, x$tif_compression[i], dest_dir)
          if (verify) {
            hash <- .archive_content_hash(target, x$form[i], dest_dir)
            out$content_identical[i] <- if (is.na(hash)) NA else identical(hash, x$content_sha256[i])
          }
          taken == x$stored_size[i]
        } else if (x$form[i] == "gzip-content" && is.na(x$gz_header[i])) {
          # a large gzip-wrapped file: its content goes straight to a new wrapping
          dst <- gzfile(target, "wb", compression = 6)
          taken <- .copy_stream(con, dst, x$stored_size[i])
          close(dst)
          dst <- NULL
          if (verify)
            out$content_identical[i] <- identical(.archive_content_hash(target, x$form[i], dest_dir),
                                                  x$content_sha256[i])
          taken == x$stored_size[i]
        } else {
          content <- .read_bytes(con, x$stored_size[i])
          taken <- length(content)
          if (x$form[i] == "mat-content") {
            writeBin(.mat_recode(content, decompress = FALSE), target)
          } else {
            header <- as.raw(strtoi(substring(x$gz_header[i],
                                              seq(1, nchar(x$gz_header[i]), 2),
                                              seq(2, nchar(x$gz_header[i]), 2)), 16L))
            writeBin(.gz_rebuild(header, content, x$gz_level[i]), target)
          }
          # also for the form "gzip": a file another zlib wraps to other
          # bytes still shows its content is the original's (#777)
          if (verify && (grepl("-content$", x$form[i]) || x$form[i] == "gzip") && !is.na(x$content_sha256[i]))
            out$content_identical[i] <- identical(
              .archive_content_hash(target, if (x$form[i] == "gzip") "gzip-content" else x$form[i], dest_dir),
              x$content_sha256[i])
          taken == x$stored_size[i]
        }
      }, error = function(e) FALSE)
      if (!is.null(dst)) try(close(dst), silent = TRUE)
      out$restored[i] <- isTRUE(ok)
      # where the stream stands now; NA when the failure left that unknown
      pos <- if (isTRUE(ok)) x$offset[i] + x$stored_size[i] else NA
    }
    close(con)
  }

  if (verify) {
    restored_hash <- .sha256_file(file.path(dest_dir, out$path))
    out$identical <- (restored_hash == x$sha256) %in% TRUE
  }
  if (!quiet) {
    if (verify) {
      exact <- sum(out$identical %in% TRUE)
      rewrapped <- sum(!(out$identical %in% TRUE) & out$content_identical %in% TRUE)
      message(sprintf("%d files restored: %d byte for byte identical to the original, %d with identical content compressed anew, %d differ",
                      sum(out$restored), exact, rewrapped, nrow(out) - exact - rewrapped))
    } else message(sum(out$restored), " files restored (not compared with the originals)")
  }
  invisible(out)
}

#' Store the downloaded-repository cache as compact archives
#'
#' Runs [repo_archive_pack()] for every repository folder of the cache and
#' writes one archive folder per repository under `archive_dir`. The cache is
#' only read. A repository that already has an archive is skipped, and one
#' whose archive has no list of contents is archived anew, so a run that was
#' stopped can be started again. A repository that cannot be archived is
#' reported and the run goes on.
#'
#' @param archive_dir folder to write the archives to
#' @param cache_dir the cache; default [repo_cache_dir()]
#' @param repos names of the repository folders to store; default all
#' @param ... passed to [repo_archive_pack()]
#'
#' @returns a data.frame with one row per repository, invisibly: `repo`,
#'   `files`, `stored`, `bytes` (all files), `bytes_stored` (the stored files
#'   as they are in the cache), `bytes_archive` and `error` (the message of a
#'   repository that could not be archived, NA for the others; such a
#'   repository is also warned about and gets no archive folder)
#' @seealso [repo_archive_pack()], [repo_archive_unpack()]
#' @export
#' @keywords internal
#' @examples
#' cache <- file.path(tempdir(), "cache_example")
#' dir.create(file.path(cache, "osf.io_abcde"), recursive = TRUE)
#' write.csv(iris, file.path(cache, "osf.io_abcde", "data.csv"))
#' repo_cache_archive(file.path(tempdir(), "cache_example_archive"), cache_dir = cache)
repo_cache_archive <- function(archive_dir, cache_dir = repo_cache_dir(), repos = NULL, ...) {
  if (is.null(repos)) repos <- basename(list.dirs(cache_dir, recursive = FALSE))
  rows <- lapply(repos, function(repo) {
    target <- file.path(archive_dir, repo)
    finished <- file.exists(.archive_contents_file(target))
    # blocks without a list of contents: a run that was interrupted; before,
    # the next run stopped on it ("`archive_dir` is not empty") and archived
    # nothing after it (#777)
    if (!finished && dir.exists(target)) unlink(target, recursive = TRUE)
    x <- tryCatch(
      if (finished) .archive_read_contents(target)
      else repo_archive_pack(file.path(cache_dir, repo), target, ...),
      error = function(e) e)
    if (inherits(x, "error")) {
      # one repository that fails does not stop the others; its row says so
      warning(repo, ": ", conditionMessage(x), call. = FALSE)
      unlink(target, recursive = TRUE)
      return(data.frame(repo = repo, files = NA_integer_, stored = NA_integer_,
                        bytes = NA_real_, bytes_stored = NA_real_, bytes_archive = NA_real_,
                        error = conditionMessage(x), stringsAsFactors = FALSE))
    }
    stored <- x$keep & !is.na(x$block)
    data.frame(repo = repo, files = nrow(x), stored = sum(stored),
               bytes = sum(x$size, na.rm = TRUE), bytes_stored = sum(x$size[stored], na.rm = TRUE),
               bytes_archive = .metacheck_dir_size(target), error = NA_character_,
               stringsAsFactors = FALSE)
  })
  invisible(do.call(rbind, rows))
}
