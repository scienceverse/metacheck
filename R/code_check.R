# What bytes are when they are not text, from the first ones: saved R data
# compressed with gzip, bzip2 or xz, or zero bytes, which text does not have.
# NA for text, which includes UTF-16 (a byte order mark, or zero bytes in every
# other place). Authors save data under names ending in .R: 10.1111/2041-210X.13967's
# Training_Dataset_1.r is 109 MB of compressed R data, which code_check read as
# code for more than 35 minutes, and 10.1111/2041-210X.13897's bbs-btnw-bundle.R
# (#568).
.binary_kind_raw <- function(b) {
  b <- b[seq_len(min(length(b), 4096L))]
  if (!length(b)) return(NA_character_)
  starts <- function(x) length(b) >= length(x) && identical(b[seq_along(x)], x)
  if (starts(as.raw(c(0x1f, 0x8b)))) return("compressed with gzip (as R saves data)")
  # bzip2: "BZh", the block size 1-9, then the block's own mark, so a script
  # starting with "BZh" is not taken for one
  if (length(b) >= 10 && identical(b[1:3], charToRaw("BZh")) && b[4] %in% charToRaw("123456789") &&
      identical(b[5:10], as.raw(c(0x31, 0x41, 0x59, 0x26, 0x53, 0x59)))) return("compressed with bzip2")
  if (starts(as.raw(c(0xfd, 0x37, 0x7a, 0x58, 0x5a)))) return("compressed with xz")
  zero <- b == as.raw(0)
  if (!any(zero)) return(NA_character_)
  # UTF-16 or UTF-32 text: a byte order mark, or the zero bytes in every other place
  if (starts(as.raw(c(0xff, 0xfe))) || starts(as.raw(c(0xfe, 0xff)))) return(NA_character_)
  n <- length(b) - length(b) %% 2L
  if (n >= 4) {
    odd <- zero[seq(1L, n, 2L)]; even <- zero[seq(2L, n, 2L)]
    if (mean(odd) > 0.9 && mean(even) < 0.1 || mean(even) > 0.9 && mean(odd) < 0.1) return(NA_character_)
  }
  # R data saved without compression has zero bytes, as other binary files do
  "binary"
}

#' Read code from files
#'
#' @param file_path a file path or url to read in
#'
#' @returns a character vector of the file contents
#' @export
#'
#' @examples
#' file_path <- demofile("json")
#' text <- code_read(file_path)
code_read <- function(file_path) {
  # A genuinely empty (0-byte) local file crashes readr::guess_encoding()
  # itself, deep inside stringi (`if (stringi::stri_enc_isascii(lines))`,
  # given NA instead of a length-one logical), with the generic, misleading
  # message "missing value where TRUE/FALSE needed" -- confirmed live against
  # real 0-byte files from real GitHub repositories (e.g.
  # olgaviedma/LadderFuelsR's R/foofy.R), not an artefact of how the file
  # arrived locally. There is nothing to guess an encoding FOR in an empty
  # file, so this is checked directly rather than caught after the fact.
  # file.exists()/file.size() are meaningless for `file_path` as a remote URL
  # (fetched with curl below), so this only applies when the path resolves
  # to a real local file; a URL falls through to the code below.
  if (file.exists(file_path) && file.size(file_path) == 0) return(character(0))

  # The file's bytes, turned into UTF-8 by base R's iconv() from the encoding
  # readr guesses. readr::read_lines() with that encoding is not used: on a
  # byte the encoding leaves undefined, vroom raises "Invalid multibyte
  # sequence" and then crashes R itself while unwinding from that error,
  # tryCatch() or not (vroom 1.7.1). A 6-byte file "ab\x81cd", guessed as
  # windows-1252 (which has no character 0x81), was enough; on metacheck's
  # SURF server a README in the freetype sources of a Zenodo repository
  # stopped the whole check. iconv() writes such a byte as "<81>" instead.
  #
  # curl_fetch_memory() does not fail on an HTTP error, so the status is
  # checked here: else a missing file's error page was read as its code (a
  # github.com 404 gave 682 lines of HTML), where readLines() used to stop and
  # code_check recorded the file as not read.
  raw <- if (file.exists(file_path)) {
    readBin(file_path, "raw", file.size(file_path))
  } else {
    # a space in the address encoded (#667)
    resp <- curl::curl_fetch_memory(utils::URLencode(file_path))
    if (resp$status_code >= 400)
      stop(sprintf("cannot open URL '%s': HTTP status was %d",
                   file_path, resp$status_code), call. = FALSE)
    resp$content
  }
  if (!length(raw)) return(character(0))
  # not text, such as R data saved under a name ending in .R: no lines, marked,
  # instead of decoding and scanning megabytes of it as code (#568)
  binary <- .binary_kind_raw(raw)
  if (!is.na(binary)) return(structure(character(0), binary = binary))
  # Bytes that are valid UTF-8 (ASCII included) are read as UTF-8 without a
  # guess. readr's guess needs stringi, whose compiled part can be installed
  # but fail to load (a copy built for another Ubuntu version: #620); then
  # every script read as no lines. A file with zero bytes is left to the guess,
  # as it may be UTF-16 or UTF-32.
  enc <- if (!any(raw == as.raw(0)) && validUTF8(rawToChar(raw))) "UTF-8" else {
    g <- tryCatch(readr::guess_encoding(raw)$encoding, error = \(e) "latin1")
    if (length(g) && !is.na(g[[1]])) g[[1]] else "UTF-8"
  }

  # NUL bytes cannot be in an R string (base R's skipNul); in UTF-16 and
  # UTF-32 they are part of the characters
  if (!grepl("^UTF-?(16|32)", toupper(enc))) raw <- raw[raw != as.raw(0)]
  to_utf8 <- function(from) {
    tryCatch(iconv(list(raw), from = from, to = "UTF-8", sub = "byte")[[1]],
             error = \(e) NA_character_)
  }
  text <- to_utf8(enc)
  if (is.na(text)) text <- to_utf8("latin1")   # an encoding name iconv() does not know
  text <- sub("^\uFEFF", "", text)             # a byte order mark
  # U+FFFE and U+FFFF are no characters, and tolower() and toupper() stop on
  # them ("invalid input in 'utf8towcs'"): in a string of the spaCy sources of
  # a Zenodo record, one stopped the whole reproducibility check (EdArXiv
  # dbm8w_v1). They become U+FFFD, the replacement character.
  text <- gsub("[\uFFFE\uFFFF]", "\uFFFD", text)
  file_lines <- strsplit(text, "\r\n|\r|\n")[[1]]
  # Remove any NA entries resulting from failed conversions
  file_lines <- file_lines[!is.na(file_lines)]

  return(file_lines)
}

# A code file without a local copy, fetched from its web address into a
# temporary file that stops at `max_file_size` MB, so that code_check's read
# from the web stays within the download limits: it read the whole file into
# memory, also a file left out for its size (#699). Returns the temporary
# file's path, or `url` itself when it is not a web address; stops with the
# reason when the file cannot be fetched, worded as code_read()'s errors.
# The file keeps its extension, which the readers of .Rmd, .qmd and .ipynb
# files use.
.code_fetch_capped <- function(url, file_name, max_file_size = Inf,
                               skip_on_api_limit = FALSE) {
  # A file inside an archive has no address of its own: it was read as the
  # address "NA", which waited 10 seconds for the name to be looked up
  if (is.na(url) || !nzchar(url)) {
    stop("it has no web address of its own (such as a file inside an archive), ",
         "so it is read only when downloaded (download = TRUE)", call. = FALSE)
  }
  if (!grepl("^https?://", url)) return(url)
  max_bytes <- if (is.numeric(max_file_size) && length(max_file_size) == 1 &&
                   is.finite(max_file_size)) max_file_size * 1024 * 1024 else Inf
  ext <- tools::file_ext(file_name %||% "")
  tmp <- tempfile(fileext = if (!is.na(ext) && nzchar(ext)) paste0(".", ext) else "")
  err <- .download_capped(url, tmp, max_bytes = max_bytes,
                          skip_on_api_limit = skip_on_api_limit)
  if (identical(attr(err, "over_cap"), TRUE)) {
    stop(sprintf("it was not read, because it is larger than the %s MB per-file limit (max_file_size)",
                 .cap_num(max_file_size)), call. = FALSE)
  }
  # an empty file is read as no lines, as code_read() reads it
  if (identical(err, "empty response")) {
    file.create(tmp)
    return(tmp)
  }
  if (!is.na(err)) {
    if (grepl("^HTTP [0-9]+$", err))
      stop(sprintf("cannot open URL '%s': HTTP status was %s", url, sub("^HTTP ", "", err)),
           call. = FALSE)
    stop(sprintf("cannot open URL '%s': %s", url, err), call. = FALSE)
  }
  tmp
}


# The language a Jupyter notebook's code cells are written in.
#
# Jupyter is kernel-agnostic: the same ".ipynb" extension is used for Python,
# R, Julia, and others, and a psychology repository genuinely contains both
# (in a real 144-notebook corpus: 126 Python, 7 R). The kernel is declared
# INSIDE the file, in metadata$kernelspec$language (or, for older notebooks,
# metadata$language_info$name), so it is read rather than guessed. Every one
# of those 144 notebooks carried one of those two fields.
#
# Only the metadata is parsed, not the whole document: notebooks reach several
# MB once outputs are stored, and reading a 2.4MB JSON just to learn one word
# is wasteful when code_lang() is called on every file in a repository.
#
# Returns "Python" PROVISIONALLY when the file is not on disk (code_check
# first calls code_lang() on bare file names, before downloading): a notebook
# must still count as code to be downloaded at all. code_check reads the
# language again from the downloaded file. A notebook that is on disk gets the
# language it declares: "R", "Python", or another kernel's own language
# ("Julia", ...; see .kernel_language()), never "Python" by default -- since
# Python notebooks are now run, a Julia notebook labelled Python would be
# syntax-checked and run as Python (#480). NA when it declares no language or
# cannot be read.
#
# @param file_name path to a .ipynb file
# @returns "R", "Python", another language name, or NA
.ipynb_lang <- function(file_name) {
  if (length(file_name) != 1 || is.na(file_name) ||
      !file.exists(file_name)) return("Python")

  txt <- tryCatch(code_read(file_name), error = function(e) NULL)
  if (is.null(txt) || !length(txt)) return(NA_character_)

  nb <- tryCatch(jsonlite::fromJSON(paste(txt, collapse = "\n"),
                                    simplifyVector = FALSE),
                 error = function(e) NULL)
  if (is.null(nb)) return(NA_character_)

  # a notebook that is not a JSON object, or has malformed metadata, gives no
  # language instead of stopping code_check ("$ operator is invalid", U68)
  lang <- tryCatch(
    nb$metadata$kernelspec$language %||%
      nb$metadata$language_info$name %||%
      nb$metadata$kernelspec$name %||% "",
    error = function(e) "")
  .kernel_language(as.character(lang)[[1]] %||% "")
}

# metacheck's label for a Jupyter kernel's (or Quarto engine's) declared
# language: "R" ("r", or "ir", the IRkernel's NAME, seen on older notebooks
# whose kernelspec$language is absent), "Python" (any "python"/"python3"/
# "ipython"), "MATLAB", "SAS", "Stata" (labels code_check already uses), and
# otherwise the language's own name in title case ("julia" -> "Julia"). NA
# for an empty value.
.kernel_language <- function(lang) {
  lang <- tolower(trimws(lang %||% ""))
  if (is.na(lang) || !nzchar(lang)) return(NA_character_)
  if (lang %in% c("r", "ir")) return("R")
  if (grepl("^(i?python|py)", lang)) return("Python")
  if (grepl("^julia", lang)) return("Julia")
  if (lang %in% c("matlab", "octave")) return("MATLAB")
  if (lang == "sas") return("SAS")
  if (grepl("^stata", lang)) return("Stata")
  tools::toTitleCase(lang)
}

# The language a Quarto document's code chunks are written in.
#
# Unlike .Rmd (an R Markdown document, R/knitr only by construction), .qmd is
# Quarto's own extension and is explicitly polyglot: the same rendering
# pipeline runs knitr (R) or Jupyter (Python, Julia, and other kernels)
# depending on what the document declares, mirroring .ipynb's own
# kernel-agnosticism (see .ipynb_lang() above) -- but unlike .ipynb, .qmd's
# language was previously assumed to be "R" unconditionally via
# .ext_registry's format lock (issue #180), so a Python-engine .qmd was
# purled with code_extract_r()/knitr::purl(), which only recovers ```{r}
# chunks and silently produced an empty or garbage R file for a paper that
# never ran any R at all.
#
# No real corpus example of a non-R .qmd was found in the local repo cache
# (every cached .qmd is R/knitr) -- this follows Quarto's own documented
# language-selection rules rather than a corpus-confirmed case the way
# .ipynb_lang() is:
#   1. YAML front matter `engine: jupyter` + a `jupyter:` kernel/kernelspec
#      field naming the language (e.g. `jupyter: python3`,
#      `jupyter: {kernelspec: {language: python}}`) -- checked first, since
#      it is the explicit, authoritative declaration when present.
#   2. Absent that, the language of the FIRST executable chunk fence
#      (```{python}, ```{r}, ```{julia}, ...) -- what Quarto itself infers
#      the primary engine from when no YAML engine is declared.
#   3. Absent both, "R": .qmd is RMarkdown's direct successor and the
#       overwhelming majority of real documents (and every cached example)
#      are knitr/R, so this stays the safe default -- also preserves the
#      existing code_lang() unit test, which checks "file.qmd" (a file that
#      does not exist on disk, so cannot be content-sniffed) and expects "R".
#
# Only R and Python are returned: those are the two languages metacheck's
# code_check pipeline has extractors for (code_extract_r() / code_extract_py()).
# A Julia/Observable-JS chunk fence is recognised as "not R" but reported as
# "R" (the fallback), since there is no metacheck check for those languages
# either way and misreporting the extractor to run is worse than running the
# (wrong) default one silently -- same trade-off .ipynb_lang() makes by
# collapsing every non-R kernel to "Python".
#
# @param file_name path to a .qmd file
# @returns "R", "Python", another language name, or NA (see .ipynb_lang())
.qmd_lang <- function(file_name) {
  if (length(file_name) != 1 || is.na(file_name) ||
      !file.exists(file_name)) return("R")

  txt <- tryCatch(code_read(file_name), error = function(e) NULL)
  if (is.null(txt) || !length(txt)) return("R")

  # YAML front matter is the block between the first "---" line and the next
  # "---" line. Quarto (like R Markdown) requires it to open the file, so it
  # is always the first fence if present at all.
  yaml_lang <- NA_character_
  if (grepl("^---\\s*$", txt[[1]])) {
    end <- which(grepl("^---\\s*$", txt[-1]))[1]
    if (!is.na(end)) {
      front_matter <- txt[2:end]
      yaml <- tryCatch(yaml::yaml.load(paste(front_matter, collapse = "\n")),
                       error = function(e) NULL)
      # a front matter that is a single value or a list ("just a title") has
      # no fields: yaml$jupyter stopped code_check (U68)
      jupyter <- if (is.list(yaml)) yaml$jupyter else NULL
      # `jupyter:` may be a bare kernel name ("python3") or a list with its
      # own kernelspec$language (the same shape .ipynb stores under
      # metadata$kernelspec$language).
      if (is.list(jupyter)) {
        yaml_lang <- jupyter$kernelspec$language %||% jupyter$language %||% NA_character_
      } else if (is.character(jupyter)) {
        yaml_lang <- jupyter
      }
      yaml_lang <- tolower(as.character(yaml_lang)[[1]] %||% NA_character_)
    }
  }
  if (!is.na(yaml_lang)) {
    # Bare Jupyter kernel names ("python3", "ir", "julia-1.9") as well as
    # language names ("python", "r") are both seen in the wild --
    # .kernel_language() normalises both forms. A declared engine other than
    # R or Python (e.g. Julia) is returned as itself rather than as R, so it
    # is never purled or run as R (#480).
    declared <- .kernel_language(yaml_lang)
    if (!is.na(declared)) return(declared)
  }

  # No (or unrecognised) YAML engine: fall back to the first executable
  # chunk fence, e.g. "```{python}" or "```{python 3}" (chunk options after
  # the language are allowed, hence no closing brace in the pattern).
  chunk <- grep("^```+\\s*\\{[a-zA-Z]+", txt, value = TRUE, perl = TRUE)[1]
  if (!is.na(chunk)) {
    chunk_lang <- regmatches(chunk, regexpr("(?<=\\{)[a-zA-Z]+", chunk, perl = TRUE))
    chunk_lang <- tolower(chunk_lang)
    if (length(chunk_lang) && grepl("^py", chunk_lang)) return("Python")
    if (length(chunk_lang) && chunk_lang == "julia") return("Julia")
  }

  "R"
}

# Why a file named as code is not code, from its first bytes, or NA when it
# is text. A file was taken for what its name says: saved R data and a PNG
# image named .R showed 0 code lines and no error, and an HTML page named .py
# was read as Python (#700). Whether a file is compressed or binary is decided
# by .binary_kind_raw(), as code_read() decides it: UTF-16 text, with or
# without a byte order mark, is text (it has zero bytes between its letters),
# and so is a script whose first letters are "BZh".
.code_not_text <- function(path) {
  b <- tryCatch(readBin(path, "raw", 8192L), error = function(e) raw(0))
  if (!length(b)) return(NA_character_)
  starts <- function(m) length(b) >= length(m) && identical(b[seq_along(m)], m)
  if (starts(as.raw(c(0x89, 0x50, 0x4e, 0x47)))) return("it is a PNG image, not code")
  if (starts(charToRaw("%PDF"))) return("it is a PDF file, not code")
  if (starts(as.raw(c(0x50, 0x4b, 0x03, 0x04)))) return("it is a zip archive, not code")
  kind <- .binary_kind_raw(b)
  if (identical(kind, "binary")) return("it holds binary data, not text")
  if (!is.na(kind)) return("it is a compressed file (such as saved R data), not code")
  # without the zero bytes of UTF-16, which rawToChar() does not take
  head_b <- b[seq_len(min(length(b), 1024L))]
  head_txt <- rawToChar(head_b[head_b != as.raw(0)])
  if (grepl("^[[:space:]]*<(!doctype html|html)", head_txt, ignore.case = TRUE, useBytes = TRUE))
    return("it is an HTML page, not code")
  NA_character_
}

#' Detect Code Language
#'
#' Detects code language used in files, only for languages metacheck currently processes (R, SAS, SPSS, Stata, Mplus).
#'
#' @param file_name a vector of file names
#'
#' @returns a vector of languages
#' @export
#'
#' @examples
#' file_name <- "file.R"
#' code_lang(file_name)
#'
#' file_name <- c("file.Rmd", "file.SAS", "file.r", "file.qmd", "file.txt")
#' code_lang(file_name)
code_lang <- function(file_name) {
  if (length(file_name) == 0) return(character(0))

  # a space at the end of a name ("analysis.R ", which Windows cannot even
  # store) hid the extension (#700)
  ext <- tolower(tools::file_ext(trimws(file_name, which = "right")))
  # ".ipynb" is a Jupyter notebook: JSON holding source in its code cells,
  # recovered by code_extract_py()/code_extract_r() the way an .Rmd/.qmd is
  # purled. Jupyter runs MANY kernels, so the extension alone does NOT fix the
  # language -- an .ipynb is as often R (the IRkernel) as Python in a
  # psychology repository. Confirmed against a real corpus: of 144 cached
  # notebooks, 126 declared Python and 7 declared R, every one of them via
  # metadata INSIDE the file. Two of those R notebooks (OSF s83qn) opened with
  # `library(rethinking)`, and calling them Python found zero packages in a
  # file that plainly loads five.
  #
  # Extension alone therefore only gets us "a notebook" (.ext_registry's own
  # code_lang column is NA for "ipynb" for exactly this reason);
  # .ipynb_lang() reads the declared kernel from the file when it is
  # available locally. This mirrors how a ".out" is classified by extension
  # and then CORRECTED by content once downloaded (see .ext_registry,
  # R/data_check_helpers.R) -- name first, content decides. Python is the
  # fallback when the file cannot be read (a URL, not yet downloaded), since
  # it is by far the more common kernel.
  #
  # ".qmd" is Quarto, and (unlike ".Rmd") explicitly polyglot -- the extension
  # alone only gets us "a Quarto document", the same way ".ipynb" only gets us
  # "a notebook" above. .ext_registry's own code_lang column is NA for "qmd"
  # for exactly this reason; .qmd_lang() reads the declared/inferred engine
  # from the file when it is available locally (issue #180).
  #
  # All names are looked up at once: one call of this function per name took
  # 4.4 s for a listing of 20,000 files.
  lang <- .ext_registry$code_lang[match(ext, .ext_registry$ext)]
  for (i in which(ext == "ipynb")) lang[i] <- .ipynb_lang(file_name[[i]])
  for (i in which(ext == "qmd")) lang[i] <- .qmd_lang(file_name[[i]])
  if (length(file_name) > 1) names(lang) <- file_name
  lang
}

# Files inside a renv/ folder were written by the renv package, not by the
# authors: renv/activate.R (run by the project's .Rprofile to set up its
# package library) and, when the folder is shared in full, renv/library/ with
# the R files of every installed package. code_check and reproducibility_check
# leave them out, so they are not counted, checked or run as the paper's code
# (#548). renv.lock sits next to the renv/ folder, not in it, so it is still
# found as a version pin.
#
# The folder is in file_path ("renv/activate.R", also for a local folder and
# a .zip member: "project.zip/renv/activate.R"); file_name holds the base
# name only, so it is used just when a row has no file_path.
#
# Returns TRUE per row of `files` (a code_check/repo_check table).
.in_renv_folder <- function(files) .in_folder(files, "renv")

# Whether each path is code by others that a deposit bundles, so it is not
# judged as the authors' own code (#648, K5): a folder that by convention holds
# other people's software (node_modules, vendor, third_party, external,
# site-packages, Stata's ado folders such as extra_ados/, MATLAB toolboxes/), a
# folder named after a release of a program ("jspsych-6.3.1/", "ANTs-2.4.3/",
# unpacked rather than written), or minified JavaScript (".min.js", which no
# one writes by hand). In 8 of 132 preprints such code was counted and checked
# as the authors': 52 of 56 code files in one were jsPsych, 27 of 43 in another
# Stata packages. `path` is a file's path in its deposit (or its name).
# A folder named after a release is by others only when the repository
# (`group`) also holds code (`is_code`) outside it: the authors' own code
# released from GitHub unpacks into such a folder as well
# ("takotsubo_ami_ai_ecg-v0.4.0/", "Coronial-NLP-Analysis-v2.1.0/": the only
# two such folders in 620 medRxiv papers, both the authors' code), while a
# library sits beside the code that uses it. `is_code` NULL counts every path
# as code, `group` NULL every path as one repository.
.others_code_folder_pat <- paste0(
  "(^|/)(node_modules|bower_components|vendor|vendored|third[_ -]?party|external|extern|",
  "site-packages|dist-packages|ados?|[a-z0-9]+_ados?|toolboxes)/")
.release_folder_pat <- "^[a-z][a-z0-9_.]*-v?[0-9]+(?:[.][0-9]+)+$"

# Whether each path is in a folder that a package manager fills with the
# software a project installs (npm's node_modules, Bower, jspm, Python's
# site-packages and dist-packages, renv's library) or with compiled copies
# (Python's __pycache__). Nothing in it is the authors' own, not even a file
# that reads as data (a package's package.json) or a README: one jsPsych
# project's node_modules held 1,130 of those besides its code (#756). Unlike
# vendor/ or external/, which can hold data, these folders are left out as a
# whole when an archive is unpacked (.archive_keep()).
.installed_software_folder_pat <- paste0(
  "(^|/)(node_modules|bower_components|jspm_packages|site-packages|dist-packages|",
  "__pycache__|renv/library)/")
.in_installed_software_folder <- function(path) {
  p <- gsub("\\\\", "/", ifelse(is.na(path), "", path))
  grepl(.installed_software_folder_pat, p, ignore.case = TRUE, perl = TRUE)
}

.is_others_code_path <- function(path, is_code = NULL, group = NULL) {
  p <- gsub("\\\\", "/", ifelse(is.na(path), "", path))
  out <- grepl(.others_code_folder_pat, p, ignore.case = TRUE, perl = TRUE) |
    grepl("[.]min[.]js$", p, ignore.case = TRUE)
  # the innermost folder named after a release, in small letters (NA: none)
  folders <- lapply(strsplit(tolower(p), "/", fixed = TRUE), function(s) utils::head(s, -1))
  release <- vapply(folders, function(s) {
    hit <- s[grepl(.release_folder_pat, s, perl = TRUE)]
    if (length(hit)) hit[[length(hit)]] else NA_character_
  }, character(1))
  cand <- which(!out & !is.na(release))
  if (!length(cand)) return(out)
  is_code <- if (is.null(is_code)) rep(TRUE, length(p)) else is_code %in% TRUE
  group <- if (is.null(group)) rep("", length(p)) else ifelse(is.na(group), "", as.character(group))
  own <- is_code & !out   # code that may be the authors' own
  key <- paste(group, release, sep = "\r")
  for (k in unique(key[cand])) {
    i <- cand[key[cand] == k]
    g <- group[[i[[1]]]]; r <- release[[i[[1]]]]
    others <- which(own & group == g)
    out[i] <- any(vapply(folders[others], function(s) !r %in% s, logical(1)))
  }
  out
}
.in_others_code_folder <- function(files) {
  if (!nrow(files)) return(logical(0))
  p <- files$file_path %||% rep(NA_character_, nrow(files))
  .is_others_code_path(ifelse(is.na(p) | !nzchar(p), files$file_name %||% NA_character_, p),
                       is_code = !is.na(files$language %||% rep(NA_character_, nrow(files))),
                       group = files$repo_url %||% files$paper_id) |
    .in_installed_software_rows(files)
}

# Whether each file (a row of a code_check/repo_check table) is in a folder
# that a package manager fills (.in_installed_software_folder()): its README,
# .html help or coverage pages and code are the installed software's, never
# the authors'. code_check does not download them one by one: one deposit
# had 380 READMEs and 16 .html pages in node_modules, each fetched to look for
# a sessionInfo() or an analysis report, at one file a second (#920).
.in_installed_software_rows <- function(files) {
  if (!nrow(files)) return(logical(0))
  p <- files$file_path %||% rep(NA_character_, nrow(files))
  .in_installed_software_folder(ifelse(is.na(p) | !nzchar(p), files$file_name %||% NA_character_, p))
}

# Whether each file is in a folder of this name, at any depth.
.in_folder <- function(files, folder) {
  if (!nrow(files)) return(logical(0))
  p <- files$file_path %||% rep(NA_character_, nrow(files))
  p <- ifelse(is.na(p) | !nzchar(p), files$file_name %||% NA_character_, p)
  grepl(paste0("(^|/)", folder, "/"), gsub("\\\\", "/", p), ignore.case = TRUE)
}

# code_check() previously called download_repo_files() up to five separate
# times: once each inside .code_expand_spv()/.code_expand_smcl()/
# .code_expand_mplus()/.code_expand_html() (each downloading only its own
# extension's candidate rows), then again for the main `checked_files` set.
# Every one of those calls hits the same on-disk cache keyed by
# repo_url/file_path, so back-to-back calls do not re-download shared files --
# but each is still a separate function call, a separate cap/gating pass, and
# (for a repo close to its max_download_size budget) an ordering-dependent
# partial fill, since download_repo_files() spends a repo's remaining budget
# on whichever candidate set it sees first.
#
# .code_predownload() removes that ordering dependence and the redundant call
# overhead: it unions the candidate rows for all five downstream steps (spv,
# smcl, mplus, html, and every "checked" language) BEFORE any of them run,
# and downloads that union in ONE download_repo_files() call. Each of the
# four .code_expand_*() functions, and the main download step in
# inst/modules/code_check.R, keep their own `need_dl` check afterwards -- with
# file_location already populated here, that check simply finds nothing left
# to do and is a no-op, so their standalone behaviour (including being
# callable/testable on their own, outside code_check()) is unchanged.
.code_predownload <- function(all_files, max_file_size, max_download_size,
                              cache, skip_on_api_limit = FALSE,
                              max_files_per_repo = Inf) {
  # spv/smcl/out are output-typed formats whose embedded syntax the
  # .code_expand_*() steps below recover as a sibling code file (see their own
  # comments); html/htm is not in .ext_registry at all (an .html's data_check
  # type is decided by keyword/content, never format-locked), so it stays an
  # explicit extension check here rather than a registry lookup. The language
  # set is every code_lang code_lang() can return, read from the registry
  # (plus "Python", which .ipynb_lang()'s content-sniff can also produce, and
  # "JASP"/"jamovi", which are archives never downloaded as checked CODE by
  # code_check() -- excluded here on purpose, same as before this refactor).
  code_langs <- setdiff(unique(stats::na.omit(.ext_registry$code_lang)),
                        c("JASP", "jamovi"))
  is_candidate <- grepl("\\.(spv|smcl|out|html?)$", all_files$file_name, ignore.case = TRUE) |
    all_files$language %in% union(code_langs, "Python")
  # When the code will run, this first download also fetches what the run needs
  # (data, models, configuration), so no host is asked for the repository twice
  # (see .download_for_run())
  if (.download_for_run()) is_candidate <- is_candidate | .run_download_want(all_files, max_download_size)
  # A row has a real file_url, OR (for a member of a zip repo_check's own peek
  # already expanded) an archive_url + archive_member pair instead --
  # download_repo_files() fetches that member on its own via a byte-range
  # request, without downloading the rest of the archive. See data_check.R's
  # identical has_target for the full rationale.
  has_target <- (!is.na(all_files$file_url) & nzchar(all_files$file_url %||% "")) |
    (!is.na(all_files$archive_url %||% NA_character_) &
       nzchar(all_files$archive_url %||% "") &
       !is.na(all_files$archive_member %||% NA_character_))
  # renv's own files are left out of code_check, so they are not downloaded
  # either: a shared renv/library/ would otherwise spend the repository's
  # download budget before the paper's own code. Nor the files of a folder of
  # installed software such as node_modules (#920)
  need_dl <- is_candidate & !.in_renv_folder(all_files) &
    !.in_installed_software_rows(all_files) &
    (is.na(all_files$file_location) | !nzchar(all_files$file_location %||% "")) &
    has_target
  if (!any(need_dl)) return(all_files)

  # The FULL listing (for the file count and the choice of files for the budget, #699), not just the need_dl subset
  # passed below -- see download_repo_files()'s own repo_listing roxygen
  # for why an oversized repo can otherwise slip through max_files_per_repo.
  dl <- tryCatch(
    download_repo_files(all_files[need_dl, , drop = FALSE],
                        max_file_size = max_file_size,
                        max_download_size = max_download_size,
                        max_files_per_repo = max_files_per_repo,
                        repo_listing = all_files, cache = cache,
                        skip_on_api_limit = skip_on_api_limit),
    error = function(e) NULL)
  if (!is.null(dl)) all_files$file_location[need_dl] <- dl$file_location
  attr(all_files, "gated") <- attr(dl, "gated")
  attr(all_files, "oversize_skipped") <- attr(dl, "oversize_skipped")
  attr(all_files, "failed") <- attr(dl, "failed")
  all_files
}

# For every output file in `all_files` whose name matches `ext_regex`:
# download it (reusing the same download_repo_files() path/cache/size-cap
# options code_check() already uses for .sps/.R/etc.), recover its syntax as
# a sibling code file with `export` (which returns the new file's path, or
# NA), and append ONE synthetic row per recovered code file to the returned
# data.frame. That row then flows through the REST of code_check() completely
# unmodified: code_lang() maps the recovered file's extension to its language,
# so the recovered syntax is read, checked for comments/absolute paths/library
# lines, etc. exactly like any author-saved code file would be. The output
# file itself is still never checked as code (it stays classed
# data_type = "output"; see .data_check_types()), only the syntax RECOVERED
# from it becomes a checked code file.
#
# Files that fail to download, don't decode, or have no recoverable syntax
# are silently skipped (no row added) -- an output file with no usable syntax
# is not an error, since most of its content is legitimately just rendered
# tables.
.code_expand_output <- function(all_files, ext_regex, export,
                                max_file_size, max_download_size,
                                cache, skip_on_api_limit = FALSE,
                                max_files_per_repo = Inf) {
  # not in renv's folder or in other installed software (as in .code_expand_html())
  is_out <- grepl(ext_regex, all_files$file_name, ignore.case = TRUE) &
    !.in_renv_folder(all_files) & !.in_installed_software_rows(all_files)
  if (!any(is_out)) return(all_files)

  out_files <- all_files[is_out, , drop = FALSE]
  need_dl <- is.na(out_files$file_location) | !nzchar(out_files$file_location %||% "")
  if (any(need_dl) && "file_url" %in% names(out_files)) {
    # The FULL listing (for the file count and the choice of files for the budget, #699) (all_files), not just this
    # subset -- see download_repo_files()'s repo_listing roxygen.
    dl <- tryCatch(
      download_repo_files(out_files[need_dl, , drop = FALSE],
                          max_file_size = max_file_size,
                          max_download_size = max_download_size, cache = cache,
                          max_files_per_repo = max_files_per_repo,
                          repo_listing = all_files,
                          skip_on_api_limit = skip_on_api_limit),
      error = function(e) NULL)
    if (!is.null(dl)) out_files$file_location[need_dl] <- dl$file_location
  }

  new_rows <- list()
  for (i in seq_len(nrow(out_files))) {
    loc <- out_files$file_location[i]
    if (is.na(loc) || !nzchar(loc) || !file.exists(loc)) next
    code_path <- tryCatch(export(loc), error = function(e) NA_character_)
    if (is.na(code_path)) next
    # not when that code file is there itself ("m1.inp" beside "m1.out", as
    # Mplus names its output): it was counted and listed twice
    beside <- all_files$repo_url %in% out_files$repo_url[i] &
      dirname(all_files$file_path %||% all_files$file_name) %in%
        dirname(out_files$file_path[i] %||% out_files$file_name[i])
    if (tolower(basename(code_path)) %in% tolower(basename(all_files$file_name[beside]))) next

    row <- out_files[i, , drop = FALSE]
    row$file_name <- basename(code_path)
    row$file_path <- file.path(dirname(out_files$file_path[i] %||% out_files$file_name[i]),
                               "code", basename(code_path))
    # the output file it came from (FAIR_repo() keeps the code, and says so)
    row$recovered_from <- out_files$file_path[i] %||% out_files$file_name[i]
    row$file_location <- code_path
    row$file_url <- NA_character_
    row$file_size <- file.size(code_path)
    new_rows[[length(new_rows) + 1L]] <- row
  }
  if (!length(new_rows)) return(all_files)
  dplyr::bind_rows(all_files, new_rows)
}

# SPSS output (".spv"): its embedded syntax is recovered as a ".sps" file
# (.spv_export_syntax(), R/spv.R).
.code_expand_spv <- function(all_files, ...) {
  .code_expand_output(all_files, "\\.spv$", .spv_export_syntax, ...)
}

# A Stata log (".smcl"): the commands it echoes are its own verbatim syntax,
# recovered as a ".do" file (.smcl_export_syntax(), R/stata.R).
.code_expand_smcl <- function(all_files, ...) {
  .code_expand_output(all_files, "\\.smcl$", .smcl_export_syntax, ...)
}

# Mplus output (".out"): its verbatim "INPUT INSTRUCTIONS" block is recovered
# as an ".inp" file (.mplus_export_syntax(), R/mplus.R).
.code_expand_mplus <- function(all_files, ...) {
  .code_expand_output(all_files, "\\.out$", .mplus_export_syntax, ...)
}

# For every ".html" file in `all_files`, download it (reusing the same
# download_repo_files() path/cache/size-cap options code_check() already uses
# for .sps/.R/etc.) and content-sniff it (.html_sniff_kind(), R/html-output.R)
# to tell rendered R Markdown / Quarto (pandoc/knitr) analysis output apart
# from a Stata log translated to HTML, a jsPsych/psiTurk task-runner page, or
# a project documentation site — unlike .spv/.smcl/.out, ".html" carries NO
# format-locked signal from its extension alone (see R/html-output.R's file
# header), so every candidate is downloaded and checked rather than only ones
# already classified some other way.
#
# For the "rmd" kind, the ORIGINAL R source sits verbatim inside the rendered
# document and is recovered as a sibling ".R" file (.html_export_r_source(),
# R/html-output.R) — the same "recover a checkable code file" idea as
# .code_expand_spv()/.code_expand_smcl()/.code_expand_mplus(). For "stata",
# NO recovery is attempted (the real markup has not been confirmed against a
# genuine example; see R/html-output.R) — only the .html itself is
# reclassified data_type = "output" downstream (R/data_check_helpers.R), same
# as any other detected output. An .html that sniffs as neither kind is left
# completely alone: no row is added, and its classification is whatever
# data_classify_files() already gave it (see the name-based "output" rule
# there for the OTHER trigger — a filename literally containing "output" —
# which does not require downloading/sniffing at all).
.code_expand_html <- function(all_files, max_file_size, max_download_size,
                              cache, skip_on_api_limit = FALSE,
                              max_files_per_repo = Inf) {
  # not the help pages and vignettes of the packages in a shared renv/library/:
  # renv's own files are left out of code_check (see .in_renv_folder())
  # nor those of a folder of installed software such as node_modules (#920)
  is_html <- grepl("\\.html?$", all_files$file_name, ignore.case = TRUE) &
    !.in_renv_folder(all_files) & !.in_installed_software_rows(all_files)
  if (!any(is_html)) return(all_files)

  html_files <- all_files[is_html, , drop = FALSE]
  need_dl <- is.na(html_files$file_location) | !nzchar(html_files$file_location %||% "")
  if (any(need_dl) && "file_url" %in% names(html_files)) {
    # The FULL listing (for the file count and the choice of files for the budget, #699) (all_files), not just this
    # html-only subset -- see download_repo_files()'s repo_listing roxygen.
    dl <- tryCatch(
      download_repo_files(html_files[need_dl, , drop = FALSE],
                          max_file_size = max_file_size,
                          max_download_size = max_download_size, cache = cache,
                          max_files_per_repo = max_files_per_repo,
                          repo_listing = all_files,
                          skip_on_api_limit = skip_on_api_limit),
      error = function(e) NULL)
    if (!is.null(dl)) html_files$file_location[need_dl] <- dl$file_location
  }

  # The R Markdown or Quarto file an .html was knitted from, when the deposit
  # has it (the same name, in the same repository): its code is then checked
  # and run from that file, and the copy recovered from the .html was counted
  # and run a second time (#648, q7pnw_v3: 4 R files and 4 runs for 2
  # analyses). In the 563 stored reports, 174 .html files in 48 papers had an
  # .Rmd or .qmd of the same name.
  stem <- function(x) tolower(sub("\\.[^.]*$", "", basename(x)))
  # also a plain .R script, which rmarkdown::render() knits as well (r89cq_v1:
  # MOS01_osf_raport.R beside MOS01_osf_raport.html; #648)
  src_rows <- grepl("\\.(rmd|qmd|r)$", all_files$file_name, ignore.case = TRUE)
  src_key <- paste(all_files$repo_url[src_rows] %||% "", stem(all_files$file_name[src_rows]), sep = "\r")
  has_source <- paste(html_files$repo_url %||% "", stem(html_files$file_name), sep = "\r") %in% src_key

  new_rows <- list()
  html_kind <- rep(NA_character_, nrow(html_files))
  for (i in seq_len(nrow(html_files))) {
    loc <- html_files$file_location[i]
    if (is.na(loc) || !nzchar(loc) || !file.exists(loc)) next
    html_kind[i] <- tryCatch(.html_sniff_kind(loc), error = function(e) NA_character_)
    if (is.na(html_kind[i]) || html_kind[i] != "rmd") next
    if (has_source[i]) next

    r_path <- tryCatch(.html_export_r_source(loc), error = function(e) NA_character_)
    if (is.na(r_path)) next

    row <- html_files[i, , drop = FALSE]
    row$file_name <- basename(r_path)
    row$file_path <- file.path(dirname(html_files$file_path[i] %||% html_files$file_name[i]),
                               "code", basename(r_path))
    # the output file it came from (FAIR_repo() keeps the code, and says so)
    row$recovered_from <- html_files$file_path[i] %||% html_files$file_name[i]
    row$file_location <- r_path
    row$file_url <- NA_character_
    row$file_size <- file.size(r_path)
    new_rows[[length(new_rows) + 1L]] <- row
  }

  # Reclassify each ORIGINAL .html row's data_type from its sniffed kind, when
  # the table already carries that column (repo_check's table does not; a
  # caller that ran data_check first, and so has data_type, gets it updated
  # here too rather than only on the synthetic .R row's own — absent —
  # classification). Both "rmd" and "stata" mean "this IS rendered output".
  if ("data_type" %in% names(all_files)) {
    sniffed <- !is.na(html_kind)
    if (any(sniffed))
      all_files$data_type[which(is_html)[sniffed]] <- "output"
  }

  if (!length(new_rows)) return(all_files)
  dplyr::bind_rows(all_files, new_rows)
}

# For every UNEXPANDED ".zip" row in `all_files` (the archive still appears as
# one row, never downloaded), peek inside it (zip_peek(), R/zip-peek.R -- the
# same remote-range-request mechanism repo_check's own peek_zips uses) and
# fetch ONLY the members code_lang() recognises as code, through
# download_repo_files()'s archive members (a per-member byte-range fetch that
# never downloads the rest of the archive, or one download of the whole zip
# when that is cheaper), within the repository's budget (#699). One new row is appended per
# recovered code file, exactly like .code_expand_spv()/_smcl()/_html(); the
# original ".zip" row is left in place (code_lang(".zip") is NA, so it is
# never itself checked as code).
#
# This makes code-file DISCOVERY inside a zip independent of repo_check's own
# peek_zips setting and of whether data_check ran first in the pipeline (see
# .code_expand_zip()'s sibling fix, Gap 1, in inst/modules/code_check.R,
# which reads data_check's already-expanded structure when available): a
# caller running code_check() alone, or after repo_check(peek_zips = FALSE),
# still gets real member names and content rather than nothing. See issue
# #383 (Gap 2).
#
# A row already carrying real per-member rows (from data_check's own
# expansion, or a caller-provided local_path) has no ".zip" file_name left to
# match here -- data_check's expansion DROPS the archive's own row once
# expanded (see zip-peek.R's .expand_zip()/.archive_rows()) -- so this step
# is a no-op whenever Gap 1 already supplied the real files, and only does
# work for the case Gap 1 cannot cover (data_check did not run first).
#
# A zip whose file_location is a file on disk is listed and extracted from that
# file instead, with no request (e.g. a zip inside a ResearchBox, whose box is
# downloaded whole; see .zip_local_source(), R/zip-peek.R).
#
# A zip with no file_url (the user's own, from `local_path`) is unpacked on
# disk with .expand_zip(), as data_check unpacks it, and its code files are
# added (#757); before, it was skipped, and code_check found no code in it.
#
# A zip with a file_url is skipped when zip_peek() cannot list it (host does not support range
# requests, or the central directory is not in the tail -- see zip_peek()'s
# own NULL-return cases); such a row is left for the normal download path,
# which will fetch the whole archive and (if data_check expands it) recover
# its contents that way instead.
.code_expand_zip <- function(all_files, skip_on_api_limit = FALSE, cache = FALSE,
                             max_download_size = 500, max_file_size = 100,
                             max_files_per_repo = Inf) {
  has_url <- !is.na(all_files$file_url) & nzchar(all_files$file_url %||% "")
  # A zip of the user's own (`local_path` is the zip, or a folder holding
  # it), which has no file_url, is unpacked on disk as data_check unpacks it
  # (.expand_zip()), three levels deep: it was left to data_check, so
  # code_check found no code in a zip data_check read (#757)
  loc <- all_files$file_location %||% rep(NA_character_, nrow(all_files))
  own <- .is_zip(all_files$file_name) & !has_url & !is.na(loc) & nzchar(loc) &
    file.exists(loc) & !.in_renv_folder(all_files)
  if (any(own)) {
    own_rows <- .code_expand_inner_zips(all_files[own, , drop = FALSE], all_files,
                                        cache = cache, max_file_size = max_file_size,
                                        max_download_size = max_download_size, levels = 3L)
    all_files <- dplyr::bind_rows(all_files, own_rows)
    has_url <- !is.na(all_files$file_url) & nzchar(all_files$file_url %||% "")
  }
  # A zip already on disk (a ResearchBox box is downloaded and unpacked whole
  # by repo_check, so a zip inside it has file_location set and the box's web
  # page as file_url) is read from the file: peeking at the web page only
  # earned a 406 answer (verified 2026-10-13). See .zip_local_source().
  # Only rows with a file_url here; a zip of the user's own is unpacked above.
  local_src <- .zip_local_source(all_files)
  # A zip repo_check did not open because a sample of its group was
  # (`similar_to`, #864) holds no code: the sample is only trusted when its
  # zips held no code file and no zip (.zip_sample_similar()).
  similar <- !is.na(all_files$similar_to %||% rep(NA_character_, nrow(all_files)))
  # nor one in a folder whose code is left out below
  is_zip <- grepl("\\.zip$", all_files$file_name, ignore.case = TRUE) & has_url & !similar &
    !.in_renv_folder(all_files) & !.in_installed_software_rows(all_files)
  if (!any(is_zip)) return(all_files)

  req <- list()
  for (i in which(is_zip)) {
    url <- if (!is.na(local_src[i])) local_src[i] else all_files$file_url[i]
    # The listing's own size, where it gave one, saves a HEAD request per
    # archive (see zip_peek()'s `size`).
    zip_size <- all_files$file_size[i] %||% NULL
    peek <- tryCatch(zip_peek(url, cache = cache, skip_on_api_limit = skip_on_api_limit,
                              size = zip_size),
                     error = function(e) NULL)
    if (is.null(peek) || nrow(peek) == 0) next   # host/host-state can't be peeked

    # renv's own files are left out of code_check, so they are not fetched,
    # nor is other installed software the zip holds (node_modules, #920).
    # A zip inside the zip is fetched too, and its code files are taken out
    # of it below (zips inside zips were not opened, #700).
    others <- .in_renv_folder(data.frame(file_path = peek$name)) |
      .in_installed_software_folder(peek$name)
    is_code <- (!is.na(code_lang(peek$name)) | .is_zip(peek$name)) & !others
    if (!any(is_code)) next

    # One row per code file in the zip, as repo_check makes for the zips it
    # opens (inst/modules/repo_check.R, "look inside .zip archives"), for
    # download_repo_files() to fetch.
    rows <- all_files[rep(i, sum(is_code)), , drop = FALSE]
    rows$file_name <- basename(peek$name[is_code])
    rows$file_path <- file.path(all_files$file_path[i] %||% all_files$file_name[i],
                                peek$name[is_code])
    rows$file_url <- NA_character_   # a member has no download URL of its own
    rows$file_size <- peek$size[is_code]
    rows$file_location <- NA_character_
    rows$archive_url <- url
    rows$archive_member <- peek$name[is_code]
    rows$archive_format <- "zip"
    rows$archive_size <- if (is.null(zip_size)) NA_real_ else suppressWarnings(as.numeric(zip_size))
    req[[length(req) + 1L]] <- rows
  }
  if (!length(req)) return(all_files)

  # The code files are fetched by download_repo_files(), so that they share
  # the repository's budget with every other download (#699): fetched here on
  # their own, they were held to no budget, only a whole copy of the zip to
  # max_file_size. download_repo_files() holds each to max_file_size, takes
  # them smallest first from what is left after the repository's choice of
  # files (they are not in the listing), and fetches a zip whole instead of
  # by byte range when that is cheaper and the copy fits too.
  req <- dplyr::bind_rows(req)
  dl <- download_repo_files(req, max_file_size = max_file_size,
                            max_download_size = max_download_size,
                            max_files_per_repo = max_files_per_repo,
                            repo_listing = all_files, cache = cache,
                            skip_on_api_limit = skip_on_api_limit)
  got <- !is.na(dl$file_location)
  if (!any(got)) return(all_files)
  # Added in the shape they had before: no archive columns, so that later
  # calls make the same choice of files from this listing as data_check
  # makes from its own.
  rows <- dl[got, intersect(names(all_files), names(dl)), drop = FALSE]
  inner <- .is_zip(rows$file_name)
  rows <- dplyr::bind_rows(rows[!inner, , drop = FALSE],
                           .code_expand_inner_zips(rows[inner, , drop = FALSE], all_files,
                                                   cache = cache, max_file_size = max_file_size,
                                                   max_download_size = max_download_size))
  dplyr::bind_rows(all_files, rows)
}

# The code files inside zips that are themselves inside a zip (`zips`: rows of
# zips on disk, fetched by .code_expand_zip()), taken out on disk two more
# levels deep (#700), as data_check opens them: code and inner zips only, each
# file no larger than max_file_size, within what is left of the repository's
# budget (.repo_budget(), from `listing`). Returns the code files' rows.
.code_expand_inner_zips <- function(zips, listing, cache = FALSE, max_file_size = 100,
                                    max_download_size = 500, levels = 2L) {
  out <- list()
  max_bytes <- if (is.finite(max_file_size)) max_file_size * 1024^2 else Inf
  skip <- c("data", "documentation", "materials", "output", "unknown")
  for (level in seq_len(levels)) {
    if (!NROW(zips)) break
    nxt <- list()
    for (j in seq_len(nrow(zips))) {
      z <- zips[j, , drop = FALSE]
      left <- Inf
      if (.in_download_folder(z$file_location) && !is.na(z$repo_url))
        left <- .budget_free(.repo_budget(z$repo_url, listing, cache = cache,
                                          max_file_size = max_file_size,
                                          max_download_size = max_download_size %||% Inf))
      ex <- tryCatch(.expand_zip(z$file_location, z, skip_types = skip, max_bytes = max_bytes,
                                 max_total = left),
                     error = function(e) z[0, , drop = FALSE])
      ex <- ex[!is.na(ex$file_location), , drop = FALSE]
      if (!nrow(ex)) next
      is_inner <- .is_zip(ex$file_name)
      out[[length(out) + 1L]] <- ex[!is_inner & !is.na(code_lang(ex$file_name)), , drop = FALSE]
      nxt[[length(nxt) + 1L]] <- ex[is_inner, , drop = FALSE]
    }
    zips <- dplyr::bind_rows(nxt)
  }
  if (!length(out)) return(zips[0, , drop = FALSE])
  dplyr::bind_rows(out)
}

#' Convert Rmd/qmd files to R code only
#'
#' @param file_path a vector of file paths to check
#' @param save_path if NULL, returns a text vector, else a path to save to
#' @param documentation 0:2 value to pass to knitr::purl
#' @param text alternative to file_path, pass text directly
#'
#' @returns a character vector
#' @export
#'
#' @examples
#' file_path <- demofile("qmd")
#' code_text <- code_extract_r(file_path)
code_extract_r <- function(file_path = NULL, save_path = NULL, documentation = 0, text = NULL) {
  if (is.null(file_path) & is.null(text)) {
    stop("You must specify one of file_path or text")
  } else if (is.null(text)) {
    text <- code_read(file_path)
  }

  if (is.null(save_path)) {
    output <- tempfile(fileext = ".R")
    on.exit(unlink(output), add = TRUE)
  } else {
    output <- save_path
  }

  # prevent error on duplicate chunk labels
  old_knitr_opt <- getOption("knitr.duplicate.label")
  on.exit(options(knitr.duplicate.label = old_knitr_opt), add = TRUE)
  options(knitr.duplicate.label = 'allow')

  # A chunk HEADER that references a variable only ever defined by an
  # earlier CODE chunk (e.g. a chunk option like `fig.width=x` where `x` is
  # set by a preceding chunk) fails to evaluate under purl()/tangle mode,
  # since tangle mode extracts code without ever running it. Confirmed live
  # against a real repository in the Cooper corpus (Zenodo 4721453,
  # OHI-Northeast, documents/methods/layers_all.Rmd): this one file printed
  # 23 lines of "Error in eval(x, envir = envir) : object 'x' not found"
  # during a corpus-validation run, yet knitr::purl() still returned the
  # complete, correctly extracted code (144 lines) -- confirmed by calling
  # it directly on the same file. This is knitr's own internal per-chunk
  # recovery: it writes the caught error straight to the stderr connection
  # (confirmed: not an R condition -- neither tryCatch(error = ...) nor a
  # message() handler catches it) rather than raising anything, precisely so
  # one broken chunk header does not abort the rest of the document. So the
  # comment below ("purl errors are very unlikely") still holds -- this was
  # never a real failure -- but the lines read exactly like a crash in a
  # long-running corpus log, and a document with many dynamically-optioned
  # chunks can print this many times over. Redirected via sink() rather than
  # suppressed via message-handling, since it bypasses R's condition system
  # entirely and a plain sink is the only thing that catches it.
  purl_stderr <- textConnection("purl_stderr_lines", "w", local = TRUE)
  sink(purl_stderr, type = "message")
  on.exit({
    sink(type = "message")
    close(purl_stderr)
  }, add = TRUE)

  # A numeric or logical YAML chunk label ("#| label: 3") is read by knitr
  # as a number and used as a position: "subscript out of bounds", so the
  # whole file was skipped. Quoted, it is the chunk's name (U153).
  text <- sub("^(\\s*#\\|\\s*label:\\s*)([0-9][0-9.]*|TRUE|FALSE|true|false)\\s*$",
              "\\1'\\2'", text)

  # purl errors are very unlikely
  knitr::purl(
    text = text,
    output = output,
    documentation = documentation,
    quiet = TRUE
  )

  if (is.null(save_path)) {
    code_read(output)
  } else {
    save_path
  }
}

#' Convert a Jupyter notebook to code only
#'
#' A `.ipynb` is a JSON document, not a text script: its source lives in the
#' `source` array of each `"code"` cell. This concatenates those cells in
#' document order so the result can be checked by the same text-based helpers
#' every other language goes through ([code_remove_comments()],
#' [code_library_names()], [code_file_refs()], ...) — the notebook analogue of
#' [code_extract_r()] purling an `.Rmd`/`.qmd`.
#'
#' Jupyter is kernel-agnostic, so a notebook's cells may be Python **or** R
#' (or another language); this extracts the source whatever the kernel, and
#' [code_lang()] is what reports which language it is. The function is named
#' for the file type it reads, not for a language it assumes.
#'
#' Markdown and raw cells are dropped (they are prose, not code). Cell
#' boundaries are preserved as blank lines so line counts stay meaningful, and
#' IPython magics (`%matplotlib inline`) and shell escapes (`!pip install x`)
#' are dropped: they are not statements in any kernel language and would only
#' ever be noise to the checks downstream.
#'
#' The OUTPUTS a notebook stores alongside its code are not touched here — see
#' [read_stat_tables()], which reads those as result tables the same way it
#' reads a `.jasp`/`.omv` archive.
#'
#' @param file_path path to a `.ipynb` file
#' @param save_path if NULL, returns a text vector, else a path to save to
#' @param text alternative to file_path, pass the notebook JSON directly
#'
#' @returns a character vector of source lines (empty when the file has
#'   no code cells or is not parseable JSON)
#' @export
#' @examples
#' nb <- '{"cells": [{"cell_type": "code", "source": ["import pandas as pd"]},
#'   {"cell_type": "code", "source": ["df = pd.read_csv(\'data.csv\')"]},
#'   {"cell_type": "markdown", "source": ["# Notes"]}]}'
#' code_extract_py(text = nb)
code_extract_py <- function(file_path = NULL, save_path = NULL, text = NULL) {
  if (is.null(file_path) & is.null(text)) {
    stop("You must specify one of file_path or text")
  } else if (is.null(text)) {
    text <- code_read(file_path)
  }

  out <- .code_notebook_parts(text)$lines

  if (is.null(save_path)) {
    out
  } else {
    writeLines(out, save_path)
    save_path
  }
}

# A notebook's code, and the commands left out of it, from its JSON text. Commands
# are IPython magics ("%cd ..") and shell escapes ("!pip install x"), which are not
# Python and would otherwise be scanned as though they were. An R-kernel notebook
# has no such commands, and "  %>% filter()" and "!x" are code there.
.code_notebook_parts <- function(text) {
  nb <- tryCatch(jsonlite::fromJSON(paste(text, collapse = "\n"),
                                    simplifyVector = FALSE),
                 error = function(e) NULL)
  cells <- nb$cells
  if (is.null(cells) || !length(cells))
    return(list(lines = character(0), removed = character(0)))
  kernel <- nb$metadata$kernelspec
  is_r <- tolower(kernel$language %||% "") == "r" || tolower(kernel$name %||% "") %in% c("ir", "r")

  parts <- lapply(cells, function(cl) {
    if (!identical(cl$cell_type, "code")) return(NULL)
    # `source` is normally an array of lines (each keeping its trailing "\n"),
    # but the schema also permits a single string -- handle both.
    s <- cl$source
    if (is.null(s) || !length(s)) return(NULL)
    lines <- unlist(strsplit(paste(unlist(s), collapse = ""), "\n"))
    part <- if (is_r) list(lines = lines, removed = character(0)) else .code_notebook_cell(lines)
    if (length(part$lines)) part$lines <- c(part$lines, "")   # blank line marks the cell boundary
    part
  })
  list(lines = unlist(lapply(parts, `[[`, "lines")) %||% character(0),
       removed = unlist(lapply(parts, `[[`, "removed")) %||% character(0))
}

# One notebook cell of a non-R kernel without its commands. A cell that starts with
# %%bash and the like is not Python at all, so the whole cell goes; %%time and the
# like only wrap Python. An indented command becomes `pass`, since removing the
# only line of an `if` block would leave code that does not parse. Also removed:
# the commands IPython accepts without a %: "cd folder", and "name?" for help.
.code_notebook_cell <- function(lines) {
  first <- lines[nzchar(trimws(lines))][1]
  if (!is.na(first) && grepl("^\\s*%%", first) &&
      !grepl("^\\s*%%(time|timeit|capture|prun)\\b", first))
    return(list(lines = character(0), removed = trimws(first)))
  is_cmd <- grepl("^\\s*[%!?]", lines) |
    grepl("^\\s*cd(\\s+[^=(\\s].*)?$", lines, perl = TRUE) |
    grepl("^\\s*[A-Za-z_][A-Za-z0-9_.]*\\?{1,2}\\s*$", lines) |
    # pip and conda, which IPython runs without "%" or "!" (Colab: "pip install
    # x"); a line that begins so is never Python (nx3s2_v2; #648)
    grepl("^\\s*(pip3?|conda|mamba)\\s+(install|uninstall|list|show|freeze|download|update|remove|create)\\b",
          lines, perl = TRUE)
  # A command continued on the next lines with a final "\": those lines are part
  # of it. Only the first line went, and the 18 argument lines of a "%run ... \"
  # were left as Python (10.1101/2026.10.15.26365116; #648).
  # They go whole, also when indented, as a `pass` there would not parse.
  continued <- logical(length(lines))
  for (i in which(is_cmd)) {
    j <- i
    while (j < length(lines) && grepl("\\\\\\s*$", lines[j])) {
      j <- j + 1L
      continued[j] <- TRUE
    }
  }
  is_cmd <- is_cmd & !continued
  indented <- is_cmd & grepl("^\\s", lines)
  removed <- trimws(lines[is_cmd | continued])
  lines[indented] <- sub("^(\\s*).*$", "\\1pass", lines[indented])
  list(lines = lines[(!is_cmd | indented) & !continued], removed = removed)
}

#' Extract Python chunks from a Quarto document
#'
#' A `.qmd` whose declared/inferred engine is Python (see [code_lang()]'s
#' `.qmd_lang()`) cannot go through [code_extract_r()]: `knitr::purl()` only
#' recovers ```` ```{r} ```` chunks, so a Python-engine document would purl to
#' nothing. This is the `.qmd` analogue of [code_extract_r()] for that case —
#' concatenating the body of every ```` ```{python} ```` fence in document
#' order, the same "recover a checkable code file" idea [code_extract_py()]
#' applies to a `.ipynb`'s code cells (chunk boundaries are preserved as a
#' blank line so line counts stay meaningful).
#'
#' Unlike [code_extract_r()], this is a plain text/regex scan, not a real
#' Pandoc/Quarto parse: a fence marker appearing inside a string literal or a
#' displayed (non-executable) code block written with four backticks around a
#' literal ```` ```{python} ```` would be misread as a real chunk. This
#' mirrors the fence-based approach already used elsewhere in the module
#' (e.g. `code_parse_r()`'s own `^---\\s*$` front-matter check) rather than
#' introducing a new parsing dependency for a single edge case.
#'
#' @param file_path a path to a `.qmd` file
#' @param save_path if NULL, returns a text vector, else a path to save to
#' @param text alternative to file_path, pass text directly
#'
#' @returns a character vector of Python source lines (empty when the
#'   document has no Python chunks)
#' @export
#' @examples
#' qmd <- c("---", "title: Demo", "---", "Some text.", "```{python}",
#'          "x = [1, 2, 3]", "print(sum(x))", "```")
#' code_extract_qmd_py(text = qmd)
code_extract_qmd_py <- function(file_path = NULL, save_path = NULL, text = NULL) {
  if (is.null(file_path) & is.null(text)) {
    stop("You must specify one of file_path or text")
  } else if (is.null(text)) {
    text <- code_read(file_path)
  }

  # A fenced chunk opens with one-or-more backticks + "{python...}" (chunk
  # options after the language, e.g. "{python, echo=FALSE}", are permitted so
  # not matched into the language itself) and closes with a line of backticks
  # matching the SAME fence length -- Pandoc allows longer fences to nest
  # shorter ones verbatim, so the close must match the open, not just be "any
  # backtick line", or a nested example fence would end extraction early.
  out <- character(0)
  i <- 1L
  n <- length(text)
  while (i <= n) {
    m <- regexec("^(```+)\\s*\\{python\\b", text[[i]], ignore.case = TRUE)
    fence <- regmatches(text[[i]], m)[[1]]
    if (length(fence) == 0) { i <- i + 1L; next }

    open_fence <- fence[[2]]
    close_pattern <- paste0("^", open_fence, "\\s*$")
    j <- i + 1L
    body <- character(0)
    while (j <= n && !grepl(close_pattern, text[[j]])) {
      body <- c(body, text[[j]])
      j <- j + 1L
    }
    # Drop "#| option: value" chunk-option lines: renderer directives, not
    # code, mirroring knitr::purl() dropping the equivalent `#|` lines from an
    # {r} chunk (confirmed: purl() emits only "x <- 1" from a chunk opening
    # with "#| echo: false" / "#| include: false"). Left in, these would read
    # as real (if syntactically harmless, since "#" is also Python's comment
    # marker) code lines to code_line_stats()/code_abs_path()/etc.
    body <- body[!grepl("^\\s*#\\|", body)]
    # IPython commands (%matplotlib inline, !pip install) run in a Quarto
    # Python chunk as in a notebook cell; as Python they are a syntax error,
    # reported as the authors' mistake (10.1101/2026.05.14.26352933; #648)
    body <- .code_notebook_cell(body)$lines
    if (length(body)) out <- c(out, body, "")   # blank line marks chunk boundary
    i <- j + 1L
  }

  if (is.null(save_path)) {
    out
  } else {
    writeLines(out, save_path)
    save_path
  }
}

#' Parse code to check for errors
#'
#' @param file_path a vector of file paths to check
#' @param text alternative to file_path, pass text directly
#'
#' @returns a data frame with columns `file_path` and `line`
#' @export
#'
#' @examples
#' file_path <- demofile("qmd")
#' code_parse_r(file_path)
code_parse_r <- function(file_path = "", text = NULL) {
  if (all(file_path == "") & is.null(text)) {
    stop("You must specify one of file_path or text")
  }

  errors <- lapply(file_path, \(fp) {
    if (fp != "") text <- code_read(fp)

    # check for rmd/qmd file (an empty file has no first line: issue #425)
    if (length(text) > 0 && grepl("^---\\s*$", text[[1]])) {
      text <- code_extract_r(text = text)
    }

    # attempt to parse and catch errors
    parse_check <- tryCatch({
      parse(text = text, keep.source = TRUE)
      list(file_path = fp, error = FALSE, msg = NA_character_)
    }, error = \(e) {
      msg <- sub("<text>", "line", e$message, fixed = TRUE)
      return(list(file_path = fp, error = TRUE, msg = msg))
    })

    return(parse_check)
  }) |> dplyr::bind_rows()

  return(errors)
}

#' Return Absolute Paths
#'
#' Check code for the presence of absolute paths
#'
#' @param code_text the text of the code, excluding comments
#'
#' @returns a vector of absolute paths
#' @export
#'
#' @examples
#' code_text <- c(
#'   "file <- 'C:/User/lakens/file.R'",
#'   "tmp <- '/User/lakens/file.html'",
#'   "convert(file, tmp)"
#' )
#' code_abs_path(code_text)
code_abs_path <- function(code_text) {
  text <- text_id <- NULL # fix cmd check note
  # Shared absolute path pattern and quoted filename pattern
  # absolute_path_pattern <- '(?<![A-Za-z0-9_])(["\'])(?:(?!https?://)(?:[A-Za-z]:[\\\\/]|(?:\\\\\\\\|//)[^\\\\/]+[\\\\/]|~[/\\\\]|/(?:Users|home|var|etc|opt|srv|mnt|Volumes|Library|Applications|gpfs|data|tmp|media|root)\\b)[^"\']*)\\1'

  # A quoted string that is an absolute filesystem path. The UNC branch is
  # deliberately strict: a bare backslash string is far more often a regex
  # escape ("\d+", "\1-\2", "\-A[MF12]+") than a network path, so we require the
  # real UNC shape \\host\share — two leading backslashes, a host name
  # (letters/digits/dots/hyphens), then a single backslash and a share — which
  # regex escapes do not have (a regex has a metacharacter/digit right after the
  # backslashes, not host\share). In a PCRE pattern each literal backslash is
  # written "\\", so the on-disk bytes \\host\ become "\\\\[host]\\" below.
  #
  # The bare-`/`-prefixed branch requires a SECOND `/`-separated segment
  # (`(?:[^\\n'"/]+/)`) before the rest of the string: confirmed against a
  # real corpus that a single-segment string like "/login", "/hello", "/eti"
  # is far more often an HTTP route (self.fetch('/login')) or a
  # paste0(var, "/eti")-style relative fragment than a real absolute path —
  # every genuine absolute path in the corpus this was checked against had at
  # least two segments (e.g. "/Users/name", "/home/name"). This does mean a
  # bare one-segment absolute path like "/etc" (no trailing content) would no
  # longer match, which is an acceptable trade against the false positives it
  # removes.
  #
  # The UNC hostname class now requires at least one LETTER
  # ((?=[A-Za-z0-9._-]*[A-Za-z])), confirmed against real corpus false
  # positives where a `sub()`/`gsub()` regex backreference string like
  # "\\2\\1" or "\\1\n" was matched as \\host\share because an all-digit
  # "host" (bare "2") satisfied the old [A-Za-z0-9._-]+ class -- no real UNC
  # hostname is all-digit-and-punctuation with no letter at all.
  absolute_path_pattern <- paste0(
    "([\"'])", # start quote
    "(?:~/(?:[^\\n'\"]+)|", # e.g., ~/Desktop/...
    "/(?!/)[^\\n'\"/]+/[^\\n'\"]+|",    # e.g., /User/... (2+ segments)
    "[A-Za-z]:[\\\\/][^\\n'\"]+|", # e.g., C:/... or D:\...
    "\\\\\\\\(?=[A-Za-z0-9._-]*[A-Za-z])[A-Za-z0-9._-]+\\\\[^\\n'\"]+)", # UNC \\host\share\...
    "\\1" # end matching quote
  )

  # as.character(): for an empty file code_text is character(0), and
  # unlist(list()) is NULL, so tibble(text = NULL) had no `text` column and
  # gave "Unknown or uninitialised column" warnings (issue #425). Every
  # code_*() function that splits code_text into lines does the same.
  code_lines <- dplyr::tibble(
    text = strsplit(code_text, "\n+") |> unlist() |> as.character()
  )
  code_lines$text_id <- seq_along(code_lines$text)

  abs_lines <- search_text(
    code_lines,
    absolute_path_pattern,
    perl = TRUE
  )
  abs_paths <- search_text(
    abs_lines,
    absolute_path_pattern,
    perl = TRUE,
    return = "match"
  ) |>
    dplyr::select(abs_path = text, line = text_id)

  abs_paths$abs_path <- abs_paths$abs_path  |>
    gsub("^[\"']", "", x = _) |>
    gsub("[\"']$", "", x = _)

  # what is not a path on the authors' computer (#648)
  if (nrow(abs_paths)) {
    # a check that fails keeps the path, rather than losing the whole file
    keep <- vapply(seq_len(nrow(abs_paths)), function(i)
      tryCatch(.code_is_abs_path(code_lines$text[[abs_paths$line[[i]]]], abs_paths$abs_path[[i]]),
               error = function(e) TRUE), logical(1))
    abs_paths <- abs_paths[keep, , drop = FALSE]
  }
  return(abs_paths)
}

# Whether `path`, a quoted text on `line` that looks like an absolute path, is
# one: a place on the authors' computer that the code reads or writes. Not when
# (#648):
# - it starts with one "/" and something comes before it in a path the code
#   joins: paste0(dir, "/x.csv"), file.path(root, "/x"), base + "/x",
#   pathlib's base / "x", MATLAB's [userpath '/x'] or strcat(userpath, '/x').
#   The code adds it to a folder of its own. A path that comes first, or that
#   starts with a drive or "~", stays.
# - it holds a character that names on disk do not have but patterns and
#   templates do (< > [ ] ^ $ | \ and a space before a slash), or the query
#   of a web address (?name=): a regular expression ("/([^/]+)\\.dcm$"), a
#   web route ("/users/<int:id>"). On Windows, a character Windows does not
#   allow in a name or a second ":" marks a message, and a network path
#   ("\\server\share") with mixed single and double backslashes is a regular
#   expression escaped in R.
# - it names a device or the system (/dev/null, /proc/...).
# - it is a key in square brackets (an HDF5 data set f["/Data/MAG"]) or the
#   name inside a file that h5read() and the like take after the file.
# - it is a placeholder for the reader's own folder: /path/to/..., /your/...,
#   a first folder in capitals that says what to put there (/EXAMPLEDIRECTORY/).
.code_is_abs_path <- function(line, path) {
  if (is.na(line) || is.na(path)) return(TRUE)
  at <- regexpr(paste0("['\"]", .regex_escape(path), "['\"]"), line, perl = TRUE)
  before <- if (at > 0) trimws(substr(line, 1, at - 1), "right") else ""
  # text that starts with a separator can be a piece the code joins
  # (MATLAB's strcat(DATA_DIR, '\\All\Results')); a drive or "~" cannot
  slash <- grepl("^/(?!/)|^\\\\", path, perl = TRUE)
  drive <- grepl("^[A-Za-z]:[/\\\\]", path)
  unc <- grepl("^\\\\\\\\", path)
  if (drive || unc) {
    # A character Windows does not allow in a name, or a second ":": a message
    # ("C:\...\ipykernel_launcher.py:36: RuntimeWarning: ...") or a pattern
    # (* and ? are left out: a path with a wildcard, dir("C:\data\S5*.mat"),
    # is still a path)
    if (grepl("[|<>\"]", path) || grepl(":", substring(path, if (drive) 3L else 1L), fixed = TRUE))
      return(FALSE)
    # A network path uses one kind of separator: "\\server\share" (Python's
    # r"...") or, escaped in R, "\\\\server\\share". Two backslashes and then
    # doubled ones are R's escapes of a regular expression ("\\bword\\b").
    lead <- attr(regexpr("^\\\\+", path), "match.length")
    if (unc && lead == 2L && grepl("\\\\\\\\", substring(path, 3L))) return(FALSE)
    if (unc && grepl("[\\[\\]^$(){}+]", path, perl = TRUE)) return(FALSE)
  } else if (grepl("[<>\\[\\]^$|\\\\]| /|\\?[A-Za-z_][A-Za-z0-9_]*=", path, perl = TRUE)) {
    # Round brackets, {}, * and ? are left out of the signs: "Dropbox
    # (Personal)", f"/Users/{user}/data" and "/Users/me/data/*.csv" are paths.
    # "?name=" is the query of a web address ("/api/audit?limit=50").
    return(FALSE)
  }
  # a web route or address, the first thing given to a call that serves or
  # requests one: Flask's @app.route("/api/v1/auth/login"), a test client's
  # client.get("/api/health"), requests.post(), fetch(), url_for(), httr's
  # GET(); h5py's f.get("/Data") names a data set. In one deposit these were
  # all 12 of 41 Python files flagged (#648)
  if (slash && grepl(paste0("(?:^|[^A-Za-z0-9_])(?:[A-Za-z_][A-Za-z0-9_]*\\.)*",
                            "(?:route|api_route|get|post|put|patch|delete|head|options|fetch|url_for|",
                            "redirect|add_url_rule|websocket|GET|POST|PUT|PATCH|DELETE|HEAD|VERB)",
                            "\\s*\\(\\s*[rfbu]?$"), before, perl = TRUE)) return(FALSE)
  # or assigned to a name that says it is one (API_PREFIX = "/api/v1",
  # url = "/api/v1/examinations/%d"); not "prefix" or "path", which also name
  # folders (data_prefix = "/home/me/data")
  if (slash && grepl("(?i)\\b[a-z0-9_]*(?:url|uri|route|endpoint|api|href)[a-z0-9_]*\\s*(?:=|<-)\\s*[rfbu]?$",
                     before, perl = TRUE)) return(FALSE)
  if (grepl("^/(dev|proc|sys)(/|$)", path)) return(FALSE)
  if (grepl("(^|/)(path/to|your[^/]*)(/|$)", path, ignore.case = TRUE) ||
      grepl("^(/|[A-Za-z]:[/\\\\])?[A-Z_]*(EXAMPLE|DIRECTORY|FOLDER|PATH|YOUR)[A-Z_]*(/|$)", path)) return(FALSE)
  # a key: a name or a closing bracket, then "[" (a list "[" stays)
  if (grepl("[A-Za-z0-9_)\\]]\\s*\\[\\s*$", before, perl = TRUE)) return(FALSE)
  if (grepl("\\b(h5read|h5readAtt|h5write|h5info|h5disp|h5ls|h5createDataset|read_hdf|get_node)\\s*\\([^()]*,\\s*$",
            before, perl = TRUE)) return(FALSE)
  if (!slash) return(TRUE)
  # joined to what comes before it: + (Python, MATLAB strings), pathlib's /
  if (grepl("(\\+|[^/*]/)$", before, perl = TRUE)) return(FALSE)
  # MATLAB's [userpath '/x']: a name or a text, then this text, in brackets
  if (grepl("\\[[^\\[\\],;=]*[A-Za-z0-9_)'\"]$", before, perl = TRUE)) return(FALSE)
  if (!grepl(",$", before)) return(TRUE)
  # an argument after the first of a call that joins paths
  ch <- strsplit(before, "")[[1]]
  depth <- 0L
  for (k in rev(seq_along(ch))) {
    if (ch[k] %in% c(")", "]")) {
      depth <- depth + 1L
    } else if (ch[k] %in% c("(", "[")) {
      if (depth > 0L) { depth <- depth - 1L; next }
      if (ch[k] == "[") return(TRUE)
      fn <- regmatches(substr(before, 1, k - 1),
                       regexpr("[A-Za-z_][A-Za-z0-9_.]*\\s*$", substr(before, 1, k - 1)))
      fn <- sub("^.*\\.(?=[A-Za-z_][A-Za-z0-9_]*$)", "", trimws(fn), perl = TRUE)
      return(!(length(fn) == 1 && fn %in% c("paste", "paste0", "file.path", "here", "path", "join",
                                             "str_c", "glue", "fullfile", "strcat")))
    }
  }
  TRUE
}


#' Find setwd() calls in code
#'
#' A `setwd()` call in analysis code is a portability problem: it hardcodes an
#' assumption about the working directory the code runs in (frequently an
#' absolute path on the author's own machine), mutates global state, and makes a
#' script depend on being run from a particular place. Best practice is to keep
#' the working directory as the caller sets it and use relative paths. This scans
#' the (comment-free) code for `setwd(...)` calls and returns one row per call,
#' with the argument as written. R-only (the construct is R's; other languages
#' have their own, e.g. Stata `cd`, which this does not scan).
#'
#' @param code_text the code text for a single file (character vector), ideally
#'   comment-free (as produced by [code_remove_comments()])
#'
#' @returns a data frame with columns `setwd_call` (the `setwd(...)` text as
#'   written) and `line` (its line number). Empty frame when none are found.
#' @export
#'
#' @examples
#' code_text <- c(
#'   "setwd('D:/Dropbox/project')",
#'   "x <- read.csv('data.csv')"
#' )
#' code_setwd(code_text)
code_setwd <- function(code_text) {
  .code_calls_of(code_text, "setwd", "setwd_call")
}


#' Find install.packages() calls in code
#'
#' An `install.packages()` call in analysis code installs software on
#' whoever runs the script, without asking -- a portability and security
#' concern raised in issue #398: at minimum it is disruptive (unexpected
#' installs, network access, a package version the author didn't test
#' against), and at worst a security risk if it points at a private/
#' untrusted repository. Best practice is to document required packages
#' (a README, a `renv.lock`/`DESCRIPTION`) rather than install them from
#' inside the analysis code itself. This scans the (comment-free) code for
#' `install.packages(...)` calls and returns one row per call, with the
#' argument as written. Only a LIVE call is ever seen here: a commented-out
#' `#install.packages(...)` is invisible to this function by construction,
#' the same way [code_setwd()] never sees a commented-out `setwd()` --
#' both are only ever called on `code_remove_comments()`'s output. R-only
#' (the construct is R's; other languages have their own package managers,
#' which this does not scan).
#'
#' @param code_text the code text for a single file (character vector), ideally
#'   comment-free (as produced by [code_remove_comments()])
#'
#' @returns a data frame with columns `install_packages_call` (the
#'   `install.packages(...)` text as written) and `line` (its line number).
#'   Empty frame when none are found.
#' @export
#'
#' @examples
#' code_text <- c(
#'   "install.packages('ggplot2')",
#'   "library(ggplot2)"
#' )
#' code_install_packages(code_text)
code_install_packages <- function(code_text) {
  # optionally namespace-qualified: utils::install.packages(...) is common in
  # careful/explicit code, unlike setwd()
  .code_calls_of(code_text, "(?:utils::)?install\\.packages", "install_packages_call")
}

# The calls of one function in code, for code_setwd() and
# code_install_packages(): a data frame with the call as written (in the
# column `col`) and its `line`. `call_pat` is the pattern of the function's
# name.
#
# The call is taken up to the LAST closing paren on the line (greedy `.*`), so
# a nested argument like setwd(getwd()) or setwd(dirname(path)) is shown in
# full. A call spanning lines is rare and left to the simple line scan.
#
# The name must not be the end of a longer name: my_setwd(x) and
# obj.install.packages(x) are other functions.
#
# A call appearing inside a string literal (e.g.
# message("Please run setwd(your_path) before continuing")) is instructional
# text, not a live call. Reuses .code_pos_in_string()'s quote-tracking rather
# than introducing a second way of parsing quote context.
.code_calls_of <- function(code_text, call_pat, col) {
  empty <- stats::setNames(data.frame(character(0), integer(0)), c(col, "line"))
  lines <- strsplit(code_text, "\n+") |> unlist() |> as.character()
  start_pat <- paste0("(?<![\\w.])", call_pat, "\\s*\\(")
  hit <- which(grepl(start_pat, lines, perl = TRUE))
  if (!length(hit)) return(empty)
  at <- regexpr(start_pat, lines[hit], perl = TRUE)
  real <- !mapply(.code_pos_in_string, lines[hit], at)
  hit <- hit[real]
  if (!length(hit)) return(empty)
  m <- regexpr(paste0(start_pat, ".*\\)"), lines[hit], perl = TRUE)
  out <- data.frame(regmatches(lines[hit], m), hit[m > 0])
  stats::setNames(out, c(col, "line"))
}


# Strip a trailing end-of-line comment, ignoring any comment marker that falls
# INSIDE a string literal.
#
# A naive sub("<marker>.*$", "", L) truncates at the first marker wherever it
# appears, including inside a quoted path -- which loses real DATA FILE
# references and, worse, leaves a junk fragment behind that is then reported to
# the author as a referenced file missing from their repository. Confirmed
# against all three languages that have an end-of-line comment marker:
#   Stata  "//"  `use "C://project//data//w1.dta"`     -> ref "C:"
#                `import delimited using "https://..."` -> ref "https:"
#                `merge 1:1 id using "sub//b.dta"`      -> ref "sub"
#   MATLAB "%"   `readtable('data/a%20b.csv')`          -> ref lost entirely
#   Python "#"   `pd.read_csv('a#b.csv')`               -> ref lost entirely
# (URL-encoded spaces, URL fragments, and doubled path separators are all
# ordinary things to find in a real analysis script.)
#
# Scans character by character, tracking whether we are inside a single- or
# double-quoted string, and only treats the marker as a comment when it occurs
# outside one. Backslash escapes the next character. Returns the line
# truncated at the first genuine comment marker, or unchanged when there is
# none.
#
# @param L a single line of code
# @param marker the comment marker ("//", "%", "#")
# @returns the line, minus any trailing comment
# Whether character position `pos` (1-based) on line `L` falls inside a
# single- or double-quoted string literal. Shares .code_strip_inline_comment()'s
# own quote-tracking approach (scan character by character, track which quote
# type -- if any -- we are currently inside, backslash escapes the next
# character) rather than introducing a second way of answering the same
# question. Used by code_setwd() to skip a "setwd(" match that is really
# instructional text inside a string (e.g. a message() call), not a live call.
#
# @param L a single line of code
# @param pos the 1-based character position to check (as returned by
#   regexpr()); NA/-1 (no match) always returns FALSE
# @returns TRUE if `pos` sits inside a string literal, else FALSE
.code_pos_in_string <- function(L, pos) {
  if (is.na(pos) || pos < 1) return(FALSE)
  chars <- strsplit(L, "")[[1]]
  if (!length(chars) || pos > length(chars)) return(FALSE)
  quote_ch <- NA_character_
  escaped <- FALSE
  for (i in seq_len(pos - 1L)) {
    ch <- chars[[i]]
    if (escaped) { escaped <- FALSE; next }
    if (ch == "\\") { escaped <- TRUE; next }
    if (is.na(quote_ch)) {
      if (ch == "'" || ch == '"') quote_ch <- ch
    } else if (ch == quote_ch) {
      quote_ch <- NA_character_
    }
  }
  !is.na(quote_ch)
}

.code_strip_inline_comment <- function(L, marker) {
  chars <- strsplit(L, "")[[1]]
  if (!length(chars)) return(L)
  mchars <- strsplit(marker, "")[[1]]
  mlen <- length(mchars)
  quote_ch <- NA_character_   # which quote type we are inside, NA if none
  escaped <- FALSE
  i <- 1L
  while (i <= length(chars)) {
    ch <- chars[[i]]
    if (escaped) { escaped <- FALSE; i <- i + 1L; next }
    if (ch == "\\") { escaped <- TRUE; i <- i + 1L; next }
    if (is.na(quote_ch)) {
      if (ch == "'" || ch == '"') {
        quote_ch <- ch
      } else if (i + mlen - 1L <= length(chars) &&
                 identical(chars[i:(i + mlen - 1L)], mchars)) {
        return(if (i == 1L) "" else paste(chars[seq_len(i - 1L)], collapse = ""))
      }
    } else if (ch == quote_ch) {
      quote_ch <- NA_character_
    }
    i <- i + 1L
  }
  L
}

# Each line without its end-of-line comment (`marker`), for a whole vector of
# lines. A line is read one character at a time (.code_strip_inline_comment())
# only when a quotation mark or a backslash comes before the marker, as only
# then can the marker be inside a string; in the other lines the marker starts
# the comment.
.code_strip_inline_comments <- function(lines, marker) {
  if (!length(lines)) return(lines)
  at <- regexpr(marker, lines, fixed = TRUE)
  has <- !is.na(at) & at > 0
  if (!any(has)) return(lines)
  scan <- has & grepl("['\"\\\\]", substr(lines, 1L, pmax(at - 1L, 0L)))
  plain <- has & !scan
  lines[plain] <- substr(lines[plain], 1L, at[plain] - 1L)
  lines[scan] <- vapply(lines[scan], .code_strip_inline_comment, character(1),
                        marker = marker, USE.NAMES = FALSE)
  lines
}

# The lines of SAS, SPSS or Stata code that are not comments. `open` and
# `close` are the patterns that start and end a block comment, `line_comment`
# the pattern of a line that is a comment, `strip` an end-of-line marker ("//").
# Every pattern is matched once over all lines; the loop only follows whether
# a block is open. A /* */ comment that opens and closes on one line is taken
# out of the line, so the code before it stays: `use data.dta /* wave 1 */`
# was dropped whole, and its file was neither checked nor counted.
.code_drop_block_comments <- function(code_text, open, close, line_comment, strip = NULL) {
  n <- length(code_text)
  if (!n) return(code_text)
  pair <- grepl("/*", code_text, fixed = TRUE) & grepl("*/", code_text, fixed = TRUE)
  no_pair <- code_text
  no_pair[pair] <- gsub("/\\*.*?\\*/", "", code_text[pair], perl = TRUE)
  # a line that held only the comment is a comment line
  only_comment <- pair & !nzchar(trimws(no_pair))
  ends <- grepl(close, code_text)
  starts_np <- grepl(open, no_pair)
  ends_np <- grepl(close, no_pair)
  keep <- !only_comment & !starts_np & !grepl(line_comment, no_pair)
  if (any(starts_np)) {
    in_block <- FALSE
    for (ln in seq_len(n)) {
      if (in_block) {
        keep[ln] <- FALSE
        if (ends[ln]) in_block <- FALSE
      } else if (starts_np[ln] && !only_comment[ln] && !ends_np[ln]) {
        in_block <- TRUE
      }
    }
  }
  out <- no_pair[keep]
  # Strip end-of-line comments, skipping any marker inside a string literal.
  # Stata paths routinely contain "//" -- a URL passed to
  # `import delimited using "https://..."`, or a doubled Windows separator
  # "C://project//data//w1.dta" -- and truncating there both loses the real
  # reference AND leaves a junk fragment ("https:", "C:") that
  # code_file_refs() then reports to the author as a missing file. See
  # .code_strip_inline_comment().
  if (!is.null(strip)) out <- .code_strip_inline_comments(out, strip)
  out
}

#' Remove comments from code text
#'
#' @param code_text the code text for a single file
#' @param lang the language (we only currently handle R, Python, SPSS, SAS,
#'   Stata, Mplus, MATLAB)
#'
#' @returns the code_text minus comment lines
#' @export
#'
#' @examples
#' code_text <- c(
#'   "# this is a comment",
#'   "",
#'   "x <- 'And this is code'"
#' )
#' code_text_nc <- code_remove_comments(code_text, "R")
code_remove_comments <- function(code_text, lang = c("R", "Python", "SPSS", "SAS", "Stata", "Mplus", "MATLAB")) {
  lang <- match.arg(lang)
  code_text <- strsplit(code_text, "\n+") |> unlist() |> as.character()
  code_text_nc <- character(0)

  if (lang == "R") {
    code_text_nc <- grep("^(\\s*$|\\s*#|```\\s*\\{r)",
                         code_text, invert = TRUE, value = TRUE)
    # code_text_nc <- grep("knitr::", file_nc, invert = TRUE, value = TRUE)
    # Strip trailing "# ..." comments, skipping any "#" inside a string
    # literal (a URL fragment, a column name df['#hits'], a filename
    # 'a#b.csv') -- same syntax and same risk as Python's "#", handled the
    # same way. Previously R kept a mixed code+comment line completely
    # unstripped, which both let comment text leak into code_abs_path()/
    # code_file_refs()/code_library_lines() false positives and (via
    # code_line_stats(), see below) made every such line invisible to the
    # comment count -- see issue #261.
    code_text_nc <- .code_strip_inline_comments(code_text_nc, "#")
  } else if (lang == "Python") {
    # Python's only comment syntax is "#" to end of line -- there is no block
    # comment (a triple-quoted string used as one is a STRING expression, and
    # stripping it would also remove real docstrings AND any triple-quoted
    # literal, so it is deliberately left alone).
    code_text_nc <- code_text[!grepl("^\\s*#", code_text)]
    # Strip trailing "# ..." comments, skipping any "#" inside a string
    # literal (a URL fragment, a column name df['#hits'], a filename
    # 'a#b.csv') -- see .code_strip_inline_comment() for why a naive sub()
    # is not safe here.
    code_text_nc <- .code_strip_inline_comments(code_text_nc, "#")
    # Blank lines are dropped for the same reason R's branch drops them: they
    # are neither code nor comment, and code_line_stats() counts them
    # separately (it subtracts blanks AND this function's result from the
    # total to get comment_lines -- leaving blanks in here would make every
    # blank line count as a line of CODE, understating percent_comments).
    code_text_nc <- code_text_nc[trimws(code_text_nc) != ""]
  } else if (lang == "SAS") {
    code_text_nc <- .code_drop_block_comments(code_text, "/\\*", "\\*/", "^\\s*\\*.*;\\s*$")
  } else if (lang == "SPSS") {
    code_text_nc <- .code_drop_block_comments(code_text, "/\\*|COMMENT BEGIN", "\\*/|COMMENT END\\.",
                                              "^\\s*(\\*|COMMENT)")
  } else if (lang == "Stata") {
    code_text_nc <- .code_drop_block_comments(code_text, "/\\*", "\\*/", "^\\s*\\*", strip = "//")
  } else if (lang == "Mplus") {
    # Mplus syntax comment is "!" to end of line; no block-comment syntax.
    code_text_nc <- code_text[!grepl("^\\s*!", code_text)]
    code_text_nc <- sub("!.*$", "", code_text_nc)
  } else if (lang == "MATLAB") {
    # MATLAB line comments are "%" to end of line; block comments are "%{"/"%}",
    # each valid ONLY when alone on its own line (whitespace aside) -- a "%{"
    # elsewhere on a line (e.g. inside a string, or as part of an expression)
    # is not a block-comment start, unlike SAS/Stata's "/*" which is recognised
    # anywhere on the line.
    starts_block <- grepl("^\\s*%\\{\\s*$", code_text)
    ends_block   <- grepl("^\\s*%\\}\\s*$", code_text)
    keep <- !grepl("^\\s*%", code_text)   # not a whole-line comment
    if (any(starts_block)) {
      in_block <- FALSE
      for (ln in seq_along(code_text)) {
        if (in_block) {
          keep[ln] <- FALSE
          if (ends_block[ln]) in_block <- FALSE
        } else if (starts_block[ln]) {
          in_block <- TRUE
        }
      }
    }
    # Strip a trailing "%..." comment, skipping any "%" inside a string
    # literal -- disp('100% done'), and (the case that actually loses data)
    # a URL-encoded filename such as readtable('data/a%20b.csv'), where
    # truncating drops the file reference entirely. See
    # .code_strip_inline_comment().
    code_text_nc <- .code_strip_inline_comments(code_text[keep], "%")
  } else {
    code_text_nc <- code_text
  }

  return(code_text_nc)
}

# Per-language, per-ORIGINAL-line detection of whether a line contains a
# comment (whole-line OR trailing), mirroring code_remove_comments()'s own
# block/line rules exactly so the two never disagree. Returns a logical
# vector the same length as code_text.
#
# This exists separately from code_remove_comments() because that function's
# return value only says which lines SURVIVE as code -- a mixed code+comment
# line survives there too (just with its comment portion stripped), so its
# length alone cannot distinguish "pure code" from "code with a comment
# attached". Deriving comment_lines by subtracting length(code_remove_comments(...))
# from total_lines (the previous approach) therefore made every mixed line
# invisible to the comment count, regardless of language -- see issue #261.
.code_comment_flags <- function(code_text, lang) {
  n <- length(code_text)
  has_comment <- rep(FALSE, n)
  in_block <- FALSE

  if (lang %in% c("R", "Python")) {
    # Both languages use "#" to end of line, no block-comment syntax (a
    # triple-quoted Python string used as a comment is a real string
    # expression, not stripped -- see code_remove_comments()'s Python branch).
    whole_line <- grepl("^\\s*#", code_text)
    trailing <- .code_strip_inline_comments(code_text, "#") != code_text
    has_comment <- whole_line | trailing
  } else if (lang == "SAS") {
    for (ln in seq_len(n)) {
      L <- code_text[ln]
      starts_block <- grepl("/\\*", L)
      ends_block <- grepl("\\*/", L)
      was_in_block <- in_block
      if (!in_block && starts_block) in_block <- TRUE
      line_comment <- grepl("^\\s*\\*.*;\\s*$", L)
      has_comment[ln] <- was_in_block || line_comment || (!was_in_block && starts_block)
      if (in_block && ends_block) in_block <- FALSE
    }
  } else if (lang == "SPSS") {
    for (ln in seq_len(n)) {
      L <- code_text[ln]
      starts_block <- grepl("/\\*|COMMENT BEGIN", L)
      ends_block <- grepl("\\*/|COMMENT END\\.", L)
      was_in_block <- in_block
      if (!in_block && starts_block) in_block <- TRUE
      line_comment <- grepl("^\\s*(\\*|COMMENT)", L)
      has_comment[ln] <- was_in_block || line_comment || (!was_in_block && starts_block)
      if (in_block && ends_block) in_block <- FALSE
    }
  } else if (lang == "Stata") {
    for (ln in seq_len(n)) {
      L <- code_text[ln]
      starts_block <- grepl("/\\*", L)
      ends_block <- grepl("\\*/", L)
      was_in_block <- in_block
      if (!in_block && starts_block) in_block <- TRUE
      line_comment <- grepl("^\\s*\\*", L)
      # "///" at the end of a line only joins the next line to it
      L <- sub("(^|\\s)///\\s*$", "", L)
      trailing <- !was_in_block && !line_comment && grepl("//", L) &&
        !identical(.code_strip_inline_comment(L, "//"), L)
      has_comment[ln] <- was_in_block || line_comment || (!was_in_block && starts_block) || trailing
      if (in_block && ends_block) in_block <- FALSE
    }
  } else if (lang == "Mplus") {
    # Mplus syntax comment is "!" to end of line; no block-comment syntax.
    has_comment <- grepl("!", code_text)
  } else if (lang == "MATLAB") {
    for (ln in seq_len(n)) {
      L <- code_text[ln]
      starts_block <- grepl("^\\s*%\\{\\s*$", L)
      ends_block   <- grepl("^\\s*%\\}\\s*$", L)
      was_in_block <- in_block
      if (!in_block && starts_block) { in_block <- TRUE; has_comment[ln] <- TRUE; next }
      if (was_in_block) { has_comment[ln] <- TRUE; if (ends_block) in_block <- FALSE; next }
      whole_line <- grepl("^\\s*%", L)
      trailing <- !whole_line && !identical(.code_strip_inline_comment(L, "%"), L)
      has_comment[ln] <- whole_line || trailing
    }
  }
  # SAS/SPSS/Stata's `line_comment` regexes only match a comment STARTING at
  # the line, so a line already counted via was_in_block/line_comment/starts_block
  # is correct as-is; no separate trailing check needed there (none of those
  # three have trailing single-line comment syntax, only their block syntax and
  # Stata's "//" which is handled above).
  has_comment
}

#' Detect Python docstrings
#'
#' Whether Python code contains at least one complete triple-quoted string
#' block (`"""..."""` or `'''...'''`). `code_remove_comments()`'s Python branch
#' deliberately never strips a triple-quoted string as a comment (doing so
#' would also destroy real docstrings, which are themselves string literals —
#' see that function's own comment), so a Python file documented ONLY via
#' docstrings reports 0% comments from [code_line_stats()] even though it
#' carries real documentation. This is a separate, additive signal for that
#' case: it does not change what counts as a "comment" for the existing
#' `percent_comments` metric, it only reports whether docstrings are present
#' at all, alongside it. Confirmed against a real corpus: 200 of 280
#' zero-comment-flagged Python files (71.4%) contain at least one such block —
#' see the code_check validation.
#'
#' @param code_text the code text for a single file
#'
#' @returns `TRUE` if at least one complete triple-quoted block is found, else `FALSE`
#' @keywords internal
.code_has_docstring <- function(code_text) {
  code_text <- strsplit(code_text, "\n+") |> unlist() |> as.character()
  text <- paste(code_text, collapse = "\n")
  grepl('(?s)("""|\'\'\').*?\\1', text, perl = TRUE)
}

#' Get Code Composition Stats
#'
#' @param code_text the code text for a single file
#' @param lang the language (we only currently handle R, Python, SPSS, SAS,
#'   Stata, Mplus, MATLAB)
#'
#' @returns list with items `total_lines`, `comment_lines`, `code_lines`,
#'   `percent_comment`, and (Python only) `has_docstring`
#' @export
#'
#' @examples
#' code_text <- c(
#'   "library(dplyr)",
#'   "",
#'   "# this line is a comment",
#'   "a <- 1"
#' )
#' code_line_stats(code_text, "R")
code_line_stats <- function(code_text, lang = c("R", "Python", "SPSS", "SAS", "Stata", "Mplus", "MATLAB")) {
  lang <- match.arg(lang)
  code_text <- strsplit(code_text, "\n+") |> unlist() |> as.character()

  total_lines <- length(code_text)
  blank_lines <- sum(trimws(code_text) == "")
  code_lines <- code_remove_comments(code_text, lang) |> length()
  # Lines actually CONTAINING a comment marker (whole-line or trailing),
  # counted directly rather than derived by subtracting code_lines from
  # total_lines -- a mixed code+comment line is real code (so it belongs in
  # code_lines too) AND a real comment (so it must count here), and the two
  # are not mutually exclusive. See .code_comment_flags().
  comment_lines <- sum(.code_comment_flags(code_text, lang) & trimws(code_text) != "")

  percent_comments <- if (total_lines > 0) (comment_lines / total_lines) else NA_real_

  # Python-only: see .code_has_docstring()'s own documentation for why this is
  # a separate signal rather than folded into percent_comments. NA for every
  # other language (there is nothing analogous to check).
  has_docstring <- if (lang == "Python") .code_has_docstring(code_text) else NA

  return(list(
    total_lines = total_lines,
    comment_lines = comment_lines,
    code_lines = code_lines,
    percent_comments = percent_comments,
    has_docstring = has_docstring
  ))
}

#' Get Code Library Lines
#'
#' Returns the lines on which library/require calls exist. This is a helper function for the code_check module.
#'
#' @param code_text the code text for a single file
#' @param lang the language (we only currently handle R, Python, SPSS, SAS,
#'   Stata, Mplus, MATLAB)
#' @param comments_removed set to TRUE when `code_text` is the result of
#'   [code_remove_comments()] for this language, so that the comments are not
#'   searched for a second time
#'
#' @returns a data frame with columns `code` and `line` (the line numbers on which library calls exist, after removing blank lines and comments)
#' @export
#'
#' @examples
#' code_text <- c(
#'   "library(dplyr)",
#'   "",
#'   "# this line won't count",
#'   "library(tidyr)",
#'   "renv::install('metacheck')"
#' )
#' code_library_lines(code_text, "R")
code_library_lines <- function(code_text, lang = c("R", "Python", "SPSS", "SAS", "Stata", "Mplus", "MATLAB"),
                               comments_removed = FALSE) {
  lang <- match.arg(lang)

  # set up data frame
  if (!isTRUE(comments_removed)) code_text <- code_remove_comments(code_text, lang)
  df <- dplyr::tibble(
    code = code_text,
    line = seq_along(code_text)
  )

  # Language-specific regexes for imports and data loads. Mplus has no
  # library/import concept at all (like SAS/SPSS/Stata) -- its closest
  # analogue is the DATA: command's own file reference, which
  # code_file_refs() already extracts separately; matched against nothing
  # here (this returns 0 rows for every Mplus file, by design, the same way
  # code_library_names() below returns an empty frame for it).
  #
  # MATLAB has no package-manager concept either, but addpath()/toolboxdir()
  # calls play the same role library()/require() do in R: bringing in code
  # (local function files, or a licensed toolbox) not defined in the script
  # itself -- the closest MATLAB analogue this check has, so it is what is
  # matched here (mirroring code_library_names() below, which reports these
  # same calls' argument as the "package" name).
  lang_import_regex <- list(
    R      = "^[^#]*\\b(library|require|renv::install|p_load)\\s*\\(",
    # Python's "import x" / "from x import y" are the direct analogue of R's
    # library() calls -- the same "are the imports grouped at the top?" check
    # applies unchanged. Anchored at the start of the line (imports are
    # statements, so a legal top-level import always begins its line, modulo
    # indentation) to avoid matching the word "import" inside a string or a
    # method name such as `df.import_csv`.
    #
    # Requires the FULL import shape, not just the leading keyword: a `from`
    # line must also contain its own `import` keyword later on the line
    # (`from x import y`), and a bare `import` line must be followed by a
    # comma-separated identifier list with an optional `as name` and nothing
    # else. code_remove_comments()'s Python branch deliberately never strips a
    # triple-quoted string (it would also destroy real docstrings, see that
    # function's own comment), so docstring PROSE that happens to start with
    # "from "/"import " survives into this scan -- confirmed against a real
    # corpus file (github.com_openvinotoolkit_cvat/site/process_sdk_docs.py)
    # where a docstring sentence "from the generated model and api
    # descriptions." was matched as an import line, inflating the gap between
    # it and the file's real (contiguous) imports far past the "scattered"
    # threshold. The old bare keyword-plus-word anchor matched that sentence;
    # this one does not, since neither shape requires an actual import.
    Python = paste0(
      "^\\s*from\\s+[A-Za-z_][A-Za-z0-9_.]*\\s+import\\s|",
      "^\\s*import\\s+[A-Za-z_][A-Za-z0-9_.]*",
      "(\\s*,\\s*[A-Za-z_][A-Za-z0-9_.]*)*(\\s+as\\s+\\w+)?\\s*$"
    ),
    # Commands that run another script, change the folder or change a setting
    # (Stata's do, run and cd, SPSS's INSERT and SET, SAS's %include and options)
    # load no library, as R's source() and setwd() do not: their place is part of
    # the analysis.
    SAS    = "\\b(libname|filename)\\b",
    SPSS   = "(?!)",
    Stata  = "\\b(adopath|net\\s+install|ssc\\s+install)\\b",
    Mplus  = "(?!)",
    MATLAB = "\\b(addpath|import)\\s*\\("
  )

  lines <- search_text(df, lang_import_regex[[lang]], perl = TRUE)[, c("code", "line")]

  return(lines)
}

#' Get package names loaded in code
#'
#' Extracts the names of the packages/libraries a code file loads. Where
#' [code_library_lines()] only reports the lines on which imports occur (to check
#' they are grouped), this returns the actual package identifiers so they can be
#' catalogued and searched, or written to a `requirements.txt`.
#'
#' For R this captures `library()` / `require()` / `requireNamespace()` (bare or
#' quoted argument), pacman's `p_load()` (which may list several packages at
#' once), `groundhog.library()`, namespace-qualified calls (`pkg::fun` /
#' `pkg:::fun`), and `install.packages()` / `renv::install()`. For Python it
#' captures `import a`,
#' `import a as b`, `import a, b`, and `from a.b import c` (recording the
#' top-level package `a`). SAS / SPSS / Stata have no package concept, so an
#' empty frame is returned.
#'
#' The extraction is regex-based (like the rest of the module) so it degrades
#' gracefully on files that will not parse. It can therefore miss dynamically
#' constructed package names, and does not know which *version* was used — only
#' the names appear in the source.
#'
#' Where a call takes a variable rather than a package name —
#' `install.packages(pkgs)`, `requireNamespace(pkg)`,
#' `library(pkg, character.only = TRUE)`, `lapply(pkgs, library, ...)` — the
#' variable is resolved to the names it holds when the file assigns it a
#' literal vector (`pkgs <- c("a", "b")`, including a `for (pkg in pkgs)` loop
#' variable), and dropped otherwise. The variable's own name is never reported
#' as a package.
#'
#' @param code_text the code text for a single file
#' @param lang the language (R, Python, SPSS, SAS, Stata, Mplus, MATLAB)
#' @param comments_removed set to TRUE when `code_text` is the result of
#'   [code_remove_comments()] for this language, so that the comments are not
#'   searched for a second time
#'
#' @returns a data frame with columns `package`, `source` (how the package was
#'   referenced: `library`, `require`, `requireNamespace`, `p_load`, `groundhog`,
#'   `namespace`, `install`, or `import`), and `line` (the line number). Rows are unique on
#'   `package` + `source` + `line`. An empty frame (same columns) when none found.
#' @export
#'
#' @examples
#' code_text <- c(
#'   "library(dplyr)",
#'   "require('tidyr')",
#'   "pacman::p_load(ggplot2, readr)",
#'   "x <- stringr::str_trim(' a ')"
#' )
#' code_library_names(code_text, "R")
code_library_names <- function(code_text,
                               lang = c("R", "Python", "SPSS", "SAS", "Stata", "Mplus", "MATLAB"),
                               comments_removed = FALSE) {
  lang <- match.arg(lang)
  empty <- data.frame(package = character(0), source = character(0),
                      line = integer(0))

  # SAS / SPSS / Stata / Mplus / MATLAB: no INSTALLABLE package concept to
  # extract (no CRAN/PyPI-style registry a requirements.txt could name).
  # MATLAB's addpath()/import() name a local FOLDER or fully-qualified
  # function, not an installable identifier -- already reported separately as
  # a "library-line" by code_library_lines() above, so it is not duplicated
  # here as a "package".
  if (lang %in% c("SPSS", "SAS", "Stata", "Mplus", "MATLAB")) return(empty)

  if (!isTRUE(comments_removed)) code_text <- code_remove_comments(code_text, lang)
  if (length(code_text) == 0) return(empty)

  # A single record of (package, source, line); collected then row-bound.
  hits <- list()
  add <- function(pkgs, source, line) {
    pkgs <- trimws(gsub("^['\"]|['\"]$", "", pkgs))   # strip quotes
    pkgs <- pkgs[nzchar(pkgs)]
    if (length(pkgs) == 0) return(invisible())
    hits[[length(hits) + 1L]] <<- list(package = pkgs, source = source, line = line)
  }

  # Pull the first capture group of `regex` out of one line, applied per line so
  # the originating line number is preserved.
  cap <- function(regex, line, i) {
    m <- regmatches(line, regexec(regex, line, perl = TRUE))[[1]]
    if (length(m) >= i + 1L && nzchar(m[i + 1L])) m[i + 1L] else NA_character_
  }

  # Variables the script assigns a literal package list to (issue #421): a
  # paper's own install boilerplate usually keeps its packages in a variable,
  # `pkgs <- c("dplyr", "lme4")`, and then loads or installs them through that
  # variable -- `for (p in pkgs) install.packages(p)`,
  # `lapply(pkgs, library, character.only = TRUE)`. There the argument is the
  # VARIABLE, not a package name. It is resolved to the literal names when
  # the file assigns them, and otherwise dropped: reporting the variable's own
  # name ("pkgs", "req.lib") as a package made it be installed and reported
  # as a failed dependency.
  vars <- if (lang == "R") .code_char_vector_vars(code_text) else list()

  # Package names from one argument: a quoted name is a package name; a bare
  # word is a package name only when `bare_is_name` (library(dplyr)), and
  # otherwise a variable, resolved through `vars`. `pkgs[...]` (indexing a
  # package-list variable) resolves the same way.
  arg_packages <- function(tok, bare_is_name) {
    tok <- trimws(tok)
    if (grepl("^(['\"]).*\\1$", tok)) return(tok)
    id <- sub("\\[.*$", "", tok)
    if (!grepl("^[.A-Za-z][.A-Za-z0-9_]*$", id)) return(character(0))
    if (bare_is_name && identical(id, tok)) return(tok)
    vars[[id]] %||% character(0)
  }
  char_only <- "character\\.only\\s*=\\s*(TRUE|T)\\b"

  # Only a line with one of these words can hold a hit below: one test over
  # all lines finds them, and only those go through the patterns one line at a
  # time. On every line, the patterns took most of code_check's time, 0.3 ms a
  # line: minutes for a script of 800,000 lines (#700).
  maybe <- if (lang == "R") grepl("library|require|p_load|install|::", code_text, useBytes = TRUE) else
    grepl("^\\s*(?:from|import)\\s", code_text, perl = TRUE, useBytes = TRUE)

  # groundhog.library("library(a); library(b)", date) holds code in a string;
  # in any other file, a call named inside a string is text, not a call:
  # message("please run library(x) first"), and the XPath "ancestor::sec"
  code_in_strings <- any(grepl("groundhog.library", code_text, fixed = TRUE))
  for (ln in which(maybe)) {
    L <- code_text[ln]

    if (lang == "R") {
      # library(x) / library("x") / require(x) / requireNamespace("x") — ALL
      # occurrences on the line, not just the first: authors commonly
      # semicolon-chain a whole block of library() calls on one line
      # ("library(a); library(b); library(c)"), and cap()'s regexec() only
      # ever returns a single match per call. Confirmed as a real bug against
      # a real corpus paper's script, which chained 14 library() calls on one
      # line — only the first (its own package) was ever detected, so the
      # other 13 (including one genuinely needed at runtime) were silently
      # never installed, and the script errored on the first missing one.
      #
      # A bare word is a package name for library()/require(), unless the call
      # sets character.only = TRUE; requireNamespace() always evaluates its
      # argument, so a bare word there is always a variable.
      #
      # Not when a point comes before the name: groundhog.library(c("a", "b"),
      # date) was read as library(c), so a package called "c" was installed.
      # It has its own search, below this loop.
      for (fn in c("library", "require", "requireNamespace")) {
        m <- gregexpr(sprintf("(?<![\\w.])%s\\s*\\(\\s*(?:package\\s*=\\s*)?([A-Za-z0-9._'\"]+)([^)]*)", fn),
                      L, perl = TRUE)
        g <- regmatches(L, m)[[1]]
        for (k in seq_along(g)) {
          call <- g[k]
          if (!code_in_strings && .code_pos_in_string(L, m[[1]][k])) next
          parts <- regmatches(call, regexec(
            sprintf("^%s\\s*\\(\\s*(?:package\\s*=\\s*)?([A-Za-z0-9._'\"]+)(.*)$", fn), call,
            perl = TRUE))[[1]]
          # another named argument comes first: library(help = dplyr)
          if (grepl("^\\s*=(?!=)", parts[3], perl = TRUE)) next
          bare_is_name <- fn != "requireNamespace" &&
            !grepl(char_only, parts[3], perl = TRUE)
          add(arg_packages(parts[2], bare_is_name), fn, ln)
        }
      }
      # lapply(pkgs, library, character.only = TRUE) and the same with
      # sapply/vapply/Map/purrr's map/walk and require: loads every package
      # in the variable. Also through a function of its own,
      # lapply(pkgs, function(x) library(x, character.only = T)), which left
      # tmap uninstalled in 10.1002/pan3.10736 (#568).
      fn_wrap <- "(?:function\\s*\\([^)]*\\)|\\\\\\s*\\([^)]*\\))?\\s*\\{?\\s*(?:suppress\\w+\\s*\\(\\s*)?"
      ap <- regmatches(L, gregexpr(paste0(
        "\\b(?:lapply|sapply|vapply|walk|map)\\s*\\(\\s*([.A-Za-z][.A-Za-z0-9_]*)",
        "\\s*,\\s*(?:FUN\\s*=\\s*)?", fn_wrap, "(library|require)\\b"), L, perl = TRUE))[[1]]
      for (call in ap) {
        parts <- regmatches(call, regexec(
          paste0("\\(\\s*([.A-Za-z][.A-Za-z0-9_]*)\\s*,\\s*(?:FUN\\s*=\\s*)?", fn_wrap, "(library|require)\\b"),
          call, perl = TRUE))[[1]]
        add(vars[[parts[2]]] %||% character(0), parts[3], ln)
      }
      # pacman::p_load(a, b, c) — one or more comma-separated packages. With
      # character.only = TRUE, or given as p_load(char = pkgs), the arguments
      # are variables instead.
      # install.packages("x") / renv::install("x") / BiocManager::install("x"):
      # the first argument, a name or c(...) of names. It is always evaluated,
      # so a bare word there is a variable.
      m <- gregexpr("\\binstall(?:\\.packages)?\\s*\\(\\s*(c\\s*\\([^)]*\\)|[^,)]+)",
                    L, perl = TRUE)
      for (call in regmatches(L, m)[[1]]) {
        arg <- sub("^install(?:\\.packages)?\\s*\\(\\s*", "", call, perl = TRUE)
        arg <- sub("^c\\s*\\((.*)\\)$", "\\1", trimws(arg))
        toks <- strsplit(arg, "\\s*,\\s*")[[1]]
        add(unlist(lapply(toks, arg_packages, bare_is_name = FALSE)), "install", ln)
      }
      # pkg::fun / pkg:::fun namespace-qualified calls (all on the line), but not
      # the source in groundhog.library("github::user/repo", date)
      ns_at <- gregexpr("\\b(?!(?:github|gitlab)::[\\w.-]+/)([A-Za-z][A-Za-z0-9._]*):{2,3}", L, perl = TRUE)
      ns <- regmatches(L, ns_at)[[1]]
      # not inside a string: "std::vector", "see dplyr::filter"
      if (length(ns) > 0 && !code_in_strings)
        ns <- ns[!vapply(ns_at[[1]], function(p) .code_pos_in_string(L, p), logical(1))]
      if (length(ns) > 0) add(sub(":{2,3}$", "", ns), "namespace", ln)

    } else if (lang == "Python") {
      # from a.b import c  ->  top-level package a
      fr <- cap("^\\s*from\\s+([A-Za-z0-9_.]+)\\s+import\\b", L, 1)
      if (!is.na(fr)) add(sub("\\..*$", "", fr), "import", ln)
      # import a, b.c as d  ->  top-level a, b (drop "as alias" and submodules)
      im <- cap("^\\s*import\\s+(.+)$", L, 1)
      # import os; import json: the statements after the first one too
      if (!is.na(im)) im <- sub(";.*$", "", gsub(";\\s*import\\s+", ", ", im))
      if (!is.na(im)) {
        parts <- strsplit(im, "\\s*,\\s*")[[1]]
        top <- sub("\\..*$", "", sub("\\s+as\\s+.*$", "", trimws(parts)))
        add(top, "import", ln)
      }
    }
  }

  # groundhog.library() loads its first argument: a name in quotes or not, a
  # GitHub "user/repo", c(...), which may run over several lines, or a variable
  # holding these. In the form groundhog.library("library(a); library(b)", date)
  # the argument is a piece of code, which the library() search above has read.
  if (lang == "R") {
    joined <- paste(code_text, collapse = "\n")
    # pacman::p_load(a, b, c): one or more packages, which may run over several
    # lines. With character.only = TRUE, or given as p_load(char = pkgs), the
    # arguments are variables instead.
    m <- gregexpr("\\bp_load\\s*\\([^)]*\\)", joined, perl = TRUE)
    calls <- regmatches(joined, m)[[1]]
    nl_at <- gregexpr("\n", joined, fixed = TRUE)[[1]]
    nl_at <- nl_at[nl_at > 0]
    for (i in seq_along(calls)) {
      pl <- sub("(?s)^p_load\\s*\\((.*)\\)$", "\\1", calls[i], perl = TRUE)
      args <- strsplit(trimws(pl), "\\s*,\\s*")[[1]]
      chr <- grepl("^\\s*char\\s*=", args)
      args[chr] <- sub("^\\s*char\\s*=\\s*", "", args[chr])
      bare_is_name <- !any(chr) && !grepl(char_only, pl, perl = TRUE)
      args <- args[!grepl("=", args)]   # other named arguments
      add(unlist(lapply(args, arg_packages, bare_is_name = bare_is_name)), "p_load",
          findInterval(m[[1]][i], nl_at) + 1L)
    }
    m <- gregexpr("(?<![\\w.])groundhog\\.library\\s*\\(\\s*(?:pkg\\s*=\\s*)?(?:c\\s*\\([^)]*\\)|[^,)]+)",
                  joined, perl = TRUE)
    calls <- regmatches(joined, m)[[1]]
    for (i in seq_along(calls)) {
      arg <- sub("(?s)^.*?\\(\\s*(?:pkg\\s*=\\s*)?", "", calls[i], perl = TRUE)
      arg <- sub("(?s)^c\\s*\\((.*)\\)$", "\\1", trimws(arg), perl = TRUE)
      toks <- trimws(strsplit(arg, ",", fixed = TRUE)[[1]])
      pkgs <- unlist(lapply(toks, function(tok)
        if (tok %in% names(vars)) vars[[tok]] else arg_packages(tok, bare_is_name = TRUE)))
      ln <- nchar(gsub("[^\n]", "", substr(joined, 1L, m[[1]][i]))) + 1L
      add(sub("@.*$", "", sub("^.*/", "", pkgs)), "groundhog", ln)
    }
    line_of <- function(pos) nchar(gsub("[^\n]", "", substr(joined, 1L, pos))) + 1L
    # c("a", "b") given straight to lapply()/sapply() with library or require,
    # not through a variable (#695, point 34)
    m <- gregexpr(paste0("\\b(?:lapply|sapply|vapply|walk|map)\\s*\\(\\s*(c\\s*\\([^()]*\\))\\s*,\\s*",
                         "(?:FUN\\s*=\\s*)?(?:function\\s*\\([^)]*\\)\\s*\\{?\\s*)?(library|require)\\b"),
                  joined, perl = TRUE)
    calls <- regmatches(joined, m)[[1]]
    for (i in seq_along(calls)) {
      vec <- sub("(?s)^[^(]*\\(\\s*(c\\s*\\([^()]*\\)).*$", "\\1", calls[i], perl = TRUE)
      fn <- sub("(?s)^.*\\b(library|require)$", "\\1", calls[i], perl = TRUE)
      add(.code_literal_strings(vec), fn, line_of(m[[1]][i]))
    }
    # the script's own install-and-load functions, called with a variable or a
    # literal vector (see .code_loader_functions())
    for (f in .code_loader_functions(code_text)) {
      m <- gregexpr(sprintf("(?<![\\w.])%s\\s*\\(\\s*(c\\s*\\([^()]*\\)|[.A-Za-z][.A-Za-z0-9_]*)\\s*[,)]",
                            gsub(".", "\\.", f, fixed = TRUE)), joined, perl = TRUE)
      calls <- regmatches(joined, m)[[1]]
      for (i in seq_along(calls)) {
        arg <- trimws(sub(sprintf("(?s)^%s\\s*\\(\\s*(.*?)\\s*[,)]$", gsub(".", "\\.", f, fixed = TRUE)),
                          "\\1", calls[i], perl = TRUE))
        pkgs <- if (grepl("^c\\s*\\(", arg)) .code_literal_strings(arg) else vars[[arg]] %||% character(0)
        add(pkgs, "loader", line_of(m[[1]][i]))
      }
    }
  }

  if (length(hits) == 0) return(empty)
  # one data frame for all hits, not one for every hit
  n_each <- lengths(lapply(hits, `[[`, "package"))
  out <- data.frame(package = unlist(lapply(hits, `[[`, "package")),
                    source = rep(vapply(hits, `[[`, character(1), "source"), n_each),
                    line = rep(vapply(hits, function(h) as.integer(h$line), integer(1)), n_each))
  # Drop non-identifier captures (e.g. a stray operator) and de-duplicate.
  out <- out[grepl("^[A-Za-z][A-Za-z0-9._]*$", out$package), , drop = FALSE]
  unique(out)
}

# Character values a script assigns literally to a variable, for
# code_library_names() to resolve a package-list variable (issue #421).
# Recognises `name <- c("a", "b")` (also `=` / `<<-`, and a c(...) spread over
# several lines), `name <- "a"`, and a for-loop variable over such a vector,
# `for (v in name)`, which takes the vector's values. Anything else -- a
# vector built by a function call, indexing, or other variables -- is not
# resolved, since static analysis cannot know its value. Returns a named list
# of character vectors; a later assignment to the same name wins.
.code_char_vector_vars <- function(code_text) {
  joined <- paste(code_text, collapse = "\n")
  id <- "[.A-Za-z][.A-Za-z0-9_]*"
  out <- list()

  pat <- sprintf(paste0("(?m)^\\s*(%s)\\s*(?:<<-|<-|=)\\s*",
                        "(c\\s*\\([^()]*\\)|['\"][^'\"\n]*['\"])"), id)
  hits <- regmatches(joined, gregexpr(pat, joined, perl = TRUE))[[1]]
  for (h in hits) {
    parts <- regmatches(h, regexec(pat, h, perl = TRUE))[[1]]
    value <- sub("^c\\s*\\((.*)\\)$", "\\1", parts[3])
    strs <- regmatches(value, gregexpr("(['\"])[^'\"\n]*\\1", value, perl = TRUE))[[1]]
    # Only a vector of nothing but quoted strings is a literal package list.
    rest <- gsub("(['\"])[^'\"\n]*\\1", "", value, perl = TRUE)
    if (length(strs) == 0 || grepl("[^[:space:],]", rest)) next
    out[[parts[2]]] <- gsub("^['\"]|['\"]$", "", strs)
  }

  loops <- regmatches(joined, gregexpr(
    sprintf("\\bfor\\s*\\(\\s*(%s)\\s+in\\s+(%s)\\s*\\)", id, id),
    joined, perl = TRUE))[[1]]
  for (l in loops) {
    parts <- regmatches(l, regexec(
      sprintf("\\(\\s*(%s)\\s+in\\s+(%s)\\s*\\)", id, id), l, perl = TRUE))[[1]]
    if (!is.null(out[[parts[3]]])) out[[parts[2]]] <- out[[parts[3]]]
  }
  # a loop over a literal vector, `for (p in c("fGarch", "dplyr"))` (#695, point 34)
  lit_loops <- regmatches(joined, gregexpr(
    sprintf("\\bfor\\s*\\(\\s*(%s)\\s+in\\s+c\\s*\\([^()]*\\)\\s*\\)", id), joined, perl = TRUE))[[1]]
  for (l in lit_loops) {
    v <- sub(sprintf("^for\\s*\\(\\s*(%s)\\s+in.*$", id), "\\1", l, perl = TRUE)
    strs <- .code_literal_strings(sub("^[^(]*\\(\\s*[^ ]+\\s+in\\s+", "", l, perl = TRUE))
    if (length(strs)) out[[v]] <- strs
  }
  out
}

# The quoted strings of a literal c("a", "b") (or "a"), when it holds nothing
# else; character(0) otherwise.
.code_literal_strings <- function(x) {
  value <- sub("(?s)^\\s*c\\s*\\((.*)\\)\\s*\\)?\\s*$", "\\1", x, perl = TRUE)
  strs <- regmatches(value, gregexpr("(['\"])[^'\"\n]*\\1", value, perl = TRUE))[[1]]
  rest <- gsub("(['\"])[^'\"\n]*\\1", "", value, perl = TRUE)
  if (!length(strs) || grepl("[^[:space:],)]", rest)) return(character(0))
  gsub("^['\"]|['\"]$", "", strs)
}

# Functions a script defines that load or install the packages they are given:
# a paper's own install-and-load helper, `ipak <- function(pkg) { ...
# install.packages(new.pkg); sapply(pkg, require, character.only = TRUE) }`. Its
# body calls library(), require(), install.packages() or p_load() on its argument
# rather than on a name (character.only, or install.packages() of a variable).
# Gmisc and epitools, given to such a function in mp20212909, were never
# installed (#695, point 34). Returns the functions' names.
.code_loader_functions <- function(code_text) {
  joined <- paste(code_text, collapse = "\n")
  id <- "[.A-Za-z][.A-Za-z0-9_]*"
  defs <- gregexpr(sprintf("(%s)\\s*(?:<-|=)\\s*function\\s*\\(", id), joined, perl = TRUE)[[1]]
  if (defs[1] < 0) return(character(0))
  starts <- as.integer(defs)
  lens <- attr(defs, "match.length")
  chars <- strsplit(joined, "", fixed = TRUE)[[1]]
  out <- character(0)
  for (k in seq_along(starts)) {
    name <- sub(sprintf("^(%s).*$", id), "\\1", substr(joined, starts[k], starts[k] + lens[k] - 1), perl = TRUE)
    # the body: from the first "{" after the arguments to its matching "}", or
    # the rest of the line for a body without braces; at most 5,000 characters
    from <- starts[k] + lens[k]
    to <- min(length(chars), from + 5000L)
    seg <- chars[from:to]
    open <- which(seg == "{")[1]
    nl <- which(seg == "\n")[1]
    body <- if (!is.na(open) && (is.na(nl) || open < nl + 200)) {
      depth <- cumsum((seg == "{") - (seg == "}"))
      end <- which(depth == 0 & seq_along(seg) > open)[1]
      paste(seg[open:(if (is.na(end)) length(seg) else end)], collapse = "")
    } else paste(seg[seq_len(if (is.na(nl)) length(seg) else nl)], collapse = "")
    loads_arg <- grepl("(?:library|require)\\s*\\([^)]*character\\.only\\s*=\\s*(?:TRUE|T)\\b", body, perl = TRUE) ||
      grepl("\\b(?:lapply|sapply|vapply|walk|map)\\s*\\([^,]+,\\s*(?:library|require)\\b", body, perl = TRUE) ||
      grepl("\\binstall\\.packages\\s*\\(\\s*[.A-Za-z][.A-Za-z0-9_]*\\s*[,)\\[]", body, perl = TRUE)
    if (loads_arg) out <- c(out, name)
  }
  unique(out)
}

#' Distinct packages from a code_check table
#'
#' The `code_check` module stores the packages each code file loads as a
#' comma-joined string in its `table$packages` column. This returns the sorted,
#' de-duplicated union across a set of those rows — the paper-level dependency
#' list used for the module summary, the manifest `code` section, and the
#' `requirements.txt` written into a Psych-DS archive by `convert_psychds()`.
#'
#' @param packages a character vector of comma-joined package strings (e.g.
#'   `code_check(...)$table$packages`), or a `code_check` table (data frame with
#'   a `packages` column).
#'
#' @returns a sorted character vector of distinct package names (possibly empty)
#' @export
#'
#' @examples
#' code_packages(c("dplyr, ggplot2", "", "dplyr, tidyr"))
code_packages <- function(packages) {
  if (is.data.frame(packages)) packages <- packages$packages
  packages <- packages[!is.na(packages) & nzchar(packages)]
  if (length(packages) == 0) return(character(0))
  strsplit(paste(packages, collapse = ", "), "\\s*,\\s*")[[1]] |>
    unique() |> sort()
}

#' Detect whether a paper pinned its R/package versions
#'
#' Checks a repository's files for the three ways authors commonly pin the
#' environment their analysis depended on, so a later reproduction attempt
#' knows which R and package versions were actually used rather than
#' whatever happens to be current: an `renv.lock` file (parsed for the R
#' version and every locked package + its version/source), a `sessionInfo()`
#' / `sessioninfo::session_info()` text dump (matched by filename, since
#' authors deposit these as a dedicated file rather than burying them in
#' unrelated text — see `@details`), or a `groundhog::groundhog.library()` /
#' `checkpoint::checkpoint()` call in the R code, which pin by date instead of
#' a lockfile. Static analysis only: this reports what was DECLARED, not
#' whether the declared versions still install today (that risk is what
#' `repro_install_deps()`'s CRAN Archive fallback exists for).
#'
#' @details
#' The `sessionInfo()` scan is filename-gated, not a blanket content scan of
#' every text file in the repository: it looks at files whose name suggests
#' they ARE such a dump (`sessioninfo`/`session_info`/`session-info`,
#' case-insensitive, any extension — the two forms actually seen in a real
#' corpus are `sessionInfo.txt` and `session_info.txt`) plus any `readme*`
#' file, since authors sometimes paste the dump into a README instead of a
#' dedicated file. A blanket scan of every `.txt`/`.md`/`.log` file was
#' considered and rejected: it would also match a paper's own methods prose
#' mentioning an R version in a sentence, which is not a pinned-environment
#' record.
#'
#' `renv.lock` is matched by its fixed, case-sensitive filename (that is the
#' one name `renv` itself ever writes) and searched for anywhere in the
#' repository tree, not just the top level — a paper can deposit more than
#' one (e.g. one per study folder), and all are reported.
#'
#' `groundhog`/`checkpoint` are detected by the PINNING CALL itself
#' (`groundhog.library(pkg, "YYYY-MM-DD")`, `checkpoint("YYYY-MM-DD")`), not
#' merely `library(groundhog)`/`library(checkpoint)`: loading the package is
#' not evidence it was used to pin anything, so a bare `library()` call does
#' not count. The date may be held in a variable the same script assigns it
#' to; a call in a comment does not count.
#'
#' The packages a `sessionInfo()` or `session_info()` record lists are read by
#' [.code_session_packages()]. A file that only mentions an R version still
#' counts as a `sessionInfo` record, but has no rows in `session_packages`.
#' A record pasted into an R script, usually as comments, also counts, but only
#' when it lists packages: a comment such as "needs R version 4.2.0" does not.
#'
#' @param all_files the full repo file listing
#'   (`repo_check`'s table: needs `file_name`, `file_url`, `repo_url`,
#'   `file_location` where available)
#' @param code_text_list a named list of already-read R file text (names are
#'   file_names) — reused for the groundhog/checkpoint scan and for records
#'   pasted into scripts, so no file is downloaded or read twice
#' @param max_file_size passed to [download_repo_files()]
#'   for any candidate file not yet local
#' @param max_download_size passed to [download_repo_files()]
#' @param cache passed to [download_repo_files()]
#' @param skip_on_api_limit passed to [download_repo_files()]
#'
#' @returns a list:
#'   `pinned` (logical, TRUE if any mechanism was found),
#'   `mechanisms` (character vector, any of
#'      `renv.lock`, `sessionInfo`, `groundhog`, `checkpoint`),
#'   `r_versions` (character vector of R version strings found, one per source),
#'   `renv_files` (character vector of `renv.lock` file_names found),
#'   `renv_packages` (data frame `file_name`, `package`, `version`, `source`,
#'      `remote` (`"user/repo@ref"` for a package from GitHub, else `NA`)
#'      — one row per locked package, across all `renv.lock` files found),
#'   `sessioninfo_files` (character vector of matched file_names),
#'   `session_packages` (data frame with the same columns — one row per package
#'      version the `sessionInfo()`/`session_info()` records list),
#'   `pin_dates` (data frame `mechanism` (`groundhog` or `checkpoint`), `date`
#'      — one row per distinct date),
#'   `python_files` (character vector of the file_names of Python package
#'      lists: `requirements*.txt`, `environment.yml`, `Pipfile(.lock)`,
#'      `poetry.lock`, `uv.lock`, `pyproject.toml`),
#'   `python_pinned` (logical, TRUE if any Python package list was found;
#'      `pinned` stays about R only),
#'   `file_location` (named character vector, file_name -> resolved local
#'      path, for every candidate file this call downloaded — a caller
#'      re-checking a SUBSET of `all_files` per paper can splice these back
#'      into its own copy of `all_files` first, so the same file is never
#'      downloaded twice across repeat calls)
#' @keywords internal
.code_version_pin_check <- function(all_files, code_text_list = list(),
                                    max_file_size = 100, max_download_size = 500,
                                    cache = FALSE, skip_on_api_limit = FALSE,
                                    max_files_per_repo = Inf) {
  out <- list(pinned = FALSE, mechanisms = character(0),
             r_versions = character(0), renv_files = character(0),
             renv_packages = data.frame(file_name = character(0),
                                        package = character(0),
                                        version = character(0),
                                        source = character(0),
                                        remote = character(0)),
             sessioninfo_files = character(0),
             session_packages = data.frame(file_name = character(0),
                                           package = character(0),
                                           version = character(0),
                                           source = character(0),
                                           remote = character(0)),
             pin_dates = data.frame(mechanism = character(0), date = character(0)),
             python_files = character(0), python_pinned = FALSE,
             file_location = character(0))
  if (is.null(all_files) || nrow(all_files) == 0) return(out)

  base_nm <- basename(gsub("\\\\", "/", all_files$file_name))

  # ── renv.lock ────────────────────────────────────────────────────────────
  is_renv <- base_nm == "renv.lock"
  if (any(is_renv)) {
    renv_rows <- all_files[is_renv, , drop = FALSE]
    need_dl <- (is.na(renv_rows$file_location) | !nzchar(renv_rows$file_location %||% "")) &
      !is.na(renv_rows$file_url) & nzchar(renv_rows$file_url %||% "")
    if (any(need_dl)) {
      # The FULL listing (for the file count and the choice of files for the budget, #699) (all_files), not just this
      # renv.lock-only subset -- see download_repo_files()'s repo_listing
      # roxygen.
      dl <- tryCatch(
        download_repo_files(renv_rows[need_dl, , drop = FALSE],
                            max_file_size = max_file_size,
                            max_download_size = max_download_size,
                            max_files_per_repo = max_files_per_repo,
                            repo_listing = all_files,
                            cache = cache,
                            skip_on_api_limit = skip_on_api_limit),
        error = function(e) NULL)
      if (!is.null(dl)) renv_rows$file_location[need_dl] <- dl$file_location
    }
    out$file_location <- c(out$file_location, stats::setNames(
      renv_rows$file_location, renv_rows$file_name))
    for (i in seq_len(nrow(renv_rows))) {
      loc <- renv_rows$file_location[i]
      # the file is there, also when it could not be downloaded or read
      out$renv_files <- c(out$renv_files, renv_rows$file_name[i])
      if (is.na(loc) || !nzchar(loc) || !file.exists(loc)) next
      lock <- tryCatch(jsonlite::fromJSON(loc, simplifyVector = FALSE),
                       error = function(e) NULL)
      if (is.null(lock)) next
      rv <- lock$R$Version
      if (!is.null(rv)) out$r_versions <- c(out$r_versions, as.character(rv))
      pkgs <- lock$Packages
      if (length(pkgs) > 0) {
        pkg_rows <- lapply(pkgs, function(p) data.frame(
          file_name = renv_rows$file_name[i],
          package = p$Package %||% NA_character_,
          version = p$Version %||% NA_character_,
          source = p$Source %||% NA_character_,
          remote = .code_renv_remote(p)))
        out$renv_packages <- dplyr::bind_rows(out$renv_packages,
                                              dplyr::bind_rows(pkg_rows))
      }
    }
    if (length(out$renv_files) > 0) out$mechanisms <- c(out$mechanisms, "renv.lock")
  }

  # ── sessionInfo() / session_info() dump ─────────────────────────────────
  # Filename-gated (see roxygen @details): a dedicated file, or a README that
  # might embed the dump, downloaded only if not already local.
  is_si_name <- grepl("session[_-]?info", base_nm, ignore.case = TRUE)
  # Names that START with a README name only ("read.me.txt" too, #487), not
  # every name .is_readme_name() accepts: each candidate may be downloaded.
  is_readme  <- grepl("^read[ _.-]?me", base_nm, ignore.case = TRUE)
  # revdep/ holds a package's tests of other packages; its README names the R
  # version of those tests, not of the analysis (found in real repositories).
  # A README in a folder of installed software (node_modules) is a package's
  # own, never the authors' sessionInfo() (#920: 380 of 381 READMEs in one
  # deposit, downloaded one by one)
  si_candidates <- (is_si_name | is_readme) & !.in_folder(all_files, "revdep") &
    !.in_installed_software_rows(all_files)
  if (any(si_candidates)) {
    si_rows <- all_files[si_candidates, , drop = FALSE]
    need_dl <- (is.na(si_rows$file_location) | !nzchar(si_rows$file_location %||% "")) &
      !is.na(si_rows$file_url) & nzchar(si_rows$file_url %||% "")
    if (any(need_dl)) {
      # The FULL listing (for the file count and the choice of files for the budget, #699) (all_files), not just this
      # sessionInfo/README-only subset -- see download_repo_files()'s
      # repo_listing roxygen.
      dl <- tryCatch(
        download_repo_files(si_rows[need_dl, , drop = FALSE],
                            max_file_size = max_file_size,
                            max_download_size = max_download_size,
                            max_files_per_repo = max_files_per_repo,
                            repo_listing = all_files,
                            cache = cache,
                            skip_on_api_limit = skip_on_api_limit),
        error = function(e) NULL)
      if (!is.null(dl)) si_rows$file_location[need_dl] <- dl$file_location
    }
    out$file_location <- c(out$file_location, stats::setNames(
      si_rows$file_location, si_rows$file_name))
    # sessionInfo()'s own first line: "R version 4.4.2 (2024-10-31)". Matched
    # against R's real print format (confirmed against real corpus files),
    # not guessed.
    rv_pat <- "R version ([0-9]+\\.[0-9]+\\.[0-9]+)"
    for (i in seq_len(nrow(si_rows))) {
      loc <- si_rows$file_location[i]
      if (is.na(loc) || !nzchar(loc) || !file.exists(loc)) {
        # a text file named sessionInfo that could not be downloaded counts by
        # its name, as an renv.lock does
        if (grepl("session[_-]?info[^.]*\\.(txt|md|log)$", base_nm[si_candidates][i], ignore.case = TRUE))
          out$mechanisms <- c(out$mechanisms, "sessionInfo")
        next
      }
      txt <- tryCatch(code_read(loc), error = function(e) NULL)
      if (is.null(txt) || !length(txt)) next
      # code_read() is documented to return one element per line, but is not
      # trusted blindly here: for at least one real corpus file it returned
      # the WHOLE file as a single element with embedded newline characters
      # (an encoding/line-ending edge case neither readr::read_lines() nor
      # its readLines() fallback split correctly) -- re-splitting on "\n"
      # defensively is a no-op when txt is already one-line-per-element, and
      # fixes the case when it is not. This is what surfaced the real bug:
      # sub(".*pattern.*", "\\1", hit) on a MULTI-LINE hit (paste0(".*", ...)
      # does not match "\n" by default) spliced together the LEADING text
      # before "R version" with the version digits themselves, e.g.
      # extracting "\n4.5.0" instead of "4.5.0" -- which then produced a
      # Docker image tag with a literal embedded newline
      # ("rocker/r-ver:\n4.5.0"), silently breaking every `docker run` call
      # with "invalid reference format". Confirmed directly against a real
      # failing run.
      txt <- unlist(strsplit(txt, "\n", fixed = TRUE))
      hit <- grep(rv_pat, txt, value = TRUE, perl = TRUE)[1]
      if (!is.na(hit)) {
        # regmatches() on the capture group directly, not a sub(".*x.*", "\\1")
        # splice: immune to what surrounds the match on the SAME line, and
        # cannot pull in any other line's text the way the splice did above.
        m <- regexpr(rv_pat, hit, perl = TRUE)
        version <- regmatches(hit, m)
        version <- sub("^R version ", "", version)
        out$r_versions <- c(out$r_versions, version)
      }
      si_pkgs <- .code_session_packages(txt)
      if (nrow(si_pkgs) > 0) {
        si_pkgs <- cbind(file_name = si_rows$file_name[i], si_pkgs)
        out$session_packages <- dplyr::bind_rows(out$session_packages, si_pkgs)
      }
      if (!is.na(hit) || nrow(si_pkgs) > 0)
        out$sessioninfo_files <- c(out$sessioninfo_files, si_rows$file_name[i])
    }
  }
  # A record pasted into a script, usually as comments. Only with a list of
  # packages: a comment that names an R version does not say what was used.
  for (i in seq_along(code_text_list)) {
    txt <- as.character(code_text_list[[i]])
    bad <- !validUTF8(txt)
    txt[bad] <- iconv(txt[bad], "latin1", "UTF-8", sub = "")
    txt <- unlist(strsplit(txt, "\n", fixed = TRUE))
    if (!length(txt)) next   # an empty script
    si_pkgs <- .code_session_packages(txt)
    if (nrow(si_pkgs) == 0) next
    fn <- names(code_text_list)[i] %||% NA_character_
    out$session_packages <- dplyr::bind_rows(out$session_packages, cbind(file_name = fn, si_pkgs))
    out$sessioninfo_files <- c(out$sessioninfo_files, fn)
    # comments, or a record without comment signs; not code such as print("R version 4.2.0")
    hit <- grep("^\\s*(?:#.*|version\\s+)?R version [0-9]+\\.[0-9]+\\.[0-9]+", txt, value = TRUE, perl = TRUE)[1]
    if (!is.na(hit)) {
      version <- regmatches(hit, regexpr("R version [0-9]+\\.[0-9]+\\.[0-9]+", hit, perl = TRUE))
      out$r_versions <- c(out$r_versions, sub("^R version ", "", version))
    }
  }
  if (length(out$sessioninfo_files) > 0) out$mechanisms <- c(out$mechanisms, "sessionInfo")

  # ── groundhog / checkpoint date-pinning calls ───────────────────────────
  # The pinning CALL itself, with a date-shaped argument -- library(groundhog)
  # / library(checkpoint) alone is not evidence anything was pinned (see
  # roxygen @details).
  out$pin_dates <- unique(dplyr::bind_rows(c(
    list(out$pin_dates), unname(lapply(code_text_list, .code_pin_dates)))))
  if ("groundhog" %in% out$pin_dates$mechanism) out$mechanisms <- c(out$mechanisms, "groundhog")
  if ("checkpoint" %in% out$pin_dates$mechanism) out$mechanisms <- c(out$mechanisms, "checkpoint")

  # ── Python package lists ────────────────────────────────────────────────
  # By file name only: the files pip, conda, pipenv, poetry and uv write.
  py_re <- paste0("^(requirements|constraints)([_.-][a-z0-9]+)*\\.(txt|in)$|",
                  "^pipfile(\\.lock)?$|^poetry\\.lock$|^uv\\.lock$|",
                  "^environment\\.ya?ml$|^conda[_.-]?lock\\.ya?ml$|^pyproject\\.toml$")
  out$python_files <- all_files$file_name[grepl(py_re, base_nm, ignore.case = TRUE)]
  out$python_pinned <- length(out$python_files) > 0

  out$mechanisms <- unique(out$mechanisms)
  out$r_versions <- unique(out$r_versions)
  out$pinned <- length(out$mechanisms) > 0
  out
}

# Where an renv.lock entry says a package came from GitHub: "user/repo@ref",
# with the exact commit when the file records it. NA for any other package.
.code_renv_remote <- function(p) {
  if (is.null(p$RemoteUsername) || is.null(p$RemoteRepo)) return(NA_character_)
  ref <- p$RemoteSha %||% p$RemoteRef
  paste0(p$RemoteUsername, "/", p$RemoteRepo, if (!is.null(ref)) paste0("@", ref))
}

#' The package versions a sessionInfo() or session_info() record lists
#'
#' Reads the two forms R writes. `sessionInfo()` lists `name_version` items
#' under "other attached packages:" and "loaded via a namespace", on lines
#' starting with an index such as `[1]`. `sessioninfo::session_info()` and
#' `devtools::session_info()` write a table with a header row starting
#' `package * version date`. Text that has neither heading gives no rows, so a
#' README that mentions an R version is not taken for a list of packages. A
#' `## ` or `> ` before each line, as in a knitted document, is ignored.
#' Packages that are part of R itself (`stats`, `compiler`) are left out.
#'
#' @param txt character vector with one line per element
#'
#' @returns a data frame `package`, `version`, `source` (`GitHub`,
#'   `Bioconductor`, `Local`, `Repository`, or `NA` for `sessionInfo()`, which
#'   does not say) and `remote` (`"user/repo@ref"` for GitHub, else `NA`)
#' @keywords internal
.code_session_packages <- function(txt) {
  empty <- data.frame(package = character(0), version = character(0),
                      source = character(0), remote = character(0))
  bad <- !validUTF8(txt)
  txt[bad] <- iconv(txt[bad], "latin1", "UTF-8", sub = "")
  txt <- sub("^\\s*(?:#+|>)\\s?", "", txt, perl = TRUE)
  rows <- list()
  n <- length(txt)

  item_pat <- "(?<![A-Za-z0-9._])([A-Za-z][A-Za-z0-9.]*)_([0-9]+(?:[.-][0-9]+)+)"
  heads <- grep("^\\s*(other attached packages|loaded via a namespace)", txt)
  for (h in heads) {
    j <- h + 1L
    while (j <= n && grepl("^\\s*\\[[0-9]+\\]", txt[j])) {
      items <- regmatches(txt[j], gregexpr(item_pat, txt[j], perl = TRUE))[[1]]
      if (length(items) > 0) rows[[length(rows) + 1L]] <- data.frame(
        package = sub("_.*$", "", items), version = sub("^[^_]*_", "", items),
        source = NA_character_, remote = NA_character_)
      j <- j + 1L
    }
  }

  # The flag columns (`P`, `V`, `!`) come before the name, and `*` after it.
  row_pat <- paste0("^\\s*(?:[A-Z!]+\\s+)?([A-Za-z][A-Za-z0-9.]*)\\s+(?:\\*\\s+)?",
                    "([0-9]+(?:[.-][0-9]+)+)\\s+\\d{4}-\\d{2}-\\d{2}\\s+",
                    "(?:\\[[0-9?]+\\]\\s+)?(.*)$")
  heads <- grep("^\\s*(?:!\\s+)?package\\s+\\*?\\s*(?:loadedversion|version)\\s+date", txt, perl = TRUE)
  for (h in heads) {
    j <- h + 1L
    while (j <= n && grepl(row_pat, txt[j], perl = TRUE)) {
      p <- regmatches(txt[j], regexec(row_pat, txt[j], perl = TRUE))[[1]]
      src <- trimws(p[4])
      is_gh <- grepl("^git ?hub", src, ignore.case = TRUE)
      rows[[length(rows) + 1L]] <- data.frame(
        package = p[2], version = p[3],
        source = if (is_gh) "GitHub"
          else if (grepl("^bioc", src, ignore.case = TRUE)) "Bioconductor"
          else if (grepl("^local", src, ignore.case = TRUE)) "Local"
          else "Repository",
        remote = if (is_gh && grepl("\\(([^)]+)\\)", src))
          sub("^.*\\(([^)]+)\\).*$", "\\1", src) else NA_character_)
      j <- j + 1L
    }
  }

  if (length(rows) == 0) return(empty)
  out <- dplyr::bind_rows(rows)
  base_pkgs <- rownames(utils::installed.packages(priority = "base"))
  out <- out[!out$package %in% base_pkgs, , drop = FALSE]
  out <- out[!duplicated(out[c("package", "version")]), , drop = FALSE]
  rownames(out) <- NULL
  out
}

# The dates one script passes to groundhog.library() and checkpoint(), as a
# data frame `mechanism`, `date`. The date is written in the call, or held in a
# variable the script assigns it to: `day <- "2023-01-01"` followed by
# `groundhog.library(pkgs, day)` was not seen before. Comments are removed
# first, because the date decides which versions are installed.
.code_pin_dates <- function(code_text) {
  empty <- data.frame(mechanism = character(0), date = character(0))
  if (!length(code_text)) return(empty)
  # only these two calls are searched for below
  if (!any(grepl("groundhog|checkpoint", code_text, useBytes = TRUE))) return(empty)
  bad <- !validUTF8(code_text)
  code_text[bad] <- iconv(code_text[bad], "latin1", "UTF-8", sub = "")
  code_text <- code_remove_comments(code_text, "R")
  if (!length(code_text)) return(empty)
  joined <- paste(code_text, collapse = "\n")
  vars <- .code_char_vector_vars(code_text)
  date_pat <- "\\d{4}-\\d{2}-\\d{2}"
  # An argument list, with up to two levels of brackets inside it: c("a", "b")
  # and a piece of code in a string, "library(a)".
  args_pat <- "((?:[^()]++|\\((?:[^()]++|\\([^()]*+\\))*+\\))*+)"

  dates_of <- function(call_pat, date_arg, position) {
    pat <- paste0("(?<![\\w.])", call_pat, "\\s*\\(", args_pat, "\\)")
    calls <- regmatches(joined, gregexpr(pat, joined, perl = TRUE))[[1]]
    found <- vapply(calls, function(call) {
      args_txt <- sub("(?s)^[^(]*\\((.*)\\)$", "\\1", call, perl = TRUE)
      literal <- regmatches(args_txt, regexpr(paste0("[\"']", date_pat, "[\"']"), args_txt, perl = TRUE))
      if (length(literal) > 0) return(gsub("[\"']", "", literal))
      args <- trimws(vapply(.repro_split_args(args_txt), `[[`, character(1), "text"))
      name_pat <- paste0("^(?:", date_arg, ")\\s*=\\s*")
      named <- grepl(name_pat, args, perl = TRUE)
      arg <- if (any(named)) sub(name_pat, "", args[named][1], perl = TRUE)
        else if (length(args) >= position) args[position] else ""
      value <- vars[[arg]]
      if (length(value) == 1) value else NA_character_
    }, character(1), USE.NAMES = FALSE)
    found <- found[!is.na(found) & grepl(paste0("^", date_pat, "$"), found)]
    found[!is.na(as.Date(found, format = "%Y-%m-%d"))]
  }

  gh <- dates_of("groundhog\\.library", "date", 2L)
  cp <- dates_of("(?:checkpoint::)?(?:create_|use_)?checkpoint", "snapshot_date|snapshotDate", 1L)
  unique(data.frame(mechanism = c(rep("groundhog", length(gh)), rep("checkpoint", length(cp))),
                    date = c(gh, cp)))
}

#' Whether the code's environment is written down, per language
#'
#' R code needs one of `.code_version_pin_check()`'s R mechanisms (`pinned`),
#' Python code a list of Python packages (`python_pinned`). Code in neither
#' language is judged by the R mechanisms, as before Python was checked.
#'
#' @param version_pin the result of `.code_version_pin_check()`
#' @param langs the languages of the code files (`code_files$language`)
#'
#' @returns TRUE or FALSE
#' @keywords internal
.code_env_pinned <- function(version_pin, langs) {
  has_r <- "R" %in% langs
  has_py <- "Python" %in% langs
  if (!has_r && !has_py) return(isTRUE(version_pin$pinned))
  (!has_r || isTRUE(version_pin$pinned)) &&
    (!has_py || isTRUE(version_pin$python_pinned))
}

#' Calls that go on over the next lines
#'
#' A call matched by `call_regex` whose closing parenthesis is on a later line,
#' as in `read.csv(` with `"./data.csv")` on the next line: the line-by-line
#' search for file names saw the call without its file name, and the file name
#' without its call (#568). Quotes and brackets are counted; a call not closed
#' within `max_lines` lines is left out.
#'
#' @param code_text the lines of one file, comments removed
#' @param call_regex a regular expression ending in the call's opening `\\(`
#' @param max_lines the most lines one call may take
#'
#' @returns a list: `calls`, the text of each such call from its name to its
#'   closing parenthesis, and `lines`, the numbers of the lines after the first
#'   that the calls take
#' @keywords internal
.code_open_calls <- function(code_text, call_regex, max_lines = 20L) {
  out <- list(calls = character(0), lines = integer(0))
  n <- length(code_text)
  if (n < 2) return(out)
  hits <- which(grepl(call_regex, code_text, perl = TRUE))
  for (i in hits[hits < n]) {
    starts <- gregexpr(call_regex, code_text[i], perl = TRUE)[[1]]
    for (k in seq_along(starts)) {
      first <- starts[k] + attr(starts, "match.length")[k] - 1L   # the "("
      depth <- 0L; in_str <- NA_character_; closed <- FALSE; j <- i
      pieces <- character(0)
      while (j <= min(n, i + max_lines - 1L) && !closed) {
        line <- code_text[j]
        from <- if (j == i) first else 1L
        chars <- strsplit(substring(line, from), "", fixed = TRUE)[[1]]
        p <- 0L
        while (p < length(chars)) {
          p <- p + 1L; ch <- chars[p]
          if (!is.na(in_str)) {
            if (ch == "\\") p <- p + 1L
            else if (ch == in_str) in_str <- NA_character_
          } else if (ch %in% c("'", '"')) in_str <- ch
          else if (ch %in% c("(", "[", "{")) depth <- depth + 1L
          else if (ch %in% c(")", "]", "}")) {
            depth <- depth - 1L
            if (depth == 0L) { closed <- TRUE; break }
          }
        }
        pieces <- c(pieces, if (j == i) substring(line, starts[k]) else
          if (closed) substr(line, 1L, p) else line)
        if (!closed) j <- j + 1L
      }
      if (closed && j > i) {
        out$calls <- c(out$calls, paste(pieces, collapse = " "))
        out$lines <- c(out$lines, (i + 1L):j)
      }
    }
  }
  out$lines <- unique(out$lines)
  out
}

#' Calls that open a file for writing, blanked out
#'
#' Python's `open()` and MATLAB's `fopen()` read a file or write one, decided
#' only by their mode argument. [code_file_refs()] took the file name in every
#' such call as an input, so `open("out.txt", "w")` was reported as a missing
#' file when the script itself creates it. This replaces the text of each
#' call that writes with spaces, so its file name is not found; the lines and
#' their number stay as they were. A call over several lines is judged as a
#' whole.
#'
#' The mode is the second argument without a name, or (Python) `mode =`. The
#' default modes are those that create the file: Python's `w`, `a` and `x`,
#' MATLAB's `w` and `a`. `r+` changes a file that must already exist, so it is
#' left as an input; [.py_open_writes()] passes its own modes, which count `r+`.
#'
#' @param code_text the lines of one file, comments removed
#' @param lang the language; only `"Python"` and `"MATLAB"` are changed
#' @param mode_regex the modes that count as a write, matched against the mode
#'   argument with its quotes
#'
#' @returns `code_text`, with each writing call's text replaced by spaces
#' @keywords internal
.code_blank_write_opens <- function(code_text, lang, mode_regex = NULL) {
  call_regex <- switch(lang, Python = "\\bopen\\s*\\(", MATLAB = "\\bfopen\\s*\\(", NULL)
  if (is.null(call_regex) || length(code_text) == 0) return(code_text)
  mode_regex <- mode_regex %||% switch(lang,
    Python = "^(['\"])(?=[^'\"]*[wax])[rwaxbt+]+\\1$",
    MATLAB = "^(['\"])[wWaA][+tb]*\\1$")
  joined <- paste(code_text, collapse = "\n")
  starts <- gregexpr(call_regex, joined, perl = TRUE)[[1]]
  if (starts[1] == -1) return(code_text)
  chars <- strsplit(joined, "", fixed = TRUE)[[1]]
  first <- starts + attr(starts, "match.length")   # first character after "("
  blank <- logical(length(chars))
  for (k in seq_along(starts)) {
    # the call's closing parenthesis, skipping quoted text and nested brackets
    depth <- 1L; in_str <- NA_character_; end <- NA_integer_; i <- first[k]
    while (i <= length(chars)) {
      ch <- chars[i]
      if (!is.na(in_str)) {
        if (ch == "\\") i <- i + 1L
        else if (ch == in_str) in_str <- NA_character_
      } else if (ch %in% c("'", '"')) in_str <- ch
      else if (ch %in% c("(", "[", "{")) depth <- depth + 1L
      else if (ch %in% c(")", "]", "}")) {
        depth <- depth - 1L
        if (depth == 0L) { end <- i; break }
      }
      i <- i + 1L
    }
    if (is.na(end) || end == first[k]) next
    args <- vapply(.repro_split_args(paste(chars[first[k]:(end - 1L)], collapse = "")),
                   function(a) trimws(a$text), character(1))
    named <- grepl("^[A-Za-z_][A-Za-z0-9_]*\\s*=(?!=)", args, perl = TRUE)
    is_mode <- named & grepl("^mode\\s*=", args)
    mode <- if (any(is_mode)) sub("^mode\\s*=\\s*", "", args[is_mode][1])
            else args[!named][2]
    if (!is.na(mode) && grepl(mode_regex, mode, perl = TRUE))
      blank[starts[k]:end] <- TRUE
  }
  if (!any(blank)) return(code_text)
  chars[blank & chars != "\n"] <- " "
  # the "\n" added keeps a last empty line, which strsplit() would drop
  strsplit(paste0(paste(chars, collapse = ""), "\n"), "\n", fixed = TRUE)[[1]]
}

#' Mplus's SAVEDATA command, blanked out
#'
#' Mplus names its input with `FILE =` under `DATA:`, and the file it writes
#' with `FILE =` under `SAVEDATA:`. [code_file_refs()] took both as inputs, so
#' a file of factor scores the model writes was reported as missing. This
#' empties every line from `SAVEDATA:` up to the next command.
#'
#' @param code_text the lines of one Mplus input, comments removed
#'
#' @returns `code_text`, with the lines of the SAVEDATA command made empty
#' @keywords internal
.code_blank_mplus_savedata <- function(code_text) {
  if (length(code_text) == 0) return(code_text)
  header <- paste0("^\\s*(TITLE|DATA(\\s+[A-Za-z]+)*|VARIABLE|DEFINE|ANALYSIS|",
                   "MODEL(\\s+[A-Za-z]+)*|OUTPUT|SAVEDATA|PLOT|MONTECARLO)\\s*:")
  cmd <- toupper(trimws(sub(paste0(header, ".*"), "\\1", code_text, perl = TRUE, ignore.case = TRUE)))
  cmd[!grepl(header, code_text, perl = TRUE, ignore.case = TRUE)] <- NA
  # each line belongs to the last command named on or above it
  idx <- cummax(ifelse(is.na(cmd), 0L, seq_along(cmd)))
  in_savedata <- idx > 0 & cmd[pmax(idx, 1L)] %in% "SAVEDATA"
  code_text[in_savedata] <- ""
  code_text
}

# Whether code downloads or unpacks files without naming them in the call, so
# the files it makes cannot be listed: an osfr download
# (`osf_ls_files(pattern = "x.Rda") %>% osf_download()`), an archive unpacked
# with unzip(), untar(), archive_extract(), Python's extractall() or
# unpack_archive(), or a whole record fetched (Zenodo, Hugging Face, Kaggle,
# figshare, Dataverse, Google Drive, a GitHub release). The files such code
# reads were reported as missing from the deposit (#648, K3a: sjtp3_v2's
# VIA_merged_unfiltered.Rda); they may well be made by it.
.code_fetch_unnamed_re <- paste0(
  "\\b(?:osf_download|osf_retrieve_[a-z]+|unzip|untar|archive_extract|extractall|unpack_archive|",
  "download_zenodo|zenodo_get|snapshot_download|hf_hub_download|pb_download|drive_download|",
  "get_dataframe_by_name|get_file_by_name|fs_download|dataset_download_files|download_and_extract)\\s*\\(|",
  "\\bkaggle\\s+datasets\\s+download\\b|^\\s*unzipfile\\b")
.code_fetches_unnamed <- function(code_text, lang = NA_character_) {
  any(grepl(.code_fetch_unnamed_re, code_text %||% character(0), perl = TRUE, ignore.case = TRUE))
}

# The files each code file reads that are missing (code_check's
# `loaded_files_missing` and `loaded_files_missing_names`), once every code file
# of the paper has been read. A file is not missing when the repository holds it
# (compared by base name and without case: authors work on Windows and Macs,
# where "REM_tools.r" opens "REM_tools.R"), or a code file of the same paper,
# in any language, writes or downloads it (`files_written`, see
# code_file_refs(writes_only = TRUE)), or a name with a placeholder matches
# either (.code_name_match()). A piece of a name the code joins to another
# ("_model.csv", ".png") is not a file name, nor is a name with a placeholder. Before #648 only the repository
# counted, so files a script writes a few lines earlier, files a Stata script
# writes, and patterns such as "vzv_aou_ac_%s_model.csv" were reported as
# missing. `code_files` holds `loaded_refs` (the files read, joined by
# "\u001f"), which is dropped.
# When a code file of the same paper downloads or unpacks files without naming
# them (`fetches_unnamed`, see .code_fetches_unnamed()), the files not found
# are listed in `loaded_files_fetched_names` instead, as files that code may
# make, and are not counted as missing (#648, K3a).
.code_missing_files <- function(code_files, all_files) {
  if (!"loaded_refs" %in% names(code_files)) return(code_files)
  # NA for a file that was not read, or whose reading stopped on an error
  code_files$loaded_files_missing <- NA_integer_
  code_files$loaded_files_missing_names <- NA_character_
  code_files$loaded_files_fetched_names <- NA_character_
  fetches <- as.logical(code_files$fetches_unnamed %||% rep(FALSE, nrow(code_files)))
  fetches[is.na(fetches)] <- FALSE
  base <- function(x) basename(gsub("\\\\", "/", x))
  paper <- if ("paper_id" %in% names(code_files)) code_files$paper_id else rep("", nrow(code_files))
  written <- as.character(code_files$files_written %||% rep(NA_character_, nrow(code_files)))
  written[is.na(written)] <- ""
  written <- strsplit(written, ",[[:space:]]*")
  for (i in seq_len(nrow(code_files))) {
    refs <- code_files$loaded_refs[[i]]
    if (is.na(refs)) next
    refs <- strsplit(refs, "\u001f", fixed = TRUE)[[1]]
    # a file read from a web address is not one the repository should hold:
    # read.spss("http://journal.sjdm.org/.../study1.sav") was reported as the
    # missing file study1.sav (#695), as .repro_ref_checkable() also leaves out.
    # A Windows drive written as "C://" is a path, not a web address (#723).
    refs <- base(refs[!.is_web_address(refs)])
    # a piece, and a name with a placeholder ("Ax1_s{seed}.jsonl"), are no
    # file names, as reproducibility_check also leaves them out (.repro_ref_checkable())
    refs <- refs[nzchar(refs) & !grepl("^[._-]", refs) & !grepl(.code_placeholder_re, refs, perl = TRUE)]
    in_repo <- all_files$file_name[all_files$repo_url %in% code_files$repo_url[[i]]]
    same <- if (is.na(paper[[i]])) is.na(paper) else paper %in% paper[[i]]
    made <- unlist(written[same], use.names = FALSE)
    missing <- refs[!.code_name_match(refs, c(in_repo, made))]
    if (length(missing) && any(fetches[same])) {
      code_files$loaded_files_fetched_names[[i]] <- paste(missing, collapse = ", ")
      missing <- character(0)
    }
    code_files$loaded_files_missing[[i]] <- length(missing)
    code_files$loaded_files_missing_names[[i]] <- paste(missing, collapse = ", ")
  }
  code_files$loaded_refs <- NULL
  code_files$fetches_unnamed <- NULL
  code_files
}

# A part of a file name that the code fills in while it runs: a format
# specifier (%s, %d, %.2f), an f-string or glue field ({m}), a wildcard (*),
# a shell or Stata global ($x, ${x}) or a Stata local (`x').
.code_placeholder_re <- "%[-+ 0#]*[0-9]*(?:\\.[0-9]+)?[a-zA-Z]|\\{[^{}]*\\}|\\*|\\$\\{?[A-Za-z_][A-Za-z0-9_]*\\}?|`[^`']*'"

# Whether each file name in `names` is one of `candidates`, compared by base
# name and without case, where a placeholder in either name stands for any
# text: "vzv_aou_ac_%s_model.csv" is "vzv_aou_ac_{COMPARATOR}_model.csv" and
# "vzv_aou_ac_pneumo_model.csv". code_check listed such patterns as missing
# files, and reproducibility_check did not see that a script makes a file
# whose name it builds (#648).
.code_name_match <- function(names, candidates) {
  base <- function(x) tolower(basename(gsub("\\\\", "/", x)))
  names <- base(names)
  cand <- unique(base(candidates[!is.na(candidates) & nzchar(candidates)]))
  if (!length(names)) return(logical(0))
  if (!length(cand)) return(rep(FALSE, length(names)))
  ph <- .code_placeholder_re
  # a name as a regular expression, each placeholder any text
  to_re <- function(x) {
    lit <- regmatches(x, gregexpr(ph, x, perl = TRUE), invert = TRUE)[[1]]
    paste0("^", paste(.regex_escape(lit), collapse = ".+"), "$")
  }
  # a name with each placeholder as one letter, to be matched by a pattern
  skel <- function(x) gsub(ph, "x", x, perl = TRUE)
  # A pattern with little text of its own matches almost any file: a Stata
  # local alone (`weekly'), "{name}.csv", "{prefix}_{who}.json". Such a
  # written pattern took dozens of files that were missing in an OpenSAFELY
  # deposit, so a pattern counts only with 3 letters or digits besides its
  # placeholders and its extension ("{backbone}_embeddings.npy").
  # (tools::file_path_sans_ext() keeps ".csv" whole, so "{name}.csv" counted)
  specific <- function(x) nchar(gsub("[^A-Za-z0-9]", "", sub("(\\.[A-Za-z0-9]{1,8}){1,2}$", "",
                                                             gsub(ph, "", x, perl = TRUE)))) >= 3
  has_ph <- grepl(ph, cand, perl = TRUE)
  cand <- cand[!has_ph | specific(cand)]
  has_ph <- grepl(ph, cand, perl = TRUE)
  cand_re <- vapply(cand[has_ph], to_re, character(1))
  vapply(names, function(n) {
    if (is.na(n)) return(FALSE)
    if (n %in% cand) return(TRUE)
    if (grepl(ph, n, perl = TRUE) && specific(n) && any(grepl(to_re(n), skel(cand), perl = TRUE))) return(TRUE)
    length(cand_re) > 0 && any(vapply(cand_re, grepl, logical(1), x = skel(n), perl = TRUE))
  }, logical(1), USE.NAMES = FALSE)
}

# The calls with which code writes or downloads a file, per language, as one
# regular expression; NA for a language without one. Shared by
# code_file_refs() and repro_file_io(), so a file both see is a write in both.
# R: write.csv, write_csv, saveRDS, save(), save.image(), ggsave(), rio's
# export(), fwrite(), and a download (download.file(), curl_download()).
# Python: pandas' to_<format> (to_csv, to_excel, ...), numpy's save/savetxt/
# savez, pickle's and json's dump, matplotlib's savefig, polars' and pyarrow's
# write_<format>, and a download (urlretrieve(), wget.download(),
# download_file()); open(..., "w") is decided by its mode (.py_open_writes()).
# MATLAB: save, writetable/writematrix/writecell, csvwrite, dlmwrite,
# xlswrite, saveas, exportgraphics, imwrite, websave. Stata: save, export
# delimited/excel, outsheet, graph export, esttab/estout/outreg2, putexcel set.
# SAS: PROC EXPORT, ODS ... FILE=. SPSS: OUTFILE=. The Stata, MATLAB and SAS
# ones are new (#648): a file a .do or .m file writes was reported as missing.
.code_write_calls <- list(
  R = c("write[\\._][A-Za-z\\._0-9]*", "saveRDS", "save", "save\\.image", "ggsave", "export", "fwrite",
        "download\\.file", "curl_download"),
  Python = c("to_[A-Za-z_0-9]+", "savetxt", "savefig", "dump", "save", "savez(?:_compressed)?",
             "write_[a-z_]+", "urlretrieve", "wget\\.download", "download_file"),
  MATLAB = c("save", "writetable", "writematrix", "writecell", "csvwrite", "dlmwrite", "xlswrite",
             "saveas", "exportgraphics", "imwrite", "websave")
)
.code_write_regex <- function(lang) {
  if (lang %in% names(.code_write_calls))
    return(paste0("\\b(", paste(.code_write_calls[[lang]], collapse = "|"), ")\\s*\\("))
  switch(lang,
    Stata = "^\\s*(?:save|saveold|export\\s+(?:delimited|excel)|outsheet|graph\\s+export|esttab|estout|outreg2|putexcel\\s+set)\\b",
    SPSS = "\\boutfile\\s*=",
    SAS = "\\bproc\\s+export\\b|\\boutfile\\s*=|\\bods\\s+[a-z]+\\s+file\\s*=",
    NA_character_)
}

#' Get files referenced in code
#'
#' @param code_text the code text for a single file
#' @param lang the language (we only currently handle R, Python, SPSS, SAS,
#'   Stata, Mplus, MATLAB)
#' @param include_writes also return files the code *writes* (R, Python,
#'   MATLAB). Off by default: callers that ask "which referenced inputs are
#'   missing from the repository?" (e.g. `code_check`) must not see a written
#'   file as a missing input. `repro_file_io()` turns this on so a file
#'   produced by one script can be recognised as the input another script
#'   consumes.
#' @param writes_only return only the files the code writes or downloads, in R,
#'   Python, MATLAB, Stata, SAS and SPSS (see `.code_write_regex()`), so that
#'   `code_check` does not report a file a script of the deposit makes as
#'   missing (#648). A file an SPSS script opens before it saves it is left out
#' @param comments_removed set to TRUE when `code_text` is the result of
#'   [code_remove_comments()] for this language, so that the comments are not
#'   searched for a second time
#'
#' @returns a vector of files that are referenced in the code
#' @export
#'
#' @examples
#' code_text <- c(
#'   'source("functions.R")',
#'   'a <- "bread"',
#'   'b <- read.csv("file.csv")'
#' )
#' code_file_refs(code_text, "R")
#'
code_file_refs <- function(code_text,
                           lang = c("R", "Python", "SPSS", "SAS", "Stata", "Mplus", "MATLAB"),
                           include_writes = FALSE, writes_only = FALSE,
                           comments_removed = FALSE) {
  lang <- match.arg(lang)
  if (!isTRUE(comments_removed)) code_text <- code_remove_comments(code_text, lang)
  # Python's open() and MATLAB's fopen() are reading calls below, but with a
  # writing mode they create the file, and Mplus's SAVEDATA names a file the
  # model writes: outputs, left out unless writes are asked for
  if (!isTRUE(include_writes) && !isTRUE(writes_only)) {
    code_text <- .code_blank_write_opens(code_text, lang)
    if (identical(lang, "Mplus")) code_text <- .code_blank_mplus_savedata(code_text)
  }

  # Examine files loaded, but missing in repo
  lang_load_regex <- list(
    R = c(
      # Generic read.* / read_*, which covers read.csv, read.spss, read_excel,
      # read_ods, read_sav, read_parquet, ... — i.e. nearly every reader in the
      # R ecosystem, whatever the file format. (An earlier version enumerated
      # each reader by name; those lines were redundant once this pattern went
      # in, so they are gone rather than left commented out.)
      "read[\\._][A-Za-z\\._0-9]+",
      # rio's readers are the notable loaders that do NOT begin with "read":
      # import() dispatches on the file extension, so a script can load .csv,
      # .xlsx, .ods or .sav through it. Without this, files loaded via rio were
      # invisible to the missing-file check below and a repository that had
      # simply failed to upload its data still reported "all files present".
      # Matching is safe because a hit only yields a reference when the call
      # also contains a QUOTED string with a file extension: the Python-bridge
      # sense, reticulate::import("numpy"), captures nothing.
      "import(_list)?",
      "fread",
      "readRDS",
      "load",
      "readLines",
      "fromJSON",
      "readtext",
      # vroom's own reader is named after the package, not "read...", so it is
      # invisible to the generic read[\\._]... pattern above -- confirmed as a
      # real false negative against a corpus file calling
      # vroom::vroom(file.path(dir, "nodes.dmp")) on a missing file that this
      # check silently passed over (issue found in code_check validation).
      "vroom",
      "source"
    ) |>
      paste(collapse = "|") |>
      paste0("\\b(", x = _, ")\\s*\\("),
    # Python's readers, by library. pandas/polars supply the bulk as
    # `read_<format>` (read_csv, read_excel, read_stata, read_spss, read_sas,
    # read_parquet, read_pickle, read_json, ...), which the generic
    # "read_[A-Za-z_0-9]+" covers the same way R's "read[\\._][A-Za-z...]" does
    # -- NOT anchored to a `pd.` prefix, since `from pandas import read_csv`
    # then calls it bare. The rest are named individually because they do not
    # begin with "read": numpy (load/loadtxt/genfromtxt), pickle (load),
    # json (load), scipy.io (loadmat), pyreadstat (read_* covered above),
    # and Python's own open(). Like the R branch, a hit only YIELDS a
    # reference when the call also contains a quoted string with a file
    # extension, so `import numpy` can never be mistaken for a file
    # reference here (the mirror image of the reticulate::import("numpy")
    # false positive guarded against in the R branch above) -- but "import"
    # is deliberately NOT in this list at all, so the question never arises.
    Python = c(
      "read_[A-Za-z_0-9]+",
      "loadtxt",
      "genfromtxt",
      "loadmat",
      "load",
      "open",
      "read_table"
    ) |>
      paste(collapse = "|") |>
      paste0("\\b(", x = _, ")\\s*\\("),
    SAS = "\\b(proc\\s+import|infile|datafile\\s*=|libname)\\b",
    SPSS = c("\\/?FILE",
             "FILE\\s+HANDLE\\s+.+\\s+\\/NAME",
             "GET\\s+SAS\\s+DATA") |>
      paste(collapse = "|") |>
      paste0("\\b(", x = _, ")\\s*="),
    Stata = "\\b(use|import\\s+[a-z0-9]+|insheet|merge|append|joinby|cross)\\b",
    # Mplus's DATA: command names its input file with "FILE = ...;" (seen
    # verbatim in every real corpus file's INPUT INSTRUCTIONS, e.g.
    # `FILE = "model_admir_child_....dat";`).
    Mplus = "\\bFILE\\s*(=|IS\\b)",
    # MATLAB's common data-reading functions, plus low-level fopen() and the
    # script/function-calling `run` -- MATLAB has no source()-equivalent for
    # code (a .m on the path is just called by name, no explicit "load this
    # file" statement), so `run` here is the closest analogue: it DOES take an
    # explicit script path, unlike an ordinary function call.
    MATLAB = c("load", "csvread", "dlmread", "readtable", "readmatrix",
              "readcell", "xlsread", "importdata", "fopen", "run") |>
      paste(collapse = "|") |>
      paste0("\\b(", x = _, ")\\s*\\(")
  )
  grepl_load <- lang_load_regex[[lang]]
  # SAS, SPSS and Mplus ignore capitals: PROC IMPORT DATAFILE= and proc import
  # datafile=, GET FILE= and get file=, FILE = and file = are the same command.
  # The patterns above match only one way of writing them.
  no_case <- lang %in% c("SAS", "SPSS", "Mplus")
  if (no_case) grepl_load <- paste0("(?i)", grepl_load)

  # Write calls are *not* part of the default reference set: a written file is an
  # output, and the main consumer (code_check) reports referenced files that are
  # absent from the repository — an output would be a false "missing input"
  # there. Reproducibility ordering does need them, so they are opt-in; and
  # code_check asks for the written files alone (`writes_only`), to leave them
  # out of the files it reports as missing (#648).
  write_call_regex <- .code_write_regex(lang)
  if (isTRUE(writes_only)) {
    if (is.na(write_call_regex)) return(character(0))
    grepl_load <- write_call_regex
    if (no_case) grepl_load <- paste0("(?i)", grepl_load)
  } else if (isTRUE(include_writes) && !is.na(write_call_regex)) {
    grepl_load <- paste0(grepl_load, "|", write_call_regex)
  }

  load_lines <- grep(grepl_load, code_text, value = TRUE, perl = TRUE)
  # Python's open(..., "w") and MATLAB's fopen(..., "w") write the file
  if (isTRUE(writes_only) && lang %in% c("Python", "MATLAB")) {
    opens <- grep("\\b(open|fopen)\\s*\\(", code_text, value = TRUE, perl = TRUE)
    load_lines <- c(load_lines, opens[vapply(opens, function(l)
      !identical(.code_blank_write_opens(l, lang), l), logical(1))])
  }
  # A call whose file name is on a line after it, as in `read.csv(` and then
  # `"./data.csv")`, is searched as a whole too (#568)
  if (lang %in% c("R", "Python"))
    load_lines <- c(load_lines, .code_open_calls(code_text, grepl_load)$calls)

  # The quoted value of an argument that never names a file:
  # na.strings = "N.A" and sheet = "Sheet.1" were listed as files
  if (lang %in% c("R", "Python"))
    load_lines <- gsub(paste0("\\b(?:na|na\\.strings|na_values|sheet|sheet_name|range|sep|dec|delim|delimiter|quote|",
                              "encoding|fileEncoding|col_types|colClasses|comment|comment\\.char|cmd|text)",
                              "\\s*=\\s*(['\"])[^'\"]*\\1"), "", load_lines, perl = TRUE)
  # Quoted filenames
  quoted_filename_pattern <- "(['\"])(?!\\.\\1)[^'\"]+\\.[A-Za-z0-9]{1,8}(?:\\.[A-Za-z0-9]{1,8})*\\1"

  loaded_file <- regmatches(
    load_lines,
    gregexpr(quoted_filename_pattern, load_lines, perl = TRUE)
  ) |>
    unlist() |>
    gsub("^['\"]|['\"]$", "", x = _)

  # A sprintf()/format()-style format specifier ("%.2e", "%.3f", "%5.2f", "%d")
  # matches quoted_filename_pattern by coincidence: its own "%" + digits + "."
  # + conversion letter looks exactly like "<name>.<ext>" to a pattern that
  # only checks for A dot followed by 1-8 alphanumeric characters. Confirmed
  # as a real false positive against a real corpus paper's script (which
  # printed values with sprintf("%.2e", x)) — "%.2e" and "%.3f" were reported
  # as referenced files "not present in the repository", entirely spurious
  # since neither is a filename at all. Excluded here rather than tightening
  # quoted_filename_pattern itself, since a real filename can legitimately
  # contain "%" (URL-encoded characters, a literal percent in a name) and the
  # format-specifier SHAPE (leading "%", then only digits/./conversion
  # letters, nothing else) is what actually distinguishes the false positive.
  is_format_spec <- grepl("^%[-+ 0#]*[0-9]*(\\.[0-9]+)?[diouxXeEfgGaAscp]$",
                          loaded_file, perl = TRUE)
  loaded_file <- loaded_file[!is_format_spec]

  # Unquoted captures (language-specific)
  lang_unquoted_captures <- list(
    R = list(), # quoted captures suffice
    # Python has no bareword file paths -- every filename is a string literal
    # (or an f-string / Path() composition, which the quoted-filename pattern
    # picks up whenever a literal extension survives in the source). Same
    # situation as Mplus below: quoted captures suffice.
    Python = list(),
    SAS = list(
      list(regex = "infile\\s+([^\\s;]+)", group = 1),
      list(regex = "datafile\\s*=\\s*([^\\s;]+)", group = 1)
    ),
    SPSS = list(
      list(regex = "GET\\s+DATA.*?/FILE\\s*=\\s*([^\\s]+)", group = 1)
    ),
    Stata = list(
      # `use` may name variables first (use id age using big.dta); a name in
      # double quotes may hold spaces; Stata adds .dta to a name without an
      # extension (`dta`)
      list(regex = "^\\s*use\\s+(?:.*?\\busing\\s+)?(\"[^\"]+\"|[^,\\s]+)", group = 1, dta = TRUE),
      list(regex = "import\\s+[a-z0-9]+\\s+(?:.*?\\busing\\s+)?(\"[^\"]+\"|[^,\\s]+)", group = 1),
      list(regex = "insheet\\s+using\\s+(\"[^\"]+\"|[^,\\s]+)", group = 1),
      list(regex = "(?:merge|append|joinby|cross)\\b.*?using\\s+(\"[^\"]+\"|[^,\\s]+)", group = 1, dta = TRUE)
    ),
    # FILE IS ex3.1.dat; and FILE = ex3.1.dat; without quotes, as in the Mplus
    # user's guide; only a name with an extension, so that a TITLE saying
    # "this file is ..." gives nothing
    Mplus = list(
      list(regex = "FILE\\s*(?:=|IS)\\s*([^\\s;'\"]+\\.[A-Za-z0-9]{1,8})\\s*;", group = 1)
    )
  )
  # the files Stata and SAS write, named without quotes (#648)
  if (isTRUE(writes_only)) lang_unquoted_captures <- list(
    Stata = list(
      list(regex = "^\\s*(?:save|saveold)\\s+([^,\\s]+)", group = 1),
      list(regex = "\\busing\\s+([^,\\s]+)", group = 1),
      list(regex = "graph\\s+export\\s+([^,\\s]+)", group = 1)
    ),
    SAS = list(
      list(regex = "outfile\\s*=\\s*([^\\s;]+)", group = 1),
      list(regex = "\\bfile\\s*=\\s*([^\\s;]+)", group = 1)
    )
  )

  # Only run the unquoted-capture regexes against lines that do NOT already
  # have a quoted filename: they exist for barewords (`use myfile.dta`), but
  # applied to an already-quoted line (`insheet using "07. Study 6
  # (Clean).csv", clear`) the capture group `[^,\s]+` stops at the quoted
  # name's first space and grabs a truncated fragment (`"07.`) instead -- a
  # real Stata filename routinely contains spaces and is quoted for exactly
  # that reason, so this collided constantly. Confirmed against a real corpus
  # paper's .do file, where every quoted, space-containing filename produced
  # a second bogus "loaded but missing" reference alongside the correct one.
  unquoted_lines <- load_lines[!grepl(quoted_filename_pattern, load_lines, perl = TRUE)]

  extra <- character(0)
  caps <- lang_unquoted_captures[[lang]]
  for (cap in caps) {
    m <- regexec(if (no_case) paste0("(?i)", cap$regex) else cap$regex,
                 unquoted_lines, perl = TRUE)
    reg <- regmatches(unquoted_lines, m)
    if (length(reg) > 0) {
      vals <- vapply(reg, function(x) if (length(x) >= cap$group + 1) x[cap$group + 1] else NA_character_, character(1))
      vals <- sub("^([\"'])(.*)\\1$", "\\2", vals)
      if (isTRUE(cap$dta)) {
        # not a name that ends in a macro: `file' and $file hold the extension
        add_dta <- !is.na(vals) & !grepl("\\.[A-Za-z0-9]{1,8}$", vals) & !grepl("[`$'][^/]*$", vals)
        vals[add_dta] <- paste0(vals[add_dta], ".dta")
      }
      extra <- c(extra, vals)
    }
  }
  extra <- extra[!is.na(extra)]
  loaded_file <- c(loaded_file, extra) |> unique()

  # A file that an SPSS script opens before it saves over it has to be there
  # before the script runs, so the script does not make it.
  if (isTRUE(writes_only) && lang == "SPSS") {
    first_line <- function(command) vapply(basename(gsub("\\", "/", loaded_file, fixed = TRUE)), function(f)
      min(Inf, grep(paste0(command, "\\s*=.*[\"'/\\\\]\\Q", f, "\\E[\"']"), code_text,
                    perl = TRUE, ignore.case = TRUE)), numeric(1))
    loaded_file <- loaded_file[first_line("^\\s*GET\\s+FILE") >= first_line("\\bOUT[A-Z]*")]
  }

  return(loaded_file)
}
