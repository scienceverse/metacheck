# Helpers for the reproducibility_check module. This module answers "can the
# paper's code be run on its data?" in two phases.
#
# STATIC helpers (never run downloaded code): collect the dependencies a run
# would need, rewrite the file paths that do not work in the repository as the
# authors organised it, work out the order the scripts must run in, and diagnose
# why a referenced input is unavailable. Built on the static analysis already in
# code_check.R (code_library_names, code_file_refs, code_parse_r) and the files
# data_check lists.
#
# EXECUTION helpers (run only when the module is called with execute = TRUE):
# repro_materialize_layout / repro_write_scripts build a throwaway copy of the
# repository, repro_install_deps installs the declared packages into a
# throwaway library, and repro_run_scripts runs each script in an isolated
# subprocess (callr) with a per-script timeout, capturing its outcome and output.
# Running downloaded code is a deliberate, opt-in action; see those functions.

#' Collect the package dependencies a set of code files declare
#'
#' Walks each code file with [code_library_names()] and returns the distinct
#' packages the paper's code loads, tagged with how each was referenced and
#' whether it is installable from CRAN, from a named GitHub/URL source, or is a
#' base/recommended package already shipped with R (so a run need not install
#' it). This is the input list a run would install; it is deliberately
#' name-only, because static analysis cannot know which *version* was used —
#' running against the latest packages and observing a break is itself a
#' finding (it argues the authors should have pinned versions).
#'
#' GitHub/URL sources are read from the code text, not the package name: a call
#' `remotes::install_github("user/repo")` names the source `user/repo`, which is
#' matched back to the package by the repo's basename. When a script pins a ref
#' (`user/repo@v1.2`), the ref is kept.
#'
#' @param code_text the code text for a single file (character vector), OR a list
#'   of such vectors (one per file) to pool across files
#' @param lang the language (only R declares installable packages here)
#'
#' @returns a data frame with columns `package`, `source` (`cran`, `bioc`,
#'   `github`, `url`, or `base`), `ref` (the source path/ref for github/url,
#'   else NA), and `base` (logical, TRUE for a base/recommended package). One
#'   row per distinct package. Empty frame (same columns) when none are found.
#' @export
#'
#' @examples
#' code_text <- c(
#'   "library(dplyr)",
#'   "remotes::install_github('tidyverse/ggplot2@v3.4.0')",
#'   "x <- stats::sd(1:10)"
#' )
#' repro_dependencies(code_text)
repro_dependencies <- function(code_text, lang = "R") {
  empty <- data.frame(package = character(0), source = character(0),
                      ref = character(0), base = logical(0))
  if (is.null(code_text)) return(empty)

  # Pool a list of per-file texts into one search, keeping the union of names.
  if (is.list(code_text)) {
    parts <- lapply(code_text, repro_dependencies, lang = lang)
    parts <- Filter(function(d) is.data.frame(d) && nrow(d) > 0, parts)
    if (length(parts) == 0) return(empty)
    out <- dplyr::bind_rows(parts)
    # A package named both bare (library) and via a github source: keep the
    # github row (it carries the real install source), drop the duplicate.
    out <- out[order(out$package, match(out$source, c("github", "url", "cran", "base"))), ]
    out[!duplicated(out$package), , drop = FALSE]
  } else {
    if (!identical(lang, "R")) return(empty)

    # Package names loaded/installed, from the shared static extractor.
    names_df <- code_library_names(code_text, "R")
    pkgs <- unique(names_df$package)
    if (length(pkgs) == 0) return(empty)

    # GitHub / URL install sources named in the text, matched to a package by
    # the repo basename. install_github("user/repo@ref") -> package "repo".
    # From the code without its comments, as the package names are: an
    # address in a line made a comment ("# install.packages(\"http://...
    # embryogrowth.tar.gz\")", which no longer answers) was used instead of
    # CRAN, and the install failed (10.1111/1365-2435.13410; #598).
    joined <- paste(code_remove_comments(code_text, "R"), collapse = "\n")
    gh_pat  <- "install_github\\s*\\(\\s*['\"]([^'\"]+)['\"]"
    url_pat <- "install\\.packages\\s*\\(\\s*['\"](https?://[^'\"]+)['\"]"
    gh  <- regmatches(joined, gregexpr(gh_pat,  joined, perl = TRUE))[[1]]
    url <- regmatches(joined, gregexpr(url_pat, joined, perl = TRUE))[[1]]
    gh_refs  <- sub(gh_pat,  "\\1", gh,  perl = TRUE)
    url_refs <- sub(url_pat, "\\1", url, perl = TRUE)
    # groundhog.library("github::user/repo", date), and the same without github::
    gh_hog_pat <- paste0("['\"]github::([\\w.-]+/[^'\"]+)['\"]|",
                         "groundhog\\.library\\s*\\(\\s*(?:pkg\\s*=\\s*)?['\"]([\\w.-]+/[^'\"]+)['\"]")
    gh_hog <- regmatches(joined, gregexpr(gh_hog_pat, joined, perl = TRUE))[[1]]
    gh_refs <- c(gh_refs, sub(gh_hog_pat, "\\1\\2", gh_hog, perl = TRUE))
    # the repository (after the owner, before a subfolder, @ref or #pull) is the
    # installed package name; a branch may hold a "/" itself
    gh_pkg  <- vapply(strsplit(sub("[@#].*$", "", gh_refs), "/", fixed = TRUE),
                      function(p) p[min(2L, length(p))], character(1))
    # pkg_1.0.tar.gz -> pkg; a package name may hold a "."
    url_pkg <- sub("(_[0-9][^/]*)?\\.(tar\\.gz|tgz|tar\\.bz2|zip)$", "", basename(url_refs))

    base_pkgs <- .repro_base_packages()
    bioc_pkgs <- .repro_bioc_packages()

    src <- rep("cran", length(pkgs))
    ref <- rep(NA_character_, length(pkgs))
    src[pkgs %in% base_pkgs] <- "base"
    # A Bioconductor package is never on CRAN, so install.packages() always
    # fails for it with "there is no package called 'X'" even though the
    # package genuinely exists and installs fine via BiocManager -- see
    # .repro_bioc_packages(). Applied AFTER base (a base package is never also
    # a Bioconductor one) but BEFORE the github/url overrides below, so a
    # script that explicitly names a GitHub/URL source for a Bioconductor
    # package (a development version, say) still keeps that more specific
    # source rather than being relabelled "bioc".
    src[pkgs %in% bioc_pkgs & !pkgs %in% base_pkgs] <- "bioc"
    for (k in seq_along(gh_pkg)) {
      hit <- pkgs == gh_pkg[k]
      if (any(hit)) { src[hit] <- "github"; ref[hit] <- gh_refs[k] }
    }
    for (k in seq_along(url_pkg)) {
      hit <- pkgs == url_pkg[k]
      if (any(hit)) { src[hit] <- "url"; ref[hit] <- url_refs[k] }
    }

    data.frame(package = pkgs, source = src, ref = ref,
               base = pkgs %in% base_pkgs)
  }
}

# The base + recommended packages shipped with R. A run never needs to install
# these, so they are tagged `base` and excluded from the install set. Resolved
# from the running R installation so it stays correct across R versions.
.repro_base_packages <- function() {
  ip <- tryCatch(utils::installed.packages(priority = c("base", "recommended")),
                 error = function(e) NULL)
  if (is.null(ip)) c("base", "methods", "utils", "stats", "graphics",
                     "grDevices", "datasets", "tools")
  else rownames(ip)
}

# A bundled, static list of common Bioconductor package names -- NOT a live
# query (BiocManager::available()/the Bioconductor JSON manifest would need
# network access at classification time, for a question that is answered just
# as well by a name lookup), and NOT a hard dependency: BiocManager is only
# ever used conditionally, at INSTALL time (see repro_install_deps()'s "bioc"
# branch), never here. This list exists purely so repro_dependencies() can
# tell a CRAN-absent, Bioconductor-only package (edgeR, phyloseq, DESeq2, ...)
# apart from a package that is simply unavailable anywhere -- confirmed as the
# single largest identifiable cause of install failures in a real corpus run
# (40 of 140 dependency_unavailable failures were Bioconductor packages
# classified "cran" and so never attempted via BiocManager::install()).
# Deliberately a fixed list rather than exhaustive: Bioconductor has ~2000+
# packages, but only the common ones actually showing up in analysis code
# (as opposed to Bioconductor's own internal infrastructure packages) need
# to be recognised here; an unlisted Bioconductor package still falls
# through to "cran" (misclassified, but no worse than before this fix) rather
# than the list being maintained as if it must be complete.
.repro_bioc_packages <- function() {
  c(
    "edgeR", "DESeq2", "limma", "phyloseq", "dada2", "LEA", "affy", "affyio",
    "AnnotationDbi", "AnnotationHub", "Biobase", "BiocGenerics",
    "BiocParallel", "BiocVersion", "biomaRt", "Biostrings", "BSgenome",
    "ComplexHeatmap", "ConsensusClusterPlus", "cummeRbund", "DelayedArray",
    "DESeq", "DiffBind", "DOSE", "edgeR", "EnhancedVolcano", "ensembldb",
    "enrichplot", "fgsea", "flowCore", "GenomeInfoDb", "GenomicAlignments",
    "GenomicFeatures", "GenomicRanges", "genefilter", "GEOquery", "ggtree",
    "goseq", "GSEABase", "GSVA", "Gviz", "HTSeq", "IRanges", "KEGGREST",
    "limma", "M3C", "MAGeCKFlute", "makecdfenv", "MassSpecWavelet",
    "MEDIPS", "methylKit", "minfi", "MotifDb", "mzR", "org.Hs.eg.db",
    "org.Mm.eg.db", "pathview", "PICS", "preprocessCore", "qvalue",
    "Rgraphviz", "Rhtslib", "rhdf5", "rtracklayer", "Rsamtools",
    "Rsubread", "S4Vectors", "scater", "scran", "SingleCellExperiment",
    "SummarizedExperiment", "sva", "topGO", "TxDb.Hsapiens.UCSC.hg19.knownGene",
    "TxDb.Hsapiens.UCSC.hg38.knownGene", "variancePartition", "vsn",
    "WGCNA", "XVector", "zlibbioc", "clusterProfiler", "ChIPseeker",
    "ChIPQC", "csaw", "DECIPHER", "deseq2", "monocle", "muscat", "Rbowtie",
    "Rhisat2", "Rsubread", "seqinr", "shinyMethyl", "slingshot",
    "tximport", "tximeta", "biovizBase", "regioneR", "karyoploteR",
    "VariantAnnotation", "STRINGdb", "graph", "RBGL", "limmaGUI",
    "beadarray", "lumi", "oligo", "crlmm", "snpStats", "IlluminaHumanMethylation450kanno.ilmn12.hg19",
    "IlluminaHumanMethylationEPICanno.ilm10b4.hg19", "FlowSOM", "CATALYST",
    "diffloop", "GenomicInteractions", "InteractionSet", "bsseq",
    "methylumi", "wateRmelon", "phyloseq", "microbiome", "ANCOMBC",
    "mixOmics", "MOFA2", "BiocSingular", "batchelor", "scDblFinder",
    "scuttle", "zellkonverter", "DropletUtils", "destiny", "MAST",
    "ShortRead", "SNPRelate", "decontam", "arrayQualityMetrics", "baySeq", "EBImage",
    "EBSeq", "gdsfmt", "OmicCircos", "pcaMethods", "rain", "SeqArray"
  ) |> unique()
}

#' Find file paths built at runtime with sprintf()/paste()/paste0()/file.path()
#'
#' A path is sometimes not written as a literal string but assembled from
#' variables — `read_csv(sprintf("%s/%s/x.csv", wd, wd_data))`. This is fragile
#' authoring (it silently breaks whenever the code runs from a different
#' working directory than the author's own), and it also defeats
#' [code_file_refs()]'s literal-string extraction: the "reference" it returns
#' is really the RAW FORMAT STRING (`"%s/%s/x.csv"`, placeholders and all), so a
#' naive substring replacement of that text later corrupts the call — the
#' surrounding `sprintf(...)` keeps its now-meaningless trailing arguments,
#' `, wd, wd_data)`, uselessly attached after the plan's target path was
#' spliced in as if it were the whole first argument.
#'
#' This finds every such call in a script, and reports enough to fix it
#' properly: the call's own full text (so the whole expression, not just the
#' quoted substring, can be replaced), the raw format string, and — when every
#' placeholder's corresponding argument is a simple variable resolvable to a
#' literal string via [.repro_simple_string_vars()] — the format string with
#' those values substituted in, which is what basename-matching should key on
#' instead of the placeholder-laden original.
#'
#' Only `%s`/`%d` placeholders (the common case in practice; a `sprintf` with a
#' width/precision modifier like `%05d` is deliberately out of scope, since a
#' zero-padded numeric ID is unlikely to appear in a bare data-file reference)
#' are substituted; anything else in the format leaves that call unresolved
#' (returned with `resolved = NA`), never guessed. The arguments after the
#' format string are split on a plain comma, so an argument that is ITSELF a
#' call containing a comma (`sprintf("%s.csv", paste0(a, b))`) is not split
#' correctly either — this only means that argument then fails to resolve to
#' any known variable (falling back to `resolved = NA`, the same safe
#' unresolved outcome as any other unrecognised argument), never a wrong guess.
#'
#' @param code_text the code text for a single file (character vector)
#'
#' @returns a data frame with `call_text` (the full matched call, e.g.
#'   `sprintf("%s/%s/x.csv", wd, wd_data)`), `fmt` (the raw format string),
#'   `resolved` (the format string with resolvable placeholders substituted, or
#'   NA if any placeholder could not be resolved), and `line` (1-based line
#'   number the call starts on). Empty frame when the script has no such calls.
#' @keywords internal
.repro_format_call_refs <- function(code_text) {
  empty <- data.frame(call_text = character(0), fmt = character(0),
                      resolved = character(0), line = integer(0))
  if (is.null(code_text) || length(code_text) == 0) return(empty)
  nc <- code_remove_comments(code_text, "R")
  joined <- paste(nc, collapse = "\n")

  # A call to one of the format/join functions, containing a quoted string with
  # a file-like extension somewhere in its arguments. Matched with a manual
  # balanced-paren scan (not a single regex) because the argument list can
  # itself contain nested parens (e.g. another function call as an argument).
  fn_pat <- "\\b(sprintf|paste0|paste|file\\.path)\\s*\\("
  starts <- gregexpr(fn_pat, joined, perl = TRUE)[[1]]
  if (length(starts) == 1 && starts == -1) return(empty)
  lens <- attr(starts, "match.length")

  # Split into characters once for the scans below: substr(joined, i, i)
  # counts from the start of a string with non-ASCII characters on every
  # call, so a character walk was quadratic in the text's length (hours on a
  # 1-MB script; #481).
  chars <- strsplit(joined, "", fixed = TRUE)[[1]]
  line_of <- .repro_line_of(joined, starts)
  # the script's simple string variables, worked out once for all calls
  vars <- .repro_simple_string_vars(nc)
  rows <- lapply(seq_along(starts), function(k) {
    open_paren <- starts[k] + lens[k] - 1L   # index of the "(" itself
    # Balanced scan from the "(" to its matching ")", respecting quotes so a
    # ")" inside a quoted string is not mistaken for the call's own close.
    end <- .repro_call_end(chars, open_paren)
    if (is.na(end)) return(NULL)   # unbalanced — leave alone, do not guess
    call_text <- substr(joined, starts[k], end)
    args_text <- substr(joined, open_paren + 1L, end - 1L)

    # Only calls whose FIRST quoted string looks like a file reference (has an
    # extension) are candidates — this is what makes a plain paste0("a", "b")
    # elsewhere in the code invisible to this scan.
    m <- regexpr("(['\"])((?:[^'\"\\\\]|\\\\.)*)\\1", args_text, perl = TRUE)
    if (m == -1) return(NULL)
    fmt <- regmatches(args_text, m)
    quoted_len <- nchar(fmt)   # includes the surrounding quotes
    fmt <- substr(fmt, 2, nchar(fmt) - 1)
    if (!grepl("\\.[A-Za-z0-9]{1,8}$", fmt)) return(NULL)
    # A bare sprintf()-style format specifier ("%.2e", "%.3f", "%05.2f") also
    # satisfies the "ends in a dotted extension-shape" check above by pure
    # coincidence — its own "%" + digits + "." + conversion letter looks
    # exactly like "<name>.<ext>". Checked on the BASENAME (not the whole
    # `fmt`), since a real path with a placeholder ("data/%s_data.csv") must
    # still be treated as a candidate — only the LAST path segment being a
    # bare format spec (no directory content, no literal filename text at
    # all) means this quoted string was never a file reference to begin with.
    # Confirmed as a real false positive against a real corpus paper's script
    # (sprintf("%.2e", est) reported "%.2e" as a file "not present in the
    # repository") — the SAME bug .repro_format_call_refs()'s sibling scan in
    # code_check.R's code_file_refs() was already fixed for; this is the
    # other of two independent places a format specifier can be
    # misidentified as a filename, missed the first time because this
    # function has its own, separate quoted-string extraction.
    if (grepl("^%[-+ 0#]*[0-9]*(\\.[0-9]+)?[diouxXeEfgGaAscp]$",
             basename(gsub("\\\\", "/", fmt)), perl = TRUE)) return(NULL)

    # Only calls with EXTRA arguments AFTER the quoted format string are what
    # this scan is for: a bare sprintf("Exp1A_Data.txt") with nothing else is a
    # plain literal in a no-op wrapper — code_file_refs()'s plain-literal path
    # already handles it correctly, and there is no trailing-argument-orphaning
    # risk to fix. `args_text` still carries the quotes around fmt (unlike
    # `fmt` itself, stripped above), so the remainder starts where the quoted
    # string ends. It was counted from the start of `args_text`, so a string
    # that is not the first argument was misread: `paste(wd, "data.csv", sep =
    # "/")` was not a format call (only its literal was rewritten, giving
    # "wd/<target>"), and `paste0(path, ".R")` was one, for a file ".R" (U133)
    after_fmt <- substr(args_text, as.integer(m) + quoted_len, nchar(args_text))
    if (!grepl("^\\s*,", after_fmt, perl = TRUE)) return(NULL)

    line <- line_of[k]

    # Attempt substitution of %s/%d placeholders with the values of simple
    # top-level string-literal variables (wd <- "..."; wd_data <- "..."),
    # taken in argument order after the format string.
    extra_args <- trimws(strsplit(sub("^\\s*,\\s*", "", after_fmt, perl = TRUE),
                                  ",")[[1]])
    resolved <- NA_character_
    if (grepl("%[sd]", fmt) && length(extra_args) > 0) {
      vals <- vars[extra_args]
      if (!any(is.na(vals)) && length(vals) == length(regmatches(
        fmt, gregexpr("%[sd]", fmt))[[1]])) {
        r <- fmt
        for (v in vals) r <- sub("%[sd]", v, r, perl = TRUE)
        resolved <- r
      }
    }
    data.frame(call_text = call_text, fmt = fmt, resolved = resolved, line = line)
  })
  rows <- Filter(Negate(is.null), rows)
  if (length(rows) == 0) return(empty)
  dplyr::bind_rows(rows)
}

# The position of the ")" that closes the "(" at `open` in `chars` (a text
# split into characters); NA when there is none. A bracket inside a quoted
# string does not count. Used by .repro_format_call_refs() and
# .repro_redirect_writes().
.repro_call_end <- function(chars, open) {
  n <- length(chars); depth <- 0L; i <- open; in_str <- NA_character_
  while (i <= n) {
    ch <- chars[i]
    if (!is.na(in_str)) {
      if (ch == "\\") i <- i + 1L   # skip an escaped char inside the string
      else if (ch == in_str) in_str <- NA_character_
    } else if (ch %in% c("'", '"')) in_str <- ch
    else if (ch == "(") depth <- depth + 1L
    else if (ch == ")") { depth <- depth - 1L; if (depth == 0L) return(i) }
    i <- i + 1L
  }
  NA_integer_
}

# The line each position of `starts` is on, in a text joined by "\n".
.repro_line_of <- function(joined, starts) {
  nl <- gregexpr("\n", joined, fixed = TRUE)[[1]]
  1L + findInterval(as.integer(starts), nl[nl > 0])
}

#' Simple top-level string-literal variable assignments in a script
#'
#' A minimal constant-folder: finds assignments of the exact shape
#' `name <- "literal"` (or `=`/`<<-`) at the START of a (comment-free) line —
#' the same "top level" approximation [repro_defined_vars()] uses — and returns
#' the literal each name was last assigned. Only a bare quoted string is
#' resolved (no concatenation, no function calls); anything else leaves that
#' name absent from the result, so a caller asking for an unresolvable name
#' gets `NA`, never a guess.
#'
#' @param code_text the code text for a single file, comments already stripped
#' @param calls also resolve a call holding one quoted text and nothing else,
#'   `paste0("...")`, `paste("...")`, `file.path("...")`, `path.expand("...")`
#'   or `normalizePath("...")`, which give that text: a folder on the authors'
#'   computer was held as `main_address = paste0("~/Library/...")` in
#'   10.1111/1365-2435.14620 (#578, item 4). `FALSE` by default.
#' @param all give every value a name is assigned, in the order of the script,
#'   not only the last. `FALSE` by default.
#'
#' @returns a named character vector (name = literal value), possibly empty
#' @keywords internal
.repro_simple_string_vars <- function(code_text, calls = FALSE, all = FALSE) {
  pat <- "^([.a-zA-Z][.a-zA-Z0-9_]*)\\s*(?:<<-|<-|=)\\s*(['\"])((?:[^'\"\\\\]|\\\\.)*)\\2\\s*$"
  if (isTRUE(calls))
    code_text <- sub(paste0("^([.a-zA-Z][.a-zA-Z0-9_]*\\s*(?:<<-|<-|=)\\s*)",
                            "(?:base::)?(?:paste0|paste|file\\.path|path\\.expand|normalizePath)",
                            "\\s*\\(\\s*((['\"])(?:[^'\"\\\\]|\\\\.)*\\3)\\s*\\)\\s*$"),
                     "\\1\\2", code_text, perl = TRUE)
  m <- regmatches(code_text, regexec(pat, code_text, perl = TRUE))
  hits <- Filter(function(x) length(x) == 4, m)
  if (length(hits) == 0) return(character(0))
  nm  <- vapply(hits, `[[`, character(1), 2)
  val <- vapply(hits, `[[`, character(1), 4)
  out <- stats::setNames(val, nm)
  if (isTRUE(all)) out else out[!duplicated(nm, fromLast = TRUE)]
}

#' Find a script's WRITE calls and redirect their targets into the sandbox
#'
#' A script writes intermediate/output files by relative path
#' (`write.csv("../Data/Cleaned/x.csv", ...)`, `saveRDS(m, "out/model.rds")`).
#' [repro_rewrite_paths()] only ever rewrites READ calls (`code_file_refs()`'s
#' `include_writes` defaults to `FALSE` there) — a write's own path is left
#' exactly as the author wrote it, so when the materialised sandbox's directory
#' layout does not match the original repo's (it is Psych-DS's layout, not the
#' author's), the write's target directory frequently does not exist at all,
#' and the write fails with "cannot open the connection" — a sandboxing
#' artefact, not a real reproducibility finding, confirmed against a real
#' corpus paper whose script wrote to `"../Data/Cleaned/..."` (a path that only
#' resolves relative to the AUTHOR's own original working directory).
#'
#' Every detected write call is redirected to `file.path(output_dir,
#' basename(...))` — a single flat folder inside the sandbox that
#' [repro_materialize_layout()] always creates, so the write always succeeds
#' regardless of the original relative structure. Two call shapes are handled:
#'
#' * a LITERAL quoted target (`write.csv("cleaned.csv", ...)`) — redirected
#'   directly, keeping the literal's own basename;
#' * a BARE VARIABLE target (`write.csv(cleaned_file_name, ...)`, the variable
#'   assigned on an earlier line, e.g. `cleaned_file_name <- paste0("../Data/
#'   Cleaned/task_level_", Sys.Date(), ".csv")`) — the ENTIRE write call is
#'   replaced with a fixed literal path, using the VARIABLE's own name (not its
#'   unknowable runtime value, which may depend on `Sys.Date()` or other
#'   non-literal pieces this scan cannot evaluate) plus the extension its
#'   assignment's own last quoted segment declares. This does not need to
#'   resolve the variable's exact string value — only that its assignment
#'   LOOKS like a file path (ends `.<ext>` in its last quoted piece) — so it
#'   still succeeds even when a placeholder (`Sys.Date()`) makes the true
#'   runtime value unknowable ahead of time.
#'
#' A write whose target cannot be traced to a literal or a simple top-level
#' assignment (built from a loop variable, a function argument, a data value)
#' is left UNREWRITTEN, the same "do not guess" policy
#' [repro_rewrite_paths()] already follows for reads.
#'
#' @param code_text the code text for a single file (character vector)
#'
#' @returns a data frame with one row per detected write call: `call_text` (the
#'   full original call), `replacement` (the full replacement call text, or
#'   `NA` when unresolved), `redirected_name` (the basename the write now
#'   targets, for the read-side basename search to also check), `target` (the
#'   path as the call writes it, when it is a quoted literal; `NA` for a
#'   variable or a built path), and `line` (1-based line the call starts on).
#'   Empty frame when the script has no resolvable write calls.
#' @keywords internal
#' @param lang `"R"` (default) or `"Python"` — selects the write-function
#'   names matched, and (for the path-like-variable scan) the assignment
#'   operator recognised: R's `<-`/`<<-`/`=` vs. Python's `=` only. Python's
#'   `open(path, "w")` is deliberately NOT included in `write_fns` here even
#'   though it is a write call (see [.py_open_writes()], which [repro_file_io()]
#'   uses): `open()` returns a file HANDLE, not the path itself — the
#'   call that actually names the path to redirect — so this function instead
#'   matches the handle variable's own `.write(...)`/`.writelines(...)` calls
#'   is out of scope for a text-level, no-interpreter rewrite (which handle
#'   a later `.write()` belongs to is not recoverable without actually
#'   running the code); `open()` is left unredirected here and any
#'   relative-path failure surfaces as a plain execute-time error instead,
#'   same as any other unresolved reference this function already leaves
#'   alone (see `hit` below).
.repro_redirect_writes <- function(code_text, lang = "R") {
  empty <- data.frame(call_text = character(0), replacement = character(0),
                      redirected_name = character(0), target = character(0), line = integer(0))
  if (is.null(code_text) || length(code_text) == 0) return(empty)
  nc <- code_remove_comments(code_text, lang)
  joined <- paste(nc, collapse = "\n")

  write_fns_for <- list(
    R = c("write[\\._][A-Za-z\\._0-9]*", "saveRDS", "save\\.image",
         "save", "ggsave", "export", "fwrite"),
    # to_<format> (to_csv/to_pickle/to_parquet/...), numpy's save/savetxt,
    # matplotlib's savefig, and pickle's/json's dump — the writes of
    # .code_write_calls (code_check.R) without the downloads, whose first
    # quoted text is the address to download from, not a path to redirect.
    # open() is excluded — see this function's own `lang` docs above.
    Python = c("to_[A-Za-z_0-9]+", "savetxt", "savefig", "dump", "save")
  )
  write_fns <- write_fns_for[[lang]] %||% write_fns_for[["R"]]
  fn_pat <- paste0("\\b(", paste(write_fns, collapse = "|"), ")\\s*\\(")
  starts <- gregexpr(fn_pat, joined, perl = TRUE)[[1]]
  if (length(starts) == 1 && starts == -1) return(empty)
  lens <- attr(starts, "match.length")

  # Does an arbitrary expression's TEXT look like it builds a file path — its
  # LAST quoted segment ends in a dotted extension? Covers both a bare literal
  # ("a.csv") and a paste0()/sprintf()-built path ("dir/", Sys.Date(), ".csv"),
  # since only the FINAL quoted piece needs checking for a plain "prefix +
  # <computed> + extension" shape either way — shared by the assignment-RHS
  # scan below AND by a write call's own INLINE argument (`write.csv(df,
  # paste0("dir/", Sys.Date(), ".csv"))`, no intermediate variable at all),
  # since both are exactly the same "does this expression's text end with a
  # file-shaped quoted piece" question, just applied to different text spans.
  .repro_path_like_ext <- function(expr_text) {
    qs <- regmatches(expr_text, gregexpr("(['\"])((?:[^'\"\\\\]|\\\\.)*)\\1",
                                         expr_text, perl = TRUE))[[1]]
    if (!length(qs)) return(NA_character_)
    last_q <- substr(qs[[length(qs)]], 2, nchar(qs[[length(qs)]]) - 1)
    if (grepl("\\.[A-Za-z0-9]{1,8}$", last_q))
      sub(".*(\\.[A-Za-z0-9]{1,8})$", "\\1", last_q) else NA_character_
  }

  # Top-level assignments whose RHS looks path-like (see above) — covers
  # `x <- "a.csv"` and `x <- paste0("dir/", Sys.Date(), ".csv")` alike (R);
  # Python has only `=` (no `<-`/`<<-`), same restriction as
  # repro_defined_vars()/`.code_char_vector_vars()` elsewhere in this file.
  assign_pat <- if (identical(lang, "Python"))
    "^([.a-zA-Z_][.a-zA-Z0-9_]*)\\s*=(?!=)\\s*(.+)$" else
    "^([.a-zA-Z][.a-zA-Z0-9_]*)\\s*(?:<<-|<-|=)\\s*(.+)$"
  am <- regmatches(nc, regexec(assign_pat, nc, perl = TRUE))
  assigns <- Filter(function(x) length(x) == 3, am)
  path_like_vars <- character(0)
  var_ext <- character(0)
  # the calls that build a path; shared with the inline-argument branch below
  path_build_pat <- if (identical(lang, "Python"))
    "^(os\\.path\\.join|pathlib\\.Path|Path)\\s*\\(" else
    "^(paste0|paste|sprintf|file\\.path)\\s*\\("
  lit_pat <- "^(['\"])((?:[^'\"\\\\]|\\\\.)*)\\1$"
  for (a in assigns) {
    rhs <- trimws(a[[3]])
    # a variable holds a path only when it is given a quoted string or a built
    # path: `d <- read.csv("../data/raw.csv")` holds data, and `write.csv(d,
    # "../data/clean.csv")` took `d` for the target, so the data frame was
    # replaced by the output path and the file written held that text (#759)
    if (!grepl(lit_pat, rhs, perl = TRUE) && !grepl(path_build_pat, rhs, perl = TRUE)) next
    ext <- .repro_path_like_ext(rhs)
    if (!is.na(ext)) { path_like_vars[[a[[2]]]] <- TRUE; var_ext[[a[[2]]]] <- ext }
  }

  # Characters split once (see .repro_format_call_refs(); #481).
  chars <- strsplit(joined, "", fixed = TRUE)[[1]]
  line_of <- .repro_line_of(joined, starts)
  rows <- lapply(seq_along(starts), function(k) {
    open_paren <- starts[k] + lens[k] - 1L
    end <- .repro_call_end(chars, open_paren)
    if (is.na(end)) return(NULL)   # unbalanced — leave alone, do not guess
    call_text <- substr(joined, starts[k], end)
    # The function name alone (just capture group 1) — sub(fn_pat, "\\1", ...)
    # would be wrong here: it replaces only the MATCHED SPAN (fn name + "(")
    # with the capture group, leaving the rest of call_text (the arguments)
    # appended unchanged, not isolating the name at all.
    fn_name <- regmatches(call_text, regexec(fn_pat, call_text, perl = TRUE))[[1]][2]
    args_text <- substr(joined, open_paren + 1L, end - 1L)
    line <- line_of[k]

    # Scan EVERY top-level (comma-separated) argument for the write target —
    # NOT just the first: the path is the first positional argument for some
    # write functions (write.csv(path, x)-style — actually rare), but the
    # SECOND for write.csv(x, path)/write.csv(x, file = path), and a NAMED
    # argument entirely for saveRDS(x, file = path). Scanning every argument
    # position (positional value or the part after `name =`) for whichever one
    # actually looks like a file target (a literal ending in an extension, or
    # a bare variable already known to be path-like) finds the real target
    # regardless of which argument position that particular function uses,
    # without hardcoding a per-function argument index.
    args_list <- .repro_split_args(args_text)
    hit <- NULL
    for (arg in args_list) {
      # the argument's name, kept in the replacement: dropped, `save(a, b, file
      # = "ab.RData")` became `save(a, b, "<out>/ab.RData")`, and save() took
      # the path for another object to save (U134)
      name_m <- regexpr("^[.a-zA-Z][.a-zA-Z0-9_]*\\s*=\\s*(?!=)", trimws(arg$text), perl = TRUE)
      arg_name <- paste0(sub("^(\\s*).*$", "\\1", arg$text),
                         if (name_m > 0) regmatches(trimws(arg$text), name_m) else "")
      val <- sub("^[.a-zA-Z][.a-zA-Z0-9_]*\\s*=\\s*(?!=)", "", trimws(arg$text), perl = TRUE)
      val <- trimws(val)

      lit <- regexpr(lit_pat, val, perl = TRUE)
      if (lit != -1) {
        target <- substr(val, 2, nchar(val) - 1)
        if (grepl("\\.[A-Za-z0-9]{1,8}$", target)) {
          hit <- list(start = arg$start, end = arg$end, target = target,
                      redirected = basename(gsub("\\\\", "/", target)))
          break
        }
        next
      }
      if (grepl("^[.a-zA-Z][.a-zA-Z0-9_]*$", val) && !is.na(path_like_vars[val])) {
        hit <- list(start = arg$start, end = arg$end, target = NA_character_,
                    redirected = paste0(val, var_ext[[val]]))
        break
      }
      # An INLINE path-building call as the argument itself — no intermediate
      # variable at all (`write.csv(df, paste0("dir/", Sys.Date(), ".csv"))`,
      # the common `%>% write.csv(paste0(...), ...)` pipe shape; for Python,
      # `df.to_csv(os.path.join("dir", "x.csv"))`). Gated on the value
      # actually being a call to one of the known path-building functions
      # (not just "contains a quoted extension-shaped string somewhere"), so
      # an unrelated call whose LAST argument happens to be such a string
      # (rare, but not zero-risk) is not swept in by accident. Python
      # f-strings/.format() calls are NOT matched here — unlike
      # os.path.join(...), there is no reliable "this is a path-building
      # call" marker to gate on for either (an f-string is not a call at
      # all), so per this function's own `lang` docs, those are left
      # unresolved rather than guessed at.
      if (grepl(path_build_pat, val, perl = TRUE)) {
        ext <- .repro_path_like_ext(val)
        if (!is.na(ext)) {
          # No variable name to label the redirected file with (unlike the
          # bare-variable branch above) — the call's own function name plus
          # this write's position in the script is used instead, so two
          # different inline-built writes in the same file do not collide on
          # an identical redirected basename.
          hit <- list(start = arg$start, end = arg$end, target = NA_character_,
                      redirected = paste0("write_", k, ext))
          break
        }
      }
    }
    if (is.null(hit)) return(NULL)   # no argument resolves to a file target — leave alone

    replacement_arg <- paste0(arg_name, sprintf('"{{REPRO_OUTPUT}}%s"', hit$redirected))
    new_args <- paste0(substr(args_text, 1, hit$start - 1L), replacement_arg,
                       substr(args_text, hit$end + 1L, nchar(args_text)))
    data.frame(call_text = call_text,
              replacement = paste0(fn_name, "(", new_args, ")"),
              redirected_name = hit$redirected, target = hit$target, line = line)
  })
  rows <- Filter(Negate(is.null), rows)
  if (length(rows) == 0) return(empty)
  dplyr::bind_rows(rows)
}

# Split an already-extracted argument-list string into its top-level (paren/
# bracket/quote-depth-0) comma-delimited arguments. Shared by
# .repro_redirect_writes()'s call parsing, which needs to scan every argument
# for the write target (not just the first — write.csv(x, path), saveRDS(x,
# file = path), and a first-argument path all occur in real code). Returns a
# list of list(text, start, end) — start/end are 1-based character positions
# WITHIN args_text (inclusive), so a caller can splice a replacement into the
# original string without re-matching. Empty list if args_text is empty.
.repro_split_args <- function(args_text) {
  if (!nzchar(args_text)) return(list())
  # Characters split once, not substr(args_text, i, i) per step (#481).
  chars <- strsplit(args_text, "", fixed = TRUE)[[1]]
  depth <- 0L; in_str <- NA_character_; n <- length(chars)
  arg_start <- 1L
  args <- list()
  i <- 1L
  while (i <= n) {
    ch <- chars[i]
    if (!is.na(in_str)) {
      if (ch == "\\") { i <- i + 2L; next }   # skip an escaped char inside the string
      if (ch == in_str) in_str <- NA_character_
    } else if (ch %in% c("'", '"')) in_str <- ch
    else if (ch %in% c("(", "[", "{")) depth <- depth + 1L
    else if (ch %in% c(")", "]", "}")) depth <- depth - 1L
    else if (ch == "," && depth == 0L) {
      args[[length(args) + 1L]] <- list(text = substr(args_text, arg_start, i - 1L),
                                        start = arg_start, end = i - 1L)
      arg_start <- i + 1L
    }
    i <- i + 1L
  }
  args[[length(args) + 1L]] <- list(text = substr(args_text, arg_start, n),
                                    start = arg_start, end = n)
  args
}

# MD5 checksums of files, kept for the session by path, size and modification
# time, so a file compared for several scripts is read once (#568).
.repro_md5_cache <- new.env(parent = emptyenv())
.repro_md5 <- function(paths) {
  info <- file.info(paths, extra_cols = FALSE)
  key <- paste(paths, info$size, as.numeric(info$mtime), sep = "|")
  out <- rep(NA_character_, length(paths))
  known <- vapply(key, exists, logical(1), envir = .repro_md5_cache, inherits = FALSE)
  if (any(known)) out[known] <- unlist(mget(key[known], envir = .repro_md5_cache), use.names = FALSE)
  todo <- which(!known & !is.na(info$size))
  if (length(todo)) {
    h <- unname(tools::md5sum(paths[todo]))
    out[todo] <- h
    for (k in seq_along(todo)) assign(key[todo[k]], h[k], envir = .repro_md5_cache)
  }
  out
}

