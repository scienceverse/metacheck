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

#' Rewrite a code file's data-file paths to the Psych-DS layout
#'
#' A script reads and writes data by relative path (`read_csv("raw/x.csv")`,
#' `saveRDS(m, "../out/model.rds")`). When the release is re-laid-out to
#' Psych-DS (data under `data/`, per-study `study-<group>/data/`), those paths no
#' lives, using the file→target plan `psychds_check` produced.
#'
#' Matching is by **basename** (a script's `../data/x.csv` and the repo's
#' `raw/x.csv` are the same file seen from different working directories, so the
#' prefix is ignored — the same choice `code_file_refs()` makes). When several
#' plan files share a basename (a `demographics.csv` in more than one study), the
#' ambiguity is resolved by **study group**: the candidate whose target path is
#' in the same study as the script (derived from the paths via
#' `.data_group_from_path()`) is chosen. Only when that still leaves more than
#' one candidate is the reference left unrewritten and flagged.
#'
#' A plan row for a converted tabular file (`psychds_check`'s `convert`/
#' `original_target` columns — a `.dta`/`.sav`/`.xlsx`/... source, whose
#' `target_path` is the re-exported `_data.csv`, with the untouched original
#' kept alongside at `original_target`) is matched **by the reference's own
#' extension**: a reference ending in the original's extension (`read_dta(
#' "math.dta")`) is rewritten to `original_target`, since a format-specific
#' reader needs the real file, not the CSV re-export — using `target_path`
#' there would silently point the reader at bytes it cannot correctly parse.
#' A reference that already names the CSV form (`"math_data.csv"`, or a bare
#' `.csv` extension) still rewrites to `target_path` as before.
#'
#' A path assembled at runtime with `sprintf()`/`paste()`/`paste0()`/
#' `file.path()` (see [.repro_format_call_refs()]) is matched the same way,
#' using the format string's own literal basename (with any resolvable
#' placeholder substituted via [.repro_simple_string_vars()]) — but since the
#' true "reference" there is the WHOLE call, not the quoted substring inside
#' it, such rows carry `is_call = TRUE` and `ref` holds the full call text
#' (`sprintf("%s/%s/x.csv", wd, wd_data)`), so [repro_write_scripts()] replaces
#' the entire expression rather than corrupting it with a substring swap that
#' would orphan the call's trailing arguments. A call whose placeholders could
#' not all be resolved is reported unmatched (`matched = FALSE`) rather than
#' guessed, and is separately flagged in the report as fragile authoring
#' practice regardless of whether it resolved.
#'
#' A basename can also collide across plan rows for a reason that is NOT real
#' ambiguity at all: a paper linking several OSF components that mirror each
#' other (see [repro_materialize_layout()]'s own de-duplication for the
#' execution-time counterpart of this) commonly lists the identical physical
#' file more than once, and the study-grouping step can assign DIFFERENT
#' (and for all-but-one, WRONG) groups to different mirrors of the same file
#' — e.g. one mirror's folder structure carries a "Study 1" hint the others
#' lack, so only that one gets grouped correctly. When `structure_df` is
#' supplied, candidates are first collapsed by the CONTENT HASH of their
#' resolved source files: byte-identical candidates count as ONE, using
#' whichever one's own group agrees with the majority (ties broken by the
#' first occurrence) — confirmed against a real corpus paper where 4 mirrors
#' of the same `Anonymized_2024-08-23.csv` were grouped ex1/ex1/ex1/ex3, which
#' made the existing "do all candidates already agree on one target"
#' shortcut fail (3 way agree, 1 disagrees) and fell through to `ambiguous =
#' TRUE` even though there was only ever one real file. Without
#' `structure_df` (or when a candidate's source cannot be resolved/read),
#' this collapsing step is skipped and candidates are compared as before.
#'
#' @param code_text the code text for a single file (character vector)
#' @param file_name the script's own name/path (used to derive its study group)
#' @param plan the `psychds_check` table: one row per file with `file_name`,
#'   `target_path`, `current_path`, and (for converted tabular files)
#'   `original_target`
#' @param lang the language: `"R"` or `"Python"` are rewritten; any other
#'   value returns the empty frame. Python's format-string call forms
#'   (f-strings, `.format()`, `os.path.join()`) are NOT resolved to a call
#'   row the way R's `sprintf()`/`paste()`/`file.path()` are (see
#'   `call_refs`/[.repro_format_call_refs()] below) — only a literal quoted
#'   path is rewritten for Python, so a path built by string
#'   concatenation/formatting is left alone and reported `matched = FALSE`
#'   rather than guessed at.
#' @param structure_df optional `data_check` structure table (`file_name`,
#'   `file_location`) — when supplied, enables the content-hash mirror
#'   collapsing described above. `NULL` (default) skips it.
#' @param script_path optional path of the script in its repository. When
#'   several files share the name a reference gives, the one the reference
#'   names counted from the script's own folder or a folder above it
#'   (`current_path` in `plan`) is the file it means. `NULL` (default) skips
#'   this; the folders in the reference's own path still count.
#' @param plan_sources optional: the file on disk of each row of `plan`, as
#'   worked out from `plan` and `structure_df`. A caller that rewrites many
#'   scripts against one plan gives it, so that the files are looked up on
#'   disk once and not again for every script. `NULL` (default) looks them up.
#'
#' @returns a data frame with one row per referenced path, columns `ref` (the
#'   path as written, or the full call text when `is_call`), `basename`,
#'   `matched` (logical, a plan file was found), `target` (its Psych-DS path,
#'   or NA), `ambiguous` (logical, several plan files matched and the study
#'   could not disambiguate), `n_candidates`, and `is_call` (logical, TRUE when
#'   `ref` is a whole `sprintf()`/`paste()`-family call rather than a literal
#'   path — see above), and `name_in_code` and `name_in_deposit` (both names when
#'   they differ, else NA). A reference with no exact match also matches the one
#'   plan file with the same extension and the same name apart from case, spaces
#'   and punctuation. Empty frame when the script references no files.
#' @export
#'
#' @examples
#' plan <- data.frame(
#'   file_name = c("demographics.csv", "scores.csv"),
#'   target_path = c("study-ex1/data/study-demographics_data.csv",
#'                   "study-ex1/data/study-scores_data.csv"),
#'   current_path = c("ex1/demographics.csv", "ex1/scores.csv")
#' )
#' code_text <- c('d <- read.csv("data/demographics.csv")')
#' repro_rewrite_paths(code_text, "ex1/analysis.R", plan)
repro_rewrite_paths <- function(code_text, file_name, plan, lang = "R",
                                structure_df = NULL, script_path = NULL,
                                plan_sources = NULL) {
  empty <- data.frame(ref = character(0), basename = character(0),
                      matched = logical(0), target = character(0),
                      ambiguous = logical(0), n_candidates = integer(0),
                      is_call = logical(0))
  if (!lang %in% c("R", "Python") || is.null(code_text)) return(empty)
  if (is.null(plan) || nrow(plan) == 0 ||
      !all(c("file_name", "target_path") %in% names(plan))) return(empty)

  refs <- code_file_refs(code_text, lang)
  # A listed file's name held in a variable, as in f <- c("NetworkFunction.R")
  # and later source(f): the code_file_refs() scan only sees a name in the call.
  # Kept below only when it resolves to one file, so it adds no missing file and
  # no ambiguous reference.
  plan_base <- tolower(basename(gsub("\\\\", "/", plan$file_name)))
  assigned <- setdiff(.repro_assigned_names(code_text, lang), refs)
  assigned <- assigned[tolower(basename(gsub("\\\\", "/", assigned))) %in% plan_base]
  refs <- c(refs, assigned)
  # Format-string calls (sprintf()/paste()/paste0()/file.path()) are a SEPARATE
  # source of references: code_file_refs() already returns their raw format
  # string as a "reference" too (it matches the quoted-filename pattern), so
  # basename-matching still finds the right plan row from the placeholder-laden
  # text alone — but rewriting must replace the WHOLE call, not that substring,
  # or the call's trailing arguments are orphaned (see .repro_format_call_refs()
  # roxygen for the concrete case this fixes). Build the call rows here and
  # drop their raw format string from `refs`, so each such reference is
  # represented exactly once, as a call row. R only (see this function's own
  # `lang` docs) — a Python reference built by an f-string/.format()/
  # os.path.join() call is left as a literal-only match attempt instead.
  call_refs <- if (identical(lang, "R")) .repro_format_call_refs(code_text) else
    data.frame(call_text = character(0), fmt = character(0),
               resolved = character(0), line = integer(0))
  # A format string that also stands in quotes outside such calls stays a
  # reference of its own: paste(dir, "x.csv", sep = "/") took "x.csv" out, and a
  # read.csv("x.csv") elsewhere in the script was not pointed to its file (#648).
  if (nrow(call_refs) > 0) {
    code_joined <- paste(code_text, collapse = "\n")
    n_quoted <- function(f, x) sum(vapply(c(paste0('"', f, '"'), paste0("'", f, "'")), function(q)
      sum(gregexpr(q, x, fixed = TRUE)[[1]] > 0), integer(1)))
    fmts <- unique(call_refs$fmt[!is.na(call_refs$fmt)])
    only_in_calls <- vapply(fmts, function(f)
      n_quoted(f, code_joined) <= sum(vapply(call_refs$call_text, function(ct) n_quoted(f, ct), integer(1))),
      logical(1))
    refs <- setdiff(refs, fmts[only_in_calls])
  }
  if (length(refs) == 0 && nrow(call_refs) == 0) return(empty)

  # Candidate plan files by basename. Only rows with a real (non-NA) target are
  # reachable in the release; NA-target rows (consumed archives) are not.
  has_target <- !is.na(plan$target_path) & nzchar(plan$target_path %||% "")

  # A converted row's ORIGINAL extension, so a reference naming that same
  # extension is known to want the original, not the CSV re-export.
  orig_target <- if ("original_target" %in% names(plan))
    plan$original_target else rep(NA_character_, nrow(plan))
  orig_ext <- tolower(tools::file_ext(orig_target %||% ""))

  # Pick the right column for a candidate row, given the reference's own
  # extension: the original when the reference names the pre-conversion
  # format, else the (possibly-CSV) target_path.
  pick_target <- function(cand_i, ref_e) {
    if (!is.na(orig_target[cand_i]) && nzchar(orig_target[cand_i]) &&
        nzchar(ref_e) && ref_e == orig_ext[cand_i]) orig_target[cand_i]
    else plan$target_path[cand_i]
  }

  # The script's own study group, for disambiguation.
  script_grp <- .data_group_from_path(file_name)

  # The one candidate a reference's own path names, among files with one name
  # (see .repro_path_named()).
  plan_current <- if ("current_path" %in% names(plan))
    sub("^(\\./|/)+", "", gsub("\\\\", "/", plan$current_path)) else rep(NA_character_, nrow(plan))
  named_by_path <- function(cand, ref) cand[.repro_path_named(plan_current[cand], ref, script_path)]
  # the one candidate nearest the script, when nothing else tells (see .repro_nearest_copy())
  nearest <- function(cand) cand[.repro_nearest_copy(plan_current[cand], script_path, plan_current)]

  # Resolve each PLAN ROW's own on-disk source (see .repro_plan_sources()),
  # for the content-hash mirror collapsing below. Only built when
  # structure_df was supplied; NA everywhere otherwise (skips collapsing
  # entirely, same as before this was added).
  plan_source_path <- if (length(plan_sources) == nrow(plan)) plan_sources else
    if (!is.null(structure_df) &&
        all(c("file_name", "file_location") %in% names(structure_df)))
      .repro_plan_sources(plan, structure_df) else rep(NA_character_, nrow(plan))
  # Checksums only of the candidates that are compared, when they are compared,
  # and kept for the session (see .repro_md5()): all files of the plan were
  # hashed for every script, which in 10.1111/2041-210X.13798 (12064 files, 281
  # scripts) was 75% of a 34-minute check (#568).
  plan_hash <- rep(NA_character_, nrow(plan))
  hashed <- rep(FALSE, nrow(plan))
  hash_rows <- function(rows) {
    todo <- rows[!hashed[rows] & !is.na(plan_source_path[rows])]
    if (length(todo)) plan_hash[todo] <<- .repro_md5(plan_source_path[todo])
    hashed[rows] <<- TRUE
    plan_hash[rows]
  }

  # Collapse candidates that are BYTE-IDENTICAL mirrors of the same real file
  # into one representative before any target/group comparison runs — a
  # basename-mirror duplicate whose study-grouping happened to disagree with
  # its sibling mirrors is not genuine ambiguity (see this function's own
  # roxygen for the confirmed real case). A hash-less candidate (structure_df
  # not supplied, or its source unreadable) is never collapsed with anything
  # — it keeps comparing exactly as before.
  collapse_by_hash <- function(cand) {
    if (length(cand) < 2) return(cand)
    h <- hash_rows(cand)
    has_hash <- !is.na(h)
    if (sum(has_hash) < 2) return(cand)   # nothing to collapse
    keep <- cand[!has_hash]                # hash-less candidates: untouched
    for (grp_h in unique(h[has_hash])) {
      grp_cand <- cand[has_hash][h[has_hash] == grp_h]
      if (length(grp_cand) == 1) { keep <- c(keep, grp_cand); next }
      # Among byte-identical mirrors, prefer whichever group the MAJORITY
      # agree on (a lone dissenting mirror is the mis-grouped one); ties (incl.
      # all-NA groups) keep the first occurrence, same "do not guess further"
      # spirit as the rest of this function.
      grp_of <- .data_group_from_path(plan$target_path[grp_cand])
      # a tie keeps the first listed group, as the comment says: table()
      # sorts its names, so a tie went to the alphabetically first (U135)
      seen <- unique(grp_of[!is.na(grp_of)])
      counts <- tabulate(match(grp_of, seen), nbins = length(seen))
      rep_i <- if (length(seen) > 0) grp_cand[which(!is.na(grp_of) &
                grp_of == seen[which.max(counts)])[1]] else grp_cand[1]
      keep <- c(keep, rep_i)
    }
    keep
  }

  # A file spelled differently in the code than in the deposit, which repositories
  # such as Dryad can cause on deposit (relative cover.csv, relative_cover.csv):
  # the one plan row with the same extension and the same name apart from case,
  # spaces and punctuation. A piece of a name, a placeholder, a name built from a
  # variable or a file the script writes itself can look like another file, so
  # is not compared; a call row has already worked out what it can of its name.
  plan_key <- .repro_name_key(plan_base)
  plan_ext <- tolower(tools::file_ext(plan_base))
  not_compared <- c(.repro_built_names(code_text, lang),
                    unlist(repro_file_io(list(script = code_text), lang)$writes))
  other_spelling <- function(base, literal = TRUE) {
    if ((literal && tolower(base) %in% not_compared) || grepl("^[._]|[%{}$*]", base) ||
        !nzchar(tools::file_ext(base))) return(integer(0))
    key <- .repro_name_key(base)
    if (!nzchar(key)) return(integer(0))
    cand <- collapse_by_hash(which(plan_key == key & plan_ext == tolower(tools::file_ext(base)) & has_target))
    if (length(unique(plan$target_path[cand])) == 1) cand[[1]] else integer(0)
  }

  # One reference to its plan file. `key` is the path to match: the reference
  # itself, or for a format-string call (see .repro_format_call_refs()) the
  # resolved literal when every placeholder resolved, else the raw format
  # string (its file name is literal, so its base name still finds the plan
  # row). `ref` is what the caller replaces: for a call the whole CALL TEXT,
  # not the format string.
  resolve <- function(ref, key, is_call, by_path = TRUE) {
    key_base <- tolower(basename(gsub("\\\\", "/", key)))
    key_ext <- tolower(tools::file_ext(key_base))
    row <- function(matched, target, ambiguous, n)
      data.frame(ref = ref, basename = key_base, matched = matched, target = target,
                 ambiguous = ambiguous, n_candidates = n, is_call = is_call)
    cand <- which(plan_base == key_base & has_target)
    # copies with the same content are one file; for a call they are not yet
    # taken together, as before the two copies of this code were joined
    if (!is_call) cand <- collapse_by_hash(cand)
    n <- length(cand)
    if (n == 0) {
      other <- other_spelling(key_base, literal = !is_call)
      if (length(other)) return(row(TRUE, pick_target(other, key_ext), FALSE, 1L))
      return(row(FALSE, NA_character_, FALSE, 0L))
    }
    if (n == 1) return(row(TRUE, pick_target(cand, key_ext), FALSE, 1L))
    # Several PLAN ROWS share the basename, but that is not necessarily several
    # possible TARGETS: the plan can list the same file more than once (e.g. it
    # is referenced from several places in the repository listing), and every
    # row still resolves to the identical Psych-DS path. That is not ambiguity —
    # disambiguating would be solving a problem that does not exist, and the
    # earlier code marked every such reference unresolved even though only one
    # answer was ever possible.
    cand_targets <- unique(vapply(cand, pick_target, character(1), ref_e = key_ext))
    if (length(cand_targets) == 1) return(row(TRUE, cand_targets, FALSE, n))
    own <- if (by_path) named_by_path(cand, key) else integer(0)
    if (length(own) == 1) return(row(TRUE, pick_target(own, key_ext), FALSE, n))
    # Several candidates share the basename AND disagree on target: disambiguate
    # by study group. Prefer the candidate whose target path is in the script's
    # study; failing that, whose target is in the study the reference path
    # itself names; failing that, the copy nearest the script.
    cand_grp <- .data_group_from_path(plan$target_path[cand])
    key_grp <- .data_group_from_path(key)
    pick <- integer(0)
    if (!is.na(script_grp)) pick <- cand[cand_grp == script_grp & !is.na(cand_grp)]
    if (length(pick) != 1 && !is.na(key_grp))
      pick <- cand[cand_grp == key_grp & !is.na(cand_grp)]
    if (length(pick) != 1) pick <- nearest(cand)
    # Still ambiguous: do not guess. Flagged for the report; the script is run
    # unmodified for this reference.
    if (length(pick) == 1) row(TRUE, pick_target(pick, key_ext), FALSE, n) else
      row(TRUE, NA_character_, TRUE, n)
  }
  rows <- lapply(seq_along(refs), function(i) resolve(refs[i], refs[i], FALSE))
  call_rows <- lapply(seq_len(nrow(call_refs)), function(i) {
    known <- !is.na(call_refs$resolved[i])
    resolve(call_refs$call_text[i], if (known) call_refs$resolved[i] else call_refs$fmt[i],
            TRUE, by_path = known)
  })

  out <- dplyr::bind_rows(c(rows, call_rows))
  # a name in a variable counts only when it resolves to one file
  out <- out[!(out$ref %in% assigned & !out$is_call & (!out$matched | out$ambiguous)), , drop = FALSE]

  # Where the name in the code is not the name in the deposit, both names, so the
  # report can tell the authors. Only the name's case counts here too, since that
  # fails on a case-sensitive system.
  in_code <- basename(gsub("\\\\", "/", out$ref))
  in_code[out$is_call] <- ifelse(!is.na(call_refs$resolved), basename(gsub("\\\\", "/", call_refs$resolved)),
                                 basename(gsub("\\\\", "/", call_refs$fmt)))[
    match(out$ref[out$is_call], call_refs$call_text)]
  listed <- ifelse(out$is_call & grepl("[%{}$*]", in_code), NA_character_,
                   plan$file_name[match(out$target, plan$target_path)])
  from_original <- is.na(listed) & !is.na(out$target) & !(out$is_call & grepl("[%{}$*]", in_code))
  listed[from_original] <- plan$file_name[match(out$target[from_original], orig_target)]
  listed <- basename(gsub("\\\\", "/", listed))
  differs <- !is.na(listed) & !out$ambiguous & listed != in_code
  # as.character(): ifelse() of no rows gives logical(0), and joining that script's
  # rows with another's names then stopped the module for the paper
  out$name_in_code <- as.character(ifelse(differs, in_code, NA_character_))
  out$name_in_deposit <- as.character(ifelse(differs, listed, NA_character_))
  # Whether the name stands in a call that joins it to a folder of the code's own
  # (file.path(dir, "x.csv"), os.path.join(base, "x.csv")): such a name is left
  # as written when the file's path ends in it (.repro_keep_working_refs()). A
  # bare name read directly, after setwd("./data") was taken out, is not
  # (10.1111/1365-2664.14633; #568).
  joined_text <- paste(code_text, collapse = "\n")
  join_calls <- "\\b(?:file\\.path|paste0?|os\\.path\\.join|here|Path|sprintf|glue|str_c)\\s*\\([^()\n]*?"
  out$in_join <- vapply(seq_len(nrow(out)), function(i) {
    if (isTRUE(out$is_call[i])) return(FALSE)
    # .regex_escape(), not a [...\\[\\]] class: without perl = TRUE that
    # class ends at its first "]" and escaped nothing, so a name with "\P" or
    # "\6" ("D:\AviaNZ\...\Primary_dataset", "%s\6.0") made an invalid pattern
    # and stopped the module for the paper (#597)
    q <- .regex_escape(out$ref[i])
    if (grepl(paste0(join_calls, "[\"']", q, "[\"']"), joined_text, perl = TRUE)) return(TRUE)
    # The name kept in a variable that such a call, or an f-string after a "/",
    # joins to a folder later: `datname <- "Fig_2"` with `paste("Data/", datname)`
    # became "Data/Data/Fig_2" in 10.1111/1365-2664.13539 (#568)
    assigned <- regmatches(joined_text, gregexpr(paste0(
      "(?m)^\\s*([A-Za-z_.][A-Za-z0-9_.]*)(?:\\[[^]\n]*\\])?\\s*(?:<-|=)\\s*[\"']", q, "[\"']"),
      joined_text, perl = TRUE))[[1]]
    vars <- unique(sub("^\\s*([A-Za-z_.][A-Za-z0-9_.]*).*$", "\\1", assigned))
    any(vapply(vars, function(v) {
      vq <- gsub(".", "\\.", v, fixed = TRUE)
      grepl(paste0(join_calls, "\\b", vq, "\\b"), joined_text, perl = TRUE) ||
        grepl(paste0("/\\{", vq, "\\}"), joined_text, perl = TRUE)
    }, logical(1)))
  }, logical(1))
  # Whether the path is the one argument of here(): it then counts from the folder
  # here() starts in, not from the folder the script runs from (see
  # .repro_keep_working_refs()).
  out$in_here <- vapply(seq_len(nrow(out)), function(i) {
    if (isTRUE(out$is_call[i])) return(FALSE)
    q <- .regex_escape(out$ref[i])
    grepl(paste0("\\bhere(?:::here)?\\s*\\(\\s*[\"']", q, "[\"']\\s*\\)"), joined_text, perl = TRUE)
  }, logical(1))
  out
}

# Which of several same-named files a reference means, by the path it gives. The
# file it names counted from the script's own folder, else from each folder above
# that, nearest first: a script often counts from the top of its project. Else the
# one file sharing the most of the reference's last folders, at least one, which
# also serves an absolute path from the author's computer. Case does not count.
# Returns an index into `paths`; none when that leaves no file or several, since
# the code is not guessed at.
.repro_path_named <- function(paths, ref, script_path = NULL) {
  paths <- tolower(gsub("\\\\", "/", paths))
  ref <- tolower(gsub("\\\\", "/", ref))
  if (!is.null(script_path) && !is.na(script_path) && nzchar(script_path)) {
    d <- dirname(tolower(gsub("\\\\", "/", script_path)))
    repeat {
      from_d <- .repro_norm_rel(if (d %in% c(".", "")) ref else file.path(d, ref))
      hit <- if (is.na(from_d)) integer(0) else which(paths == from_d)
      if (length(hit)) return(if (length(hit) == 1) hit else integer(0))
      if (d %in% c(".", "")) break
      d <- dirname(d)
    }
  }
  parts <- strsplit(ref, "/", fixed = TRUE)[[1]]
  parts <- parts[!parts %in% c("", ".", "..")]
  if (length(parts) < 2) return(integer(0))
  shared <- vapply(strsplit(paths, "/", fixed = TRUE), function(p) {
    n <- min(length(p), length(parts))
    if (n == 0 || anyNA(p)) return(0L)
    same <- rev(p)[seq_len(n)] == rev(parts)[seq_len(n)]
    if (all(same)) n else which(!same)[1] - 1L
  }, integer(1))
  best <- which(shared == max(shared))
  if (max(shared) >= 2 && length(best) == 1) best else integer(0)
}

# Which of several same-named files a script means, when neither the reference's
# path nor the study tells. A copy inside a folder with scripts of its own, which
# the script is not in, belongs to another project of the deposit: in
# 10.1111/1365-2656.13220 "R Code/1-Primary Analysis/DMS-NRSA-CA.Rmd" reads
# "NRSA-invertebrates.csv", which is in "Data/" and, with other content, in
# "NRSA-CA-QC/data/", next to "NRSA-CA-QC/R/" and its own scripts (#575, item 3).
# Of the copies left, the one whose folder shares the most folders from the top
# with the script's own folder, when that is one copy and at least one folder.
# `paths` are the candidates' paths, `all_paths` every path of the deposit, both
# as `script_path`. Returns an index into `paths`; none when that leaves no copy
# or several, since the code is not guessed at.
.repro_nearest_copy <- function(paths, script_path = NULL, all_paths = character(0)) {
  if (is.null(script_path) || length(script_path) != 1 || is.na(script_path) ||
      !nzchar(script_path) || length(paths) < 2 || anyNA(paths)) return(integer(0))
  norm <- function(p) sub("^(\\./|/)+", "", tolower(gsub("\\\\", "/", p)))
  paths <- norm(paths)
  script_dir <- dirname(norm(script_path))
  code <- norm(all_paths[!is.na(all_paths) &
                           grepl("\\.(r|rmd|qmd|py|ipynb|m|do|jl|sas|sps)$", all_paths, ignore.case = TRUE)])
  inside <- function(p, f) startsWith(p, paste0(f, "/"))
  other_project <- vapply(paths, function(p) {
    d <- dirname(p)
    while (!d %in% c(".", "")) {
      if (any(inside(code, d)) && !inside(paste0(script_dir, "/x"), d)) return(TRUE)
      d <- dirname(d)
    }
    FALSE
  }, logical(1), USE.NAMES = FALSE)
  keep <- which(!other_project)
  if (length(keep) == 1) return(keep)
  if (!length(keep)) return(integer(0))
  sd <- if (script_dir %in% c(".", "")) character(0) else strsplit(script_dir, "/", fixed = TRUE)[[1]]
  shared <- vapply(paths[keep], function(p) {
    d <- dirname(p)
    pd <- if (d %in% c(".", "")) character(0) else strsplit(d, "/", fixed = TRUE)[[1]]
    n <- min(length(pd), length(sd))
    if (n == 0) return(0L)
    same <- pd[seq_len(n)] == sd[seq_len(n)]
    if (all(same)) n else which(!same)[1] - 1L
  }, integer(1), USE.NAMES = FALSE)
  best <- keep[shared == max(shared)]
  if (max(shared) >= 1 && length(best) == 1) best else integer(0)
}

# Text assigned to a variable, alone or in c(): names a later call may read.
.repro_assigned_names <- function(code_text, lang = "R") {
  if (identical(lang, "Python")) {
    m <- regmatches(code_text, regexec("^\\s*[A-Za-z_][A-Za-z0-9_.]*\\s*=\\s*[\"']([^\"']+)[\"']\\s*(#.*)?$", code_text))
    return(unique(vapply(m[lengths(m) > 1], `[`, character(1), 2)))
  }
  ex <- tryCatch(parse(text = code_text, keep.source = FALSE), error = function(e) NULL)
  found <- character(0)
  text_of <- function(x) {
    if (is.character(x) && length(x) == 1 && !is.na(x)) return(x)
    if (is.call(x) && identical(x[[1]], as.name("c"))) return(unlist(lapply(.repro_call_parts(x)[-1], text_of)))
    NULL
  }
  walk <- function(e) {
    if (is.name(e[[1]]) && as.character(e[[1]]) %in% c("<-", "=", "<<-") && length(e) == 3)
      found <<- c(found, text_of(e[[3]]))
    for (a in .repro_call_parts(e)) if (is.call(a)) walk(a)
  }
  for (e in ex) if (is.call(e)) walk(e)
  unique(found[nzchar(found)])
}

# The parts of a call, without empty arguments: x[1, ] has one, and using it stops
# with "argument is missing, with no default".
.repro_call_parts <- function(e) {
  parts <- as.list(e)
  parts[!vapply(seq_along(parts), function(k) identical(parts[[k]], quote(expr = )), logical(1))]
}

# A file name for comparing spellings: no extension, case, spaces or punctuation.
# A separator between two digits stays, so s1_2 and s12 remain different files.
# Not .repro_normalize_basename(), which removes leading numbers, so that
# 1_data.csv and 2_data.csv would count as one file.
.repro_name_key <- function(x) {
  x <- tolower(tools::file_path_sans_ext(iconv(x, "UTF-8", "UTF-8", sub = "")))
  x <- gsub("([0-9])[^[:alnum:]]+(?=[0-9])", "\\1|", x, perl = TRUE)
  gsub("[^[:alnum:]|]", "", x)
}

# File extensions of data, for saying that the deposit holds a data file in another
# format than the code reads: x.csv and x.html sharing a name is a coincidence.
.repro_data_exts <- c("csv", "tsv", "txt", "dat", "tab", "xls", "xlsx", "ods",
                      "rds", "rda", "rdata", "sav", "dta")

# The names a script reads under another spelling than the deposit's, one row per
# name, from repro_rewrite_paths() results (a named list, by script).
.repro_name_corrections <- function(rewrite_list) {
  rows <- lapply(names(rewrite_list), function(fn) {
    d <- rewrite_list[[fn]]
    if (is.null(d) || !nrow(d) || !"name_in_deposit" %in% names(d)) return(NULL)
    d <- unique(d[!is.na(d$name_in_deposit), c("name_in_code", "name_in_deposit"), drop = FALSE])
    if (!nrow(d)) return(NULL)
    data.frame(file_name = fn, name_in_code = d$name_in_code, name_in_deposit = d$name_in_deposit)
  })
  out <- dplyr::bind_rows(rows)
  if (!nrow(out)) return(data.frame(file_name = character(0), name_in_code = character(0),
                                    name_in_deposit = character(0)))
  out
}

# For `table`: a script's corrected names as text, NA when there are none.
.repro_names_corrected <- function(corrections, file_names) {
  vapply(file_names, function(fn) {
    d <- corrections[corrections$file_name == fn, , drop = FALSE]
    if (!nrow(d)) return(NA_character_)
    paste(sprintf("%s -> %s", d$name_in_code, d$name_in_deposit), collapse = "; ")
  }, character(1), USE.NAMES = FALSE)
}

# The report's note on these names, so authors can change their code; NULL if none.
.repro_name_report <- function(corrections, execute = FALSE) {
  n <- nrow(corrections)
  if (!n) return(NULL)
  c(sprintf(
    paste0("**%d file name%s in the code %s not the same as in the deposit**, in case, ",
           "spaces or punctuation, and exactly one file in the deposit fits. %s ",
           "this in a copy of the script so that it finds the file. The script itself ",
           "should be changed, because as written it does not find the file on every ",
           "system."),
    n, plural(n), plural(n, "is", "are"),
    if (isTRUE(execute)) "To run the code we corrected" else "To run the code we would correct"),
    scroll_table(data.frame(File = corrections$file_name,
                            `Name in the code` = corrections$name_in_code,
                            `Name in the deposit` = corrections$name_in_deposit,
                            check.names = FALSE), maxrows = 10))
}

# The rows of a repository listing (data_check's `structure`) that are not on
# disk but can be fetched: a file address, or an archive and the member in it.
.repro_fetchable <- function(structure_df) {
  if (is.null(structure_df) || !nrow(structure_df)) return(logical(0))
  loc <- structure_df$file_location %||% rep(NA_character_, nrow(structure_df))
  url <- structure_df$file_url %||% rep(NA_character_, nrow(structure_df))
  arc <- structure_df$archive_url %||% rep(NA_character_, nrow(structure_df))
  mem <- structure_df$archive_member %||% rep(NA_character_, nrow(structure_df))
  (is.na(loc) | !nzchar(loc)) &
    ((!is.na(url) & nzchar(url)) | (!is.na(arc) & nzchar(arc) & !is.na(mem)))
}

# Before a run: the files the repository lists, but that were not downloaded,
# which the code names, by file name, or by extension in a pattern such as
# `list.files(pattern = "\\.wav$")` or `glob("*.tif")`. The first download leaves
# out images, sound, video and documents from hosts that send files one by one
# (see .run_download_want()); a script that reads one gets it here (#568).
# With `by_extension = FALSE` only names count: for the files of deposits that
# are not the paper's own (#648), where a pattern such as "\\.csv$" fetched all
# 1,327 files of another team's repository (10.1101/2026.11.02.26367118).
.repro_named_files <- function(structure_df, code_text, by_extension = TRUE) {
  want <- .repro_fetchable(structure_df)
  if (!any(want) || !length(code_text)) return(want)
  # bytes that are not UTF-8 stopped tolower() for the whole paper (#568)
  txt <- tolower(paste(.utf8_lines(code_text), collapse = "\n"))
  base <- tolower(basename(gsub("\\\\", "/", .utf8_lines(structure_df$file_name))))
  ext <- ifelse(grepl("\\.", base), sub(".*\\.", "", base), "")
  # Only the files still to fetch are looked for, each name once, among the words
  # of the code: searching all of the code for every listed file took more than 4
  # minutes in 10.1111/2041-210X.13798, a software repository (#568). A name with
  # other characters than these is still searched for in the text.
  cand <- unique(base[want])
  words <- unique(strsplit(txt, "[^a-z0-9._+-]+")[[1]])
  plain <- grepl("^[a-z0-9._+-]+$", cand)
  found <- cand[plain][cand[plain] %in% words]
  if (any(!plain)) found <- c(found, cand[!plain][vapply(cand[!plain], function(b)
    grepl(b, txt, fixed = TRUE), logical(1), USE.NAMES = FALSE)])
  by_name <- base %in% found
  if (!isTRUE(by_extension)) return(want & by_name)
  exts <- unique(ext[want & nzchar(ext)])
  # the extension is escaped: what follows the last dot of a name such as
  # "README (v1.2)" ("2)") made the pattern invalid
  ext_named <- exts[vapply(exts, function(e)
    grepl(paste0("(\\\\{1,2}\\.|\\*\\.|['\"]\\.)", .regex_escape(e), "\\b"), txt, perl = TRUE), logical(1))]
  want & (by_name | ext %in% ext_named)
}

# The paths of the files in the sandbox, to see later which files the scripts
# wrote. Installed packages are not counted.
.repro_sandbox_names <- function(root) {
  f <- gsub("\\\\", "/", list.files(root, recursive = TRUE))
  # _lib is the R library (see the module), in the sandbox outside Docker
  f[!grepl("^(_r?lib|_pylib2?)/", f)]
}

# Before a script runs once more (see .repro_written_later()): a file it looked
# for in vain, which another script wrote during the run in another folder, is
# copied to where it looked. Authors often run every script from one folder, so a
# file saved by one is where the next looks; here each script runs from its own
# folder: in 10.1111/2041-210X.13923 "1_format/220520_format-datasets.R" saves
# Ha_daily.Rdata, and five scripts in "2_suit-corr/" and other folders load
# "Ha_daily.Rdata" (#568). Only when exactly one file of that name was written
# during the run. Returns the copies: script, file, from, to (from the top).
.repro_place_written <- function(later, results, run_tbl, root, before, after) {
  none <- data.frame(script = character(0), file = character(0), from = character(0), to = character(0))
  if (!length(later)) return(none)
  .repro_place_files(results, run_tbl, root, setdiff(after, before), later)
}

# Before a script runs once more: a file it looked for in vain, which the deposit
# holds in another folder, is copied to where it looked. A path built while the
# script runs cannot be rewritten: in 10.1111/1365-2656.13415
# file.path(local.directory, "data") gave "./data/HMSC_YXdata.csv", while Dryad,
# which keeps no folders, has the file at the top (#575, item 2). Only when one
# file of the deposit has that name, or all that do have the same content.
# `before` holds the sandbox's files before the run (.repro_sandbox_names()).
# When the deposit holds the whole path the script asked for under some folder
# (the script was run from the wrong folder), the top folder of that path is
# copied beside the script as well, up to `folder_cap` bytes: a loop over seven
# per-site folders stops on one file a pass, and five passes do not reach the
# end (#590). Returns the copies: script, file, from, to (from the top); a
# folder's `file`, `from` and `to` end in "/".
.repro_place_from_deposit <- function(results, run_tbl, root, before, folder_cap = 500 * 1024^2) {
  none <- data.frame(script = character(0), file = character(0), from = character(0), to = character(0))
  if (is.null(results) || !nrow(results) || !length(before)) return(none)
  .repro_place_files(results, run_tbl, root, before, NULL, same_content = TRUE, folder_cap = folder_cap)
}

# The copies of .repro_place_written() and .repro_place_from_deposit(): for each
# script that stopped on a file (only the files in `wanted[[script]]` when that
# is given), the one file of `pool` (paths from the top of `root`) with its name
# is copied to the path the error gives, counted from the folder the script runs
# in. Several files of that name count as one when `same_content` and they are
# identical. A path on the authors' computer, or one outside the sandbox, gets no copy.
# `folder_cap` (bytes, NULL for never) allows the whole top folder of the path to
# be copied too, when the deposit holds the whole path under one folder (see
# .repro_place_from_deposit()).
.repro_place_files <- function(results, run_tbl, root, pool, wanted = NULL, same_content = FALSE,
                               folder_cap = NULL) {
  none <- data.frame(script = character(0), file = character(0), from = character(0), to = character(0))
  if (is.null(results) || !nrow(results) || !length(pool) || is.null(run_tbl)) return(none)
  root_n <- gsub("\\\\", "/", normalizePath(root, mustWork = FALSE))
  # an existing folder, from the top of the sandbox ("." for the top); NA outside it
  rel_dir <- function(path) {
    p <- gsub("\\\\", "/", normalizePath(path, mustWork = FALSE))
    if (identical(tolower(p), tolower(root_n))) return(".")
    if (!startsWith(tolower(p), paste0(tolower(root_n), "/"))) return(NA_character_)
    substring(p, nchar(root_n) + 2)
  }
  pool_base <- tolower(basename(pool))
  scripts <- if (is.null(wanted)) results$file_name[results$outcome %in% "errored"] else names(wanted)
  rows <- list()
  for (s in scripts) {
    i <- match(s, results$file_name); k <- match(s, run_tbl$file_name)
    if (is.na(i) || is.na(k)) next
    paths <- .repro_unopened_files(paste(results$error[i], results$stderr[i]), full = TRUE)
    if (!is.null(wanted)) paths <- paths[tolower(basename(paths)) %in% tolower(wanted[[s]])]
    run_dir <- rel_dir(run_tbl$run_dir[k])
    for (p in unique(paths)) {
      # the path from the top of the sandbox; NA for one on the authors' own
      # computer, or one that leaves the sandbox
      to <- if (startsWith(p, "/sandbox/")) .repro_norm_rel(sub("^/sandbox/", "", p))
            else if (grepl("^(/|~|[A-Za-z]:)", p) || is.na(run_dir)) NA_character_
            else .repro_norm_rel(if (run_dir == ".") p else file.path(run_dir, p))
      if (is.na(to) || !nzchar(to)) next
      dest <- file.path(root, to)
      if (file.exists(dest)) next
      cand <- pool[pool_base == tolower(basename(p)) & file.exists(file.path(root, pool))]
      if (length(cand) > 1 && same_content &&
          length(unique(.repro_md5(file.path(root, cand)))) == 1) cand <- cand[1]
      # Of several that differ, the one in the folders the path names: the
      # deposit of 10.1111/1365-2745.14340 has popmap_Cm.txt in two folders, and
      # the script asked for output/ADMIXTURE/popmap/popmap_Cm.txt (#590). Only
      # when one matches more folders than every other, and at least one.
      if (length(cand) > 1) {
        depth <- .repro_path_tail_match(p, cand)
        best <- which(depth == max(depth))
        if (max(depth) >= 2 && length(best) == 1) cand <- cand[best]
      }
      if (length(cand) != 1) next
      dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
      if (!isTRUE(file.copy(file.path(root, cand), dest))) next
      rows[[length(rows) + 1]] <- data.frame(script = s, file = basename(p), from = cand, to = to)
      # The deposit holds the whole path under one folder: the script's paths
      # start there, so the top folder of the path is copied beside the script
      # too (#590). Only a path of two parts or more, held whole (every part the
      # same), that `to` ends with as well (no ".." in it), and a folder under the cap.
      p_norm <- .repro_norm_rel(p)
      if (is.null(folder_cap) || is.na(p_norm)) next
      p_parts <- strsplit(p_norm, "/", fixed = TRUE)[[1]]
      if (length(p_parts) < 2 ||
          .repro_path_tail_match(p_norm, cand) < length(p_parts) ||
          !endsWith(tolower(to), tolower(p_norm))) next
      from_top <- paste0(substr(cand, 1, nchar(cand) - nchar(p_norm)), p_parts[1], "/")
      to_top <- paste0(substr(to, 1, nchar(to) - nchar(p_norm)), p_parts[1], "/")
      in_top <- pool[startsWith(tolower(pool), tolower(from_top)) & file.exists(file.path(root, pool))]
      sizes <- file.size(file.path(root, in_top))
      if (!length(in_top) || sum(sizes, na.rm = TRUE) > folder_cap) next
      to_in_top <- paste0(to_top, substring(in_top, nchar(from_top) + 1))
      new <- !file.exists(file.path(root, to_in_top))
      if (!any(new)) next
      for (d in unique(dirname(file.path(root, to_in_top[new]))))
        dir.create(d, recursive = TRUE, showWarnings = FALSE)
      copied <- file.copy(file.path(root, in_top[new]), file.path(root, to_in_top[new]))
      if (any(copied))
        rows[[length(rows) + 1]] <- data.frame(script = s, file = paste0(p_parts[1], "/"), from = from_top, to = to_top)
    }
  }
  if (length(rows)) do.call(rbind, rows) else none
}

# For each path of `cand`, how many of its last parts (the file name and the
# folders above it) are the same as the last parts of `want`, without regard to
# capitals: 3 for "x/output/RAxML/popmap_HC.txt" against "output/RAxML/popmap_HC.txt".
.repro_path_tail_match <- function(want, cand) {
  w <- rev(strsplit(tolower(gsub("\\\\", "/", want)), "/", fixed = TRUE)[[1]])
  w <- w[nzchar(w) & w != "."]
  vapply(cand, function(cp) {
    c2 <- rev(strsplit(tolower(gsub("\\\\", "/", cp)), "/", fixed = TRUE)[[1]])
    c2 <- c2[nzchar(c2) & c2 != "."]
    k <- 0L
    while (k < min(length(w), length(c2)) && w[k + 1] == c2[k + 1]) k <- k + 1L
    k
  }, integer(1), USE.NAMES = FALSE)
}

# The folders a script's write stopped on, from its error (#591): a script
# writes into a folder that is not in the deposit (authors leave empty output
# folders out), and Metacheck could make it before the run only when it could
# see the path (a quoted path, or a folder in a variable of the same script),
# not when the path was built elsewhere: in a function of a sourced file
# (10.1111/1365-2664.14583, "cannot create file './outputs/...xlsx'") or inside
# here() (10.1111/1365-2664.14735, ggsave's "Cannot find directory
# '/sandbox/.../5_figs/final'"). Only a message of a write: "cannot create file",
# ggsave's "Cannot find directory", "cannot open (compressed) file" when the call
# that failed writes (a mode "w", "a" or "wb", pdf(), png(), save(), saveRDS(),
# sink(), write.csv(), ...), and Python's FileNotFoundError when the line it
# names writes (open(..., "w"), savefig(), to_csv(), ...). A file a script reads
# but does not find gives a message too, and is not a folder to make. Returns
# the folders as the message gives them.
.repro_write_failed_folders <- function(msg) {
  if (is.na(msg) || !nzchar(msg)) return(character(0))
  q <- paste0("['\"`", intToUtf8(c(8216L, 8217L)), "]")
  nq <- paste0("[^'\"`", intToUtf8(c(8216L, 8217L)), "\n]+")
  grab <- function(pat) {
    m <- regmatches(msg, gregexpr(pat, msg, perl = TRUE))[[1]]
    if (!length(m)) character(0) else sub(paste0(".*?", q, "(", nq, ")", q, ".*"), "\\1", m, perl = TRUE)
  }
  out <- c(dirname(grab(paste0("cannot create file ", q, nq, q))),
           grab(paste0("Cannot find directory ", q, nq, q)))
  calls <- regmatches(msg, gregexpr("Error in [^\n]*", msg, perl = TRUE))[[1]]
  writes_r <- paste0("[\"'](?:w|a|wb|ab|w\\+|a\\+)[\"']|",
                     "\\b(?:pdf|png|jpeg|jpg|tiff|bmp|svg|svglite|cairo_pdf|cairo_ps|postscript|sink|save|",
                     "saveRDS|ggsave|writeLines|writeBin|dev\\.copy|dev\\.print)\\s*\\(|",
                     "\\bwrite[A-Za-z_.]*\\s*\\(|\\bsaveWorkbook\\s*\\(")
  if (any(grepl(writes_r, calls, perl = TRUE)))
    out <- c(out, dirname(grab(paste0("cannot open (?:compressed )?file ", q, nq, q))))
  if (grepl("FileNotFoundError", msg, fixed = TRUE)) {
    lines <- trimws(strsplit(msg, "\n", fixed = TRUE)[[1]])
    code <- lines[!grepl("^(File |Traceback|FileNotFoundError|\\^|~)", lines) & nzchar(lines)]
    writes_py <- paste0("\\bopen\\s*\\([^)]*,\\s*(?:mode\\s*=\\s*)?[\"'][^\"']*[wax]|",
                        "\\.(?:savefig|to_csv|to_excel|to_parquet|to_pickle|to_json|to_feather|to_html|",
                        "to_latex|to_netcdf|write|save)\\s*\\(|\\bnp\\.(?:save|savez|savetxt)\\s*\\(|",
                        "\\b(?:savefig|imsave|imwrite)\\s*\\(")
    if (length(code) && grepl(writes_py, code[[length(code)]], perl = TRUE))
      out <- c(out, dirname(grab(paste0("No such file or directory: ", q, nq, q))))
  }
  out <- gsub("\\\\", "/", out)
  unique(out[nzchar(out) & !out %in% c(".", "/")])
}

# Before a script runs once more: the folders its writes stopped on are made,
# inside the sandbox only (see .repro_write_failed_folders()), counted from the
# folder the script runs in; a folder on the authors' computer is left. `seen`
# holds the folders made for each script before, which are not made again.
# Returns the folders made: script, folder (from the top of the sandbox).
.repro_make_failed_write_folders <- function(results, run_tbl, root, seen = list()) {
  none <- data.frame(script = character(0), folder = character(0))
  if (is.null(results) || !nrow(results) || is.null(run_tbl)) return(none)
  root_n <- gsub("\\\\", "/", normalizePath(root, mustWork = FALSE))
  rel_dir <- function(path) {
    p <- gsub("\\\\", "/", normalizePath(path, mustWork = FALSE))
    if (identical(tolower(p), tolower(root_n))) return(".")
    if (!startsWith(tolower(p), paste0(tolower(root_n), "/"))) return(NA_character_)
    substring(p, nchar(root_n) + 2)
  }
  rows <- list()
  # folders made here, for this or another script, now or in a pass before
  made_by_us <- unique(unlist(seen, use.names = FALSE))
  for (s in results$file_name[results$outcome %in% "errored"]) {
    i <- match(s, results$file_name); k <- match(s, run_tbl$file_name)
    if (is.na(i) || is.na(k)) next
    run_dir <- rel_dir(run_tbl$run_dir[k])
    for (d in .repro_write_failed_folders(paste(results$error[i], results$stderr[i]))) {
      to <- if (startsWith(d, "/sandbox/")) .repro_norm_rel(sub("^/sandbox/", "", d))
            else if (startsWith(tolower(d), paste0(tolower(root_n), "/"))) rel_dir(d)
            else if (grepl("^(/|~|[A-Za-z]:)", d) || is.na(run_dir)) NA_character_
            else .repro_norm_rel(if (run_dir == ".") d else file.path(run_dir, d))
      if (is.na(to) || !nzchar(to) || to == "." || to %in% seen[[s]]) next
      dest <- file.path(root, .portable_path(to))
      # A folder made for another script that stopped on it too: this script
      # runs once more as well. In 10.1111/1365-2664.14445 four figure scripts
      # stopped on "Figures/", which was made for the first, and the other
      # three were not run again (#590)
      if (dir.exists(dest)) {
        if (to %in% made_by_us) rows[[length(rows) + 1]] <- data.frame(script = s, folder = to)
        next
      }
      if (isTRUE(dir.create(dest, recursive = TRUE, showWarnings = FALSE))) {
        rows[[length(rows) + 1]] <- data.frame(script = s, folder = to)
        made_by_us <- c(made_by_us, to)
      }
    }
  }
  if (length(rows)) do.call(rbind, rows) else none
}

# The report's sentence on the folders made for scripts whose writes stopped on
# them (see .repro_make_failed_write_folders()).
.repro_folders_made_text <- function(made) {
  if (is.null(made) || !nrow(made)) return("")
  # one folder made for several scripts counts once (#590)
  n_s <- length(unique(made$script)); n <- length(unique(made$folder))
  sprintf(paste0(" **%s wrote into %s that the deposit does not have**, so we made %s and ran %s once more: %s. ",
                 "Keeping the (empty) output folders in the deposit, or making them in the code with ",
                 "`dir.create()`, solves this."),
          plural(n_s, "A script", sprintf("%d scripts", n_s)), plural(n, "a folder", sprintf("%d folders", n)),
          plural(n, "it", "them"), plural(n_s, "it", "them"),
          paste(sprintf("`%s` for `%s`", made$folder, made$script), collapse = "; "))
}

# The report's sentence on the files of the deposit copied to where a script
# looked for them (see .repro_place_from_deposit()).
.repro_placed_text <- function(placed) {
  if (is.null(placed) || !nrow(placed)) return("")
  folder <- endsWith(placed$to, "/")   # a whole folder, copied because the script's paths start in it
  n <- sum(!folder)
  what <- if (n) plural(n, "a file", sprintf("%d files", n)) else plural(sum(folder), "a folder", sprintf("%d folders", sum(folder)))
  sprintf(paste0(" **%s looked for %s in another folder than the deposit has %s**, so before ",
                 "running %s once more we copied %s there: %s. Building paths from the top of ",
                 "the project (as with `here::here()`), or keeping the folders the code expects, solves this."),
          plural(length(unique(placed$script)), "A script", sprintf("%d scripts", length(unique(placed$script)))),
          what, plural(max(n, 1), "it", "them"),
          plural(length(unique(placed$script)), "it", "them"), plural(max(n, 1), "it", "them"),
          paste(ifelse(folder, sprintf("the folder `%s` to `%s` for `%s`", placed$from, placed$to, placed$script),
                       sprintf("`%s` to `%s` for `%s`", placed$from, placed$to, placed$script)), collapse = "; "))
}

# After a run: the scripts that stopped on a file of a name a script wrote at a
# path that was not in the sandbox before the run (`before` and `after`, from
# .repro_sandbox_names()). A name built while a script runs, such as
# f"input{i}.txt", cannot be seen before, so the run order missed it: in
# 10.1111/2041-210X.13814 "analyse_results.py" ran before "create_inputs.py"
# (#568). Paths, not names, are compared, since the deposit can hold a file of
# the same name elsewhere (there in a zip's folder). Returns a named list:
# script -> the files it can now open.
.repro_written_later <- function(results, before, after) {
  new <- unique(tolower(basename(setdiff(after, before))))
  if (!length(new) || is.null(results) || !nrow(results)) return(list())
  stopped <- which(results$outcome %in% "errored")
  out <- lapply(stopped, function(i) {
    u <- .repro_unopened_files(paste(results$error[i], results$stderr[i]))
    unique(u[tolower(u) %in% new])     # the name as the error gives it
  })
  names(out) <- results$file_name[stopped]
  out[lengths(out) > 0]
}

# The report's sentence on the scripts run once more after a later script wrote the
# file they stopped on (see .repro_written_later()); `ran_ok` names the scripts that
# then ran to the end.
.repro_written_later_text <- function(later, ran_ok = character(0), placed = NULL) {
  if (!length(later)) return("")
  n <- length(later)
  ok <- intersect(names(later), ran_ok)
  copied <- if (!is.null(placed) && nrow(placed)) sprintf(paste0(
    " %s in another folder than where the script looked, so before that run we copied ",
    "%s there: %s. The scripts assume they all run from one folder; saying which, or ",
    "building paths from the top of the project (as with `here::here()`), solves this."),
    plural(nrow(placed), "One file was written", sprintf("%d files were written", nrow(placed))),
    plural(nrow(placed), "it", "them"),
    paste(sprintf("`%s` to `%s` for `%s`", placed$from, placed$to, placed$script), collapse = "; ")) else ""
  sprintf(paste0(" **%d %s on a file another script writes**, so %s run once more after ",
                 "the other scripts: %s.%s%s Which script must run first can ",
                 "be stated in a README, or shown by numbering the file names (01_, 02_)."),
          n, plural(n, "script stopped", "scripts stopped"),
          plural(n, "it was", "they were"),
          paste(sprintf("`%s` (%s)", names(later), vapply(later, paste, character(1), collapse = ", ")),
                collapse = "; "),
          copied,
          if (length(ok)) sprintf(" Then %s ran to the end: %s.", plural(length(ok), "this one", "these"),
                                  paste(sprintf("`%s`", ok), collapse = ", ")) else "")
}

# After a run: the names of the files scripts could not open, from their errors;
# with `full = TRUE` the paths as the errors give them.
.repro_unopened_files <- function(msgs, full = FALSE) {
  # also sf's 'Cannot open "x.shp"' and terra's 'file does not exist: x.tif' (#575, item 2)
  # and the curly quotes R uses in a UTF-8 locale: readxl's "`path` does not exist: '~/...'"
  q <- "['\"\u2018\u2019]"; nq <- "[^'\"\u2018\u2019\n]"
  pat <- paste0("(?:cannot open (?:compressed )?file|No such file or directory:?|does not exist)",
                nq, "*", q, "(", nq, "+)", q, "|", q, "(", nq, "+)", q, ":? No such file|",
                q, "(", nq, "+)", q, " does not exist",
                "|Cannot open ", q, "(", nq, "+)", q, "|file does not exist: ([^\\s'\"]+)",
                # "Data file not found: ../data/x.csv", Rcpp's "file not found: 'x.cpp'",
                # h5py's "unable to open file: name = 'x.h5'", ggsave's "Cannot find
                # directory `x`", a FileNotFoundError with only a path (#648)
                "|[Ff]ile not found:? *", q, "?([^\\s'\"\u2018\u2019(]+[./][^\\s'\"\u2018\u2019(]*)",
                "|unable to open file[^\n]*?name = ", q, "(", nq, "+)", q,
                "|[Cc]annot find (?:the )?(?:file|directory|folder) [`'\"\u2018](", nq, "+?)[`'\"\u2019]",
                "|FileNotFoundError: (?!\\[Errno)([^\\s'\"]+[./][^\\s'\"]*)")
  out <- unlist(lapply(.utf8_lines(msgs[!is.na(msgs)]), function(m) {
    k <- regmatches(m, gregexpr(pat, m, perl = TRUE))[[1]]
    vapply(k, function(x) { g <- regmatches(x, regexec(pat, x, perl = TRUE))[[1]][-1]; g[nzchar(g)][1] },
           character(1), USE.NAMES = FALSE)
  }))
  out <- gsub("\\\\", "/", out[!is.na(out)])
  unique(if (full) out else basename(out))
}

# The scripts that stopped on a file the repository lists but that was not
# downloaded, such as one over the size limit: one row per script and file
# (#568). Such a script was not tried, so it says nothing about the code. A file
# is matched by its name and the folder above it, as far as the error gives
# them; when a downloaded file matches as well, the script may have looked in
# the wrong place, and it stays a failure.
.repro_not_downloaded <- function(run_results, structure_df) {
  none <- data.frame(script = character(0), file = character(0), size = numeric(0))
  if (is.null(run_results) || !nrow(run_results) || is.null(structure_df) || !nrow(structure_df))
    return(none)
  loc <- structure_df$file_location %||% rep(NA_character_, nrow(structure_df))
  absent <- is.na(loc) | !nzchar(loc)
  if (!any(absent)) return(none)
  listed <- .utf8_lines(structure_df$file_path %||% structure_df$file_name)
  listed[is.na(listed)] <- .utf8_lines(structure_df$file_name)[is.na(listed)]
  parts <- function(p) { x <- strsplit(tolower(p), "/", fixed = TRUE)[[1]]; x[nzchar(x) & !x %in% c(".", "..")] }
  listed_parts <- lapply(gsub("\\\\", "/", listed), parts)
  ends_with <- function(lp, up) length(lp) >= length(up) && identical(utils::tail(lp, length(up)), up)
  size <- suppressWarnings(as.numeric(structure_df$file_size %||% rep(NA, nrow(structure_df))))
  rows <- lapply(which(run_results$outcome %in% "errored"), function(i) {
    unopened <- .repro_unopened_files(paste(run_results$error[i], run_results$stderr[i]), full = TRUE)
    hits <- unlist(lapply(unopened, function(u) {
      up <- utils::tail(parts(u), 2)
      if (!length(up)) return(integer(0))
      m <- vapply(listed_parts, ends_with, logical(1), up = up)
      if (any(m & !absent)) integer(0) else which(m & absent)
    }))
    if (!length(hits)) return(NULL)
    hits <- unique(hits)
    data.frame(script = run_results$file_name[i], file = listed[hits], size = size[hits])
  })
  out <- do.call(rbind, rows)
  if (is.null(out)) none else out
}

# The report's sentence on scripts that could not be tried, naming each file
# and, when it was over the limit, its size.
.repro_not_downloaded_text <- function(nd, max_file_size = 100) {
  if (is.null(nd) || !nrow(nd)) return(NULL)
  n <- length(unique(nd$script))
  files <- nd[!duplicated(nd$file), , drop = FALSE]
  too_large <- !is.na(files$size) & files$size > max_file_size * 1024^2
  desc <- ifelse(too_large, sprintf("%s (%s MB)", files$file, .repro_mb(files$size)), files$file)
  sprintf(paste0(" **%d script%s could not be tried, because a file %s need%s was not downloaded**: %s. ",
                 "%s not counted as %s that did not reproduce. The file%s: %s%s."),
          n, plural(n), plural(n, "it", "they"), plural(n, "s", ""),
          paste(unique(nd$script), collapse = ", "),
          plural(n, "It is", "They are"), plural(n, "a script", "scripts"),
          plural(nrow(files)), paste(desc, collapse = ", "),
          if (any(too_large)) sprintf("; files over %s MB are not downloaded", max_file_size) else "")
}

# Fetch rows `rows` of a repository listing with download_repo_files(), within
# the module's own size limits; returns the listing with the locations filled in.
.repro_fetch_files <- function(structure_df, rows, max_file_size = 100, max_download_size = 500,
                               cache = FALSE, skip_on_api_limit = FALSE) {
  if (!any(rows)) return(structure_df)
  # downloaded under the path in the deposit, where the cache keeps it, not
  # where unpacking its archive puts it in the run (#648)
  # The whole listing, under the same paths, gives the file counts and the
  # choice of files for the budget (#699)
  listing <- structure_df
  if ("file_path_deposit" %in% names(listing))
    listing$file_path <- dplyr::coalesce(as.character(listing$file_path_deposit),
                                         as.character(listing$file_path))
  want <- listing[rows, , drop = FALSE]
  dl <- tryCatch(download_repo_files(want,
                                     max_file_size = max_file_size,
                                     max_download_size = max_download_size,
                                     repo_listing = listing,
                                     cache = cache, skip_on_api_limit = skip_on_api_limit),
                 error = function(e) NULL)
  if (!is.null(dl)) structure_df$file_location[rows] <- dl$file_location
  structure_df
}

# The report's sentence on the paths that do not work in the repository as
# deposited and were pointed to the file (#568), so authors can change their code: an
# absolute path on their computer, a path from another folder, or a file that is
# elsewhere in the repository (see .repro_keep_working_refs()). One string, since
# the module adds sentences to it. `rewrite_list` holds a repro_rewrite_paths()
# result per script, named by script.
# `absent` holds the names the code reads that the repository does not hold
# (the module's unresolved references, which leave out names the code builds
# and files other scripts write).
.repro_path_fix_text <- function(rewrite_list, execute = FALSE, absent = character(0)) {
  fixes <- do.call(rbind, lapply(names(rewrite_list), function(f) {
    d <- rewrite_list[[f]]
    if (!nrow(d)) return(NULL)
    ok <- d$matched %in% TRUE & !(d$ambiguous %in% TRUE) & !(d$as_written %in% TRUE) &
      !is.na(d$target) & d$target != d$ref
    if (!any(ok)) return(NULL)
    data.frame(file = f, ref = d$ref[ok], target = d$target[ok])
  }))
  n <- NROW(fixes)
  # paths to files the deposit does not hold: "every data path works" was said
  # of reports whose scripts then stopped on missing files (#648, K8f)
  absent <- unique(absent[!is.na(absent) & nzchar(absent)])
  if (!n && length(absent))
    return(sprintf(paste0("The data paths in the code to files the repository holds work as deposited, but %d ",
                          "path%s name%s a file the repository does not hold: %s%s."),
                   length(absent), plural(length(absent)), plural(length(absent), "s", ""),
                   paste(sprintf("`%s`", utils::head(absent, 10)), collapse = ", "),
                   if (length(absent) > 10) sprintf(", and %d more", length(absent) - 10) else ""))
  if (!n) return("Every data path in the code works in the repository as deposited.")
  shown <- utils::head(fixes, 10)
  sprintf(paste0("**%d data path%s in the code %s not work in the repository as deposited.** ",
                 "%s %s to where the file is, so the code could run: %s%s. ",
                 "The code should be changed, because as written it does not find %s."),
          n, plural(n), plural(n, "does", "do"),
          if (isTRUE(execute)) "We pointed" else "We would point", plural(n, "it", "them"),
          paste(sprintf("`%s` to `%s` (in %s)", shown$ref, shown$target, shown$file), collapse = "; "),
          if (n > 10) sprintf(", and %d more", n - 10) else "",
          plural(n, "the file", "these files"))
}

#' Determine the order code files must run in
#'
#' Scripts in a repository usually depend on each other: a preparation script
#' writes a file a later analysis script reads, or one `source()`s another.
#' Running them in the wrong order fails for reasons that have nothing to do with
#' reproducibility, so a run must order them first. This derives an order from
#' three signals, in decreasing strength:
#'
#' 1. **read-after-write** — if file A's code writes `x.csv` and file B's code
#'    reads `x.csv`, A must precede B (hard data dependency);
#' 2. **`source()` edges** — if A `source()`s B, B must precede A;
#' 3. **numeric filename prefixes** — `0_prep.R` before `1_analysis.R` (a weak
#'    tie-breaker, not a dependency).
#'
#' The read/write and source references come from the shared static analysis
#' ([code_file_refs()] and a source scan); matching is by basename (as
#' elsewhere). The dependency graph is topologically sorted; a cycle (A reads a
#' file B writes and vice versa) cannot be ordered and is reported.
#'
#' @param files a data frame with one row per code file, columns `file_name`,
#'   and `reads` / `writes` / `sources` list-columns of basenames (as produced
#'   by [repro_file_io()]). When `reads`/`writes`/`sources` are absent they are
#'   derived from a `code_text` list-column if present. An optional `file_path`
#'   column holds each file's path, and an optional `source_refs` list-column
#'   each `source()` reference as written, in the order of `sources`: when
#'   several files share the name a `source()` call gives, these decide which
#'   one it means, and if they cannot, no edge is added.
#' @param extra_edges a list of `c(from_file_name, to_file_name)` pairs, or
#'   `NULL` (default). Each pair adds the rule that the file `from_file_name`
#'   runs before the file `to_file_name`, such as when an error about an
#'   undefined variable shows that the file defining it must run first.
#'
#' @returns a data frame with columns `file_name`, `order` (1-based run
#'   position, NA when unplaceable), `depends_on` (comma-joined file_names that
#'   must run earlier), and `order_basis` (`dependency`, `numeric`, or `none`).
#'   Attribute `"cycle"` is a character vector of file_names in a dependency
#'   cycle (empty when acyclic); attribute `"ambiguous"` is TRUE when no ordering
#'   signal placed a multi-file set (they share `order = NA`, basis `none`).
#'   Attribute `"fuzzy_sources"` is a data frame (`from`, `to`) of `source()`
#'   edges that only resolved after normalising both basenames (a renumbered/
#'   reworded script reference — see `.repro_normalize_basename()`), empty
#'   when every `source()` reference matched an exact basename. Attribute
#'   `"source_edges"` is a data frame (`from`, `to`) of every resolved
#'   `source()` edge, exact or fuzzy: `from` is the sourced file, `to` the
#'   file that sources it.
#' @export
#'
#' @examples
#' files <- data.frame(file_name = c("1_analysis.R", "0_prep.R"))
#' files$reads   <- list("clean.csv", character(0))
#' files$writes  <- list(character(0), "clean.csv")
#' files$sources <- list(character(0), character(0))
#' repro_run_order(files)
repro_run_order <- function(files, extra_edges = NULL) {
  if (is.null(files) || nrow(files) == 0)
    return(data.frame(file_name = character(0), order = integer(0),
                      depends_on = character(0), order_basis = character(0)))

  n <- nrow(files)
  fname <- files$file_name
  base_name <- tolower(basename(gsub("\\\\", "/", fname)))

  io_col <- function(col) {
    if (col %in% names(files)) files[[col]]
    else replicate(n, character(0), simplify = FALSE)
  }
  reads   <- io_col("reads")
  writes  <- io_col("writes")
  sources <- io_col("sources")

  # Edge j -> i means j must run BEFORE i. Built from read-after-write and
  # source(), keyed on basename.
  before <- vector("list", n)   # before[[i]] = indices that must precede i
  for (i in seq_len(n)) before[[i]] <- integer(0)

  # read-after-write: writer of a basename precedes its readers.
  writer_of <- list()
  for (j in seq_len(n)) for (w in tolower(writes[[j]]))
    writer_of[[w]] <- c(writer_of[[w]], j)
  for (i in seq_len(n)) for (r in tolower(reads[[i]])) {
    w <- setdiff(writer_of[[r]] %||% integer(0), i)   # not self
    if (length(w)) before[[i]] <- union(before[[i]], w)
  }
  # source(): if i sources B, the file whose basename is B precedes i. Tried
  # first by EXACT basename (as before); when that finds nothing, retried on
  # a NORMALISED basename (see .repro_normalize_basename()) — a script-to-
  # script source() reference is the one basename-mismatch case with real
  # evidence behind it (a renumbered/reworded file, e.g. `source("001 - data
  # prep.R")` when the actual file is `"103 - Data Prep.R"` — see issue #392;
  # general DATA-file references are deliberately NOT given this treatment,
  # per that issue's own evidence that fuzzy matching does not generalise
  # there). A fuzzy-matched edge is recorded in the `"fuzzy_sources"`
  # attribute (from_file -> to_file pairs) so a caller can flag it as a
  # lower-confidence match rather than silently treating it the same as an
  # exact hit — the same "never silently guess" posture
  # repro_rewrite_paths()'s own `ambiguous` column already follows.
  fuzzy_sources <- list()
  source_edges <- list()   # every resolved source() edge, exact or fuzzy
  norm_base <- .repro_normalize_basename(base_name)
  paths <- if ("file_path" %in% names(files)) files$file_path else fname
  source_refs <- if ("source_refs" %in% names(files)) files$source_refs else sources
  for (i in seq_len(n)) for (k in seq_along(sources[[i]])) {
    s <- tolower(sources[[i]][[k]])
    j <- setdiff(which(base_name == s), i)
    # several files with this name: only the one the call names
    if (length(j) > 1) j <- .repro_sourced_file(j, source_refs[[i]][[k]], paths, i)
    if (!length(j)) {
      s_norm <- .repro_normalize_basename(s)
      j <- setdiff(which(nzchar(s_norm) & norm_base == s_norm), i)
      if (length(j) == 1) {
        fuzzy_sources[[length(fuzzy_sources) + 1L]] <- c(fname[j], fname[i])
      } else if (length(j) > 1) {
        j <- integer(0)   # ambiguous after normalising too: do not guess
      }
    }
    if (length(j)) {
      before[[i]] <- union(before[[i]], j)
      for (jj in j) source_edges[[length(source_edges) + 1L]] <- c(fname[jj], fname[i])
    }
  }

  # extra_edges: soft ordering edges inferred from execution (e.g. an
  # undefined-variable error implies the file defining that variable must run
  # first). A list of c(from_file_name, to_file_name) pairs; each adds a
  # "from precedes to" edge, matched to file positions by file_name.
  for (e in extra_edges %||% list()) {
    from <- which(fname == e[[1]]); to <- which(fname == e[[2]])
    from <- setdiff(from, to)   # never self
    if (length(from) && length(to))
      before[[to[[1]]]] <- union(before[[to[[1]]]], from)
  }

  # Kahn topological sort. `before[[i]]` are i's predecessors; build the forward
  # adjacency (`after[[j]]` = successors of j) and the in-degree, then repeatedly
  # emit a zero-in-degree node and decrement its successors. Any node never
  # reaching in-degree 0 sits in a cycle.
  after <- vector("list", n)
  for (i in seq_len(n)) after[[i]] <- integer(0)
  for (i in seq_len(n)) for (j in before[[i]]) after[[j]] <- c(after[[j]], i)
  indeg <- vapply(before, length, integer(1))

  # Deterministic tie-break among ready nodes. Real scripts carry their sequence
  # as digit runs anywhere in the name, not just a leading prefix: "0_prep.R",
  # but also "Exp1_02_preprocessing.R", "study2_1_import.R". So the numeric key
  # is the VECTOR of all digit runs in the name (Exp1_02 -> c(1, 2)), padded to a
  # common length and compared component-wise, which sorts Exp1_02 < Exp2_1
  # correctly. Files with no digits sort last, then alphabetically.
  digit_runs <- lapply(base_name, function(b)
    as.numeric(regmatches(b, gregexpr("[0-9]+", b))[[1]]))
  has_num <- vapply(digit_runs, length, integer(1)) > 0
  maxk <- max(0L, vapply(digit_runs, length, integer(1)))
  # A matrix of padded numeric keys (NA-padded so no-digit names go last).
  num_key <- if (maxk > 0)
    do.call(rbind, lapply(digit_runs, function(v)
      c(v, rep(NA_real_, maxk - length(v))))) else
    matrix(NA_real_, nrow = n, ncol = 1)
  tie_key <- function(v) {
    args <- c(lapply(seq_len(ncol(num_key)), function(k) num_key[v, k]),
              list(base_name[v]))
    v[do.call(order, args)]
  }

  order_idx <- integer(0)
  placed <- rep(FALSE, n)
  ready <- tie_key(which(indeg == 0))
  while (length(ready) > 0) {
    node <- ready[[1]]; ready <- ready[-1]
    order_idx <- c(order_idx, node); placed[node] <- TRUE
    newly <- integer(0)
    for (i in after[[node]]) {
      indeg[i] <- indeg[i] - 1L
      if (indeg[i] == 0L) newly <- c(newly, i)
    }
    if (length(newly)) ready <- tie_key(c(ready, newly))
  }
  cycle_nodes <- which(!placed)

  # order_basis per file: `dependency` when it had an incoming edge (a real data
  # or source() dependency decided its position); else `numeric` when its name
  # carries digits that fed the ordering; else `none` (nothing distinguished it).
  had_edge <- vapply(before, function(x) length(x) > 0, logical(1))
  any_dependency <- any(had_edge)
  basis <- ifelse(had_edge, "dependency",
                  ifelse(has_num, "numeric", "none"))

  ord <- rep(NA_integer_, n)
  ord[order_idx] <- seq_along(order_idx)

  depends_on <- vapply(seq_len(n), function(i)
    paste(fname[before[[i]]], collapse = ", "), character(1))

  out <- data.frame(file_name = fname, order = ord,
                    depends_on = depends_on, order_basis = basis)
  attr(out, "cycle") <- fname[cycle_nodes]
  # Ambiguous when more than one file exists but nothing (no dependency edge and
  # no numbering in any filename) distinguishes their order.
  attr(out, "ambiguous") <- n > 1 && !any_dependency && !any(has_num)
  # source() edges resolved only after normalising both basenames (see above)
  # — a data frame of `from`/`to` file_name pairs, empty (0-row) when every
  # source() reference matched exactly. Distinct from an exact match so a
  # caller can flag it as lower-confidence, per issue #392.
  attr(out, "fuzzy_sources") <- if (length(fuzzy_sources))
    data.frame(from = vapply(fuzzy_sources, `[[`, character(1), 1),
               to = vapply(fuzzy_sources, `[[`, character(1), 2)) else
    data.frame(from = character(0), to = character(0))
  # Every source() edge, exact and fuzzy: `from` is the sourced file, `to` the
  # file that sources it. The module uses it to run a sourced script only
  # inside the script that sources it (see .repro_run_by_source()).
  attr(out, "source_edges") <- if (length(source_edges))
    data.frame(from = vapply(source_edges, `[[`, character(1), 1),
               to   = vapply(source_edges, `[[`, character(1), 2)) else
    data.frame(from = character(0), to = character(0))
  out
}

# Which of several same-named files `cand` a source() reference in script `from`
# names (see .repro_path_named()).
.repro_sourced_file <- function(cand, ref, paths, from) {
  cand[.repro_path_named(paths[cand], ref, paths[from])]
}

#' Which scripts run inside another script, through `source()`
#'
#' When `main.R` loads its packages and then runs `a.R` with `source()`, `a.R`
#' only works inside `main.R`: run on its own, in a fresh R process, it lacks
#' the packages and objects `main.R` set up first (the most common symptom is
#' `could not find function "%>%"`). Such a script is therefore not run on its
#' own; it runs as part of the script that sources it.
#'
#' A script counts as run through `source()` only when a chain of `source()`
#' calls leads to it from a script that IS run on its own (it parses, its
#' inputs are available, and nothing sources it). So two scripts that source
#' each other, or a script sourced only by a script that cannot run, are still
#' run on their own, as before.
#'
#' @param order_tbl [repro_run_order()] output (its `"source_edges"` attribute)
#' @param can_run named logical (by file_name): whether each script parses and
#'   has its inputs, i.e. would be run at all
#'
#' @returns a named list: for each script run through `source()`, the
#'   script(s) that source it. Empty when there are none.
#' @keywords internal
.repro_run_by_source <- function(order_tbl, can_run) {
  edges <- attr(order_tbl, "source_edges")
  if (is.null(edges) || !nrow(edges)) return(list())
  edges <- edges[edges$from != edges$to, , drop = FALSE]
  sourced <- unique(edges$from)
  # Start from the scripts that run on their own and follow source() calls
  # down: everything reached runs inside one of them.
  reached <- character(0)
  frontier <- setdiff(names(can_run)[can_run], sourced)
  while (length(frontier)) {
    nxt <- setdiff(edges$from[edges$to %in% frontier], reached)
    # A sourced script that does not parse, or lacks its inputs, keeps that
    # outcome of its own rather than being hidden inside the sourcing script.
    nxt <- nxt[nxt %in% names(can_run)[can_run]]
    reached <- c(reached, nxt)
    frontier <- nxt
  }
  out <- lapply(reached, function(f)
    unique(edges$to[edges$from == f & (edges$to %in% c(reached, names(can_run)[can_run]))]))
  stats::setNames(out, reached)
}

# Packages a script attaches itself (library(), require(), pacman::p_load()),
# in the order it attaches them -- not packages it only uses with `pkg::`.
.repro_attached_pkgs <- function(code_text) {
  libs <- tryCatch(code_library_names(code_text, "R"), error = function(e) NULL)
  if (is.null(libs) || !nrow(libs)) return(character(0))
  unique(libs$package[libs$source != "namespace"])
}

# Packages that export `%>%`, for when the package cannot be checked because
# it is not installed on this computer (a Docker run installs packages in the
# container only). "tidyverse" itself does not export it, but attaches dplyr,
# which does.
.repro_pipe_pkgs <- c("magrittr", "dplyr", "tidyr", "purrr", "stringr",
                      "tibble", "tidyverse")

#' Which `library()` calls to add for a missing function
#'
#' The module's corrective re-run calls this for a script that failed with
#' `could not find function "X"` when no script of the paper defines `X`. In
#' order:
#'
#' 1. When the paper's OTHER scripts attach a package that provides `X`, all
#'    the packages those scripts attach are returned, in the order they attach
#'    them. Such a script was written to run after them, in the same session
#'    (typically with `library(tidyverse)` in a script that runs first), and
#'    usually needs more than the one function that failed first: loading
#'    only magrittr for `%>%` would make the script fail one line later, on
#'    the first dplyr function.
#' 2. Otherwise, the one package among `candidates` that exports `X`
#'    ([.repro_find_export_pkg()]), as before.
#' 3. Otherwise, for `%>%` when no script of the paper attaches a package that
#'    provides it, `"magrittr"`.
#'
#' A package provides `X` when it is installed here and exports `X`, or, for
#' `%>%`, when it is one of `.repro_pipe_pkgs`, or it is `"tidyverse"`.
#'
#' @param name the missing function name (e.g. `"%>%"`)
#' @param user the file_name of the script that failed
#' @param code_text_list named list of every R script's code text
#' @param candidates candidate packages for step 2 (see the module)
#' @param unavailable packages the run could not install: never attached, as
#'   `library()` of such a package stops the script. In sd2hq_v2 all 23
#'   packages of a project were put in R/data.R, which then stopped on
#'   `library(mixedpower)`, a package from GitHub that was not installed (#648).
#'
#' @returns a character vector of package names to attach (empty when none)
#' @keywords internal
.repro_missing_fn_pkgs <- function(name, user, code_text_list, candidates, unavailable = character(0)) {
  provides <- function(pkg) {
    if (identical(pkg, "tidyverse") ||
        (identical(name, "%>%") && pkg %in% .repro_pipe_pkgs)) return(TRUE)
    if (!requireNamespace(pkg, quietly = TRUE)) return(FALSE)
    name %in% tryCatch(getNamespaceExports(asNamespace(pkg)),
                       error = function(e) character(0))
  }
  own <- .repro_attached_pkgs(code_text_list[[user]] %||% character(0))
  others <- unique(unlist(lapply(setdiff(names(code_text_list), user), function(f)
    .repro_attached_pkgs(code_text_list[[f]])), use.names = FALSE))
  others <- setdiff(others, c(own, unavailable))
  if (length(others) && any(vapply(others, provides, logical(1)))) return(others)

  pkg <- .repro_find_export_pkg(name, setdiff(candidates, unavailable))
  if (!is.na(pkg)) return(pkg)

  if (identical(name, "%>%") &&
      !any(vapply(unique(c(own, others)), provides, logical(1))))
    return("magrittr")
  character(0)
}

# The library() lines to add in a later run (#592): for each script that stopped
# on "could not find function" for a function no other script defines, the
# packages .repro_missing_fn_pkgs() gives that the script did not get yet. The
# corrective run looks only at the first run's errors, so a script that it gave
# library() lines and that then stopped on another missing function was left as
# it was: 22 scripts in 14 papers in the BES run of 0.4.4.27. A named list,
# script -> new packages; empty when there are none.
.repro_more_library_lines <- function(run_results, code_text_list, candidates,
                                      unavailable = character(0), injected = list()) {
  fn_pat <- "could not find function ['\"]([^'\"]+)['\"]"
  rows <- which(run_results$outcome %in% "errored" & grepl(fn_pat, run_results$error %||% "", perl = TRUE))
  if (!length(rows)) return(list())
  defs <- repro_defined_vars(code_text_list)
  out <- list()
  for (i in rows) {
    user <- run_results$file_name[i]
    if (!user %in% names(code_text_list)) next
    v <- sub(paste0(".*", fn_pat, ".*"), "\\1",
             regmatches(run_results$error[i], regexpr(fn_pat, run_results$error[i], perl = TRUE)), perl = TRUE)
    # defined in another script: loading that one first is the corrective run's
    # task, and a package is no answer
    other <- defs$file_name != user
    if (any(vapply(defs$defines[other], function(d) v %in% d, logical(1)))) next
    new <- setdiff(.repro_missing_fn_pkgs(v, user, code_text_list, candidates, unavailable),
                   c(injected[[user]], out[[user]]))
    if (length(new)) out[[user]] <- c(out[[user]], new)
  }
  out
}

# The package an R error says is missing, one per text (NA when none): R's own
# "there is no package called 'B'", insight's "Package `B` required" (performance,
# see, parameters and the rest of the easystats family), rlang's and broom.helpers'
# "The package \"B\" is required", and "The B package needs to be installed"
# (rnaturalearth). A package that another package needs only for one function is
# in neither script's library() calls, so it was never installed (#587).
.repro_missing_pkg_names <- function(txt) {
  pats <- c("there is no package called .([A-Za-z][A-Za-z0-9.]*[A-Za-z0-9])",
            "[Pp]ackage .([A-Za-z][A-Za-z0-9.]*[A-Za-z0-9]). (is )?required",
            "The ([A-Za-z][A-Za-z0-9.]*[A-Za-z0-9]) package needs to be installed")
  out <- rep(NA_character_, length(txt))
  txt <- ifelse(is.na(txt), "", txt)
  for (p in pats) {
    hit <- is.na(out) & grepl(p, txt, perl = TRUE)
    if (any(hit))
      out[hit] <- sub(paste0("(?s).*?", p, ".*"), "\\1", txt[hit], perl = TRUE)
  }
  out
}

# Normalise a basename for FUZZY source()-target matching (repro_run_order()'s
# own use, see issue #392) — lowercase (caller already lowercases, done again
# here so this helper is safe standalone too), strip the extension, strip a
# leading numbering prefix (`01_`, `103 - `, `12.`), and collapse every
# remaining separator (space/dot/underscore/hyphen) so `"001 - data prep.R"`
# and `"103 - Data Prep.R"` normalise to the same key ("dataprep"). Applied
# ONLY to script-to-script source() targets, never to general data-file
# references — see repro_run_order()'s own comment for why (this issue's own
# evidence found fuzzy matching does not generalise to data files).
# @keywords internal
.repro_normalize_basename <- function(b) {
  b <- tolower(tools::file_path_sans_ext(b))
  b <- sub("^[0-9]+[\\s._-]*", "", b, perl = TRUE)
  gsub("[\\s._-]+", "", b, perl = TRUE)
}

#' Extract the files a script reads, writes, and sources
#'
#' A thin wrapper that runs the static reference scans over each code file and
#' returns the per-file read / write / source basenames [repro_run_order()]
#' needs. Reads/writes come from [code_file_refs()] split by call type; sources
#' from a scan for `source()` (R only — see `lang` below). All returned as
#' lowercased basenames.
#'
#' @param code_text_list a named list of code-text character vectors, one per
#'   file (names are the file_names), OR a named list of such lists when
#'   files are in more than one language (see `lang`)
#' @param lang the language each element of `code_text_list` is in: either a
#'   single string applied to every file (default `"R"`), or a named
#'   character vector keyed by file_name for a mixed-language set. Python has
#'   no `source()`-equivalent for reusing a SIBLING analysis script by
#'   relative path (its code-reuse mechanism, `import`, names an installed
#'   module, not a local file run_order must sequence), so `sources` is
#'   always empty for a Python file; `open(..., "w"/"a"/...)` is classified
#'   as a write only when that same line's own mode argument says so (a bare
#'   `open(x)` defaults to Python's own read mode and is otherwise
#'   ambiguous between the two).
#'
#' @returns a data frame with `file_name` and list-columns `reads`, `writes`,
#'   `sources` (each a character vector of basenames).
#' @export
#' @examples
#' code <- list(clean.R = c("d <- read.csv('raw.csv')", "write.csv(d, 'clean.csv')"),
#'              analysis.R = c("source('clean.R')", "d <- read.csv('clean.csv')"))
#' io <- repro_file_io(code)
#' io$reads
#' io$writes
repro_file_io <- function(code_text_list, lang = "R") {
  if (is.null(code_text_list) || length(code_text_list) == 0)
    return(data.frame(file_name = character(0)))

  fname <- names(code_text_list) %||% as.character(seq_along(code_text_list))
  lang_for <- if (length(lang) == 1) stats::setNames(rep(lang, length(fname)), fname)
    else lang[fname]

  # A read call vs a write call, from the call name preceding the quoted path:
  # the same calls code_file_refs() takes as writes (.code_write_regex()), so a
  # file a script downloads is made by it, not read (#648)
  write_fns_for <- list(R = .code_write_regex("R"), Python = .code_write_regex("Python"))
  # open(...) is BOTH a read call (code_file_refs()'s Python branch) and a
  # potential write call, decided only by its own mode argument (see
  # .py_open_writes()).
  src_pat <- "source\\s*\\(\\s*['\"]([^'\"]+)['\"]"

  rows <- lapply(seq_along(code_text_list), function(k) {
    ct <- code_text_list[[k]]
    fn_lang <- lang_for[[k]] %||% "R"
    nc <- code_remove_comments(ct, fn_lang)
    # include_writes = TRUE: outputs must be visible here, because a file one
    # script writes is the input the next script reads. Without them `writes` is
    # always empty and every intermediate looks like a missing input.
    all_refs <- code_file_refs(nc, fn_lang, include_writes = TRUE)
    joined <- paste(nc, collapse = "\n")

    write_fns <- write_fns_for[[fn_lang]] %||% write_fns_for[["R"]]

    # Classify each ref per *occurrence*, not per file: a file can be written on
    # one line and read back on another (a cached intermediate), and it must then
    # count as both. Taking any-write-wins would drop such a file from `reads`.
    ref_base <- tolower(basename(gsub("\\\\", "/", all_refs)))
    is_write <- rep(FALSE, length(all_refs))
    is_read  <- rep(FALSE, length(all_refs))
    # A call over several lines is judged as a whole: its file name on a later
    # line has no call beside it, so `write.csv(x,` then `"out.csv")` counted as a
    # read (#568)
    io_regex <- paste0("\\b(read[._][A-Za-z._0-9]+|import(_list)?|fread|readRDS|load|readLines|",
                       "fromJSON|readtext|vroom|source|read_[A-Za-z_0-9]+|loadtxt|genfromtxt|",
                       "loadmat|open|", sub("^\\\\b\\(", "", sub("\\)\\\\s\\*\\\\\\($", "", write_fns)),
                       ")\\s*\\(")
    open_calls <- .code_open_calls(nc, io_regex)
    units <- c(if (length(open_calls$lines)) nc[-open_calls$lines] else nc, open_calls$calls)
    for (i in seq_along(all_refs)) {
      lines <- grep(all_refs[i], units, fixed = TRUE, value = TRUE)
      w <- grepl(write_fns, lines, perl = TRUE, ignore.case = TRUE)
      if (identical(fn_lang, "Python"))
        w <- w | vapply(lines, .py_open_writes, logical(1), USE.NAMES = FALSE)
      is_write[i] <- any(w)
      is_read[i]  <- any(!w)
    }
    reads  <- ref_base[is_read]
    writes <- ref_base[is_write]

    # source() is R-only (see this function's own roxygen for why Python's
    # import does not play the same role).
    if (identical(fn_lang, "R")) {
      srcs <- regmatches(joined, gregexpr(src_pat, joined, perl = TRUE))[[1]]
      src_refs <- sub(src_pat, "\\1", srcs, perl = TRUE)
      srcs <- tolower(basename(gsub("\\\\", "/", src_refs)))
    } else {
      src_refs <- srcs <- character(0)
    }

    # code_file_refs() lists source() among its "read" calls, so a sourced
    # script leaks into `reads`. A source() is a CODE dependency (handled by the
    # source-edge ordering), not a data input, so drop sourced files from reads —
    # otherwise a present, sourced .R file is later mis-reported as a missing
    # data input.
    reads <- setdiff(reads, srcs)

    data.frame(file_name = fname[k]) |>
      (\(d) { d$reads <- list(unique(reads)); d$writes <- list(unique(writes))
              d$sources <- list(unique(srcs))
              d$source_refs <- list(src_refs[!duplicated(srcs)]); d })()
  })
  dplyr::bind_rows(rows)
}

#' Whether a line of Python opens a file for writing
#'
#' Only the mode argument of an `open()` call counts: the second positional
#' argument, or `mode =`. A mode is a write when it is `w`, `a`, `x` or `r+`,
#' with `b`, `t` or `+`. Any quoted word with a w, a or x in it used to count,
#' so `open(p, encoding = "ascii")` was a write and `open(p, "r+")` was not
#' (U240).
#'
#' @param line one line of Python code, comments removed
#'
#' @returns TRUE when an `open()` call on the line has a write mode
#' @keywords internal
.py_open_writes <- function(line) {
  # the call text is blanked when its mode writes (code_check.R)
  !identical(.code_blank_write_opens(line, "Python",
                                     mode_regex = "^(['\"])(?=[^'\"]*[wax+])[rwaxbt+]+\\1$"),
             line)
}

#' Find the variables each script defines at top level
#'
#' When a script errors with `object 'X' not found`, the fix is usually to run
#' the script that *defines* `X` first. This scans each file for **top-level**
#' variable assignments — `x <- ...`, `x = ...`, `x <<- ...`, and
#' `assign("x", ...)` — so an undefined-variable error can be matched to the file
#' that would supply it (see the module's corrective re-run). Only assignments at
#' the start of a (comment-free) line are taken, which approximates "top level":
#' an assignment indented inside a `function`/`for` body is not a global the next
#' sourced script would see, and taking it would create false ordering edges.
#'
#' @param code_text_list a named list of code-text character vectors, one per
#'   file (names are the file_names)
#'
#' @returns a data frame with `file_name` and a list-column `defines` (character
#'   vector of variable names each file assigns at top level).
#' @export
#' @examples
#' code <- list(prep.R = c("x <- 1", "y <- x + 1"), analysis.R = "print(y)")
#' repro_defined_vars(code)
repro_defined_vars <- function(code_text_list) {
  if (is.null(code_text_list) || length(code_text_list) == 0)
    return(data.frame(file_name = character(0)))
  fname <- names(code_text_list) %||% as.character(seq_along(code_text_list))

  # A top-level assignment: line start (no indentation => not inside a block),
  # a valid R name, then <-, <<-, or = (not ==). Also assign("name", ...).
  assign_pat <- "^([.a-zA-Z][.a-zA-Z0-9_]*)\\s*(<<-|<-|=)(?!=)"
  assign_fn  <- "^\\s*assign\\s*\\(\\s*['\"]([.a-zA-Z][.a-zA-Z0-9_]*)['\"]"

  rows <- lapply(seq_along(code_text_list), function(k) {
    nc <- code_remove_comments(code_text_list[[k]], "R")
    m1 <- regmatches(nc, regexpr(assign_pat, nc, perl = TRUE))
    v1 <- sub(paste0(assign_pat, ".*"), "\\1", m1, perl = TRUE)
    m2 <- regmatches(nc, regexpr(assign_fn, nc, perl = TRUE))
    v2 <- sub(paste0(assign_fn, ".*"), "\\1", m2, perl = TRUE)
    defines <- unique(c(v1[nzchar(v1)], v2[nzchar(v2)]))
    data.frame(file_name = fname[k]) |>
      (\(d) { d$defines <- list(defines); d })()
  })
  dplyr::bind_rows(rows)
}

# A small curated safe-list of extremely common packages worth considering
# for the missing-library() corrective step (see .repro_find_export_pkg()
# and the module's own corrective re-run) even when a paper's OWN declared
# dependencies (repro_dependencies()) do not name them -- these are packages
# whose exported names turn up constantly in scripts that never library()
# them explicitly (a test file run standalone with no library(testthat); a
# %>% pipe with no library(magrittr)/library(dplyr)). Deliberately NOT a
# blind scan of every installed/CRAN package: the companion issue's own
# evidence found a blind scan ambiguous 13.5% of the time (e.g. %>% alone
# matches 69 installed packages) -- this list stays short and high-confidence
# on purpose, and the ambiguity check in .repro_find_export_pkg() still
# applies to it exactly as it does to a paper's own declared dependencies.
.repro_common_pkgs <- function() {
  c("testthat", "magrittr", "dplyr", "tidyr", "ggplot2", "purrr", "tibble",
    "stringr", "readr", "forcats", "data.table", "lubridate", "readxl", "nlme",
    "lme4", "emmeans", "lsmeans", "MASS", "ape", "picante", "shiny", "vegan")
}

#' Find the one installed package (if any) that unambiguously exports a name
#'
#' Used by the module's corrective re-run for a `could not find function "X"`
#' error that no file in the paper's own code defines (the sibling case to
#' [repro_defined_vars()]'s repo-file lookup, for when the missing symbol is a
#' PACKAGE export the author simply forgot to `library()`, not a local
#' variable/function). Deliberately scoped, not a blind search of every
#' installed or CRAN package: only `candidates` (the paper's own declared
#' dependencies plus `.repro_common_pkgs()`'s small curated safe-list) are
#' checked, so an ambiguous common name (`%>%`, `select`, ...) across the
#' package universe at large is never even considered — see this function's
#' caller for why a blind scan is unsafe (a real corpus check found `%>%`
#' alone exported by 69 installed packages).
#'
#' A candidate package that is not installed is silently skipped (not an
#' error): this only ever runs against packages already usable in the current
#' R installation, since `BiocManager`/`remotes`-style live lookups are out of
#' scope for a same-process check like this one.
#'
#' @param name the undefined symbol (e.g. `"test_that"`, `"%>%"`)
#' @param candidates character vector of candidate package names to check
#'   (already scoped by the caller — see above)
#'
#' @returns the single package name that exports `name`, or `NA_character_`
#'   when zero or more than one candidate does (never guessed)
#' @keywords internal
.repro_find_export_pkg <- function(name, candidates) {
  candidates <- unique(candidates[!is.na(candidates) & nzchar(candidates %||% "")])
  if (!length(candidates) || !nzchar(name %||% "")) return(NA_character_)
  hits <- character(0)
  for (pkg in candidates) {
    if (!requireNamespace(pkg, quietly = TRUE)) next   # not installed: skip
    exports <- tryCatch(getNamespaceExports(asNamespace(pkg)),
                        error = function(e) character(0))
    if (name %in% exports) hits <- c(hits, pkg)
  }
  hits <- unique(hits)
  if (length(hits) == 1) hits else NA_character_
}

# File names a script joins to a variable, as lower-case base names: the literal parts
# of paste(x, "field.csv"), paste0(x, "/field.csv") and, in Python, x + "field.csv". The
# whole name is known only when the code runs. A script that does not parse gives none.
.repro_built_names <- function(code_text, lang = "R") {
  if (is.null(code_text) || length(code_text) == 0) return(character(0))
  found <- if (identical(lang, "Python")) {
    nc <- paste(code_remove_comments(code_text, "Python"), collapse = "\n")
    hits <- regmatches(nc, gregexpr("\\+\\s*(['\"])[^'\"\n]+\\1", nc, perl = TRUE))[[1]]
    gsub("^\\+\\s*['\"]|['\"]$", "", hits, perl = TRUE)
  } else {
    walk <- function(e) {
      out <- character(0)
      if (deparse(e[[1]])[1] %in% c("paste", "paste0", "base::paste", "base::paste0")) {
        args <- as.list(e)[-1]
        if (!is.null(names(args))) args <- args[!nzchar(names(args))]
        literal <- vapply(args, is.character, logical(1))
        if (!all(literal)) out <- unlist(args[literal])
      }
      # e[[i]] is tested directly because x[, 1] holds an empty argument, which
      # cannot be passed on to a function of our own
      for (i in seq_along(e)) if (is.call(e[[i]])) out <- c(out, walk(e[[i]]))
      out
    }
    exprs <- tryCatch(parse(text = code_text, keep.source = FALSE), error = function(e) NULL)
    unlist(lapply(Filter(is.call, as.list(exprs)), walk), use.names = FALSE)
  }
  unique(tolower(basename(gsub("\\\\", "/", found %||% character(0)))))
}

# Which rows of a repro_rewrite_paths() table name a file that can be checked before
# the code runs. A name built at run time cannot: the row of a paste() or sprintf() call,
# a name from .repro_built_names() (`built`), a name with a placeholder ({name}.csv,
# %s.pdf), or a piece of one (_field.csv, .png). Such a name is only left out of the
# prediction, and the script is run in any case, so a real file called _data.csv does no
# harm here. A backslash is no such sign, because it separates folders on Windows.
.repro_ref_checkable <- function(d, built = character(0)) {
  is_call <- if ("is_call" %in% names(d)) d$is_call %in% TRUE else rep(FALSE, nrow(d))
  piece <- grepl("^[._]", d$basename) | !grepl(".", d$basename, fixed = TRUE)
  placeholder <- grepl("[%{}$*]|: ", d$ref)
  # a file read from a web address is not one the deposit should hold (#695);
  # a Windows drive written as "C://" is a path, not a web address (#723)
  web <- .is_web_address(d$ref)
  !is_call & !piece & !placeholder & !web & !(tolower(d$basename) %in% built)
}

# The predicted missing files worth reporting. Without a run, all of them. After a run,
# only files the deposit does hold but the code could not use: code_check already lists
# files that are not in the repository, and the run shows what happened to each script.
.repro_inputs_to_report <- function(missing_inputs, execute = FALSE) {
  if (!isTRUE(execute) || nrow(missing_inputs) == 0) return(missing_inputs)
  missing_inputs[missing_inputs$status != "absent" | !is.na(missing_inputs$similar_to), , drop = FALSE]
}

# The predicted missing files that still count after a run: those a script names that
# did not run through. A script that ran without an error did not need its file, as when
# it reads the file only inside if (file.exists()).
.repro_inputs_after_run <- function(missing_inputs, unresolved, file_names, run_results) {
  if (is.null(run_results) || nrow(missing_inputs) == 0) return(missing_inputs)
  ran <- file_names %in% run_results$file_name[
    run_results$outcome %in% c("ran_ok", "run_by_source", "run_by_import")]
  needed <- unlist(unresolved[!ran], use.names = FALSE)
  missing_inputs[missing_inputs$basename %in% needed, , drop = FALSE]
}

# The traffic light before any error in a run is counted. Red is the "code cannot run
# only because size-gated inputs were withheld" story: some inputs missing, and all of
# them size-gated. `clean` says that nothing else in the static check found a problem.
.repro_static_light <- function(missing_inputs, clean) {
  n <- nrow(missing_inputs)
  if (n > 0 && sum(missing_inputs$status == "withheld_size") == n) "red"
  else if (clean && n == 0) "green"
  else "yellow"
}

#' Diagnose why a referenced input file is unavailable
#'
#' When a script reads a file that is not present, the reason matters: a file
#' deliberately withheld because it was too large to download is a different
#' finding from a file simply absent from the repository. This cross-references
#' the referenced basenames against the file plan and the download-skip records
#' `download_repo_files()` attaches, and classifies each unresolved reference.
#'
#' @param refs a character vector of referenced file basenames (unresolved reads)
#' @param plan the `psychds_check` table (file_name + target_path)
#' @param structure_df the `data_check` structure table (file_name +
#'   file_location + file_size)
#' @param skipped optional data frame of size-skipped files (the
#'   `oversize_skipped` / `gated` attributes of [download_repo_files()], with a
#'   `file_name` column)
#'
#' @returns a data frame with `basename`, `status` (one of `in_repo_not_downloaded`,
#'   `withheld_size`, `in_archive` (the file is in the repository only inside
#'   a .zip or .tar, so the code cannot read it as the package is), `absent`),
#'   `detail` (a human-readable reason), and
#'   `similar_to` (a candidate near-match basename from the repository's file
#'   list, or `NA` — only ever set for `absent` rows; see below).
#' @export
#' @examples
#' skipped <- data.frame(file_name = "big.csv", file_size = 200 * 1024 * 1024)
#' repro_missing_inputs(c("missing.csv", "big.csv"), plan = NULL,
#'                      structure_df = NULL, skipped = skipped)
repro_missing_inputs <- function(refs, plan, structure_df, skipped = NULL) {
  refs <- unique(tolower(basename(gsub("\\\\", "/", refs))))
  empty <- data.frame(basename = character(0), status = character(0),
                      detail = character(0), similar_to = character(0))
  if (length(refs) == 0) return(empty)

  struct_base <- if (!is.null(structure_df) && "file_name" %in% names(structure_df))
    tolower(basename(gsub("\\\\", "/", structure_df$file_name))) else character(0)
  skip_base <- if (!is.null(skipped) && "file_name" %in% names(skipped))
    tolower(basename(gsub("\\\\", "/", skipped$file_name))) else character(0)
  # Files listed from inside an archive have its name in front of their path
  # ("data.zip/data/x.csv"); the archive is the path up to it (#520, item 2).
  arch_re <- "^(.*?[^/]+\\.(zip|tar|tgz|tar\\.gz))/.*$"
  struct_path <- if (!is.null(structure_df) && "file_path" %in% names(structure_df))
    gsub("\\\\", "/", structure_df$file_path) else rep(NA_character_, length(struct_base))
  struct_archive <- ifelse(!is.na(struct_path) & grepl(arch_re, struct_path, perl = TRUE),
                           sub(arch_re, "\\1", struct_path, perl = TRUE), NA_character_)

  # A file genuinely absent from the repository is sometimes actually PRESENT
  # under a near-identical name — a typo in the code, or a capitalisation/
  # separator mismatch ("Data.csv" referenced, "data.csv" present) — which is a
  # different (and more actionable) finding than "this file was never shared at
  # all". Tried only for an otherwise-`absent` reference (an exact match already
  # resolved above needs no fallback): first the SAME NAME in another data format
  # (a script asking for `data.csv` when only `data.xlsx` was shared — common
  # when authors describe a conversion in prose but never update the code), then
  # a small EDIT DISTANCE on the full basename (a typo/case/punctuation slip).
  # Never guesses across a large distance — a near-miss is surfaced as a
  # candidate for a human to confirm, not silently treated as a match.
  all_candidates <- unique(struct_base)
  # prepared once for the whole listing, not again for every missing file
  cand_ext <- tolower(tools::file_ext(all_candidates))
  cand_key <- .repro_name_key(all_candidates)
  find_similar <- function(b) {
    if (length(all_candidates) == 0) return(NA_character_)
    ext <- tolower(tools::file_ext(b))
    # The same name in another format counts only between data formats: x.csv
    # and x.html sharing a name is a coincidence.
    key <- .repro_name_key(b)
    stem_hit <- all_candidates[cand_key == key & nzchar(key) &
                                 cand_ext != ext & ext %in% .repro_data_exts &
                                 cand_ext %in% .repro_data_exts]
    if (length(stem_hit) > 0) return(stem_hit[[1]])
    # Small edit distance on the full basename, among files of the same
    # extension. Threshold: at most 3 edits, and never more than a
    # quarter of the reference's own length, so a short name ("x.csv") cannot
    # match something unrelated purely because 3 edits is a large fraction of
    # it — same "do not guess" spirit as the rest of this file.
    max_dist <- min(3L, floor(nchar(b) / 4))
    if (max_dist >= 1L) {
      d <- utils::adist(b, all_candidates)[1, ]
      d[cand_ext != ext] <- Inf
      hit <- which(d <= max_dist)
      if (length(hit) > 0) return(all_candidates[hit[which.min(d[hit])]])
    }
    # One name is the other with a piece added at its start or end, as a file
    # numbered or dated before it was shared: Plants2024.txt for Plants.txt
    # (10.1111/1365-2435.14714), VideoData.csv for FSVideoData.csv
    # (10.1111/1365-2435.14431) (#575, item 11). Same extension, a name of at
    # least four letters or digits, and only the one file with the shortest piece.
    if (nchar(key) < 4) return(NA_character_)
    short <- ifelse(nchar(cand_key) < nchar(key), cand_key, key)
    long <- ifelse(nchar(cand_key) < nchar(key), key, cand_key)
    affix <- cand_ext == ext & nchar(short) >= 4 & cand_key != key &
      (startsWith(long, short) | endsWith(long, short))
    if (!any(affix)) return(NA_character_)
    extra <- abs(nchar(cand_key) - nchar(key))
    best <- which(affix & extra == min(extra[affix]))
    if (length(best) == 1) all_candidates[best] else NA_character_
  }

  rows <- lapply(refs, function(b) {
    if (b %in% skip_base) {
      i <- which(skip_base == b)[1]
      # without a file_size column the size is left out: NULL[i] stopped the
      # function ("argument is of length zero") (U135)
      sz <- if ("file_size" %in% names(skipped))
        suppressWarnings(as.numeric(skipped$file_size[i])) else NA_real_
      mb <- if (is.finite(sz)) sprintf(" (%.0f MB)", sz / (1024 * 1024)) else ""
      return(data.frame(basename = b, status = "withheld_size",
                        detail = sprintf(
                          "referenced file is in the repository but was not downloaded%s: over the size cap",
                          mb), similar_to = NA_character_))
    }
    # in the repository only inside an archive: the code runs on the package
    # as it is, so it cannot read the file before someone unpacks it
    in_arch <- which(struct_base == b)
    if (length(in_arch) && all(!is.na(struct_archive[in_arch]))) {
      return(data.frame(basename = b, status = "in_archive",
                        detail = sprintf("referenced file is only inside %s; unpack it so the code finds it",
                                         paste(unique(struct_archive[in_arch]), collapse = ", ")),
                        similar_to = NA_character_))
    }
    if (b %in% struct_base) {
      i <- which(struct_base == b)[1]
      loc <- if ("file_location" %in% names(structure_df))
        structure_df$file_location[i] else NA_character_
      downloaded <- !is.na(loc) && nzchar(loc) && file.exists(loc %||% "")
      if (!downloaded)
        return(data.frame(basename = b, status = "in_repo_not_downloaded",
                          detail = "referenced file is listed in the repository but was not downloaded",
                          similar_to = NA_character_))
      # Present and downloaded — not actually missing; caller filters these out.
      return(data.frame(basename = b, status = "present",
                        detail = "referenced file is available",
                        similar_to = NA_character_))
    }
    similar <- find_similar(b)
    detail <- if (is.na(similar)) "referenced file is not present in the repository"
      else if (tolower(tools::file_ext(similar)) != tolower(tools::file_ext(b)))
        sprintf("the deposit holds %s, the code reads %s", similar, b)
      else sprintf("referenced file is not present in the repository, but a similarly-named file exists: %s",
                   similar)
    data.frame(basename = b, status = "absent", detail = detail,
              similar_to = similar)
  })
  out <- dplyr::bind_rows(rows)
  out[out$status != "present", , drop = FALSE]
}

# What a file is when it is not text, from its first bytes: saved R data
# (save()/saveRDS(), compressed or not), another compressed file, or a file with
# zero bytes in its first 4 KB, which text does not have. NA for text. Authors
# sometimes save data under a name ending in .R: 10.1111/2041-210X.13897's
# bbs-btnw-bundle.R is R data compressed with gzip (#568).
.repro_binary_kind <- function(path) {
  .binary_kind_raw(tryCatch(readBin(path, "raw", 4096L), error = function(e) raw(0)))
}

#' Sniff whether a `.R`/`.Rmd` file that failed to parse is actually R
#'
#' A parse failure ([code_parse_r()], via `code_check`'s `parse_error`) is
#' usually a genuine defect in the paper's code — but occasionally the file
#' was never R source at all (a serialized JSON/HTML widget export saved with
#' a `.R` extension) or is a well-known non-R DSL (a JAGS/BUGS model
#' definition, see [.repro_is_jags_model()]). Reporting either of those as
#' "failed to parse" reads identically to a real syntax error in real
#' analysis code, giving a reader no way to tell "the author has a bug" from
#' "this file was never R to begin with".
#'
#' Deliberately conservative: only the UNAMBIGUOUS cases are flagged (a JSON
#' object/array spanning essentially the whole file, or a clear HTML/XML
#' doctype/tag at the very start) — checked on the RAW text, not something
#' `code_parse_r()` already tried to parse as R, so this never depends on
#' *why* the parse failed. Anything else (including a real, if unusual, R
#' script) is left alone and reported as a genuine parse failure, same as
#' before this existed.
#'
#' @param code_text the file's raw text (character vector, one element per
#'   line, as read by `code_read()`/`code_extract_r()`)
#'
#' @returns `NA_character_` when nothing matches (treat as a genuine parse
#'   failure), else one of `"JSON"`, `"HTML"`, `"XML"` naming what was
#'   detected
#' @keywords internal
.repro_content_sniff <- function(code_text) {
  if (is.null(code_text) || !length(code_text)) return(NA_character_)
  txt <- trimws(paste(code_text, collapse = "\n"))
  if (!nzchar(txt)) return(NA_character_)

  # HTML/XML: an unambiguous doctype/root-tag marker at the very start (after
  # stripping leading whitespace) — real R code never legitimately starts
  # this way (a `<` at the very start of a file, before any comment or
  # assignment, is not valid R syntax either).
  if (grepl("^<!DOCTYPE\\s+html", txt, ignore.case = TRUE, perl = TRUE)) return("HTML")
  if (grepl("^<html\\b", txt, ignore.case = TRUE, perl = TRUE)) return("HTML")
  if (grepl("^<\\?xml\\b", txt, ignore.case = TRUE, perl = TRUE)) return("XML")

  # JSON: the file starts with `{` or `[` AND the matching close (found by a
  # simple bracket-depth scan, respecting quotes) is at or near the very end
  # of the file — "spans essentially the whole file", not merely a `{` that
  # opens an R block at the top of an otherwise-real script (e.g. a script
  # that starts with `{ x <- 1; ... }` -- rare, but real R). Requiring the
  # closing bracket to land in roughly the last 1% of the text (or the last
  # 5 characters, whichever is larger) is what keeps this conservative.
  first_ch <- substr(txt, 1, 1)
  if (first_ch %in% c("{", "[")) {
    close_ch <- if (first_ch == "{") "}" else "]"
    # Characters split once: this walks a WHOLE file, and substr(txt, i, i)
    # made it quadratic in the file's length (#481).
    chars <- strsplit(txt, "", fixed = TRUE)[[1]]
    n <- length(chars)
    depth <- 0L; i <- 1L; in_str <- NA_character_; end <- NA_integer_
    while (i <= n) {
      ch <- chars[i]
      if (!is.na(in_str)) {
        if (ch == "\\") i <- i + 1L
        else if (ch == in_str) in_str <- NA_character_
      } else if (ch %in% c('"')) in_str <- ch   # JSON strings are double-quoted only
      else if (ch == first_ch) depth <- depth + 1L
      else if (ch == close_ch) { depth <- depth - 1L; if (depth == 0L) { end <- i; break } }
      i <- i + 1L
    }
    if (!is.na(end)) {
      tail_len <- n - end
      # A trailing `# roxygen`-style comment or blank lines after the closing
      # bracket would still be "essentially the whole file"; anything with
      # substantial trailing content is left alone (more likely a real R
      # block followed by more R code).
      if (tail_len <= max(5L, ceiling(n * 0.01))) return("JSON")
    }
  }
  NA_character_
}

#' Recognise a JAGS/BUGS model-definition file
#'
#' A JAGS/BUGS model (`model { ... }`) is written in JAGS's own modelling
#' language, not R, and is meant to be passed as a text file to
#' `rjags::jags.model()`/`R2jags::jags()`/`runjags::run.jags()`, never parsed
#' as R directly — authors frequently save one with a `.R` extension, which
#' then fails [code_parse_r()] and reads identically to a genuine broken R
#' script. Matched via three signals, any one of which is treated as
#' sufficient (the third — an actual calling reference from the paper's own
#' code — is the strongest, since it confirms the paper's own code treats
#' this file as a JAGS model rather than something to run directly):
#'
#' 1. the file's first non-comment, non-blank content is the token `model`
#'    followed by `{`, also on the next line, or a `data { ... }` block with a
#'    `model` block after it;
#' 2. its path contains a component named `jags_script`/`bugs_script`/
#'    `jags_model` (case-insensitive);
#' 3. it is referenced elsewhere in the SAME paper's own R code as the
#'    `file=`/first argument to `rjags::jags.model()`, `R2jags::jags()`, or
#'    `runjags::run.jags()`.
#'
#' @param code_text the file's raw text (character vector, one element per
#'   line)
#' @param file_name the file's own name/path (checked for a `jags_script`/
#'   `bugs_script`/`jags_model` path component)
#' @param other_code_text optional list of OTHER files' code text (e.g. the
#'   paper's other R files) to scan for a `jags.model()`/`jags()`/`run.jags()`
#'   call naming this file — `NULL` skips this (strongest) signal
#'
#' @returns `TRUE` when any signal matches, else `FALSE`
#' @keywords internal
.repro_is_jags_model <- function(code_text, file_name = "", other_code_text = NULL) {
  if (!is.null(code_text) && length(code_text)) {
    nc <- code_remove_comments(code_text, "R")
    nc <- nc[nzchar(trimws(nc))]
    if (length(nc)) {
      start <- paste(utils::head(nc, 2), collapse = " ")
      if (grepl("^\\s*model\\s*\\{", start, perl = TRUE)) return(TRUE)
      if (grepl("^\\s*data\\s*\\{", start, perl = TRUE) &&
          any(grepl("^\\s*model\\s*(\\{|$)", nc, perl = TRUE))) return(TRUE)
    }
  }
  if (nzchar(file_name %||% "") &&
      grepl("(^|[/\\\\])(jags_script|bugs_script|jags_model)([/\\\\]|$)",
           file_name, ignore.case = TRUE, perl = TRUE)) return(TRUE)

  if (!is.null(other_code_text) && length(other_code_text)) {
    fn_base <- basename(gsub("\\\\", "/", file_name %||% ""))
    call_pat <- paste0(
      "\\b(rjags::jags\\.model|jags\\.model|R2jags::jags|runjags::run\\.jags|run\\.jags)",
      "\\s*\\(\\s*(?:file\\s*=\\s*)?['\"]([^'\"]+)['\"]")
    for (ct in other_code_text) {
      if (is.null(ct) || !length(ct)) next
      joined <- paste(code_remove_comments(ct, "R"), collapse = "\n")
      m <- regmatches(joined, gregexpr(call_pat, joined, perl = TRUE))[[1]]
      if (!length(m)) next
      refs <- sub(paste0(".*", call_pat), "\\2", m, perl = TRUE)
      if (nzchar(fn_base) && fn_base %in% basename(gsub("\\\\", "/", refs)))
        return(TRUE)
    }
  }
  FALSE
}

# The functions an R file defines, when defining things is all it does: apart from
# functions, only library() calls, constants and the like. Empty otherwise, also for
# a file that does not parse. Such a file is not an analysis: run on its own it
# "succeeds" without doing anything. A function counts when a script uses it (#568).
.repro_function_names <- function(code_text) {
  ex <- tryCatch(parse(text = code_text, keep.source = FALSE), error = function(e) NULL)
  if (is.null(ex) || !length(ex)) return(character(0))
  literal <- function(x) is.atomic(x) || (is.call(x) && identical(x[[1]], as.name("c")) &&
                                            all(vapply(.repro_call_parts(x)[-1], literal, logical(1))))
  setup <- c("library", "require", "requireNamespace", "suppressPackageStartupMessages",
             "setGeneric", "setMethod", "setClass", "setValidity", "setRefClass")
  defs <- character(0)
  for (e in ex) {
    if (is.atomic(e)) next
    if (!is.call(e)) return(character(0))
    if (identical(deparse(e[[1]])[1], "utils::globalVariables")) next
    if (!is.name(e[[1]])) return(character(0))
    f <- as.character(e[[1]])
    if (f %in% setup) next
    if (!f %in% c("<-", "=", "<<-") || length(e) != 3 ||
        !(is.name(e[[2]]) || is.character(e[[2]]))) return(character(0))
    v <- e[[3]]
    if (is.call(v) && identical(v[[1]], as.name("function"))) defs <- c(defs, as.character(e[[2]]))
    else if (!literal(v)) return(character(0))
  }
  defs
}

# The scripts that use a file's functions: calling one by name, or sourcing the file.
.repro_function_users <- function(fn, functions, code_text_list, sources = list()) {
  others <- setdiff(names(code_text_list), fn)
  if (!length(functions) || !length(others)) return(character(0))
  # every special character is escaped, not only the dot: a function defined
  # in quotes or backticks ("[.myclass", `%||%`) made the pattern invalid or
  # match any "(" after a space
  called <- paste0("(^|[^A-Za-z0-9._])(", paste(.regex_escape(functions), collapse = "|"), ")\\s*\\(")
  base <- tolower(basename(gsub("\\\\", "/", fn)))
  others[vapply(others, function(o) {
    base %in% sources[[o]] ||
      any(grepl(called, iconv(code_text_list[[o]], "", "UTF-8", sub = ""), perl = TRUE))
  }, logical(1))]
}

# A package's own tests: run on their own, they test whether the package is
# installed, not whether the paper's analysis reproduces.
.repro_is_r_test <- function(paths) {
  grepl("(^|/)tests/testthat(/|\\.[Rr]$)", gsub("\\\\", "/", paths))
}

# The same for Python, and the file that installs a package. A name alone is not
# enough: model_test.py and predict_test.py can be analyses.
.repro_is_py_test <- function(path, code_text) {
  path <- tolower(gsub("\\\\", "/", path))
  base <- basename(path)
  if (!grepl("\\.py$", base)) return(FALSE)
  if (base == "conftest.py") return(TRUE)
  has <- function(pat) any(grepl(pat, code_text, perl = TRUE, useBytes = TRUE))
  if (base == "setup.py")
    return(has("^\\s*(import|from)\\s+(setuptools|distutils)\\b") && has("\\bsetup\\s*\\("))
  in_tests <- grepl("(^|/)tests?/", path)
  named <- grepl("^test_.*\\.py$|_test\\.py$|^tests?\\.py$", base)
  ((named || in_tests) && has("^\\s*(import|from)\\s+(pytest|unittest|nose|django\\.test)\\b")) ||
    (in_tests && has("^\\s*def\\s+test_"))
}

# The report's section on files that are not run on their own; NULL when none.
# `why` gives, for a file that is not part of the analysis, the sentence of
# .repro_software_kind() (NA for a package's tests and setup.py).
.repro_not_run_report <- function(file_names, kinds, used_by = NULL, why = NULL, read_msg = NULL) {
  fn <- kinds %in% "defines_functions"
  ts <- kinds %in% "not_analysis"
  nr <- kinds %in% "not_read"   # #620
  em <- kinds %in% "empty"
  if (!any(fn) && !any(ts) && !any(nr) && !any(em)) return(NULL)
  used <- if (is.null(used_by)) rep(NA_character_, length(kinds)) else used_by
  c("#### Files not run on their own",
    if (any(nr)) sprintf(
      paste0("%d file%s could not be read, so %s not run and %s to be checked again: ",
             "this may be a problem of the computer that ran the check, not of the %s."),
      sum(nr), plural(sum(nr)), plural(sum(nr), "it was", "they were"),
      plural(sum(nr), "needs", "need"), plural(sum(nr), "file", "files")),
    if (any(nr)) scroll_table(data.frame(
      File = file_names[nr],
      Why = if (is.null(read_msg)) "" else read_msg[nr],
      check.names = FALSE), maxrows = 10),
    if (any(em)) sprintf(
      "%d file%s %s empty, so there is nothing to run, and %s not counted as %s: %s.",
      sum(em), plural(sum(em)), plural(sum(em), "is", "are"), plural(sum(em), "it is", "they are"),
      plural(sum(em), "a script", "scripts"), paste(file_names[em], collapse = ", ")),
    if (any(fn)) sprintf(
      paste0("%d file%s only define%s functions, so running %s on %s own says nothing: a ",
             "function counts when a script uses it. These files are not counted as scripts. ",
             "%d %s used by no script in the deposit."),
      sum(fn), plural(sum(fn)), plural(sum(fn), "s", ""), plural(sum(fn), "it", "them"),
      plural(sum(fn), "its", "their"), sum(is.na(used[fn])), plural(sum(is.na(used[fn])), "is", "are")),
    if (any(fn)) scroll_table(data.frame(
      File = file_names[fn],
      `Used by` = ifelse(is.na(used[fn]), "no script", used[fn]),
      check.names = FALSE), maxrows = 10),
    if (any(ts)) sprintf(
      paste0("%d file%s %s not part of the analysis but of software (a package, its tests or ",
             "documentation, a tool, a web application), so %s not run or counted as scripts."),
      sum(ts), plural(sum(ts)), plural(sum(ts), "is", "are"), plural(sum(ts), "it was", "they were")),
    if (any(ts)) scroll_table(data.frame(
      File = file_names[ts],
      Why = .repro_not_analysis_why(if (is.null(why)) rep(NA_character_, sum(ts)) else why[ts]),
      check.names = FALSE), maxrows = 10))
}

# ─────────────────────────────────────────────────────────────────────────────
# EXECUTION helpers (the `execute = TRUE` phase). Everything below actually runs
# downloaded code, so it is reached only when the caller explicitly opts in via
# reproducibility_check(execute = TRUE). Each script runs in an isolated
# subprocess (callr) so a crash cannot take down the R session; note this
# isolates crashes, NOT the filesystem or network — running untrusted code is a
# deliberate, gated action. The layout is materialised into a throwaway temp dir
# so the real psychds output and the download cache are never touched.
# ─────────────────────────────────────────────────────────────────────────────

# The file on disk behind each row of a plan, or NA when it has none.
#
# A plan that names each row's own source file (the package layout, see
# .repro_package_plan()) is used as it is. A plan made by psychds_file_plan()
# has one row per row of structure_df, in the same order, so row i's file is
# structure row i's. Only a plan that is neither (filtered, or built by hand)
# is looked up by file name, then by base name. The name lookup alone took
# the first file of that name: the demographics.csv of several OSF components
# all got the first component's content, and in repro_rewrite_paths() they
# then had the same content hash and were taken for copies of one file.
.repro_plan_sources <- function(plan, structure_df) {
  n <- nrow(plan)
  out <- rep(NA_character_, n)
  if (!n) return(out)
  exists_ <- function(p) !is.na(p) & nzchar(p %||% "") & file.exists(p %||% "")

  own <- if ("source" %in% names(plan)) plan$source else rep(NA_character_, n)
  has_own <- exists_(own)
  out[has_own] <- own[has_own]

  if (is.null(structure_df) ||
      !all(c("file_name", "file_location") %in% names(structure_df)))
    return(out)

  # psychds_file_plan() gives a row without a file name its path's base name
  s_name <- structure_df$file_name
  no_name <- is.na(s_name) | !nzchar(s_name)
  s_name[no_name] <- basename(structure_df$file_path %||% rep(NA_character_, nrow(structure_df)))[no_name]
  aligned <- nrow(structure_df) == n &&
    identical(as.character(plan$file_name), as.character(s_name))

  if (aligned) {
    loc <- structure_df$file_location
    use <- !has_own & exists_(loc)
    out[use] <- loc[use]
    return(out)
  }

  loc_lookup <- stats::setNames(structure_df$file_location, structure_df$file_name)
  # basename index, for when plan file_name and structure file_name differ by dir
  loc_base <- stats::setNames(loc_lookup, tolower(basename(names(loc_lookup))))
  for (i in which(!has_own)) {
    fn <- plan$file_name[i]
    if (is.na(fn)) next
    if (fn %in% names(loc_lookup) && exists_(loc_lookup[[fn]])) {
      out[i] <- loc_lookup[[fn]]; next
    }
    b <- tolower(basename(fn))
    if (b %in% names(loc_base) && exists_(loc_base[[b]])) out[i] <- loc_base[[b]]
  }
  out
}

#' Copy a paper's files into a throwaway directory, as a plan places them
#'
#' The execute phase runs the paper's code in the repository as the authors
#' organised it ([.repro_package_plan()]: every file at its own path), but the
#' module has only the *plan* (file → `target_path`) and the
#' current on-disk location of each source file (`data_check`'s `structure`).
#' This builds the tree the plan describes inside a fresh temp directory: for
#' each planned file with a real target and an available source copy, the source
#' is copied to `<root>/<target_path>`. Nothing outside `root` is written, and
#' `root` is the caller's to delete.
#'
#' @param plan the `psychds_check` table (`file_name`, `target_path`), or the
#'   package layout's plan ([.repro_package_plan()]), whose `source` column
#'   names each row's own file
#' @param structure_df the `data_check` structure table (`file_name`,
#'   `file_location`)
#' @param root the temp directory to build into (created if absent)
#' @param deadline a clock time (`POSIXct`) after which no further file is
#'   copied; its folder is still made, and its row has `ok = FALSE`. `NULL` (the
#'   default) copies every file.
#'
#' @returns `root`, invisibly, with attribute `"materialised"`: a data frame of
#'   `target_path` / `source` / `ok` (whether the copy succeeded) rows, and
#'   attribute `"not_copied_time"`: the number of files not copied because
#'   `deadline` had passed.
#' @export
#' @examples
#' src <- tempfile(fileext = ".csv")
#' writeLines(c("a,b", "1,2"), src)
#' plan <- data.frame(file_name = "x.csv", target_path = "data/x.csv")
#' structure_df <- data.frame(file_name = "x.csv", file_location = src)
#' root <- file.path(tempdir(), "layout_demo")
#' repro_materialize_layout(plan, structure_df, root)
#' list.files(root, recursive = TRUE)
repro_materialize_layout <- function(plan, structure_df, root, deadline = NULL) {
  dir.create(root, recursive = TRUE, showWarnings = FALSE)
  # A flat folder every write call is redirected into (see
  # .repro_redirect_writes(), applied in repro_write_scripts()) — created
  # UNCONDITIONALLY, before the no-plan early return below, since a script can
  # write output even for a paper with no psychds_check plan at all (no data
  # files to lay out, but still code that writes a results file).
  dir.create(file.path(root, "output"), recursive = TRUE, showWarnings = FALSE)
  done <- data.frame(target_path = character(0), source = character(0),
                     ok = logical(0))
  if (is.null(plan) || nrow(plan) == 0 ||
      !all(c("file_name", "target_path") %in% names(plan)))
    return(invisible(structure(root, materialised = done)))

  # Each row's own source file (see .repro_plan_sources()): looked up by name,
  # the 20 log.csv files of 20 scan folders all got the first one's content.
  sources <- .repro_plan_sources(plan, structure_df)
  # A Git LFS pointer in place of the file, as GitHub's archives hold for files
  # kept in LFS: the copy of the same name and of the size the pointer states,
  # elsewhere in the deposit, is used instead. In 10.1111/1365-2664.14751 the
  # GitHub archive had pointers for the .RDS files, the Zenodo copy the files,
  # and five scripts stopped with "unknown input format" (#568).
  lfs <- .repro_lfs_swaps(sources)
  is_ptr <- sources %in% lfs$pointer
  if (any(is_ptr)) sources[is_ptr] <- lfs$file[match(sources[is_ptr], lfs$pointer)]

  has_target <- !is.na(plan$target_path) & nzchar(plan$target_path %||% "")
  # files not copied because `deadline` had passed: copying 10,658 files took
  # 16 minutes on the metacheck server, past its limit for the code
  late <- 0L
  too_late <- function() {
    if (is.null(deadline) || Sys.time() <= deadline) return(FALSE)
    late <<- late + 1L
    TRUE
  }
  rows <- lapply(which(has_target), function(i) {
    tgt <- plan$target_path[i]
    src <- sources[i]
    # The folder is made also when its file cannot be copied: a script can
    # write into a folder of the deposit that holds only a placeholder, as
    # data/raw/.dummy in pgcorpus/gutenberg (10.1002/pan3.10256), where the
    # empty placeholders had no source and their folders were not made (#575, item 5)
    # a target that leaves `root` is not written, with or without a source
    if (grepl("(^|/)\\.\\.(/|$)", gsub("\\\\", "/", tgt)))
      return(data.frame(target_path = tgt, source = src, ok = FALSE))
    dest <- file.path(root, .portable_path(tgt))
    if (is.na(src)) {
      dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
      return(data.frame(target_path = tgt, source = NA_character_, ok = FALSE))
    }
    dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
    if (too_late()) return(data.frame(target_path = tgt, source = src, ok = FALSE))
    ok <- isTRUE(file.copy(src, dest, overwrite = TRUE))
    # The copy is the code's to change: in the Docker sandbox the code runs
    # as another user, and a script that saves over a file the package holds
    # (raw_data/fig9/histogramroi_counts_matrix.npy, written by the author's
    # own run) failed with "Permission denied".
    if (ok) Sys.chmod(dest, "0666", use_umask = FALSE)
    data.frame(target_path = tgt, source = src, ok = ok)
  })

  # A converted tabular row (psychds_check's `convert`/`original_target`
  # columns — see R/data_check_helpers.R and repro_rewrite_paths()'s own
  # roxygen) ALSO needs its untouched ORIGINAL copied in, not just the
  # `_data.csv` re-export above: repro_rewrite_paths() rewrites a script's
  # read_dta()/read_sav()/read_excel() call to `original_target` specifically
  # BECAUSE that reader needs the real file, not the CSV. Without this, the
  # rewrite correctly names the right path, but nothing ever puts a file there
  # — confirmed directly against a real paper (a read_dta("math.dta") call,
  # correctly rewritten to "data/math.dta" (original_target keeps the file's
  # own real basename — see psychds_check.R's same_dir_real_name()), still
  # failed at execute time with "'data/math.dta' does not exist", because only
  # the target_path loop above had ever populated the sandbox).
  if ("original_target" %in% names(plan)) {
    has_orig <- !is.na(plan$original_target) & nzchar(plan$original_target %||% "")
    orig_rows <- lapply(which(has_orig), function(i) {
      tgt <- plan$original_target[i]
      src <- sources[i]
      if (grepl("(^|/)\\.\\.(/|$)", gsub("\\\\", "/", tgt)))
        return(data.frame(target_path = tgt, source = src, ok = FALSE))
      if (is.na(src))
        return(data.frame(target_path = tgt, source = NA_character_, ok = FALSE))
      dest <- file.path(root, .portable_path(tgt))
      dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
      if (too_late()) return(data.frame(target_path = tgt, source = src, ok = FALSE))
      ok <- isTRUE(file.copy(src, dest, overwrite = TRUE))
      data.frame(target_path = tgt, source = src, ok = ok)
    })
    if (length(orig_rows)) rows <- c(rows, orig_rows)
  }

  done <- if (length(rows)) dplyr::bind_rows(rows) else done
  # and its folders, so a script can save a new file next to the data
  Sys.chmod(list.dirs(root, recursive = TRUE), "0777", use_umask = FALSE)
  invisible(structure(root, materialised = done, lfs = lfs, not_copied_time = late))
}

# The Git LFS pointers among `sources` (files on disk) and, for each, the file
# of the same name, elsewhere among them, of the size the pointer states. A
# pointer with no such file is left out. Returns a data frame `pointer`, `file`.
# After a run: the scripts that stopped while reading a Git LFS pointer for which
# the deposit has no copy of the file itself (a GitHub archive and a Zenodo copy
# made from it hold only the pointer): in 10.1111/2041-210X.14054 five scripts
# stopped on readRDS() with "unknown input format" (#568). The file was never
# deposited, so the script stopped on a missing file, not on its code. Returns a
# named list: script -> the pointer files it named.
.repro_lfs_stopped <- function(results, root) {
  if (is.null(results) || !nrow(results)) return(list())
  # without the installed packages (in _lib outside Docker), which were all read
  f <- file.path(root, .repro_sandbox_names(root))
  ptr <- unique(basename(f[!is.na(.lfs_pointer_size(f))]))
  if (!length(ptr)) return(list())
  stopped <- which(results$outcome %in% "errored")
  out <- lapply(stopped, function(i) {
    msg <- paste(results$error[i], results$stderr[i])
    ptr[vapply(ptr, function(p) grepl(p, msg, fixed = TRUE), logical(1))]
  })
  names(out) <- results$file_name[stopped]
  out[lengths(out) > 0]
}

# The report's sentence on scripts that stopped on a Git LFS pointer (see
# .repro_lfs_stopped()).
.repro_lfs_stopped_text <- function(lfs_stopped) {
  if (!length(lfs_stopped)) return("")
  n <- length(lfs_stopped)
  files <- unique(unlist(lfs_stopped, use.names = FALSE))
  sprintf(paste0(" **%d %s while reading a file the deposit holds only as a Git LFS pointer**, ",
                 "a small text file that names the file: %s. The file itself was never deposited ",
                 "(a GitHub archive does not include such files), so this is a missing file, not an ",
                 "error in the code: %s. Depositing the files themselves solves this."),
          n, plural(n, "script stopped", "scripts stopped"),
          paste(sprintf("`%s`", files), collapse = ", "),
          paste(sprintf("`%s`", names(lfs_stopped)), collapse = ", "))
}

.repro_lfs_swaps <- function(sources) {
  none <- data.frame(pointer = character(0), file = character(0))
  src <- unique(sources[!is.na(sources) & file.exists(sources %||% "")])
  if (!length(src)) return(none)
  size <- file.size(src)
  # a pointer that states no size has no file to swap in
  stated <- .lfs_pointer_size(src)
  stated[stated %in% -1] <- NA
  names(stated) <- src
  pointers <- src[!is.na(stated)]
  if (!length(pointers)) return(none)
  rows <- lapply(pointers, function(p) {
    same <- src[tolower(basename(src)) == tolower(basename(p)) & size == stated[[p]] & src != p]
    if (length(same)) data.frame(pointer = p, file = same[1]) else NULL
  })
  rows <- Filter(Negate(is.null), rows)
  if (!length(rows)) none else dplyr::bind_rows(rows)
}

#' The package layout's plan: every file in its own place
#'
#' The Psych-DS layout ([psychds_file_plan()]) gives the code only the data
#' files it recognised, renamed and moved into Psych-DS folders, with the
#' code's paths rewritten to match. That suits a study whose scripts read a
#' few tables, but code that reads folders of images or scan files, or imports
#' its own helper modules from a subfolder, then fails for files that are in
#' the package (`raw_data/scan1/img.tif` became `data/img.tif`;
#' `code/utils/helpers.py` became `analysis/helpers.py`, so `from utils import
#' helpers` failed). The package layout copies every file the run has (every
#' file of a local folder) to its own path in the package, so a path that
#' works in the package works in the sandbox; [repro_rewrite_paths()] still
#' rewrites a reference that does not (an absolute path on the author's
#' computer, a file in another folder) to where that file is.
#'
#' @param structure_df the `data_check` structure table (`file_name`,
#'   `file_path`, `file_location`)
#' @returns a plan with `file_name`, `current_path`, `target_path` (the file's
#'   own path in the package) and `source` (its file on disk), one row per
#'   path
#' @keywords internal
.repro_package_plan <- function(structure_df) {
  empty <- data.frame(file_name = character(0), current_path = character(0),
                      target_path = character(0), source = character(0))
  if (is.null(structure_df) || !nrow(structure_df) || !"file_name" %in% names(structure_df))
    return(empty)
  path <- if ("file_path" %in% names(structure_df)) structure_df$file_path else structure_df$file_name
  path[is.na(path) | !nzchar(path)] <- structure_df$file_name[is.na(path) | !nzchar(path)]
  path <- sub("^(\\./|/)+", "", gsub("\\\\", "/", path))
  source <- if ("file_location" %in% names(structure_df)) structure_df$file_location else NA_character_
  plan <- data.frame(file_name = structure_df$file_name, current_path = path,
                     target_path = path, source = source)
  plan <- plan[!is.na(plan$target_path) & nzchar(plan$target_path) &
                 !grepl("(^|/)\\.\\.(/|$)", plan$target_path) &
                 !duplicated(plan$target_path), , drop = FALSE]
  rownames(plan) <- NULL
  plan
}

# Where each file of an archive is once the archive is unpacked where it is, as
# the authors had it on their computer (#648). data_check, code_check and the
# download list a file inside an archive under the archive's path
# ("data/behaviour_data.zip/behaviour_data/p01.json"); copied to the run folder
# like that, the files sat in a folder named after the archive, where no code
# looks. Unpacked as Archive Utility on a Mac does: a zip or tar whose files
# are all in one folder is unpacked beside itself ("data/behaviour_data/p01.json"),
# one with loose files into a folder named after it ("data/behaviour_data/");
# a single compressed file (.gz, .bz2, .xz) beside itself ("x.json.gz" gives
# "x.json"). A path that a file outside archives already has is not taken: that
# file stays, and the archive's copy keeps its path. An archive inside an
# archive is unpacked in turn. Paths are compared without case, as on the
# authors' Windows or Mac computer.
.repro_archive_ext <- "\\.(zip|tar|tgz|tbz2?|txz|tar\\.(gz|bz2|xz)|7z|rar)$"
.repro_compress_ext <- "\\.(gz|bz2|xz)$"
.repro_unpacked_paths <- function(paths) {
  out <- sub("^(\\./|/)+", "", gsub("\\\\", "/", as.character(paths)))
  if (!length(out)) return(character(0))
  is_arch <- function(x) grepl(.repro_archive_ext, x, ignore.case = TRUE) |
    grepl(.repro_compress_ext, x, ignore.case = TRUE)
  # paths outside every archive: never taken by a file from an archive
  plain <- function(p) !vapply(strsplit(p, "/", fixed = TRUE), function(x)
    length(x) > 1 && any(is_arch(sub("\\.contents$", "", x[-length(x)], ignore.case = TRUE))), logical(1))
  taken <- tolower(out[!is.na(out) & plain(out)])
  for (round in 1:5) {
    parts <- strsplit(ifelse(is.na(out), "", out), "/", fixed = TRUE)
    pos <- vapply(parts, function(x) {
      n <- length(x)
      if (n < 2) return(0L)
      k <- which(is_arch(sub("\\.contents$", "", x[-n], ignore.case = TRUE)))
      if (length(k)) k[1] else 0L
    }, integer(1))
    if (!any(pos > 0)) break
    idx <- which(pos > 0)
    prefix <- vapply(idx, function(i) paste(parts[[i]][seq_len(pos[i])], collapse = "/"), "")
    inner <- vapply(idx, function(i) paste(parts[[i]][-seq_len(pos[i])], collapse = "/"), "")
    for (pf in unique(prefix)) {
      m <- which(prefix == pf)
      arch <- sub("\\.contents$", "", basename(pf), ignore.case = TRUE)
      dir <- dirname(pf)
      dir <- if (dir %in% c(".", "")) "" else paste0(dir, "/")
      if (!grepl(.repro_archive_ext, arch, ignore.case = TRUE)) {
        new <- paste0(dir, inner[m])
      } else {
        first <- sub("/.*$", "", inner[m])
        one_folder <- all(grepl("/", inner[m], fixed = TRUE)) && length(unique(tolower(first))) == 1
        new <- if (one_folder) paste0(dir, inner[m]) else
          paste0(dir, sub(.repro_archive_ext, "", arch, ignore.case = TRUE), "/", inner[m])
      }
      free <- !tolower(new) %in% taken
      # a path already taken: the archive's copy goes to a folder of its own
      # beside the archive ("data/x.zip_files/a.csv")
      out[idx[m][free]] <- new[free]
      out[idx[m][!free]] <- paste0(sub("\\.contents$", "", pf, ignore.case = TRUE), "_files/", inner[m][!free])
      taken <- c(taken, tolower(new[free]))
    }
  }
  out
}

# The module's file tables with every file of an archive at its place once the
# archive is unpacked (.repro_unpacked_paths()), decided for data and code
# together, as they share the archives. `file_path` is changed; the deposit's
# own path is kept in `file_path_deposit` for the report. Also returns the
# archives that are on disk (`archives`: file_name, file_path, file_location),
# which go into the run folder at their own path too, so code that unpacks an
# archive itself, or reads a .gz as it is, finds it.
.repro_unpack_archives <- function(structure_df, code_tbl) {
  get_paths <- function(d) {
    if (is.null(d) || !nrow(d)) return(character(0))
    p <- if ("file_path" %in% names(d)) as.character(d$file_path) else as.character(d$file_name)
    p[is.na(p) | !nzchar(p)] <- as.character(d$file_name)[is.na(p) | !nzchar(p)]
    p
  }
  ps <- get_paths(structure_df); pc <- get_paths(code_tbl)
  # the archives on disk
  a <- data.frame(archive_file_path = character(0), archive_file_location = character(0))
  if (!is.null(structure_df) && nrow(structure_df) &&
      all(c("archive_file_path", "archive_file_location") %in% names(structure_df))) {
    a <- unique(structure_df[!is.na(structure_df$archive_file_location) &
                               file.exists(structure_df$archive_file_location %||% "") &
                               !is.na(structure_df$archive_file_path),
                             c("archive_file_path", "archive_file_location"), drop = FALSE])
    a <- a[!duplicated(tolower(a$archive_file_path)), , drop = FALSE]
  }
  # an archive inside another archive is one of that archive's files
  new <- .repro_unpacked_paths(c(ps, pc, a$archive_file_path))
  set <- function(d, nw) {
    if (is.null(d) || !nrow(d)) return(d)
    if (!"file_path_deposit" %in% names(d)) d$file_path_deposit <- d$file_path %||% d$file_name
    d$file_path <- nw
    d
  }
  structure_df <- set(structure_df, new[seq_along(ps)])
  code_tbl <- set(code_tbl, new[length(ps) + seq_along(pc)])
  archives <- data.frame(file_name = basename(a$archive_file_path),
                         file_path = new[length(ps) + length(pc) + seq_len(nrow(a))],
                         file_location = a$archive_file_location)
  list(structure_df = structure_df, code_tbl = code_tbl, archives = archives)
}

# The report's sentence on the zip and tar files the run unpacked because the
# code reads files that are only inside them, while no script unpacks them
# itself: as deposited, the code does not find those files (#648). The code
# reads a file of the archive when it names the file, or the folder the
# archive unpacks to ("behaviour_data/*.json"); it unpacks the archive itself
# when it names the archive. "" when there is no such archive.
.repro_archive_text <- function(structure_df, code_text) {
  if (is.null(structure_df) || !nrow(structure_df) ||
      !all(c("file_path_deposit", "file_path") %in% names(structure_df))) return("")
  dep <- gsub("\\\\", "/", as.character(structure_df$file_path_deposit))
  now <- as.character(structure_df$file_path)
  arch_re <- "^((?:[^/]*/)*?[^/]*?\\.(?:zip|tar|tgz|tbz2?|txz|7z|rar|tar\\.(?:gz|bz2|xz)))(?:\\.contents)?/.*$"
  arch <- ifelse(is.na(dep), NA_character_, sub(arch_re, "\\1", dep, perl = TRUE, ignore.case = TRUE))
  ok <- !is.na(arch) & arch != dep & !is.na(now) & now != dep
  if (!any(ok)) return("")
  txt <- tolower(paste(unlist(code_text), collapse = "\n"))
  if (!nzchar(txt)) return("")
  named <- function(x) any(grepl(paste0("(^|[\"'/\\\\])", .regex_escape(tolower(x)), "([\"'/\\\\]|$)"),
                                 txt, perl = TRUE))
  used <- character(0)
  for (a in unique(arch[ok])) {
    i <- which(ok & arch == a)
    if (grepl(tolower(basename(a)), txt, fixed = TRUE)) next
    top <- dirname(a)
    rel <- if (top %in% c(".", "")) now[i] else substring(now[i], nchar(top) + 2L)
    first <- unique(sub("/.*$", "", rel[grepl("/", rel, fixed = TRUE)]))
    if (any(vapply(c(basename(now[i]), first), named, logical(1)))) used <- c(used, a)
  }
  if (!length(used)) return("")
  sprintf(paste(
    "The code reads files that are only inside %s, and no script unpacks %s. We unpacked %s in",
    "%s folder before the run. So that others can run the code as deposited, start the code with",
    "a line that unpacks %s (such as `unzip(\"%s\")` in R), or upload the files unpacked."),
    paste0("`", used, "`", collapse = ", "), plural(length(used), "it", "them"),
    plural(length(used), "it", "them"), plural(length(used), "its", "their"),
    plural(length(used), "it", "them"), basename(used[1]))
}

# The path rewrites reproducibility_check works out for the scripts of one
# language before a run, and the folder each script runs from: what the module
# does for R and for Python, kept in one place so .repro_rewrite_preview() and
# the tests see exactly what a run would. `code_text_list` is the code per
# script (an R Markdown file's chunks, a notebook's cells), named by file;
# `files` has `file_name` and `file_path` (code_check's table); `plan` and
# `structure_df` as in the module. Returns a list with `io`, `script_paths`,
# `rewrite_list`, `order_tbl`, `script_places`, `run_dirs`, and for R
# `here_roots` and `here_dirs`.
.repro_plan_rewrites <- function(code_text_list, files, plan, structure_df = NULL, lang = "R") {
  n <- length(code_text_list)
  io <- repro_file_io(code_text_list, lang)
  if (identical(lang, "R")) io$file_path <- .repro_order_path(files)
  script_paths <- .repro_script_path(files)
  # each plan file's place on disk, looked up once for all scripts
  plan_sources <- if (n > 0 && !is.null(plan) && nrow(plan) > 0 && !is.null(structure_df) &&
                      all(c("file_name", "target_path") %in% names(plan)) &&
                      all(c("file_name", "file_location") %in% names(structure_df)))
    .repro_plan_sources(plan, structure_df) else NULL
  rewrite_list <- lapply(seq_len(n), function(i)
    repro_rewrite_paths(code_text_list[[i]], files$file_name[i], plan, lang,
                        structure_df = structure_df, script_path = script_paths[i],
                        plan_sources = plan_sources))
  names(rewrite_list) <- files$file_name
  order_tbl <- repro_run_order(io)
  script_places <- .repro_script_places(files)
  # the folder each script runs from
  run_dirs <- .repro_run_folders(script_places, code_text_list, plan, order_tbl, lang)
  here_roots <- here_dirs <- NULL
  if (identical(lang, "R")) {
    # where here() starts for each script (see .repro_here_roots() and the .here
    # marks the module writes with the scripts): a path given to here() counts
    # from there
    here_roots <- .repro_here_roots(code_text_list, run_dirs, plan)
    here_dirs <- vapply(seq_along(run_dirs), function(i)
      .repro_here_start(run_dirs[i], here_roots[i], plan), character(1))
  }
  # a reference that works as written stays as it is
  rewrite_list <- stats::setNames(lapply(seq_along(rewrite_list), function(i)
    .repro_keep_working_refs(rewrite_list[[i]], plan, script_paths[i], run_dirs[i],
                             here_dir = if (is.null(here_dirs)) "." else here_dirs[i])),
    names(rewrite_list))
  # a folder on the authors' computer held in a variable gets the deposit's folder
  if (identical(lang, "R"))
    rewrite_list <- stats::setNames(lapply(seq_along(rewrite_list), function(i)
      .repro_apply_folder_vars(rewrite_list[[i]],
                               .repro_folder_vars(code_text_list[[i]], plan, run_dirs[i],
                                                  rw = rewrite_list[[i]]))), names(rewrite_list))
  # a folder the script lists, where the deposit holds it (#578, item 2)
  rewrite_list <- stats::setNames(lapply(seq_along(rewrite_list), function(i) {
    d <- rewrite_list[[i]]
    lf <- .repro_listed_folders(code_text_list[[i]], plan, run_dirs[i], lang)
    dplyr::bind_rows(d, lf[!lf$ref %in% d$ref, , drop = FALSE])
  }), names(rewrite_list))
  list(io = io, script_paths = script_paths, rewrite_list = rewrite_list, order_tbl = order_tbl,
       script_places = script_places, run_dirs = run_dirs, here_roots = here_roots,
       here_dirs = here_dirs)
}

# What reproducibility_check would run, without running it: each R and Python
# script of the folder `dir` (a deposit) as written and as the module rewrites
# it (paths, setwd(), writes, Windows slashes), from .repro_plan_rewrites() and
# repro_write_scripts(). For tests and for checking a change to the rewrites on
# many deposits. Returns a data frame with `file_name`, `lang`, `run_dir`,
# `original` and `rewritten` (each the code joined by "\n").
.repro_rewrite_preview <- function(dir) {
  dir <- normalizePath(dir, winslash = "/")
  rel <- list.files(dir, recursive = TRUE, all.files = TRUE)
  rel <- rel[!grepl("(^|/)(\\.git|__MACOSX)/", rel)]
  structure_df <- data.frame(file_name = basename(rel), file_path = rel,
                             file_location = file.path(dir, rel))
  plan <- .repro_package_plan(structure_df)
  out <- list()
  for (lang in c("R", "Python")) {
    rx <- if (lang == "R") "\\.(r|rmd|qmd)$" else "\\.(py|ipynb)$"
    k <- grepl(rx, rel, ignore.case = TRUE)
    if (!any(k)) next
    files <- structure_df[k, , drop = FALSE]
    files$file_name <- files$file_path
    code <- lapply(files$file_location, function(p) {
      if (grepl("\\.(rmd|qmd)$", p, ignore.case = TRUE)) code_extract_r(p)
      else if (grepl("\\.ipynb$", p, ignore.case = TRUE)) code_extract_py(p)
      else code_read(p)
    })
    names(code) <- files$file_name
    rp <- .repro_plan_rewrites(code, files, plan, structure_df, lang)
    root <- tempfile("rewrite_preview_")
    on.exit(unlink(root, recursive = TRUE), add = TRUE)
    wt <- suppressMessages(repro_write_scripts(code, rp$rewrite_list, plan, root, lang = lang,
                                               script_paths = rp$script_places, writes_in_place = TRUE,
                                               run_dirs = rp$run_dirs))
    out[[lang]] <- data.frame(
      file_name = wt$file_name, lang = lang, run_dir = rp$run_dirs,
      original = vapply(code[wt$file_name], paste, character(1), collapse = "\n"),
      rewritten = vapply(wt$script_path, function(p) paste(.utf8_lines(readLines(p, warn = FALSE)), collapse = "\n"),
                         character(1)),
      row.names = NULL)
  }
  if (!length(out)) return(data.frame(file_name = character(0), lang = character(0), run_dir = character(0),
                                      original = character(0), rewritten = character(0)))
  dplyr::bind_rows(out)
}

#' Rewrite only the references that cannot work as written
#'
#' Every script runs in the repository as the authors organised it, with every
#' file at its own path, from the folder `.repro_run_folders()` chooses. A
#' reference is then:
#' * left as written when it names a file's path from the top
#'   (`"raw_data/scan1/log.csv"`), also when other files share the name (20
#'   scan folders each with a `log.csv`), and when it is a relative path that
#'   names no file and no file with its name was found, or the file found has a
#'   path that ends in the path as written: the code probably joins it with a
#'   folder of its own (`os.path.join(base, "fig7/x.csv")`), and rewriting it
#'   to the full path gave `processed_data/fig7/processed_data/fig7/x.csv`;
#' * rewritten to the one file with its name elsewhere in the repository when
#'   it names no file as written (`"./data/x.csv"` with the file in
#'   `exploratory/`): the authors moved or left out a folder when they
#'   deposited;
#' * rewritten to the file's path from the top when it names a file relative
#'   to the script's own folder (`source("helpers.R")`,
#'   `"../raw_data/scores.csv"`), since the script does not run from there;
#' * rewritten as [repro_rewrite_paths()] found, by the file's name, when it
#'   is an absolute path (`Z:/Strontium/...` on the author's computer) or
#'   goes up out of the package.
#'
#' A reference left as written is marked `as_written`; it is not counted as
#' rewritten, and not as a missing input, unless it names no file and no file
#' with its name is in the repository. Another exception is a file the
#' package has only inside an archive, read at the path unpacking it would
#' give: as the package is, that path does not exist, so the reference is
#' not found, and the file becomes a missing input (`in_archive` in
#' [repro_missing_inputs()]).
#'
#' @param rw a [repro_rewrite_paths()] result for one script
#' @param plan the package layout's plan ([.repro_package_plan()])
#' @param script_path the script's own path in the package
#' @param run_dir the folder the script runs from, from the top of the package
#'   (see `.repro_run_folders()`); a reference works as written when it names a
#'   file counted from there, and a rewritten path is counted from there too
#' @param here_dir the folder `here()` starts in, from the top of the package
#'   (see `.repro_here_start()`): a path that is the one argument of `here()`
#'   (`in_here`) counts from there, not from `run_dir`
#' @returns `rw` with a logical `as_written` column
#' @keywords internal
.repro_keep_working_refs <- function(rw, plan, script_path = NA_character_, run_dir = ".",
                                     here_dir = ".") {
  rw$as_written <- rep(FALSE, nrow(rw))
  if (!nrow(rw) || is.null(plan) || !nrow(plan)) return(rw)
  is_call <- if ("is_call" %in% names(rw)) rw$is_call %in% TRUE else rep(FALSE, nrow(rw))
  ref <- sub("^(\\./)+", "", gsub("\\\\", "/", rw$ref))
  absolute <- grepl("^([A-Za-z]:/|/|~)", ref)
  # here("data/x.csv") counts from where here() starts: rewritten from the folder
  # the script runs from, here("JohnstoneStrait/dateModPars.csv") became
  # here("../data/dateModPars.csv"), above the top (10.1111/1365-2656.12852; #575, item 6)
  in_here <- if ("in_here" %in% names(rw)) rw$in_here %in% TRUE & !absolute else rep(FALSE, nrow(rw))
  if (is.null(here_dir) || length(here_dir) != 1 || is.na(here_dir)) here_dir <- "."
  dir_of <- ifelse(in_here, here_dir, run_dir)
  # the path from the top, when the reference names a file relative to the
  # script's own folder
  script_dir <- if (length(script_path) == 1 && !is.na(script_path) && nzchar(script_path))
    dirname(gsub("\\\\", "/", script_path)) else "."
  from_script <- vapply(ref, function(r) {
    if (grepl("^([A-Za-z]:/|/|~)", r)) return(NA_character_)
    p <- .repro_norm_rel(if (script_dir %in% c(".", "")) r else file.path(script_dir, r))
    if (!is.na(p) && p %in% plan$target_path) p else NA_character_
  }, character(1), USE.NAMES = FALSE)
  from_run <- vapply(seq_along(ref), function(i) {
    r <- ref[i]
    if (grepl("^([A-Za-z]:/|/|~)", r)) return(NA_character_)
    .repro_norm_rel(if (dir_of[i] %in% c(".", "")) r else file.path(dir_of[i], r))
  }, character(1), USE.NAMES = FALSE)
  in_place <- !is_call & !is.na(from_run) & from_run %in% plan$target_path
  relocate <- !in_place & !is_call & !is.na(from_script)
  up <- grepl("(^|/)\\.\\.(/|$)", ref)
  # a path built by sprintf()/file.path() is kept unless it holds an absolute path
  # ("/" alone is a separator, as in paste(dir, "x.csv", sep = "/"), not a path
  # from the top of the computer: such a call was rewritten as a whole; #648)
  absolute_call <- is_call & grepl("[\"']([A-Za-z]:[/\\\\]|/[^\"'/]|~)", rw$ref, perl = TRUE)
  keep <- in_place | (!relocate & ((is_call & !absolute_call) | (!is_call & !absolute & !up)))
  # a name spelled otherwise than the file's does not work as written
  if ("name_in_deposit" %in% names(rw)) keep <- keep & is.na(rw$name_in_deposit)
  tgt <- if ("target" %in% names(rw)) sub("^(\\./)+", "", gsub("\\\\", "/", rw$target)) else rep(NA_character_, nrow(rw))
  # A path that names no file, while repro_rewrite_paths() found the one file with
  # that name elsewhere in the repository: the authors moved or left out a folder
  # when they deposited (`./data/x.csv` with the file in `exploratory/`), and the
  # path is pointed there (#568). Not when the file's path ends in the path as
  # written: the code then probably joins it to a folder of its own
  # (`os.path.join(base, "fig7/x.csv")`).
  found <- !is.na(tgt) & nzchar(tgt) & rw$matched %in% TRUE & !(rw$ambiguous %in% TRUE)
  # A file at the top named as it is there is no joined path: the authors ran the
  # script from the top, while here it runs from its own folder. In
  # 10.1002/pan3.10310 the data, a deposit of its own, lies at the top, and
  # "./kilimanjaro_..._questionnaire.csv" was kept as written and not found (#568).
  joined <- found & endsWith(tolower(tgt), paste0("/", tolower(ref)))
  # A bare name is not joined as a whole: where it stands in a joining call
  # (file.path(dir, "x.csv")), that place is left as written when the rewrite
  # is applied (.repro_path_piece() in .repro_apply_rewrites()), while the same
  # name read directly elsewhere in the script is still pointed to its file.
  # Kept or rewritten for the whole script, one joined place kept a direct
  # read.csv("x.csv") from being pointed to the file (#648).
  joined <- joined & grepl("/", ref, fixed = TRUE)
  # the one argument of here() is joined to nothing but where here() starts
  joined <- joined & !in_here
  keep <- keep & !(!in_place & !is_call & !absolute & !up & found & !joined)
  # A name several files of the deposit have, none of which the path as written
  # names, is not one that works as written: it was kept, and its mark as
  # ambiguous was taken away, so paths_ambiguous did not count it (#575, item 3).
  keep <- keep & !(!in_place & rw$ambiguous %in% TRUE)
  # a path that names no file, with no file of its name in the repository, stays
  # as written and is a missing input
  absent <- keep & !in_place & !is_call & !(rw$matched %in% TRUE)
  # A file found by name only inside an archive ("data.zip/data/x.csv"),
  # read at the path unpacking the archive would give it ("data/x.csv"): the
  # code runs on the package as it is, where that path does not exist, so the
  # reference is not found, and the file is a missing input (#520, item 2).
  arch_re <- "(^|/)[^/]+\\.(zip|tar|tgz|tar\\.gz)/"
  unpacked <- sub(arch_re, "\\1", tgt)
  in_archive <- keep & !in_place & !is.na(tgt) & grepl(arch_re, tgt) &
    (unpacked == ref | endsWith(unpacked, paste0("/", ref)))
  keep <- keep & !in_archive

  rw$matched[relocate] <- TRUE
  rw$ambiguous[relocate] <- FALSE
  rw$target[relocate] <- from_script[relocate]
  rw$as_written <- keep
  rw$matched[keep] <- TRUE
  rw$ambiguous[keep] <- FALSE
  rw$target[keep] <- rw$ref[keep]
  rw$matched[in_archive] <- FALSE
  rw$target[in_archive] <- NA_character_
  rw$matched[absent] <- FALSE
  # a rewritten path counts from where the script runs, or where here() starts
  moved <- !keep & !is.na(rw$target) & nzchar(rw$target)
  rw$target[moved] <- vapply(which(moved), function(i) .repro_rel_from(rw$target[i], dir_of[i]),
                             character(1))
  rw
}

# The folder here() starts in for a script that runs from `run_dir` (both from the
# top of the package): the folder .repro_here_roots() chose (`here_root`), else the
# nearest folder at or above `run_dir` with a project's mark (.here, .Rproj,
# DESCRIPTION, .git), else the top, which always gets a .here mark.
.repro_here_start <- function(run_dir, here_root, plan) {
  if (length(here_root) == 1 && !is.na(here_root)) return(here_root)
  files <- if (is.null(plan) || !nrow(plan)) character(0) else
    gsub("\\\\", "/", plan$target_path[!is.na(plan$target_path)])
  marked <- unique(tolower(dirname(files[grepl("(^|/)(\\.here|[^/]*\\.rproj|description|\\.git)$",
                                               files, ignore.case = TRUE)])))
  d <- if (length(run_dir) == 1 && !is.na(run_dir) && nzchar(run_dir)) gsub("\\\\", "/", run_dir) else "."
  while (!d %in% c(".", "")) {
    if (tolower(d) %in% marked) return(d)
    d <- dirname(d)
  }
  "."
}

# Every folder that holds a file of `files` (paths with "/"), at any depth.
.repro_folders_of <- function(files) {
  folders <- character(0)
  d <- dirname(files)
  while (length(d <- setdiff(d[d != "."], folders))) {
    folders <- c(folders, d)
    d <- dirname(d)
  }
  folders
}

# Folders on the authors' computer held in a variable (#568): `root <-
# "~/Data_to_publish/"` with `paste0(root, "2_data/")` and `source(paste0(root,
# "/1_scripts/0_FUNCTIONS.R"))` (10.1111/1365-2656.14164), or `dataDir <-
# "~/MGDrivE/Main/SoftwarePaper2"` with `file.path(dataDir, "Data/k.csv")`
# (10.1111/2041-210X.13318). The variable gets the folder of the deposit under
# which the most of the paths pasted to it exist, counted from `run_dir`, the
# folder the script runs from; the pasted pieces are then not rewritten on their
# own (they were, so "/1_scripts/0_FUNCTIONS.R" became "0_FUNCTIONS.R" after the
# author's folder). Only an absolute folder ("C:/...", "/...", "~/...") is
# changed, and only when at least one pasted path exists in the deposit, or a
# pasted file is in the deposit by its name (see below): a piece the script's
# rewrites `rw` point to a file, or without them, a name one file has. Returns a data frame:
# `value` (the folder as written), `target` (its new value), `keep_pieces`
# (whether the pasted pieces keep their own rewrites) and a list-column `pieces`
# (the texts pasted to it, as written).
.repro_folder_vars <- function(code_text, plan, run_dir = ".", rw = NULL) {
  empty <- data.frame(value = character(0), target = character(0), keep_pieces = logical(0))
  empty$pieces <- list()
  if (is.null(plan) || !nrow(plan) || !length(code_text)) return(empty)
  nc <- tryCatch(code_remove_comments(.utf8_lines(code_text), "R"), error = function(e) .utf8_lines(code_text))
  absolute_folder <- function(x) grepl("^([A-Za-z]:[/\\\\]|/|~)", x) & !grepl("\\.[A-Za-z0-9]{1,8}$", x)
  # Every value a variable is given, not only the last: in 10.1111/1365-2435.14620
  # main_address is set four times, to the folder with and without a final "/",
  # and only the last value was rewritten (#578, item 4)
  assigned <- .repro_simple_string_vars(nc, calls = TRUE, all = TRUE)
  assigned <- assigned[absolute_folder(assigned)]
  vars <- assigned[!duplicated(names(assigned), fromLast = TRUE)]
  if (!length(vars)) return(empty)
  # the rows of one variable: each value it is given, with the new folder, and a
  # final "/" where the value has one
  rows_for <- function(v, to, keep) {
    vals <- unique(assigned[names(assigned) == v])
    base <- sub("/+$", "", to)
    if (!nzchar(base)) base <- "."
    out <- data.frame(value = vals, target = ifelse(grepl("[/\\\\]$", vals), paste0(base, "/"), base),
                      keep_pieces = keep)
    out$pieces <- rep(list(pieces_of[[v]]), nrow(out))
    out
  }
  pieces_of <- list()
  joined <- paste(nc, collapse = "\n")
  files <- tolower(gsub("\\\\", "/", plan$target_path[!is.na(plan$target_path)]))
  folders <- .repro_folders_of(files)
  known <- c(files, folders)
  rows <- lapply(names(vars), function(v) {
    vq <- gsub("([.\\\\])", "\\\\\\1", v)
    pat <- paste0("\\b(?:paste0|file\\.path|paste)\\s*\\(\\s*", vq, "\\s*,\\s*(['\"])([^'\"\n]*)\\1")
    hits <- regmatches(joined, gregexpr(pat, joined, perl = TRUE))[[1]]
    if (!length(hits)) return(NULL)
    pieces <- unique(sub(pat, "\\2", hits, perl = TRUE))
    pieces_of[[v]] <<- pieces
    rel <- sub("/+$", "", sub("^[/\\\\]+", "", gsub("\\\\", "/", pieces)))
    rel <- rel[nzchar(rel)]
    if (!length(rel)) return(NULL)
    # "../2_data/x.csv" counts from the folder too (10.1111/1365-2656.14164)
    score <- vapply(c(".", folders), function(f) {
      p <- vapply(if (f == ".") rel else file.path(f, rel), .repro_norm_rel, character(1), USE.NAMES = FALSE)
      sum(tolower(p[!is.na(p)]) %in% known)
    }, numeric(1))
    if (max(score) < 1) {
      # No pasted path exists as written, but a pasted file is in the deposit by
      # its name, and the path rewrite points the piece there, counted from the
      # run folder: the folder then becomes the run folder, and the piece keeps
      # its rewrite. In 10.1111/1365-2435.14620 "obsSurvival_Temperature_dfs/
      # observed_surv_df.xlsx" is in DATA.zip/DATA/..., and main_address stayed
      # the authors' folder (#578, item 4).
      by_name <- if (!is.null(rw) && nrow(rw))
        pieces[pieces %in% rw$ref[rw$matched %in% TRUE & !(rw$ambiguous %in% TRUE) &
                                    !is.na(rw$target) & !(rw$as_written %in% TRUE)]]
      else {
        # without the rewrites, a name that one file of the deposit has
        named <- tolower(basename(rel[grepl("\\.[A-Za-z0-9]{1,8}$", rel)]))
        named[vapply(named, function(b) sum(basename(files) == b) == 1, logical(1))]
      }
      if (!length(by_name)) return(NULL)
      # "./" with every value, so paste0() and file.path() both still join
      out <- rows_for(v, ".", TRUE)
      out$target <- "./"
      return(out)
    }
    best <- c(".", folders)[score == max(score)]
    # several equally good: the one nearest the script's own folder, else none
    near <- best[startsWith(paste0(tolower(run_dir), "/"), paste0(best, "/")) | best == "."]
    pick <- if (length(best) == 1) best else if (length(near)) near[which.max(nchar(near))] else NA
    if (is.na(pick)) return(NULL)
    # the original spelling of the folder, as case can matter
    if (pick != ".") {
      tp <- gsub("\\\\", "/", plan$target_path[!is.na(plan$target_path)])
      under <- tp[startsWith(tolower(tp), paste0(pick, "/"))]
      if (!length(under)) return(NULL)
      pick <- substr(under[1], 1, nchar(pick))
    }
    to <- dirname(.repro_rel_from(if (pick == ".") "./x" else file.path(pick, "x"), run_dir))
    rows_for(v, to, FALSE)
  })
  rows <- Filter(Negate(is.null), rows)
  if (!length(rows)) return(empty)
  dplyr::bind_rows(rows)
}

# The folder here() should take as the project's top, for scripts that use it
# (#568). With no .Rproj, .here or the like in the deposit, here() starts in the
# folder the script runs from, so in 10.1111/1365-2664.14317 here("scripts",
# "functions.R") became /sandbox/scripts/scripts/functions.R. For each script,
# the folder at or above the one it runs from from which the most of its
# here("a", "b") paths exist; a `.here` file there makes here() start there. Not
# when a project marker already lies between. `code_text_list` and `run_dirs`
# (folders from the top) are per script; returns per script the folder, from the
# top in the deposit's spelling, or NA (no here() paths, or none found).
.repro_here_roots <- function(code_text_list, run_dirs, plan) {
  out <- stats::setNames(rep(NA_character_, length(code_text_list)), names(code_text_list))
  if (is.null(plan) || !nrow(plan) || !length(code_text_list)) return(out)
  tp <- gsub("\\\\", "/", plan$target_path[!is.na(plan$target_path)])
  files <- tolower(gsub("\\\\", "/", plan$target_path[!is.na(plan$target_path)]))
  folders <- .repro_folders_of(files)
  known <- c(files, folders)
  markers <- unique(dirname(files[grepl("(^|/)(\\.here|[^/]*\\.rproj|description|\\.git)$", files)]))
  for (i in seq_along(code_text_list)) {
    txt <- paste(.utf8_lines(code_text_list[[i]]), collapse = "\n")
    calls <- regmatches(txt, gregexpr("\\bhere(?:::here)?\\s*\\(\\s*([\"'][^\"'\n]*[\"']\\s*,?\\s*)+\\)", txt, perl = TRUE))[[1]]
    if (!length(calls)) next
    paths <- vapply(calls, function(cl) {
      a <- regmatches(cl, gregexpr("[\"'][^\"'\n]*[\"']", cl))[[1]]
      paste(gsub("^[\"']|[\"']$", "", a), collapse = "/")
    }, character(1), USE.NAMES = FALSE)
    paths <- tolower(sub("/+$", "", gsub("/+", "/", paths)))
    chain <- tolower(run_dirs[[i]] %||% ".")
    while (!chain[length(chain)] %in% c(".", "")) chain <- c(chain, dirname(chain[length(chain)]))
    # "../data/x.csv" counts from the folder too: here("../data/dateModPars.csv")
    # from "scripts/" names "data/dateModPars.csv" (10.1111/1365-2656.12852; #575, item 6)
    score <- vapply(chain, function(f) {
      p <- vapply(if (f == ".") paths else file.path(f, paths), .repro_norm_rel, character(1), USE.NAMES = FALSE)
      sum(p[!is.na(p)] %in% known)
    }, numeric(1))
    if (max(score) < 1) next
    pick <- chain[which(score == max(score))[1]]
    # a marker at or below the pick, on the way from the run folder, wins already
    between <- chain[seq_len(match(pick, chain))]
    if (any(between %in% markers)) next
    under <- tp[startsWith(tolower(tp), paste0(pick, "/"))]
    out[i] <- if (pick == ".") "." else if (length(under)) substr(under[1], 1, nchar(pick)) else NA_character_
  }
  out
}

# Folders a script lists, with list.files(), dir(), list.dirs(), Sys.glob() or
# fs::dir_ls() in R and os.listdir(), os.scandir(), glob.glob() or
# Path(...).glob() in Python, rewritten to where the deposit holds them: in
# 10.1111/1365-2435.14241 list.files("../data/ir_data/control_forage_data/")
# found nothing, while the folder is in heatwave_data_07_25_22.zip/heatwave_data/,
# and the data frame had no columns (#578, item 2). code_file_refs() returns only
# file names, so the path rewrite never saw the folder. A folder that works as
# written from `run_dir` stays. Otherwise its last parts are compared with the
# folders of the plan, as many as match, and it is rewritten only when that
# leaves one folder, counted from `run_dir`, with its final "/" kept. For a glob
# pattern ("data/*.csv") the folder before the pattern counts. Returns rows in
# the form of repro_rewrite_paths(), for the rewrites of the script.
.repro_listed_folders <- function(code_text, plan, run_dir = ".", lang = "R") {
  empty <- data.frame(ref = character(0), basename = character(0), matched = logical(0),
                      target = character(0), ambiguous = logical(0), n_candidates = integer(0),
                      is_call = logical(0), name_in_code = character(0), name_in_deposit = character(0),
                      as_written = logical(0))
  if (is.null(plan) || !nrow(plan) || !length(code_text)) return(empty)
  txt <- paste(tryCatch(code_remove_comments(.utf8_lines(code_text), lang), error = function(e) .utf8_lines(code_text)),
               collapse = "\n")
  pat <- if (identical(lang, "Python"))
    "\\b(?:os\\.listdir|os\\.scandir|glob\\.i?glob|Path)\\s*\\(\\s*([\"'])([^\"'\n]+)\\1" else
    "\\b(?:list\\.files|list\\.dirs|dir|Sys\\.glob|(?:fs::)?dir_ls)\\s*\\(\\s*(?:path\\s*=\\s*)?([\"'])([^\"'\n]+)\\1"
  hits <- regmatches(txt, gregexpr(pat, txt, perl = TRUE))[[1]]
  if (identical(lang, "Python")) {
    # Path("x") only when it is listed: Path("x").glob() or .iterdir()
    listed <- function(h) {
      at <- gregexpr(h, txt, fixed = TRUE)[[1]]
      after <- substring(txt, at + nchar(h), at + nchar(h) + 40)
      any(grepl("^\\s*\\)\\s*\\.(?:r?glob|iterdir)\\b", after, perl = TRUE))
    }
    keep <- vapply(hits, function(h) !startsWith(h, "Path") || listed(h), logical(1), USE.NAMES = FALSE)
    hits <- hits[keep]
  }
  refs <- unique(sub(paste0("(?s)", pat), "\\2", hits, perl = TRUE))
  if (!length(refs)) return(empty)
  files <- gsub("\\\\", "/", plan$target_path[!is.na(plan$target_path)])
  folders <- .repro_folders_of(files)
  if (!length(folders)) return(empty)
  folder_parts <- strsplit(tolower(folders), "/", fixed = TRUE)
  rows <- lapply(refs, function(ref) {
    r <- gsub("\\\\+", "/", ref)
    glob <- grepl("[*?]", basename(r))
    dir_part <- if (glob) dirname(r) else sub("/+$", "", r)
    rest <- if (glob) basename(r) else ""
    # works as written from where the script runs
    from_run <- if (grepl("^([A-Za-z]:/|/|~)", dir_part)) NA_character_ else
      .repro_norm_rel(if (run_dir %in% c(".", "")) dir_part else file.path(run_dir, dir_part))
    if (!is.na(from_run) && tolower(from_run) %in% tolower(folders)) return(NULL)
    parts <- strsplit(tolower(dir_part), "/", fixed = TRUE)[[1]]
    parts <- parts[nzchar(parts) & !parts %in% c(".", "..", "~") & !grepl("^[a-z]:$", parts)]
    if (!length(parts)) return(NULL)
    shared <- vapply(folder_parts, function(fp) {
      n <- min(length(fp), length(parts))
      same <- rev(fp)[seq_len(n)] == rev(parts)[seq_len(n)]
      if (all(same)) n else which(!same)[1] - 1L
    }, integer(1))
    best <- which(shared == max(shared))
    if (max(shared) < 1 || length(best) != 1) return(NULL)
    to <- .repro_rel_from(folders[best], run_dir)
    to <- if (glob) paste0(to, "/", rest) else paste0(to, if (grepl("[/\\\\]$", ref)) "/" else "")
    data.frame(ref = ref, basename = basename(dir_part), matched = TRUE, target = to, ambiguous = FALSE,
               n_candidates = 1L, is_call = FALSE, name_in_code = NA_character_,
               name_in_deposit = NA_character_, as_written = FALSE)
  })
  rows <- Filter(Negate(is.null), rows)
  if (!length(rows)) empty else dplyr::bind_rows(rows)
}

# Apply .repro_folder_vars() to one script's rewrites: a row for each folder's
# new value, and the pasted pieces no longer rewritten on their own.
.repro_apply_folder_vars <- function(rw, fv) {
  if (is.null(fv) || !nrow(fv)) return(rw)
  # pieces of a folder that became the run folder keep their rewrites (#578, item 4)
  dropped <- unlist(fv$pieces[!(fv$keep_pieces %in% TRUE)])
  if (nrow(rw)) rw <- rw[!rw$ref %in% dropped, , drop = FALSE]
  # such a piece is now joined to the run folder, so it is rewritten although
  # it is a piece of a path (.repro_path_piece()), as before #648
  kept <- unlist(fv$pieces[fv$keep_pieces %in% TRUE])
  if (nrow(rw) && length(kept)) {
    if (!"whole" %in% names(rw)) rw$whole <- FALSE
    rw$whole[rw$ref %in% kept] <- TRUE
  }
  add <- data.frame(ref = fv$value, basename = basename(gsub("\\\\", "/", fv$value)), matched = TRUE,
                    target = fv$target, ambiguous = FALSE, n_candidates = 1L, is_call = FALSE,
                    name_in_code = NA_character_, name_in_deposit = NA_character_, as_written = FALSE,
                    whole = TRUE)
  dplyr::bind_rows(rw, add)
}

# A path from the top of the package, counted from folder `dir` of the package.
.repro_rel_from <- function(path, dir = ".") {
  if (dir %in% c(".", "")) return(path)
  a <- strsplit(gsub("\\\\", "/", dir), "/", fixed = TRUE)[[1]]
  b <- strsplit(gsub("\\\\", "/", path), "/", fixed = TRUE)[[1]]
  n <- min(length(a), length(b) - 1L)
  same <- if (n > 0) which(a[seq_len(n)] != b[seq_len(n)]) else integer(0)
  common <- if (length(same)) same[1] - 1L else n
  paste(c(rep("..", length(a) - common), b[seq.int(common + 1L, length(b))]), collapse = "/")
}

# The folder each script runs from, in the package layout. A path in code counts
# from the folder the authors ran it in, which is not recorded: their own folder,
# or the top of their project. Of 271 failures on a file in the listing, 96 would
# find it from the script's own folder and 59 from a folder above, also when the
# name is only known while the script runs, which no rewriting can follow (#568,
# item 4). So each script runs from the folder at or above its own from which the
# most of the files and folders it names exist. On a tie: the nearest folder with an
# .Rproj file, which is where RStudio runs a project, else the script's own folder.
# A script run with source() takes the folder of the script that sources it, since
# source() does not change the working folder.
# `places` are the scripts' paths from the top (.repro_script_places()); returns
# one folder per script from the top, "." being the top.
.repro_run_folders <- function(places, code_text_list, plan, order_tbl, lang = "R") {
  out <- rep(".", length(places))
  if (is.null(plan) || !nrow(plan)) return(out)
  files <- tolower(gsub("\\\\", "/", plan$target_path))
  folders <- .repro_folders_of(files)
  rproj <- dirname(files[grepl("\\.rproj$", files)])
  known <- c(files, folders)
  for (i in seq_along(places)) {
    own <- dirname(tolower(gsub("\\\\", "/", places[i])))
    chain <- own
    while (!chain[length(chain)] %in% c(".", "")) chain <- c(chain, dirname(chain[length(chain)]))
    if (length(chain) == 1) next
    # every quoted text counts: only what exists in the package adds to the score,
    # and a name also appears outside read calls: os.listdir("raw/scan1")
    code <- iconv(code_text_list[[i]], "", "UTF-8", sub = "")
    code <- tryCatch(code_remove_comments(code, lang), error = function(e) code)
    quoted <- unlist(regmatches(code, gregexpr("[\"'][^\"'\n]+[\"']", code)))
    refs <- tolower(gsub("\\\\", "/", unique(gsub("^[\"']|[\"']$", "", quoted))))
    refs <- refs[!grepl("^([a-z]:/|/|~)|://|[%{}$*]", refs)]
    score <- vapply(chain, function(dir) {
      from <- vapply(refs, function(r) .repro_norm_rel(if (dir == ".") r else file.path(dir, r)),
                     character(1), USE.NAMES = FALSE)
      ok <- !is.na(from)
      # a file written into a folder of the project counts by its folder
      sum(from[ok] %in% known | (grepl("/", refs[ok], fixed = TRUE) & dirname(from[ok]) %in% folders))
    }, numeric(1), USE.NAMES = FALSE)
    best <- chain[score == max(score)]
    pick <- if (any(best %in% rproj)) best[best %in% rproj][1] else best[1]
    # the original spelling of the folder, as case can matter on the system that runs it
    depth <- length(chain) - match(pick, chain)
    orig <- dirname(gsub("\\\\", "/", places[i]))
    parts <- strsplit(orig, "/", fixed = TRUE)[[1]]
    out[i] <- if (pick == "." || depth <= 0) "." else paste(parts[seq_len(depth)], collapse = "/")
  }
  edges <- attr(order_tbl, "source_edges")
  if (!is.null(edges) && nrow(edges)) {
    fn <- names(code_text_list)
    for (round in 1:5) for (k in seq_len(nrow(edges))) {
      from <- match(edges$from[k], fn); to <- match(edges$to[k], fn)
      if (!is.na(from) && !is.na(to) && !edges$to[k] %in% edges$from) out[from] <- out[to]
    }
  }
  out
}

# Paths in a script that count from the script's own folder (package layout)
#
# Every script runs from the top of the package, but a script made in its own
# folder (or in an RStudio project, whose .Rproj folder is the working
# directory) writes `"Data/x_processed.csv"` into a `Data/` folder beside it.
# From the top that folder does not exist, and the write stopped with "Cannot
# open file for writing"; a later script reading the written file stopped too
# (#523, item 3). Reads of the package's own files are already rewritten
# (.repro_keep_working_refs()), but a file the code makes is not one of them.
#
# So every quoted relative path whose folder does not exist from the top, but
# does from the script's .Rproj folder or its own folder (in that order), is
# rewritten to its path from the top. A path given as a later piece of a
# joining call (`file.path(base, "fig7/x.csv")`, `os.path.join(...)`) is left
# alone: the code joins it with a folder of its own. `txt` is the script's
# lines, `script_path` its path from the top, and `plan` the package
# layout's plan (.repro_package_plan()); returns `txt` with those paths
# rewritten.
.repro_relocate_relative_paths <- function(txt, script_path, plan) {
  if (!length(txt) || is.null(plan) || !nrow(plan) ||
      is.na(script_path) || !nzchar(script_path)) return(txt)
  files <- gsub("\\\\", "/", plan$target_path)
  folders <- .repro_folders_of(files)
  if (!length(folders)) return(txt)
  script_dir <- dirname(gsub("\\\\", "/", script_path))
  # the nearest folder at or above the script's that holds an .Rproj file
  rproj <- dirname(files[grepl("\\.Rproj$", files, ignore.case = TRUE)])
  up <- script_dir
  proj_dir <- NA_character_
  repeat {
    if (up %in% rproj) { proj_dir <- up; break }
    if (up == ".") break
    up <- dirname(up)
  }
  bases <- unique(stats::na.omit(c(proj_dir, script_dir)))
  bases <- bases[bases != "."]
  if (!length(bases)) return(txt)

  relocate <- function(s) {
    p <- gsub("\\\\", "/", s)
    if (grepl("^([A-Za-z]:/|/|~)|://", p) || !grepl("/", p, fixed = TRUE)) return(s)
    dir <- if (endsWith(p, "/")) sub("/+$", "", p) else dirname(p)
    top <- .repro_norm_rel(dir)
    # a path going up out of the top ("../Data/x.csv") is tried from the bases
    if (!is.na(top) && (top %in% c("", ".") || top %in% folders)) return(s)
    for (b in bases) {
      from_base <- .repro_norm_rel(file.path(b, dir))
      if (!is.na(from_base) && from_base %in% folders) {
        out <- .repro_norm_rel(file.path(b, p))
        return(if (endsWith(p, "/")) paste0(out, "/") else out)
      }
    }
    s
  }
  join_pat <- "(file\\.path|os\\.path\\.join|paste0?|Path|here)\\s*\\([^()]*,\\s*$"
  lit_pat <- "(['\"])([^'\"\n]*/[^'\"\n]*)\\1"
  for (i in grep(lit_pat, txt, perl = TRUE)) {
    m <- gregexpr(lit_pat, txt[i], perl = TRUE)
    hits <- regmatches(txt[i], m)[[1]]
    starts <- m[[1]]
    new <- vapply(seq_along(hits), function(k) {
      before <- substr(txt[i], 1, starts[k] - 1)
      if (grepl(join_pat, before, perl = TRUE)) return(hits[k])
      q <- substr(hits[k], 1, 1)
      inner <- substr(hits[k], 2, nchar(hits[k]) - 1)
      paste0(q, relocate(inner), q)
    }, character(1))
    regmatches(txt[i], m) <- list(new)
  }
  txt
}

# The first lines of a script's console output, which are searched for
# statistical results. read_r_output() reads about 700 lines a second, so a
# script that printed a growing table in a loop (millions of lines in its 300
# seconds) kept the check busy for most of an hour after the script had been
# stopped, and the job ran into its 60-minute limit with no report (#523,
# item 2: OSF sq8y6). `metacheck.repro_output_max_lines` (default 20000) sets
# the number of lines. `txt` is one string or a vector of lines; the result
# has the same form, with attribute `n_lines` (the number of lines before
# cutting) when it was cut.
.repro_output_head <- function(txt, max_lines = getOption("metacheck.repro_output_max_lines", 20000L)) {
  if (!length(txt) || anyNA(txt) || !is.finite(max_lines)) return(txt)
  if (length(txt) > 1) {
    if (length(txt) <= max_lines) return(txt)
    return(structure(txt[seq_len(max_lines)], n_lines = length(txt)))
  }
  nl <- gregexpr("\n", txt, fixed = TRUE)[[1]]
  if (nl[1] == -1 || length(nl) < max_lines) return(txt)
  structure(substr(txt, 1, nl[max_lines] - 1), n_lines = length(nl) + 1)
}

# The report's note on scripts whose output was searched only in part: `cut`
# is a named vector, script name -> its number of output lines. NULL when
# nothing was cut.
.repro_output_cut_note <- function(cut,
                                   max_lines = getOption("metacheck.repro_output_max_lines", 20000L)) {
  if (!length(cut)) return(NULL)
  sprintf("*Statistical results were searched for in the first %s lines of the output of %s, to keep the check within its time.*",
          format(max_lines, big.mark = ","),
          paste(sprintf("`%s` (%s lines)", names(cut), format(cut, big.mark = ",", trim = TRUE)),
                collapse = ", "))
}

# A relative path with "." and ".." resolved ("code/../raw_data/x.csv" ->
# "raw_data/x.csv"); NA when it goes above the top.
.repro_norm_rel <- function(path) {
  out <- character(0)
  for (part in strsplit(gsub("\\\\", "/", path), "/", fixed = TRUE)[[1]]) {
    if (part %in% c("", ".")) next
    if (part == "..") {
      if (!length(out)) return(NA_character_)
      out <- out[-length(out)]
    } else out <- c(out, part)
  }
  paste(out, collapse = "/")
}

# The repository's own files a Python file imports, and the files those import in
# turn: `start` is a file name of `code_text_list`, `paths` their places. The
# folders a script needs on Python's search path follow from all their imports:
# 10.1111/2041-210X.14007's scripts/run.py imports run_NNs, which imports the
# package fluxrgnn at the top of the repository (#568).
# `imports` is .repro_py_import_names() of all files, read once for all scripts;
# `links`, from .repro_py_import_links(), can be passed to reuse it too.
.repro_py_local_closure <- function(imports, paths, start, links = .repro_py_import_links(imports, paths)) {
  fns <- names(imports)
  seen <- rep(FALSE, length(fns))
  todo <- match(start, fns)
  todo <- todo[!is.na(todo)]
  seen[todo] <- TRUE
  while (length(todo)) {
    nxt <- unique(unlist(links[todo], use.names = FALSE))
    nxt <- nxt[!seen[nxt]]
    seen[nxt] <- TRUE
    todo <- nxt
  }
  setdiff(fns[seen], start)
}

# For each file, the positions of the repository's files it imports.
.repro_py_import_links <- function(imports, paths) {
  fns <- names(imports)
  paths <- gsub("\\\\", "/", ifelse(is.na(paths) | !nzchar(paths), fns, paths))
  stem <- tools::file_path_sans_ext(basename(paths))
  by_stem <- split(seq_along(stem), stem)
  lapply(imports, function(nm) unique(unlist(by_stem[intersect(nm, names(by_stem))], use.names = FALSE)))
}

# The module names each Python file imports ("a.b" gives a and b; "from a import
# b" gives a and b), by file.
.repro_py_import_names <- function(code_text_list) {
  lapply(code_text_list, function(txt) {
    txt <- txt[!grepl("^\\s*#", txt)]
    m1 <- regmatches(txt, regexec("^\\s*import\\s+([A-Za-z0-9_., ]+)", txt))
    m2 <- regmatches(txt, regexec("^\\s*from\\s+([A-Za-z0-9_.]+)\\s+import\\s+([A-Za-z0-9_, ()*]+)", txt))
    n1 <- unlist(lapply(m1, function(m) if (length(m) > 1)
      trimws(sub("\\s+as\\s+.*$", "", strsplit(m[[2]], ",")[[1]]))))
    n2 <- unlist(lapply(m2, function(m) if (length(m) > 2)
      c(m[[2]], trimws(sub("\\s+as\\s+.*$", "", strsplit(gsub("[()]", "", m[[3]]), ",")[[1]])))))
    unique(unlist(strsplit(as.character(c(n1, n2)), ".", fixed = TRUE)))
  })
}

#' Python files that other files of the run import
#'
#' A module such as `utils/data_handling.py` is not a script: it defines
#' functions for the scripts that import it, and run on its own it does
#' nothing, or fails on code meant to run only when imported. Like an R
#' script another script `source()`s, such a file is not run on its own. A
#' file with an `if __name__ == "__main__":` block is a script too, and still
#' runs.
#'
#' @param code_text_list named list of the Python files' code (names are
#'   file names)
#' @param paths the files' paths in the package (same order), for dotted
#'   imports (`from utils.data_handling import x`); `NULL` uses the names
#' @returns a named list: for each imported file, the files that import it
#' @keywords internal
.repro_py_imported <- function(code_text_list, paths = NULL) {
  fns <- names(code_text_list)
  if (!length(fns)) return(list())
  if (is.null(paths)) paths <- fns
  paths <- gsub("\\\\", "/", ifelse(is.na(paths) | !nzchar(paths), fns, paths))
  stem <- tools::file_path_sans_ext(basename(paths))
  # a package's __init__.py is imported by the package's (its folder's) name
  is_init <- stem == "__init__"
  stem[is_init] <- basename(dirname(paths[is_init]))
  # the module names each file imports: "a.b.c" gives a, b and c; "from . import
  # x" gives x
  imports <- .repro_py_import_names(code_text_list)
  is_main <- vapply(code_text_list, function(txt) {
    any(grepl("^\\s*if\\s+__name__\\s*==\\s*['\"]__main__['\"]", txt))
  }, logical(1))
  # Of several files with one module name, a file imports the one beside it, or
  # the one in the folder it names (from a.utils import x).
  dirs <- dirname(paths)
  repeated <- stem %in% stem[duplicated(stem)]
  imports_it <- function(j, i) {
    j != i && stem[[i]] %in% imports[[j]] &&
      (!repeated[[i]] || dirs[[j]] == dirs[[i]] || basename(dirs[[i]]) %in% imports[[j]])
  }
  # Only a .py file can be imported. `import audio` named the package's module,
  # and a tutorial notebook called audio.ipynb was taken as imported, so it was
  # never run (#568).
  importable <- grepl("\\.py$", paths, ignore.case = TRUE)
  out <- list()
  for (i in seq_along(fns)) {
    if (is_main[[i]] || stem[[i]] %in% c("", ".") || !importable[[i]]) next
    by <- fns[vapply(seq_along(fns), imports_it, logical(1), i = i)]
    if (length(by)) out[[fns[[i]]]] <- unique(by)
  }
  out
}

# The files `scripts` and the local modules they import, and the modules those
# import, by file name (see .repro_py_imported()): whose packages a run of these
# scripts needs (#593).
.repro_py_with_imports <- function(scripts, code_text_list, paths = NULL) {
  imp_by <- .repro_py_imported(code_text_list, paths)
  out <- scripts
  repeat {
    more <- setdiff(names(imp_by)[vapply(imp_by, function(by) any(by %in% out), logical(1))], out)
    if (!length(more)) break
    out <- c(out, more)
  }
  out
}

# Apply each resolved (matched, non-ambiguous, real target) rewrite of
# repro_rewrite_paths() to a script's text as a literal replacement. Fixed
# (non-regex) to avoid metacharacter surprises in file paths. A plain
# reference replaces just the path; an `is_call` row (sprintf()/paste()-family
# — see repro_rewrite_paths()) replaces the ENTIRE call with a bare literal
# string, since `ref` there is the whole call text: substituting only a
# substring inside it would leave the call's other arguments (e.g. `wd,
# wd_data` after the format string) orphaned in a now-broken expression.
#
# A plain reference is replaced only where it stands in quotes ("x.csv",
# 'x.csv', or \"x.csv\" inside a notebook's JSON). Replaced wherever the text
# appeared, the reference x.csv also changed "old_x.csv" into
# "old_data/study-x_data.csv", a file that does not exist.
# For each character of `text` (a whole script): the position of the innermost
# bracket, "(", "[" or "{", that holds it, 0 when none, and that bracket's
# closing position. Text in quotes and comments does not count. One pass over
# the script, for .repro_path_piece().
.repro_bracket_owner <- function(text) {
  ch <- strsplit(text, "", fixed = TRUE)[[1]]
  n <- length(ch)
  owner <- integer(n); close_at <- integer(n); comment <- logical(n)
  stack <- integer(0)
  in_str <- ""; triple <- FALSE; i <- 1L
  while (i <= n) {
    c1 <- ch[i]
    owner[i] <- if (length(stack)) stack[length(stack)] else 0L
    if (nzchar(in_str)) {
      if (c1 == "\\") { i <- i + 1L; if (i <= n) owner[i] <- owner[i - 1L] }
      else if (c1 == in_str) {
        if (!triple) in_str <- ""
        else if (i + 2L <= n && ch[i + 1L] == c1 && ch[i + 2L] == c1) {
          owner[i + 1L] <- owner[i]; owner[i + 2L] <- owner[i]; i <- i + 2L; in_str <- ""; triple <- FALSE
        }
      }
    } else if (c1 == "#") {
      while (i <= n && ch[i] != "\n") {
        owner[i] <- if (length(stack)) stack[length(stack)] else 0L; comment[i] <- TRUE; i <- i + 1L
      }
      next
    } else if (c1 %in% c("\"", "'", "`")) {
      in_str <- c1
      if (c1 != "`" && i + 2L <= n && ch[i + 1L] == c1 && ch[i + 2L] == c1) {
        triple <- TRUE; owner[i + 1L] <- owner[i]; owner[i + 2L] <- owner[i]; i <- i + 2L
      }
    } else if (c1 %in% c("(", "[", "{")) {
      stack <- c(stack, i)
    } else if (c1 %in% c(")", "]", "}") && length(stack)) {
      close_at[stack[length(stack)]] <- i
      stack <- stack[-length(stack)]
    }
    i <- i + 1L
  }
  list(chars = ch, owner = owner, close_at = close_at, comment = comment)
}

# Calls that join a name to a folder (with more than one part), and calls whose
# texts are patterns or replacements rather than file paths (#648)
.repro_join_fns <- c("file.path", "paste", "paste0", "str_c", "str_glue", "glue", "here", "path", "join",
                     "Path", "PurePath", "PosixPath", "WindowsPath")
.repro_regex_fns <- c("sub", "gsub", "regexpr", "gregexpr", "regexec", "regmatches", "grepl", "grep",
                      "str_replace", "str_replace_all", "str_detect", "str_extract", "str_extract_all",
                      "str_match", "str_remove", "str_remove_all", "str_split", "subn", "match", "search",
                      "compile", "findall", "finditer", "split", "fullmatch")

# Whether the quoted text from `from` (its opening quote) to `to` (its closing
# quote) in `text`, a whole script, is a piece the code joins to a folder
# itself, or no path at all, so that rewriting it to a whole path would put the
# folder in twice (#648): an argument of a joining call with more than one part
# (file.path(), paste0(), str_c(), here(), os.path.join(), Path()), next to a
# "/" or "+" (pathlib's `folder / "x.csv"`, `base + "/x.csv"`), an f-string or
# glue() text with a {}, one of several texts in a list (c(), list(), [], (),
# {}), or a text in a pattern call (sub(), re.sub(); "regex" functions of R,
# stringr and Python's re, by their name without the package). A name kept in a
# variable on its own (`f <- "x.csv"`) is a piece when that variable is used
# as one. `bo` is .repro_bracket_owner(text).
.repro_path_piece <- function(text, from, to, bo = .repro_bracket_owner(text), depth = 0L) {
  ch <- bo$chars; n <- length(ch)
  # in a comment: no code reads it, so it is left as it is
  if (isTRUE(bo$comment[from])) return(TRUE)
  space <- c(" ", "\t", "\n", "\r")
  prev_sig <- function(i) { while (i >= 1L && ch[i] %in% space) i <- i - 1L; if (i >= 1L) ch[i] else "" }
  next_sig <- function(i) { while (i <= n && ch[i] %in% space) i <- i + 1L; if (i <= n) ch[i] else "" }
  body <- paste(ch[from:to], collapse = "")
  # a Python f-string: f"{base}/x.csv"
  pre <- if (from > 1L) tolower(ch[max(1L, from - 2L):(from - 1L)]) else character(0)
  if ("f" %in% pre && grepl("{", body, fixed = TRUE)) return(TRUE)
  if (prev_sig(from - 1L) %in% c("/", "+") || next_sig(to + 1L) %in% c("/", "+")) return(TRUE)
  # the function before the "(" at `ob`, with its package or module
  # ("here::here", "os.path.join"); "" for another bracket
  fn_at <- function(ob) {
    if (ch[ob] != "(") return("")
    j <- ob - 1L
    while (j >= 1L && ch[j] %in% c(" ", "\t")) j <- j - 1L
    k <- j
    while (k >= 1L && grepl("[A-Za-z0-9_.:]", ch[k])) k <- k - 1L
    if (k < j) paste(ch[(k + 1L):j], collapse = "") else ""
  }
  n_args_at <- function(ob) {
    cl <- bo$close_at[ob]; if (cl == 0L) cl <- n
    inside <- if (cl - 1L >= ob + 1L) seq.int(ob + 1L, cl - 1L) else integer(0)
    1L + sum(ch[inside] == "," & bo$owner[inside] == ob)
  }
  is_list_at <- function(ob, fn) (ch[ob] == "(" && fn %in% c("c", "list", "")) || ch[ob] == "[" ||
    (ch[ob] == "{" && fn == "")
  ob <- bo$owner[from]
  if (ob > 0L) {
    fn <- fn_at(ob)
    base_fn <- sub("^.*(::|\\.)", "", fn)
    n_args <- n_args_at(ob)
    if (base_fn %in% .repro_regex_fns && nzchar(fn)) return(TRUE)
    if (base_fn %in% .repro_join_fns && n_args > 1L) return(TRUE)
    if (base_fn %in% c("glue", "str_glue") && grepl("{", body, fixed = TRUE)) return(TRUE)
    # one of several texts in a list: c("a.csv", "b.csv"), ["a.csv", "b.csv"],
    # a tuple or a dict, also when the list holds one text and stands in a
    # larger one: {"S4": ["x.csv"], "S5": ["y.csv"]} (5cx93_v2; #648)
    up <- ob
    while (up > 0L && is_list_at(up, fn_at(up))) {
      if (n_args_at(up) > 1L) return(TRUE)
      up <- bo$owner[up]
    }
    # a function of the authors' own that joins its argument to a folder:
    # derived_path <- function(f) file.path(DERIVED, f) (rxzpa_v1; #648)
    if (nzchar(base_fn) && !base_fn %in% c("c", "list") &&
        .repro_joining_function(text, base_fn)) return(TRUE)
  }
  # a name held in a variable on its own: a piece when the variable is used as one
  if (depth == 0L) {
    before <- paste(ch[max(1L, from - 200L):max(1L, from - 1L)], collapse = "")
    m <- regmatches(before, regexec("(?:^|\n)\\s*([A-Za-z_.][A-Za-z0-9_.]*)\\s*(?:<-|=)\\s*$", before,
                                    perl = TRUE))[[1]]
    if (length(m) == 2) {
      v <- m[2]
      hits <- gregexpr(paste0("(?<![A-Za-z0-9_.$])", gsub(".", "\\.", v, fixed = TRUE), "(?![A-Za-z0-9_.])"),
                       text, perl = TRUE)[[1]]
      for (h in hits[hits > 0]) {
        e <- h + nchar(v) - 1L
        # the variable being given a value is no use of it
        if (grepl("^\\s*(<-|=)(?!=)", substr(text, e + 1L, e + 5L), perl = TRUE)) next
        if (.repro_path_piece(text, h, e, bo, depth = 1L)) return(TRUE)
      }
    }
  }
  FALSE
}

# Whether the script `text` defines a function `fn` (R `fn <- function(x)`,
# Python `def fn(x)`) whose first argument it joins to a folder in the lines
# that follow: `derived_path <- function(f) file.path(DERIVED, f)`, `def
# out(name): return OUT / name` (#648). Also when it hands the argument on to
# another such function of the authors': `have_derived <- function(f)
# file.exists(derived_path(f))` (rxzpa_v1); `depth` stops a loop of functions
# that call each other.
.repro_joining_function <- function(text, fn, depth = 0L) {
  q <- gsub(".", "\\.", fn, fixed = TRUE)
  m <- regexpr(paste0("(?:(?<![A-Za-z0-9_.])", q, "\\s*(?:<-|=)\\s*function\\s*\\(|\\bdef\\s+", q, "\\s*\\()",
                      "\\s*([A-Za-z_.][A-Za-z0-9_.]*)"), text, perl = TRUE)
  if (m < 0) return(FALSE)
  st <- attr(m, "capture.start")[1]
  arg <- substr(text, st, st + attr(m, "capture.length")[1] - 1L)
  if (!nzchar(arg) || arg %in% c("self", "...")) return(FALSE)
  body <- substr(text, m + attr(m, "match.length"), m + attr(m, "match.length") + 800L)
  a <- gsub(".", "\\.", arg, fixed = TRUE)
  if (grepl(paste0("\\b(file\\.path|paste0?|str_c|here|path|join|Path)\\s*\\([^()]*(?<![A-Za-z0-9_.])", a,
                   "(?![A-Za-z0-9_.])|[/+]\\s*", a, "(?![A-Za-z0-9_.])|(?<![A-Za-z0-9_.])", a, "\\s*[/+]"),
            body, perl = TRUE)) return(TRUE)
  if (depth >= 3L) return(FALSE)
  # the argument handed on as the first argument of another function
  inner <- regmatches(body, gregexpr(paste0("(?<![A-Za-z0-9_.$])([A-Za-z_.][A-Za-z0-9_.]*)\\s*\\(\\s*", a,
                                            "\\s*[,)]"), body, perl = TRUE))[[1]]
  inner <- setdiff(unique(sub("\\s*\\(.*$", "", inner)), fn)
  any(vapply(inner, function(g) .repro_joining_function(text, g, depth + 1L), logical(1)))
}

# A call's text as .repro_format_call_refs() and .repro_redirect_writes() give it
# (comments and empty lines taken out), as a pattern that finds the call in the
# script as written: at each line break a comment, and comment or empty lines,
# may stand.
.repro_call_pattern <- function(call_text) {
  parts <- strsplit(call_text, "\n", fixed = TRUE)[[1]]
  paste0("\\Q", gsub("\\E", "\\E\\\\E\\Q", parts, fixed = TRUE), "\\E",
         collapse = "[ \t]*(?:#[^\n]*)?\n(?:[ \t]*(?:#[^\n]*)?\n)*")
}

# Replace `call_text` in `full` (a script joined by "\n") by `new`, every place
# or the first, keeping the script's number of lines: the lines the call loses
# are added as empty lines after the line the call ended on, where they cannot
# part the call from what follows it on that line (a pipe, a closing bracket).
.repro_replace_call <- function(full, call_text, new, all = TRUE) {
  pat <- .repro_call_pattern(call_text)
  m <- if (all) gregexpr(pat, full, perl = TRUE)[[1]] else regexpr(pat, full, perl = TRUE)
  if (m[1] == -1) return(full)
  n_nl <- function(x) nchar(gsub("[^\n]", "", x))
  starts <- as.integer(m)
  ends <- starts + attr(m, "match.length") - 1L
  # from the last place, so the earlier places keep their position
  for (j in rev(seq_along(starts))) {
    hit <- substr(full, starts[j], ends[j])
    rest <- substr(full, ends[j] + 1L, nchar(full))
    eol <- regexpr("\n", rest, fixed = TRUE)[1]
    at <- if (eol == -1) nchar(rest) else eol - 1L
    full <- paste0(substr(full, 1L, starts[j] - 1L), new, substr(rest, 1L, at),
                   strrep("\n", max(0L, n_nl(hit) - n_nl(new))),
                   substr(rest, at + 1L, nchar(rest)))
  }
  full
}

.repro_apply_rewrites <- function(txt, rw) {
  if (is.null(rw) || !nrow(rw)) return(txt)
  good <- rw$matched & !rw$ambiguous & !is.na(rw$target) & nzchar(rw$target)
  is_call_col <- if ("is_call" %in% names(rw)) rw$is_call else rep(FALSE, nrow(rw))
  # A file is copied into the sandbox under .portable_path() of its path (see
  # repro_materialize_layout()), so the path written into the script is changed
  # the same way: in 10.1002/2688-8319.12229 the copy went to "...Estimation_ a
  # Preliminary Assessment/Data/", while the script still read the folder with
  # its colon (#575, item 1). A relative path kept as written that holds such a
  # character is changed as well.
  kept <- if ("as_written" %in% names(rw)) rw$as_written %in% TRUE else rep(FALSE, nrow(rw))
  # a folder's final "/" stays, as the code pastes a file name to it
  portable <- function(p) paste0(.portable_path(p), ifelse(grepl("[/\\\\]$", p), "/", ""))
  rw$target[good] <- portable(rw$target[good])
  # A pattern of names ("./images/*.jpg") that matched a file gets that
  # file's folder, but keeps its pattern: it was replaced by the one file it
  # matched, "../docs/images/_.jpg", so the script read one image (#648).
  ref_name <- basename(gsub("\\\\", "/", rw$ref))
  wild <- good & !(is_call_col %in% TRUE) & !is.na(rw$ref) & grepl("[*?]", ref_name)
  if (any(wild)) rw$target[wild] <- paste0(dirname(rw$target[wild]), "/", ref_name[wild])
  unportable <- kept & !(is_call_col %in% TRUE) & !is.na(rw$ref) &
    !grepl("^([A-Za-z]:[/\\\\]|/|~)", rw$ref) & portable(rw$ref) != gsub("\\\\", "/", rw$ref)
  rw$target[unportable] <- portable(rw$ref[unportable])
  # a reference kept as written is left alone: for a call its target is
  # the call itself, which was put in quotes, so `sprintf("%s/x.xlsx", wd)`
  # became the unparseable `"sprintf("%s/x.xlsx", wd)"`
  # (Lakens/tue_datamanager_check#4, item 9)
  good <- good & (!kept | unportable)
  # a call is found in the whole script, as it can span lines and hold comments
  calls <- which(good & is_call_col %in% TRUE)
  if (length(calls)) {
    n_lines <- length(txt)
    full <- paste(txt, collapse = "\n")
    for (k in calls) full <- .repro_replace_call(full, rw$ref[k], paste0('"', rw$target[k], '"'))
    txt <- strsplit(full, "\n", fixed = TRUE)[[1]]
    # strsplit() drops empty lines at the end
    if (length(txt) < n_lines) txt <- c(txt, rep("", n_lines - length(txt)))
  }
  plain <- which(good & !is_call_col %in% TRUE)
  if (!length(plain)) return(txt)
  # Each place a plain reference stands in quotes is judged on its own: a piece
  # the code joins to a folder (file.path(RAW, "x.csv"), `folder / "x.csv"`), a
  # text in a list or a pattern stays as written, as the folder would be put in
  # twice (.repro_path_piece(); #648); a whole path elsewhere in the script is
  # rewritten. The places are found in the whole script, as a call can span
  # lines, and replaced from the last, so the earlier places keep their position.
  # A folder held in a variable on the authors' computer (.repro_folder_vars())
  # is a whole value, rewritten wherever it stands. A piece keeps its folders,
  # but a file name spelled otherwise than in the deposit is still corrected
  # in it: here("data", "x.Rds") with x.rds in the deposit (#648).
  whole <- if ("whole" %in% names(rw)) rw$whole %in% TRUE else rep(FALSE, nrow(rw))
  respelled <- if ("name_in_deposit" %in% names(rw)) rw$name_in_deposit else rep(NA_character_, nrow(rw))
  full <- paste(txt, collapse = "\n")
  bo <- .repro_bracket_owner(full)
  edits <- list()
  for (k in plain) {
    for (q in c('"', "'")) {
      needle <- paste0(q, rw$ref[k], q)
      at <- gregexpr(needle, full, fixed = TRUE)[[1]]
      for (s in at[at > 0]) {
        e <- s + nchar(needle) - 1L
        new <- if (whole[k] || !.repro_path_piece(full, s, e, bo)) rw$target[k] else
          if (!is.na(respelled[k]) && !isTRUE(bo$comment[s]))
            sub(paste0(.regex_escape(basename(rw$ref[k])), "$"),
                respelled[k], rw$ref[k], perl = TRUE) else NA_character_
        if (!is.na(new))
          edits[[length(edits) + 1L]] <- list(s = s, e = e, new = paste0(q, new, q))
      }
    }
  }
  if (length(edits)) {
    starts <- vapply(edits, `[[`, integer(1), "s")
    for (ed in edits[order(starts, decreasing = TRUE)])
      full <- paste0(substr(full, 1L, ed$s - 1L), ed$new, substr(full, ed$e + 1L, nchar(full)))
  }
  # a notebook's JSON escapes its quotes (\"x.csv\"); replaced as before
  for (k in plain)
    full <- gsub(paste0('\\"', rw$ref[k], '\\"'), paste0('\\"', rw$target[k], '\\"'), full, fixed = TRUE)
  out <- strsplit(full, "\n", fixed = TRUE)[[1]]
  # strsplit() drops empty lines at the end
  if (length(out) < length(txt)) out <- c(out, rep("", length(txt) - length(out)))
  out
}

# Replace each setwd()/os.chdir() line of a script with a statement that does
# nothing, keeping the original visible in a comment that says why. Not a bare
# comment: when the call is the only statement of a block, a comment leaves
# the block empty -- Python stops with "IndentationError: expected an
# indented block" (a try:/if:/with: body), and in R `if (x)` followed by
# setwd() on the next line would take the NEXT statement as its body (#480).
#
# Matches the call at a statement start (allowing leading whitespace). Also
# base::setwd(), and chdir() after `from os import chdir` or under another
# module name (o.chdir()): only setwd( and os.chdir( were caught, so such a
# call ran and failed on the author's own path (tue_datamanager_check#4, item
# 5). Not mychdir( or print(chdir).
#
# `by` names who removed it, in the comment. Returns list(txt, n = the number
# replaced, paths = the quoted path each named).
.repro_neutralise_setwd <- function(txt, lang = "R", by = "reproducibility_check") {
  setwd_line_for <- list(
    R = "^(\\s*)((?:base::)?setwd\\s*\\(.*)$",
    Python = "^(\\s*)((?:[A-Za-z_][A-Za-z0-9_]*\\.)?chdir\\s*\\(.*)$"
  )
  setwd_arg_for <- list(
    R = "(?:base::)?setwd\\s*\\(\\s*['\"]([^'\"]+)['\"]",
    Python = "(?:[A-Za-z_][A-Za-z0-9_]*\\.)?chdir\\s*\\(\\s*['\"]([^'\"]+)['\"]"
  )
  setwd_line <- setwd_line_for[[lang]] %||% setwd_line_for[["R"]]
  setwd_arg  <- setwd_arg_for[[lang]] %||% setwd_arg_for[["R"]]

  is_setwd <- grepl(setwd_line, txt, perl = TRUE)
  n <- sum(is_setwd)
  paths <- character(0)
  if (n > 0) {
    # A call written over several lines, as setwd(\n "SET WORKING DIRECORY
    # HERE"\n) in 10.1111/1365-2656.13801: its further lines up to the closing
    # bracket are made comments too, keeping their indentation, so the script
    # parses and keeps its number of lines. Only the first line was replaced,
    # and R stopped on the lone ")" (#578, item 1).
    call_start <- sub(".*?((?:[A-Za-z_][A-Za-z0-9_]*(?:::|\\.))?(?:setwd|chdir)\\s*\\(.*)$", "\\1",
                      txt, perl = TRUE)
    calls <- character(0)
    more <- integer(0)
    for (i in which(is_setwd)) {
      depth <- .repro_bracket_depth(call_start[[i]], lang)
      j <- i
      while (depth > 0 && j < length(txt) && j - i < 50) {
        j <- j + 1
        depth <- depth + .repro_bracket_depth(txt[[j]], lang)
      }
      if (j > i && depth <= 0) more <- c(more, seq.int(i + 1, j))
      calls <- c(calls, paste(c(call_start[[i]], if (j > i) txt[seq.int(i + 1, j)]), collapse = "\n"))
    }
    m <- regmatches(calls, regexpr(setwd_arg, calls, perl = TRUE))
    paths <- sub(paste0("(?s).*", setwd_arg, ".*"), "\\1", m[nzchar(m)], perl = TRUE)
    no_op <- if (identical(lang, "Python"))
      sprintf("\\1pass  # [%s removed os.chdir] \\2", by) else
      sprintf("\\1invisible(NULL)  # [%s removed setwd] \\2", by)
    txt[is_setwd] <- sub(setwd_line, no_op, txt[is_setwd], perl = TRUE)
    txt[more] <- sub("^(\\s*)", "\\1# ", txt[more], perl = TRUE)
  }
  list(txt = txt, n = n, paths = paths)
}

# A `lib.loc =` that points to a folder on the authors' computer, removed from
# library(), require(), requireNamespace() and loadNamespace(): the run has its
# own library, where the package is installed, and the folder is not there, so
# the script stopped with "no library trees found in '<folder>'" although the
# package was there (10.1111/2041-210X.13650; #594). Only an absolute path
# ("C:/...", "/home/...", "~/..."), which cannot be in the sandbox; a relative
# one may be a library the deposit holds, and stays. Returns list(txt, paths =
# the folders removed).
.repro_drop_author_lib_loc <- function(txt) {
  call_pat <- paste0("(\\b(?:library|require|requireNamespace|loadNamespace)\\s*\\([^()]*?)",
                     "\\s*,\\s*lib\\.loc\\s*=\\s*(['\"])((?:[A-Za-z]:[/\\\\]|/|~)[^'\"]*)\\2")
  paths <- character(0)
  hit <- which(grepl(call_pat, txt, perl = TRUE) & !grepl("^\\s*#", txt))
  for (i in hit) {
    m <- regmatches(txt[[i]], gregexpr(call_pat, txt[[i]], perl = TRUE))[[1]]
    paths <- c(paths, sub(paste0("(?s)", call_pat), "\\3", m, perl = TRUE))
    txt[[i]] <- gsub(call_pat, "\\1", txt[[i]], perl = TRUE)
  }
  list(txt = txt, paths = unique(paths))
}

# How many more brackets a line of code opens than it closes, leaving out
# brackets in quoted text and after a comment sign.
.repro_bracket_depth <- function(line, lang = "R") {
  if (is.na(line) || !nzchar(line)) return(0L)
  ch <- strsplit(line, "", fixed = TRUE)[[1]]
  depth <- 0L; quote <- ""; esc <- FALSE
  for (c in ch) {
    if (nzchar(quote)) {
      if (esc) esc <- FALSE
      else if (c == "\\") esc <- TRUE
      else if (c == quote) quote <- ""
    } else if (c %in% c("'", '"', if (identical(lang, "R")) "`")) quote <- c
    else if (c == "#") break
    else if (c == "(") depth <- depth + 1L
    else if (c == ")") depth <- depth - 1L
  }
  depth
}

# groundhog.library(...) as the library() calls that load the same packages: the
# code for one such call. `vars` holds the literal vectors the script assigns
# (see .code_char_vector_vars()). A bare name that is not one of those may be a
# package or a variable computed in the script, which only the run can tell.
.repro_groundhog_as_library <- function(call, vars) {
  call <- sub("^groundhog::", "", call)
  arg <- .repro_split_args(sub("(?s)^[^(]*\\((.*)\\)$", "\\1", call, perl = TRUE))
  first <- if (length(arg) > 0) sub("^\\s*pkg\\s*=\\s*", "", trimws(arg[[1]]$text)) else ""
  if (grepl("^[.A-Za-z][.A-Za-z0-9_]*$", first) && !first %in% names(vars))
    return(sprintf(paste0('{ if (exists("%1$s") && is.character(%1$s)) ',
                          'for (.pkg in %1$s) library(.pkg, character.only = TRUE) ',
                          'else library("%1$s") }'), first))
  known <- vapply(names(vars), function(nm) paste0(nm, " <- ", deparse1(vars[[nm]])), character(1))
  pkgs <- unique(code_library_names(c(known, call), "R")$package)
  if (!length(pkgs)) return("invisible(NULL)")
  sprintf("{ %s }", paste(sprintf('library("%s")', pkgs), collapse = "; "))
}

# pacman::p_load(a, b) as library() calls: p_load installs what is missing, which
# cannot work during a run, and the module has installed these packages.
.repro_p_load_as_library <- function(call, vars = list()) {
  held <- regmatches(call, regexec("\\bchar\\s*=\\s*([.A-Za-z][.A-Za-z0-9_]*)", call, perl = TRUE))[[1]]
  if (length(held) > 1 && !held[2] %in% names(vars))
    return(sprintf("{ for (.pkg in %s) library(.pkg, character.only = TRUE) }", held[2]))
  known <- vapply(names(vars), function(nm) paste0(nm, " <- ", deparse1(vars[[nm]])), character(1))
  pkgs <- unique(tryCatch(code_library_names(c(known, call), "R")$package, error = function(e) character(0)))
  pkgs <- setdiff(pkgs, "pacman")
  if (!length(pkgs)) return("invisible(NULL)")
  sprintf("{ %s }", paste(sprintf('library("%s")', pkgs), collapse = "; "))
}

# What asks a person to choose a file, which nobody can during a check.
.repro_choose_pat <- "(?<![\\w.])(?:utils::|tcltk::|rstudioapi::)?(?:file\\.choose|choose\\.files|tk_choose\\.files|selectFile)\\s*\\((?:[^()]|\\([^()]*\\))*\\)"

# Fill in the file where a script asks a person to choose one, when the code says
# which: a comment on that line or just above it names a data file of the deposit,
# or the deposit holds only one data file (#568, item 18). Otherwise the call stays,
# and the script stops there with the outcome needs_a_person. Returns the text and
# what was filled in.
.repro_fill_file_choice <- function(code_text, data_files) {
  out <- list(txt = code_text, filled = character(0))
  if (!length(code_text) || !length(data_files)) return(out)
  txt <- code_text
  stems <- tools::file_path_sans_ext(data_files)
  for (i in which(grepl(.repro_choose_pat, txt, perl = TRUE) & !grepl("^\\s*#", txt))) {
    ctx <- txt[seq.int(max(1L, i - 2L), i)]
    ctx <- c(ctx[-length(ctx)][grepl("^\\s*#", ctx[-length(ctx)])],
             sub("^.*?#", "", txt[i][grepl("#", txt[i], fixed = TRUE)], perl = TRUE))
    named <- data_files[vapply(stems, function(s) nchar(s) >= 4 &&
      any(grepl(s, ctx, fixed = TRUE, useBytes = TRUE)), logical(1))]
    pick <- if (length(unique(named)) == 1) named[1] else if (!length(named) && length(data_files) == 1) data_files else NA_character_
    if (is.na(pick)) next
    new <- paste0('"', gsub('"', '\\\\"', pick), '"')
    m <- gregexpr(.repro_choose_pat, txt[i], perl = TRUE)
    n_call <- length(m[[1]])
    regmatches(txt[i], m) <- list(rep(new, n_call))
    out$filled <- c(out$filled, rep(pick, n_call))
  }
  out$txt <- txt
  out
}

# Whether an R script starts an interactive app at its top level (runApp() and the
# like): it would wait for a person until the time limit, with nothing to show for it.
.repro_starts_app <- function(code_text) {
  ex <- tryCatch(parse(text = code_text, keep.source = FALSE), error = function(e) NULL)
  if (is.null(ex)) return(FALSE)
  apps <- c("runApp", "shinyApp", "launch_shinystan", "runExample", "runGitHub", "runUrl",
            "shiny::runApp", "shiny::shinyApp", "shinystan::launch_shinystan")
  any(vapply(as.list(ex), function(e) is.call(e) && deparse(e[[1]])[1] %in% apps, logical(1)))
}

# Whether a Python script serves others: it waits for a connection until the time
# limit, with nothing to show for it (#568, item 22). `tcpserver.py` took 50 minutes.
# A program with a window waits for a person the same way: in
# 10.1111/1365-2435.14173 a Qt application waited 38 minutes, and 13 more
# scripts then had no time left (#568).
.repro_py_starts_server <- function(code_text) {
  nc <- code_text[!grepl("^\\s*#", code_text)]
  any(grepl(paste0("\\.serve_forever\\s*\\(|\\bsocketserver\\.|\\bapp\\.run\\s*\\(|\\buvicorn\\.run\\s*\\(|",
                   "\\.listen\\s*\\(\\s*\\d*\\s*\\).*$|\\bwhile True:.*\\.accept\\(|",
                   "\\bQ(?:Gui)?Application\\s*\\(|\\.mainloop\\s*\\(\\s*\\)|\\.MainLoop\\s*\\(\\s*\\)|",
                   "\\bpygame\\.display\\.set_mode\\s*\\("), nc, perl = TRUE, useBytes = TRUE))
}

# Whether a run's error shows that the code needs the internet, which is off during a
# Docker run, since this runs code nobody has checked (#568, item 21). A package
# that keeps data it downloads once, as tidyhydat keeps its HYDAT database, says
# so when the data is not there yet ("Run download_hydat()").
.repro_needs_internet_error <- function(txt) {
  grepl(paste0("cannot open URL|[Cc]ould not resolve host|Couldn't resolve host|Temporary failure in name resolution|",
               "Name or service not known|NameResolutionError|Max retries exceeded|urlopen error|",
               "ConnectionError|LocalEntryNotFound|Could not reach|Failed to connect|Network is unreachable|",
               "getaddrinfo failed|Timeout was reached|no internet|internet connection|",
               "Run download_hydat\\(\\)|",
               # GDAL reading from the web (sf, terra): Cannot open "/vsizip//vsicurl/https://..." (14079)
               "/vsicurl/"),
        txt %||% "", perl = TRUE)
}

# The report's sentence that scripts could use the internet, with its limits (see
# .repro_download_limits()), so a reader knows that what they downloaded may differ
# from what the authors had.
.repro_internet_text <- function(net) {
  lim <- function(b, what) if (is.finite(b)) sprintf("%s MB %s", .repro_mb(b), what) else NULL
  limits <- c(lim(net$max_file, "per file"), lim(net$max_total, "for all scripts together"))
  paste0("The scripts could use the internet",
         if (length(limits)) paste0(", up to ", paste(limits, collapse = " and ")), ", ",
         "so what they downloaded may differ from what the authors had.")
}

.repro_needs_internet_text <- function(files, internet = FALSE) {
  n <- length(files)
  sprintf(" **%d script%s need%s the internet**, %s: %s. Keeping what they download in the deposit solves this.",
          n, plural(n), plural(n, "s", ""),
          if (internet) "and could not reach what they asked for" else "which is off during the run",
          paste(files, collapse = ", "))
}

.repro_download_stop_text <- function(files) {
  n <- length(files)
  sprintf(" **%d script%s %s stopped for downloading more than our limits allow**: %s. Keeping what they download in the deposit solves this.",
          n, plural(n), plural(n, "was", "were"), paste(files, collapse = ", "))
}

# The program a script could not start, from its output, or NA: R's system()
# answers "sh: 1: mark: not found" (RMark, 10.1111/1365-2656.13583), Python's
# subprocess a FileNotFoundError that names the program, 'rsync' in
# 10.1002/pan3.10551 (#575, item 7).
.repro_missing_program <- function(msg) {
  vapply(msg, function(m) {
    if (is.na(m) || !nzchar(m)) return(NA_character_)
    pats <- c("sh: [0-9]+: ([^:\n]+): not found", "\\n?([^\\s:]+): command not found",
              "Unable to find or run ([^\\s]+)")
    for (p in pats) {
      hit <- regmatches(m, regexec(p, m, perl = TRUE))[[1]]
      if (length(hit) > 1) return(trimws(hit[2]))
    }
    # programs R packages start: Chrome for chrome_print() and webshot2, pandoc
    # for rmarkdown and Word tables, Python for reticulate and argparse (#648)
    if (grepl("Cannot find (Chromium or )?(Google )?Chrome|find_chrome\\(\\)", m, perl = TRUE)) return("Chrome")
    if (grepl("[Pp]andoc[^\n]{0,40}(is required|not found|was not found|is not available)", m, perl = TRUE)) return("pandoc")
    # reticulate without a Python tries to download one with uv, and says
    # "uv bootstrap failed" when it cannot (#589)
    if (grepl("\\b[Pp]ython3? (is required|was not found|not found)|Python was not found|uv bootstrap failed", m, perl = TRUE)) return("Python")
    if (grepl("subprocess", m, fixed = TRUE)) {
      hit <- regmatches(m, regexec("FileNotFoundError: \\[Errno 2\\] No such file or directory: '([^'/]+)'", m))[[1]]
      if (length(hit) > 1) return(hit[2])
    }
    NA_character_
  }, character(1), USE.NAMES = FALSE)
}

# The message of each script's failure, short, for the module's table (#615),
# so a reader of the table need not take it from the report text, whose wording
# changes: the error line of the script's output (as the report shows it, see
# .repro_error_line()), which names the package that is not there; for a script
# that needed the internet, with the address it asked for when the error line
# names none; for one that timed out, the time limit. Else the last line of the
# output. At most `max_chars` characters; NA for a script that ran through or
# has no message.
.repro_error_message <- function(outcome, error, stderr = NULL, python = FALSE, max_chars = 300) {
  n <- length(outcome)
  if (!n) return(character(0))
  error <- rep_len(error %||% NA_character_, n)
  stderr <- rep_len(stderr %||% NA_character_, n)
  shorten <- function(x) {
    x <- gsub("\\s+", " ", trimws(x))
    if (nchar(x) > max_chars) paste0(substr(x, 1, max_chars - 1), "\u2026") else x
  }
  url_pat <- "https?://[^\\s'\"<>)\\]]+"
  vapply(seq_len(n), function(i) {
    o <- outcome[[i]]
    if (is.na(o) || o %in% c("ran_ok", "run_by_source", "run_by_import", "jags_model", "not_r_content",
                             "defines_functions", "not_analysis", "empty")) return(NA_character_)
    e <- if (!is.na(error[[i]]) && nzchar(trimws(error[[i]]))) error[[i]] else stderr[[i]]
    if (is.na(e) || !nzchar(trimws(e))) return(NA_character_)
    # the time limit: error is the limit's own sentence ("timed out after 3600s")
    if (o %in% c("timed_out", "skipped_time_limit")) return(shorten(e))
    line <- .repro_error_line(e, python = python, max_chars = max_chars)
    if (!nzchar(line)) line <- .repro_error_line(e, python = !python, max_chars = max_chars)
    if (!nzchar(line)) {
      lines <- trimws(strsplit(e, "\r?\n")[[1]])
      lines <- lines[nzchar(lines) & !grepl("^(Execution halted|Calls:|Backtrace:)", lines)]
      line <- if (length(lines)) shorten(lines[[length(lines)]]) else ""
    }
    if (o %in% "needs_internet" && !grepl("https?://", line, ignore.case = TRUE)) {
      url <- regmatches(paste(e, stderr[[i]]), regexpr(url_pat, paste(e, stderr[[i]]), perl = TRUE))
      if (length(url)) line <- shorten(paste0(line, " (", url, ")"))
    }
    if (nzchar(line)) line else NA_character_
  }, character(1))
}

# Why a script did not run through, as one word, so reasons need not be recovered
# from messages afterwards (#568, item 24). NA for what is not a failure of the script.
.repro_failure_reason <- function(outcome, msg) {
  msg <- ifelse(is.na(msg), "", msg)
  has <- function(pat) grepl(pat, msg, perl = TRUE)
  out <- rep(NA_character_, length(outcome))
  out[outcome %in% c("dependency_unavailable")] <- "package"
  out[outcome %in% c("not_parsed", "python2")] <- "syntax"
  out[outcome %in% c("timed_out", "skipped_time_limit")] <- "time"
  out[outcome %in% c("needs_a_person")] <- "interactive"
  out[outcome %in% c("needs_internet")] <- "internet"
  out[outcome %in% c("out_of_memory")] <- "environment"   # #578, item 8
  # a download that was too large, or still arriving when the time ran out
  out[outcome %in% c("download_too_large")] <- "download"
  out[outcome %in% c("timed_out") & has("while a download was still arriving")] <- "download"
  out[outcome %in% c("skipped_missing_inputs")] <- "file"
  # A Python module that exists only on one platform (Google Colab, Kaggle,
  # Windows, OpenSAFELY): the script can be checked only there, so neither a
  # package that was not available nor an error of the code (#580, #648; in the
  # medRxiv runs google.colab, win32com and ehrql).
  out[outcome %in% c("errored", "dependency_unavailable") & !is.na(.repro_platform_of(msg))] <- "platform"
  # A file of a package of the code, which imports its other files with "from .",
  # run on its own: Python runs such a file only as a module of its package
  # (python -m package.module), so this says how the run started it, not that a
  # package was missing (#580, #648; 8 of 620 medRxiv papers)
  out[outcome %in% "errored" & has("attempted relative import (?:with no known parent package|beyond top-level package)")] <-
    "how_to_run"
  err <- outcome == "errored"
  set <- function(pat, label) out[err & is.na(out) & has(pat)] <<- label
  # stopped by the memory limit of the run (see .repro_oom_text()), before any
  # message the script's own output happens to contain
  set("was stopped for using more than the memory limit", "environment")
  # The reason comes from the error that stopped the script, not from a warning
  # before it: "object 'egg_hatching_date' not found" after a warning on
  # "TIFFOpen: C://your.file.directory/Figure1.tiff" was counted as a missing
  # file (10.1111/1365-2435.12953; #575, item 10). R's "cannot open the
  # connection" names no file, so the warnings, which do, count then; so does
  # the whole output when no error line is found (a crash, a time limit).
  full <- msg
  msg <- vapply(msg, function(m) {
    e <- .repro_error_line(m, max_chars = 5000)
    if (!nzchar(e)) e <- .repro_error_line(m, python = TRUE, max_chars = 5000)
    if (!nzchar(e) || grepl("cannot open the connection", e, fixed = TRUE)) m else e
  }, character(1), USE.NAMES = FALSE)
  # provided by Snakemake when it runs the script, so only there
  set("object 'snakemake' not found|name 'snakemake' is not defined", "environment")
  # a setting from the authors' computer that a deposit cannot hold: an
  # environment variable with the place of restricted data, or a personal key
  # for an online service ("LEVELS_DB is not set", "ANTHROPIC_API_KEY
  # environment variable is required", openai's "Missing credentials") (#648)
  set(paste0("\\b[A-Z][A-Z0-9]*_[A-Z0-9_]+\\b[^\n]{0,40}?\\b(?:is not set|not set\\b|is required|must be set)|",
             "environment variable[^\n]{0,60}?\\b(?:is not set|not set|is required|must be set|missing)|",
             "[Ss]et the [^\n]{0,40}?environment variable|Missing credentials|api[_ ]?key[^\n]{0,40}?(?:not set|missing|required)|",
             # a key, token or password the authors' own message asks for
             # ("ERROR: set ZENODO_TOKEN", "Either set OPENAI_API_KEY"), a
             # cloud sign-in (Google's "default credentials were not found"),
             # and a variable a platform sets, read from the environment
             # (All of Us: KeyError: 'WORKSPACE_CDR') (#648, K4)
             "(?i:\\b(?:set|provide|missing|export|define)\\b)[^\n]{0,40}?\\b[A-Z][A-Z0-9]*_(?:[A-Z0-9]+_)*",
             "(?:KEY|TOKEN|SECRET|PASSWORD|CREDENTIALS?|API)\\b|",
             "DefaultCredentialsError|default credentials were not found|",
             "could not automatically determine credentials"),
      "settings")
  out[err & is.na(out) & has("KeyError: '[A-Z][A-Z0-9_]{2,}'") &
        grepl("environ|os\\.py", full, perl = TRUE)] <- "settings"
  # also a package version that another package finds too old ("namespace
  # 'xfun' 0.52 is already loaded, but >= 0.54 is required"; #652)
  set("there is no package called|ModuleNotFoundError|No module named|ImportError|package or namespace|Error: package |is (?:being|already) loaded, but >=", "package")
  # a package that another package loads only when one of its functions is
  # used, so the run did not install it: "Please install the 'cmdstanr'
  # package", 'The package "broom.helpers" (>= 1.20.0) is required' (#648)
  set(paste0("[Pp]lease install the ['\"`\u2018][^'\"`\u2019]+['\"`\u2019] package|",
             "[Tt]he package ['\"`\u2018][^'\"`\u2019]+['\"`\u2019] (?:\\([^)]*\\) )?is required|",
             "requires the ['\"`\u2018][^'\"`\u2019]+['\"`\u2019] package"), "package")
  # a program our run does not have (git, pandoc, Chrome): a gap in our run
  out[err & is.na(out) & !is.na(.repro_missing_program(full))] <- "environment"
  # "does not exist" only of a file: Stan's "variable does not exist" is not one
  # (10.1111/1365-2435.14436; #575, item 10)
  file_pat <- paste0("cannot open the connection|cannot open file|No such file|FileNotFoundError|",
                     "(?:[Ff]ile|[Pp]ath|[Dd]irectory|[Ff]older|['\"\u2018\u2019`])[^\n]{0,300}?does not exist|",
                     "does not exist:? *['\"\u2018`/~.]|Cannot find the file|Could not find a root|cannot open compressed|",
                     # "Data file not found: x", "model file(s) not found", h5py's
                     # "unable to open file", ggsave's "Cannot find directory",
                     # sf's "The file doesn't seem to exist" (#648)
                     "[Ff]ile(?:\\(s\\)|s)? not found|[Uu]nable to open file|",
                     "[Cc]annot find (?:the )?(?:directory|folder)|doesn't seem to exist")
  # a file error after a program could not be started is about the program
  # (#575, item 7): "Output file does not exist. Unable to find or run mark.exe"
  out[err & is.na(out) & has(file_pat) & !is.na(.repro_missing_program(full))] <- "environment"
  set(file_pat, "file")
  # a function only R for Windows has, which the run's Linux lacks: the plot
  # windows (windows(), win.graph(), bringToTop()), its own plot files and fonts.
  # Without this, "could not find function \"windows\"" counted as something the
  # code does not define (#580).
  set(paste0("could not find function \"(?:windows|win\\.graph|win\\.metafile|win\\.print|",
             "bringToTop|msgWindow|windowsFonts?)\""), "environment")
  # names Jupyter itself provides to a notebook, run here as plain Python
  # (ufpgn_v1's display(); #648)
  set("name '(?:display|get_ipython)' is not defined", "environment")
  set("object '[^']*' not found|could not find function|NameError|is not defined", "undefined")
  set("SyntaxError|IndentationError", "syntax")
  set(paste0("shared object|ImproperlyConfigured|cannot cache function|cannot open display|X11|",
             "can only print from a screen device|unable to start data viewer"), "environment")
  # R itself crashed, in a package's compiled code: rgeos, installed from the
  # CRAN Archive, crashes on every geometry against the GEOS of the image (#568)
  set("caught segfault|Segmentation fault|core dumped|caught illegal operation", "environment")
  out[err & is.na(out) & !grepl("\\S", msg)] <- "no_message"
  out[err & is.na(out)] <- "other"
  out
}

# Which run results are of code recovered from a knitted report (`from_report`,
# file names) and stopped on what would otherwise count against the code: a
# file, a name not defined, a syntax error, or another error. A knitted report
# leaves out the chunks it does not show (echo = FALSE, include = FALSE), so
# such code is incomplete, and its failure says nothing about the authors'
# analysis (#648, K8a).
.repro_from_report_failed <- function(run_results, from_report) {
  if (is.null(run_results) || !nrow(run_results) || !length(from_report)) return(rep(FALSE, NROW(run_results)))
  run_results$outcome %in% "errored" & run_results$file_name %in% from_report &
    run_results$reason %in% c("file", "undefined", "syntax", "other", "no_message")
}

# The platform a Python module that exists only there belongs to, from an error
# "No module named '<module>'": "Google Colab" (google.colab), "Kaggle"
# (kaggle_secrets and the like), "Windows" (pywin32's win32com, win32api and
# the like; winreg and msvcrt of Python on Windows) or "OpenSAFELY" (ehrql,
# cohortextractor). NA for any other message.
.repro_platform_of <- function(msg) {
  msg <- ifelse(is.na(msg), "", msg)
  mod <- regmatches(msg, regexec("No module named ['\"]([A-Za-z0-9_.]+)['\"]", msg))
  mod <- vapply(mod, function(m) if (length(m) > 1) m[[2]] else "", character(1))
  top <- sub("\\..*$", "", mod)
  out <- rep(NA_character_, length(msg))
  out[grepl("^google\\.colab(\\.|$)", mod)] <- "Google Colab"
  out[grepl("^kaggle_(secrets|datasets|web_client|gcp)$", top)] <- "Kaggle"
  out[top %in% c("win32com", "win32api", "win32con", "win32gui", "win32file", "win32process",
                 "win32clipboard", "pywintypes", "pythoncom", "winreg", "_winreg", "msvcrt")] <- "Windows"
  out[top %in% c("ehrql", "cohortextractor")] <- "OpenSAFELY"
  out
}

# Which of the files `fnames` the code names: the file's name in quotes, alone or
# at the end of a path ("../data/rawdata.sav"), without regard to capitals
# (#695, point 42). `code_text` is the lines of all the code.
.repro_named_in_code <- function(fnames, code_text) {
  if (!length(fnames)) return(logical(0))
  txt <- tolower(paste(code_text, collapse = "\n"))
  vapply(tolower(basename(gsub("\\\\", "/", fnames))), function(b)
    grepl(paste0("[\"'/\\\\]\\Q", b, "\\E[\"']"), txt, perl = TRUE),
    logical(1), USE.NAMES = FALSE)
}

# The summary of a paper with no R or Python code to run, which names the
# repositories an earlier check refused for their number of files (#706): such a
# repository may hold code that was never looked at.
.repro_no_code_text <- function(non_r_note = "", count_refused = NULL) {
  paste0("We found no R or Python code files to assess for reproducibility.", non_r_note,
         if (NROW(count_refused) && "message" %in% names(count_refused))
           paste0(" ", paste(count_refused$message, collapse = " ")) else "")
}

# The packages the code loads that are on neither CRAN nor Bioconductor and that
# the install found nowhere else, since the code does not say where they come from
# (#389). character(0) when there are none.
.repro_source_unknown <- function(install_results) {
  if (is.null(install_results) || !nrow(install_results) || !"category" %in% names(install_results))
    return(character(0))
  unique(install_results$package[!install_results$installed &
                                   install_results$category %in% "source_unknown"])
}

# The report's sentence on the packages installed before the run. It named
# every package tried as installed, also those that failed: "6 succeeded, 1
# failed. matplotlib, monai, ... were installed." (#648)
.repro_install_sentence <- function(install_results, pip = FALSE) {
  ok <- install_results$package[install_results$installed %in% TRUE]
  n_ok <- length(ok)
  n_fail <- nrow(install_results) - n_ok
  paste0(sprintf("Dependencies were installed into a throwaway library before running%s: %d succeeded, %d failed.",
                 if (pip) " (`pip install`)" else "", n_ok, n_fail),
         if (n_ok) sprintf(" %s %s installed.", paste(ok, collapse = ", "), plural(n_ok, "was", "were")) else "")
}

.repro_source_unknown_text <- function(pkgs) {
  if (!length(pkgs)) return(NULL)
  n <- length(pkgs)
  sprintf(paste0("**%d package%s the code loads %s not on CRAN or Bioconductor, and the code ",
                 "does not say where %s from**: %s. We also looked in the CRAN Archive, on ",
                 "R-Forge, on R-universe and in a list of known places. Saying where to install %s from, ",
                 "such as with `remotes::install_github()` or in the README, solves this."),
          n, plural(n), plural(n, "is", "are"), plural(n, "it comes", "they come"),
          paste(sprintf("`%s`", pkgs), collapse = ", "), plural(n, "it", "them"))
}

# Every reason .repro_failure_reason() gives, so each paper's row of summary_table
# has the same columns, also for a reason none of its scripts had.
.repro_reason_levels <- c("file", "package", "undefined", "syntax", "environment",
                          "settings", "platform", "how_to_run", "from_report", "internet", "download",
                          "interactive", "time", "no_message", "other")

# Outcomes of files that are not scripts with a result of their own: run by
# another script, files of software or of functions only, not downloaded,
# empty. The summary counted them as scripts run: "0 of 5 scripts ran" when 4
# were files of a package that were rightly not run (#648).
.repro_not_own_outcomes <- c("run_by_source", "run_by_import", "jags_model", "not_r_content",
                             "static_jags_model", "static_not_r_content",
                             "defines_functions", "not_analysis",
                             "static_defines_functions", "static_not_analysis",
                             "not_downloaded", "empty", "static_empty")
# The rows of `install_results` when the install itself stopped with an
# error (Docker not reachable, a library folder that cannot be written):
# every package of `install_deps` as not installed, with the error as its
# message and the category "install_error" (P2-16).
.repro_install_error_rows <- function(install_deps, msg) {
  n <- nrow(install_deps)
  data.frame(package = install_deps$package,
             source = install_deps$source %||% rep(NA_character_, n),
             installed = rep(FALSE, n),
             message = rep(paste("the installation stopped on our side:", msg), n),
             via_archive = rep(FALSE, n), category = rep("install_error", n),
             version_recorded = as.character(install_deps$version %||% rep(NA_character_, n)),
             version_installed = rep(NA_character_, n), version_note = rep("", n))
}

# The same, with a Docker failure and a file not read on our side: what the
# per-paper counts (.repro_run_counts()) and the table by repository
# (.repro_by_repository()) leave out. Each had a list of its own, and the
# table counted a Docker failure and an unread file as scripts that failed
# (P-12).
.repro_not_counted_outcomes <- c(.repro_not_own_outcomes, "docker_failed", "not_read")
# Outcomes of scripts that were started. The summary said "We assessed AND ran
# 32 Python code files" when none was started (#648).
.repro_started_outcomes <- c("ran_ok", "errored", "timed_out", "needs_a_person", "needs_internet",
                             "download_too_large", "out_of_memory")

# What the run of each script says about the code (#580), in five groups, so
# that a script that does not reproduce is kept apart from one the check could
# not test:
# - "ran": it ran to the end;
# - "code_error": it did not reproduce: it stopped with an error of the code or
#   the deposit (a file it reads, something it does not define), could not be
#   read, is Python 2 code, or needs a file the deposit does not hold;
# - "dependency": a package or a program was not available: a package that
#   could not be installed or was not loaded ("there is no package called"), a
#   program outside R and Python, a system library ("shared object"), or R
#   crashing in a package's compiled code, which comes from a system library
#   of our computer that does not match the package (#652);
# - "time": it did not finish within the time limit for one script, or was not
#   started because the time for all scripts together had run out;
# - "not_checkable": it could not be checked automatically, because it needs a
#   person, the internet, a key or another setting of the authors' computer,
#   one platform (Google Colab, Kaggle, Windows, OpenSAFELY), more memory than
#   the run allows, a download that was too large, a file we did not download,
#   a screen, or a program that runs it (Snakemake), or it is a file of a
#   package of the code that Python runs only as a module of that package.
# NA for what is not a result of the script itself: a file run inside another
# script, a file that is not an analysis, a file not read, and a Docker failure,
# which says nothing about the code. `reason` is .repro_failure_reason()'s, and
# `msg` the script's output, which tells a missing program or system library
# apart from the other needs of the reason "environment".
.repro_check_groups <- c("ran", "code_error", "dependency", "time", "not_checkable")
.repro_check_group <- function(outcome, reason = NULL, msg = NULL) {
  n <- length(outcome)
  if (!n) return(character(0))
  reason <- rep_len(reason %||% NA_character_, n)
  msg <- rep_len(msg %||% "", n)
  msg[is.na(msg)] <- ""
  err <- outcome %in% "errored"
  out <- rep(NA_character_, n)
  out[outcome %in% "ran_ok"] <- "ran"
  out[outcome %in% c("errored", "not_parsed", "python2", "skipped_missing_inputs")] <- "code_error"
  out[outcome %in% "dependency_unavailable" | (err & reason %in% "package")] <- "dependency"
  out[outcome %in% c("timed_out", "skipped_time_limit")] <- "time"
  out[outcome %in% c("needs_a_person", "needs_internet", "out_of_memory", "download_too_large",
                     "not_downloaded")] <- "not_checkable"
  out[err & reason %in% c("settings", "internet", "interactive", "download")] <- "not_checkable"
  # a module of one platform, or a file of a package run on its own, also when
  # the install tried to find the module as a package
  out[outcome %in% c("errored", "dependency_unavailable") & reason %in% c("platform", "how_to_run", "from_report")] <-
    "not_checkable"
  env <- err & reason %in% "environment"
  missing_software <- env & !.repro_out_of_memory(msg) &
    (!is.na(.repro_missing_program(msg)) |
       grepl("shared object|caught segfault|Segmentation fault|core dumped|caught illegal operation",
             msg, perl = TRUE))
  out[missing_software] <- "dependency"
  out[env & !missing_software] <- "not_checkable"
  out
}

# The module summary's sentence on the scripts that did not run to the end,
# by group (#580): "Of the others, 2 did not reproduce, 1 could not run because
# a package or program was not available, and 1 could not be checked
# automatically." Only scripts with a result of their own count (as in "3 of 6
# scripts ran without error"), and not a Docker failure. NULL when there are none.
.repro_groups_sentence <- function(run_results) {
  if (is.null(run_results) || !nrow(run_results)) return(NULL)
  oc <- run_results$outcome
  group <- run_results$checked %||% .repro_check_group(
    oc, run_results$reason, paste(run_results$error %||% "", run_results$stderr %||% ""))
  own <- !oc %in% .repro_not_own_outcomes
  n <- vapply(c("code_error", "dependency", "time", "not_checkable"),
              function(g) sum(own & group %in% g), integer(1))
  parts <- c(code_error = "did not reproduce",
             dependency = "could not run because a package or program was not available",
             time = "did not finish within the time limit",
             not_checkable = "could not be checked automatically")
  parts <- sprintf("%d %s", n, parts)[n > 0]
  if (!length(parts)) return(NULL)
  if (length(parts) > 1) parts <- c(parts[-length(parts)], paste("and", parts[[length(parts)]]))
  paste0("Of the others, ", paste(parts, collapse = if (length(parts) > 2) ", " else " "), ".")
}

# The light after a run of one language, from the light before it (`tl`, from
# the files the code reads) and the scripts' outcomes and reasons. A script
# that stopped on an error of the code makes it red. Yellow, when nothing is
# red: a script whose package or program was not available, that ran past a
# time limit (a slow analysis is not an error of the code; a time-out alone
# made 5 papers red, #648), or that could not be checked automatically (see
# .repro_check_group(); #580); a Docker failure or a file not read on our
# side; and a run in which no script ran to the end, which was green when
# every script was set aside or could not install its packages (#648).
.repro_run_light <- function(tl, run_results) {
  if (is.null(run_results) || !nrow(run_results)) return(tl)
  oc <- run_results$outcome
  group <- run_results$checked %||% .repro_check_group(
    oc, run_results$reason, paste(run_results$error %||% "", run_results$stderr %||% ""))
  if (any(oc %in% "errored" & group %in% "code_error")) return("red")
  unfinished <- any(group %in% c("dependency", "time", "not_checkable")) ||
    any(oc %in% c("docker_failed", "not_read")) ||
    !any(oc %in% c("ran_ok", "run_by_source", "run_by_import"))
  if (unfinished && identical(tl, "green")) "yellow" else tl
}

# Per-paper counts for summary_table (#568, item 24): the scripts with a result
# of their own, the files of software that were not run (not analyses, counted
# apart), and for each reason how many scripts did not run through for it. A
# sourced or imported file, a model or function file, an empty file, and a Docker
# failure or a file not read on our side are not scripts with a result of their
# own, nor is a script that stopped on
# a file we did not download (counted apart as well). NA when nothing was run.
# Also, per group of .repro_check_group(), how many of these scripts are in it
# (`repro_ran_n`, `repro_code_error_n`, `repro_dependency_n`, `repro_time_n`,
# `repro_not_checkable_n`; #580).
.repro_run_counts <- function(run_results) {
  cols <- c("repro_scripts_n", "repro_not_analysis_n", "repro_not_downloaded_n",
            paste0("repro_", .repro_check_groups, "_n"),
            paste0("repro_fail_", .repro_reason_levels))
  if (is.null(run_results) || !nrow(run_results) || !"outcome" %in% names(run_results))
    return(as.data.frame(as.list(stats::setNames(rep(NA_integer_, length(cols)), cols))))
  outcome <- run_results$outcome
  reason <- if ("reason" %in% names(run_results)) run_results$reason else
    .repro_failure_reason(outcome, paste(run_results$error, run_results$stderr))
  counted <- !outcome %in% .repro_not_counted_outcomes & !is.na(outcome)
  fails <- vapply(.repro_reason_levels, function(r) sum(counted & reason %in% r), integer(1))
  group <- run_results$checked %||% .repro_check_group(
    outcome, reason, paste(run_results$error %||% "", run_results$stderr %||% ""))
  groups <- vapply(.repro_check_groups, function(g) sum(counted & group %in% g), integer(1))
  as.data.frame(as.list(stats::setNames(
    c(sum(counted), sum(outcome %in% "not_analysis"), sum(outcome %in% "not_downloaded"), groups, fails),
    cols)))
}

# One line per repository when a paper links several, so a reader can see when the
# failures lie in one of them, such as software by others that the paper only uses.
# Nothing is left out or labelled: a repository whose owner is no author is often the
# authors' own, and skipping those would hide 575 real failures (#568, item 8).
.repro_by_repository <- function(table) {
  if (is.null(table) || !nrow(table) || !all(c("repo_name", "outcome") %in% names(table))) return(NULL)
  counted <- !table$outcome %in% .repro_not_counted_outcomes & !is.na(table$outcome)
  repos <- table$repo_name[counted]
  if (length(unique(repos[!is.na(repos)])) < 2) return(NULL)
  ok <- table$outcome[counted] == "ran_ok"
  c("#### Results by repository", scroll_table(data.frame(
    Repository = sort(unique(repos[!is.na(repos)])),
    Scripts = as.integer(table(repos)[sort(unique(repos[!is.na(repos)]))]),
    `Ran to the end` = vapply(sort(unique(repos[!is.na(repos)])), function(r) sum(ok & repos %in% r), integer(1), USE.NAMES = FALSE),
    check.names = FALSE), maxrows = 10))
}

# What the deposit does not hold, for the scripts that did not run through, with
# scripts apart from data: authors can act on this (#568, item 23). NULL when none.
.repro_absent_report <- function(absent) {
  absent <- absent[absent$status == "absent" & is.na(absent$similar_to), , drop = FALSE]
  if (!nrow(absent)) return(NULL)
  is_code <- grepl("\\.(r|rmd|qmd|py|ipynb|stan|jags|bugs)$", absent$basename, ignore.case = TRUE)
  list_some <- function(x) paste0(paste(sprintf("`%s`", utils::head(x, 25)), collapse = ", "),
                                  if (length(x) > 25) sprintf(" and %d more", length(x) - 25) else "")
  c("#### Files the deposit does not hold",
    if (any(!is_code)) sprintf(
      "The scripts that did not run through read %d data file%s that %s not in the deposit, and no script of the deposit writes: %s.",
      sum(!is_code), plural(sum(!is_code)), plural(sum(!is_code), "is", "are"), list_some(absent$basename[!is_code])),
    if (any(is_code)) sprintf(
      "They also run %d script%s that %s not in the deposit: %s.",
      sum(is_code), plural(sum(is_code)), plural(sum(is_code), "is", "are"), list_some(absent$basename[is_code])))
}

# Whether a run's error shows that the script waited for a person.
# Whether a script is a program that needs arguments from the person running it,
# and stopped for want of them: its code reads command-line arguments and its
# error points at them. In R the call that failed names `args[`/`argv[` or
# commandArgs(); in Python argparse says which are required, or the failing line
# (which Python prints) reads sys.argv or parse_args(). 53 failed scripts in 8
# papers of the corpus read arguments, as in 10.1111/2041-210X.13845 (PyRate) and
# 10.1111/2041-210X.13721 (#568). `code` is a list of the scripts' lines.
# A program that prints how to use it, on its standard output (`out`) or in its
# error, also stopped for want of arguments: 45 tools of the Stacks pipeline of
# 10.1111/1365-2656.13545 print "Usage: ./extract_first_snp.py input_vcf
# output_vcf" when sys.argv is short, and stop without a message, and an R
# script with optparse prints its help before stop() (#578, item 6). In R,
# optparse, argparser and docopt read arguments too.
.repro_needs_arguments <- function(code, txt, lang = "R", out = NULL) {
  txt <- txt %||% rep("", length(code))
  txt[is.na(txt)] <- ""
  out <- if (is.null(out)) rep("", length(txt)) else ifelse(is.na(out), "", out)
  reads <- vapply(code, function(s) grepl(
    if (identical(lang, "Python")) "argparse|sys[.]argv|getopt|docopt|click[.](command|argument|option)"
    else "commandArgs[(]|optparse|OptionParser[(]|parse_args[(]|argparser::|arg_parser[(]|docopt[(]",
    paste(s, collapse = "\n"), perl = TRUE), logical(1))
  # The script's own message about its arguments, in either language: "Provide
  # the file index as the first command-line argument", "--units is required",
  # argparse's "error: one of --synthetic / --real is required", "One of -x,
  # -y, or -z should be given" (#648)
  own <- paste0("command[- ]line arguments?\\b|",
                "(?:^|[\\s'\"`])--?[A-Za-z][\\w-]*\\b[^\n]{0,60}?\\b(?:is|are) required|",
                "\\b[Oo]ne of --?[A-Za-z][\\w-]*|",
                "--?[A-Za-z][\\w-]*\\b[^\n]{0,60}?\\b(?:should|must) be (?:given|specified|provided|supplied)")
  points <- if (identical(lang, "Python"))
    grepl(paste0("the following arguments are required|: error: (argument|unrecognized arguments|one of)|",
                 "Use '-h'|sys[.]argv\\[|parse_args\\(|", own), txt, perl = TRUE)
  else grepl(paste0("Error in [^\n:]*(\\bargs?\\[|\\bargv\\[|commandArgs)|", own), txt, perl = TRUE)
  usage <- grepl("(?im)^\\s*usage\\s*:|Show this help message and exit", paste(txt, out), perl = TRUE)
  if (identical(lang, "Python")) return(unname(reads & (points | usage)))
  # In R, a script that stopped at its own check of how many arguments it got,
  # whatever its message says: `if (length(args) != 3) stop("...")`. Its message
  # ("Provide (only) signal strength for the analysis") named no argument (#593)
  own_check <- vapply(seq_along(code), function(i)
    .repro_stopped_at_arg_check(code[[i]], txt[i]), logical(1))
  # A script that indexes `args` it never assigned, as a file a driver script
  # sources after setting `args`: R then finds its own args() function, and the
  # script stops on "object of type 'closure' is not subsettable" (#593)
  closure <- grepl("Error in args\\[[^\n]*object of type 'closure' is not subsettable", txt, perl = TRUE) &
    vapply(code, function(s) {
      s <- sub("#.*$", "", unlist(strsplit(paste(s, collapse = "\n"), "\n", fixed = TRUE)))
      any(grepl("\\bargs\\s*\\[", s, perl = TRUE)) &&
        !any(grepl("(^|[^A-Za-z0-9._])args\\s*(<-|=[^=])|assign\\(\\s*['\"]args['\"]", s, perl = TRUE))
    }, logical(1))
  unname((reads & (points | usage | own_check)) | closure)
}

# Whether an R script stopped at its own check of the number of command-line
# arguments: the message it stopped with is in a stop() or quit() call within
# three lines after a test of length() of the variable it assigned from
# commandArgs(). `lines` are the script's lines, `txt` its error.
.repro_stopped_at_arg_check <- function(lines, txt) {
  if (is.na(txt) || !nzchar(txt) || !length(lines)) return(FALSE)
  lines <- strsplit(paste(as.character(lines), collapse = "\n"), "\n", fixed = TRUE)[[1]]
  var_pat <- "([A-Za-z.][A-Za-z0-9._]*)\\s*(?:<-|=)\\s*commandArgs\\s*\\("
  assigned <- regmatches(lines, regexpr(var_pat, lines, perl = TRUE))
  vars <- unique(sub(paste0("^", var_pat, ".*"), "\\1", assigned, perl = TRUE))
  if (!length(vars)) return(FALSE)
  msg <- regmatches(txt, regexpr("(?m)^Error: [^\n]+", txt, perl = TRUE))
  if (!length(msg)) return(FALSE)
  msg <- trimws(substr(sub("^Error: ", "", msg[1]), 1, 40))
  if (nchar(msg) < 5) return(FALSE)
  stops <- which(grepl("\\b(stop|quit)\\s*\\(", lines, perl = TRUE) &
                   grepl(msg, lines, fixed = TRUE))
  len_pat <- paste0("\\blength\\s*\\(\\s*(", paste(gsub(".", "\\.", vars, fixed = TRUE), collapse = "|"), ")\\s*\\)")
  any(vapply(stops, function(s) any(grepl(len_pat, lines[max(1, s - 3):s], perl = TRUE)), logical(1)))
}

.repro_needs_person_error <- function(txt) {
  grepl(paste0("file choice cancelled|invalid 'description' argument|menu\\(\\) cannot be used non-interactively|",
               "could not find function \"(choose\\.files|choose\\.dir)\"|",
               "RStudio not running|tcltk|EOFError: EOF when reading a line|",
               "no display name and no \\$DISPLAY|couldn't connect to display|",
               # read.table("clipboard"): what a person copied (10.1111/1365-2656.14113)
               "for the clipboard must be|clipboard cannot be opened"),
        txt %||% "", perl = TRUE)
}

# Replace the calls of groundhog, checkpoint and renv in a script, since they
# would install packages themselves, which needs the network that is off during
# a Docker run, and put them outside the library the run uses. renv::restore()
# stopped a run for this reason (#523, item 4). The packages are installed
# before the run (see .repro_recorded_plan()), so:
# groundhog.library() becomes library(); renv::*(), checkpoint() and the calls that
# load or set up these packages become a statement that does nothing and names
# what was removed; require(renv) becomes TRUE, so that
# `if (!require(renv)) install.packages("renv")` installs nothing.
#
# The whole text, not line by line: a call can run over several lines. Text that
# cannot be searched is returned as it is. Returns list(txt, n = the number
# replaced).
.repro_neutralise_env_calls <- function(txt) {
  if (!length(txt)) return(list(txt = txt, n = 0L))
  joined <- paste(txt, collapse = "\n")
  args_pat <- "(?:[^()]++|\\((?:[^()]++|\\([^()]*+\\))*+\\))*+"
  n <- 0L
  swap <- function(joined, pat, repl) {
    m <- gregexpr(pat, joined, perl = TRUE)
    calls <- regmatches(joined, m)[[1]]
    if (!length(calls)) return(joined)
    n <<- n + length(calls)
    regmatches(joined, m) <- list(vapply(calls, repl, character(1), USE.NAMES = FALSE))
    joined
  }
  removed <- function(name) function(call)
    sprintf('invisible("reproducibility_check removed %s")', name)
  out <- tryCatch({
    vars <- .code_char_vector_vars(txt)
    joined <- swap(joined, paste0("(?<![\\w.])(?:groundhog::)?groundhog\\.library\\s*\\(", args_pat, "\\)"),
                   function(call) .repro_groundhog_as_library(call, vars))
    joined <- swap(joined, paste0("(?<![\\w.:])(?:groundhog::)?(?:set\\.groundhog\\.folder|meta\\.groundhog)\\s*\\(",
                                  args_pat, "\\)"), removed("a groundhog call"))
    joined <- swap(joined, paste0("(?<![\\w.:])renv::\\w+(?:\\$[\\w.]+)*\\s*\\(", args_pat, "\\)"),
                   removed("an renv call"))
    # A function of the script's own can be called checkpoint(), so only when
    # the script names the package.
    if (grepl("checkpoint::|(?:library|require)\\s*\\(\\s*['\"]?checkpoint", joined, perl = TRUE))
      joined <- swap(joined, paste0("(?<![\\w.:])(?:checkpoint::)?(?:create_|use_)?checkpoint\\s*\\(",
                                    args_pat, "\\)"), removed("a checkpoint call"))
    joined <- swap(joined, "(?<![\\w.])source\\s*\\([^)\n]*renv[^)\n]*activate[^)\n]*\\)+",
                   removed("renv's activate.R"))
    # install.packages() and the like stop on the read-only system and with the
    # network off (82 scripts in 25 papers, #568, item 15), and the module installs
    # what the scripts load before the run. Without quotes, since such a call also
    # stands inside messages: "please run install.packages('x')".
    installers <- paste0("(?:(?:utils|remotes|devtools|BiocManager|pak|renv)::)?",
                         "(?:install\\.packages|update\\.packages|install_github|install_version|install_url|",
                         "install_cran|install_bitbucket|install_local|install_git|biocLite|pkg_install|pak)")
    joined <- swap(joined, paste0("(?<![\\w.:$])", installers, "\\s*\\(", args_pat, "\\)"),
                   function(call) "invisible(NULL)")
    joined <- swap(joined, paste0("(?<![\\w.:$])BiocManager::install\\s*\\(", args_pat, "\\)"),
                   function(call) "invisible(NULL)")
    # as a function name: sapply(pkgs, install.packages)
    joined <- swap(joined, "(?<![\\w.:$\"'])(?:utils::)?install\\.packages(?![\\w.(\"'])", function(call) "invisible")
    joined <- swap(joined, paste0("(?<![\\w.:])(?:pacman::)?p_load\\s*\\(", args_pat, "\\)"),
                   function(call) .repro_p_load_as_library(call, vars))
    tools <- "['\"]?(?:groundhog|checkpoint|renv|pacman|remotes|devtools|BiocManager|pak)['\"]?"
    joined <- swap(joined, paste0("(?<![\\w.:])(?:base::)?(?:requireNamespace|require)\\s*\\(\\s*", tools,
                                  "\\s*(?:,[^()]*)?\\)"), function(call) "TRUE")
    joined <- swap(joined, paste0("(?<![\\w.:])(?:base::)?library\\s*\\(\\s*", tools,
                                  "\\s*(?:,[^()]*)?\\)"), removed("the loading of a package manager"))
    list(txt = strsplit(joined, "\n", fixed = TRUE)[[1]], n = n)
  }, error = function(e) list(txt = txt, n = 0L))
  out
}

# The calls of R code that need a screen, which the run does not have (#580).
# Code written in RStudio or R on Windows always has one, so these calls are
# no error of the code, but they stopped the script: dev.print(),
# dev.copy2pdf() and dev.copy2eps() with "can only print from a screen
# device", savePlot() with "can only copy from 'X11(type="*cairo")' devices",
# x11() with "unable to start device X11cairo", View() with "unable to start
# data viewer", and windows() with "could not find function". The name of each
# call is replaced by a function written in its place, so the script's own
# arguments stay as they are (also over several lines and in a pipe, "df %>%
# View()") and the script keeps its number of lines:
# - dev.print(), dev.copy2pdf(), dev.copy2eps() and savePlot() copy the plot
#   to the file with dev.copy(), which needs no screen, close that copy, and
#   go back to the plot that was open, as the originals do; savePlot()'s type
#   chooses the device ("png" when it names none we have) and is added to a
#   file name without an extension, as R for Windows does;
# - windows(), win.graph(), x11(), X11() and quartz() open nothing: the next
#   plot opens the run's default device, which writes to a file;
# - View() shows nothing.
# Each replacement says what it replaced. Returns list(txt, calls = the name of
# each call replaced, once per call).
.repro_screen_replacements <- local({
  back <- "if (.d %in% grDevices::dev.list()) grDevices::dev.set(.d)"
  copy_to <- function(device) sprintf(paste0(
    "(function(...) { .d <- grDevices::dev.cur(); grDevices::dev.copy(device = %s, ...); ",
    "grDevices::dev.off(); %s; invisible(.d) })"), device, back)
  nothing <- function(name) sprintf(
    "(function(...) invisible(\"reproducibility_check removed %s(), which needs a screen\"))", name)
  c(dev.print = sprintf(paste0(
      "(function(device = grDevices::postscript, ...) { .d <- grDevices::dev.cur(); ",
      "grDevices::dev.copy(device = device, ...); grDevices::dev.off(); %s; invisible(.d) })"), back),
    dev.copy2pdf = sub("(function(...)", "(function(..., out.type = \"pdf\")",
                       copy_to("grDevices::pdf"), fixed = TRUE),
    dev.copy2eps = copy_to("grDevices::postscript"),
    savePlot = paste0(
      "(function(filename = \"Rplot\", type = \"png\", device = grDevices::dev.cur(), ...) { ",
      "type <- type[[1]]; to <- switch(type, jpg = , jpeg = grDevices::jpeg, tif = , tiff = grDevices::tiff, ",
      "bmp = grDevices::bmp, pdf = grDevices::pdf, ps = , eps = grDevices::postscript, grDevices::png); ",
      "if (!grepl(\".\", basename(filename), fixed = TRUE)) filename <- paste0(filename, \".\", type); ",
      ".d <- grDevices::dev.cur(); grDevices::dev.set(device); grDevices::dev.copy(device = to, filename); ",
      "grDevices::dev.off(); ", back, "; invisible(NULL) })"),
    windows = nothing("windows"), win.graph = nothing("win.graph"), x11 = nothing("x11"),
    X11 = nothing("X11"), quartz = nothing("quartz"), View = nothing("View"))
})

.repro_replace_screen_calls <- function(txt) {
  calls <- character(0)
  if (!length(txt)) return(list(txt = txt, calls = calls))
  for (f in names(.repro_screen_replacements)) {
    pat <- paste0("(?<![\\w.:$@])(?:(?:grDevices|utils)::)?", gsub(".", "\\.", f, fixed = TRUE),
                  "(?=\\s*\\()")
    # not in a line that is a comment, which would count a call never made
    hit <- grepl(pat, txt, perl = TRUE) & !grepl("^\\s*#", txt)
    if (!any(hit)) next
    n <- sum(lengths(regmatches(txt[hit], gregexpr(pat, txt[hit], perl = TRUE))))
    calls <- c(calls, rep(paste0(f, "()"), n))
    txt[hit] <- gsub(pat, .repro_screen_replacements[[f]], txt[hit], perl = TRUE)
  }
  list(txt = txt, calls = calls)
}

# The same for a project's .Rprofile, which R runs when it starts: it usually
# holds source("renv/activate.R"), which downloads renv and changes the library
# the run uses. The rest of the file stays, since it can set options the analysis
# relies on. Returns the number of calls replaced.
.repro_neutralise_rprofile <- function(root) {
  # in every folder, since a script can run from its project's folder
  paths <- list.files(root, pattern = "^\\.Rprofile$", recursive = TRUE, all.files = TRUE, full.names = TRUE)
  n <- 0L
  for (path in paths) {
    txt <- tryCatch(.utf8_lines(readLines(path, warn = FALSE)), error = function(e) NULL)
    if (is.null(txt)) next
    res <- .repro_neutralise_env_calls(txt)
    if (res$n > 0) tryCatch(writeLines(res$txt, path), error = function(e) NULL)
    n <- n + res$n
  }
  n
}

# Lines that load other scripts first, in the same session, each from its own run
# folder, since its paths count from there. `run_after` lists by script the scripts
# to load, and `run_tbl` is the repro_write_scripts() result. Errors stop the script,
# as they would have in the authors' session.
.repro_run_after_lines <- function(run_after, run_tbl, root) {
  if (!length(run_after)) return(NULL)
  from_top <- function(p) {
    p <- gsub("\\\\", "/", normalizePath(p, mustWork = FALSE))
    top <- gsub("\\\\", "/", normalizePath(root, mustWork = FALSE))
    if (identical(p, top)) "." else sub(paste0(top, "/"), "", p, fixed = TRUE)
  }
  q <- function(x) paste0('"', gsub('"', '\\\\"', x), '"')
  stats::setNames(lapply(names(run_after), function(user) {
    u <- match(user, run_tbl$file_name)
    vapply(run_after[[user]], function(def) {
      d <- match(def, run_tbl$file_name)
      def_dir <- from_top(run_tbl$run_dir[d])
      to_dir <- .repro_rel_from(if (def_dir == ".") "./x" else file.path(def_dir, "x"), from_top(run_tbl$run_dir[u]))
      to_dir <- if (dirname(to_dir) == ".") "." else dirname(to_dir)
      script <- .repro_rel_from(from_top(run_tbl$script_path[d]), def_dir)
      sprintf('local({ .old <- setwd(%s); on.exit(setwd(.old)); source(%s, local = globalenv()) })  # [reproducibility_check: load the script that defines what this one uses]',
              q(to_dir), q(script))
    }, character(1), USE.NAMES = FALSE)
  }), names(run_after))
}

# Defaults the code was written for that current R lacks, from a script's error
# (#568): before R 4.0, read.csv(), read.table() and data.frame() turned text into
# factors ("'relevel' only for (unordered) factors", "invalid 'labels'"), and
# code written on Windows reads data files in Latin-1 ("invalid multibyte
# string"). options(stringsAsFactors = TRUE) no longer has any effect in R 4.5.
# Four more messages of text that is no longer a factor (#578, item 5):
# "factor level [3] is duplicated" when levels(x) of text is NULL
# (10.1111/1365-2435.13548), droplevels() on text (10.1111/1365-2435.13795),
# arm::standardize()'s "must be either numeric or a factor"
# (10.1002/2688-8319.12171), and plot() of text, "need finite 'xlim' values",
# only with the warning that the text became NA (10.1111/1365-2664.13770):
# without it the message has other causes (10.1111/1365-2435.13388, binnedplot()).
# Returns, for each script that stopped on such an error, "factors", "latin1" or
# both; an empty list when none did.
.repro_old_defaults <- function(run_results) {
  if (is.null(run_results) || !nrow(run_results)) return(list())
  msg <- paste(run_results$error, run_results$stderr)
  stopped <- run_results$outcome %in% "errored"
  factors <- stopped & (grepl(paste0(
    "only for \\(unordered\\) factors|invalid 'labels'; length|",
    "is not a factor|level sets of factors are different|",
    "argument is not a factor|must be a factor|factor level \\[\\d+\\] is duplicated|",
    "no applicable method for '(?:droplevels|levels|relevel|reorder|nlevels)' applied to an object of class \"character\"|",
    "must be either numeric or a factor"), msg, perl = TRUE) |
      (grepl("need finite 'xlim' values", msg, fixed = TRUE) &
         grepl("xy\\.coords[^\n]*(?:\n[^\n]*)?NAs introduced by coercion", msg, perl = TRUE)))
  latin1 <- stopped & grepl("invalid multibyte string|is invalid in this locale|utf8towcs", msg, perl = TRUE)
  out <- lapply(which(factors | latin1), function(i) c(if (factors[i]) "factors", if (latin1[i]) "latin1"))
  stats::setNames(out, run_results$file_name[factors | latin1])
}

# The lines put at the top of a script for .repro_old_defaults()'s defaults. The
# default is changed in R's own functions, not only in the script: before R 4.0 it
# held inside packages too, and in 10.1111/1365-2435.13388 reshape2's dcast() gave
# the dates as text again, so the script still stopped. An argument the code
# gives itself still counts.
.repro_old_default_lines <- function(kinds) {
  c(if ("factors" %in% kinds) paste0(
      'local({ for (w in list(c("base", "data.frame"), c("base", "as.data.frame.character"), ',
      'c("base", "as.data.frame.list"), c("base", "rbind.data.frame"), c("base", "cbind.data.frame"), ',
      'c("utils", "read.table"))) for (env in list(asNamespace(w[1]), as.environment(paste0("package:", w[1])))) { ',
      'if (!exists(w[2], envir = env, inherits = FALSE)) next; f <- get(w[2], envir = env); ',
      'if (!"stringsAsFactors" %in% names(formals(f))) next; formals(f)$stringsAsFactors <- TRUE; ',
      'unlockBinding(w[2], env); assign(w[2], f, envir = env); lockBinding(w[2], env) } })',
      "  # [reproducibility_check: text read as factors, as before R 4.0]"),
    if ("latin1" %in% kinds)
      'options(encoding = "latin1")  # [reproducibility_check: data files written on Windows, in Latin-1]')
}

# The report's sentence on the scripts run again with the old defaults, and which
# of them then ran to the end.
.repro_old_defaults_text <- function(used, ran_ok = character(0)) {
  if (!length(used)) return(NULL)
  n <- length(used)
  kinds <- unique(unlist(used))
  what <- c(factors = "text read as factors, as R did before version 4.0",
            latin1 = "data files read as Latin-1, as written on Windows")[kinds]
  ok <- intersect(names(used), ran_ok)
  fix <- c(factors = "`stringsAsFactors = TRUE`", latin1 = "`fileEncoding = \"latin1\"`")[kinds]
  paste0(sprintf(" **%d script%s ran again with a default R had when the code was written** (%s), because %s, or a script that writes a file %s, stopped on a default that has changed since: %s.",
                 n, plural(n), paste(what, collapse = "; "), plural(n, "it", "they"),
                 plural(n, "it reads", "they read"), paste(names(used), collapse = ", ")),
         if (length(ok)) sprintf(" %s then ran to the end: %s.",
                                 plural(length(ok), "It", "These"), paste(ok, collapse = ", ")) else "",
         sprintf(" Setting %s in the code itself solves this.", paste(fix, collapse = " or ")))
}

# The paper with the outputs of the modules run before, in the shape module_run()
# hands on along a chain: the last output, with the paper and every output under
# `prev_outputs`, so a module run from inside another finds them with
# get_prev_outputs(). `prev` is module_run()'s `.__mc__prev_outputs`; the paper
# alone when there is none (#759).
.repro_chain_paper <- function(paper, prev) {
  if (!length(prev)) return(paper)
  last <- prev[[length(prev)]]
  last$paper <- paper
  last$module <- last$module %||% names(prev)[[length(prev)]]
  last$summary_table <- if (.is_paper_list(paper)) {
    data.frame(paper_id = names(paper) %||% character(0), stringsAsFactors = FALSE)
  } else {
    data.frame(paper_id = paper$paper_id %||% NA_character_, stringsAsFactors = FALSE)
  }
  last$prev_outputs <- prev
  class(last) <- "metacheck_module_output"
  last
}

# Which write calls leave the package: `wr` is a .repro_redirect_writes() result
# and `run_dir` the folder the script runs from, from the top. A write to an
# absolute path or to `~` leaves it; a relative path is counted from `run_dir`,
# and leaves only when it ends above the top. Every path with "../" counted as
# leaving, so "../data/clean.csv" written from code/ went to output/, and a
# later script reading data/clean.csv found an old copy or nothing (#759). A
# built path or a variable is judged by its first quoted part that holds a folder.
.repro_write_leaves <- function(wr, run_dir = ".") {
  vapply(seq_len(nrow(wr)), function(k) {
    p <- wr$target[k]
    if (is.na(p)) {
      q <- regmatches(wr$call_text[k], gregexpr("[\"'][^\"'\n]*[/\\\\][^\"'\n]*[\"']", wr$call_text[k]))[[1]]
      if (!length(q)) return(FALSE)
      p <- gsub("^[\"']|[\"']$", "", q[[1]])
    }
    p <- gsub("\\\\", "/", p)
    if (grepl("^([A-Za-z]:/|/|~)", p)) return(TRUE)
    if (!grepl("^\\.\\./", p)) return(FALSE)
    is.na(.repro_norm_rel(if (run_dir %in% c(".", "")) p else file.path(run_dir, p)))
  }, logical(1))
}

# Make the folders of the relative paths in write calls, counted from where the
# script runs. Never above the sandbox. `wr` is a .repro_redirect_writes() result.
# A folder held in a variable that a write call uses counts too, given the
# script's lines `txt`: `dirF <- "../Figures/"` with `ggsave(paste0(dirF,
# "x.png"))` stopped on "Cannot find directory" (10.1111/1365-2435.14353; #568).
.repro_make_write_folders <- function(wr, root, run_dir = ".", txt = NULL) {
  if (!nrow(wr)) return(invisible(NULL))
  quoted <- unlist(regmatches(wr$call_text, gregexpr("[\"'][^\"'\n]*[/\\\\][^\"'\n]*\\.[A-Za-z0-9]{1,8}[\"']", wr$call_text)))
  in_vars <- character(0)
  if (length(txt)) {
    vars <- .repro_simple_string_vars(tryCatch(code_remove_comments(.utf8_lines(txt), "R"),
                                               error = function(e) .utf8_lines(txt)))
    vars <- vars[grepl("[/\\\\]$", vars)]
    used <- vapply(names(vars), function(v)
      any(grepl(paste0("(?<![.\\w])", gsub("\\.", "\\\\.", v), "(?![.\\w])"), wr$call_text, perl = TRUE)),
      logical(1))
    in_vars <- paste0(sub("[/\\\\]+$", "", vars[used]), "/x")
    # a path given as `file =` and the like, to a function not on the list of
    # writers: "tables/duration_LMM_revision.doc" (10.1111/1365-2435.14173)
    named <- unlist(regmatches(txt, gregexpr(
      "\\b(?:file|out|outfile|filename|output)\\s*=\\s*[\"'][^\"'\n]*[/\\\\][^\"'\n]*\\.[A-Za-z0-9]{1,8}[\"']",
      txt, perl = TRUE)))
    in_vars <- c(in_vars, sub("^[^\"']*[\"']", "", sub("[\"']$", "", named)))
  }
  for (q in unique(c(gsub("^[\"']|[\"']$", "", quoted), in_vars))) {
    q <- gsub("\\\\", "/", q)
    if (grepl("^([A-Za-z]:/|/|~)|://", q)) next
    p <- .repro_norm_rel(if (run_dir == ".") q else file.path(run_dir, q))
    if (is.na(p) || dirname(p) == ".") next
    dir.create(file.path(root, .portable_path(dirname(p))), recursive = TRUE, showWarnings = FALSE)
  }
  invisible(NULL)
}

#' Write path-rewritten scripts into the materialised layout
#'
#' Each script's referenced data paths are rewritten to their Psych-DS target
#' (via the per-file `repro_rewrite_paths()` result) so that, run from `root`,
#' the reads/writes resolve against the materialised tree. The rewritten script
#' text is written to `root/<script target_path>` (or, when the plan has no
#' target for the script itself, to `root/<basename>` at the top level so it is
#' still runnable). A reference left ambiguous or unmatched is written unchanged
#' — the static report already flagged it.
#'
#' @param code_text_list named list of per-file code text (names are file_names)
#' @param rewrite_list named list of `repro_rewrite_paths()` results, same order
#' @param plan the `psychds_check` table (to find each script's own target_path)
#' @param root the materialised layout root
#'
#' @details
#' A `setwd()` call in analysis code is bad practice: it hardcodes an assumption
#' about where the code runs (often an absolute path on the author's own machine,
#' e.g. `setwd("D:/Dropbox/...")`), and it overrides the working directory the
#' runner sets to the materialised layout — so the script's relative reads then
#' resolve against a directory that does not exist here, and the reproduction
#' fails for a reason that has nothing to do with the analysis. To run the code
#' we therefore **comment out every `setwd()` call** (recorded per file in
#' `setwd_removed` and flagged in the report). The transform is in the same
#' spirit as the path rewriting: it makes the author's script runnable in its new
#' location without changing the analysis. A script that only reproduces after a
#' `setwd()` is removed is reported as "reproducible after ignoring a `setwd()`
#' that should not have been in the code and needs to be fixed".
#'
#' @param inject_libs optional named character vector/list (names are
#'   `file_name`s already present in `code_text_list`) — one or more package
#'   names to inject as `library(<pkg>)` calls at the very top of that
#'   script's text before it is written. Used by the module's corrective
#'   re-run for a `could not find function "X"` error (see
#'   [.repro_missing_fn_pkgs()] for which packages) —
#'   reusing this function's existing text-rewrite plumbing rather than a
#'   separate rewrite path. `NULL` (default) injects nothing, unchanged from
#'   before this parameter existed. R only: there is no Python corrective
#'   re-run (the module's missing-dependency/undefined-name recovery is
#'   namespace-export-based — see `.repro_find_export_pkg()` — with no
#'   equivalent built for Python's `import` statements), so this is ignored
#'   for a file whose `lang` is `"Python"`.
#' @param lang the language each element of `code_text_list` is in: a single
#'   string applied to every file (default `"R"`), or a named character
#'   vector keyed by file_name for a mixed-language set (same shape as
#'   [repro_file_io()]'s own `lang`). Selects the write-redirect function
#'   names ([.repro_redirect_writes()]) and the working-directory override
#'   that is replaced with a statement that does nothing (`setwd()` becomes
#'   `invisible(NULL)` in R, `os.chdir()` becomes `pass` in Python).
#'   Python's font-substitution analogue is deliberately NOT built: an
#'   unavailable font is a matplotlib WARNING with a silent DejaVu Sans
#'   fallback, not the hard "invalid font type" failure
#'   `family =`/`base_family =` causes in R's graphics devices (the actual
#'   reason this transform exists for R) — rewriting Python's many
#'   `rcParams`/`plt.rc()`/`fontdict=` spellings would be solving a failure
#'   mode Python's own ecosystem does not have here.
#'
#' @param script_paths optional character vector, one per element of
#'   `code_text_list`: the path (relative to `root`) to write that script to,
#'   as the package layout ([.repro_package_plan()]) needs. `NULL` (default),
#'   or an `NA` element, places the script by its basename in `plan`, as
#'   before.
#' @param writes_in_place if `TRUE` (the package layout), a write stays where
#'   the code puts it, so a later script finds the file where it expects it;
#'   only a write to an absolute path or out of the package (a relative path
#'   that, counted from the folder the script runs from, ends above the top) is
#'   redirected to `output/`. A quoted relative path whose folder exists from the script's
#'   own folder (or its `.Rproj` folder) but not from the top is first
#'   rewritten to its path from the top, for reads and writes alike.
#'   `FALSE` (default) redirects every write, as before.
#' @param run_dirs optional folder each script runs from, from `root`
#'   (`.repro_run_folders()`), which becomes its `run_dir`. `NULL` (default) runs
#'   every script from `root`.
#' @param prepend optional named list, by file name: lines to put at the top of a
#'   script, such as loading another script first (`.repro_run_after_lines()`).
#' @param replace_env_calls if `TRUE`, the calls to groundhog, checkpoint and renv
#'   in R code are replaced, since packages are installed before the run, and such
#'   a call would need the network (see `.repro_neutralise_env_calls()`).
#'   `FALSE` (default) leaves them.
#' @returns a data frame with `file_name`, `script_path` (absolute path written),
#'   `run_dir` (the working directory a run should use — always `root`),
#'   `setwd_removed` (count of `setwd()`/`os.chdir()` calls replaced with a
#'   statement that does nothing),
#'   `env_calls_replaced` (count of groundhog, checkpoint and renv calls replaced),
#'   `screen_calls_replaced` (the calls that need a screen replaced in R code,
#'   one name per call, joined by "; "; see `.repro_replace_screen_calls()`),
#'   `slashes_fixed` (the quoted Windows paths given `/`, as they were, joined by
#'   "; "; see `.repro_slash_paths()`),
#'   `setwd_folder_removed` (the paths made relative to the working folder
#'   because they lay under the folder of a removed `setwd()`, as
#'   "before -> after", joined by "; "; see `.repro_strip_setwd_folder()`),
#'   `setwd_paths` (comma-joined paths those calls named, for the warning),
#'   `writes_redirected` (the writes sent to `output/`, as "before -> after",
#'   joined by "; "),
#'   `family_replaced` (count of `family =`/`base_family =` named-font
#'   arguments replaced with `"sans"`, so a plot call does not fail with
#'   "invalid font type" for a font not registered on the machine running the
#'   sandbox), `family_detail` (semicolon-joined `<old> -> "sans"` text for
#'   each replacement), and `library_injected` (the package name(s) injected
#'   via `inject_libs` for that file, comma-joined, or `NA` when none was).
#' @export
#' @examples
#' root <- file.path(tempdir(), "scripts_demo")
#' plan <- data.frame(file_name = c("analysis.R", "x.csv"),
#'                    target_path = c("analysis/analysis.R", "data/study-x_data.csv"))
#' code <- list(analysis.R = 'a <- read.csv("x.csv")')
#' rw <- list(analysis.R = repro_rewrite_paths(code$analysis.R, "analysis.R", plan))
#' out <- repro_write_scripts(code, rw, plan, root)
#' readLines(out$script_path)
repro_write_scripts <- function(code_text_list, rewrite_list, plan, root,
                                inject_libs = NULL, lang = "R",
                                script_paths = NULL, writes_in_place = FALSE,
                                replace_env_calls = FALSE, run_dirs = NULL, prepend = NULL) {
  fnames <- names(code_text_list)
  plan_base <- if (!is.null(plan) && "file_name" %in% names(plan))
    tolower(basename(plan$file_name)) else character(0)
  lang_for <- if (length(lang) == 1) stats::setNames(rep(lang, length(fnames)), fnames)
    else lang[fnames]

  script_target <- function(fn, i) {
    # The package layout gives each script its own path, so two scripts with
    # the same name (two __init__.py) do not land on one place.
    own <- if (!is.null(script_paths)) script_paths[[i]] else NA_character_
    if (!is.na(own) && nzchar(own)) return(own)
    # A script's own place in the tree: match its basename in the plan; else put
    # it at the tree root under its basename so it is still runnable.
    if (length(plan_base)) {
      m <- which(plan_base == tolower(basename(fn)) &
                   !is.na(plan$target_path) & nzchar(plan$target_path %||% ""))
      if (length(m) >= 1) return(plan$target_path[m[[1]]])
    }
    basename(fn)
  }

  rows <- lapply(seq_along(code_text_list), function(i) {
    fn  <- fnames[[i]]
    txt <- code_text_list[[i]]
    rw  <- rewrite_list[[fn]]
    # One line per script, like the run step's own: without it a slow rewrite
    # of a very large script could not be told apart from a hang (#481).
    message("[repro]   rewriting '", fn, "' (", sum(nchar(txt, type = "bytes")), " bytes) ...")
    fn_lang <- lang_for[[i]] %||% "R"
    txt <- .repro_apply_rewrites(txt, rw)
    # a path under the folder of a setwd() removed below counts from the working
    # folder, before the Windows paths are changed (#578, item 3)
    under_setwd <- .repro_strip_setwd_folder(txt, .repro_neutralise_setwd(txt, fn_lang)$paths)
    txt <- under_setwd$txt
    slashed <- .repro_slash_paths(txt)
    txt <- slashed$txt

    # Redirect WRITE calls into the sandbox's flat output/ folder (see
    # .repro_redirect_writes()'s own roxygen for why: an unrewritten write
    # commonly targets a relative directory that does not exist in the
    # materialised layout — a sandboxing artefact, not a real reproducibility
    # finding — confirmed against a real corpus paper's script writing to
    # "../Data/Cleaned/..."). Applied on the WHOLE joined text (a write call
    # can wrap across lines, e.g. piped into write.csv() on its own line), then
    # re-split back into per-line form so the rest of this function's
    # line-vector operations (setwd detection below) still work unchanged.
    #
    # The output folder is given RELATIVE to the sandbox root ("output/"), not
    # as file.path(root, "output"): the root is a host path, and in the Docker
    # sandbox the same folder is mounted at /sandbox, so an absolute host path
    # does not exist inside the container and every script that wrote a file
    # failed with "cannot open the connection" (#502). Every run uses the root
    # as its working directory (run_dir, in both sandboxes; setwd()/os.chdir()
    # are neutralised below), which is also what the rewritten READ paths
    # (plan target paths, relative to the root) already rely on.
    # In the package layout, a path counted from the script's own (or its
    # .Rproj) folder is rewritten to its path from the top first, so such a
    # write stays in the package and a later script reads it there (#523)
    run_dir <- if (is.null(run_dirs)) "." else run_dirs[[i]]
    if (isTRUE(writes_in_place) && run_dir == ".")
      txt <- .repro_relocate_relative_paths(txt, script_target(fn, i), plan)
    wr <- all_wr <- .repro_redirect_writes(txt, lang = fn_lang)
    # In the package layout a write stays where the code puts it, so a later
    # script reads the file where it expects it; only a write to an absolute
    # path (the author's computer) or out of the package goes to output/.
    if (isTRUE(writes_in_place) && nrow(wr) > 0)
      wr <- wr[.repro_write_leaves(wr, run_dir), , drop = FALSE]
    # A write stays in place, so a folder the deposit lacks must exist: an empty
    # output folder is often not deposited, and the write stopped (#568, item 20).
    if (isTRUE(writes_in_place)) .repro_make_write_folders(all_wr, root, run_dir, txt)
    writes_redirected <- character(0)
    if (nrow(wr) > 0) {
      joined_txt <- paste(txt, collapse = "\n")
      # output/ is at the root, so from a folder below it the path goes up first
      ups <- if (run_dir == ".") "" else strrep("../", length(strsplit(run_dir, "/", fixed = TRUE)[[1]]))
      for (k in seq_len(nrow(wr))) {
        repl <- gsub("{{REPRO_OUTPUT}}", paste0(ups, "output/"), wr$replacement[k], fixed = TRUE)
        joined_txt <- .repro_replace_call(joined_txt, wr$call_text[k], repl, all = FALSE)
      }
      txt <- strsplit(joined_txt, "\n", fixed = TRUE)[[1]]
      # recorded for `$modifications`, which did not list a redirected write (#759)
      writes_redirected <- sprintf("%s -> %s", ifelse(is.na(wr$target), wr$redirected_name, wr$target),
                                   paste0(ups, "output/", wr$redirected_name))
    }

    # Replace setwd() lines so they cannot override the sandbox wd. Record
    # how many, and the path each named, for the report's warning.
    sw <- .repro_neutralise_setwd(txt, fn_lang)
    txt <- sw$txt
    setwd_n <- sw$n
    setwd_paths <- sw$paths

    env_n <- 0L
    if (isTRUE(replace_env_calls) && identical(fn_lang, "R")) {
      env <- .repro_neutralise_env_calls(txt)
      txt <- env$txt
      env_n <- env$n
    }

    # calls that need a screen, which the run does not have (#580)
    screen <- if (identical(fn_lang, "R")) .repro_replace_screen_calls(txt) else
      list(txt = txt, calls = character(0))
    txt <- screen$txt

    # lib.loc pointing to a folder on the authors' computer (#594)
    lib_loc <- if (identical(fn_lang, "R")) .repro_drop_author_lib_loc(txt) else
      list(txt = txt, paths = character(0))
    txt <- lib_loc$txt

    # Replace a named font family (family = "Times New Roman", base_family =
    # "Arial", ...) with grid's own universal fallback "sans" — a specific
    # named font is very commonly NOT registered as usable on the machine
    # actually running the sandboxed subprocess (no font-registration setup
    # of its own, unlike the author's own interactive session where the OS
    # font is simply present), so the plot call fails with "invalid font
    # type" for a reason that has nothing to do with the analysis itself —
    # confirmed against a real corpus paper's theme_few(base_family = "Times
    # New Roman") failing exactly this way in the callr subprocess. "sans" is
    # grid's own documented generic family name, resolved by every graphics
    # device without needing the named font installed at all. Deliberately
    # narrow: only a `family =` / `base_family =` NAMED argument is touched
    # (not any quoted string that merely looks like a font name), the same
    # "do not guess beyond what is clearly the thing in question" restraint
    # the rest of this function's rewrites already follow. R only — see this
    # function's own `lang` docs for why Python has no equivalent here.
    family_pat <- "\\b(base_family|family)\\s*=\\s*(['\"])[^'\"]*\\2"
    joined_for_family <- paste(txt, collapse = "\n")
    family_m <- gregexpr(family_pat, joined_for_family, perl = TRUE)
    family_all <- if (identical(fn_lang, "R")) regmatches(joined_for_family, family_m)[[1]] else character(0)
    # A model's family is no font: glmmTMB(..., family = "nbinom2") became
    # family = "sans" and stopped (#568)
    is_font <- .repro_is_font_family(family_all)
    family_matches <- family_all[is_font]
    family_n <- length(family_matches)
    if (family_n > 0) {
      regmatches(joined_for_family, family_m) <- list(ifelse(
        is_font, sub(family_pat, "\\1 = \"sans\"", family_all, perl = TRUE), family_all))
      txt <- strsplit(joined_for_family, "\n", fixed = TRUE)[[1]]
    }

    # Inject a missing library() call at the very top of the script, when the
    # caller resolved an undefined-function error to exactly one package (see
    # this function's own `inject_libs` param docs above). Prepended, not
    # inserted at the error's own line: the injected package must be attached
    # before ANY of the script's code runs, since a `library()` earlier in
    # the same file could otherwise already have been attempted and failed
    # first (also, the corrective rerun only has a file-level signal — "this
    # script needs package P" — not a line number to target). R only — see
    # this function's own `inject_libs` docs above.
    # One or more packages per file (a script that relies on the packages
    # another script of the project attaches gets all of them).
    injected_pkg <- if (identical(fn_lang, "R") && !is.null(inject_libs) &&
                        fn %in% names(inject_libs))
      inject_libs[[fn]] else character(0)
    injected_pkg <- injected_pkg[!is.na(injected_pkg) & nzchar(injected_pkg)]
    if (length(injected_pkg))
      txt <- c(sprintf("library(%s)  # [reproducibility_check injected]", injected_pkg), txt)
    if (fn %in% names(prepend)) txt <- c(prepend[[fn]], txt)

    tgt  <- script_target(fn, i)
    # A document (R Markdown, Quarto, a Jupyter notebook) runs as the code taken
    # out of it, written next to it under its own name with the language's
    # extension ("analysis.Rmd.R"); the document stays as deposited, so a script
    # that renders it (rmarkdown::render(), quarto::quarto_render(), nbconvert)
    # finds it whole. In vtwbs_v2 the .qmd files had become bare R code, so the
    # main script rendered nothing and was reported as having run (#648).
    run_ext <- if (identical(fn_lang, "Python")) "py" else "R"
    if (!grepl(paste0("\\.", run_ext, "$"), tgt, ignore.case = TRUE)) tgt <- paste0(tgt, ".", run_ext)
    dest <- file.path(root, .portable_path(tgt))
    dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
    # A script that cannot be written (a path too long for the system) is run and
    # reported as failed, and the paper's other scripts still run. A file there
    # that is not text, such as R data saved under a name ending in .R, is kept:
    # writing over it made load() fail in five scripts of 10.1111/2041-210X.13897
    # with "bad restore file magic number" (#568).
    keep_binary <- file.exists(dest) && !is.na(.repro_binary_kind(dest))
    written <- keep_binary || tryCatch({
      suppressWarnings(writeLines(txt, dest))
      TRUE
    }, error = function(e) FALSE)
    if (!written) message("[repro]   could not write '", fn, "' to ", dest)
    data.frame(file_name = fn, script_path = dest,
               run_dir = if (run_dir == ".") root else file.path(root, .portable_path(run_dir)),
               setwd_removed = setwd_n,
               env_calls_replaced = env_n,
               screen_calls_replaced = paste(screen$calls, collapse = "; "),
               slashes_fixed = paste(slashed$paths, collapse = "; "),
               setwd_folder_removed = paste(under_setwd$paths, collapse = "; "),
               setwd_paths = paste(setwd_paths, collapse = ", "),
               lib_loc_removed = paste(lib_loc$paths, collapse = "; "),
               writes_redirected = paste(writes_redirected, collapse = "; "),
               family_replaced = family_n,
               family_detail = paste(
                 sprintf("%s -> \"sans\"", family_matches), collapse = "; "),
               library_injected = if (length(injected_pkg))
                 paste(injected_pkg, collapse = ", ") else NA_character_)
  })
  dplyr::bind_rows(rows)
}

# Stan code in the syntax Stan removed in version 2.33 (2023), in the newer form
# that means the same (#568): `#` comments, `<-`, `increment_log_prob()`,
# `get_lp()`, `fabs()`, `_log`/`_cdf_log`/`_ccdf_log` functions, and arrays
# declared after the name (`int y[N];`, `real[] x`). stanc() stopped on them in
# 12 scripts of 10.1111/1365-2656.12673 and 10.1111/1365-2656.13534. Returns the
# lines and the kinds of change made.
.repro_upgrade_stan <- function(txt) {
  if (!length(txt)) return(list(txt = txt, changes = character(0)))
  orig <- txt
  changes <- character(0)
  sub_all <- function(pat, rep, what) {
    new <- gsub(pat, rep, txt, perl = TRUE)
    if (!identical(new, txt)) changes <<- c(changes, what)
    txt <<- new
  }
  sub_all("(?<![/\"])#(?!include)", "//", "# comments")
  sub_all("\\s<-\\s", " = ", "<- assignments")
  sub_all("\\bincrement_log_prob\\s*\\((.*)\\)\\s*;", "target += \\1;", "increment_log_prob()")
  sub_all("\\bget_lp\\s*\\(\\s*\\)", "target()", "get_lp()")
  sub_all("\\bfabs\\s*\\(", "abs(", "fabs()")
  sub_all("_ccdf_log\\s*\\(", "_lccdf(", "_ccdf_log()")
  sub_all("_cdf_log\\s*\\(", "_lcdf(", "_cdf_log()")
  # name_log(y, a, b) -> name_lpdf(y | a, b), or _lpmf for a discrete distribution
  discrete <- c("bernoulli", "bernoulli_logit", "binomial", "binomial_logit", "beta_binomial",
                "hypergeometric", "categorical", "categorical_logit", "ordered_logistic",
                "ordered_probit", "neg_binomial", "neg_binomial_2", "neg_binomial_2_log",
                "poisson", "poisson_log", "multinomial", "discrete_range")
  continuous <- c("normal", "normal_id_glm", "std_normal", "student_t", "cauchy", "double_exponential",
                  "logistic", "gumbel", "skew_normal", "lognormal", "chi_square", "inv_chi_square",
                  "scaled_inv_chi_square", "exponential", "gamma", "inv_gamma", "weibull", "frechet",
                  "rayleigh", "pareto", "pareto_type_2", "beta", "beta_proportion", "von_mises",
                  "uniform", "multi_normal", "multi_normal_cholesky", "multi_normal_prec",
                  "multi_student_t", "dirichlet", "lkj_corr", "lkj_corr_cholesky", "wishart",
                  "inv_wishart", "exp_mod_normal", "skew_double_exponential")
  dist_pat <- paste0("\\b(", paste(c(discrete, continuous), collapse = "|"), ")_log\\s*\\(")
  for (i in grep(dist_pat, txt, perl = TRUE)) {
    line <- txt[i]
    ms <- gregexpr(dist_pat, line, perl = TRUE)[[1]]
    for (j in rev(seq_along(ms))) {
      m <- ms[j]
      if (m == -1) next
      name <- sub("_log\\s*\\($", "", substr(line, m, m + attr(ms, "match.length")[j] - 1L))
      # After `~`, poisson_log() and neg_binomial_2_log() are distributions of
      # their own (a log link), not poisson with the old _log suffix:
      # `y ~ poisson_log(x)` became poisson_lpmf in 10.1111/1365-2435.14436 (#568).
      # In a function call, poisson_log(y, l) was the old name of poisson's density.
      if (paste0(name, "_log") %in% c(discrete, continuous) &&
          grepl("~\\s*$", substr(line, 1L, m - 1L))) next
      open <- m + attr(ms, "match.length")[j] - 1L
      chars <- strsplit(line, "", fixed = TRUE)[[1]]
      depth <- 0L; comma <- NA_integer_
      for (k in seq.int(open, length(chars))) {
        ch <- chars[k]
        if (ch %in% c("(", "[", "{")) depth <- depth + 1L
        else if (ch %in% c(")", "]", "}")) { depth <- depth - 1L; if (depth == 0L) break }
        else if (ch == "," && depth == 1L) { comma <- k; break }
      }
      suffix <- if (name %in% discrete) "_lpmf(" else "_lpdf("
      rest <- substring(line, open + 1L)
      if (!is.na(comma)) rest <- paste0(substr(line, open + 1L, comma - 1L), " |", substring(line, comma + 1L))
      line <- paste0(substr(line, 1L, m - 1L), name, suffix, rest)
    }
    if (!identical(line, txt[i])) { changes <- c(changes, "_log() functions"); txt[i] <- line }
  }
  # name_cdf(y, a), _lcdf, _lccdf, _lpdf, _lpmf: since 2.33 a vertical bar after
  # the first argument, name_cdf(y | a); `logistic_cdf(cutoff, log(g), 1)` stopped
  # stanc in 10.1111/2041-210X.14079 (#568). A function's definition (`real
  # foo_lpdf(real y, ...)`) keeps its commas, and a call with a bar is left as it is.
  bar_pat <- "\\b[A-Za-z_][A-Za-z0-9_]*_(cdf|lcdf|lccdf|lpdf|lpmf|lupdf|lupmf)\\s*\\("
  def_before <- paste0("(\\b(real|int|vector|row_vector|matrix|void|complex|array\\[[^]]*\\]\\s*\\w+)",
                       "(\\[[^]]*\\])?\\s+)$")
  for (i in grep(bar_pat, txt, perl = TRUE)) {
    line <- txt[i]
    ms <- gregexpr(bar_pat, line, perl = TRUE)[[1]]
    for (m in rev(as.integer(ms))) {
      len <- attr(regexpr(bar_pat, substring(line, m), perl = TRUE), "match.length")
      if (grepl(def_before, substr(line, 1L, m - 1L), perl = TRUE)) next
      open <- m + len - 1L
      chars <- strsplit(line, "", fixed = TRUE)[[1]]
      depth <- 0L; at <- NA_integer_
      for (k in seq.int(open, length(chars))) {
        ch <- chars[k]
        if (ch %in% c("(", "[", "{")) depth <- depth + 1L
        else if (ch %in% c(")", "]", "}")) { depth <- depth - 1L; if (depth == 0L) break }
        else if (ch %in% c(",", "|") && depth == 1L) { at <- if (ch == ",") k else NA_integer_; break }
      }
      if (!is.na(at)) line <- paste0(substr(line, 1L, at - 1L), " |", substring(line, at + 1L))
    }
    if (!identical(line, txt[i])) { changes <- c(changes, "a vertical bar in _cdf()/_lpdf() calls"); txt[i] <- line }
  }
  # arrays: `int<lower=0> y[N];` -> `array[N] int<lower=0> y;`, and in function
  # arguments `real[] x` -> `array[] real x`
  types <- paste0("(?:int|real|complex|vector|row_vector|matrix|simplex|unit_vector|ordered|",
                  "positive_ordered|cov_matrix|corr_matrix|cholesky_factor_cov|cholesky_factor_corr)")
  dims <- "((?:[^\\[\\]]|\\[[^\\[\\]]*\\])+)"
  sub_all(paste0("^(\\s*)((?:data\\s+)?", types, "\\s*(?:<[^<>;]*>)?\\s*(?:\\[[^\\[\\]]*\\])?)\\s+",
                 "([A-Za-z_][A-Za-z0-9_]*)\\s*\\[", dims, "\\]"),
          "\\1array[\\4] \\2 \\3", "array declarations")
  sub_all(paste0("\\b((?:data\\s+)?", types, ")\\s*\\[(\\s*(?:,\\s*)*)\\]\\s+([A-Za-z_][A-Za-z0-9_]*)"),
          "array[\\2] \\1 \\3", "array arguments")
  list(txt = txt, changes = unique(changes))
}

# Give every Stan file in the sandbox the newer syntax (.repro_upgrade_stan());
# returns the files changed and how, as modifications rows (NULL when none).
# Stan programs held in R code, as a quoted text over several lines that the code
# writes to a .stan file or passes as model_code: write("data{ ... }",
# "TempCater.stan") in 10.1111/1365-2435.14436 (#568). The lines inside such a text
# get the same update as a .stan file (see .repro_upgrade_stan()); the lines where
# the text opens and closes also hold R code and are left as they are. A text
# counts as a Stan program when it has a model block and a data or parameters
# block. Returns list(txt, changes).
.repro_upgrade_stan_in_r <- function(txt) {
  none <- list(txt = txt, changes = character(0))
  if (!length(txt) || !any(grepl("model\\s*\\{", txt))) return(none)
  # where quoted texts that run over several lines start and end
  spans <- list(); q <- NA_character_; start <- NA_integer_
  for (i in seq_along(txt)) {
    ch <- strsplit(txt[i], "", fixed = TRUE)[[1]]
    k <- 1L
    while (k <= length(ch)) {
      c1 <- ch[k]
      if (is.na(q)) {
        if (c1 == "#") break                                   # an R comment
        if (c1 %in% c("\"", "'")) { q <- c1; start <- i }
      } else if (c1 == "\\") {
        k <- k + 1L                                            # an escaped character
      } else if (c1 == q) {
        if (i > start) spans[[length(spans) + 1]] <- c(start, i)
        q <- NA_character_
      }
      k <- k + 1L
    }
  }
  changes <- character(0)
  for (s in spans) {
    whole <- paste(txt[s[1]:s[2]], collapse = "\n")
    if (!grepl("\\bmodel\\s*\\{", whole, perl = TRUE) ||
        !grepl("\\b(data|parameters)\\s*\\{", whole, perl = TRUE)) next
    inner <- if (s[2] - s[1] >= 2) (s[1] + 1L):(s[2] - 1L) else integer(0)
    if (!length(inner)) next
    up <- .repro_upgrade_stan(txt[inner])
    if (length(up$changes)) { txt[inner] <- up$txt; changes <- c(changes, up$changes) }
  }
  list(txt = txt, changes = unique(changes))
}

.repro_upgrade_stan_files <- function(root) {
  files <- list.files(root, pattern = "\\.stan$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
  rows <- lapply(files, function(f) {
    txt <- tryCatch(.utf8_lines(readLines(f, warn = FALSE)), error = function(e) NULL)
    if (is.null(txt)) return(NULL)
    up <- .repro_upgrade_stan(txt)
    if (!length(up$changes)) return(NULL)
    writeLines(up$txt, f)
    data.frame(file_name = sub(paste0("^", .regex_escape(normalizePath(root, "/", mustWork = FALSE)), "/"), "",
                               normalizePath(f, "/", mustWork = FALSE)),
               change_type = "stan_syntax",
               detail = paste("Stan from before 2.33:", paste(up$changes, collapse = ", ")))
  })
  rows <- Filter(Negate(is.null), rows)
  if (!length(rows)) NULL else dplyr::bind_rows(rows)
}

# Which `family = "..."` / `base_family = "..."` arguments name a font, not a
# model's family. `base_family` is always a font. A model family is a lowercase
# name (binomial, nbinom2, zero_inflated_poisson) or a function in stats (Gamma);
# a font has capitals or spaces (Times New Roman, Arial), or is one of R's
# generic fonts (serif, mono). `args` are the matched argument texts.
.repro_is_font_family <- function(args) {
  if (!length(args)) return(logical(0))
  value <- sub("^.*=\\s*['\"]([^'\"]*)['\"]$", "\\1", args, perl = TRUE)
  base <- grepl("^base_family", args)
  generic <- tolower(value) %in% c("serif", "sans", "mono", "symbol", "times", "helvetica",
                                   "arial", "courier", "palatino", "calibri", "verdana", "georgia")
  stats_fn <- vapply(value, function(v) nzchar(v) &&
                       exists(v, envir = asNamespace("stats"), mode = "function", inherits = FALSE),
                     logical(1), USE.NAMES = FALSE)
  model <- !generic & (stats_fn | grepl("^[a-z][a-z0-9_.]*$", value))
  base | !model
}

# A path under the folder of a setwd() the check removes is made relative to the
# working folder, which is what the authors meant: in 10.1111/1365-2656.13449
# setwd("C:\\specify_directory_here") was removed, and jags() then could not open
# "C:\\specify_directory_here\\EGVU_mig_lat_survival_model.jags", a file the script
# writes itself into its working folder (#578, item 3). `folders` are the paths
# the setwd() calls named; only an absolute one counts ("C:/...", "/...", "~/...").
# Case does not count after a drive letter. Returns the lines and the paths
# changed, as "before -> after".
.repro_strip_setwd_folder <- function(txt, folders) {
  none <- list(txt = txt, paths = character(0))
  norm <- function(p) sub("/+$", "", gsub("\\\\+", "/", p))
  folders <- unique(norm(folders[grepl("^([A-Za-z]:[/\\\\]|/|~)", folders)]))
  folders <- folders[nzchar(folders) & !folders %in% c("/", "~")]
  if (!length(txt) || !length(folders)) return(none)
  changed <- character(0)
  pat <- "([\"'])((?:[^\"'\\\\\n]|\\\\.)*)\\1"
  txt <- vapply(txt, function(line) {
    if (!grepl("[\"']", line)) return(line)
    m <- gregexpr(pat, line, perl = TRUE)[[1]]
    if (m[1] == -1) return(line)
    hits <- regmatches(line, list(m))[[1]]
    new <- vapply(hits, function(h) {
      inner <- norm(substr(h, 2, nchar(h) - 1))
      for (f in folders) {
        drive <- grepl("^[A-Za-z]:", f)
        starts <- if (drive) startsWith(tolower(inner), paste0(tolower(f), "/")) else startsWith(inner, paste0(f, "/"))
        if (starts && nchar(inner) > nchar(f) + 1) {
          out <- paste0(substr(h, 1, 1), substring(inner, nchar(f) + 2), substr(h, 1, 1))
          changed <<- c(changed, sprintf("%s -> %s", h, out))
          return(out)
        }
      }
      h
    }, character(1), USE.NAMES = FALSE)
    regmatches(line, list(m)) <- list(new)
    line
  }, character(1), USE.NAMES = FALSE)
  list(txt = txt, paths = changed)
}

# Windows paths in quoted file names, "Data\\MatrixNoct.txt", get "/": on Linux
# the backslash is part of the name, so write.table() made one file named
# "Data\MatrixNoct.txt" beside the script and the scripts reading
# "Data/MatrixNoct.txt" stopped (#568). Only a quoted text that ends in a file
# extension and has no sign of a regular expression is changed, so
# list.files(pattern = "\\.csv$") stays as it is. Returns the lines and the
# paths changed, as they were.
.repro_slash_paths <- function(txt) {
  if (!length(txt)) return(list(txt = txt, paths = character(0)))
  pat <- "([\"'])((?:[^\"'\\\\\n]|\\\\\\\\)*\\\\\\\\(?:[^\"'\\\\\n]|\\\\\\\\)*\\.[A-Za-z0-9]{1,8})\\1"
  changed <- character(0)
  txt <- vapply(txt, function(line) {
    if (!grepl("\\\\\\\\", line)) return(line)
    m <- gregexpr(pat, line, perl = TRUE)[[1]]
    if (m[1] == -1) return(line)
    hits <- regmatches(line, list(m))[[1]]
    inner <- substr(hits, 2, nchar(hits) - 1)
    # a regular expression: an escaped dot, or one of ^ $ * + ? | ( ) [ ] { }
    path_like <- !grepl("\\\\\\\\\\.", inner, perl = TRUE) &
      !grepl("[\\^$*+?|()\\[\\]{}]", inner, perl = TRUE)
    # the replacement of a pattern call, where \\1 is the first group:
    # sub("^key(.*)[.]csv$", "sheet\\1_scored.xlsx", x) gave "sheet/1_scored.xlsx" (#648)
    in_pattern_call <- vapply(m, function(at) grepl(paste0(
      "\\b(sub|gsub|str_replace(_all)?|regmatches|re\\.subn?)\\s*\\("), substr(line, 1L, at - 1L), perl = TRUE),
      logical(1))
    path_like <- path_like & !(in_pattern_call & grepl("\\\\\\\\[0-9]", inner, perl = TRUE))
    if (!any(path_like)) return(line)
    new <- hits
    new[path_like] <- paste0(substr(hits[path_like], 1, 1),
                             gsub("\\\\\\\\", "/", inner[path_like]),
                             substr(hits[path_like], 1, 1))
    changed <<- c(changed, hits[path_like])
    regmatches(line, list(m)) <- list(new)
    line
  }, character(1), USE.NAMES = FALSE)
  list(txt = txt, paths = changed)
}

# The modifications rows for the Windows paths repro_write_scripts() changed, one
# per path, and for the paths it made relative to the working folder because
# they lay under the folder of a removed setwd() (`path_rewrite`, #578, item 3),
# and for the writes it sent to output/ (`write_redirected`, #759); NULL when
# there were none.
.repro_slash_rows <- function(run_tbl) {
  if (is.null(run_tbl) || !nrow(run_tbl)) return(NULL)
  rows_of <- function(col, type, detail) {
    if (!col %in% names(run_tbl)) return(NULL)
    hit <- !is.na(run_tbl[[col]]) & nzchar(run_tbl[[col]])
    dplyr::bind_rows(lapply(which(hit), function(i) {
      p <- strsplit(run_tbl[[col]][i], "; ", fixed = TRUE)[[1]]
      data.frame(file_name = run_tbl$file_name[i], change_type = type, detail = detail(p))
    }))
  }
  out <- dplyr::bind_rows(
    rows_of("setwd_folder_removed", "path_rewrite", \(p) paste(p, "(under the folder of a removed setwd())")),
    rows_of("slashes_fixed", "windows_path", \(p) sprintf("%s -> %s", p, gsub("\\\\\\\\", "/", p))),
    # a write sent to output/ was not listed (#759)
    rows_of("writes_redirected", "write_redirected", identity))
  if (!nrow(out)) NULL else out
}

# The report's part on Windows paths: a sentence and a table; NULL when none.
.repro_slash_report <- function(run_tbl) {
  rows <- .repro_slash_rows(run_tbl)
  if (is.null(rows)) return(NULL)
  rows <- rows[rows$change_type %in% "windows_path", , drop = FALSE]
  if (!nrow(rows)) return(NULL)
  n <- length(unique(rows$file_name))
  c(sprintf(paste0("**%d script%s use%s Windows paths**, with `\\` between folders, which ",
                   "works only on Windows. To run the code we put `/` instead, which works on ",
                   "every system, Windows included."),
            n, plural(n), plural(n, "s", "")),
    scroll_table(data.frame(File = rows$file_name, `Path in the code` = sub(" -> .*", "", rows$detail),
                            check.names = FALSE), maxrows = 10))
}

# The highest of several version strings; NA when none can be read as a version.
.repro_highest_version <- function(versions) {
  versions <- versions[!is.na(versions) & nzchar(versions)]
  valid <- vapply(versions, function(v)
    !is.na(package_version(v, strict = FALSE)), logical(1), USE.NAMES = FALSE)
  versions <- versions[valid]
  if (!length(versions)) return(NA_character_)
  highest <- versions[1]
  for (v in versions[-1]) if (package_version(v) > package_version(highest)) highest <- v
  highest
}

# Whether two version strings are the same version: "1.1-21" and "1.1.21" are.
.repro_same_version <- function(a, b) {
  if (length(a) != 1 || length(b) != 1 || is.na(a) || is.na(b)) return(FALSE)
  isTRUE(tryCatch(package_version(a) == package_version(b), error = function(e) FALSE))
}

# Whether a package is on CRAN now, from the repositories R is set to (else
# cloud.r-project.org); the list is read once per session. FALSE when CRAN
# cannot be read.
.repro_cran_env <- new.env(parent = emptyenv())
.repro_on_cran <- function(pkg) {
  if (is.null(.repro_cran_env$names)) {
    repos <- getOption("repos")
    if (is.null(repos) || !length(repos) || any(repos == "@CRAN@")) repos <- c(CRAN = "https://cloud.r-project.org")
    ap <- tryCatch(suppressWarnings(utils::available.packages(repos = repos)), error = function(e) NULL)
    .repro_cran_env$names <- if (is.null(ap)) character(0) else rownames(ap)
  }
  pkg %in% .repro_cran_env$names
}

# "could not download <ref>: <why>" when a GitHub or URL install failed on the
# download (a dead address, a missing repository), else NULL (#598)
.repro_download_failed_msg <- function(ref, msgs) {
  hit <- grep(paste0("cannot open URL|cannot open the connection|download|status was|Could not resolve host|",
                     "HTTP error|HTTP status|404|403|Failed to connect"), msgs, value = TRUE, ignore.case = TRUE)
  if (!length(hit)) return(NULL)
  paste0("could not download ", ref, ": ", substr(gsub("[[:space:]]+", " ", hit[[1]]), 1, 200))
}

# The R packages metacheck reads a script with: code_read() (readr, stringi and
# curl), code_extract_r() (knitr) and code_extract_py() (jsonlite).
.repro_read_packages <- c("readr", "stringi", "curl", "knitr", "jsonlite")

# For each script that could not be read, why, for its row in the table and the
# report; NA where the read worked (#620). The read's error, and, when one of
# the packages that read scripts cannot be used on this computer, that: the
# script may then be fine and run on another computer.
.repro_read_failed_msg <- function(errors, max_chars = 300) {
  out <- rep(NA_character_, length(errors))
  bad <- !is.na(errors)
  if (!any(bad)) return(out)
  problems <- stats::na.omit(vapply(.repro_read_packages, .pkg_problem, character(1)))
  out[bad] <- vapply(errors[bad], function(e) {
    e <- trimws(gsub("\\s+", " ", e))
    if (nchar(e) > max_chars) e <- paste0(substr(e, 1, max_chars - 1), intToUtf8(8230L))   # an ellipsis
    paste0("metacheck could not read the file: ", e,
           if (length(problems)) paste0(
             ". The cause is probably the computer that ran the check, not the file: ",
             paste(problems, collapse = "; "), ". The script may run on another computer"),
           ".")
  }, character(1), USE.NAMES = FALSE)
  out
}

# The version of a package in the given libraries, NA when it is not in them.
# packageDescription() with lib.loc reads the file, and so is not misled by a
# package already loaded in this R session (see repro_install_deps()).
.repro_installed_version <- function(pkg, lib_paths) {
  v <- suppressWarnings(tryCatch(
    utils::packageDescription(pkg, lib.loc = lib_paths, fields = "Version"),
    error = function(e) NA_character_))
  if (length(v) != 1 || is.na(v)) NA_character_ else as.character(v)
}

# The version of each package on a dated copy of CRAN, from Posit's package
# manager (the copies start in late 2017). NA for a package that was not on CRAN
# at that date. All NA, with attribute `failed` TRUE, when the copy could not be
# read: a date before the first copy, or no network.
.repro_date_versions <- function(pkgs, date) {
  url <- paste0("https://packagemanager.posit.co/cran/", date)
  ap <- tryCatch(suppressWarnings(utils::available.packages(
    repos = url, type = "source", filters = "duplicates")), error = function(e) NULL)
  failed <- is.null(ap) || nrow(ap) == 0
  out <- stats::setNames(rep(NA_character_, length(pkgs)), pkgs)
  if (!failed) out[] <- unname(ap[match(pkgs, rownames(ap)), "Version"])
  attr(out, "failed") <- failed
  out
}

# When each recorded version was published on CRAN, from CRAN's own lists of
# the current tarballs (Meta/current.rds) and the archived ones (Meta/archive.rds).
# `versions` is a named vector, package -> version. A Date vector of the same
# length, NA for a version CRAN never had; all NA when the lists could not be read.
.repro_cran_published <- function(versions) {
  out <- rep(as.Date(NA), length(versions))
  names(out) <- names(versions)
  read <- function(file) tryCatch(suppressWarnings({
    con <- url(paste0("https://cran.r-project.org/src/contrib/Meta/", file), open = "rb")
    on.exit(close(con))
    readRDS(con)
  }), error = function(e) NULL)
  current <- read("current.rds")
  archive <- read("archive.rds")
  if (is.null(current) && is.null(archive)) return(out)
  for (i in seq_along(versions)) {
    pkg <- names(versions)[i]
    tarball <- paste0(pkg, "_", versions[[i]], ".tar.gz")
    when <- c(if (!is.null(current)) current$mtime[match(tarball, rownames(current))],
              if (!is.null(archive[[pkg]])) archive[[pkg]]$mtime[match(paste0(pkg, "/", tarball), rownames(archive[[pkg]]))])
    when <- when[!is.na(when)]
    if (length(when)) out[i] <- as.Date(when[1])
  }
  out
}

# The date of the copy of CRAN that a run with recorded versions installs from
# (#652). The Docker image fixes its repository to a dated copy from before the
# image was built, so `remotes::install_version()` read that copy's lists, found
# none of the versions published after it ("version '2.0.0' is invalid for
# package 'jsonlite'"), and the run got the copy's older version: for one paper
# 13 of 33 recorded versions. Three days after the newest recorded version was
# published, moved forward a day at a time (at most seven) while the copy still
# lacks a recorded version (a version published on 2025-11-14 appears in the
# copy of 2025-11-17), and never later than yesterday. The unrecorded packages
# come from the same copy, so every package is of one time. NA when no
# publication date could be read, or no copy holds the versions: the install
# then runs as before. `versions`: package -> recorded version, NA left out.
.repro_snapshot_date <- function(versions) {
  versions <- versions[!is.na(versions)]
  if (!length(versions)) return(NA_character_)
  published <- .repro_cran_published(versions)
  if (all(is.na(published))) return(NA_character_)
  date <- max(published, na.rm = TRUE) + 3
  latest <- Sys.Date() - 1
  # the versions CRAN has (the others never appear in any copy)
  known <- versions[!is.na(published)]
  for (try in 0:7) {
    if (date > latest) date <- latest
    have <- .repro_date_versions(names(known), format(date))
    if (isTRUE(attr(have, "failed"))) return(NA_character_)
    present <- mapply(function(rec, got) !is.na(got) && .repro_highest_version(c(rec, got)) == got,
                      known, have, USE.NAMES = FALSE)
    if (all(present) || date == latest || try == 7) return(format(date))
    date <- date + 1
  }
  format(date)
}

#' The recorded version of each package the scripts load
#'
#' A repository can record the package versions its analysis used: an
#' `renv.lock` file, a `sessionInfo()` or `session_info()` record, or a date in a
#' `groundhog.library()` or `checkpoint()` call (see
#' [.code_version_pin_check()]). This matches those records to the packages the
#' scripts load, because only those are installed: a listed package no script
#' loads is left out, and a loaded package that is not listed keeps `NA` and is
#' installed at its current version.
#'
#' `renv.lock` comes first, then the `sessionInfo()` and `session_info()` records,
#' then a date, the latest one when there are several. Within one kind of record
#' the highest version wins when files disagree, since a run has one library. A
#' package whose record says it came from GitHub is installed from that commit.
#'
#' `groundhog`, `checkpoint` and `renv` are left out: the scripts' calls to them
#' are rewritten (see [repro_write_scripts()]), since they would install packages
#' themselves, which needs the network that is off during a run.
#'
#' Packages that come with R (`Matrix`, `MASS`, ...) keep R's own version, since
#' they are built for that R version, and are listed in `kept_with_r`.
#'
#' @param deps the frame from [repro_dependencies()]: `package`, `source`, `ref`,
#'   `base`
#' @param version_pin the result of [.code_version_pin_check()]
#' @param use_dates `FALSE` not to look up the versions for a date, which needs
#'   the network; such a package then keeps `NA`
#'
#' @returns `NULL` when nothing records a version of a package the scripts load,
#'   else a list: `deps` (the non-base rows of `deps`, with `version` and
#'   `recorded_from`), `kept_with_r` (data frame `package`, `version`), `dates`
#'   (the date used, or `character(0)`), `date_failed` (`TRUE` when the date's
#'   versions could not be looked up) and `snapshot_date` (the date of the copy
#'   of CRAN every package is installed from, see `.repro_snapshot_date()`; `NA`
#'   when none was found or `use_dates` is `FALSE`)
#' @keywords internal
.repro_recorded_plan <- function(deps, version_pin, use_dates = TRUE) {
  if (is.null(deps) || !nrow(deps) || is.null(version_pin)) return(NULL)
  tools <- c("groundhog", "checkpoint", "renv")
  loaded <- setdiff(deps$package, tools)
  records <- list(version_pin$renv_packages, version_pin$session_packages)

  version <- stats::setNames(rep(NA_character_, length(loaded)), loaded)
  from <- version
  origin <- version
  remote <- version
  for (rec in records) {
    if (is.null(rec) || !nrow(rec)) next
    if (!"remote" %in% names(rec)) rec$remote <- NA_character_
    for (pkg in intersect(loaded[is.na(version)], rec$package)) {
      rows <- rec[rec$package == pkg, , drop = FALSE]
      v <- .repro_highest_version(rows$version)
      if (is.na(v)) next
      row <- rows[match(v, rows$version), , drop = FALSE]
      version[[pkg]] <- v
      from[[pkg]] <- row$file_name
      origin[[pkg]] <- row$source
      remote[[pkg]] <- row$remote
    }
  }

  dates <- sort(unique(version_pin$pin_dates$date %||% character(0)), decreasing = TRUE)
  date_failed <- FALSE
  if (length(dates) > 0 && isTRUE(use_dates)) {
    open <- names(version)[is.na(version) & !loaded %in% deps$package[deps$base]]
    if (length(open) > 0) {
      dv <- .repro_date_versions(open, dates[1])
      date_failed <- isTRUE(attr(dv, "failed"))
      if (date_failed)
        warning("reproducibility_check(): the package versions for the date ", dates[1],
                " could not be looked up, because copies of CRAN start in late 2017 or ",
                "the network could not be reached. Those packages are not installed at ",
                "recorded versions.", call. = FALSE)
      got <- open[!is.na(dv)]
      version[got] <- dv[got]
      from[got] <- paste("date", dates[1])
    }
  }
  if (all(is.na(version))) return(NULL)

  is_base <- deps$package %in% deps$package[deps$base]
  rec_base <- deps$package[is_base & deps$package %in% names(version)[!is.na(version)]]
  out <- deps[!deps$base & !deps$package %in% tools, , drop = FALSE]
  if (!any(!is.na(version[out$package]))) return(NULL)
  out$version <- unname(version[out$package])
  out$recorded_from <- unname(from[out$package])

  # Where the record says the package came from decides how it is installed,
  # unless the code itself names a GitHub or URL source.
  rec_src <- unname(origin[out$package])
  rec_remote <- unname(remote[out$package])
  is_gh <- !is.na(rec_src) & rec_src == "GitHub" & !is.na(rec_remote)
  out$source[is_gh] <- "github"
  out$ref[is_gh] <- rec_remote[is_gh]
  is_bioc <- !is.na(rec_src) & rec_src == "Bioconductor" & out$source == "cran"
  out$source[is_bioc] <- "bioc"

  # the copy of CRAN every package is installed from (#652; needs the network)
  snapshot_date <- if (isTRUE(use_dates)) .repro_snapshot_date(version[out$package[out$source == "cran"]]) else NA_character_
  list(deps = out,
       kept_with_r = data.frame(package = rec_base, version = unname(version[rec_base])),
       dates = if (length(dates) > 0) dates[1] else character(0),
       date_failed = date_failed,
       snapshot_date = snapshot_date)
}

# Which files or dates record the versions, as words for the warning and report.
.repro_recorded_sources <- function(version_pin) {
  dates <- version_pin$pin_dates$date %||% character(0)
  has_session <- nrow(version_pin$session_packages %||% data.frame()) > 0
  has_renv <- nrow(version_pin$renv_packages %||% data.frame()) > 0
  paste(c(if (has_renv) "an `renv.lock` file",
          if (has_session) "a `sessionInfo()` record",
          if (length(dates) > 0) sprintf("the date %s in a `groundhog` or `checkpoint` call",
                                         max(dates))),
        collapse = " and ")
}

# What installing recorded versions does not do, as sentences: the limitation
# stated in both the warning before a run and the report after it.
# The recorded R version a run used, or NA when it kept its own: only a
# Docker run with docker_use_declared_version = TRUE uses it, in the image
# rocker/r-ver:<version> (.repro_docker_image_for(), which takes "latest" for
# a version it cannot use as a tag).
.repro_recorded_r_used <- function(version_pin, sandbox, use_declared = FALSE) {
  declared <- version_pin$r_versions %||% character(0)
  if (!identical(sandbox, "docker") || !isTRUE(use_declared) || !length(declared)) return(NA_character_)
  tag <- sub("^rocker/r-ver:", "", .repro_docker_image_for(declared, use_declared_version = TRUE))
  if (identical(tag, "latest")) NA_character_ else tag
}

.repro_recorded_limits <- function(recorded, version_pin, sandbox, use_declared = FALSE) {
  declared <- version_pin$r_versions %||% character(0)
  r_kept <- is.na(.repro_recorded_r_used(version_pin, sandbox, use_declared))
  bioc <- recorded$deps$package[recorded$deps$source == "bioc" & !is.na(recorded$deps$version)]
  kept <- recorded$kept_with_r$package
  c(if (r_kept) sprintf(
      paste0("The R version is not changed: this run uses %s%s, so an old package may ",
             "not install, or may give other results than it gave the authors."),
      if (sandbox == "docker") "the R version of the Docker image"
      else paste("R", as.character(getRversion())),
      if (length(declared) > 0) sprintf(", while the repository records R %s", declared[1]) else ""),
    "Packages that the installed packages depend on are not at their recorded versions, which can also change results.",
    if (length(kept) > 0) sprintf("Packages that come with R keep R's own version: %s.",
                                  paste(kept, collapse = ", ")),
    if (length(bioc) > 0) sprintf(
      "Bioconductor versions follow the R version, so these get their current version: %s.",
      paste(bioc, collapse = ", ")))
}

# The warning before a run that installs recorded versions.
.repro_recorded_warning <- function(recorded, version_pin, sandbox, use_declared = FALSE) {
  n <- nrow(recorded$deps)
  n_listed <- sum(!is.na(recorded$deps$version))
  paste(c(
    sprintf(paste0("reproducibility_check(): the repository records package versions in ",
                   "%s, so %d of the %d package%s the scripts load will be installed at ",
                   "those versions. This can take a long time, because old versions are built from source."),
            .repro_recorded_sources(version_pin), n_listed, n, plural(n)),
    if (n_listed < n) sprintf("%d loaded package%s not listed and get%s the current version.",
                              n - n_listed, plural(n - n_listed, " is", "s are"),
                              plural(n - n_listed, "s", "")),
    .repro_recorded_limits(recorded, version_pin, sandbox, use_declared)), collapse = " ")
}

# The packages of a run with recorded versions, by what happened to them: TRUE
# per package in `exact` (at the recorded version), `replaced` (installed at
# another version) and `failed` (not installed), for the recorded packages.
.repro_recorded_counts <- function(recorded, install_results) {
  listed <- recorded$deps[!is.na(recorded$deps$version), , drop = FALSE]
  ir <- install_results[match(listed$package, install_results$package), , drop = FALSE]
  installed <- !is.na(ir$installed) & ir$installed
  same <- mapply(.repro_same_version, as.character(ir$version_installed %||% rep(NA, nrow(ir))),
                 listed$version, USE.NAMES = FALSE)
  same <- as.logical(same)
  list(listed = listed, results = ir, exact = installed & same,
       replaced = installed & !same, failed = !installed)
}

# One sentence for the summary and the checklist. NULL without recorded
# versions. It said "but did not change the R version" also when a Docker run
# with docker_use_declared_version = TRUE used the recorded R version (#649).
.repro_recorded_summary <- function(recorded, install_results, version_pin = NULL,
                                    sandbox = "none", use_declared = FALSE) {
  if (is.null(recorded) || is.null(install_results) || !nrow(install_results)) return(NULL)
  counts <- .repro_recorded_counts(recorded, install_results)
  n <- nrow(counts$listed)
  r_used <- .repro_recorded_r_used(version_pin, sandbox, use_declared)
  if (is.na(r_used)) {
    return(sprintf(paste0("We installed %d of the %d package%s the scripts load and the repository ",
                          "lists at the recorded version, but did not change the R version, so ",
                          "this is not an exact copy of the authors' setup."),
                   sum(counts$exact), n, plural(n)))
  }
  sprintf(paste0("We installed %d of the %d package%s the scripts load and the repository ",
                 "lists at the recorded version, and used the recorded R version (%s)%s."),
          sum(counts$exact), n, plural(n), r_used,
          if (sum(counts$exact) < n) ", so this is not an exact copy of the authors' setup" else "")
}

# The section of the report on the recorded versions a run used. NULL without them.
.repro_recorded_report <- function(recorded, install_results, version_pin, sandbox,
                                   use_declared = FALSE) {
  if (is.null(recorded) || is.null(install_results) || !nrow(install_results)) return(NULL)
  counts <- .repro_recorded_counts(recorded, install_results)
  n <- nrow(counts$listed)
  not_listed <- recorded$deps$package[is.na(recorded$deps$version)]
  odd <- !counts$exact
  ir <- counts$results
  why <- ifelse(nzchar(ir$version_note %||% rep("", nrow(ir))), ir$version_note,
                ifelse(is.na(ir$message), "", ir$message))
  snapshot <- !is.null(recorded$snapshot_date) && !is.na(recorded$snapshot_date)
  tb <- if (any(odd)) data.frame(
    Package = counts$listed$package[odd],
    Recorded = counts$listed$version[odd],
    Installed = ifelse(is.na(ir$version_installed[odd]), "not installed", ir$version_installed[odd]),
    Why = why[odd])
  c("#### Recorded package versions",
    paste(c(
      sprintf(paste0("The repository records package versions in %s. Of the %d package%s the ",
                     "scripts load and the repository lists, %d %s installed at the recorded ",
                     "version, %d got another version, and %d could not be installed."),
              .repro_recorded_sources(version_pin), n, plural(n), sum(counts$exact),
              plural(sum(counts$exact), "was", "were"), sum(counts$replaced), sum(counts$failed)),
      if (any(counts$replaced)) "A script that uses a package with another version is not an exact reproduction.",
      # a dated copy of CRAN gives every package, also the unrecorded ones and
      # the dependencies, the version of that date (#652)
      if (snapshot) sprintf(
        "Every package was installed from CRAN as it was on %s, three days after the newest recorded version was published.",
        recorded$snapshot_date),
      if (length(not_listed) > 0) sprintf(
        "The scripts also load %s, which %s not listed and got the %s.",
        paste(not_listed, collapse = ", "), plural(length(not_listed), "is", "are"),
        if (snapshot) paste("version of", recorded$snapshot_date) else "current version"),
      if (isTRUE(recorded$date_failed)) sprintf(
        "The versions for the date %s could not be looked up.", recorded$dates),
      # the requirements the installed packages did not meet (#652, point 4)
      if (NROW(recorded$requirements$replaced)) with(recorded$requirements$replaced, sprintf(
        "To keep the recorded versions, %s moved to an older version: %s.",
        plural(length(package), "an unlisted package was", sprintf("%d unlisted packages were", length(package))),
        paste(sprintf("%s from %s to %s (it needs %s newer than the recorded %s)", package, from, to, needs, has), collapse = "; "))),
      if (NROW(recorded$requirements$unmet)) with(recorded$requirements$unmet, sprintf(
        "%s not met: %s; a script that loads such a package fails.",
        plural(length(package), "A requirement was", sprintf("%d requirements were", length(package))),
        paste(sprintf("%s needs %s >= %s, but the recorded %s is %s", package, needs, required, needs, has), collapse = "; "))),
      # two or more recorded versions that do not build on this R: the
      # recorded R version would (#652); not on a shared server, which has no such setting
      if (sum(grepl("^the recorded version (does not build|could not be installed)", why[odd])) >= 2 &&
          sandbox == "docker" && !isTRUE(use_declared) && !isTRUE(getOption("metacheck.keys.shared")))
        "Several recorded versions do not build on this R version; `docker_use_declared_version = TRUE` runs the R version the repository records, on which they built.",
      .repro_recorded_limits(recorded, version_pin, sandbox, use_declared)), collapse = " "),
    if (!is.null(tb)) scroll_table(tb, maxrows = 15))
}

# How many packages the scripts load have a recorded version, without looking
# up the versions for a date, which needs the network.
.repro_recorded_n <- function(deps, version_pin) {
  if (is.null(deps) || !nrow(deps)) return(0L)
  recorded <- .repro_recorded_plan(deps, version_pin, use_dates = FALSE)
  dates <- version_pin$pin_dates$date %||% character(0)
  if (length(dates) > 0) sum(!deps$base & !deps$package %in% c("groundhog", "checkpoint", "renv"))
  else if (!is.null(recorded)) sum(!is.na(recorded$deps$version)) else 0L
}

# The recommendation after a run in which scripts failed, when the repository
# records versions that the run did not use. NULL otherwise. A shared server
# (see api_keys_use()) does not offer the setting, so there it says so.
.repro_recorded_advice <- function(deps, version_pin, run_results) {
  failed <- c("errored", "timed_out", "dependency_unavailable")
  if (is.null(run_results) || !any(run_results$outcome %in% failed)) return(NULL)
  if (.repro_recorded_n(deps, version_pin) == 0) return(NULL)
  paste(c(
    "Metacheck detected version information that can be used to install specific versions of software for the reproducibility run.",
    "We recommend retrying the reproducibility check with `recorded_versions = TRUE`.",
    "This will install the required R packages, if still available.",
    if (isTRUE(getOption("metacheck.keys.shared")))
      "As this takes a long time, this setting is not implemented on this shared server."),
    collapse = " ")
}

# What a run with execute = TRUE would install, for the report of a run without.
.repro_recorded_preview <- function(deps, version_pin) {
  n <- .repro_recorded_n(deps, version_pin)
  if (n == 0) return(NULL)
  sprintf(paste0("The repository records package versions in %s. A run with `execute = TRUE` ",
                 "would install %d package%s the scripts load at those versions, which can ",
                 "take a long time. It would not change the R version."),
          .repro_recorded_sources(version_pin), n, plural(n))
}

#' Install a paper's declared dependencies into a throwaway library
#'
#' Installs each non-base dependency into `lib_dir` (a temp library, never the
#' user's), so a run does not mutate the user's installed packages. CRAN packages
#' come from `install.packages()`; Bioconductor packages (`source == "bioc"`,
#' see [repro_dependencies()]/`.repro_bioc_packages()`) from
#' `BiocManager::install()`, installing `BiocManager` itself first if absent;
#' GitHub/URL sources from the ref the code named
#' (`remotes::install_github()` / `install.packages(url)`), honouring a pinned
#' `@ref` when present. Every install's outcome is recorded; installing runs
#' package build/configure scripts, so this is part of the gated execute phase.
#'
#' A row with a `version` is installed at that version with
#' `remotes::install_version()`, unless the libraries already hold it; packages
#' it depends on that are not there yet get their current version. When that
#' version cannot be installed, the current version is installed instead and
#' `version_note` says why. Such a row always goes into the throwaway `lib_dir`,
#' so an old version can never replace one in your own library. A Bioconductor
#' package always gets its current version, since Bioconductor versions follow
#' the R version.
#'
#' @param install_deps the module's `install_deps` frame (`package`, `source`,
#'   `ref`, and optionally `version`, from [.repro_recorded_plan()]), base
#'   packages already excluded
#' @param lib_dir the throwaway library path (created if absent); ignored for
#'   CRAN-source packages when `cran_to_main_lib = TRUE` (see below)
#' @param deadline the time ([Sys.time()] plus the time for installing) after
#'   which no further package is started; `NULL` (the default) sets no limit
#' @param snapshot_date the date of the copy of CRAN at Posit's package manager
#'   that every package is installed from, as `.repro_snapshot_date()` gives it;
#'   a recorded version the copy has is installed with `install.packages()`.
#'   `NULL` (the default) or `NA` keeps the repositories as they are
#' @param cran_to_main_lib if `TRUE`, CRAN-source packages are installed into
#'   your DEFAULT library (no `lib` argument — same as calling
#'   `install.packages(pkg)` yourself) instead of the throwaway `lib_dir`, and so
#'   PERSIST after the run rather than being deleted with the sandbox. This
#'   trades a one-time, permanent change to your R library for install work that
#'   is shared across every later call needing the same package (useful when
#'   `reproducibility_check()` runs across many papers in one session/script: a
#'   CRAN package installed for an early paper is already present, and skipped
#'   as already-installed, for every later one). GitHub/URL sources are
#'   deliberately excluded from this and always go into the throwaway `lib_dir`
#'   regardless of this argument — those are arbitrary, unreviewed code you
#'   likely do not want permanently in your main library. Default `FALSE`
#'   (everything throwaway, the original behaviour).
#'
#' A CRAN-source package that `install.packages()` cannot find is not
#' necessarily a broken dependency: CRAN removes (archives) packages that stop
#' passing its checks, but every version ever published stays available as a
#' source tarball under the CRAN Archive
#' (`https://cran.r-project.org/src/contrib/Archive/<pkg>/`). When the live-CRAN
#' install fails, this retries once from the Archive's most recent version
#' before giving up — a package the paper's authors could install at the time
#' (and that later dropped off live CRAN) still installs, instead of the run
#' recording an "errored" script for a cause that has nothing to do with the
#' paper's code. The retry is recorded in `via_archive` so the report can say
#' the run used a stale-but-real version rather than the one the authors had.
#'
#' @returns a data frame with `package`, `source`, `installed` (logical),
#'   `message` (error text on failure, else ""), `via_archive` (logical,
#'   TRUE when installed from the CRAN Archive after a live-CRAN failure),
#'   `category` (see [.repro_classify_install_message()]; `NA` for a
#'   successful install), `version_recorded` (the version asked for, or `NA`),
#'   `version_installed` (the version now in the libraries, or `NA`) and
#'   `version_note` (why the recorded version was not installed, else "").
#' @export
#' @examples
#' \dontrun{
#' # installs packages into a throwaway library
#' deps <- repro_dependencies("library(pwr)")
#' repro_install_deps(deps, file.path(tempdir(), "lib"))
#' }
repro_install_deps <- function(install_deps, lib_dir, cran_to_main_lib = FALSE,
                               deadline = NULL, snapshot_date = NULL) {
  # every package from the copy of CRAN of one date (#652; see .repro_snapshot_date())
  if (!is.null(snapshot_date) && !is.na(snapshot_date)) {
    old_repos <- options(repos = c(CRAN = paste0("https://packagemanager.posit.co/cran/", snapshot_date)))
    on.exit(options(old_repos), add = TRUE)
  }
  repo_versions <- if (!is.null(snapshot_date) && !is.na(snapshot_date))
    tryCatch(utils::available.packages()[, "Version"], error = function(e) character(0)) else character(0)
  empty <- data.frame(package = character(0), source = character(0),
                      installed = logical(0), message = character(0),
                      via_archive = logical(0), category = character(0),
                      version_recorded = character(0),
                      version_installed = character(0),
                      version_note = character(0))
  if (is.null(install_deps) || nrow(install_deps) == 0) return(empty)
  versions <- install_deps$version %||% rep(NA_character_, nrow(install_deps))
  dir.create(lib_dir, recursive = TRUE, showWarnings = FALSE)
  old_lib <- .libPaths(); on.exit(.libPaths(old_lib), add = TRUE)
  .libPaths(c(lib_dir, old_lib))

  # A non-interactive session (Rscript, a Quarto render, a CI job) has repos set
  # to the unresolved placeholder "@CRAN@". Interactively R would prompt for a
  # mirror; here install.packages() just fails with "trying to use CRAN without
  # setting a mirror", so EVERY not-yet-installed dependency fails and the
  # paper's scripts then error on library() — which reads as the paper being
  # irreproducible when the real cause is this session's configuration. Set a
  # mirror for the duration of the installs when none is configured.
  repos <- getOption("repos")
  if (is.null(repos) || !length(repos) ||
      any(!nzchar(repos)) || any(repos == "@CRAN@")) {
    old_repos <- getOption("repos")
    on.exit(options(repos = old_repos), add = TRUE)
    options(repos = c(CRAN = "https://cloud.r-project.org"))
    message("[repro]     no CRAN mirror configured; using cloud.r-project.org ",
            "for this install.")
  }

  gh_avail <- requireNamespace("remotes", quietly = TRUE)

  bar <- pb(NA, "(:spin) :what")
  on.exit(bar$terminate(), add = TRUE)
  started <- Sys.time()

  rows <- lapply(seq_len(nrow(install_deps)), function(i) {
    pkg <- install_deps$package[i]
    src <- install_deps$source[i]
    ref <- install_deps$ref[i]
    version <- versions[i]
    bar$tick(1, list(what = .repro_install_what(i, nrow(install_deps), pkg, version, started)))
    # The time for installing has run out: a package that is left out may still
    # be found in another library when the scripts run.
    if (.repro_time_left(deadline) <= 0)
      return(data.frame(package = pkg, source = src, installed = FALSE,
                        message = "not started: the time for installing had run out",
                        via_archive = FALSE, category = "other",
                        version_recorded = version,
                        version_installed = .repro_installed_version(pkg, c(lib_dir, old_lib)),
                        version_note = ""))
    # The recorded version is already there, so there is nothing to do.
    have <- .repro_installed_version(pkg, c(lib_dir, old_lib))
    if (.repro_same_version(have, version)) {
      message("[repro]     '", pkg, "' ", version, " is already installed; skipping.")
      return(data.frame(package = pkg, source = src, installed = TRUE, message = "",
                        via_archive = FALSE, category = NA_character_,
                        version_recorded = version, version_installed = have,
                        version_note = ""))
    }
    # A CRAN package already installed in one of the REAL (pre-throwaway)
    # library paths needs no work — this is what makes cran_to_main_lib's reuse
    # across papers actually pay off, instead of every call re-installing it.
    # Checked against `old_lib` specifically (not requireNamespace()'s default
    # search), because requireNamespace() also returns TRUE for a namespace
    # that is merely already LOADED in this R session — which happens after
    # this function once installed a package into the throwaway `lib_dir` and
    # loaded it from there. That throwaway directory is deleted at the end of
    # the run, so a later call in the same session would report "already
    # installed" for a package that no longer exists anywhere on disk, and a
    # freshly spawned callr subprocess (which starts with none of this
    # session's loaded namespaces) would then fail to find it at all.
    cran_main <- identical(src, "cran") && isTRUE(cran_to_main_lib) && is.na(version)
    if (cran_main && length(find.package(pkg, lib.loc = old_lib, quiet = TRUE)) > 0) {
      message("[repro]     '", pkg, "' already installed (main library); skipping.")
      # the same columns as every other row, with category NA (U135)
      return(data.frame(package = pkg, source = src, installed = TRUE, message = "",
                        via_archive = FALSE, category = NA_character_,
                        version_recorded = version, version_installed = have,
                        version_note = ""))
    }
    # DEBUG (TEMPORARY — remove before release): quiet = FALSE so compilation
    # progress is visible; a slow install then reads as work, not a hang.
    message("[repro]     installing '", pkg, "'",
            if (!is.na(version)) paste0(" ", version), " (source: ", src,
            if (cran_main) ", into main library" else ", into throwaway library",
            ") ...")
    install_lib <- if (cran_main) old_lib[1] else lib_dir
    install_warnings <- character(0)
    version_note <- ""
    version_done <- FALSE
    if (!is.na(version) && identical(src, "bioc")) {
      version_note <- "Bioconductor versions follow the R version, so the current version was installed"
    } else if (!is.na(version) && identical(src, "cran")) {
      # the repository's own version when it is the recorded one (#652)
      if (pkg %in% names(repo_versions) && .repro_same_version(repo_versions[[pkg]], version)) {
        try(utils::install.packages(pkg, lib = lib_dir, quiet = FALSE), silent = TRUE)
        version_done <- .repro_same_version(.repro_installed_version(pkg, lib_dir), version)
      }
      if (!version_done && gh_avail) {
        # a build that failed only warns, and install_version() returns (#652)
        vwarns <- character(0)
        version_done <- tryCatch({
          # force: without it a package already in lib_dir, put there as a
          # dependency of an earlier package, can be left at that version
          withCallingHandlers(
            remotes::install_version(pkg, version = version, lib = lib_dir, upgrade = "never",
                                     dependencies = NA, force = TRUE, quiet = FALSE),
            warning = function(w) vwarns <<- c(vwarns, conditionMessage(w)))
          .repro_same_version(.repro_installed_version(pkg, lib_dir), version)
        }, error = function(e) {
          version_note <<- conditionMessage(e)
          FALSE
        })
        if (!version_done && !nzchar(version_note))
          version_note <- paste0(if (any(grepl("non-zero exit status", vwarns))) "the recorded version does not build on R "
                                 else "the recorded version could not be installed on R ", getRversion())
      } else if (!version_done) {
        version_note <- "the 'remotes' package is needed to install a recorded version"
      }
      if (!version_done)
        message("[repro]     '", pkg, "' ", version, " could not be installed (",
                version_note, "); installing the current version.")
    }
    res <- tryCatch({
      # Warnings are recorded (not silenced) for the load check below: see
      # .repro_not_loadable_msg().
      withCallingHandlers({
      if (version_done) {
        # installed above
      } else if (identical(src, "github")) {
        if (!gh_avail) stop("the 'remotes' package is needed to install GitHub sources")
        remotes::install_github(ref, lib = lib_dir, upgrade = "never",
                                quiet = FALSE)
      } else if (identical(src, "url")) {
        utils::install.packages(ref, lib = lib_dir, repos = NULL, quiet = FALSE)
      } else if (identical(src, "bioc")) {
        # BiocManager is deliberately NOT a hard dependency of this package
        # (see .repro_bioc_packages()'s own comment) -- installed here, into
        # the SAME throwaway lib_dir, only when an actual Bioconductor install
        # is needed. install.packages() (not remotes) is enough for this,
        # since BiocManager itself is an ordinary CRAN package.
        if (!requireNamespace("BiocManager", quietly = TRUE))
          utils::install.packages("BiocManager", lib = lib_dir, quiet = FALSE)
        BiocManager::install(pkg, lib = lib_dir, update = FALSE, ask = FALSE)
      } else {
        # Explicit lib=: .libPaths()[1] is `lib_dir` (the throwaway) at this
        # point, not R's real user library, so an unqualified install.packages()
        # call here would silently install into the throwaway and vanish at
        # the end of the run — the bug this whole block works around above.
        # old_lib[1] is the real library this session would install to
        # normally (captured before the throwaway push).
        utils::install.packages(pkg, lib = install_lib, quiet = FALSE)
      }
      }, warning = function(w)
        install_warnings <<- c(install_warnings, conditionMessage(w)))
      # Confirm it can actually be loaded (main library needs no lib.loc; the
      # throwaway paths were already prepended to .libPaths() above). Being where
      # it was installed is checked as well: the load check also passes for a copy
      # in the main library or a namespace already loaded, and a failed
      # install_github() does not stop. A package that is gone from CRAN may
      # still be in the main library, and the scripts can use it there.
      in_main <- identical(src, "cran") && is.na(version) &&
        !is.na(.repro_installed_version(pkg, old_lib))
      if ((!file.exists(file.path(install_lib, pkg, "DESCRIPTION")) && !in_main) ||
          (!requireNamespace(pkg, quietly = TRUE, lib.loc = lib_dir) &&
           !requireNamespace(pkg, quietly = TRUE)))
        stop(.repro_not_loadable_msg(pkg, install_warnings, .repro_load_error(pkg, lib_dir)))
      list(ok = TRUE, msg = "", via_archive = FALSE)
    }, error = function(e) list(ok = FALSE, msg = conditionMessage(e), via_archive = FALSE))

    # An install from GitHub or a web address that failed, for a package that
    # is on CRAN or Bioconductor: installed from there, with a note (#598,
    # embryogrowth: the address no longer answered). A failed download says
    # so, not "the install did not put the package in the library".
    if (!res$ok && src %in% c("github", "url")) {
      first <- .repro_download_failed_msg(ref, c(install_warnings, res$msg)) %||% res$msg
      alt <- if (.repro_on_cran(pkg)) "CRAN" else if (pkg %in% .repro_bioc_packages()) "Bioconductor" else NA_character_
      if (!is.na(alt)) {
        message("[repro]     '", pkg, "' could not be installed from ", ref, "; installing it from ", alt, " ...")
        try(if (alt == "CRAN") utils::install.packages(pkg, lib = lib_dir, quiet = FALSE) else {
          if (!requireNamespace("BiocManager", quietly = TRUE))
            utils::install.packages("BiocManager", lib = lib_dir, quiet = FALSE)
          BiocManager::install(pkg, lib = lib_dir, update = FALSE, ask = FALSE)
        })
        if (file.exists(file.path(lib_dir, pkg, "DESCRIPTION")) &&
            requireNamespace(pkg, quietly = TRUE, lib.loc = lib_dir)) {
          res <- list(ok = TRUE, msg = "", via_archive = FALSE)
          version_note <- paste0("installed from ", alt, ": the install from ", ref, " failed (",
                                 substr(first, 1, 200), ")")
        } else res$msg <- paste0(first, "; installing it from ", alt, " failed too")
      } else res$msg <- first
    }

    # A CRAN-source package that failed is not necessarily broken code: CRAN
    # may simply no longer be SERVING it (removed for a check failure, a
    # dependency going away, ...) while every version it ever published still
    # sits in the Archive. Retry once from there before accepting the failure —
    # this is the one case worth a second attempt, since GitHub/URL failures
    # already point at a specific, user-named source with nothing else to try.
    if (!res$ok && identical(src, "cran")) {
      message("[repro]     '", pkg, "' not available on live CRAN; trying the ",
              "CRAN Archive (last published version) ...")
      res2 <- .repro_cran_archive_install(pkg, install_lib, lib_dir)
      if (res2$ok) {
        message("[repro]     '", pkg, "' installed from the CRAN Archive (",
                res2$version, ").")
        res <- list(ok = TRUE, msg = "", via_archive = TRUE)
      } else {
        message("[repro]     '", pkg, "' could not be installed from the ",
                "CRAN Archive either: ", res2$msg)
        res$msg <- paste0(res$msg, " (CRAN Archive retry also failed: ", res2$msg, ")")
      }
    }
    have <- .repro_installed_version(pkg, c(lib_dir, old_lib))
    if (res$ok && !is.na(version) && !.repro_same_version(have, version) && !nzchar(version_note))
      version_note <- "the source gave another version than the recorded one"
    data.frame(package = pkg, source = src, installed = res$ok, message = res$msg,
              via_archive = isTRUE(res$via_archive),
              category = if (isTRUE(res$ok)) NA_character_
                        else .repro_classify_install_message(res$msg),
              version_recorded = version,
              version_installed = have,
              version_note = version_note)
  })
  dplyr::bind_rows(rows)
}

# Lines for a script that runs without this package, to set where packages come
# from. The rocker/r-ver images of R before 4.0 name MRAN, which closed in 2023,
# so nothing could be installed there ("package 'x' is not available"). Posit
# keeps the same dated copies of CRAN. With `snapshot_date` (see
# .repro_snapshot_date()), the copy of that date is the repository: on Ubuntu
# the one with ready-built packages for the release named in /etc/os-release,
# which Posit serves only to R's own user agent (#652).
.repro_repos_lines <- function(snapshot_date = NULL) {
  if (!is.null(snapshot_date) && !is.na(snapshot_date)) return(c(
    'os <- suppressWarnings(tryCatch(readLines("/etc/os-release"), error = function(e) character(0)))',
    'codename <- sub("^VERSION_CODENAME=", "", grep("^VERSION_CODENAME=", os, value = TRUE))',
    paste0('snapshot <- "', snapshot_date, '"'),
    'if (length(codename) == 1 && grepl("^[a-z]+$", codename) && any(grepl("^ID=ubuntu", os))) {',
    '  options(repos = c(CRAN = paste0("https://packagemanager.posit.co/cran/__linux__/", codename, "/", snapshot)),',
    '          HTTPUserAgent = sprintf("R/%s R (%s)", getRversion(),',
    '            paste(getRversion(), R.version[["platform"]], R.version[["arch"]], R.version[["os"]])))',
    '} else {',
    '  options(repos = c(CRAN = paste0("https://packagemanager.posit.co/cran/", snapshot)))',
    '}'))
  c('repos <- getOption("repos")',
    'if (is.null(repos) || !length(repos) || any(!nzchar(repos)) || any(repos == "@CRAN@")) {',
    '  options(repos = c(CRAN = "https://cloud.r-project.org"))',
    '} else if (any(grepl("mran.microsoft.com", repos, fixed = TRUE))) {',
    '  options(repos = c(CRAN = sub("^.*/snapshot/", "https://packagemanager.posit.co/cran/", repos[1])))',
    '}')
}

# The order to install in: first the packages at their current version, then
# the recorded versions. Next to old versions, a current package can fail its
# own load test during the install: ggtree did, in a real repository. A conflict
# that is left then shows in the load check, which can repair it.
.repro_install_order <- function(deps) {
  current <- is.na(deps$version) | deps$source == "bioc"
  deps[order(!current), , drop = FALSE]
}

# The requirements the installed packages do not meet: a package whose
# Depends, Imports or LinkingTo asks for another at ">= v" while the library
# holds an older version of it ("namespace 'xfun' 0.52 is already loaded, but
# >= 0.54 is required" at run time; #652, point 4). Base R only, from R 3.6, as
# the load check script (which runs without this package) carries a copy of it.
# NULL when every requirement holds. Columns: package, needs, required, has.
.repro_unmet_requirements <- function(lib_paths) {
  # the DESCRIPTION files themselves, the first library's copy of a package
  # first, as installed.packages() refuses a package without its Meta folder
  files <- unlist(lapply(lib_paths, function(l) file.path(list.dirs(l, recursive = FALSE), "DESCRIPTION")))
  files <- files[file.exists(files)]
  fields <- c("Package", "Version", "Depends", "Imports", "LinkingTo")
  db <- do.call(rbind, lapply(files, function(f) {
    d <- tryCatch(read.dcf(f, fields = fields), error = function(e) NULL)
    if (is.null(d) || nrow(d) != 1 || is.na(d[1, "Package"]) || is.na(d[1, "Version"])) NULL else d
  }))
  if (is.null(db)) return(NULL)
  db <- db[!duplicated(db[, "Package"]), , drop = FALSE]
  have <- stats::setNames(db[, "Version"], db[, "Package"])
  out <- list()
  for (i in seq_len(nrow(db))) {
    deps <- db[i, c("Depends", "Imports", "LinkingTo")]
    for (d in strsplit(paste(deps[!is.na(deps)], collapse = ","), ",", fixed = TRUE)[[1]]) {
      m <- regmatches(d, regexec("^\\s*([A-Za-z][A-Za-z0-9.]*)\\s*\\(\\s*>=\\s*([0-9][0-9.-]*[0-9])\\s*\\)", d))[[1]]
      if (length(m) < 3 || !m[2] %in% names(have)) next
      older <- tryCatch(package_version(have[[m[2]]]) < package_version(m[3]), error = function(e) FALSE)
      if (isTRUE(older))
        out[[length(out) + 1L]] <- data.frame(package = db[i, "Package"], needs = m[2], required = m[3],
                                              has = have[[m[2]]], stringsAsFactors = FALSE)
    }
  }
  if (!length(out)) return(NULL)
  out <- do.call(rbind, out)
  rownames(out) <- NULL
  out
}

#' The script that checks whether the installed packages load
#'
#' Only the packages the scripts load are installed at their recorded versions,
#' next to the current versions of everything else. An old version can then keep
#' another package from loading (a current `ggplot2` next to a recorded `scales`
#' stopped with "namespace 'scales' 1.2.1 is being loaded, but >= 1.4.0 is
#' required"), or crash R when a current package uses it (a recorded `magrittr`
#' crashed `library(tidyverse)` on R 4.6.1). Both were found in real repositories.
#'
#' The script loads each package in a new R process, so a crash stops only that
#' process, and a namespace that an earlier package loaded does not hide a fault.
#' When a package does not load, a recorded version is set aside, so the current
#' version is used: the one the error names, or else the first recorded package
#' it depends on (or the package itself) without which it loads. A package that
#' does not load without them either is reported, and nothing is set aside for
#' it. The script runs without this package, in a container or in a new process,
#' and works from R 3.6.
#'
#' @param lib the library the packages were installed in
#' @param pkgs the packages the scripts load
#' @param recorded the packages installed at a recorded version
#' @param results_file where the script saves its results, after every package:
#'   a list of `set_aside` (`package`, `because`, `version_installed`, `note`) and
#'   `not_loading` (`package`, `message`)
#'
#' @returns the lines of the script
#' @keywords internal
.repro_load_check_lines <- function(lib, pkgs, recorded, results_file, snapshot_date = NULL) {
  c(
    paste0("lib <- ", deparse1(lib)),
    paste0("pkgs <- ", deparse1(pkgs)),
    paste0("recorded <- ", deparse1(recorded)),
    paste0("results_file <- ", deparse1(results_file)),
    '.libPaths(c(lib, .libPaths()))',
    .repro_repos_lines(snapshot_date),
    # a folder without a DESCRIPTION file is not a package for R
    'aside <- file.path(lib, ".set_aside")',
    'dir.create(aside, showWarnings = FALSE)',
    'load_file <- tempfile(fileext = ".R")',
    'writeLines(c("args <- commandArgs(TRUE)", ".libPaths(c(args[1], .libPaths()))",',
    '             "for (p in args[-1]) suppressPackageStartupMessages(library(p, character.only = TRUE))"), load_file)',
    # away from the folder of the scripts, which can hold an .Rprofile
    'setwd(tempdir())',
    'quote_arg <- function(x) shQuote(x, type = if (.Platform$OS.type == "windows") "cmd" else "sh")',
    'try_load <- function(p) {',
    '  out <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"),',
    '                                  quote_arg(c(load_file, lib, p)), stdout = TRUE, stderr = TRUE, timeout = 300))',
    '  status <- attr(out, "status")',
    '  list(ok = is.null(status) || identical(as.integer(status), 0L), msg = paste(out, collapse = "\\n"))',
    '}',
    'in_lib <- function(p) file.exists(file.path(lib, p, "DESCRIPTION"))',
    'can_go <- function() recorded[vapply(recorded, in_lib, logical(1))]',
    # The current version comes from another library, or is installed.
    'other_copy <- function(p) length(find.package(p, lib.loc = setdiff(.libPaths(), lib), quiet = TRUE)) > 0',
    'use_current <- function(p) {',
    '  file.rename(file.path(lib, p), file.path(aside, p))',
    '  if (!other_copy(p)) try(utils::install.packages(p, lib = lib, quiet = TRUE), silent = TRUE)',
    '}',
    'put_back <- function(p) {',
    '  unlink(file.path(lib, p), recursive = TRUE)',
    '  file.rename(file.path(aside, p), file.path(lib, p))',
    '}',
    'depends_on <- function(p) {',
    '  db <- utils::installed.packages(lib.loc = .libPaths(), noCache = TRUE)',
    '  db <- db[!duplicated(db[, "Package"]), , drop = FALSE]',
    '  unique(unlist(tools::package_dependencies(p, db = db, which = c("Depends", "Imports", "LinkingTo"), recursive = TRUE)))',
    '}',
    'named_in <- function(msg) {',
    '  m <- regmatches(msg, regexec("namespace [^A-Za-z]*([A-Za-z][A-Za-z0-9.]*)[^A-Za-z0-9.]+[0-9.-]+ is (?:being|already) loaded, but",',
    '                               msg, perl = TRUE))[[1]]',
    '  if (length(m) > 1) m[2] else NA_character_',
    '}',
    'have_version <- function(p) {',
    '  v <- suppressWarnings(tryCatch(utils::packageDescription(p, lib.loc = .libPaths(), fields = "Version"),',
    '                                 error = function(e) NA_character_))',
    '  if (length(v) != 1 || is.na(v)) NA_character_ else as.character(v)',
    '}',
    'set_aside <- list(); not_loading <- list(); replaced <- list(); unmet_left <- NULL',
    'save_results <- function() saveRDS(list(set_aside = do.call(rbind, set_aside),',
    '                                        not_loading = do.call(rbind, not_loading),',
    '                                        replaced = do.call(rbind, replaced), unmet = unmet_left), results_file)',
    # The requirements the installed packages do not meet (#652, point 4): an
    # unrecorded package that wants a recorded one newer than recorded is moved
    # to the newest older version that accepts it, a step at a time, in at most
    # five rounds; a recorded version is never raised. What is left is reported.
    paste0("unmet_requirements <- ", paste(deparse(.repro_unmet_requirements, width.cutoff = 500L), collapse = "\n")),
    'fix_requirements <- function() {',
    '  for (round in 1:5) {',
    '    unmet <- unmet_requirements(.libPaths())',
    '    todo <- if (is.null(unmet)) NULL else unmet[unmet$needs %in% recorded & !unmet$package %in% recorded, , drop = FALSE]',
    '    if (is.null(todo) || !nrow(todo)) break',
    '    if (!requireNamespace("remotes", quietly = TRUE)) try(utils::install.packages("remotes", lib = lib, quiet = TRUE), silent = TRUE)',
    '    if (!requireNamespace("remotes", quietly = TRUE)) break',
    '    moved <- FALSE',
    '    for (p in unique(todo$package)) {',
    '      before <- have_version(p)',
    '      if (is.na(before)) next',
    '      ok <- tryCatch({',
    '        suppressWarnings(remotes::install_version(p, version = paste0("< ", before), lib = lib,',
    '                                                  upgrade = "never", dependencies = FALSE, quiet = TRUE))',
    '        TRUE }, error = function(e) FALSE)',
    '      after <- have_version(p)',
    '      if (!ok || is.na(after) || identical(after, before)) next',
    '      moved <- TRUE',
    '      row <- todo[match(p, todo$package), , drop = FALSE]',
    '      replaced[[length(replaced) + 1L]] <<- data.frame(package = p, from = before, to = after,',
    '        needs = row$needs, has = row$has, stringsAsFactors = FALSE)',
    '    }',
    '    if (!moved) break',
    '  }',
    '  unmet <- unmet_requirements(.libPaths())',
    '  unmet_left <<- if (is.null(unmet)) NULL else unmet[unmet$needs %in% recorded, , drop = FALSE]',
    '  save_results()',
    '}',
    'note <- function(p, because) {',
    '  why <- if (identical(p, because)) "the recorded version does not load on R " else',
    '    paste0("the recorded version keeps ", because, " from loading on R ")',
    '  set_aside[[length(set_aside) + 1L]] <<- data.frame(package = p, because = because,',
    '    version_installed = have_version(p), note = paste0(why, getRversion(), ", so the current version was used"),',
    '    stringsAsFactors = FALSE)',
    '  save_results()',
    '}',
    'repair <- function(p) {',
    '  r <- try_load(p)',
    '  if (r$ok) return(invisible(TRUE))',
    # the package the error names, as often as it names one
    '  repeat {',
    '    named <- named_in(r$msg)',
    '    if (is.na(named) || !named %in% can_go()) break',
    '    use_current(named); note(named, p)',
    '    r <- try_load(p)',
    '    if (r$ok) return(invisible(TRUE))',
    '  }',
    # An error that names nothing, or a crash: what p depends on first, then p.
    '  tries <- intersect(depends_on(p), can_go())',
    '  tries <- tries[vapply(tries, other_copy, logical(1))]',
    '  if (p %in% can_go()) tries <- c(tries, p)',
    '  for (x in tries) {',
    '    use_current(x)',
    '    if (try_load(p)$ok) { note(x, p); return(invisible(TRUE)) }',
    '    put_back(x)',
    '  }',
    '  if (length(tries) > 1) {',
    '    for (x in tries) use_current(x)',
    '    if (try_load(p)$ok) { for (x in tries) note(x, p); return(invisible(TRUE)) }',
    '    for (x in tries) put_back(x)',
    '  }',
    '  lines <- strsplit(r$msg, "\\n", fixed = TRUE)[[1]]',
    '  not_loading[[length(not_loading) + 1L]] <<- data.frame(package = p,',
    '    message = paste0("the package does not load: ", substr(paste(utils::head(lines[nzchar(lines)], 5), collapse = " "), 1, 400)),',
    '    stringsAsFactors = FALSE)',
    '  save_results()',
    '  invisible(FALSE)',
    '}',
    'try(fix_requirements(), silent = TRUE)',
    'for (p in pkgs) repair(p)',
    # A conflict can also show only when the packages are loaded together.
    'for (i in seq_along(pkgs)) {',
    '  r <- try_load(pkgs[!pkgs %in% vapply(not_loading, function(x) x$package, "")])',
    '  named <- named_in(r$msg)',
    '  if (r$ok || is.na(named) || !named %in% can_go()) break',
    '  use_current(named); note(named, "the other packages")',
    '}',
    'save_results()'
  )
}

#' Replace recorded versions that keep the installed packages from loading
#'
#' Runs the script of [.repro_load_check_lines()] where the scripts will run, and
#' puts its findings in the install results. Does nothing when no package was
#' installed at a recorded version, since then no recorded version can be at fault.
#'
#' @param install_results the result of [repro_install_deps()] or
#'   [repro_install_deps_docker()]
#' @param lib_dir the library the packages were installed in
#' @param image the Docker image, or NULL to run in a new process on this machine
#' @param timeout the time in seconds for the check
#'
#' @returns `install_results`, with `version_installed` and `version_note` updated
#'   for a replaced package, and `installed` FALSE for a package that does not load
#' @keywords internal
.repro_load_check <- function(install_results, lib_dir, image = NULL, timeout = 1800, snapshot_date = NULL) {
  # in Docker the library is a volume (see .repro_docker_lib_mount()), not this folder
  in_lib <- if (!is.null(image) && !isFALSE(getOption("metacheck.docker_lib_volume", TRUE)))
    install_results$installed %in% TRUE else
    file.exists(file.path(lib_dir, install_results$package, "DESCRIPTION"))
  if (!any(in_lib)) return(install_results)
  at_recorded <- in_lib & install_results$installed & !is.na(install_results$version_recorded) &
    mapply(.repro_same_version, as.character(install_results$version_installed),
           install_results$version_recorded, USE.NAMES = FALSE)
  if (!any(at_recorded)) return(install_results)
  message("[repro]   Checking that the installed packages load (", sum(install_results$installed),
          " packages) ...")

  sandbox_dir <- tempfile("repro_load_check_")
  dir.create(sandbox_dir, recursive = TRUE)
  on.exit(unlink(sandbox_dir, recursive = TRUE), add = TRUE)
  in_docker <- !is.null(image)
  lib_path <- normalizePath(lib_dir, winslash = "/", mustWork = FALSE)
  lines <- .repro_load_check_lines(
    if (in_docker) "/rlib" else lib_path,
    install_results$package[install_results$installed],
    install_results$package[at_recorded],
    if (in_docker) "/sandbox/results.rds" else file.path(normalizePath(sandbox_dir, winslash = "/"), "results.rds"),
    snapshot_date = snapshot_date)
  script <- file.path(sandbox_dir, "check.R")
  con <- file(script, open = "wb", encoding = "UTF-8")
  writeLines(lines, con, useBytes = TRUE)
  close(con)

  container_name <- .repro_docker_container_name()
  res <- tryCatch(
    if (in_docker) {
      # as for the install: the network is on, because a replaced package may need installing
      processx::run("docker", c("run", "--rm", "--name", container_name,
                                "--user", .repro_docker_uid(),
                                "--cap-drop", "ALL",
                                "--security-opt", "no-new-privileges",
                                "--pids-limit", "512",
                                .repro_docker_resource_args(),
                                "-v", .repro_docker_bind(sandbox_dir, "/sandbox"),
                                "-v", .repro_docker_lib_mount(lib_dir, "/rlib", image = image),
                                image, "Rscript", "/sandbox/check.R"),
                    error_on_status = FALSE, timeout = timeout)
    } else {
      processx::run(file.path(R.home("bin"), "Rscript"), script,
                    error_on_status = FALSE, timeout = timeout)
    }, error = function(e) NULL)
  if (in_docker && (is.null(res) || isTRUE(res$timeout))) .repro_docker_stop(container_name)

  found <- tryCatch(readRDS(file.path(sandbox_dir, "results.rds")), error = function(e) NULL)
  if (is.null(found)) {
    warning("reproducibility_check(): the check that the installed packages load did not finish, ",
            "so a recorded version may keep a package from loading.", call. = FALSE)
    return(install_results)
  }
  .repro_load_check_apply(install_results, found)
}

# Puts what the load check found in the install results.
.repro_load_check_apply <- function(install_results, found) {
  gone <- found$set_aside
  for (i in seq_len(NROW(gone))) {
    row <- match(gone$package[i], install_results$package)
    if (is.na(row)) next
    install_results$version_installed[row] <- gone$version_installed[i]
    install_results$version_note[row] <- gone$note[i]
  }
  bad <- found$not_loading
  for (i in seq_len(NROW(bad))) {
    row <- match(bad$package[i], install_results$package)
    if (is.na(row)) next
    install_results$installed[row] <- FALSE
    install_results$message[row] <- bad$message[i]
    install_results$category[row] <- .repro_classify_install_message(bad$message[i])
  }
  # an unrecorded package moved to an older version that accepts a recorded one (#652)
  moved <- found$replaced
  for (i in seq_len(NROW(moved))) {
    row <- match(moved$package[i], install_results$package)
    if (is.na(row)) next
    install_results$version_installed[row] <- moved$to[i]
    install_results$version_note[row] <- sprintf("moved from %s to %s, the newest version that accepts the recorded %s %s",
                                                 moved$from[i], moved$to[i], moved$needs[i], moved$has[i])
  }
  # for the report: also the dependencies, which have no row of their own
  attr(install_results, "requirements") <- list(replaced = found$replaced, unmet = found$unmet)
  install_results
}

# The failure message for a package that could not be loaded after its
# install step. install.packages() does not stop for a package it cannot
# find: it warns "package 'x' is not available for this version of R" and
# returns normally. Without this, the load check that follows reported
# "installed but package 'x' is not loadable" -- claiming an install that
# never happened, in wording .repro_classify_install_message() cannot place,
# so a name that is not a package at all was listed as an uncategorised
# failure (issue #421). The install step's own "not available" warning is the
# real reason, so it is reported instead when there is one. `reason` is what R
# said when loading failed (see .repro_load_error()).
.repro_not_loadable_msg <- function(pkg, warnings, reason = "") {
  unavailable <- grep("is not available", warnings, value = TRUE, fixed = TRUE)
  if (length(unavailable) > 0) return(paste(unique(unavailable), collapse = "; "))
  paste0("installed but package '", pkg, "' is not loadable", if (nzchar(reason)) paste0(": ", reason))
}

# What R says when a package does not load, on one line: often a system library
# that is missing, which "is not loadable" alone does not tell.
.repro_load_error <- function(pkg, lib_dir) {
  msg <- tryCatch({
    loadNamespace(pkg, lib.loc = c(lib_dir, .libPaths()))
    ""
  }, error = function(e) conditionMessage(e))
  substr(gsub("[[:space:]]+", " ", msg), 1, 300)
}

#' Classify why a package installation failed
#'
#' `repro_install_deps()`/`repro_install_deps_docker()` already capture the raw
#' error text for a failed package, but the raw text alone does not say what
#' KIND of failure it was — and the distinction matters for what a reader
#' should do about it: a package genuinely gone from CRAN with no successor is
#' a real, permanent problem (worth reporting as-is), a transient network
#' hiccup is worth an automatic retry rather than treating as conclusive, and a
#' missing compiler toolchain is an environment-setup gap, not a defect in the
#' paper's own code. None of these change whether the install COUNTS as a
#' failure (they still do, and still stay out of the traffic light — see the
#' module's own dependency-unavailable handling), only how informative the
#' report is about the subtype.
#'
#' Matched against the install error message's own text with a fixed set of
#' regexes, most-specific first, so a message that could plausibly match more
#' than one category (rare, but not impossible) is not misassigned to a looser
#' pattern. A message matching none of them is `"other"` — the raw `message`
#' column is always still the authoritative text; this is advisory framing on
#' top of it, not a replacement for reading the message.
#'
#' `install.packages()`'s own standard CRAN-unavailability message —
#' `"package 'x' is not available for this version of R"` — is CRAN's ONE
#' generic wording for two different real causes (the package was removed/
#' archived entirely, or a current version simply never supported this R
#' release) and does not itself say which one applies; confirmed directly
#' against real R output rather than assumed. Splitting those into two
#' categories from the message text alone would be a guess this classifier
#' does not make — both are reported as `"cran_unavailable"`, and the CRAN
#' Archive retry's own `via_archive` result elsewhere already provides the
#' real, non-guessed signal for the archived case ([repro_install_deps()]),
#' since a successful Archive install proves that specific cause rather than
#' inferring it from wording.
#'
#' @param msg the error message text (`repro_install_deps()`'s own `message`
#'   column for one failed row)
#'
#' A package that Docker's second pass found in none of the places it looks
#' (Bioconductor, the CRAN Archive, the list of known places, R-Forge, R-universe) is
#' `"source_unknown"`: the code loads it without saying where it comes from.
#'
#' @returns a single category string: `"source_unknown"`, `"cran_unavailable"`,
#'   `"system_library"` (a library of the operating system the package needs
#'   is missing), `"compile_failure"`, `"network"`,
#'   `"transitive_dependency_missing"`, or `"other"`
#' @keywords internal
.repro_classify_install_message <- function(msg) {
  if (is.null(msg) || is.na(msg) || !nzchar(msg)) return("other")

  # Our own time limit for installing in Docker ran out, which says nothing
  # about the network, so it must not reach the "timed out" pattern below.
  if (grepl("^docker install timed out after", msg)) return("other")

  # Docker's second pass looked everywhere it knows and found the package in
  # none of those places (see .repro_docker_elsewhere_lines()): the code does not
  # say where it comes from (#389). Before "not available", which it also says.
  if (grepl("found nowhere else: ", msg, fixed = TRUE)) return("source_unknown")

  # A source build that failed partway through compiling/configuring — most
  # often a missing system library or compiler toolchain, not an R-level
  # problem at all. Checked before the broader patterns below: a compile
  # failure's own text ("non-zero exit status") never overlaps with them, but
  # checking it first keeps this category's meaning narrow and unambiguous.
  # NOTE: a bare "error: " substring was deliberately tried and dropped here —
  # R wraps almost any condition's own text in "Error: ..." regardless of
  # cause (confirmed: it false-matched a GitHub 404 "not found" message that
  # has nothing to do with compiling), so it is not a usable compile signal on
  # its own; every pattern below is specific to an actual build-tool message.
  # A system library the package needs is not on the computer (#652): the
  # linker or configure says so, or the installed package cannot load its
  # shared object. Before compile_failure, whose text such a message also has.
  if (grepl("cannot open shared object file|error while loading shared libraries|unable to load shared object|Package .?[A-Za-z0-9_+.-]+.? was not found|No package .?[A-Za-z0-9_+.-]+.? found|cannot find -l[A-Za-z0-9_+.-]+|\\.h: No such file or directory|failed to find (the )?[A-Za-z0-9_+.-]+ (library|headers)",
           msg, ignore.case = TRUE, perl = TRUE))
    return("system_library")

  if (grepl("configure(:| failed| error)|non-zero exit status|compilation failed|make(:| error)\\b|\\bgcc\\b|g\\+\\+|gfortran",
           msg, ignore.case = TRUE, perl = TRUE))
    return("compile_failure")

  # Could not even reach the repository/host — a transient condition, worth
  # retrying, not evidence the package is unavailable.
  if (grepl("could not resolve host|couldn.t connect to server|timed? ?out|connection (refused|reset|timed out)|network is unreachable|ssl (connect|certificate) error|could not reach",
           msg, ignore.case = TRUE, perl = TRUE))
    return("network")

  # The package ITSELF is not being installed here — a NAMED dependency of it
  # is what's missing/unavailable ("there is no package called 'x'", "dependency
  # 'x' is not available for package 'y'"). Checked before the generic
  # cran_unavailable pattern below, since "dependency 'x' is not available..."
  # would otherwise also match that broader "is not available" wording and be
  # misclassified as the package's own CRAN availability, not its dependency's.
  if (grepl("there is no package called|depend(s|ency|encies) .*(is|are) not available|unable to (find|locate) (required )?package",
           msg, ignore.case = TRUE, perl = TRUE))
    return("transitive_dependency_missing")

  # CRAN's generic "not available" wording — covers both a fully archived
  # package and one simply incompatible with this R version; see roxygen above
  # for why those are not split further.
  if (grepl("is not available (for|as a package)|package .* is not available|was built (for|under) R version",
           msg, ignore.case = TRUE, perl = TRUE))
    return("cran_unavailable")

  "other"
}

#' Install a package's most recent CRAN Archive version
#'
#' Every package ever published to CRAN keeps its full version history under
#' the CRAN Archive (`https://cran.r-project.org/src/contrib/Archive/<pkg>/`),
#' even after the live repository stops serving it. This lists that directory,
#' takes the most recent version by file modification time (the directory
#' listing carries no other reliable ordering), and installs the source
#' tarball directly — the one fallback worth trying automatically when a
#' CRAN-source dependency is not on live CRAN, since it needs no extra
#' service or paper-specific date, just the package name.
#'
#' @param pkg the package name
#' @param install_lib the library to install into (the real library for
#'   `cran_to_main_lib`, else the throwaway `lib_dir`)
#' @param lib_dir the throwaway library (checked for loadability, same as the
#'   caller's main install path)
#'
#' @returns a list `ok` (logical), `msg` (character, error text on failure),
#'   `version` (the Archive version installed, or NA)
#' @keywords internal
.repro_cran_archive_install <- function(pkg, install_lib, lib_dir) {
  fail <- function(msg) list(ok = FALSE, msg = msg, version = NA_character_)
  archive_url <- paste0("https://cran.r-project.org/src/contrib/Archive/", pkg, "/")
  # The HTTP status is only in readLines()'s warning ("... HTTP status was
  # '404 Not Found'"); its error just says "cannot open the connection".
  # A 404 means the Archive has no folder for this package -- it was never
  # archived, or is not a CRAN package at all -- not that CRAN was
  # unreachable. Reporting it as "could not reach" made
  # .repro_classify_install_message() file every such package as a network
  # problem (issue #421).
  read_warnings <- character(0)
  listing <- withCallingHandlers(
    tryCatch(readLines(archive_url, warn = FALSE), error = function(e) NULL),
    warning = function(w) {
      read_warnings <<- c(read_warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
  if (is.null(listing)) {
    if (any(grepl("404", read_warnings, fixed = TRUE)))
      return(fail("package not found in the CRAN Archive"))
    return(fail("could not reach the CRAN Archive listing"))
  }

  # The Archive's directory listing is an HTML index: each row names a source
  # tarball "<pkg>_<version>.tar.gz" and its own modification date, which is
  # the only ordering signal available (versions do not always sort
  # lexically, e.g. "1.9" vs "1.10"). Take the row with the LATEST date.
  tarball_pat <- paste0(pkg, "_[0-9][^\"']*\\.tar\\.gz")
  hit_lines <- grep(tarball_pat, listing, value = TRUE)
  if (length(hit_lines) == 0)
    return(fail("package not found in the CRAN Archive"))

  date_pat <- "(\\d{4}-\\d{2}-\\d{2} \\d{2}:\\d{2})"
  # A line without a date sorts last: given the whole line, as.POSIXct()
  # stopped, and the whole install failed (U135)
  date_txt <- ifelse(grepl(date_pat, hit_lines, perl = TRUE),
                     sub(paste0(".*", date_pat, ".*"), "\\1", hit_lines), NA_character_)
  dates <- as.POSIXct(date_txt, format = "%Y-%m-%d %H:%M", tz = "UTC")
  files <- regmatches(hit_lines, regexpr(tarball_pat, hit_lines))
  ord <- if (all(is.na(dates))) order(files, decreasing = TRUE) else
    order(is.na(dates), -as.numeric(dates))
  latest_file <- files[ord][1]
  version <- sub(paste0("^", pkg, "_(.*)\\.tar\\.gz$"), "\\1", latest_file)
  tarball_url <- paste0(archive_url, latest_file)

  ok <- tryCatch({
    if (requireNamespace("remotes", quietly = TRUE)) {
      # remotes::install_url() resolves the tarball's OWN Imports/Depends from
      # live CRAN before installing it; a plain install.packages(repos = NULL,
      # type = "source") does not (repos = NULL disables all dependency
      # resolution, since it means "this is a direct file, not a repository
      # lookup") — confirmed as a real, general bug, not specific to one
      # package: an archived package with ANY unmet CRAN dependency fails
      # R CMD INSTALL with a non-zero exit status here, which read as "this
      # package cannot be installed on this R version" even though the
      # package itself installs fine once its dependencies are present
      # (confirmed against dynamic 1.1.0's own missing `simstandard` import).
      remotes::install_url(tarball_url, dependencies = NA, lib = install_lib,
                           upgrade = "never", quiet = FALSE)
    } else {
      # No remotes: fall back to the old dependency-blind path rather than
      # failing outright — still works for an archived package with no unmet
      # dependencies of its own.
      utils::install.packages(tarball_url, lib = install_lib,
                              repos = NULL, type = "source", quiet = FALSE)
    }
    if (!requireNamespace(pkg, quietly = TRUE, lib.loc = lib_dir) &&
        !requireNamespace(pkg, quietly = TRUE))
      stop(.repro_not_loadable_msg(pkg, character(0), .repro_load_error(pkg, lib_dir)))
    TRUE
  }, error = function(e) conditionMessage(e))
  if (isTRUE(ok)) list(ok = TRUE, msg = "", version = version)
  else fail(ok)
}

# A script's path in its repository (forward slashes, nothing in front), or its
# file name when it has no path.
.repro_script_path <- function(files) {
  path <- if ("file_path" %in% names(files)) as.character(files$file_path) else
    rep(NA_character_, nrow(files))
  none <- is.na(path) | !nzchar(path)
  path[none] <- files$file_name[none]
  sub("^(\\./|/)+", "", gsub("\\\\", "/", path))
}

# A name of its own for each script of a paper. Every step of the check knows a
# script by file_name, which holds no folder, so scripts that share a name (not
# byte-identical copies, which are removed first) shared one result, and only
# the first ran (#568). A name that occurs once stays as it is, so results stay
# comparable. A repeated name becomes the script's path, which still ends in
# the file name; with the repository in front when the path repeats too (the
# same path in a GitHub and a Zenodo copy), and as a last resort a number.
# `taken` holds names already used by the other language.
.repro_unique_script_names <- function(files, taken = character(0)) {
  out <- files$file_name
  key <- tolower(out)
  repeated <- key %in% c(key[duplicated(key)], tolower(taken))
  if (!any(repeated)) return(out)
  out[repeated] <- .repro_script_path(files)[repeated]
  clashes <- function() {
    k <- tolower(out)
    repeated & k %in% c(k[duplicated(k)], tolower(taken))
  }
  if ("repo_name" %in% names(files)) {
    repo <- as.character(files$repo_name)
    add <- clashes() & !is.na(repo) & nzchar(repo)
    out[add] <- paste0(repo[add], "/", out[add])
  }
  left <- clashes()
  out[left] <- sprintf("%d/%s", which(left), out[left])
  out
}

# The path to tell a script's folder from, for repro_run_order(): its unique
# name when that holds a folder (it may have the repository in front), else its
# path in the repository.
.repro_order_path <- function(files) {
  ifelse(grepl("/", files$file_name, fixed = TRUE), files$file_name, .repro_script_path(files))
}

# Where repro_write_scripts() puts each script (`script_paths`): its own path in
# the repository. Two scripts with one place (the same path in two repositories)
# go by their unique names, and no script is put above the sandbox.
.repro_script_places <- function(files) {
  fname <- files$file_name
  out <- .repro_script_path(files)
  k <- tolower(out)
  clash <- !is.na(k) & k %in% k[!is.na(k) & duplicated(k)]
  out[clash] <- fname[clash]
  gsub("(^|/)\\.\\.(?=/|$)", "\\1_", out, perl = TRUE)
}

# Where code file `idx` of `files` (code_check's table) came from, for the
# report: its link, else its path in the repository, else NA. Never its
# place on the computer that runs the check, which on a server is the
# server's job folder (Lakens/tue_datamanager_check#5, item 2).
.repro_shown_location <- function(files, idx) {
  col <- function(nm) if (nm %in% names(files)) as.character(files[[nm]][idx]) else rep(NA_character_, length(idx))
  url <- col("file_url")
  # the path in the deposit, not where unpacking its archive put the file (#648)
  path <- dplyr::coalesce(col("file_path_deposit"), col("file_path"))
  ifelse(!is.na(url) & grepl("^https?://", url), url,
         ifelse(!is.na(path) & nzchar(path), path, NA_character_))
}

# The time for all of a paper's scripts together: the moment after which no
# script is started (NULL: no limit), and the seconds left until then
# (Lakens/tue_datamanager_check#4, item 6). A clock time (POSIXct) is the
# deadline itself, such as a server's job limit minus the time for the report.
.repro_deadline <- function(total_timeout) {
  if (is.null(total_timeout) || length(total_timeout) != 1 || is.na(total_timeout)) return(NULL)
  if (inherits(total_timeout, "POSIXct")) return(total_timeout)
  if (!is.finite(total_timeout)) return(NULL)
  Sys.time() + total_timeout
}
# The time limit as the report names it, for scripts not started because of it.
.repro_deadline_text <- function(total_timeout) {
  if (inherits(total_timeout, "POSIXct")) return("the time for all scripts together")
  sprintf("the time for all scripts together (%g minutes, `total_timeout`)", total_timeout / 60)
}
# A pass after the first runs scripts it changed (added lines, a new order,
# old defaults, a fetched or placed file). A script of such a pass that the
# time left for all scripts stopped (error_type "deadline", set by the
# runners), or did not start, says nothing about the change: it is
# skipped_time_limit, never the first pass's failure the change was meant to
# fix. A script got the last second of the paper and was reported as timed
# out (#581). In the first pass, such a script stays timed_out: it is slow.
.repro_later_pass <- function(res) {
  if (is.null(res) || !nrow(res)) return(res)
  cut <- res$outcome %in% "timed_out" & res$error_type %in% "deadline"
  if (any(cut)) {
    res$outcome[cut] <- "skipped_time_limit"
    res$error[cut] <- sprintf(
      "stopped after %d s: the time for all scripts together had run out",
      as.integer(ceiling(as.numeric(res$elapsed[cut]))))
  }
  res
}

.repro_time_left <- function(deadline) {
  if (is.null(deadline)) return(Inf)
  as.numeric(difftime(deadline, Sys.time(), units = "secs"))
}
# A length of time as words, for the progress display: "12 sec", "4 min", "1 h 5 min".
.repro_duration <- function(secs) {
  secs <- max(0, round(secs))
  if (secs < 60) return(sprintf("%d sec", as.integer(secs)))
  mins <- as.integer(round(secs / 60))
  if (mins < 60) return(sprintf("%d min", mins))
  sprintf("%d h %d min", mins %/% 60L, mins %% 60L)
}
# What the install step is doing, with the time so far and an estimate of the
# time left from the packages finished so far. The estimate is rough: one package
# can take far longer to build than the others.
.repro_install_what <- function(i, n, pkg, version, started) {
  elapsed <- as.numeric(difftime(Sys.time(), started, units = "secs"))
  sprintf("Installing %s%s (%d of %d, %s so far%s)", pkg,
          if (is.na(version)) "" else paste0(" ", version), i, n, .repro_duration(elapsed),
          if (i > 1) sprintf(", about %s left", .repro_duration(elapsed / (i - 1) * (n - i + 1))) else "")
}
# The seconds for installing a paper's packages. Unless `install_timeout` says
# otherwise it is the per-script `timeout` as before, or at least an hour when
# recorded versions are installed, since those are built from source. With a
# clock time (such as a server's job limit), installing may take at most half of
# what is left, so that the scripts still get to run.
.repro_install_limit <- function(install_timeout, timeout, total_timeout, recorded = FALSE) {
  limit <- install_timeout %||% if (isTRUE(recorded)) max(timeout, 3600) else timeout
  if (inherits(total_timeout, "POSIXct"))
    limit <- min(limit, max(60, .repro_time_left(total_timeout) / 2))
  limit
}

# With a clock time as `total_timeout` (a server's job limit minus the time for
# its report): TRUE when at most `need` seconds are left. Always FALSE for a time
# in seconds, which counts from the first script and so has not begun.
.repro_short_of_time <- function(total_timeout, need = 0) {
  inherits(total_timeout, "POSIXct") && .repro_time_left(total_timeout) <= need
}

# The clock time by which copying the repository must stop: `total_timeout`
# when it is one, else NULL (no limit).
.repro_clock_deadline <- function(total_timeout) {
  if (inherits(total_timeout, "POSIXct")) total_timeout else NULL
}

# The seconds a clock time as `total_timeout` must leave when the code check
# starts, for it to copy the repository, install its packages and run its
# scripts. With less, none of that is done and every script is recorded as not
# started (skipped_time_limit), so that the job still has its time for the
# report. Copying a large repository alone can take longer: 10,658 files took
# 16 minutes on the metacheck server, after the other checks had left 12, and
# the server stopped the job before its report. The option
# `metacheck.repro_min_time` sets it (default 900, 15 minutes).
.repro_min_prep_time <- function() {
  as.numeric(getOption("metacheck.repro_min_time", 900))
}

# The sentence for the report when the code check started with too little time
# left (see .repro_min_prep_time()); "" otherwise.
.repro_no_prep_text <- function(left) {
  if (is.null(left)) return("")
  sprintf(paste0(" The checks before this one had left %s before the time limit, too",
                 " little to copy the repository, install its packages and run its",
                 " scripts (at least %s), so none of that was done."),
          .repro_duration(left), .repro_duration(.repro_min_prep_time()))
}

#' Run the paper's scripts, in order, in isolated subprocesses
#'
#' Runs each script with [callr::r()] from `run_dir`, with `lib_dir` prepended to
#' the subprocess `.libPaths()` so the throwaway library is seen. Each run is
#' bounded by `timeout` seconds; its exit, error, stdout and stderr are captured.
#' A script whose inputs are known-missing (in `skip`) is not run — it is
#' recorded `skipped_missing_inputs`, since it cannot succeed and would only
#' produce a confusing error. callr isolates a crash to the subprocess; it does
#' not sandbox the filesystem or network, so this only runs on explicit opt-in.
#'
#' @param run_tbl `repro_write_scripts()` output (`file_name`, `script_path`,
#'   `run_dir`)
#' @param order a vector of `file_name`s in the order to run (unplaceable files
#'   are appended at the end in input order)
#' @param lib_dir throwaway library to expose to each subprocess (or NULL)
#' @param timeout per-script timeout in seconds
#' @param skip character vector of `file_name`s to record as
#'   `skipped_missing_inputs` instead of running
#' @param parses named logical (by file_name); a file that will not parse is
#'   recorded `not_parsed` and not run
#' @param failed_deps character vector of package names that
#'   [repro_install_deps()] could not install (CRAN Archive retry included) —
#'   used only to tell apart a script that failed because ITS OWN dependency is
#'   genuinely unavailable (`dependency_unavailable`) from a script that failed
#'   for any other reason (`errored`), so an unavailable package does not read
#'   as a bug in the paper's code
#'
#' @returns a data frame with `file_name`, `outcome` (one of `ran_ok`,
#'   `errored`, `timed_out`, `not_parsed`, `skipped_missing_inputs`,
#'   `dependency_unavailable`), `error` (message or ""), `error_type`
#'   (`undefined_variable`, `timeout`, `dependency_unavailable`, `runtime`, or
#'   NA), `undefined_var` (the missing variable name when
#'   `error_type == "undefined_variable"`, else NA), `stdout`, `stderr`,
#'   `elapsed` (seconds), and `script_lines` (list-column: the EXECUTED script's
#'   own text, one element per source line — the exact text `stdout`'s echoed
#'   statements were run from, so [read_r_output()] can match them back to a
#'   line number; empty character(0) for a script that did not run),
#'   `captures`, and `started_at`, `ended_at` (when the run started and ended,
#'   ISO 8601 in UTC) and `exit_status` (the process's exit status, as callr
#'   reports it; NA for a script that did not run or reached a time limit),
#'   kept for a TRO (see `R/provenance.R`).
#' @param deadline the time ([Sys.time()] plus the time for all scripts
#'   together) after which no script is started, recorded as
#'   `skipped_time_limit`; a running script is stopped then. `NULL` (the
#'   default) sets no such limit.
#' @export
#' @examples
#' \donttest{
#' if (requireNamespace("callr", quietly = TRUE)) {
#'   root <- file.path(tempdir(), "run_demo")
#'   plan <- data.frame(file_name = "analysis.R", target_path = "analysis/analysis.R")
#'   code <- list(analysis.R = c("x <- c(1, 2, 3)", "print(mean(x))"))
#'   run_tbl <- repro_write_scripts(code, list(), plan, root)
#'   res <- repro_run_scripts(run_tbl, order = "analysis.R")
#'   res[, c("file_name", "outcome")]
#' }
#' }
repro_run_scripts <- function(run_tbl, order, lib_dir = NULL, timeout = 600,
                              skip = character(0), parses = NULL,
                              failed_deps = character(0), deadline = NULL) {
  if (is.null(run_tbl) || nrow(run_tbl) == 0)
    return(data.frame(file_name = character(0), outcome = character(0),
                      error = character(0), error_type = character(0),
                      undefined_var = character(0), stdout = character(0),
                      stderr = character(0), elapsed = numeric(0)) |>
             dplyr::mutate(script_lines = list(), captures = list()) |> .repro_add_run_clock())
  if (!requireNamespace("callr", quietly = TRUE))
    stop("the 'callr' package is required to execute code (execute = TRUE).",
         call. = FALSE)

  # Order the files: placeable ones by the given order, the rest appended.
  ordered_names <- c(order[order %in% run_tbl$file_name],
                     setdiff(run_tbl$file_name, order))
  libs <- if (!is.null(lib_dir)) c(lib_dir, .libPaths()) else .libPaths()

  pb_run <- pb(length(ordered_names), ":what [:bar] :current/:total")
  pb_run$tick(0, list(what = ""))
  on.exit(pb_run$terminate())
  run_started <- Sys.time()

  # each script's start, end and exit status, for run_results' started_at,
  # ended_at and exit_status (see .repro_add_run_clock(), R/provenance.R)
  clock <- new.env()
  run_one <- function(fn) {
    pb_run$tick(1, list(what = sprintf("Running %s (%s so far)", fn, .repro_duration(
      as.numeric(difftime(Sys.time(), run_started, units = "secs"))))))
    row <- run_tbl[run_tbl$file_name == fn, ][1, ]

    no_lines <- function(df) dplyr::mutate(df, script_lines = list(character(0)),
                                           captures = list(NULL))
    if (!is.null(parses) && fn %in% names(parses) && !isTRUE(parses[[fn]]))
      return(no_lines(data.frame(file_name = fn, outcome = "not_parsed", error = "",
                        error_type = NA_character_, undefined_var = NA_character_,
                        stdout = "", stderr = "", elapsed = 0)))
    if (fn %in% skip)
      return(no_lines(data.frame(file_name = fn, outcome = "skipped_missing_inputs",
                        error = "", error_type = NA_character_,
                        undefined_var = NA_character_,
                        stdout = "", stderr = "", elapsed = 0)))
    # Once the time for all scripts together has run out, a script is not
    # started; a script that is started stops when that time runs out
    # (Lakens/tue_datamanager_check#4, item 6)
    left <- .repro_time_left(deadline)
    if (left <= 0)
      return(no_lines(data.frame(file_name = fn, outcome = "skipped_time_limit",
                        error = "not started: the time for all scripts together had run out",
                        error_type = NA_character_, undefined_var = NA_character_,
                        stdout = "", stderr = "", elapsed = 0)))
    # the time left for all scripts, not the script's own limit, may stop it (#581)
    cut_by_deadline <- ceiling(left) < timeout
    timeout <- min(timeout, ceiling(left))

    # The EXECUTED script's own text (path-rewritten, setwd()-commented — what
    # actually ran), one element per source line: this is what read_r_output()
    # matches echoed statements against to recover a line number, so it must be
    # read from script_path (not the pre-rewrite code_text_list) to stay aligned
    # with what the echo in stdout actually shows.
    exec_lines <- tryCatch(.utf8_lines(readLines(row$script_path, warn = FALSE)),
                           error = function(e) character(0))

    # DEBUG (TEMPORARY — remove before release): announce each script as it starts
    # and finishes, so a hang is pinned to the exact script and its wall time.
    message("[repro]   -> running '", fn, "' (timeout ", timeout, "s) ...")

    # Capture the child's stdout/stderr to FILES, not OS pipes. With stdout = "|"
    # callr routes output through a pipe the parent only drains after the call
    # returns; a chatty script fills the pipe buffer and the child blocks on
    # write while the parent blocks on wait — a deadlock (this is the hang).
    # Redirecting to files removes the buffer entirely, so no script can wedge
    # the run, and the output is still captured (read back below).
    out_file <- tempfile(fileext = ".out")
    err_file <- tempfile(fileext = ".err")
    # Sidecar for CAPTURED RESULT OBJECTS (R/r-capture.R). A task callback in
    # the child records each top-level statistical object — the object itself,
    # not what it printed — so p-values, statistic identities and coefficient
    # matrices come back exact instead of re-parsed from console text. Written
    # by the child on exit; absent if the script died before writing, in which
    # case the stdout path alone is used.
    cap_file <- tempfile(fileext = ".rds")
    t0 <- Sys.time()
    clock$started <- t0
    out <- tryCatch(
      callr::r(
        # callr::r() has no working-directory argument, so set it INSIDE the
        # subprocess before sourcing, so the script's relative paths resolve
        # against the materialised layout root.
        .r_capture_runner(),
        args = list(script = row$script_path, wd = row$run_dir,
                    capture_file = cap_file,
                    helpers = .r_capture_helpers()),
        libpath = libs,
        timeout = timeout, error = "error",
        stdout = out_file, stderr = err_file),
      error = function(e) e)
    elapsed <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
    clock$ended <- Sys.time()
    clock$status <- if (inherits(out, "condition")) .repro_exit_status(out) else 0L
    captures <- if (file.exists(cap_file))
      tryCatch(readRDS(cap_file), error = function(e) NULL) else NULL
    unlink(cap_file)

    # Read whatever the child wrote before it finished / errored / timed out.
    read_cap <- function(f) if (file.exists(f))
      paste(.utf8_lines(readLines(f, warn = FALSE)), collapse = "\n") else ""
    so <- read_cap(out_file); se <- read_cap(err_file)
    unlink(c(out_file, err_file))

    message("[repro]   <- '", fn, "' done in ", round(elapsed, 1), "s (",
            if (inherits(out, "condition")) "condition/error" else "ok",
            "; stdout ", nchar(so), " chars, stderr ", nchar(se), " chars)")

    # callr signals a timeout with a classed condition; a script error arrives as
    # a callr "error in processx"/"callr_error" carrying the child's message.
    if (inherits(out, "condition")) {
      # only callr's own class says the time limit was passed: the message also
      # holds the script's own error text, which may say "timed out" itself
      is_timeout <- inherits(out, "callr_timeout_error")
      msg <- conditionMessage(out)
      # Classify the error. An "object 'X' not found" is special: it usually
      # means the script expected a variable an earlier (unrun / separately-run)
      # script defined — the classic symptom of a snippet meant to be source()d
      # into a larger session, not run standalone. We capture the variable name;
      # a later phase uses it as a run-order signal (the file defining X should
      # precede this one). Check both the callr message and the captured stderr,
      # since the child's own error text lands in stderr.
      #
      # R phrases a missing FUNCTION differently from a missing variable
      # ("could not find function \"foo\"" vs "object 'x' not found") — both are
      # the same underlying problem (an unresolved top-level symbol, usually
      # because the script that defines it was never run/sourced first), so
      # both patterns are checked and feed the same undefined_var extraction.
      undef_pat <- "object ['\"]([^'\"]+)['\"] not found"
      fn_pat    <- "could not find function ['\"]([^'\"]+)['\"]"
      undef_src <- if (grepl(undef_pat, msg)) msg else
        if (grepl(undef_pat, se)) se else
        if (grepl(fn_pat, msg)) msg else
        if (grepl(fn_pat, se)) se else NA_character_
      undef_var <- if (!is.na(undef_src) && grepl(undef_pat, undef_src))
        sub(paste0(".*", undef_pat, ".*"), "\\1",
            regmatches(undef_src, regexpr(undef_pat, undef_src)))
        else if (!is.na(undef_src) && grepl(fn_pat, undef_src))
        sub(paste0(".*", fn_pat, ".*"), "\\1",
            regmatches(undef_src, regexpr(fn_pat, undef_src)))
        else NA_character_

      # A script that library()/require()s a package we already know FAILED to
      # install (even after the CRAN Archive retry — see repro_install_deps())
      # is not a bug in the paper's code: it never got the chance to run its
      # real analysis. R's own error for this is "there is no package called
      # 'x'" (from library()) or the same text via require()'s stop-on-failure
      # form; match it against failed_deps rather than trusting the message's
      # wording alone, so a script that merely REFERENCES an unavailable
      # package's name elsewhere is not misclassified.
      # curly quotes too: in a UTF-8 locale R writes them around the name,
      # which the ASCII-only quotes missed, so the script was "errored", not
      # dependency_unavailable (U132)
      nopkg_pat <- "there is no package called ['\"\u2018]([^'\"\u2019]+)['\"\u2019]"
      nopkg_src <- if (grepl(nopkg_pat, msg)) msg else
        if (grepl(nopkg_pat, se)) se else NA_character_
      nopkg_var <- if (!is.na(nopkg_src))
        sub(paste0(".*", nopkg_pat, ".*"), "\\1",
            regmatches(nopkg_src, regexpr(nopkg_pat, nopkg_src))) else NA_character_
      dep_unavailable <- !is.na(nopkg_var) && nopkg_var %in% failed_deps

      etype <- if (is_timeout) "timeout"
               else if (dep_unavailable) "dependency_unavailable"
               else if (!is.na(undef_var)) "undefined_variable"
               else "runtime"
      outc <- if (is_timeout) "timed_out"
              else if (dep_unavailable) "dependency_unavailable"
              else "errored"
      # stopped by the time left for all scripts, not its own limit (#581)
      if (is_timeout && isTRUE(cut_by_deadline)) etype <- "deadline"
      data.frame(file_name = fn, outcome = outc,
                 error = msg, error_type = etype, undefined_var = undef_var,
                 stdout = so, stderr = se, elapsed = elapsed) |>
        dplyr::mutate(script_lines = list(exec_lines),
                      captures = list(captures))
    } else {
      data.frame(file_name = fn, outcome = "ran_ok", error = "",
                 error_type = NA_character_, undefined_var = NA_character_,
                 stdout = so, stderr = se, elapsed = elapsed) |>
        dplyr::mutate(script_lines = list(exec_lines),
                      captures = list(captures))
    }
  }
  rows <- lapply(ordered_names, function(fn) {
    rm(list = ls(clock), envir = clock)
    .repro_add_run_clock(run_one(fn), clock)
  })
  .repro_add_run_clock(dplyr::bind_rows(rows))
}
