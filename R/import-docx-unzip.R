# Word (.docx): reading the ZIP archive's parts ----
#
# A .docx file is a ZIP archive (unlike the single-file XML package
# R/import-office.R reads, where the whole document is already one XML
# file): this unzips it and reads word/document.xml and the other parts
# the readers in R/import-docx-*.R need, each with namespace prefixes
# removed by `.xml_read_plain()` (so `.word_blocks()`/`.word_inline()`,
# written for the single-file package, apply unchanged).

#' A package relationship part's targets, by relationship type
#'
#' A `.rels` file's `Target` is usually relative to the part that owns it
#' (resolved against its directory), rarely absolute (a leading "/", rooted
#' at the archive itself).
#'
#' @param rels_path path to the `.rels` file, or NULL/absent
#' @param owner_dir the directory the owning part is in, for a relative target
#' @returns a named vector: relationship type -> target path (relative to
#'   `tmp`), or an empty named vector if there is no such file
#' @noRd
.docx_rels_by_type <- function(rels_path, owner_dir) {
  if (is.null(rels_path) || !file.exists(rels_path)) return(character(0))
  r <- xml2::xml_find_all(.xml_read_plain(rels_path), ".//Relationship")
  type <- sub("^.*/relationships/", "", xml2::xml_attr(r, "Type"))
  target <- xml2::xml_attr(r, "Target")
  resolved <- ifelse(startsWith(target, "/"), sub("^/", "", target),
                     if (identical(owner_dir, ".")) target else file.path(owner_dir, target))
  stats::setNames(resolved, type)
}

#' Read the parts of a .docx file needed for conversion
#'
#' The main document part is not always `word/document.xml` (a writer may
#' name it anything): its real path is resolved from the package's root
#' relationships (`_rels/.rels`, the "officeDocument" relationship), and
#' the parts it itself depends on (styles, footnotes, endnotes) from its
#' own `.rels` file the same way, each falling back to the conventional
#' path when no such relationship is declared.
#'
#' @param path path to a .docx file
#' @returns a list with `document`, `styles`, `footnotes`, `endnotes`,
#'   `core_props`, `custom_xml` (a named list, possibly empty) and
#'   `rels` (a named vector: relationship id -> target), each an xml2
#'   document (or NULL/empty if the part is absent)
#' @noRd
.docx_read_parts <- function(path) {
  tmp <- tempfile()
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  utils::unzip(path, exdir = tmp)

  read_part <- function(rel_path) {
    full <- file.path(tmp, rel_path)
    if (!file.exists(full)) return(NULL)
    .xml_read_plain(full)
  }

  root_rels <- .docx_rels_by_type(file.path(tmp, "_rels/.rels"), ".")
  doc_path <- unname(root_rels["officeDocument"]) %NA% "word/document.xml"

  doc_rels <- .docx_rels_by_type(
    file.path(tmp, dirname(doc_path), "_rels", paste0(basename(doc_path), ".rels")),
    dirname(doc_path))
  part <- function(type, default) unname(doc_rels[type]) %NA% default

  custom_xml <- list()
  custom_dir <- file.path(tmp, "customXml")
  if (dir.exists(custom_dir)) {
    item_files <- list.files(custom_dir, pattern = "^item[0-9]+\\.xml$", full.names = TRUE)
    for (f in item_files) custom_xml[[basename(f)]] <- .xml_read_plain(f)
  }

  rels <- if (!length(doc_rels)) character(0) else {
    # re-read with ids (not just by type), for links .word_inline() resolves
    rels_xml <- read_part(file.path(dirname(doc_path), "_rels", paste0(basename(doc_path), ".rels")))
    r <- xml2::xml_find_all(rels_xml, ".//Relationship")
    stats::setNames(xml2::xml_attr(r, "Target"), xml2::xml_attr(r, "Id"))
  }

  list(
    document = read_part(doc_path),
    styles = read_part(part("styles", "word/styles.xml")),
    footnotes = read_part(part("footnotes", "word/footnotes.xml")),
    endnotes = read_part(part("endnotes", "word/endnotes.xml")),
    core_props = read_part("docProps/core.xml"),
    custom_xml = custom_xml,
    rels = rels
  )
}
