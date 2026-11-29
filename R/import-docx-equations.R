# Word (.docx): equations (OMML) as MathML ----
#
# Word stores an equation as OOXML Math (OMML, the
# http://schemas.openxmlformats.org/officeDocument/2006/math namespace).
# This is an independent implementation of the public, documented
# structural correspondence between OMML and MathML: text runs,
# fractions, sub/superscripts, radicals and n-ary operators (sum/
# integral/product) -- not the full OMML surface (matrices, bars, boxed/
# phantom formatting and the math alphanumeric Unicode plane are not
# handled; an unrecognised construct passes through as its own plain
# text rather than being dropped). The result is spliced into a
# paragraph's inline markup as a real <math> element, which
# .mathml_relation() (R/import-jats.R) already reads for its statistics,
# the same as a JATS file's own MathML.

#' Convert an OOXML Math node to MathML
#' @param omath_node an xml2 node for oMath (prefixes removed)
#' @param display "inline" or "block"
#' @returns a MathML xml2 document, <math> at its root
#' @noRd
.omml_to_mathml <- function(omath_node, display = c("inline", "block")) {
  display <- match.arg(display)
  math_doc <- xml2::xml_new_root("math", xmlns = "http://www.w3.org/1998/Math/MathML", display = display)
  for (child in xml2::xml_children(omath_node)) .omml_convert_node(child, math_doc)
  math_doc
}

#' @noRd
.omml_convert_node <- function(node, parent) {
  switch(
    xml2::xml_name(node),
    r = .omml_add_run(node, parent),
    f = .omml_add_fraction(node, parent),
    sSub = .omml_add_script(node, parent, "msub", c("e", "sub")),
    sSup = .omml_add_script(node, parent, "msup", c("e", "sup")),
    sSubSup = .omml_add_script(node, parent, "msubsup", c("e", "sub", "sup")),
    rad = .omml_add_radical(node, parent),
    nary = .omml_add_nary(node, parent),
    d = .omml_add_delimiter(node, parent),
    e = , num = , den = .omml_convert_children(node, parent),
    .omml_convert_children(node, parent)
  )
}

#' @noRd
.omml_convert_children <- function(node, parent) {
  for (child in xml2::xml_children(node)) .omml_convert_node(child, parent)
}

#' A text run (m:r/m:t) as mi/mn/mo tokens, one per run of the same kind
#' @noRd
.omml_add_run <- function(r_node, parent) {
  text <- paste0(xml2::xml_text(xml2::xml_find_all(r_node, ".//t")), collapse = "")
  if (!nzchar(text)) return(invisible(NULL))
  chars <- strsplit(text, "")[[1]]
  kind_of <- function(ch) if (grepl("^[0-9]$", ch)) "mn" else if (grepl("^[A-Za-z]$", ch)) "mi" else "mo"
  kinds <- vapply(chars, kind_of, character(1))
  starts <- c(1L, which(kinds[-1] != kinds[-length(kinds)]) + 1L)
  for (i in seq_along(starts)) {
    s <- starts[i]
    e <- if (i < length(starts)) starts[i + 1L] - 1L else length(chars)
    xml2::xml_add_child(parent, kinds[s], paste0(chars[s:e], collapse = ""))
  }
}

#' @noRd
.omml_add_fraction <- function(f_node, parent) {
  mfrac <- xml2::xml_add_child(parent, "mfrac")
  .omml_add_mrow_for(xml2::xml_find_first(f_node, "./num"), mfrac)
  .omml_add_mrow_for(xml2::xml_find_first(f_node, "./den"), mfrac)
}

#' msub/msup/msubsup, each child wrapped in its own mrow
#' @noRd
.omml_add_script <- function(node, parent, mathml_tag, tags) {
  wrapper <- xml2::xml_add_child(parent, mathml_tag)
  for (tag in tags) .omml_add_mrow_for(xml2::xml_find_first(node, paste0("./", tag)), wrapper)
}

#' @noRd
.omml_add_mrow_for <- function(node, parent) {
  mrow <- xml2::xml_add_child(parent, "mrow")
  if (!inherits(node, "xml_missing") && !is.null(node)) .omml_convert_children(node, mrow)
}

#' A radical: msqrt when its degree is hidden or empty, mroot otherwise
#' @noRd
.omml_add_radical <- function(rad_node, parent) {
  deg_hide <- xml2::xml_find_first(rad_node, "./radPr/degHide")
  deg_hidden <- !inherits(deg_hide, "xml_missing") &&
    !xml2::xml_attr(deg_hide, "m-val") %in% c("0", "false")
  deg_node <- xml2::xml_find_first(rad_node, "./deg")
  # a plain square root's degree box is blank even when degHide is absent
  # or false (not every writer sets it)
  if (!deg_hidden) {
    deg_hidden <- inherits(deg_node, "xml_missing") ||
      !nzchar(trimws(xml2::xml_text(deg_node)))
  }
  base_node <- xml2::xml_find_first(rad_node, "./e")
  if (deg_hidden) {
    sqrt_node <- xml2::xml_add_child(parent, "msqrt")
    .omml_convert_children(base_node, sqrt_node)
  } else {
    root_node <- xml2::xml_add_child(parent, "mroot")
    .omml_add_mrow_for(base_node, root_node)
    .omml_add_mrow_for(xml2::xml_find_first(rad_node, "./deg"), root_node)
  }
}

#' An n-ary operator (sum/integral/product); defaults to the integral
#' sign, places sub/sup as msubsup/msub/msup when shown
#' @noRd
.omml_add_nary <- function(nary_node, parent) {
  chr_node <- xml2::xml_find_first(nary_node, "./naryPr/chr")
  op_char <- if (inherits(chr_node, "xml_missing")) intToUtf8(0x222b) else xml2::xml_attr(chr_node, "m-val")
  sub_node <- xml2::xml_find_first(nary_node, "./sub")
  sup_node <- xml2::xml_find_first(nary_node, "./sup")
  has_sub <- !inherits(sub_node, "xml_missing")
  has_sup <- !inherits(sup_node, "xml_missing")
  mrow <- xml2::xml_add_child(parent, "mrow")
  if (has_sub && has_sup) {
    w <- xml2::xml_add_child(mrow, "msubsup")
    xml2::xml_add_child(w, "mo", op_char)
    .omml_add_mrow_for(sub_node, w)
    .omml_add_mrow_for(sup_node, w)
  } else if (has_sub) {
    w <- xml2::xml_add_child(mrow, "msub")
    xml2::xml_add_child(w, "mo", op_char)
    .omml_add_mrow_for(sub_node, w)
  } else if (has_sup) {
    w <- xml2::xml_add_child(mrow, "msup")
    xml2::xml_add_child(w, "mo", op_char)
    .omml_add_mrow_for(sup_node, w)
  } else {
    xml2::xml_add_child(mrow, "mo", op_char)
  }
  .omml_convert_children(xml2::xml_find_first(nary_node, "./e"), mrow)
}

#' A delimiter (m:d: parentheses/brackets around an expression)
#' @noRd
.omml_add_delimiter <- function(d_node, parent) {
  beg_node <- xml2::xml_find_first(d_node, "./dPr/begChr")
  end_node <- xml2::xml_find_first(d_node, "./dPr/endChr")
  beg_char <- (if (inherits(beg_node, "xml_missing")) NA_character_ else xml2::xml_attr(beg_node, "m-val")) %NA% "("
  end_char <- (if (inherits(end_node, "xml_missing")) NA_character_ else xml2::xml_attr(end_node, "m-val")) %NA% ")"
  mrow <- xml2::xml_add_child(parent, "mrow")
  xml2::xml_add_child(mrow, "mo", beg_char)
  for (e_node in xml2::xml_find_all(d_node, "./e")) .omml_add_mrow_for(e_node, mrow)
  xml2::xml_add_child(mrow, "mo", end_char)
}

