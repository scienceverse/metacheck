#' Find and return text from XML by xpath
#'
#' This function trims and replaces multiple spaces
#'
#' @param xml the xml document, node, or nodeset
#' @param xpath a string containing an xpath expression
#' @param join optional string to join vectors
#' @param ns the namespaces the xpath's prefixes refer to; the default is an
#'   empty list, which is fast and right for paths without a prefix. A path
#'   with a prefix ("//common:path") needs `xml2::xml_ns(xml)`
#'
#' @returns text
#' @keywords internal
.xml_find_text <- function(xml, xpath, join = NULL, ns = .xml_no_ns) {
  text <- xml2::xml_find_all(xml, xpath, ns = ns) |>
    xml2::xml_text(trim = TRUE) |>
    gsub(" +", " ", x = _)

  if (!is.null(join)) text <- paste(text, collapse = join)

  if (length(text) == 0) text <- ""

  return(text)
}

#' Find and return first text from XML by xpath
#'
#' @param xml the xml document, node, or nodeset
#' @param xpath a string containing an xpath expression
#'
#' @returns text
#' @keywords internal
.xml_find1_text <- function(xml, xpath) {
  .xml_find_text(xml, xpath, join = NULL)[[1]]
}


#' Read in a grobid XML file
#'
#' Read in, strip TEI namespace, and fix common problems.
#'
#' @param path Path to a grobid/TEI XML file
#' @param pdf_repairs whether to undo what reading a PDF does to statistics:
#'   signs that Grobid misreads (see `.repair_signs()`), and spaces inside a
#'   number split by a line break ("1. 5"), before a full stop that ends an
#'   element, and before a number in front of a comparison. FALSE for TEI
#'   translated from a publisher's XML (see R/import-jats.R), whose text has
#'   none of these, and where joining "10. 10.1234" or "in 2019. 25
#'   participants" would change correct text.
#'
#' @returns a list with class "xml_document" for xml2
#' @keywords internal
#'
.xml_read_grobid <- function(path, pdf_repairs = TRUE) {
  if (!file.exists(path)) stop("The XML file does not exist.")
  pdf_fix <- function(pattern, replacement, x) {
    if (pdf_repairs) gsub(pattern, replacement, x = x) else x
  }

  operators <- c(
    "=", "<", ">", "~",
    "\u2248", # ~~
    "\u2260", # !=
    "\u2264", # <=
    "\u2265", # >=
    "\u226A", # <<
    "\u226B" # >>
  ) |> paste(collapse = "")
  # without "<": on raw XML a text "<" is "&lt;", so "<" only ever matched
  # the start of a tag, and a number before a tag lost its space ("Table 1",
  # "Fig. 1</ref>" -> "Fig.1"; U16)
  num_pre_op <- sprintf("\\s+([\u00B20-9.]+\\s*[%s])", sub("<", "", operators, fixed = TRUE))

  # web addresses are set aside while the text is repaired: a repair meant
  # for a statistic also matched inside an address ("github.com/ajrp2/..."
  # got a superscript two, as did "http://R2.amc.nl"), in the text and in the
  # link's target alike. Each address is replaced by a mark the repairs
  # cannot match, and put back at the end.
  xml_text <- readLines(path, warn = FALSE) |>
    paste(collapse = "\n") |>
    gsub("(https?://)\\s+", "\\1", x = _) |> # whitespace in url
    enc2utf8()
  mark <- c(intToUtf8(0xE000), intToUtf8(0xE001))
  # useBytes = TRUE: with places counted in characters, R reads the text from
  # its start for every address, which took a fifth of the time of reading a
  # file. The places are the same, as every end of an address is ASCII
  at <- gregexpr("(?:https?|ftp)://[^ \t\r\n\f\v<>\"']+", xml_text, perl = TRUE, useBytes = TRUE)
  addresses <- regmatches(xml_text, at)[[1]]
  if (length(addresses)) {
    Encoding(addresses) <- "UTF-8"
    regmatches(xml_text, at) <- list(paste0(mark[1], seq_along(addresses), mark[2]))
    Encoding(xml_text) <- "UTF-8"
  }

  if (pdf_repairs) xml_text <- .repair_signs(xml_text)

  xml_text <- xml_text |>
    # gsub(' xmlns="http://www.tei-c.org/ns/1.0"', "",
    #      x = _, fixed = TRUE
    # ) |>
    # fix common mangled stats
    #gsub("\u00B2",  "2", x = _) |> # squared -> 2
    pdf_fix(num_pre_op, "\\1", x = _) |>    # "XX  2 = ?" -> "XX2 = ?"
    pdf_fix("\\s+(\\.\\s*<)", "\\1", x = _) |> # a stray space before a full stop that ends an element
    gsub("r\\s*p\\s*2",                  "rp\u00B2", x = _) |>
    # omega is \u03C9: "\u03C" was read as "<", so this rewrote "<p2" (U16)
    gsub("\u03C9\\s*p\\s*[2\u00B2]",     "\u03C9p\u00B2", x = _) |> # omega
    gsub("\u03B7\\s*p\\s*[2\u00B2]",     "\u03B7p\u00B2", x = _) |> # eta
    gsub("\u03B7\\s*G\\s*[2\u00B2]",     "\u03B7G\u00B2", x = _) |> # eta
    gsub("\u03B7\\s*[2\u00B2]",          "\u03B7\u00B2", x = _) |> # eta
    gsub("\u03C4\\s*[2\u00B2]",          "\u03C4\u00B2", x = _) |> # tau
    gsub("\\br\\s*[2\u00B2](\\s*[=><])", "r\u00B2\\1", x = _) |>
    gsub("\\bR\\s*[2\u00B2]\\s+M\\b",    "R\u00B2M", x = _) |>
    gsub("\\bR\\s*[2\u00B2]\\b",         "R\u00B2", x = _) |>
    gsub("\\bI\\s*[2\u00B2]\\b",         "I\u00B2", x = _) |>
    gsub("\u03A7\\s*[2\u00B2]",          "\u03A7\u00B2", x = _) |> # chi
    gsub("\\bf\\s*[2\u00B2](\\s*[=><])", "f\u00B2\\1", x = _) |>
    gsub("\u03A7[2\u00B2]\\s*\\((\\s*\\d+)\\s*\\)", "\u03A7\u00B2(\\1)", x = _) |> # chi
    gsub("\\br\\s*\\((\\s*\\d+)\\s*\\)", "r(\\1)", x = _) |>
    gsub("\\bd\\s+z\\b",                 "dz", x = _) |> # sz
    # "\\g" is a literal g, so this turned "dgz" into "gz" (U16)
    gsub("\\bg\\s+z\\b",                 "gz", x = _) |> # gz
    gsub("\\bBF\\s+([10]{2})\\b",        "BF\\1", x = _) |> # BF 10; BF 01

    pdf_fix("(\\d\\.)\\s+(\\d)", "\\1\\2", x = _) |> # #. #
    gsub("\\b[Ff]ig\\. (\\D?\\d)", "Fig \\1", x = _) |>
    gsub("\\b[Ff]igure\\. (\\d)", "Figure \\1", x = _) |>
    gsub("\\b[Tt]ab\\. (\\d)", "Tab \\1", x = _) |>
    gsub("\\b[Tt]able\\. (\\d)", "Table \\1", x = _) |>
    gsub("</ref><ref", "</ref> <ref", x = _, fixed = TRUE)

  if (length(addresses)) {
    # R's default search counts a character outside the basic plane (a
    # mathematical letter, an emoji) as two on Windows, so after such a
    # character the marks were found one place off, and an address was put
    # back over the "<" of the next tag. Bytes count the same everywhere
    xml_text <- enc2utf8(xml_text)
    at <- gregexpr(paste0(mark[1], "[0-9]+", mark[2]), xml_text, perl = TRUE, useBytes = TRUE)
    marks <- regmatches(xml_text, at)[[1]]
    n <- as.integer(gsub("[^0-9]", "", marks, useBytes = TRUE))
    regmatches(xml_text, at) <- list(addresses[n])
    Encoding(xml_text) <- "UTF-8"
  }

  xml2::read_xml(xml_text) |>
    xml2::xml_ns_strip() #strip tei namsapce to make find simpler
}


# The signs of the font "Mathematical Pi" by the numbers of their glyphs, for
# .repair_signs(). Each was looked up on printed pages, but for 14 of the
# capital Greek letters: these follow from their order, which is the alphabet's.
# Alpha and Beta are left out, as their numbers are those of angle brackets.
.math_pi_glyphs <- c(
  9003:9024, # Gamma to Omega
  9251:9254, 9280, # alpha to delta, epsilon
  11001:11006, 11009, 11011, 11015, 11032, 11033, 11341, 11349, 11350,
  11545, 11546, 11549, 11569, # bold
  18546, 20678, 20844, 20848, 20857, 20858,
  20849:20852, 20873:20876 # brackets
)
.math_pi_signs <- paste0(
  intToUtf8(setdiff(0x393:0x3A9, 0x3A2)),
  "\u03B1\u03B2\u03B3\u03B4\u03F5",
  "+\u2212\u00D7\u00F7=\u00B1\u221E~\u2248\u2032\u2033|\u2264\u2265",
  "+\u2212=*",
  "\u25A0\u2208\u221A\u222B\u221A\u2211",
  "()[]()[]"
)

#' Put back the signs that Grobid misreads, mostly in APA's journals
#'
#' Until March 2021 APA's journals, and some others, print operators, stars and
#' Greek letters in the font "Mathematical Pi", which names its glyphs by
#' number: "H11021" is "<". Grobid takes the last four digits of the name for
#' the code of a character, so "p < .001" is read with the character U+03FD
#' (which is 1021) in place of "<", and no check sees the p-value. The glyphs'
#' numbers give the signs back.
#'
#' The other lower-case letters of the font have numbers that are no character,
#' so Grobid leaves them out ("partial 2 = .11"). Chi and eta squared are put
#' back where they nearly always stand: before degrees of freedom, and after
#' "partial" or a p-value. In 893 articles compared with their PDFs, 12 of
#' about 3,900 are another letter in print (omega, rho or G squared, in three
#' articles).
#'
#' In some later articles Grobid reads the keys of the signs instead: "<" is on
#' the comma, ">" on the full stop, "\u2264" on "#" and "=" on "5". They are put
#' back next to p-values and, for "<", after F and t. In other fonts a minus is
#' read as "\u00C0", and the eta of a partial or generalized eta squared as "h".
#'
#' In other articles, mostly of Elsevier's journals, "=" is read as the fraction
#' one quarter ("p \u00BC .81"). It is put back in the whole file when it stands
#' between a statistic and a number somewhere in it; a real quarter was only
#' found in files without this. "6 \u00BC" stays, as that is how "\u2260" is read.
#'
#' The eta and chi of a squared statistic are read as other letters or left out
#' in many journals; `.repair_squared()` puts them back.
#'
#' @param text the raw text of a TEI file, as one string
#'
#' @returns the text with the signs
#' @noRd
.repair_signs <- function(text) {
  # (*UCP): \w, \d and \b go by the letters and digits of all scripts
  fix <- function(pattern, replacement, x) {
    gsub(paste0("(*UCP)", pattern), replacement, x = x, perl = TRUE)
  }
  has <- function(pattern) grepl(paste0("(*UCP)", pattern), text, perl = TRUE)
  compare <- "\\s*(?:=|&lt;|&gt;|\u2264|\u2265)\\s*"
  share <- paste0("(?=", compare, "0?\\.\\d)") # a share of variance is below 1

  # a file has the font when "=", "<" or ">" from it stands before a number
  gap <- "[\\s\u202A-\u202C]*"
  has_font <- has(paste0("[\u03ED\u03FD\u03FE]", gap, "(?:[\u03EA-]", gap, ")?\\.?\\d"))
  if (has_font) {
    text <- text |>
      stringi::stri_trans_char(intToUtf8(.math_pi_glyphs %% 10000), .math_pi_signs) |>
      gsub("\u03FD", "&lt;", x = _, fixed = TRUE) |> # 11021; raw XML has "&lt;" for "<"
      gsub("\u03FE", "&gt;", x = _, fixed = TRUE) |> # 11022
      # A star's number is that of an Arabic letter, so Grobid writes marks of
      # right-to-left text around it. They hid the star of a note ("* p < .05").
      fix("[\u202A-\u202C]", "", x = _)
  }

  # "=" read as one quarter. This comes first: the rules below look for a "=".
  if (has("(?:\\b(?:[pPtTFrRnNdMbBzZ]|S[DE]|df)|[\u03B1-\u03C9]|\\))\\s*\u00BC\\s*[\u00C0\u2212-]?\\s*[.:]?\\d")) {
    text <- fix("(?<!6)(?<!6\\s)\u00BC", "=", x = text)
  }

  # The later articles. If a file has "p , .05", a comma after a space or at the
  # start of a cell is a "<" before every number that starts with its point
  # (".001"), and after p, F and t. Before other numbers it can be a comma, as in
  # "CaCl 2 , 0.5 mol" or "2015 , 2016". In such a file "P 5 0.04" is "P = 0.04";
  # in others it can be a row or a participant with this number.
  p <- "(\\b[Pp]s?(?:[\\s-]values?)?\\s+)"
  if (has(paste0(p, ",\\s*0?\\.\\d"))) {
    text <- text |>
      fix(paste0(p, ",(?=\\s*0?\\.\\d)"), "\\1&lt;", x = _) |>
      fix("(\\s|<cell[^>]*>),(?=\\s*\\.\\d)", "\\1&lt;", x = _) |>
      fix("(\\b[Ft]s?(?:\\s*[(\\[][\\d\\s.,]+[)\\]])?\\s+),(?=\\s*\\d{1,3}(?![\\w%]|\\.\\d+%))", "\\1&lt;", x = _) |>
      fix(paste0(p, "5(?=\\s+0?\\.\\d)"), "\\1=", x = _)
  }
  text <- text |>
    fix(paste0(p, "\\.(?=\\s*0?\\.\\d)"), "\\1&gt;", x = _) |>
    fix(paste0(p, "#(?=\\s*0?\\.\\d)"), "\\1\u2264", x = _) |>
    fix("\u00C0(?=\\.?\\d)", "\u2212", x = _) |> # the French word has a space after it
    fix(paste0("\\bh\\s*([pG])\\s*2", share), "\u03B7\\12", x = _) |>
    # not with "<" or after a hyphen: "h 2 p < 0.01" and "cis-h 2 p = 0.03" can be
    # a heritability with its p-value
    fix("(?<![-\u2010])\\bh\\s*2\\s*([pG])(?=\\s*=\\s*0?\\.\\d)", "\u03B7\\12", x = _)
  text <- .repair_squared(text)
  if (!has_font) return(text)

  # no letter before it, as in "G 2 (1) = 5.1"
  alone <- "(?<!G\\s)(?<!\\b[^\\W\\d_]\\s)(?<![\\w.)\\]])"
  df <- paste0(
    "(?=\\s*\\(\\s*\\d+(?:\\s*,\\s*[Nn]\\s*=\\s*[\\d,]+)?\\s*\\)", compare, "\\.?\\d)"
  )
  # "p1 = .002, p2 = .004" are two p-values
  effect <- if (has(paste0("\\bp\\s?1", compare, "(?:0?\\.\\d|1\\.0+(?!\\d))"))) "G" else "[pG]"
  text |>
    fix(paste0(alone, "2", df), "\u03C72", x = _) |>
    fix(paste0("\u0394\\s*2", df), "\u0394\u03C72", x = _) |>
    fix(paste0(alone, "2(?=\\s*/\\s*df\\b)"), "\u03C72", x = _) |>
    fix(paste0("(\\b[Pp]artial\\s+)2", share), "\\1\u03B72", x = _) |>
    fix(paste0(alone, "(", effect, ")\\s?2", share), "\u03B7\\12", x = _) |>
    # also without a comma, or the 2 would become a digit of the p-value
    fix(paste0("(\\bp", compare, "0?\\.\\d+(?:\\s*[,;]\\s*|\\s+))2", share), "\\1\u03B72", x = _)
}

#' Put back the eta and chi of squared statistics that Grobid misreads
#'
#' Fonts of several publishers give eta as "g", "Z" or "h", omega as "v" and chi
#' as "c", "v" or "x", or no letter at all, so a partial eta squared arrives as
#' "g 2 p = .21", which was read as a p-value of .21. The letters are ordinary
#' ones, so they are put back only where the statistic can be nothing else: eta
#' after an F-test, before or after its p-value, with a value below 1; chi
#' before degrees of freedom and a value, or before a value and a p-value. The
#' symbol for a tab (U+2429), which stands for eta in APA's journals, is put back
#' everywhere. A letter that stands for eta after an F-test does so in the rest
#' of the file.
#'
#' Without a letter, omega squared looks the same as eta squared, so nothing is
#' put back for a missing letter in a file that mentions omega squared, and
#' for a "2" alone (without "p" or "G") only in a file that has an eta.
#'
#' @param text the raw text of a TEI file, as one string
#'
#' @returns the text with the letters
#' @noRd
.repair_squared <- function(text) {
  fix <- function(pattern, replacement, x) {
    gsub(paste0("(*UCP)", pattern), replacement, x = x, perl = TRUE)
  }
  has <- function(pattern) grepl(paste0("(*UCP)", pattern), text, perl = TRUE)
  compare <- "\\s*(?:=|&lt;|&gt;|\u2264|\u2265)\\s*"
  share <- paste0("(?=", compare, "0?\\.\\d)") # a share of variance is below 1
  sep <- "\\s*[,;]?\\s*"
  p_value <- paste0("\\b[pP]", compare, "[01]?\\.\\d+")

  # Letters that are an eta or a chi in themselves: those of mathematical
  # alphabets, and three that look like eta (as in .stat_eta_lookalike())
  eta <- "[\U0001D6C8\U0001D702\U0001D73C\U0001D776\U0001D7B0\u019E\u0220\u0273\u014B]"
  chi <- "[\U0001D6D8\U0001D712\U0001D74C\U0001D786\U0001D7C0]"
  sub_p <- "([pPG]|\U0001D45D)"
  text <- text |>
    # the eta of a font of APA's journals, read as the symbol for a tab. This
    # comes first: the rules for a missing letter would add a second eta.
    fix(paste0("\u2429\\s*2\\s*([pPG])", share), "\u03B7\\12", x = _) |>
    gsub("\u2429", "\u03B7", x = _, fixed = TRUE) |>
    fix("\u03B7\\s*[\u02C6\u00B4]\\s*(?=[pPG]\\s*2)", "\u03B7", x = _) |> # with a hat
    fix(paste0("\u03B7\\s*partial\\s*2", share), "\u03B7p2", x = _) |>
    fix(paste0("\u03B7\\s*P\\s*2", share), "\u03B7P2", x = _) |>
    fix(paste0(eta, "+\\s*2\\s*", sub_p, share), "\u03B7\\12", x = _) |>
    fix(paste0(eta, "+(?=\\s*(?:", sub_p, "\\s*)?[2\u00B2]", share, ")"), "\u03B7", x = _) |>
    fix(paste0(chi, "+\\s*[2\u00B2](?=\\s*(?:\\(|", compare, "\\.?\\d))"), "\u03C72", x = _) |>
    # the letter after its marks: "2 p \u03B7 = .47"
    fix(paste0("(?<![\\w.)])2\\s*([pPG])\\s*\u03B7", share), "\u03B7\\12", x = _)

  # Eta or omega after an F-test. \\K leaves what stands before it as it is.
  f_test <- paste0("\\bF\\s*[(\\[]\\s*\\d[\\d.]*\\s*,\\s*\\d[\\d.,\\s]*[)\\]]", compare, "\\d[\\d,]*\\.?\\d*", sep,
                   "(?:MS[Ee]", compare, "[\\d.,]*\\d", sep, ")?")
  after_f <- paste0(f_test, "(?:", p_value, sep, ")?\\K")
  for (letter in c("g", "Z", "\u1E90", "h", "v", "n")) {
    # the fonts that print chi as "v" print omega as "v" too
    greek <- if (letter == "v") "\u03C9" else "\u03B7"
    marks <- paste0(letter, "\\s*(?:2\\s*([pPG])|([pPG])\\s*2|2)")
    if (!has(paste0(after_f, marks, share))) next
    text <- fix(paste0(after_f, marks, share), paste0(greek, "\\1\\22"), x = text)
    # an n with a 2 can be the size of a second group, h2 a heritability
    if (letter %in% c("n", "h")) next
    text <- fix(paste0("(?<![\\w-])", marks, share), paste0(greek, "\\1\\22"), x = text)
  }
  if (!has("\u03C9\\s*[pPG]?\\s*[2\u00B2]|(?i)omega[\\s-]squared")) {
    # only after the p-value: right after F the 2 can belong to F's value
    after_p <- paste0(f_test, p_value, "\\s*[,;]\\s*\\K")
    text <- fix(paste0(after_p, "(?:2\\s*([pPG])|([pPG])\\s*2)", share), "\u03B7\\1\\22", x = text)
    # a 2 alone was omega squared in one of the papers this was checked on
    if (has("\u03B7|(?i)\\beta[\\s-]squared")) {
      text <- fix(paste0(after_p, "2", share), "\u03B72", x = text)
    }
  }

  # Chi. "R 2 (1) =" and "G 2 (1) =" keep their letter.
  df <- "\\s*\\(\\s*\\d+(?:\\s*[,;]\\s*[Nn]\\s*=\\s*[\\d,\\s]+)?\\s*\\)"
  value <- paste0(compare, "\\d[\\d,]*\\.?\\d*")
  then_p <- paste0("(?=", value, sep, "[pP]", compare, "[01]?\\.\\d)")
  text |>
    fix(paste0("(?<![\\w-])[cvx]\\s*2(?=", df, compare, "\\d)"), "\u03C72", x = _) |>
    fix(paste0("(?<![\\w-])[cvx]\\s*2", then_p), "\u03C72", x = _) |>
    fix(paste0("(?<=[,;:(\\[])(\\s*)2(?=", df, value, sep, "[pP]", compare, "[01]?\\.\\d)"), "\\1\u03C72", x = _) |>
    # without degrees of freedom in brackets: before "df =", or before a p-value
    # with a value of 1 or more, as a value below 1 can be eta or R squared
    fix(paste0("(?<=[,;:(\\[])(\\s*)2(?=\\s*=\\s*(?:\\d[\\d,]*\\.?\\d*", sep, "df\\s*=\\s*\\d|",
               "[1-9][\\d,]*\\.?\\d*", sep, "[pP]", compare, "[01]?\\.\\d))"), "\\1\u03C72", x = _)
}
