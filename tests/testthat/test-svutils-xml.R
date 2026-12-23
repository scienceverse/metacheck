test_that(".xml_find_text", {
  expect_true(is.function(metacheck:::.xml_find_text))
  expect_no_error(helplist <- help(.xml_find_text, metacheck))

  expect_error(.xml_find_text("string"))

  xml <- xml2::read_xml("<p>A <b>B1</b> and <b>B2</b></p>")

  no <- .xml_find_text(xml, "//a")
  expect_equal(no, "")

  b <- .xml_find_text(xml, "//p //b")
  expect_equal(b, c("B1", "B2"))

  bjoin <- .xml_find_text(xml, "//p //b", join = "-")
  expect_equal(bjoin, "B1-B2")
})

test_that(".xml_find_text finds a path with a prefix when given the namespaces (C-1)", {
  # ORCID's answers are searched with prefixed paths; with the empty list of
  # namespaces every such search gave "" and get_orcid() found nothing
  xml <- xml2::read_xml(paste0(
    '<search:search xmlns:search="http://www.orcid.org/ns/search" ',
    'xmlns:common="http://www.orcid.org/ns/common"><search:result>',
    '<common:orcid-identifier><common:path>0000-0002-7523-5539</common:path>',
    '</common:orcid-identifier></search:result></search:search>'
  ))

  orcid <- .xml_find_text(xml, "//common:path", ns = xml2::xml_ns(xml))
  expect_equal(orcid, "0000-0002-7523-5539")

  none <- .xml_find_text(xml, "//common:nothing", ns = xml2::xml_ns(xml))
  expect_equal(none, "")
})

test_that(".xml_find1_text", {
  expect_true(is.function(metacheck:::.xml_find1_text))
  expect_no_error(helplist <- help(.xml_find1_text, metacheck))

  expect_error(.xml_find1_text("string"))

  xml <- xml2::read_xml("<p>A <b>B1</b> and <b>B2</b></p>")

  b <- .xml_find1_text(xml, "//p //b")
  expect_equal(b, "B1")

  expect_error(.xml_find1_text(xml, "//p //b", join = "-"))

  no <- .xml_find1_text(xml, "//a")
  expect_equal(no, "")
})

test_that(".xml_read_grobid", {
  expect_true(is.function(metacheck:::.xml_read_grobid))
  expect_no_error(helplist <- help(.xml_read_grobid, metacheck))

  expect_error(.xml_read_grobid("bad_arg"))

  path <- demofile("xml")
  xml <- .xml_read_grobid(path)

  title <- xml2::xml_find_first(xml, "//title")
  level <- xml2::xml_attr(title, "level")
  expect_equal("a", level)
})

test_that(".xml_read_grobid keeps a number before a tag, and fixes omega and g z (U16)", {
  # "<" counted as an operator, so a number before a tag lost its space; the
  # omega rule read "\u03C" as "<", and "\\g" was a literal g ("dgz" -> "gz")
  tei <- withr::local_tempfile(fileext = ".xml")
  writeLines(c('<TEI xmlns="http://www.tei-c.org/ns/1.0"><text><body><div>',
               '<p>See <ref type="table">Table 1</ref> and Hamilton 1964</p>',
               '<p>It was \u03c9 p 2 = .12 and g z = 0.5 and dgz stays</p>',
               '</div></body></text></TEI>'), tei, useBytes = TRUE)
  p <- xml2::xml_text(xml2::xml_find_all(.xml_read_grobid(tei), "//p"))
  expect_equal(p, c("See Table 1 and Hamilton 1964",
                    "It was \u03c9p\u00b2 = .12 and gz = 0.5 and dgz stays"))
})

# the first paragraph of a TEI file with this text, as .xml_read_grobid() reads it
read_p <- function(text, ...) {
  tei <- withr::local_tempfile(fileext = ".xml")
  writeLines(paste0("<TEI><text><body><p>", text, "</p></body></text></TEI>"), tei, useBytes = TRUE)
  xml2::xml_text(xml2::xml_find_first(.xml_read_grobid(tei, ...), "//p"))
}

test_that(".xml_read_grobid puts every web address back where it stood", {
  # the addresses are found by their places in bytes: letters outside ASCII
  # before, in and after an address must not move them
  address <- "https://example.org/caf\u00e9/R2?q=\u03b7p2"
  text <- paste0("\U0001F600 \u201cR 2 = .5\u201d: ", address, " and \U0001D702 ", address, "; \u03b7 p 2 = .1")
  expect_equal(
    read_p(text),
    paste0("\U0001F600 \u201cR\u00b2 = .5\u201d: ", address, " and \U0001D702 ", address, "; \u03b7p\u00b2 = .1")
  )
})

test_that(".xml_read_grobid puts back the signs of a symbol font (U281)", {
  expect_equal(
    read_p("F(1, 40) \u03ed 10.5, p \u03fd .01; t(40) \u03ed \u03ea0.5, p \u03fe .05; \u2423 \u03ed .80, 2 \u03eb 2"),
    "F(1, 40) = 10.5, p < .01; t(40) = \u22120.5, p > .05; \u03b1 = .80, 2 \u00d7 2"
  )
  expect_equal(
    read_p("r \u03ed .25\u0621\u0621, p \u0545 .01, n \u0546 30, M \u03ee SD"),
    "r = .25**, p \u2264 .01, n \u2265 30, M \u00b1 SD"
  )
  # a star is an Arabic letter for Grobid, with marks of right-to-left text around it
  expect_equal(
    read_p("\u202b\u0621\u202c p \u03fd .05. \u202b\u0621\u0621\u202c p \u202b\u03ed\u202c .01"),
    "* p < .05. ** p = .01"
  )
  expect_equal(read_p("\u202b\u0621\u202c p \u202b\u03fd\u202c .05"), "* p < .05")
  # every glyph has its sign
  expect_equal(nchar(.math_pi_signs), length(.math_pi_glyphs))
  # angle brackets have the numbers of Alpha and Beta
  expect_equal(read_p("p \u03fd .01, \u2329a\u232a"), "p < .01, \u2329a\u232a")

  # the same characters in a text without the font
  other <- "\u0545 and \u0546 are Armenian, \u03ed is Coptic"
  expect_equal(read_p(other), other)

  # not in a publisher's XML
  expect_equal(read_p("p \u03fd .001", pdf_repairs = FALSE), "p \u03fd .001")
})

test_that(".xml_read_grobid puts back chi and eta squared (U281)", {
  expect_equal(
    read_p("fit, 2 (1, N \u03ed 120) \u03ed 4.0, \u232c 2 (2) \u03ed 5.1"),
    "fit, \u03c72 (1, N = 120) = 4.0, \u0394\u03c72 (2) = 5.1"
  )
  expect_equal(read_p("p \u03fd .001, partial 2 \u03ed .11"), "p < .001, partial \u03b7\u00b2 = .11")
  expect_equal(
    read_p("p \u03fd .001, p 2 \u03ed .11, and p \u03ed .02, 2 \u03ed .04"),
    "p < .001, \u03b7p\u00b2 = .11, and p = .02, \u03b7\u00b2 = .04"
  )
  # printed without a comma: the 2 is no digit of the p-value
  expect_equal(read_p("p \u03ed .001 2 \u03ed .11"), "p = .001 \u03b7\u00b2 = .11")
  # two p-values
  expect_equal(
    read_p("p 1 \u03ed .002, p 2 \u03ed .004, G 2 \u03ed .04"),
    "p1 = .002, p2 = .004, \u03b7G\u00b2 = .04"
  )
  expect_equal(read_p("p 1 \u03ed 1.00, p 2 \u03ed .004"), "p1 = 1.00, p2 = .004")
  expect_equal(read_p("p 1 \u03ed 1.50, p 2 \u03ed .16"), "p1 = 1.50, \u03b7p\u00b2 = .16")
  # another letter is printed, or chi could be meant
  expect_equal(read_p("G 2 (1) \u03ed 12.34, t 2 (15) \u03ed 2.9"), "G 2 (1) = 12.34, t 2 (15) = 2.9")
  expect_no_match(read_p("the fit, 2 \u03ed .50, p \u03ed .48"), "[\u03b7\u03c7]")
})

test_that(".xml_read_grobid puts back the signs of some later APA articles (U281)", {
  expect_equal(read_p("t(60) = 5.5, p , .001, and ps . .05"), "t(60) = 5.5, p < .001, and ps > .05")
  expect_equal(read_p("p # .002, P , 0.05 and P 5 0.035"), "p \u2264 .002, P < 0.05 and P = 0.035")
  expect_equal(
    read_p("p = .02, h p 2 = .16, h 2 p = .25; cis-h 2 p&lt;0.01, cis\u2010h 2 p = 0.03"),
    "p = .02, \u03b7p\u00b2 = .16, \u03b7p\u00b2 = .25; cis-h 2 p<0.01, cis\u2010h 2 p = 0.03"
  )
  expect_equal(
    read_p("t(60) = \u00c05.5, p , .001, h G 2 = .06, h p 2 , .001"),
    "t(60) = \u22125.5, p < .001, \u03b7G\u00b2 = .06, \u03b7p\u00b2 < .001"
  )
  expect_equal(
    read_p("p , .05, F , 1, F(1, 66) , 1.2, ts[20] , 2, 4.2 ,.001"),
    "p < .05, F < 1, F(1, 66) < 1.2, ts[20] < 2, 4.2 <.001"
  )
  # the fifth of several participants
  expect_equal(read_p("P 4 0.12, P 5 0.48"), "P 4 0.12, P 5 0.48")
  # commas that are commas, a heritability and a French word
  expect_equal(read_p("the value of p, .05 or lower"), "the value of p, .05 or lower")
  expect_equal(
    read_p("p , .05. By <ref>Cohen (1988)</ref>, .20 is small. Miller F , 2010; F , 2nd; F , 50.5%, F , 50%"),
    "p < .05. By Cohen (1988), .20 is small. Miller F , 2010; F , 2nd; F , 50.5%, F , 50%"
  )
  expect_equal(
    read_p("CaCl 2 , 0.5 mol, in 85% N 2 ,10% H 2 (P value , 0.05; 2015 , 2016), h 2 = .45"),
    "CaCl 2 , 0.5 mol, in 85% N 2 ,10% H 2 (P value < 0.05; 2015 , 2016), h2 = .45"
  )
  expect_equal(read_p("\u00c0 18 mois"), "\u00c0 18 mois")
})

test_that(".xml_read_grobid puts back a \"=\" that is read as one quarter", {
  expect_equal(
    read_p("F(1,13) \u00bc 0.06, p \u00bc .811; t(8) \u00bc \u00c04.15, b\u00bc0.2 (1 \u00bc never, SMG \u00bc gyrus)"),
    "F(1,13) = 0.06, p = .811; t(8) = \u22124.15, b=0.2 (1 = never, SMG = gyrus)"
  )
  # the rules for eta squared see the "="
  expect_equal(read_p("p \u00bc .02, h p 2 \u00bc .16"), "p = .02, \u03b7p\u00b2 = .16")
  # "6 \u00bc" is an unequal sign
  expect_equal(read_p("p \u00bc .02, where a 6 \u00bc b"), "p = .02, where a 6 \u00bc b")
  # a real quarter
  quarter <- "within \u00bc of the diameter, \u00bc TR, p = .03"
  expect_equal(read_p(quarter), quarter)
  # not in a publisher's XML
  expect_equal(read_p("p \u00bc .05", pdf_repairs = FALSE), "p \u00bc .05")

  p <- extract_p_values(read_p("t(20) \u00bc 2.5, p \u00bc .02"))
  expect_equal(p$p_value, .02)
})

test_that(".xml_read_grobid puts back the eta of a squared effect size after an F-test", {
  after_f <- function(name) read_p(paste0("F(1, 40) = 10.5, p = .002, ", name, " = .21, as expected"))
  partial <- "F(1, 40) = 10.5, p = .002, \u03b7p\u00b2 = .21, as expected"
  for (name in c("g 2 p", "g p 2", "Z 2 p", "Z p 2", "h 2 p", "n 2 p", "2 p", "p 2",
                 "\U0001D702 2 p", "\U0001D702p2", "\u019e p 2", "2 p \u03b7")) {
    expect_equal(after_f(name), partial, info = name)
  }
  expect_equal(after_f("g 2"), "F(1, 40) = 10.5, p = .002, \u03b7\u00b2 = .21, as expected")
  expect_equal(after_f("Z 2 G"), "F(1, 40) = 10.5, p = .002, \u03b7G\u00b2 = .21, as expected")
  expect_equal(after_f("v 2"), "F(1, 40) = 10.5, p = .002, \u03c92 = .21, as expected")
  # before the p-value, and with the mean squared error
  expect_equal(
    read_p("F(1, 40) = 10.5, MSE = 1.2, g 2 p = .21, p &lt; .001"),
    "F(1, 40) = 10.5, MSE = 1.2, \u03b7p\u00b2 = .21, p < .001"
  )
  # the letter in the rest of the file
  expect_equal(
    read_p("F(1, 40) = 10.5, p = .002, g 2 p = .21; the effect was small (g 2 p = .01)"),
    "F(1, 40) = 10.5, p = .002, \u03b7p\u00b2 = .21; the effect was small (\u03b7p\u00b2 = .01)"
  )
  # one p-value, not two
  p <- extract_p_values(after_f("g 2 p"))
  expect_equal(p$p_value, .002)

  # a 2 alone, without and with an eta in the file
  expect_no_match(after_f("2"), "\u03b7")
  expect_match(read_p("Eta squared: F(1, 40) = 10.5, p = .002, 2 = .21"), "\u03b7\u00b2 = .21", fixed = TRUE)
  # other statistics, a second p-value, and a file with omega squared
  for (same in c("F(1, 40) = 10.5, p = .002, R\u00b2 = .21", "F(1, 40) = 10.5, p = .002, f\u00b2 = .21",
                 "F(1, 40) = 10.5, p = .002, d = .21", "Study 2 p = .03", "t(40) = 2.5, p = .02, g = .21")) {
    expect_equal(read_p(same), same)
  }
  expect_no_match(read_p("\u03c9\u00b2 is used. F(1, 40) = 10.5, p = .002, 2 p = .21"), "\u03b7")
})

test_that(".xml_read_grobid puts back the chi of a chi-squared test", {
  for (name in c("c 2", "v 2", "x 2", "\U0001D712 2")) {
    expect_equal(read_p(paste0("differed, ", name, " (1, N = 90) = 4.1, p = .043")),
                 "differed, \u03c72 (1, N = 90) = 4.1, p = .043", info = name)
    expect_equal(read_p(paste0("differed, ", name, " = 9.33, p = .002")),
                 "differed, \u03c72 = 9.33, p = .002", info = name)
  }
  expect_equal(read_p("differed, 2 (1) = 4.1, p = .043"), "differed, \u03c72 (1) = 4.1, p = .043")
  for (same in c("Study 2 (1) = 4.1, p = .043", "G 2 (1) = 4.1, p = .043", "c2 = 9.33 mm")) {
    expect_equal(read_p(same), same)
  }
  expect_equal(nrow(extract_eq(read_p("differed, v 2 (1) = 4.1, p = .043"))), 2)
})

test_that(".xml_read_grobid puts back the eta that is read as the symbol for a tab", {
  after_f <- function(name) read_p(paste0("F(1, 40) \u03ed 10.5, p \u03ed .002, ", name, " \u03ed .21"))
  start <- "F(1, 40) = 10.5, p = .002, "
  # one eta, not two
  for (name in c("\u2429 p 2", "\u2429 2 p", "\u2429p2", "\u2429 \u02c6 p 2", "\u2429 \u00b4p 2", "\u2429 partial 2")) {
    expect_equal(after_f(name), paste0(start, "\u03b7p\u00b2 = .21"), info = name)
  }
  expect_equal(after_f("\u2429 2"), paste0(start, "\u03b7\u00b2 = .21"))
  expect_equal(after_f("\u2429 G 2"), paste0(start, "\u03b7G\u00b2 = .21"))
  expect_equal(after_f("\u2429 P 2"), paste0(start, "\u03b7P2 = .21"))
  # without the signs of the font, and not in a statistic
  expect_equal(read_p("a small effect (\u2429 2 = .01)"), "a small effect (\u03b7\u00b2 = .01)")
  expect_equal(read_p("the learning rate \u2429 was fixed"), "the learning rate \u03b7 was fixed")
})

test_that(".xml_read_grobid puts back a missing chi without degrees of freedom in brackets", {
  expect_equal(read_p("differed ( 2 \u03ed 0.11, df \u03ed 1, p \u03ed .74)"), "differed ( \u03c72 = 0.11, df = 1, p = .74)")
  expect_equal(read_p("GLMM: 2 = 44, p &lt; .001"), "GLMM: \u03c72 = 44, p < .001")
  # below 1 it can be eta or R squared; a number of something keeps its number
  for (same in c("the fit, 2 = .50, p = .48", "in Study 2 = 4.1, p = .04", "G 2 = 3.82, df = 1, p = .05",
                 "coded 1 = low, 2 = 5 or more")) {
    expect_no_match(read_p(same), "\u03c7", info = same)
  }
})

test_that("the starred note of an APA article is no result of a test (U281)", {
  note <- read_p("\u202b\u0621\u202c p \u03fd .05, \u202b\u0621\u0621\u202c p \u03fd .01.")
  p <- extract_p_values(note)
  p$expanded <- note
  expect_equal(.p_not_test(p), c("marker", "marker"))
})

test_that("the p-values of an APA article are found (U281)", {
  # a later article: every "<" was read as ","
  paper <- read(test_path("fixtures", "formats", "published.pdf.tei.xml"))
  p <- extract_p_values(paper)
  expect_equal(sum(p$p_comp == "<"), 81) # none before
  expect_equal(sum(p$p_comp == "="), 50)
})
