
test_that("SPSS/jamovi HTML export: trailing empty labels, odd image paths, repeated images (U148)", {
  # strsplit() dropped a trailing empty label, which stopped export_spv_html()
  expect_equal(.spv_split_levels(c("a␟", "a␟b")), list(c("a", ""), c("a", "b")))
  # a malformed %-escape stopped the image inliner; only the first occurrence
  # of an image was embedded
  root <- withr::local_tempdir()
  writeBin(as.raw(c(0x89, 0x50, 0x4e, 0x47)), file.path(root, "plot.png"))
  html <- '<img src="plot.png"><img src="plot.png"><img src="bad%zz.png">'
  out <- .html_inline_images(html, root)
  expect_equal(lengths(regmatches(out, gregexpr("data:image/png", out))), 2)
  expect_match(out, 'src="bad%zz.png"', fixed = TRUE)
})

test_that("an SPSS box plot from case data decodes (U144)", {
  # abs() ran on the character category column and stopped the decoder
  x_node <- xml2::read_xml(paste0('<sourceVariable><relabel from="1" to="Group A"/>',
                                  '<relabel from="2" to="Group B"/></sourceVariable>'))
  testthat::local_mocked_bindings(.spvviz_resolve_variable = function(root, ref, data) {
    if (identical(ref, "x")) list(values = list(list(d = 1), list(d = 2), list(d = 2)))
    else list(values = list(list(d = 3.5), list(d = .Machine$double.xmax), list(d = 4.1)))
  })
  out <- .spvviz_decode_boxplot_databin(NULL, "x", "y", x_node, NULL, NULL)
  expect_equal(out, data.frame(category = c("Group A", "Group B"), value = c(3.5, 4.1)))
})

test_that("R code in a chart's fitted line is not run (S-1)", {
  # the text of a <functionGuide> was parsed and run as R code when the chart
  # was drawn, so an .spv file could make R do anything
  dir <- withr::local_tempdir()
  made <- file.path(normalizePath(dir, winslash = "/"), "made.txt")
  harmful <- c(sprintf("{writeLines('run', '%s'); x}", made),
               sprintf("x + file.create('%s')", made),
               sprintf("system2('touch', '%s')", made),
               sprintf("x; file.create('%s')", made))
  chart <- paste0(
    "<visualization><graph><point/></graph>",
    paste0('<functionGuide name="fit" value="', harmful, '"/>', collapse = ""),
    '<functionGuide name="Linear" value="1.5+2*x"/>',
    "</visualization>")
  testthat::local_mocked_bindings(
    .spvviz_decode_xy = function(mark_node, root, data) data.frame(x = c(1, 2, 3), y = c(2, 4, 7)),
    .spvviz_chart_title = function(root, title) title)
  df <- .spv_decode_chart(charToRaw(chart), NULL, "Chart")
  fits <- attr(df, "spv_chart_fits")
  # every fitted line that is kept is drawn, as export_spv_html() does
  for (f in fits) try(f$fn(c(1, 2, 3)), silent = TRUE)
  expect_false(file.exists(made))
  expect_equal(vapply(fits, function(f) f$expr, ""), "1.5+2*x")
  expect_equal(fits[[1]]$fn(c(1, 2, 3)), c(3.5, 5.5, 7.5))

  # the expressions SPSS writes are still read, with the same values
  guide <- function(value) {
    .spvviz_function_guide(xml2::read_xml(sprintf('<functionGuide value="%s"/>', value)))
  }
  x <- c(-2, 0.5, 3)
  expect_equal(guide("3.2+-0.4*x+0.07*x*x")$fn(x), 3.2 - 0.4 * x + 0.07 * x * x)
  expect_equal(guide("1.1+0.5*x+-0.2*x**2+0.01*x**3")$fn(x), 1.1 + 0.5 * x - 0.2 * x^2 + 0.01 * x^3)
  expect_equal(guide("2.5*exp(0.3*x)")$fn(x), 2.5 * exp(0.3 * x))
  expect_null(guide("get('system')('whoami')"))
  expect_null(guide("y + 1"))
})
