# Unit tests for the native data-quality check functions and the file/column
# classification helpers in R/data_check_helpers.R. All deterministic + offline.

# ── Data-quality checks ───────────────────────────────────────────────────────

test_that("data_check_outliers flags Tukey outliers", {
  r <- data_check_outliers(c(1:10, 500))
  expect_true(r$problem)
  expect_true(500 %in% r$values)
  # no outliers in clean symmetric data
  expect_false(data_check_outliers(c(1:20))$problem)
  # too few / constant → no problem
  expect_false(data_check_outliers(c(1, 2))$problem)
  expect_false(data_check_outliers(rep(5, 20))$problem)
  # non-numeric → no problem
  expect_false(data_check_outliers(c("a", "b"))$problem)
  # both quartiles infinite: no spread, so no outliers (stopped, U55)
  expect_false(data_check_outliers(c(1, Inf, Inf, Inf))$problem)
})

test_that("data_check_scale_values treats fractional range bounds as an interval (U55)", {
  # lo:hi made 1.5, 2.5, ... and "%d" stopped on 1.5
  r <- data_check_scale_values(c(1.5, 2.5, 3.5, 9), valid_range = c(1.5, 4.5))
  expect_equal(r$values, 9)
  expect_match(r$message, "outside the 1.5-4.5 scale", fixed = TRUE)
  # values between the bounds are valid, not only 1.5, 2.5, ...
  r <- data_check_scale_values(c(1.7, 2.2, 3.9, 9), valid_range = c(1.5, 4.5))
  expect_equal(r$values, 9)
  # whole-number bounds keep the scale points and the message
  r <- data_check_scale_values(c(1, 2, 3, 4, 9), valid_range = c(1, 7))
  expect_match(r$message, "outside the 1-7 scale", fixed = TRUE)
})

test_that("an NA value-label name does not stop the label reader (U60)", {
  labs <- setNames(1:6, c("a", "b", NA, "c", "d", "e"))
  expect_false(metacheck:::.looks_like_freetext_labels(names(labs)))
  vl <- metacheck:::.haven_value_labels(haven::labelled(c(1, 2, 3), labels = labs))
  expect_match(vl$value_labels, '"1":"a"', fixed = TRUE)
})

test_that(".detect_likert_scale infers scale ranges robustly", {
  set.seed(1)
  f <- metacheck:::.detect_likert_scale

  # Clean scales across the target envelope (0-based, 1-based, bipolar).
  expect_equal(f(sample(1:5, 200, TRUE))[c("lo","hi")],  list(lo = 1L, hi = 5L))
  expect_equal(f(sample(1:7, 200, TRUE))[c("lo","hi")],  list(lo = 1L, hi = 7L))
  expect_equal(f(sample(0:10, 300, TRUE))[c("lo","hi")], list(lo = 0L, hi = 10L))
  expect_equal(f(sample(-5:5, 300, TRUE))[c("lo","hi")], list(lo = -5L, hi = 5L))
  expect_equal(f(sample(-11:11, 400, TRUE))[c("lo","hi")], list(lo = -11L, hi = 11L))

  # Sparse coverage: an unobserved floor is inferred down to the natural start
  # (1, or 0 when a 0 is present), and the inference is reported.
  r <- f(sample(2:5, 200, TRUE))
  expect_equal(c(r$lo, r$hi), c(1L, 5L))
  expect_equal(r$floor_inferred, 1L)
  r <- f(sample(3:5, 200, TRUE))
  expect_equal(r$floor_inferred, c(1L, 2L))
  expect_equal(f(sample(c(0,2,3,4,5), 200, TRUE))[c("lo","hi")], list(lo = 0L, hi = 5L))

  # Interior gaps are bridged (a 1-7 scale where nobody picked 3 or 4).
  expect_equal(f(sample(c(1,2,5,6,7), 200, TRUE))[c("lo","hi")], list(lo = 1L, hi = 7L))

  # Contaminants become suspects, not part of the range.
  expect_equal(f(c(sample(1:5, 200, TRUE), 99))$suspects, 99)
  expect_equal(f(c(sample(1:7, 200, TRUE), 33))$suspects, 33)   # mistyped 3->33
  expect_equal(f(c(sample(1:6, 200, TRUE), 8))$suspects, 8)     # gapped overshoot
  expect_equal(f(c(sample(1:5, 200, TRUE), -99, -99))$suspects, -99)

  # A lone ADJACENT overshoot extends the scale (a 6 next to 1-5 means it goes
  # to 6, rarely used) — it is NOT a suspect.
  r <- f(c(sample(1:5, 200, TRUE), 6))
  expect_equal(c(r$lo, r$hi), c(1L, 6L))
  expect_length(r$suspects, 0)

  # Non-scales are rejected.
  expect_null(f(sample(18:65, 200, TRUE)))              # age (wide)
  expect_null(f(round(rlnorm(200, log(650), .35))))     # continuous RT
  expect_null(f(sample(c(10, 20, 30), 200, TRUE)))      # coded groups (gapped, non-consecutive)
  expect_null(f(rpois(200, 8)))                         # count
  expect_null(f(rnorm(200)))                            # non-integer
  expect_null(f(c(1, 2, 3)))                            # too few values
})

test_that("data_check_scale_values flags out-of-scale values and classifies them", {
  set.seed(1)
  # Likert 1-5 with a stray 55 (typo of 5) and -99 (missing code): both flagged,
  # range [1, 5], each classified.
  r <- data_check_scale_values(c(sample(1:5, 200, TRUE), 55, -99))
  expect_true(r$problem)
  expect_setequal(r$values, c(-99, 55))
  expect_equal(c(r$lower, r$upper), c(1, 5))
  expect_equal(r$classes[r$values == -99], "missing")
  expect_equal(r$classes[r$values == 55], "typo:5")

  # A mistyped 33 on a 1-7 scale is recognized as a typo of 3.
  r <- data_check_scale_values(c(sample(1:7, 200, TRUE), 33))
  expect_equal(r$classes, "typo:3")

  # A stray 9 on a 1-7 scale is out of scale but not a digit-typo -> unexplained.
  expect_equal(data_check_scale_values(c(sample(1:7, 200, TRUE), 9))$classes,
               "unexplained")

  # Clean scales, and a lone ADJACENT overshoot (6 next to 1-5 -> scale is 1-6),
  # are not flagged.
  expect_false(data_check_scale_values(sample(1:7, 200, TRUE))$problem)
  expect_false(data_check_scale_values(c(sample(1:5, 200, TRUE), 6))$problem)

  # Non-scale numeric columns have no valid range and are out of scope.
  expect_false(data_check_scale_values(round(rnorm(200, 120, 15)))$problem) # BP
  expect_false(data_check_scale_values(rnorm(200))$problem)                 # non-integer
  expect_false(data_check_scale_values(sample(18:65, 200, TRUE))$problem)   # age
  expect_false(data_check_scale_values(rpois(200, 3))$problem)              # count

  # A documented range that explains almost none of the values (codes on the
  # wrong column) is discarded: by default the range is then inferred, with
  # infer = FALSE (codebook_check, #480) nothing is flagged.
  set.seed(1)
  x <- c(sample(1:7, 200, TRUE), 9)
  expect_true(data_check_scale_values(x, valid_values = 20:25)$problem)
  expect_false(data_check_scale_values(x, valid_values = 20:25, infer = FALSE)$problem)
  # a documented range that does fit is used either way
  expect_true(data_check_scale_values(c(sample(1:5, 200, TRUE), 55),
                                      valid_values = 1:5, infer = FALSE)$problem)

  # Ground truth overrides inference.
  expect_true(data_check_scale_values(c(sample(1:5, 200, TRUE), 6),
                                      valid_values = 1:5)$problem)   # 6 flagged
  expect_false(data_check_scale_values(c(sample(1:5, 200, TRUE), 6),
                                       valid_values = 1:6)$problem)  # 6 declared valid
  expect_true(data_check_scale_values(c(sample(1:7, 60, TRUE), 9),
                                      valid_range = c(1, 7))$problem)

  # Declared missing codes (codebook ground truth) are classified as missing,
  # even outside the hardcoded sentinel list (77, -8), and only when present.
  r <- data_check_scale_values(c(sample(1:5, 200, TRUE), 77), declared = 77)
  expect_equal(r$classes, "missing")
  expect_true(data_check_scale_values(c(sample(1:7, 200, TRUE), -8),
                                      declared = -8)$problem)
  expect_false(data_check_scale_values(sample(1:5, 200, TRUE),
                                       declared = 77)$problem)

  # Endpoint-only valid values (e.g., 2 and 8) are interpreted as a bounded
  # contiguous range when interior values are observed; floor anchors to 1.
  r <- data_check_scale_values(sample(2:8, 200, TRUE), valid_values = c(2, 8))
  expect_false(r$problem)
  expect_equal(c(r$lower, r$upper), c(1, 8))

  # Interior observed values are not mislabeled as out-of-scale, while true
  # detached values still are.
  r <- data_check_scale_values(c(sample(2:8, 200, TRUE), 9999),
                               valid_values = c(2, 8))
  expect_true(r$problem)
  expect_setequal(r$values, 9999)
  expect_equal(c(r$lower, r$upper), c(1, 8))

  # Consecutive valid values that start above 1 are also floor-anchored.
  r <- data_check_scale_values(sample(2:8, 200, TRUE), valid_values = 2:8)
  expect_false(r$problem)
  expect_equal(c(r$lower, r$upper), c(1, 8))

  # Guards.
  expect_false(data_check_scale_values(c("a", "b"))$problem)
  expect_false(data_check_scale_values(numeric(0))$problem)
})

test_that("data_check_scale_values: a documented missing-data code does not widen the scale", {
  # a codebook that lists 1 to 7 and 99 ("no answer"): a 55 was not reported,
  # because every whole number from 1 to 99 became valid
  x <- c(rep(1:7, 10), 55, 99)
  for (valid in list(c(1, 7, 99), c(1:7, 99))) {
    r <- data_check_scale_values(x, declared = 99, valid_values = valid,
                                 infer = FALSE)
    expect_true(r$problem)
    expect_equal(r$values, 55)       # the documented 99 itself is valid
    expect_equal(c(r$lower, r$upper), c(1, 7))
  }
  # also when the code is not declared as missing, but is a usual one
  r <- data_check_scale_values(x, valid_values = c(1:7, 99), infer = FALSE)
  expect_equal(r$values, 55)

  # a missing-data code that continues the scale is a scale point: 97 to 99
  # of a 1-99 scale
  r <- data_check_scale_values(c(rep(1:99, 2), 150), valid_values = 1:99,
                               infer = FALSE)
  expect_equal(r$values, 150)
  expect_equal(c(r$lower, r$upper), c(1, 99))

  # codes far apart: the whole numbers between them are not written out
  # (this took 42 seconds and gigabytes of memory)
  r <- data_check_scale_values(c(rep(1:7, 10), 55),
                               valid_values = c(1, 7, 99999999))
  expect_equal(r$values, 55)
})

test_that("data_check_constant flags constant and near-constant columns", {
  r <- data_check_constant(rep(5, 10))
  expect_true(r$problem)
  expect_false(r$near)
  # Near-constant results are marked as such, so callers can treat them
  # differently (rare outcomes are legitimately 99% one value).
  r <- data_check_constant(c(rep("a", 99), "b"))
  expect_true(r$problem)
  expect_true(r$near)
  expect_false(data_check_constant(c(rep("a", 5), rep("b", 5)))$problem)
  # a factor level that no value has is not a second value
  r <- data_check_constant(factor(rep("a", 12), levels = c("a", "b")))
  expect_true(r$problem)
  expect_false(r$near)
  expect_match(r$message, "Column is constant", fixed = TRUE)
})

test_that("data_check_empty flags all-missing columns", {
  expect_true(data_check_empty(rep(NA_real_, 5))$problem)
  # Blank / whitespace-only text counts as missing.
  expect_true(data_check_empty(c(NA, "", "  "))$problem)
  expect_false(data_check_empty(c(NA, 1))$problem)
  expect_false(data_check_empty(numeric(0))$problem)
})

test_that("data_check_design_name detects design/condition variable names", {
  expect_true(data_check_design_name("condition"))
  expect_true(data_check_design_name("exp_cond"))
  expect_true(data_check_design_name("Group"))
  expect_true(data_check_design_name("treatment_arm"))
  expect_true(data_check_design_name("cond1"))
  expect_false(data_check_design_name("age"))
  expect_false(data_check_design_name("charm"))    # 'arm' needs a word boundary
  expect_false(data_check_design_name("response"))
})

test_that("data_check_spss_filter flags SPSS Select Cases filter columns", {
  # Constant at 1: the file was saved after deleting unselected cases.
  r <- data_check_spss_filter("filter_$", rep(1, 10))
  expect_true(r$problem)
  expect_true(grepl("pre-filtered", r$message))
  # Varying: analyses likely used only the selected rows.
  r <- data_check_spss_filter("filter_.", c(1, 1, 1, 0, 0))
  expect_true(r$problem)
  expect_true(grepl("3 of 5", r$message))
  # Only the SPSS default name matches, not arbitrary columns of 0/1.
  expect_false(data_check_spss_filter("excluded", c(1, 1, 0))$problem)
})

test_that("data_check_case_issues flags case-only duplicate categories", {
  r <- data_check_case_issues(c("Male", "male", "Female"))
  expect_true(r$problem)
  expect_false(data_check_case_issues(c("Male", "Female"))$problem)
  expect_false(data_check_case_issues(c(1, 2, 3))$problem)
})

test_that("data_check_whitespace flags padded values", {
  r <- data_check_whitespace(c("Male ", "Male", "Female"))
  expect_true(r$problem)
  expect_false(data_check_whitespace(c("Male", "Female"))$problem)
  expect_false(data_check_whitespace(c(1, 2, 3))$problem)
})

test_that("data_check_colname flags file-illegal, padded, and over-long names", {
  # File-illegal characters (the Emergent .dat header-as-name case).
  emergent <- "_H:\t$Name\t%Input[4:0,0,0,0]<4:1,8,1,1>\t%Input[4:0,1,0,0]"
  r <- data_check_colname(emergent)
  expect_true(r$problem)
  expect_true(":" %in% r$values)
  expect_true("\t" %in% r$values)

  # Each illegal character class flags on its own.
  expect_true(data_check_colname("score:pre")$problem)
  expect_true(data_check_colname("a\tb")$problem)           # control char
  expect_true(data_check_colname('he said "hi"')$problem)   # quote
  expect_true(data_check_colname("ratio a/b")$problem)      # slash

  # Padding flags.
  expect_true(data_check_colname(" score ")$problem)

  # Length: over 64 characters flags (SPSS's maximum variable-name length);
  # 64 or under does not.
  expect_true(data_check_colname(strrep("a", 65))$problem)
  expect_false(data_check_colname(strrep("a", 64))$problem)

  # Ordinary names — including spaces, dots and unicode — are fine.
  expect_false(data_check_colname("reaction_time")$problem)
  expect_false(data_check_colname("orginal hip.go value")$problem)
  expect_false(data_check_colname("âge")$problem)
  expect_false(data_check_colname(NA_character_)$problem)
})

test_that("data_check_colname_collisions finds names that sanitize identically", {
  # IPA phoneme columns: "t'" and "t̪" (t + combining dental diacritic)
  # both sanitize to "t_" (the codebook / make.names collision case).
  r <- data_check_colname_collisions(c("t'", "t̪", "score", "kw"))
  expect_setequal(names(r), c("t'", "t̪"))
  expect_match(r[["t'"]], "cannot tell these columns apart")

  # Identical duplicate names collide too.
  d <- data_check_colname_collisions(c("id", "id", "x"))
  expect_true("id" %in% names(d))
  expect_match(d[["id"]], "identically named column")

  # Distinct-after-sanitization names do not collide; unicode letters are
  # kept, so "k" and "kʷ" (kʷ, modifier letter) stay distinct.
  expect_length(data_check_colname_collisions(c("a", "b", "a_1")), 0)
  expect_length(data_check_colname_collisions(c("k", "kʷ")), 0)
})

test_that("data_check_numeric_in_text flags contaminated numeric columns", {
  r <- data_check_numeric_in_text(c(as.character(1:20), "n/a", ">100"))
  expect_true(r$problem)
  expect_true("n/a" %in% r$values)
  # clean categorical text → not flagged
  expect_false(data_check_numeric_in_text(c("apple", "pear", "kiwi", "plum", "fig"))$problem)
  # fully numeric text → not flagged (readers auto-type these)
  expect_false(data_check_numeric_in_text(as.character(1:20))$problem)
  # one value that is no number: never "100% numeric"
  expect_match(data_check_numeric_in_text(c(1:999, "n/a"))$message, "Column is 99% numeric but 1 value", fixed = TRUE)
})

# ── File classification ───────────────────────────────────────────────────────

test_that("data_classify_files classifies by name and extension", {
  files <- c("data.csv", "analysis.R", "README.md", "codebook.xlsx",
            "photo.png", "experiment.psyexp", "notes.pdf", "archive.zip")
  cl <- data_classify_files(files)
  expect_equal(cl[[1]], "data")
  expect_equal(cl[[2]], "code")
  expect_equal(cl[[3]], "documentation")   # readme folds into documentation
  expect_equal(cl[[4]], "documentation")   # codebook folds into documentation
  expect_equal(cl[[5]], "materials")       # asset folds into materials
  expect_equal(cl[[6]], "materials")       # software (.psyexp) folds into materials
  expect_equal(cl[[7]], "documentation")   # supplemental (PDF) folds into documentation
  expect_equal(cl[[8]], "unknown")         # a never-opened archive has unknown content
  expect_equal(length(data_classify_files(character(0))), 0)

  # doc_role distinguishes WHICH documentation artifact this is.
  roles <- .data_doc_role(files)
  expect_equal(roles[[3]], "readme")
  expect_equal(roles[[4]], "codebook")
  expect_equal(roles[[7]], "supplemental")
  expect_true(is.na(roles[[1]]))    # not documentation at all
  expect_true(is.na(roles[[5]]))

  # ro-crate-metadata.json is treated as a readme role (collection-level).
  expect_equal(.data_doc_role("ro-crate-metadata.json"), "readme")
})

test_that(".data_doc_role follows the type the caller gives", {
  # by its name alone "notes.pdf" is documentation, in the folder "Materials"
  # it is materials: the role contradicted the type of the same file
  fn <- c("notes.pdf", "protocol.pdf", "readme.md", "codebook.xlsx",
          "Data description.docx", "d.csv")
  fp <- c("Materials/notes.pdf", "protocol.pdf", "readme.md", "codebook.xlsx",
          "Materials/Data description.docx", "data/d.csv")
  type <- data_classify_files(fn, fp)
  expect_equal(type[1], "materials")
  expect_equal(.data_doc_role(fn, type),
               c(NA, "supplemental", "readme", "codebook", "readme", NA))
  # without the type the files are classified by name, as before
  expect_equal(.data_doc_role(fn),
               c("supplemental", "supplemental", "readme", "codebook", "readme", NA))
  expect_equal(.data_doc_role(fn, data_classify_files(fn)), .data_doc_role(fn))
})

test_that("data_classify_files recognizes domain data formats by extension alone (issue #441)", {
  # ESRI Shapefile components, GeoPackage, phylogenetic trees, mass
  # spectrometry, and 3D scan data previously had no Tier-1 (extension-only)
  # rule, so a file with no folder-keyword hint (e.g. sitting at the root of
  # an archive) fell through to "unknown" -- confirmed against real corpus
  # examples ("shoreline.shp", "cb_2016_us_state_20m.shp") with no data-named
  # parent folder to trigger the Tier 2 keyword fallback.
  files <- c("shoreline.shp", "shoreline.dbf", "shoreline.shx", "shoreline.prj",
             "shoreline.sbn", "shoreline.sbx", "shoreline.cpg", "map.gpkg",
             "tree.nex", "tree.nwk", "tree.tre", "tree.phy",
             "spectrum.mzxml", "spectrum.mztab", "scan.ply",
             "results.tab", "results.table")
  cl <- data_classify_files(files)
  expect_true(all(cl == "data"))

  # .stl stays "materials" (3D-printable model convention), deliberately NOT
  # folded in with .ply (3D scan data) despite both being mesh formats.
  expect_equal(data_classify_files("model.stl"), "materials")
})

test_that("data_classify_files counts GIS rasters and their sidecars as data (#488)", {
  # Unambiguous raster and geographic formats, by extension alone.
  files <- c("dem.tfw", "dem.tifw", "dem.ovr", "climate.nc", "dist.grd", "dist.gri",
             "band.bil", "mosaic.vrt", "sites.kml", "sites.kmz", "dem.tif.aux.xml")
  expect_true(all(data_classify_files(files) == "data"))

  # A .tif is data in a folder that holds GIS files, and stays an image
  # elsewhere. Dryad 10.5061/dryad.nvx0k6dpd keeps its land-cover rasters next
  # to its shapefiles.
  paths <- c("02_Lancover_Alt_Boundary/Present_landcover_2000.tif",
             "02_Lancover_Alt_Boundary/boundary.shp",
             "maps/dem.tiff", "maps/dem.tfw",
             "photos/site1.tif",
             "stimuli/face.tif")
  expect_equal(data_classify_files(basename(paths), paths),
               c("data", "data", "data", "data", "materials", "materials"))
  # with base names only, the whole listing counts as one folder
  expect_equal(data_classify_files(c("Crop_00_13.tiff", "layer.shp")), c("data", "data"))
  expect_equal(data_classify_files(c("Crop_00_13.tiff", "photo.jpg")), c("materials", "materials"))
  # a keyword in the path still decides first
  expect_equal(data_classify_files(c("face.tif", "a.shp"), c("stimuli/face.tif", "stimuli/a.shp"))[[1]],
               "materials")
})

test_that("data_classify_files keeps text documents named 'data' as documentation (#487)", {
  # 4TU "Data 4TU/Data description.docx" is the deposit's README.
  docs <- c("Data description.docx", "Data_appendix.pdf", "data.odt", "data notes.rtf", "data.doc")
  expect_true(all(data_classify_files(docs) == "documentation"))
  expect_equal(data_classify_files("consent.pdf", "Data/consent.pdf"), "documentation")
  # data formats are unaffected
  expect_equal(data_classify_files(c("data.csv", "data.txt", "raw.txt"), c("data.csv", "data.txt", "Data/raw.txt")),
               c("data", "data", "data"))

  roles <- .data_doc_role(c("Data description.docx", "Dataset_description.pdf",
                            "data_description.csv", "Data appendix.pdf"))
  expect_equal(roles, c("readme", "readme", NA, "supplemental"))
})

test_that("data_classify_files recognizes additional corpus-confirmed formats (issue #456)", {
  # .rdat (R's dput()-based ASCII data dump), .str (STRUCTURE input), and .dtg
  # (DTAG biologging sensor output) previously had no Tier-1 rule.
  files <- c("sample.rdat", "genotypes.str", "recording.dtg")
  cl <- data_classify_files(files)
  expect_true(all(cl == "data"))

  # .nlogo is NetLogo agent-based-model SOURCE CODE, not data, despite being
  # reported alongside the data-extension gaps above.
  expect_equal(data_classify_files("model.nlogo"), "code")
})

test_that("data_classify_files: licences, models, .vcd, .pgf and package lists", {
  # a licence file without an extension is documentation, with the licence role
  lic <- c("LICENSE", "LICENCE", "COPYING", "LICENSE.md")
  expect_true(all(data_classify_files(lic) == "documentation"))
  expect_true(all(.data_doc_role(lic) == "license"))
  # computational models, signal recordings and LaTeX figures
  expect_equal(data_classify_files(c("model.slx", "sim.mph", "trace.vcd", "plot.pgf")),
               c("code", "code", "data", "output"))
  # lists of the packages a program needs belong with the code
  expect_equal(data_classify_files(c("requirements.txt", "requirements-dev.txt", "Pipfile")),
               c("code", "code", "code"))
  # names that only start the same way are unaffected
  expect_equal(data_classify_files(c("licensing_notes.txt", "requirements_analysis.pdf", "notes.txt")),
               rep("documentation", 3))
})

test_that("data_format separates tabular from raw", {
  expect_equal(data_format("csv"), "tabular")
  expect_equal(data_format("sav"), "tabular")
  expect_equal(data_format("edf"), "raw")
  expect_equal(data_format("mp4"), "raw")
  # .tab/.table are plain-text delimited data, read via the same
  # data_read_head() branch as .csv/.txt/.tsv/.dat (issue #441).
  expect_equal(data_format("tab"), "tabular")
  expect_equal(data_format("table"), "tabular")
  # Shapefile/GIS and phylogenetic-tree formats have no metacheck reader.
  expect_equal(data_format("shp"), "raw")
  expect_equal(data_format("nwk"), "raw")
})

test_that("data_is_manifest detects a file-listing masquerading as data", {
  repo <- c("Study 1.r", "Study 1.csv", "notes.txt")
  manifest <- data.frame(
    type = c("code", "data", "doc"),
    file = c("Study 1.r", "Study 1.csv", "notes.txt"),
    stringsAsFactors = FALSE)
  expect_true(data_is_manifest(manifest, repo))
  # a real data frame whose cells are not repo files
  real <- data.frame(id = 1:3, score = c(1.1, 2.2, 3.3))
  expect_false(data_is_manifest(real, repo))
})

# ── Column typing + stats ─────────────────────────────────────────────────────

test_that("data_col_type applies the rule ladder", {
  expect_equal(data_col_type("subject_id", c("s01", "s02", "s03"))$col_type, "id")
  expect_equal(data_col_type("x", rep(1, 10))$col_type, "constant")
  expect_equal(data_col_type("cond", c("a", "b", "a", "b"))$col_type, "binary")
  expect_equal(data_col_type("age", c(23.5, 45.1, 31.9, 29.2, 55.7))$col_type,
               "continuous")
  # empty
  expect_equal(data_col_type("e", c(NA, NA))$col_type, "empty")
})

test_that("data_col_type recognises dates written as year, month, day", {
  d <- as.Date("2024-01-01") + 0:5
  expect_equal(data_col_type("when", as.character(d))$col_type, "date")
  expect_equal(data_col_type("when", format(d, "%Y/%m/%d"))$col_type, "date")
  expect_equal(data_col_type("when", paste(d, "10:00:00"))$col_type, "date")
  expect_equal(data_col_type("when", d)$col_type, "date")
  # impossible dates, and numbers, are not asked to be read as dates
  expect_false(identical(
    data_col_type("when", c("2024-13-45", "2024-02-31", "2024-00-10"))$col_type, "date"))
  expect_equal(data_col_type("v", c(1.5, 2.5, 3.5))$col_type, "continuous")
})

test_that("data_col_facets splits type into orthogonal properties", {
  # An identifier: text representation, identifier role, id concept.
  f <- data_col_facets("subject_id", c("s01", "s02", "s03"))
  expect_equal(f$representation, "text")
  expect_equal(f$role, "identifier")
  expect_equal(f$concept, "id")

  # Age: numeric / ratio / age concept / years, independent axes.
  f <- data_col_facets("age", c(23, 45, 31, 29, 55, 19, 67, 40))
  expect_equal(f$representation, "numeric")
  expect_equal(f$measurement_level, "ratio")
  expect_equal(f$concept, "age")
  expect_equal(f$unit, "years")

  # Reaction time: concept + unit inferred from magnitude (ms vs s).
  expect_equal(data_col_facets("RT", c(543, 612, 498, 701, 555))$unit,
               "milliseconds")
  expect_equal(data_col_facets("rt_s", c(0.54, 0.61, 0.49, 0.70, 0.55))$unit,
               "seconds")

  # Likert is a property of a scale BLOCK, not of one column: whole numbers over
  # a narrow range describe a trial counter (`round`, `block`, a PsychoPy loop
  # index) as readily as a rating item. The caller, which has the whole data
  # frame, passes `in_scale_block`.
  f <- data_col_facets("panas_1", sample(1:5, 60, TRUE), in_scale_block = TRUE)
  expect_equal(f$measurement_level, "ordinal")
  expect_equal(f$concept, "likert")

  # Without block context the same values claim nothing, rather than guessing.
  f <- data_col_facets("panas_1", sample(1:5, 60, TRUE))
  expect_true(is.na(f$concept))

  # A trial counter has identical value characteristics and must NOT be likert.
  f <- data_col_facets("round", sample(1:5, 60, TRUE), in_scale_block = FALSE)
  expect_true(is.na(f$concept))

  # A comma-decimal column is numeric with a parse note, not a fake type.
  f <- data_col_facets("price", c("1,50", "2,30", "4,10", "5,00", "3,25",
                                  "6,60", "2,10", "1,90"))
  expect_equal(f$representation, "numeric")
  expect_equal(f$parse_note, "comma_decimal")

  # Constant / empty are a quality state, not a type.
  expect_equal(data_col_facets("k", rep(7, 10))$quality, "constant")
  expect_equal(data_col_facets("e", c(NA, NA))$quality, "empty")
})

test_that("data_col_concept detects concepts by name+value agreement", {
  expect_equal(data_col_concept("RT", c(543, 612, 498, 701)), "reaction_time")
  expect_equal(data_col_concept("accuracy", c(1, 0, 1, 1, 0)), "accuracy")
  expect_equal(data_col_concept("correct",
    c("correct", "incorrect", "correct")), "accuracy")
  expect_equal(data_col_concept("condition", c(1, 2, 1, 2)), "condition")
  expect_equal(data_col_concept("age", c(23, 45, 31)), "age")
  # A plain "time" clock column is not a reaction time.
  expect_true(is.na(data_col_concept("time", c("10:00", "10:05", "10:10"))) ||
              data_col_concept("time", c("10:00", "10:05", "10:10")) == "timestamp")
  # An RT-named column with impossible negative values is rejected.
  expect_true(is.na(data_col_concept("rt", rep(-5, 10))))
})

test_that("data_col_stats returns numeric summaries", {
  s <- data_col_stats(c(1, 2, 3, 4, 5), c(1, 2, 3, 4, 5))
  expect_equal(s$n, 5)
  expect_equal(s$mean, 3)
  expect_equal(s$min, 1)
  expect_equal(s$max, 5)
  # NULL numeric values → empty stats but n/n_missing from raw
  s2 <- data_col_stats(NULL, c("a", "b", NA))
  expect_true(is.na(s2$mean))
  expect_equal(s2$n_missing, 1)
})

test_that("data_col_stats gives the facts about the values of every column", {
  # text with few values: each value with its frequency, most frequent first
  s <- data_col_stats(NULL, c("Male", "Female", "Male", NA, "Other", "Male"))
  expect_equal(s$n, 5)
  expect_equal(s$n_unique, 3)
  expect_equal(s$mode, "Male")
  expect_equal(s$mode_n, 3)
  expect_equal(jsonlite::fromJSON(s$value_counts), list(Male = 3L, Female = 1L, Other = 1L))
  expect_false(s$all_different)
  expect_true(is.na(s$whole))

  # numbers: in ascending order, and whole numbers are recognised
  s <- data_col_stats(c(7, 1, 5, 5, 3, 3, 5), c(7, 1, 5, 5, 3, 3, 5))
  expect_equal(names(jsonlite::fromJSON(s$value_counts)), c("1", "3", "5", "7"))
  expect_true(s$whole)
  expect_false(data_col_stats(c(1.5, 2), c(1.5, 2))$whole)

  # every value equally often, and more than once
  expect_true(data_col_stats(1:3, rep(1:3, 2))$equal_counts)
  expect_false(data_col_stats(1:3, c(1, 1, 2, 3))$equal_counts)

  # nothing is copied from an identifier, from a column in which every value
  # differs, or from free text
  id <- data_col_stats(NULL, c("p1", "p2", "p1"), counts = FALSE)
  expect_true(is.na(id$mode) && is.na(id$value_counts))
  all_diff <- data_col_stats(NULL, c("a", "b", "c"))
  expect_true(all_diff$all_different)
  expect_true(is.na(all_diff$mode) && is.na(all_diff$value_counts))
  free <- data_col_stats(NULL, rep(c(strrep("word ", 12), strrep("other ", 10)), 3))
  expect_true(is.na(free$mode) && is.na(free$value_counts))

  # more than 20 distinct values: the most frequent value, no frequencies
  many <- data_col_stats(NULL, c(letters, "a"))
  expect_equal(many$mode, "a")
  expect_true(is.na(many$value_counts))

  # a blank value has a name, and every kind of column gives the same columns
  expect_equal(names(jsonlite::fromJSON(data_col_stats(NULL, c("", "", "x"))$value_counts)),
               c("(blank)", "x"))
  rows <- rbind(data_col_stats(1:3, 1:3), data_col_stats(NULL, c(NA, NA)),
                data_col_stats(NULL, data.frame(a = 1:2)))
  expect_equal(nrow(rows), 3)
})

test_that("the frequencies of ordered answers follow their scale", {
  counts <- function(x) names(jsonlite::fromJSON(data_col_stats(NULL, x)$value_counts))
  # a frequency scale written out, with "every time" (it was not an ordered answer)
  x <- rep(c("Sometimes", "Never", "Every time", "Sometimes"), 3)
  expect_equal(.col_ordered_text(unique(x)), "ordered answer words")
  expect_equal(counts(x), c("Never", "Sometimes", "Every time"))
  expect_equal(counts(rep(c("Often", "Always", "Rarely", "Never", "Sometimes", "Often"), 2)),
               c("Never", "Rarely", "Sometimes", "Often", "Always"))
  # agreement by direction and strength, neutral in the middle, "don't know" after it
  x <- rep(c("Agree", "Strongly disagree", "Neither agree nor disagree", "Strongly agree",
             "Disagree", "Don't know", "Agree"), 2)
  expect_equal(counts(x), c("Strongly disagree", "Disagree", "Neither agree nor disagree",
                            "Agree", "Strongly agree", "Don't know"))
  expect_equal(.col_ordered_rank(c("somewhat agree", "agree", "somewhat disagree", "strongly agree"),
                                 "ordered answer words"), c(4, 5, 2, 6))
  # a number before the answer, and quality words
  expect_equal(counts(rep(c("3. Good", "1. Poor", "4. Excellent", "2. Fair", "3. Good"), 2)),
               c("1. Poor", "2. Fair", "3. Good", "4. Excellent"))
  # ranges of numbers by their first number
  x <- rep(c("25-34", "65+", "under 18", "18-24", "35-64", "25-34"), 2)
  expect_equal(counts(x), c("under 18", "18-24", "25-34", "35-64", "65+"))
  # two words of one place ("rarely", "seldom"), or a word that is not on the
  # list: no order, the most frequent first as before
  expect_null(.col_ordered_rank(c("never", "rarely", "seldom", "always"), "ordered answer words"))
  expect_null(.col_ordered_rank(c("never", "now and then", "always"), "ordered answer words"))
  expect_equal(counts(rep(c("Seldom", "Never", "Rarely", "Always", "Never"), 2)),
               c("Never", "Seldom", "Rarely", "Always"))
  # text that is not ordered keeps the most frequent first
  expect_equal(counts(c("red", "blue", "blue", "green")), c("blue", "red", "green"))
})

test_that("the numbers in answers give their order", {
  expect_equal(.answer_numbers(c("2 = soms", "1 = nooit", "3 = vaak")), c(2, 1, 3))
  # a neutral answer without a number comes after the others
  expect_equal(.answer_numbers(c("3. Vaak", "1) Nooit", "2 - Soms", "Don't know")), c(3, 1, 2, Inf))
  expect_equal(.answer_numbers(c("Altijd (4)", "Nooit (1)", "Soms (2)")), c(4, 1, 2))
  # not every answer has a number, or two have the same: no order
  expect_null(.answer_numbers(c("1 = nooit", "soms", "3 = vaak")))
  expect_null(.answer_numbers(c("1 = nooit", "1 = soms", "3 = vaak")))
  expect_null(.answer_numbers(c("1 = a", "2 = b")))
  # ratings stored as text because a missing value is written out ("NA")
  expect_equal(.answer_numbers(c("NA", "1", "5", "4", "2", "3")), c(Inf, 1, 5, 4, 2, 3))
})

test_that("cases found in real preprints are read right", {
  counts <- function(x) names(jsonlite::fromJSON(data_col_stats(NULL, x)$value_counts))
  # ISSNs are no ranges of numbers: ranges of a scale do not overlap
  expect_true(is.na(.col_ordered_text(c("1932-6203", "1545-7885", "1549-1676", "1553-7358"))))
  expect_equal(.col_ordered_text(c("0-10", "10-20", "20-30")), "ranges of numbers")
  # "No, never" and "Not at all satisfied" have their place on the scale
  expect_equal(counts(rep(c("Always", "Most of the time", "Some of the time", "No, never", "Always"), 2)),
               c("No, never", "Some of the time", "Most of the time", "Always"))
  expect_equal(counts(rep(c("Satisfied", "Extremely Satisfied", "Somewhat satisfied",
                            "Not at all satisfied", "Satisfied"), 2)),
               c("Not at all satisfied", "Somewhat satisfied", "Satisfied", "Extremely Satisfied"))
  # yes and no with a blank or "Prefer not to answer" is no battery of answers
  vc <- '{"(blank)":4,"N":10,"Y":6}'
  cols <- data.frame(source_file = "s.csv", sheet = NA, representation = "text",
                     column_name = paste0("x", 1:4), value_counts = vc, ordered_text = NA)
  expect_true(all(is.na(.col_answer_order(cols)$answer_set)))
})

test_that("the order of text answers comes from codes, numbers and batteries of items", {
  vc <- function(...) as.character(jsonlite::toJSON(list(...), auto_unbox = TRUE))
  nl <- vc(Soms = 9, Altijd = 3, Nooit = 5, Vaak = 7)
  cols <- data.frame(
    source_file = "s.csv", sheet = NA, representation = "text",
    column_name = c("q1", "q2", "q3", "r1", "r2", "r3", "c1_code", "c1", "c2", "c3", "cat"),
    value_counts = c(nl, vc(Vaak = 4, Nooit = 6, Soms = 1, Altijd = 2), nl,
                     rep(vc(`3 = vaak` = 1, `1 = nooit` = 2, `2 = soms` = 3), 3), NA,
                     rep(vc(Eens = 5, Oneens = 2, `Helemaal eens` = 1, `Helemaal oneens` = 3), 3),
                     vc(`2. Biology` = 4, `1. Psychology` = 9, `3. Economics` = 2)),
    ordered_text = NA, labels_from = NA, paired_labels = NA)
  cols$representation[7] <- "numeric"
  cols$labels_from[7] <- "c1"
  cols$paired_labels[7] <- vc(`1` = "Helemaal oneens", `2` = "Oneens", `3` = "Eens", `4` = "Helemaal eens")
  out <- .col_answer_order(cols)
  order_of <- function(i) names(jsonlite::fromJSON(out$value_counts[i]))
  # a battery without an order: one order for all its columns, by the
  # frequencies of all of them, and not ordinal
  expect_equal(order_of(1), c("Soms", "Vaak", "Nooit", "Altijd"))
  expect_equal(order_of(2), order_of(1))
  expect_equal(out$answer_set[1:3], rep(3L, 3))
  expect_true(all(is.na(out$ordered_text[1:3])))
  # numbered answers in a battery: in order, and a rating scale
  expect_equal(order_of(4), c("1 = nooit", "2 = soms", "3 = vaak"))
  expect_equal(out$ordered_text[4], "numbers in the answers, the same answers as 3 columns")
  # the codes of a paired column, taken over by the other columns of the battery
  expect_equal(order_of(9), c("Helemaal oneens", "Oneens", "Eens", "Helemaal eens"))
  expect_equal(out$answer_order[9], "the codes of column c1_code")
  expect_match(out$ordered_text[10], "^the codes of column c1_code")
  # numbered categories outside a battery: in order, but not ordinal
  expect_equal(order_of(11), c("1. Psychology", "2. Biology", "3. Economics"))
  expect_true(is.na(out$ordered_text[11]))
  # the level and its evidence (data_check gives text columns "nominal" first)
  lv <- .col_shape_level(transform(out, n = 100, n_unique = 4, quality = NA, role = "measure",
                                   measurement_level = ifelse(representation == "text", "nominal", NA),
                                   min = NA, max = NA))
  expect_equal(lv$measurement_level[c(1, 4, 8, 11)], c("nominal", "ordinal", "ordinal", "nominal"))
  expect_equal(lv$level_source[1], "the same answers as 3 columns, order unknown")
})

test_that("a codebook's codes give the order of a text column of its labels", {
  vl <- metacheck:::.encode_value_labels(c(1, 2, 3, 9), c("Nooit", "Soms", "Vaak", "Weet niet"))
  cols <- data.frame(source_file = "s.csv", column_name = "q", representation = "text",
                     measurement_level = "nominal", n = 30, n_unique = 4,
                     value_counts = '{"Vaak":5,"Weet niet":1,"Nooit":9,"Soms":7}',
                     value_labels = vl)
  pv <- .FAIR_repo_variable_measured(cols)[[1]]
  expect_equal(names(pv[["metacheck:categoryStatistics"]]), c("Nooit", "Soms", "Vaak", "Weet niet"))
  expect_equal(pv[["metacheck:answerOrder"]], "the codes of the codebook")
})

# ── PII / disclosure checks ───────────────────────────────────────────────────

test_that("data_check_pii_values detects value patterns without false positives", {
  expect_true(data_check_pii_values(c("a@b.com", "c@d.org", "e@f.net"))$problem)
  expect_true(data_check_pii_values(c("192.168.0.1", "10.0.0.255", "8.8.8.8"))$problem)
  expect_true(data_check_pii_values(c("123-45-6789", "987-65-4321", "222-33-4444"))$problem)
  # Luhn-valid test card numbers.
  expect_true(data_check_pii_values(
    c("4111111111111111", "5500005555555559", "4012888888881881"))$problem)
  # Ordinary numeric / categorical data must not be flagged.
  expect_false(data_check_pii_values(c("1", "2", "3", "4", "5", "3", "2"))$problem)
  expect_false(data_check_pii_values(as.character(seq(10, 30, length.out = 40)))$problem)
  expect_false(data_check_pii_values(c("yes", "no", "maybe", "yes", "no"))$problem)
  # One identifier is enough, also when only one or two people left theirs (#368).
  expect_true(data_check_pii_values(c(NA, "", NA, "a@b.com", NA))$problem)
  expect_true(data_check_pii_values(c("a@b.com", "no"))$problem)
  expect_false(data_check_pii_values(c(NA, "", "no"))$problem)
  # The report names the pattern, not the matching value (no PII leak).
  r <- data_check_pii_values(c("a@b.com", "c@d.org", "e@f.net"))
  expect_false(grepl("@", r$message))
})

test_that("data_check_pii_values flags rare-but-real specific PII (no false negatives)", {
  # A specific identifier is a disclosure even in a small fraction of the column.
  expect_true(data_check_pii_values(c(rep("n/a", 38), "a@b.com", "c@d.com"))$problem)
  expect_true(data_check_pii_values(c(rep("none", 39), "x@y.com"))$problem)   # single email
  expect_true(data_check_pii_values(c(rep("na", 197), "a@b.com", "c@d.org", "e@f.net"))$problem)
})

test_that("data_check_pii_values validates to avoid false positives", {
  # Credit-card shape but fails the Luhn checksum -> not flagged.
  expect_false(data_check_pii_values(rep("1234567890123456", 4))$problem)
  # 16-digit run embedded in a longer alphanumeric id -> not a card.
  expect_false(data_check_pii_values(rep("A1234567890123456Z", 6))$problem)
  # Dates and date-like strings are not flagged.
  expect_false(data_check_pii_values(rep("2021-05-03", 6))$problem)
  expect_false(data_check_pii_values(as.character(sample(1990:2020, 40, TRUE)))$problem)
  # A column of long codes in which a few pass the card checks by chance is
  # not a column of cards: most values that look like a card must pass (#648)
  set.seed(648)
  codes <- c(sprintf("%015.0f", runif(97, 1e14, 3e14)), "4111111111111111", "5500005555555559",
             "4012888888881881")
  expect_false(data_check_pii_values(codes)$problem)
  # a single card number in a text column still is one
  expect_true(data_check_pii_values(c(rep("no comment", 20), "my card is 4111111111111111"))$problem)
  # Long integer IDs and prices are not PII.
  expect_false(data_check_pii_values(as.character(sample(1e8:9e8, 40)))$problem)
  expect_false(data_check_pii_values(sprintf("%.2f", runif(40, 1, 100)))$problem)
})

test_that("data_check_pii_values does not flag phone-shaped or timestamp data", {
  # The phone value-pattern was removed: it collided with Qualtrics timestamps
  # (StartDate/EndDate) on essentially every survey export. Datetime strings and
  # phone-shaped strings must therefore NOT be flagged as PII values.
  expect_false(data_check_pii_values(rep("2019-01-15 14:32:07", 10))$problem)  # was the main FP
  expect_false(data_check_pii_values(rep("+31612345678", 5))$problem)          # a real phone: no longer detected
  expect_false(data_check_pii_values(rep("040-247 1234", 8))$problem)
})

test_that("a browser's version is not taken for an IP address (#368)", {
  # Qualtrics keeps the browser's version in a column of its own; Chrome and
  # Edge have given it as "<major>.0.0.0" since 2022
  expect_false(data_check_pii_values(c("115.0.0.0", "116.0.0.0", "17.4", "115.0.1901.203"))$problem)
  expect_true(data_check_pii_values(c("115.0.0.0", "145.10.0.7", "31.20.114.9"))$problem)
  # "0.0.0.0" stands for no address: no address itself, it hides no other either
  expect_false(data_check_pii_values(rep("0.0.0.0", 5))$problem)
  expect_equal(data_check_pii_values(c(rep("0.0.0.0", 40), "145.10.7.3"))$message,
               "Values look like personal information: ip_address (1 value, 2%). Review before sharing.")
})

test_that("data_check_pii_name flags identifying column names only", {
  expect_true(data_check_pii_name("participant_email")$problem)
  expect_true(data_check_pii_name("DOB")$problem)
  expect_true(data_check_pii_name("home_address")$problem)
  expect_true(data_check_pii_name("latitude")$problem)
  # Specific person-name compounds still flag.
  expect_true(data_check_pii_name("RecipientFirstName")$problem)
  expect_true(data_check_pii_name("PeronalData_fullname")$problem)
  expect_true(data_check_pii_name("IPAddress")$problem)
  # Short tokens must be the whole name, not a substring of an ordinary word.
  expect_false(data_check_pii_name("description")$problem)  # contains "ip"
  expect_false(data_check_pii_name("score")$problem)
  expect_false(data_check_pii_name("reaction_time")$problem)
  # The bare "name" token was removed: names ending in/containing "name" that do
  # not identify a person must NOT be flagged (real false positives from OSF
  # repos: experimentName, trial_name, videoName, fileName, conditionName, ...).
  expect_false(data_check_pii_name("experimentName")$problem)
  expect_false(data_check_pii_name("trial_name")$problem)
  expect_false(data_check_pii_name("videoName")$problem)
  expect_false(data_check_pii_name("fileName")$problem)
  expect_false(data_check_pii_name("Conditionname")$problem)
  expect_false(data_check_pii_name("Rolename")$problem)
})

test_that("data_check_pii_geo requires a geographic name, not just a value range", {
  # Geographic name + in-range values → flagged.
  expect_true(data_check_pii_geo("latitude", c(52.37, 4.89, 51.5))$problem)
  expect_true(data_check_pii_geo("gps", c(1, 2, 3))$problem)
  # Ordinary decimals in coordinate range but a non-geographic name → not flagged.
  expect_false(data_check_pii_geo("x", seq(10, 30, length.out = 40))$problem)
  expect_false(data_check_pii_geo("temperature", c(20.1, 21.5, 19.8))$problem)
})

test_that("data_check_pii_geo finds a coordinate inside a compound name", {
  # The name is word-split, so a coordinate is recognised however it is spelled
  # out. `LocationLatitude` is Qualtrics' own column name and was previously
  # missed, because the check only accepted a bare "lat"/"latitude".
  sib <- c("LocationLatitude", "LocationLongitude")
  expect_true(data_check_pii_geo("LocationLatitude",
                                 c(52.37, 4.89, 51.5), sib)$problem)
  expect_true(data_check_pii_geo("gps_lat", c(52.37, 4.89, 51.5),
                                 c("gps_lat", "gps_lon"))$problem)
})

test_that("data_check_pii_geo requires a partner column for lat/lon", {
  # A real coordinate is a PAIR. In psychology data "lat" is as often latency
  # or a lateralisation index, and "lon" a loneliness scale — none of which has
  # the matching sibling column a genuine coordinate always has.
  set.seed(1)
  psych <- c("id", "lat", "rt", "accuracy")          # no lon
  expect_false(data_check_pii_geo("lat", round(runif(200, .3, 3.5), 3),
                                  psych)$problem)    # latency in seconds
  expect_false(data_check_pii_geo("lat", sample(0:1, 200, TRUE),
                                  psych)$problem)    # Latin-square code
  expect_false(data_check_pii_geo("lon", sample(1:7, 200, TRUE),
                                  c("id", "lon", "rt"))$problem)  # loneliness

  # The same column IS flagged once its partner is present.
  expect_true(data_check_pii_geo("lat", round(runif(200, 50, 54), 3),
                                 c("id", "lat", "lon"))$problem)

  # A name that IS a coordinate outright needs no partner.
  expect_true(data_check_pii_geo("gps", runif(20, -10, 10), psych)$problem)

  # Values outside the coordinate range are rejected whatever the siblings say.
  expect_false(data_check_pii_geo("lat", round(rlnorm(200, log(650), .4)),
                                  c("id", "lat", "lon"))$problem)
})

test_that("data_check_pii_freetext flags real prose but not codes or non-prose", {
  # Genuine open typed responses (multi-word, alphabetic, distinct) are flagged.
  expect_true(data_check_pii_freetext(c(
    "I really enjoyed the study and thought it was interesting overall today.",
    "The instructions were a bit unclear at the start but fine later on here.",
    "My name is Jane and I live in Amsterdam near the central train station.",
    "Great experience overall, I would happily participate again next time.",
    "The room felt cold and I had some trouble focusing on the main tasks."))$problem)

  # Short category codes are not free text.
  expect_false(data_check_pii_freetext(
    c("yes", "no", "yes", "maybe", "no", "yes", "no"))$problem)

  # Non-prose long/varied columns must NOT fire (the previous behaviour flagged
  # these on real repos). They are long and distinct but not typed language:
  # numeric matrices, IDs/hashes, URLs, file paths.
  expect_false(data_check_pii_freetext(
    as.character(round(rnorm(30, 1000, 200), 4)))$problem)                 # numeric matrix column
  expect_false(data_check_pii_freetext(
    paste0("R_", replicate(30, paste(sample(c(0:9, LETTERS), 16, TRUE),
                                     collapse = ""))))$problem)            # Qualtrics response IDs
  expect_false(data_check_pii_freetext(
    paste0("https://example.com/path/", 1:30, "/item?x=", 1:30))$problem)  # URLs
  expect_false(data_check_pii_freetext(
    paste0("C:/data/study/participant_", 1:30, "/trial_data.csv"))$problem) # file paths
})

test_that("data_check_pii_freetext leaves out prose that describes things, and paths with spaces (#648)", {
  # a code list's terms: long, varied, multi-word, but no one writes about themselves
  terms <- c("Coronary arteriosclerosis in patient with history of previous myocardial infarction",
             "Acute infarction of papillary muscle following surgery on the heart",
             "Dialysis therapy started by renal service after kidney failure",
             "Ulcer of skin due to type 2 diabetes mellitus of the left foot",
             "Congestive heart failure due to left ventricular systolic dysfunction",
             "Glaucoma suspect due to diabetes mellitus type 2 in both eyes")
  expect_false(data_check_pii_freetext(terms)$problem)
  # video paths whose folder names hold spaces (and "me")
  expect_false(data_check_pii_freetext(
    paste0("/Users/me/Dropbox/Road Hazards - Raw Videos/Final Set/clip_", 1:30, ".mp4"))$problem)
  # answers in the first person in one of ten values are enough
  ans <- c(terms[1:5], "The task was long", "Fine, nothing to add here at all",
           "It was a bit hard to focus on the long blocks of the task",
           "Too many questions about the same topic in the last part",
           "My neighbour Anna helped me set up the laptop for the study")
  ans[6:7] <- paste(ans[6:7], "and the screen was small for the pictures shown")
  r <- data_check_pii_freetext(ans)
  expect_true(r$problem)
  expect_match(r$message, "10% written in the first person")
})

test_that("long answers in a comment field that most people leave short are free text (#368)", {
  long <- c("My name is Jane and I live near the central station in Utrecht",
            "The second part was hard for me because my son was ill that week",
            "I did this on my phone and one of the pictures did not load for me",
            "Great study, thank you for letting me take part in this research",
            "It was not clear to me which button I had to press in the first block")
  short <- c(rep(c("no", "None", "n/a", "nope"), 10), "fun!", "too long", "good study")
  r <- data_check_pii_freetext(c(short, long))
  expect_true(r$problem)
  expect_match(r$message, "5 of 48 values are long", fixed = TRUE)
  # four are too few to tell
  expect_false(data_check_pii_freetext(c(short, long[1:4]))$problem)
  # the texts of an interface: short, with some long ones, few in the first person
  ui <- c("Save", "Save", "Cancel", "Print", "Delete", "Add a row", "New folder", "Settings",
          "The file could not be opened because it is in use by a program",
          "This action cannot be undone and removes all rows of the table",
          "Please contact us when the payment has not arrived within a week",
          "Select the columns that the report shows in the overview of sales",
          "The changes are saved when the window is closed by the reader")
  expect_false(data_check_pii_freetext(ui)$problem)
  # the same few sentences in every trial are stimuli, not answers
  expect_false(data_check_pii_freetext(c(rep("no", 100), rep(long, 20)))$problem)
  # file paths and web addresses among short values are no answers either
  expect_false(data_check_pii_freetext(
    c(rep("none", 40), paste0("C:/Users/lab/My Drive/Road Hazards/Final Set/clip ", 1:5, ".mp4")))$problem)
  # items of questionnaires, some in two scales: the shorter ones are sentences too
  items <- c("I feel others' emotions.", "I make a mess of things.", "I am the life of the party.",
             "I have a vivid imagination.", "I get upset easily.", "I feel blue.")
  long_items <- c("I sympathize with the feelings of other people.",
                  "I am not interested in the problems of others.",
                  "I have difficulty understanding abstract ideas.",
                  "I am not really interested in other people at all.",
                  "I keep in the background when I am at a party.")
  expect_false(data_check_pii_freetext(c(items, items[1:3], long_items))$problem)
  # the labels of a table of variables: short ones, but each occurs once
  expect_false(data_check_pii_freetext(c("Age", "Gender", "Country", "Condition", "Date",
                                         "Duration", long_items))$problem)
})

test_that("open answers are free text in more languages and alphabets, and with a curly apostrophe (#368)", {
  answers <- list(
    fr = c("J\u2019habite pr\u00e8s de la gare, donc le laboratoire \u00e9tait tout pr\u00e8s",
           "J\u2019ai trouv\u00e9 la deuxi\u00e8me t\u00e2che bien plus difficile que la premi\u00e8re"),
    es = c("Vivo cerca de la estaci\u00f3n con mi hermano y su hija peque\u00f1a",
           "La segunda parte fue dif\u00edcil para mi hermana, que tambi\u00e9n vino"),
    it = c("Abito vicino alla stazione e la strada mi \u00e8 sembrata molto corta",
           "La seconda parte mi sembrava molto pi\u00f9 difficile della prima"),
    pt = c("Eu vim com o meu irm\u00e3o, que tamb\u00e9m participou no estudo",
           "A minha irm\u00e3 ajudou com o computador durante a segunda parte"),
    sv = c("Jag bor n\u00e4ra stationen, s\u00e5 det var inte l\u00e5ngt till labbet",
           "Jag tyckte att den andra uppgiften var mycket sv\u00e5rare"),
    da = c("Jeg bor t\u00e6t p\u00e5 stationen, s\u00e5 der var ikke langt til laboratoriet",
           "Den anden opgave var sv\u00e6r, og jeg blev tr\u00e6t til sidst"),
    fi = c("Asun aseman l\u00e4hell\u00e4, joten matka oli minulle hyvin lyhyt",
           "Toinen teht\u00e4v\u00e4 oli minusta paljon vaikeampi kuin ensimm\u00e4inen"),
    pl = c("Mieszkam blisko dworca, a m\u00f3j brat te\u017c bra\u0142 udzia\u0142 w badaniu",
           "Drugie zadanie by\u0142o dla mnie du\u017co trudniejsze ni\u017c pierwsze"),
    tr = c("Bence ikinci b\u00f6l\u00fcm birincisinden \u00e7ok daha zordu",
           "Karde\u015fim de benim gibi bu ara\u015ft\u0131rmaya kat\u0131ld\u0131"),
    # "I live near the station, so it was not far for me", "The second task was
    # much harder for me than the first"
    ru = c("\u042f \u0436\u0438\u0432\u0443 \u0440\u044f\u0434\u043e\u043c \u0441 \u0432\u043e\u043a\u0437\u0430\u043b\u043e\u043c, \u043f\u043e\u044d\u0442\u043e\u043c\u0443 \u043c\u043d\u0435 \u0431\u044b\u043b\u043e \u043d\u0435\u0434\u0430\u043b\u0435\u043a\u043e",
           "\u0412\u0442\u043e\u0440\u043e\u0435 \u0437\u0430\u0434\u0430\u043d\u0438\u0435 \u0431\u044b\u043b\u043e \u0434\u043b\u044f \u043c\u0435\u043d\u044f \u0433\u043e\u0440\u0430\u0437\u0434\u043e \u0442\u0440\u0443\u0434\u043d\u0435\u0435 \u043f\u0435\u0440\u0432\u043e\u0433\u043e"),
    el = c("\u039c\u03ad\u03bd\u03c9 \u03ba\u03bf\u03bd\u03c4\u03ac \u03c3\u03c4\u03bf\u03bd \u03c3\u03c4\u03b1\u03b8\u03bc\u03cc \u03bc\u03b1\u03b6\u03af \u03bc\u03b5 \u03c4\u03bf\u03bd \u03b1\u03b4\u03b5\u03bb\u03c6\u03cc \u03bc\u03bf\u03c5",
           "\u0397 \u03b4\u03b5\u03cd\u03c4\u03b5\u03c1\u03b7 \u03ac\u03c3\u03ba\u03b7\u03c3\u03b7 \u03bc\u03bf\u03c5 \u03c6\u03ac\u03bd\u03b7\u03ba\u03b5 \u03c0\u03bf\u03bb\u03cd \u03b4\u03cd\u03c3\u03ba\u03bf\u03bb\u03b7"))
  for (l in names(answers)) {
    r <- data_check_pii_freetext(paste(rep(answers[[l]], 3), 1:6))
    expect_true(r$problem, info = l)
    expect_match(r$message, "100% written in the first person", info = l)
  }
  # abbreviations, miles and other words that look like one of the first person
  other <- c("Interview led by a nurse at the health centre of the town",
             "Oak woodland near the ranger station in the high mountains",
             "Edge of a stock pond west of the village, on private land",
             "Powder heated in a mixture of nitrogen and hydrogen for a day")
  for (term in c("Acute MI of the anterior wall following surgery on the heart",
                 "Law of the EU on the protection of the data of its citizens",
                 "Sandy wash 5 mi south of Ajo, on the west side of the highway",
                 "Rocky slope a few mi E of Portal, in the Chiricahua Mountains",
                 "Below the bridge at the river south of Smithfield, NC, US",
                 "Along the coast near the harbour of Portland, ME, on sand",
                 "Roadside near the campus in the north of Amherst, MA, on clay",
                 "Parking lot at the service road of I-91, north of the exit",
                 "Red phosphor Sr2Si5N8:Eu2+ made at a high temperature",
                 "Luminescence of glass with Eu ions at a low temperature",
                 "L'accident a eu lieu sur la route nationale au nord de la ville",
                 # initials, abbreviations, genes, cell lines and statistics
                 "Ashton JL, Argent L, Smith JEG, plasticity in cardiac nerves",
                 "Disease of the lower respiratory tract with fever, NOS",
                 "Trophoblast invasion measured in JEG-3 cell culture assays",
                 "Expression of Jag1 in the epithelial cells of the mouse lung",
                 "Heterogeneity between the trials was high, with I2 above 75%",
                 "Tube of the scanner set to 80 kV and 400 mA for all of them",
                 "Marine shale of the Late Cretaceous, dated to about 66 Ma",
                 "Lava field on the south coast of the island of Hawai'i, dry",
                 "Lava field on the south coast of the island of Hawai\u2019i, dry"))
    expect_false(data_check_pii_freetext(c(term, other))$problem, info = term)
  # "we" with a verb, with either apostrophe
  for (we in c("We've", "We\u2019ve"))
    expect_true(data_check_pii_freetext(c(paste(we, "done a study like this one before, some years ago"),
                                          other))$problem, info = we)
  # also where the locale knows only English letters
  withr::local_locale(c(LC_CTYPE = "C"))
  for (l in c("ru", "el"))
    expect_true(data_check_pii_freetext(paste(rep(answers[[l]], 3), 1:6))$problem, info = l)
})

# ── Demographic-column detection ──────────────────────────────────────────────

test_that("data_check_demographic detects age with name+value agreement", {
  expect_equal(data_check_demographic("age", c(23, 45, 31, 29, 55, 19, 67, 40)), "age")
  expect_equal(data_check_demographic("Age_years", 18:35), "age")
  expect_equal(data_check_demographic("participant_age", c(34, 29, 41)), "age")
  # A missing-data sentinel in an otherwise valid age column still counts.
  expect_equal(data_check_demographic("age", c(23, 45, 31, 29, 55, 19, 67, 999)), "age")
  # Name looks like age but values are out of human range (birth years) → NA.
  expect_true(is.na(data_check_demographic("age", c(1990, 1985, 2001, 1979, 1995, 2003))))
  # Name looks like age but values are text → NA.
  expect_true(is.na(data_check_demographic("age", c("young", "old", "middle", "young", "old"))))
})

test_that("data_check_demographic does not fire on age false-friend names", {
  # "age" is a substring of many unrelated column names; none must be flagged.
  for (nm in c("percentage", "page", "average_rt", "image_id", "coverage",
               "storage", "language", "damage", "usage", "agent"))
    expect_true(is.na(data_check_demographic(nm, c(10, 20, 30, 40, 50))),
                info = nm)
})

test_that("data_check_demographic detects gender/sex from words or coding", {
  expect_equal(data_check_demographic("gender",
    c("Male", "Female", "Female", "Male", "Non-binary")), "gender")
  expect_equal(data_check_demographic("sex", c(1, 2, 1, 2, 1, 2)), "gender")
  expect_equal(data_check_demographic("Geslacht", c("man", "vrouw", "man")), "gender")
  # Name matches but values are unrelated categories → NA.
  expect_true(is.na(data_check_demographic("gender",
    c("apple", "banana", "cherry", "kiwi", "melon"))))
  # A 1/2 condition code must NOT be read as gender (name does not match).
  expect_true(is.na(data_check_demographic("condition", c(1, 2, 1, 2, 1, 2))))
})

test_that("data_check_demographic detects race/ethnicity categories", {
  expect_equal(data_check_demographic("race",
    c("White", "Black", "Asian", "Hispanic", "Other")), "race")
  expect_equal(data_check_demographic("ethnicity", c("Hispanic", "Non-Hispanic")), "race")
  expect_equal(data_check_demographic("race_ethnicity", c(1, 2, 3, 4, 5)), "race")
  # Long free text under a race-like name is not a race category → NA.
  expect_true(is.na(data_check_demographic("race",
    rep(paste(rep("word", 30), collapse = " "), 5))))
})

test_that("data_check_demographic handles empty / NA names", {
  expect_true(is.na(data_check_demographic("", c(1, 2, 3))))
  expect_true(is.na(data_check_demographic(NA_character_, c(1, 2, 3))))
  expect_true(is.na(data_check_demographic(character(0), c(1, 2, 3))))
})

test_that("data_check tags demographic columns in its table", {
  llm_use(FALSE)
  d <- file.path(tempdir(), "demo_repo"); unlink(d, recursive = TRUE)
  dir.create(file.path(d, "data"), recursive = TRUE)
  utils::write.csv(
    data.frame(
      id     = 1:20,
      age    = sample(18:65, 20, TRUE),
      gender = sample(c("Male", "Female"), 20, TRUE),
      race   = sample(c("White", "Black", "Asian", "Other"), 20, TRUE),
      score  = rnorm(20)),
    file.path(d, "data", "study.csv"), row.names = FALSE)

  mo <- module_run(test_paper("x"), "data_check",
                   local_path = d, local_only = TRUE)
  expect_true(all(c("representation", "measurement_level", "concept", "role")
                  %in% names(mo$table)))
  sem <- setNames(mo$table$concept, mo$table$column_name)
  expect_equal(unname(sem["age"]), "age")
  expect_equal(unname(sem["gender"]), "gender")
  expect_equal(unname(sem["race"]), "race")
  expect_true(is.na(sem[["score"]]))
  # Orthogonal facets: age is a ratio-level numeric measure in years.
  arow <- mo$table[mo$table$column_name == "age", ]
  expect_equal(arow$representation, "numeric")
  expect_equal(arow$measurement_level, "ratio")
  expect_equal(arow$unit, "years")
  # id column → identifier role, id concept.
  irow <- mo$table[mo$table$column_name == "id", ]
  expect_equal(irow$role, "identifier")
})

test_that(".data_source_keys", {
  expect_true(is.function(metacheck:::.data_source_keys))
  expect_error(.data_source_keys(bad_arg))

  # unique names stay names
  expect_equal(.data_source_keys(c("a.csv", "b.csv"), c("x/a.csv", "y/b.csv")),
               c("a.csv", "b.csv"))
  # a repeated name becomes the path, for every file that has it
  expect_equal(.data_source_keys(c("log.csv", "log.csv", "b.csv"),
                                 c("s1/log.csv", "s2/log.csv", "b.csv")),
               c("s1/log.csv", "s2/log.csv", "b.csv"))
  # Windows separators become "/"
  expect_equal(.data_source_keys(c("log.csv", "log.csv"), c("s1\\log.csv", "s2\\log.csv")),
               c("s1/log.csv", "s2/log.csv"))
  # the same path in two repositories gets the repository in front
  expect_equal(.data_source_keys(c("d.csv", "d.csv"), c("data/d.csv", "data/d.csv"),
                                 c("repo1", "repo2")),
               c("repo1: data/d.csv", "repo2: data/d.csv"))
  # without paths or repositories, still unique
  expect_equal(.data_source_keys(c("d.csv", "d.csv")), c("d.csv", "d.csv #1"))
  expect_equal(.data_source_keys(character(0)), character(0))
})

test_that("a table with column names but no rows is set aside without describing its columns (#756)", {
  llm_use(FALSE)
  d <- withr::local_tempdir()
  # a jsPsych result file read as a table: one column per field, no rows
  writeLines(paste(sprintf("trial_%d", 1:2000), collapse = ","), file.path(d, "empty.csv"))
  utils::write.csv(data.frame(x = 1:20, y = 20:1), file.path(d, "full.csv"), row.names = FALSE)

  mo <- module_run(test_paper("x"), "data_check", local_path = d, local_only = TRUE)
  st <- mo$structure
  expect_false(st$tabular_usable[st$file_name == "empty.csv"])
  expect_equal(st$non_tabular_reason[st$file_name == "empty.csv"],
               "the file has no data rows or columns")
  expect_true(st$tabular_usable[st$file_name == "full.csv"])
  expect_equal(unique(mo$table$source_file), "full.csv")
})

test_that("data_check reads every file when several share a name", {
  llm_use(FALSE)
  d <- withr::local_tempdir()
  dir.create(file.path(d, "scan1"))
  dir.create(file.path(d, "scan2"))
  utils::write.csv(data.frame(t = 1:20, v = round(rnorm(20), 3)),
                   file.path(d, "scan1", "log.csv"), row.names = FALSE)
  utils::write.csv(data.frame(t = 1:20, email = sprintf("p%d@example.com", 1:20)),
                   file.path(d, "scan2", "log.csv"), row.names = FALSE)
  utils::write.csv(data.frame(x = 1:20, y = 20:1),
                   file.path(d, "summary.csv"), row.names = FALSE)

  mo <- module_run(test_paper("x"), "data_check", local_path = d, local_only = TRUE)
  # both log.csv files are read, under their paths; a unique name stays a name
  expect_setequal(names(mo$previews), c("scan1/log.csv", "scan2/log.csv", "summary.csv"))
  expect_setequal(unique(mo$table$source_file), c("scan1/log.csv", "scan2/log.csv", "summary.csv"))
  expect_equal(mo$table$column_name[mo$table$source_file == "scan2/log.csv"], c("t", "email"))
  # the personal data in the second log.csv is found
  pii <- mo$findings[mo$findings$check == "Personal info (values)", ]
  expect_equal(unique(pii$source_file), "scan2/log.csv")
  # the file table carries the same name
  st <- mo$structure
  expect_equal(st$source_file[st$file_path == "scan1/log.csv"], "scan1/log.csv")
  expect_equal(st$source_file[st$file_name == "summary.csv"], "summary.csv")

  # codebook_check finds each table under the same name
  cb <- module_run(mo, "codebook_check")
  expect_setequal(unique(cb$table$source_file), c("scan1/log.csv", "scan2/log.csv", "summary.csv"))
})

# ── Qualtrics detection ───────────────────────────────────────────────────────

test_that("data_check_is_qualtrics fires on the metadata column set", {
  q <- data.frame(
    StartDate = "2021-01-01", EndDate = "2021-01-01", Progress = 100,
    `Duration (in seconds)` = 300, Finished = 1, ResponseId = "R_abc123de",
    Q1 = 3, check.names = FALSE)
  expect_true(data_check_is_qualtrics(q))
  # An ordinary data frame that merely has a StartDate must NOT be flagged.
  expect_false(data_check_is_qualtrics(
    data.frame(id = 1:3, StartDate = c("a", "b", "c"), score = 1:3)))
  expect_false(data_check_is_qualtrics(data.frame(a = 1:3, b = 4:6)))
})

test_that("data_strip_qualtrics_header strips both rows on a long survey", {
  # Regression: the question-text row used to be recognised by the FRACTION of
  # cells matching a Qualtrics metadata label. Qualtrics writes a fixed set of
  # metadata columns however long the questionnaire is, so on a real survey that
  # fraction is tiny (measured: 13 matches in 139 columns = 0.09) and the row was
  # not recognised. Stripping then stopped at row 1 and never reached the
  # `ImportId` row behind it, leaving both junk rows in the data — which made
  # every rating column a character vector of question text.
  meta <- c("StartDate", "EndDate", "Progress", "Duration (in seconds)",
            "Finished", "RecordedDate", "ResponseId")
  items <- paste0("q_", 1:60)                     # a long questionnaire
  nm <- c(meta, items)

  question_row <- c("Start Date", "End Date", "Progress", "Duration (in seconds)",
                    "Finished", "Recorded Date", "Response ID",
                    paste("Question text for item", 1:60))
  import_row <- sprintf('{"ImportId":"%s"}', nm)
  data_rows <- lapply(seq_along(nm), function(i)
    if (i <= length(meta)) rep("x", 3) else as.character(sample(1:7, 3, TRUE)))

  q <- as.data.frame(rbind(question_row, import_row,
                           do.call(cbind, data_rows)),
                     stringsAsFactors = FALSE)
  names(q) <- nm

  expect_true(data_check_is_qualtrics(q))
  stripped <- data_strip_qualtrics_header(q)
  expect_equal(nrow(stripped), nrow(q) - 2L)
  # The item columns are numeric again once the two text rows are gone.
  expect_true(is.numeric(stripped[["q_1"]]))
})

test_that("data_check_is_qualtrics corroborates a thin export via ResponseId", {
  # Only two metadata names, but ResponseId values are Qualtrics response ids.
  q <- data.frame(
    StartDate = rep("2021-01-01 10:00:00", 3), Progress = c(100, 100, 50),
    ResponseId = c("R_abc123de", "R_xyz789gh", "R_qwe456rt"),
    Q1 = 1:3, check.names = FALSE)
  expect_true(data_check_is_qualtrics(q))
})

test_that("data_strip_qualtrics_header removes header rows and re-types", {
  df <- data.frame(
    Progress = c("Progress", '{"ImportId":"progress"}', "100", "100"),
    `Duration (in seconds)` = c("Duration (in seconds)",
                                '{"ImportId":"duration"}', "300", "120"),
    ResponseId = c("Response ID", '{"ImportId":"_recordId"}',
                   "R_abc", "R_xyz"),
    check.names = FALSE, stringsAsFactors = FALSE)
  out <- data_strip_qualtrics_header(df)
  expect_equal(nrow(out), 2)
  expect_true(is.numeric(out[["Duration (in seconds)"]]))
  expect_equal(out[["Duration (in seconds)"]], c(300, 120))
  expect_true(is.character(out$ResponseId))  # not numeric, left as text
})

test_that("data_check tags Qualtrics metadata columns in its table", {
  llm_use(FALSE)
  d <- file.path(tempdir(), "q_tag_repo"); unlink(d, recursive = TRUE)
  dir.create(file.path(d, "data"), recursive = TRUE)
  qf <- file.path(d, "data", "survey.csv")
  q <- function(...) paste0('"', c(...), '"', collapse = ",")
  writeLines(c(
    q("StartDate", "Status", "Progress", "Duration (in seconds)", "Finished",
      "ResponseId", "Q1"),
    q("Start Date", "Response Type", "Progress", "Duration (in seconds)",
      "Finished", "Response ID", "How happy?"),
    q('{"ImportId":"startDate"}', '{"ImportId":"status"}',
      '{"ImportId":"progress"}', '{"ImportId":"duration"}',
      '{"ImportId":"finished"}', '{"ImportId":"_recordId"}',
      '{"ImportId":"QID1"}'),
    vapply(1:20, function(i) q(sprintf("2021-05-%02d 10:00:00", i), 0, 100,
      sample(200:900, 1), 1, sprintf("R_abc%05d", i), sample(1:5, 1)),
      character(1))), qf)

  mo <- module_run(test_paper("x"), "data_check",
                   local_path = d, local_only = TRUE)
  sem <- setNames(mo$table$concept, mo$table$column_name)
  expect_equal(unname(sem["Duration (in seconds)"]), "qualtrics_duration")
  expect_equal(unname(sem["Status"]), "qualtrics_status")
  expect_equal(unname(sem["Finished"]), "qualtrics_finished")
  # The substantive question column is not a Qualtrics metadata concept (a 1-5
  # rating column is recognised as a likert item by its values, not qualtrics_*).
  expect_false(grepl("^qualtrics_", sem[["Q1"]] %||% ""))
})

# ── .RData sharing recommendation ─────────────────────────────────────────────

test_that("data_check recommends sharing data when an .RData holds no data", {
  skip_if_not_installed("processx")
  llm_use(FALSE)
  d <- file.path(tempdir(), "rdata_repo"); unlink(d, recursive = TRUE)
  dir.create(file.path(d, "data"), recursive = TRUE)
  # A model-only workspace (no data frame) -> should be flagged.
  a_model <- lm(mpg ~ cyl, mtcars)
  save(a_model, file = file.path(d, "data", "analysis_workspace.RData"))
  # A real CSV so the repo has readable data too.
  utils::write.csv(data.frame(id = 1:5, x = rnorm(5)),
                   file.path(d, "data", "study.csv"), row.names = FALSE)

  mo <- module_run(test_paper("x"), "data_check",
                   local_path = d, local_only = TRUE)
  st <- paste(mo$summary_text, collapse = "\n")
  expect_match(st, "R workspace file")
  expect_match(st, "analysis_workspace.RData")
})

test_that("data_check says nothing about what an R file that could not be opened holds", {
  llm_use(FALSE)
  d <- withr::local_tempdir()
  dir.create(file.path(d, "data"))
  # a damaged file, and one whose object needs a package that is not installed
  writeLines("this is not an R file", file.path(d, "data", "damaged.RData"))
  methods::setClass("Thing", representation(x = "numeric"), where = environment())
  thing <- methods::new("Thing", x = 1)
  cl <- class(thing); attr(cl, "package") <- "notapkgxyz"; class(thing) <- cl
  save(thing, file = file.path(d, "data", "thing.RData"))
  utils::write.csv(data.frame(id = 1:5, x = c(2, 4, 3, 5, 1)), file.path(d, "data", "study.csv"), row.names = FALSE)

  mo <- suppressWarnings(module_run(test_paper("x"), "data_check", local_path = d, local_only = TRUE))
  st <- paste(mo$summary_text, collapse = "\n")
  expect_false(grepl("R workspace file", st))
  expect_match(st, "1 R file could not be checked")
  expect_warning(expect_null(.read_rdata_isolated(file.path(d, "data", "damaged.RData"))),
                 "Could not read damaged.RData", fixed = TRUE)
})

test_that("without a readable table, data_check still names an .rds file made with save() and the failed downloads", {
  llm_use(FALSE)
  d <- withr::local_tempdir()
  model <- lm(mpg ~ wt, mtcars)
  save(model, file = file.path(d, "model.rds"))
  mo <- module_run(test_paper("x"), "data_check", local_path = d, local_only = TRUE)
  expect_match(mo$summary_text, "readable tabular data", fixed = TRUE)
  expect_equal(mo$findings$check, "R workspace named .rds")
  expect_match(mo$summary_text, "readRDS()", fixed = TRUE)
  expect_true(all(c("download_failed", "download_oversize") %in% names(mo)))
})

test_that("data_check does not flag an .RData that holds a data frame", {
  skip_if_not_installed("processx")
  llm_use(FALSE)
  d <- file.path(tempdir(), "rdata_ok"); unlink(d, recursive = TRUE)
  dir.create(file.path(d, "data"), recursive = TRUE)
  study_data <- data.frame(id = 1:5, score = rnorm(5))
  save(study_data, file = file.path(d, "data", "clean_data.RData"))

  mo <- module_run(test_paper("x"), "data_check",
                   local_path = d, local_only = TRUE)
  expect_false(grepl("R workspace file", paste(mo$summary_text, collapse = "\n")))
})

test_that("data_check reports R files whose table lies inside an object or that need a missing package (#826, #843)", {
  llm_use(FALSE)
  d <- withr::local_tempdir()
  dir.create(file.path(d, "data"))
  env <- new.env()
  methods::setClass("Thing", representation(x = "numeric"), where = env)
  methods::setClass("Holder", representation(samples = "ANY"), where = env)
  fake <- function(obj) {
    cl <- class(obj)
    attr(cl, "package") <- "notapkgxyz"
    class(obj) <- cl
    obj
  }
  saveRDS(fake(methods::new("Thing", x = 1)), file.path(d, "data", "thing.rds"))
  saveRDS(fake(methods::new("Holder", samples = data.frame(id = 1:4, age = c(20, 31, 45, 28)))),
          file.path(d, "data", "holder.rds"))
  saveRDS(lm(mpg ~ wt, mtcars), file.path(d, "data", "model.rds"))
  utils::write.csv(data.frame(id = 1:5, x = c(2, 4, 3, 5, 1)),
                   file.path(d, "data", "study.csv"), row.names = FALSE)

  mo <- module_run(test_paper("x"), "data_check", local_path = d, local_only = TRUE)
  # the table inside the object was read
  expect_true("holder.rds" %in% mo$table$source_file)
  expect_setequal(mo$table$column_name[mo$table$source_file == "holder.rds"], c("id", "age"))
  f <- mo$findings[is.na(mo$findings$column), ]
  expect_equal(f$check[f$source_file == "holder.rds"], "Table inside an R object")
  expect_match(f$detail[f$source_file == "holder.rds"], "`@samples`", fixed = TRUE)
  expect_match(f$detail[f$source_file == "holder.rds"], "notapkgxyz, which was not installed")
  expect_equal(f$check[f$source_file == "thing.rds"], "File needs an R package")
  # a saved model gets the sharing recommendation, not a finding
  expect_false("model.rds" %in% f$source_file)
  st <- paste(mo$summary_text, collapse = "\n")
  expect_match(st, "R workspace file")
  expect_match(st, "model.rds")
  expect_match(st, "1 R file could not be checked")
  expect_match(st, "1 R file holds an R object, not a table")
  expect_equal(mo$traffic_light, "yellow")
  # why the two files gave no columns, for the RO-Crate (metacheck:notRead)
  why <- stats::setNames(mo$structure$not_read_reason, mo$structure$file_name)
  expect_match(why[["thing.rds"]], "^it holds an object of class Thing from the R package notapkgxyz, which was not installed")
  expect_equal(why[["model.rds"]], "it holds no table, only an object of class lm")
  expect_true(is.na(why[["holder.rds"]]))
  expect_true(is.na(why[["study.csv"]]))
})

# ── Careless responding ───────────────────────────────────────────────────────

# Build a survey fixture: `n_ok` varied respondents on a Likert scale, plus a
# straightliner (same answer throughout) and an alternating responder, with an
# id column. `seed` keeps the varied respondents reproducible.
make_careless_survey <- function(prefix = "panas", n_items = 10, n_ok = 50,
                                 levels = 2:4, seed = 1) {
  set.seed(seed)
  items <- as.data.frame(matrix(sample(levels, n_ok * n_items, replace = TRUE),
                                nrow = n_ok))
  names(items) <- paste0(prefix, "_", seq_len(n_items))
  straight <- as.data.frame(matrix(rep(median(levels), n_items), nrow = 1))
  alternating <- as.data.frame(matrix(rep(range(levels), length.out = n_items),
                                      nrow = 1))
  names(straight) <- names(alternating) <- names(items)
  items <- rbind(items, straight, alternating)
  cbind(participant_id = seq_len(n_ok + 2), items)
}

test_that("data_check flags a straightliner but not an alternating responder", {
  skip_if_not_installed("careless")
  llm_use(FALSE)
  d <- file.path(tempdir(), "dc_careless"); unlink(d, recursive = TRUE)
  dir.create(file.path(d, "data"), recursive = TRUE)
  utils::write.csv(make_careless_survey(), file.path(d, "data", "survey.csv"),
                   row.names = FALSE)

  mo <- module_run(test_paper("x"), "data_check",
                   local_path = d, local_only = TRUE, careless = TRUE)
  expect_true("careless" %in% names(mo))
  expect_equal(anyDuplicated(mo$careless$respondent), 0L)

  # The straightliner (id 51) answered identically on all 10 items.
  hit <- mo$careless[mo$careless$respondent == "51", ]
  expect_equal(nrow(hit), 1L)
  expect_equal(hit$max_longstring, 10)
  # The threshold text states the run and the cut it crossed.
  expect_match(hit$threshold, "same answer 10 times in a row")

  # The alternating responder (id 52) has high response variability. High IRV
  # is NOT a flag: it cannot be told apart from an engaged respondent using the
  # whole scale, so only straightlining flags anyone.
  expect_false("52" %in% mo$careless$respondent)
  expect_true(all(mo$careless$reasons == "straightlining"))
})

test_that("data_check screens for careless responding only with careless = TRUE", {
  skip_if_not_installed("careless")
  llm_use(FALSE)
  d <- withr::local_tempdir()
  dir.create(file.path(d, "data"))
  utils::write.csv(make_careless_survey(), file.path(d, "data", "survey.csv"), row.names = FALSE)
  mo <- module_run(test_paper("x"), "data_check", local_path = d, local_only = TRUE)
  expect_equal(nrow(mo$careless), 0)
  expect_false(any(grepl("careless", mo$report, ignore.case = TRUE)))
  on <- module_run(test_paper("x"), "data_check", local_path = d, local_only = TRUE, careless = TRUE)
  expect_true("51" %in% on$careless$respondent)
  expect_true(any(grepl("Careless Responding", on$report)))
})

test_that("data_check does not screen scale blocks below the item minimum", {
  skip_if_not_installed("careless")
  llm_use(FALSE)
  # A 3-item block: identical answers there are ordinary (on 3 items with few
  # levels it happens by chance to a sizeable share of honest respondents), so
  # the block must not be screened at all. Every respondent here straightlines.
  d <- file.path(tempdir(), "dc_shortblock"); unlink(d, recursive = TRUE)
  dir.create(file.path(d, "data"), recursive = TRUE)
  flat <- data.frame(participant_id = 1:40,
                     q_1 = rep(3L, 40), q_2 = rep(3L, 40), q_3 = rep(3L, 40))
  utils::write.csv(flat, file.path(d, "data", "survey.csv"), row.names = FALSE)

  mo <- module_run(test_paper("x"), "data_check",
                   local_path = d, local_only = TRUE, careless = TRUE)
  expect_equal(nrow(mo$careless), 0)
})

test_that("data_check reports the same respondent id in two files as two respondents (#480)", {
  skip_if_not_installed("careless")
  llm_use(FALSE)
  # Respondent 51 straightlines in both studies, but these are two different
  # people: ids are only unique within their own file.
  d <- withr::local_tempdir()
  dir.create(file.path(d, "data"))
  utils::write.csv(make_careless_survey(seed = 1), file.path(d, "data", "study2.csv"),
                   row.names = FALSE)
  utils::write.csv(make_careless_survey(seed = 2), file.path(d, "data", "study4.csv"),
                   row.names = FALSE)

  mo <- module_run(test_paper("x"), "data_check", local_path = d, local_only = TRUE, careless = TRUE)
  hit <- mo$careless[mo$careless$respondent == "51", ]
  expect_equal(nrow(hit), 2L)
  expect_setequal(hit$source_file, c("study2.csv", "study4.csv"))
  expect_true(all(hit$n_blocks_flagged == 1L))
})

test_that("a file whose scale blocks are all below the item minimum is not counted as screened (#480)", {
  skip_if_not_installed("careless")
  llm_use(FALSE)
  # Six columns (enough for the old per-FILE check) but the only scale block
  # has 3 items, which can never flag anyone.
  d <- withr::local_tempdir()
  dir.create(file.path(d, "data"))
  set.seed(3)
  df <- data.frame(participant_id = 1:40,
                   q_1 = sample(1:5, 40, TRUE), q_2 = sample(1:5, 40, TRUE),
                   q_3 = sample(1:5, 40, TRUE),
                   age = sample(18:60, 40, TRUE), rt = round(rnorm(40, 600, 80)))
  utils::write.csv(df, file.path(d, "data", "survey.csv"), row.names = FALSE)

  mo <- module_run(test_paper("x"), "data_check", local_path = d, local_only = TRUE, careless = TRUE)
  expect_equal(nrow(mo$careless), 0)
  report <- paste(unlist(mo$report), collapse = "\n")
  expect_false(grepl("in the 1 file that could be screened", report, fixed = TRUE))
})

test_that("data_check names straightliners without an id by their row number (#758)", {
  skip_if_not_installed("careless")
  llm_use(FALSE)
  # Every straightliner has a missing id: grouping by id left them out, and
  # data_check stopped ("invalid argument to unary operator"). Rows 51 and 53
  # give the same answers, but are two people.
  d <- withr::local_tempdir()
  dir.create(file.path(d, "data"))
  df <- make_careless_survey()
  df <- rbind(df, df[51, ])
  df$participant_id[c(51, 53)] <- NA
  utils::write.csv(df, file.path(d, "data", "survey.csv"), row.names = FALSE)

  mo <- module_run(test_paper("x"), "data_check", local_path = d, local_only = TRUE, careless = TRUE)
  expect_setequal(mo$careless$respondent, c("row 51", "row 53"))
  expect_true(all(mo$careless$max_longstring == 10))
})

# Space-separated .csv files (#479, #480) ----

test_that(".csv_is_space_separated recognises a space-separated table only", {
  d <- withr::local_tempdir()
  w <- function(name, lines) { p <- file.path(d, name); writeLines(lines, p); p }
  set.seed(1)
  sp <- c("subject congruent incongruent",
          sprintf("%d %.2f %.2f", 1:10, rnorm(10, 600, 50), rnorm(10, 680, 50)))
  expect_true(.csv_is_space_separated(w("space.csv", sp)))
  # comma-separated, a one-column file of phrases, text-only columns,
  # uneven rows, a single line: never flagged
  expect_false(.csv_is_space_separated(w("comma.csv", gsub(" ", ",", sp))))
  expect_false(.csv_is_space_separated(w("words.csv", c("word", "red house", "blue car", "green tree"))))
  expect_false(.csv_is_space_separated(w("text.csv", c("a b c", "x y z", "p q r"))))
  expect_false(.csv_is_space_separated(w("uneven.csv", c("a b c", "1 2 3", "4 5"))))
  expect_false(.csv_is_space_separated(w("one.csv", "a b c")))
  expect_false(.csv_is_space_separated(file.path(d, "missing.csv")))
})

test_that("data_check warns about a space-separated .csv and turns the light yellow", {
  llm_use(FALSE)
  d <- withr::local_tempdir()
  dir.create(file.path(d, "data"))
  set.seed(1)
  writeLines(c("subject congruent incongruent",
               sprintf("%d %.2f %.2f", 1:20, rnorm(20, 600, 50), rnorm(20, 680, 50))),
             file.path(d, "data", "stroop.csv"))

  mo <- module_run(test_paper("x"), "data_check", local_path = d, local_only = TRUE)
  expect_equal(mo$traffic_light, "yellow")
  expect_true("Space-separated .csv" %in% mo$findings$check)
  expect_match(mo$summary_text, "separated by spaces instead of commas", fixed = TRUE)
})

test_that("data_check reports careless coverage limits when nothing is flagged", {
  skip_if_not_installed("careless")
  llm_use(FALSE)
  # A screenable survey in which nobody straightlines: the report must still
  # say what the check cannot see, so a clean result is not read as an
  # all-clear for the whole dataset.
  d <- file.path(tempdir(), "dc_clean"); unlink(d, recursive = TRUE)
  dir.create(file.path(d, "data"), recursive = TRUE)
  set.seed(7)
  items <- as.data.frame(matrix(sample(1:5, 40 * 10, replace = TRUE), nrow = 40))
  names(items) <- paste0("panas_", 1:10)
  # Guarantee no run reaches the 8-of-10 cut.
  items[] <- lapply(items, function(x) x)
  items$panas_1 <- rep(c(1L, 5L), length.out = 40)
  utils::write.csv(cbind(participant_id = 1:40, items),
                   file.path(d, "data", "survey.csv"), row.names = FALSE)

  mo <- module_run(test_paper("x"), "data_check",
                   local_path = d, local_only = TRUE, careless = TRUE)
  rp <- paste(mo$report, collapse = "\n")
  expect_true(grepl("#### Careless Responding", rp, fixed = TRUE))
  expect_match(rp, "What this does not cover")
  expect_match(rp, "not evidence that a dataset is free of careless responding")
})

test_that("a person whose answers are repeated on several rows is flagged once (#648)", {
  skip_if_not_installed("careless")
  llm_use(FALSE)
  d <- withr::local_tempdir()
  dir.create(file.path(d, "data"))
  set.seed(8)
  items <- as.data.frame(matrix(sample(1:5, 40 * 10, replace = TRUE), nrow = 40))
  names(items) <- paste0("panas_", 1:10)
  items$panas_1 <- rep(c(1L, 5L), length.out = 40)
  items[1, ] <- 3L                          # participant 1 straightlines
  survey <- cbind(participant_id = 1:40, items)
  # a log with 20 trial rows per person, each repeating the questionnaire
  log <- survey[rep(seq_len(40), each = 20), ]
  log$trial <- rep(1:20, 40)
  utils::write.csv(log, file.path(d, "data", "log.csv"), row.names = FALSE)
  mo <- module_run(test_paper("x"), "data_check", local_path = d, local_only = TRUE, careless = TRUE)
  expect_equal(mo$careless$respondent, "1")
  expect_equal(mo$careless$n_blocks_flagged, 1L)
})

test_that("careless scale blocks split by variable-name prefix", {
  skip_if_not_installed("careless")
  llm_use(FALSE)
  d <- file.path(tempdir(), "dc_two_scales"); unlink(d, recursive = TRUE)
  dir.create(file.path(d, "data"), recursive = TRUE)
  # Two adjacent scales on the same 1-5 metric: panas_1..8 then rse_1..6. They
  # must be detected as TWO blocks, not merged, because the prefix changes.
  s1 <- make_careless_survey("panas", n_items = 8, n_ok = 40, levels = 1:5, seed = 2)
  s2 <- make_careless_survey("rse",   n_items = 6, n_ok = 40, levels = 1:5, seed = 3)
  wide <- cbind(s1, s2[, -1, drop = FALSE])  # drop duplicate id from s2
  utils::write.csv(wide, file.path(d, "data", "survey.csv"), row.names = FALSE)

  mo <- module_run(test_paper("x"), "data_check",
                   local_path = d, local_only = TRUE, careless = TRUE)
  scales <- unique(unlist(strsplit(mo$careless$scales, "; ")))
  expect_true(any(grepl("^panas", scales)))
  expect_true(any(grepl("^rse", scales)))
})

test_that("data_check does not run careless without an id or a scale block", {
  skip_if_not_installed("careless")
  llm_use(FALSE)
  # A survey block but NO identifier column: careless is not actionable, skipped.
  d <- file.path(tempdir(), "dc_noid"); unlink(d, recursive = TRUE)
  dir.create(file.path(d, "data"), recursive = TRUE)
  s <- make_careless_survey()[, -1, drop = FALSE]   # drop participant_id
  utils::write.csv(s, file.path(d, "data", "survey.csv"), row.names = FALSE)
  mo <- module_run(test_paper("x"), "data_check",
                   local_path = d, local_only = TRUE, careless = TRUE)
  expect_equal(nrow(mo$careless), 0)

  # Non-survey data (no Likert block): careless produces nothing either.
  d2 <- file.path(tempdir(), "dc_nonsurvey"); unlink(d2, recursive = TRUE)
  dir.create(file.path(d2, "data"), recursive = TRUE)
  utils::write.csv(data.frame(id = 1:40, rt = rnorm(40, 500, 50),
                              age = sample(18:65, 40, replace = TRUE)),
                   file.path(d2, "data", "d.csv"), row.names = FALSE)
  mo2 <- module_run(test_paper("x"), "data_check",
                    local_path = d2, local_only = TRUE, careless = TRUE)
  expect_equal(nrow(mo2$careless), 0)
})

# ── Spreadsheet formatting checks (merged from the former spreadsheet_check) ──
# Flags non-machine-readable spreadsheet formatting (colour coding, merged
# cells, empty rows, empty/unnamed columns) as part of data_check. Runs offline
# against fixture files built in tempdir(); no network, no LLM. Requires
# openxlsx to build the .xlsx fixtures.
#
# Ported from the former data_validate module tests. The findings frame moved
# from that module's `table` to data_check's `findings`; `table` now holds the
# per-column table, so file/sheet-level findings are read from `findings`.

# Build a repository fixture with one "messy" and one "clean" Excel file.
make_excel_repo <- function() {
  d <- file.path(tempdir(), paste0("xl_fix_", as.integer(runif(1, 1, 1e6))))
  dir.create(file.path(d, "data"), recursive = TRUE, showWarnings = FALSE)

  # Messy workbook: colour-coded cells, a merged range, an all-empty column.
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "Data")
  df <- data.frame(id = 1:4, grp = c("a", "b", "a", "b"),
                   empty = rep(NA, 4), val = c(10, 20, 30, 40))
  openxlsx::writeData(wb, "Data", df)
  openxlsx::addStyle(wb, "Data", openxlsx::createStyle(fgFill = "#FFCC00"),
                     rows = 2, cols = 4)
  openxlsx::addStyle(wb, "Data", openxlsx::createStyle(fgFill = "#00CCFF"),
                     rows = 3, cols = 4)
  openxlsx::mergeCells(wb, "Data", cols = 1:2, rows = 7)
  openxlsx::saveWorkbook(wb, file.path(d, "data", "messy.xlsx"), overwrite = TRUE)

  # Clean workbook: a plain rectangular table.
  openxlsx::write.xlsx(data.frame(id = 1:3, score = c(1.1, 2.2, 3.3)),
                       file.path(d, "data", "clean.xlsx"))
  d
}

test_that("data_check flags spreadsheet colour, merges and empty columns", {
  skip_if_not_installed("openxlsx")
  llm_use(FALSE)
  d <- make_excel_repo()
  mo <- module_run(test_paper("x"), "data_check",
                   local_path = d, local_only = TRUE)

  expect_equal(mo$traffic_light, "yellow")
  st <- mo$summary_table
  expect_equal(st$spreadsheet_file_n, 2)
  expect_equal(st$spreadsheet_flagged_file_n, 1)   # only messy.xlsx has issues

  # The findings table names each issue type for the messy file, with
  # column = NA (these are file/sheet-level, not column-level, findings).
  sheet_finds <- mo$findings[is.na(mo$findings$column), ]
  expect_true(any(grepl("Colour", sheet_finds$check)))
  expect_true(any(grepl("Merged", sheet_finds$check)))
  expect_true(any(grepl("Empty or unnamed", sheet_finds$check)))
  # Scope is always reported.
  expect_true(any(grepl("examined 2 spreadsheet files", mo$report)))
})

test_that("data_check spreadsheet checks are clean when Excel files are clean", {
  skip_if_not_installed("openxlsx")
  llm_use(FALSE)
  d <- file.path(tempdir(), paste0("xl_clean_", as.integer(runif(1, 1, 1e6))))
  dir.create(file.path(d, "data"), recursive = TRUE, showWarnings = FALSE)
  openxlsx::write.xlsx(data.frame(id = 1:3, score = c(1.1, 2.2, 3.3)),
                       file.path(d, "data", "clean.xlsx"))

  mo <- module_run(test_paper("x"), "data_check",
                   local_path = d, local_only = TRUE)
  expect_equal(mo$summary_table$spreadsheet_file_n, 1)
  expect_equal(mo$summary_table$spreadsheet_flagged_file_n, 0)
  expect_false(any(grepl("Colour|Merged|Empty",
                         mo$findings$check[is.na(mo$findings$column)])))
})

test_that("data_check reports a spreadsheet finding under the name of its own sheet", {
  skip_if_not_installed("writexl")
  llm_use(FALSE)
  # twelve sheets, only s02 has an empty row inside the data. The sheet files
  # were sorted as text (sheet1, sheet10, sheet11, sheet12, sheet2, ...), so
  # the finding was reported for s05.
  d <- withr::local_tempdir()
  dir.create(file.path(d, "data"))
  sh <- lapply(1:12, function(i) data.frame(id = 1:4, score = c(2, 4, 6, 8) + i))
  names(sh) <- sprintf("s%02d", 1:12)
  sh$s02 <- data.frame(id = c(1, 2, NA, 4), score = c(3, 5, NA, 9))
  writexl::write_xlsx(sh, file.path(d, "data", "twelve.xlsx"))

  mo <- module_run(test_paper("x"), "data_check", local_path = d, local_only = TRUE)
  rows <- mo$findings[is.na(mo$findings$column) & mo$findings$check == "Empty rows", ]
  expect_equal(rows$label, "s02")
})

test_that("data_check names the sheets of a workbook whose sheets were put in another order", {
  skip_if_not_installed("openxlsx")
  llm_use(FALSE)
  # "gamma" is stored in sheet3.xml and shown first; it has the empty row
  d <- withr::local_tempdir()
  dir.create(file.path(d, "data"))
  wb <- openxlsx::createWorkbook()
  for (s in c("alpha", "beta", "gamma")) {
    openxlsx::addWorksheet(wb, s)
    openxlsx::writeData(wb, s, data.frame(id = 1:4, v = 1:4))
  }
  openxlsx::writeData(wb, "gamma", data.frame(id = c(1, 2, NA, 4), v = c(1, 2, NA, 4)))
  openxlsx::worksheetOrder(wb) <- c(3, 1, 2)
  openxlsx::saveWorkbook(wb, file.path(d, "data", "reordered.xlsx"))

  mo <- module_run(test_paper("x"), "data_check", local_path = d, local_only = TRUE)
  rows <- mo$findings[is.na(mo$findings$column) & mo$findings$check == "Empty rows", ]
  expect_equal(rows$label, "gamma")
})

# ── OpenDocument (.ods) ───────────────────────────────────────────────────────
#
# The .ods fixtures are written as raw ODF XML rather than through a writer:
# readODS::write_ods() cannot produce cell fills or merged ranges, which are
# exactly the features under test. Writing the XML also pins the two structures
# that make ODS different from OOXML — implicit cell positions and the
# `number-rows-repeated` / `number-columns-repeated` counters that compress
# blank runs — so a regression in the counter expansion is caught here.
.write_ods_fixture <- function(path, content_xml) {
  build <- file.path(tempdir(), paste0("odsb_", as.integer(runif(1, 1, 1e9))))
  dir.create(file.path(build, "META-INF"), recursive = TRUE,
             showWarnings = FALSE)
  writeLines("application/vnd.oasis.opendocument.spreadsheet",
             file.path(build, "mimetype"), sep = "")
  writeLines(paste0(
    '<?xml version="1.0" encoding="UTF-8"?>',
    '<manifest:manifest xmlns:manifest="urn:oasis:names:tc:opendocument:xmlns:manifest:1.0" manifest:version="1.2">',
    '<manifest:file-entry manifest:full-path="/" manifest:media-type="application/vnd.oasis.opendocument.spreadsheet"/>',
    '<manifest:file-entry manifest:full-path="content.xml" manifest:media-type="text/xml"/>',
    '</manifest:manifest>'), file.path(build, "META-INF", "manifest.xml"))
  writeLines(content_xml, file.path(build, "content.xml"))

  wd <- setwd(build)
  on.exit(setwd(wd), add = TRUE)
  utils::zip(path, c("mimetype", "META-INF/manifest.xml", "content.xml"),
             flags = "-r9Xq")
  path
}

.ods_header <- paste0(
  '<?xml version="1.0" encoding="UTF-8"?>',
  '<office:document-content',
  ' xmlns:office="urn:oasis:names:tc:opendocument:xmlns:office:1.0"',
  ' xmlns:table="urn:oasis:names:tc:opendocument:xmlns:table:1.0"',
  ' xmlns:text="urn:oasis:names:tc:opendocument:xmlns:text:1.0"',
  ' xmlns:style="urn:oasis:names:tc:opendocument:xmlns:style:1.0"',
  ' xmlns:fo="urn:oasis:names:tc:opendocument:xmlns:xsl-fo-compatible:1.0"',
  ' office:version="1.2">')

test_that("data_check flags colour and merges in .ods files", {
  llm_use(FALSE)
  skip_if_not_installed("readODS")

  d <- file.path(tempdir(), paste0("ods_fix_", as.integer(runif(1, 1, 1e6))))
  dir.create(file.path(d, "data"), recursive = TRUE, showWarnings = FALSE)

  # A merged banner (A1:B1), one red cell, and three blank rows written as a
  # SINGLE row element with number-rows-repeated="3".
  messy <- paste0(.ods_header,
    '<office:automatic-styles>',
    '<style:style style:name="ceRed" style:family="table-cell">',
    '<style:table-cell-properties fo:background-color="#ff0000"/></style:style>',
    # white/transparent must NOT count as colour coding
    '<style:style style:name="ceWhite" style:family="table-cell">',
    '<style:table-cell-properties fo:background-color="#ffffff"/></style:style>',
    '</office:automatic-styles>',
    '<office:body><office:spreadsheet>',
    '<table:table table:name="Data">',
    '<table:table-row>',
    '<table:table-cell table:number-columns-spanned="2" table:number-rows-spanned="1" office:value-type="string"><text:p>banner</text:p></table:table-cell>',
    '<table:covered-table-cell/>',
    '<table:table-cell office:value-type="string"><text:p>val</text:p></table:table-cell>',
    '</table:table-row>',
    '<table:table-row>',
    '<table:table-cell table:style-name="ceRed" office:value-type="float" office:value="1"><text:p>1</text:p></table:table-cell>',
    '<table:table-cell table:style-name="ceWhite" office:value-type="float" office:value="2"><text:p>2</text:p></table:table-cell>',
    '<table:table-cell office:value-type="float" office:value="3"><text:p>3</text:p></table:table-cell>',
    '</table:table-row>',
    '<table:table-row table:number-rows-repeated="3"><table:table-cell table:number-columns-repeated="3"/></table:table-row>',
    '<table:table-row>',
    '<table:table-cell office:value-type="float" office:value="9"><text:p>9</text:p></table:table-cell>',
    '<table:table-cell table:number-columns-repeated="2"/>',
    '</table:table-row>',
    '</table:table></office:spreadsheet></office:body></office:document-content>')
  .write_ods_fixture(file.path(d, "data", "messy.ods"), messy)

  mo <- module_run(test_paper("x"), "data_check",
                   local_path = d, local_only = TRUE)

  expect_equal(mo$traffic_light, "yellow")
  st <- mo$summary_table
  expect_equal(st$spreadsheet_file_n, 1)
  expect_equal(st$spreadsheet_flagged_file_n, 1)

  sheet_finds <- mo$findings[is.na(mo$findings$column), ]
  expect_true(any(grepl("Colour", sheet_finds$check)))
  expect_true(any(grepl("Merged", sheet_finds$check)))
  # The merge range is synthesised into the same A1:B1 form the xlsx path uses.
  expect_true(any(grepl("A1:B1", sheet_finds$detail)))
  expect_true(any(grepl("examined 1 spreadsheet file\\b", mo$report)))
})

test_that("data_check spreadsheet checks are clean for a clean .ods file", {
  llm_use(FALSE)
  skip_if_not_installed("readODS")

  d <- file.path(tempdir(), paste0("ods_clean_", as.integer(runif(1, 1, 1e6))))
  dir.create(file.path(d, "data"), recursive = TRUE, showWarnings = FALSE)

  clean <- paste0(.ods_header,
    '<office:body><office:spreadsheet><table:table table:name="Data">',
    '<table:table-row>',
    '<table:table-cell office:value-type="string"><text:p>id</text:p></table:table-cell>',
    '<table:table-cell office:value-type="string"><text:p>score</text:p></table:table-cell>',
    '</table:table-row>',
    '<table:table-row>',
    '<table:table-cell office:value-type="float" office:value="1"><text:p>1</text:p></table:table-cell>',
    '<table:table-cell office:value-type="float" office:value="1.1"><text:p>1.1</text:p></table:table-cell>',
    '</table:table-row>',
    '<table:table-row>',
    '<table:table-cell office:value-type="float" office:value="2"><text:p>2</text:p></table:table-cell>',
    '<table:table-cell office:value-type="float" office:value="2.2"><text:p>2.2</text:p></table:table-cell>',
    '</table:table-row>',
    '</table:table></office:spreadsheet></office:body></office:document-content>')
  .write_ods_fixture(file.path(d, "data", "clean.ods"), clean)

  mo <- module_run(test_paper("x"), "data_check",
                   local_path = d, local_only = TRUE)
  expect_equal(mo$summary_table$spreadsheet_flagged_file_n, 0)
})

test_that("data_check emits plain headings instead of a tabset when rendered in simple mode (D132)", {
  llm_use(FALSE)
  # Explicit set + reset, not withr::local_options(): relying on automatic
  # end-of-test restoration was confirmed to leak "simple" into whichever
  # test runs next under this project's actual test runner (devtools::test())
  # -- see test-report-helpers.R's "report_type" test for the full story.
  report_type("full")
  d <- file.path(tempdir(), paste0("simple_tabset_", as.integer(runif(1, 1, 1e6))))
  dir.create(file.path(d, "data"), recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(data.frame(id = 1:5, x = 1:5),
                   file.path(d, "data", "study1.csv"), row.names = FALSE)
  utils::write.csv(data.frame(id = 1:5, y = 5:1),
                   file.path(d, "data", "study2.csv"), row.names = FALSE)

  mo <- module_run(test_paper("x"), "data_check",
                   local_path = d, local_only = TRUE)
  # Module output is canonical (report_type()-independent):
  expect_match(paste(mo$report, collapse = "\n"), "panel-tabset", fixed = TRUE)

  # Rendering in simple mode rewrites the tabset to stacked ##### headings:
  report_type("simple")
  on.exit(report_type("full"), add = TRUE)
  rpt <- module_report(mo)
  report_type("full")

  expect_false(grepl("panel-tabset", rpt, fixed = TRUE))
  expect_match(rpt, "##### study1.csv", fixed = TRUE)
  expect_match(rpt, "##### study2.csv", fixed = TRUE)
})

# data_check()'s own `want` computation (the archive-rescue formula fixed for
# issue #456.1) lives inline inside the module function, not as a separately
# callable unit, and exercising the real download/expansion path end-to-end
# would need a mocked remote repository (no existing fixture covers an
# UNOPENED archive still typed "unknown"). This reproduces the exact formula
# as a focused regression test for the logic itself: a freshly-discovered
# archive (data_type "unknown", not yet downloaded) must be promoted to
# `want = TRUE` by `keep_archive`, not left FALSE by an AND that can only
# narrow an already-TRUE value.
test_that("data_check's archive-rescue `want` formula promotes an unknown archive to TRUE (issue #456.1)", {
  data_type <- c("unknown", "unknown", "materials", "data")
  keep_archive <- c(TRUE, FALSE, FALSE, FALSE)   # only the first row is a readable archive
  never_fetch <- c("materials", "unknown")
  want_baseline <- c(FALSE, FALSE, FALSE, TRUE)  # what the earlier, download-type-driven pass set

  # The fixed formula (inst/modules/data_check.R):
  want <- (want_baseline & !(data_type %in% never_fetch)) | keep_archive

  expect_equal(want, c(TRUE,   # unknown archive: PROMOTED by keep_archive
                       FALSE,  # unknown, not an archive: stays excluded
                       FALSE,  # materials: excluded, not an archive
                       TRUE))  # already-wanted data file: untouched

  # The pre-fix formula is a no-op for any row where `want_baseline` is FALSE
  # (an AND can only narrow, never promote) -- this is the exact regression
  # being guarded against.
  want_broken <- want_baseline & (!(data_type %in% never_fetch) | keep_archive)
  expect_equal(want_broken, c(FALSE, FALSE, FALSE, TRUE))
  expect_false(isTRUE(want_broken[[1]]))  # the bug: the archive is never rescued
})

test_that("data_check still uses a tabset in full mode", {
  llm_use(FALSE)
  report_type("full")
  d <- file.path(tempdir(), paste0("full_tabset_", as.integer(runif(1, 1, 1e6))))
  dir.create(file.path(d, "data"), recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(data.frame(id = 1:5, x = 1:5),
                   file.path(d, "data", "study1.csv"), row.names = FALSE)
  utils::write.csv(data.frame(id = 1:5, y = 5:1),
                   file.path(d, "data", "study2.csv"), row.names = FALSE)

  mo <- module_run(test_paper("x"), "data_check",
                   local_path = d, local_only = TRUE)
  rpt <- paste(mo$report, collapse = "\n")

  expect_match(rpt, "panel-tabset", fixed = TRUE)
  expect_match(rpt, "## study1.csv", fixed = TRUE)
  expect_match(rpt, "## study2.csv", fixed = TRUE)
})

test_that("a brief report leaves out the study-group and demographics sentences at render time (D128)", {
  # A brief report is about what to improve: how files were grouped into
  # studies, and which columns hold demographics, are left to the full report
  # (decided 2026-10-14). The module itself always returns the same summary
  # regardless of report_type(); report_qmd() strips those lines for brief
  # reports at render time.
  d <- withr::local_tempdir()
  utils::write.csv(data.frame(
    id = 1:6, Age = c(21, 25, 30, 22, 28, 35),
    Gender = c("Male", "female", "Female", "male", "Male", "Female"),
    score = c(1.2, 3.4, 2.2, 4.1, 3.3, 2.8)),
    file.path(d, "study1_data.csv"), row.names = FALSE)
  writeLines("Data for study 1.", file.path(d, "README.md"))
  withr::defer(report_type("full"))

  report_type("full")
  mo <- suppressWarnings(suppressMessages(module_run(
    test_paper(), "data_check", local_path = d, local_only = TRUE)))
  expect_match(mo$summary_text, "study group")
  expect_match(mo$summary_text, "demographic column")

  # Running under "brief" produces the same summary_text on the module output.
  report_type("brief")
  mo_brief <- suppressWarnings(suppressMessages(module_run(
    test_paper(), "data_check", local_path = d, local_only = TRUE)))
  expect_identical(mo_brief$summary_text, mo$summary_text)

  # Rendering the single module output in brief / simple_brief drops them.
  mo_flagged <- mo
  mo_flagged$traffic_light <- "yellow"
  for (rt in c("brief", "simple_brief")) {
    report_type(rt)
    qmd <- report_qmd(list(mo_flagged), test_paper())
    expect_no_match(qmd, "study group")
    expect_no_match(qmd, "did not get an answer")
    expect_no_match(qmd, "demographic column")
    # the data-quality sentence stays
    expect_match(qmd, "data-quality checks")
  }
})

test_that("data_group_llm makes no model request and reports nothing unanswered when LLM use is off", {
  # With llm_use(FALSE), llm() refuses; that refusal used to be caught like a
  # failed request, so every file was reported as unanswered ("the model
  # request failed") on the hosted apps (found 2026-10-14).
  llm_use(FALSE)
  local_mocked_bindings(llm = function(...) stop("llm() must not be called"))
  files <- data.frame(
    file_name = c("data.csv", "analysis.R", "stimulus1.png", "notes.txt"),
    file_path = c("data.csv", "analysis.R", "materials/stimulus1.png", "notes.txt"),
    data_type = c("data", "code", "materials", "documentation"))
  grp <- data_group_llm(files)
  expect_length(attr(grp, "unresolved"), 0)
  expect_false(anyNA(grp$group))
})

test_that("the LLM classifications of repo_check and data_check are blocked, also with LLM use on (#893)", {
  # study groups, file types and column concepts: they do not add enough to
  # run them currently (.data_llm_classify())
  withr::local_options(metacheck.llm.use = TRUE)
  expect_false(.data_llm_classify())
  local_mocked_bindings(
    llm = function(...) stop("llm() must not be called"),
    .llm_classify_batched = function(...) stop("llm() must not be called"))

  # study groups: the rules place every file
  files <- data.frame(
    file_name = c("data.csv", "analysis.R", "stimulus1.png", "notes.txt"),
    file_path = c("data.csv", "analysis.R", "materials/stimulus1.png", "notes.txt"),
    data_type = c("data", "code", "materials", "documentation"))
  grp <- data_group_llm(files)
  expect_length(attr(grp, "unresolved"), 0)
  expect_false(anyNA(grp$group))

  # file types and column concepts: a file the rules cannot name and a column
  # without a concept are not sent to the model, and the report names no model
  d <- withr::local_tempdir()
  write.csv(data.frame(q3 = c(512, 430, 655), zz = c("a", "b", "c")),
            file.path(d, "data.csv"), row.names = FALSE)
  writeLines("x", file.path(d, "thing.zzz"))
  expect_no_error(mo <- module_run(NULL, "data_check", local_path = d, llm = TRUE))
  expect_false(any(grepl("LLM", mo$report)))
  expect_true(is.na(mo$summary_table$llm_cols_unanswered))
  expect_true(is.na(mo$summary_table$llm_files_unanswered))
})

test_that("data_group_llm marks groups that rest on the repository alone", {
  llm_use(FALSE)
  # every file in a group shows the same label
  one_label_per_group <- function(grp) {
    lab <- .data_group_label(grp$group, grp$by_repo)
    expect_true(all(tapply(lab, grp$group, \(x) length(unique(x))) == 1))
  }
  files <- data.frame(
    repo_url = rep(c("https://osf.io/aaaaa", "https://osf.io/bbbbb"), c(2, 2)),
    file_name = c("meta.R", "SOM.docx", "plan.docx", "ah1.jpg"),
    file_path = c("meta.R", "SOM.docx", "plan.docx", "images/ah1.jpg"),
    data_type = c("code", "documentation", "documentation", "materials"))
  paper <- demopaper()
  paper$text$text[1] <- "In Study 1, we ran a meta-analysis."
  grp <- data_group_llm(files, paper = paper)
  expect_equal(grp$group, c("ex1", "ex1", "ex2", "ex2"))
  expect_equal(grp$by_repo, rep(TRUE, 4))
  expect_equal(.data_group_label(grp$group, grp$by_repo),
               c("repo 1", "repo 1", "repo 2", "repo 2"))
  one_label_per_group(grp)
  # no mismatch with the one study the paper names
  expect_length(attr(grp, "roster_check")$extra, 0)
  expect_length(attr(grp, "roster_check")$missing, 0)

  # a paper that names no study at all
  paper0 <- demopaper()
  paper0$text$text <- gsub("(?i)\\b(study|experiment|pilot)", "work",
                           paper0$text$text, perl = TRUE)
  expect_length(data_study_roster(paper0), 0)
  grp <- data_group_llm(files, paper = paper0)
  expect_equal(.data_group_label(grp$group, grp$by_repo),
               c("repo 1", "repo 1", "repo 2", "repo 2"))
  expect_length(attr(grp, "roster_check")$extra, 0)

  # a path that names a study makes its whole group that study
  files2 <- files
  files2$file_path[3] <- "Study 2/plan.docx"
  grp <- data_group_llm(files2, paper = paper)
  expect_equal(grp$group, c("ex1", "ex1", "ex2", "ex2"))
  expect_equal(.data_group_label(grp$group, grp$by_repo),
               c("repo 1", "repo 1", "ex2", "ex2"))
  one_label_per_group(grp)

  # the comparison with the paper names only codes the reader can find: the
  # repository group ("repo 2") is not reported as a study the paper lacks
  files4 <- files
  files4$file_path[1] <- "Study 1/meta.R"
  grp <- data_group_llm(files4, paper = paper)
  expect_equal(.data_group_label(grp$group, grp$by_repo),
               c("ex1", "ex1", "repo 2", "repo 2"))
  expect_length(attr(grp, "roster_check")$extra, 0)
  expect_length(attr(grp, "roster_check")$missing, 0)
  # a study in a path that the paper does not name is still reported, and the
  # paper's own study is not called missing while a repository group remains
  files5 <- files
  files5$file_path[3] <- "Study 3/plan.docx"
  grp <- data_group_llm(files5, paper = paper)
  expect_equal(.data_group_label(grp$group, grp$by_repo),
               c("repo 1", "repo 1", "ex3", "repo 2"))
  expect_equal(attr(grp, "roster_check")$extra, "ex3")
  expect_length(attr(grp, "roster_check")$missing, 0)

  # a file without a repository that falls into a group does not change its label
  files3 <- rbind(files, data.frame(repo_url = NA, file_name = "notes.docx",
                                    file_path = "notes.docx",
                                    data_type = "documentation"))
  grp <- data_group_llm(files3, paper = paper)
  expect_equal(grp$group[5], "ex1")
  expect_equal(.data_group_label(grp$group, grp$by_repo),
               c("repo 1", "repo 1", "repo 2", "repo 2", "repo 1"))
  one_label_per_group(grp)

  # also for a paper that names two studies: which repository holds which
  # study is not known, so nothing is reported as missing or extra
  paper$text$text[1] <- "Study 1 is a meta-analysis and Study 2 an experiment."
  grp <- data_group_llm(files, paper = paper)
  expect_equal(grp$group, c("ex1", "ex1", "ex2", "ex2"))
  expect_equal(.data_group_label(grp$group, grp$by_repo),
               c("repo 1", "repo 1", "repo 2", "repo 2"))
  expect_length(attr(grp, "roster_check")$extra, 0)
  expect_length(attr(grp, "roster_check")$missing, 0)
  one_label_per_group(grp)
  # a path that names a study still gives that group its study code
  grp <- data_group_llm(files2, paper = paper)
  expect_equal(.data_group_label(grp$group, grp$by_repo),
               c("repo 1", "repo 1", "ex2", "ex2"))
})

test_that("a column name that suggests personal data is confirmed by its values when it can be (#648, K6)", {
  f <- function(nm, x) data_check_pii_name(nm, x)$problem
  expect_false(f("phone", c("iPhone", "Android")))
  expect_true(f("phone", c("+31 6 12345678", "06-87654321")))
  expect_false(f("hosp_ward_IP", c(3, 5, 0)))
  expect_true(f("ip_address", c("192.168.0.1", "10.0.0.2")))
  expect_false(f("SiPhy_29way_logOdds", c(1.2, 3.4)))
  expect_false(f("HLA-DOB", c("DOB*01:01", "DOB*01:02")))
  expect_true(f("dob", c("1985-03-12", "1990-11-02")))
  expect_true(f("birthyear", c(1985, 1990)))
  # a date of birth however it is written, but not a number with decimals
  for (v in c("15-Mar-1985", "March 15, 1985", "19850315", "15 Mar 85", "12.03.1985"))
    expect_true(f("dob", v), info = v)
  expect_false(f("HLA-DOB", c(1985.34, 2001.7, 12.5)))
  expect_false(f("GEO_LOCATION_VILLAGE", c("Kibera", "Mathare")))
  expect_true(f("first_name", c("Anna", "Ben")))
  # a number with decimals is no telephone number, a mean of answers for one
  expect_false(f("phone_use_mean", c(11, 8, 13) / 3))
  expect_false(f("phone_use_mean", c("3,66666667", "2,66666667")))
  expect_true(f("phone", c("06.12345678", "0475.123456")))
  expect_true(f("phone", "31612345678.0"))
  # TRUE and FALSE, or no value at all, name nobody, whatever the column is called
  expect_false(f("email_sent", c(TRUE, FALSE, NA)))
  expect_false(f("RecipientEmail", c(NA, NA)))
  expect_false(f("RecipientEmail", c("", NA)))
  expect_true(f("RecipientEmail", c("", "ann")))
  # without values, as before
  expect_true(data_check_pii_name("phone")$problem)
  # a time after a date, or a browser's version, is not an IP address
  expect_false(data_check_pii_values(rep("06.04.2026 15.34.46.182", 5))$problem)
  expect_false(data_check_pii_values(rep("Mozilla/5.0 AppleWebKit/537.36 Chrome/84.0.4147.89", 3))$problem)
  expect_true(data_check_pii_values(c("192.168.0.1", "10.0.0.2", "10.0.0.3"))$problem)
})

test_that("a column name is matched with the accents its language writes (#368)", {
  f <- function(nm, x = NULL) data_check_pii_name(nm, x)$problem
  for (nm in c("Pr\u00e9nom", "Stra\u00dfe", "direcci\u00f3n", "tel\u00e9fono", "C\u00f3digoPostal",
               "endere\u00e7o", "telem\u00f3vel", "correo electr\u00f3nico", "henkil\u00f6tunnus",
               "num\u00e9ro de s\u00e9curit\u00e9 sociale", "pre\u0301nom"))
    expect_true(f(nm), info = nm)
  # "Date of birth" as it is written in French, Spanish, Portuguese and the
  # Nordic languages; a date of birth is confirmed by its values
  for (nm in c("date_de_naissance", "fecha de nacimiento", "data_nascimento",
               "data de nascimento",
               "f\u00f8dselsdato", "f\u00f6delsedatum", "syntym\u00e4aika")) {
    expect_true(f(nm, c("12.03.1985", "02.11.1990")), info = nm)
    expect_false(f(nm, c("a", "b")), info = nm)
  }
  # a longitude in German, next to its latitude
  expect_true(data_check_pii_geo("L\u00e4ngengrad", c(8.68, 8.71, 8.55),
                                 c("Breitengrad", "L\u00e4ngengrad"))$problem)
  expect_false(data_check_pii_geo("L\u00e4ngengrad", c(8.68, 8.71, 8.55), c("L\u00e4nge", NA))$problem)
  # (as for "longitude", only that check looks at the values)
  expect_true(f("L\u00e4ngengrad"))
  expect_false(f("L\u00e4ngengrad", c(8.68, 8.71, 8.55)))
  # "nombre" is a name in Spanish and a number in French
  expect_true(f("nombre", c("Ana", "Luis")))
  expect_false(f("nombre_enfants", c(0, 1, 2, 3)))
  expect_false(f("nombre_enfants", c("1", "2", "3", "4 ou plus")))
  expect_false(f("nombre_habitants", 1e5))
  # "dni" is an identity number in Spanish and days in Polish and Czech
  expect_true(f("dni", c("12.345.678-Z", "X1234567L")))
  expect_true(f("dni", c(10000000, 12000000)))
  expect_false(f("liczba_dni", c(3, 5, 2, 7)))
  expect_false(f("liczba_dni", c(1, 2, 5) / 3))
  expect_false(f("po\u010det_dn\u00ed", c(3, 5, 2, 7)))
  # other words with accents are not identifying
  for (nm in c("r\u00e9ponse", "a\u00f1os", "Gr\u00f6\u00dfe", "\u00e9tat", "\u5e74\u9f62"))
    expect_false(f(nm), info = nm)
})

test_that("what is wrong with the values of a personal column is told without them (#368)", {
  d <- withr::local_tempdir()
  utils::write.csv(data.frame(
    home_address = rep(c("Main Street 1", "main street 1", " Side Street 2"), 20),
    phone = c(rep(c("0612345678", "0687654321"), 29), "0612345678 (home)", "unknown"),
    city = rep(c("Utrecht", "utrecht", " Delft"), 20)),
    file.path(d, "visits.csv"), row.names = FALSE)
  f <- module_run(test_paper("x"), "data_check", local_path = d, local_only = TRUE)$findings
  detail <- function(col, check) f$detail[f$column == col & f$check == check]
  hidden <- "(not shown, as they can be personal)"
  expect_equal(detail("home_address", "Case issues"), paste("Categories differing only by case", hidden))
  expect_equal(detail("home_address", "Whitespace"), paste("1 value with leading/trailing whitespace", hidden))
  expect_equal(detail("phone", "Numeric as text"),
               paste("Column is 96% numeric but 2 values cannot be parsed", hidden))
  # other columns still quote theirs
  expect_match(detail("city", "Case issues"), "Utrecht")
  expect_match(detail("city", "Whitespace"), "Delft")
})

test_that("a study number in a path ends there, and a pilot study is a pilot (#648, K7)", {
  p <- c("study104/a.csv", "data/study03032026.csv", "STUDY-20-00338.pdf", "Pilot Study 1A/x.csv",
         "pilot2_data.csv", "pilot/x.csv", "Study 2/a.csv", "study2a_data.csv",
         "experiment3explicit.csv", "Exp1/raw.csv", "study2_2019.csv", "study1_2.csv", "index1.csv",
         "study1_20230512.csv", "Study2_15032021_data.csv", "study3_12345678.csv")
  expect_equal(.data_group_from_path(p),
               c(NA, NA, NA, "pilot1a", "pilot2", "pilot1", "ex2", "ex2a", "ex3", "ex1", "ex2", "ex1", NA,
                 "ex1", "ex2", NA))
})

test_that("one-letter study labels in file names count only when the paper confirms them (#648)", {
  llm_use(FALSE)
  paper <- demopaper()
  paper$text$text[1] <- "We ran Experiment 1A, Experiment 1B and Experiment 2."
  paths <- c("data/Shift_E1A_sub1-40.txt", "data/Shift_E1B_sub1-20.txt",
             "E2/RT.csv", "analysis.R", "dat.e01")
  expect_equal(.data_group_from_short_label(paths, paper),
               c("ex1a", "ex1b", "ex2", NA, NA))
  # E is experiment, S is study: the paper names no numbered study
  expect_true(all(is.na(.data_group_from_short_label("df_s1.csv", paper))))
  # no paper, or a label the paper does not name: nothing is placed by the letter
  expect_true(all(is.na(.data_group_from_short_label(paths))))
  expect_true(all(is.na(.data_group_from_short_label(c(paths, "E3_RT.csv"), paper))))
  # S also stands for sessions and supplementary material
  p2 <- demopaper()
  p2$text$text[1] <- "Study 1 and Study 2 are reported here."
  expect_equal(.data_group_from_short_label(c("placebo_df_s1.csv", "S2_data.xlsx"), p2),
               c("ex1", "ex2"))
  p2$text$text[2] <- "See Table S1 in the supplement."
  expect_true(all(is.na(.data_group_from_short_label("placebo_df_s1.csv", p2))))
  p2$text$text[2] <- "Each person came to Session 1 and Session 2."
  expect_true(all(is.na(.data_group_from_short_label("placebo_df_s1.csv", p2))))
  # the grouping uses it; the paper's roster then agrees with the files
  files <- data.frame(file_name = basename(paths[1:3]), file_path = paths[1:3],
                      data_type = "data")
  grp <- data_group_llm(files, paper = paper)
  expect_equal(grp$group, c("ex1a", "ex1b", "ex2"))
  expect_equal(data_study_roster(paper, words = "study"), character(0))
})

test_that("data_study_roster reads the paper's own numbered studies only", {
  f <- function(...) .data_study_roster_text(c(...))
  # singular, sub-studies and pilots; a plural with a list or a range
  expect_equal(f("We report Study 1, Study 2a and a pilot (Pilot 1)."),
               c("ex1", "pilot1", "ex2a"))
  expect_equal(f("Studies 1, 2 and 3 used the same items."), c("ex1", "ex2", "ex3"))
  expect_equal(f("Experiments 1a and 1b; Experiment 2"), c("ex1a", "ex1b", "ex2"))
  expect_equal(f("Experiments 1-3 validated the task.", "Experiment 4 did so again."),
               c("ex1", "ex2", "ex3", "ex4"))
  expect_equal(f("Studies 1 \u2013 4"), c("ex1", "ex2", "ex3", "ex4"))
  expect_equal(f("(Study 1) and (Study 2)"), c("ex1", "ex2"))
  expect_equal(f("pilot studies 1 and 2", "Pilot Study 1A was a test."),
               c("pilot1", "pilot1a", "pilot2"))
  # after a singular only the one number is a study
  expect_equal(f("In Study 1, 2 participants were excluded."), "ex1")
  # numbers that are no study: text found in PsyArXiv preprints
  expect_length(f("sellers outside the study 25% displacement"), 0)
  expect_length(f("In a previous study 37 , we showed that"), 0)
  expect_length(f("In that pilot 0.5 s performed better"), 0)
  expect_length(f("Semantic decision experiment2.4.1. Overview"), 0)
  expect_length(f("what I was required to do in this study 4.88 0.35"), 0)
  expect_length(f("Risk of bias in studies 18 Present assessments"), 0)
  expect_length(f("Included studies 1) intervened on grief, 2) implemented"), 0)
  expect_length(f("an online study 10 weeks earlier"), 0)
  # a study of a cited paper
  expect_equal(f("data from study 3 in McMurtrie et al. (2024). Study 1 was ours."), "ex1")
  expect_equal(f("Experiment 2 of Kosch et al. (2022) and our Experiment 1"), "ex1")
  expect_length(f("(i.e., Nadarevic et al., 2021 Study 3), the two-step"), 0)
  expect_length(f("from Wessler et al. (2024, Experiment 2; data"), 0)
  expect_length(f("in Burnett et al.'s (1998) experiments 1 and 2"), 0)
  expect_length(f("In their Experiment 2, one hundred participants"), 0)
  expect_equal(f("Study 1 in the lab; Study 2 in Germany"), c("ex1", "ex2"))
  # the numbers continue from 1: a number that stands alone is not the paper's
  expect_length(f("Study 2 only"), 0)
  expect_equal(f("Experiment 1 and Experiment 2.", "see experiment 40"), c("ex1", "ex2"))
  # beyond a gap, a study named with a capital at least twice still counts
  expect_equal(f("Study 1.", "Study 3 measures.", "Study 3 tests.", "Study 4 once."),
               c("ex1", "ex3"))
  expect_equal(f("Study 1.", "In study 4 the authors.", "In study 4, they."), "ex1")
  # studies and experiments are one series, whatever word is asked for
  expect_equal(.data_study_roster_text("Study 1 and Experiment 2", "experiment"), "ex2")
  expect_equal(.data_study_roster_text("Study 1 and Experiment 2", "study"), "ex1")
  expect_length(.data_study_roster_text(c(NA, "")), 0)
  # through a paper
  paper <- demopaper()
  paper$text$text <- gsub("(?i)\\b(study|studies|experiments?|pilots?)", "work",
                          paper$text$text, perl = TRUE)
  expect_length(data_study_roster(paper), 0)
  paper$text$text[1] <- "Studies 1 and 2 are ours; a previous study 37 is not."
  expect_equal(data_study_roster(paper), c("ex1", "ex2"))
})

test_that(".bh_is_trial_level_file reads only the header line (#477)", {
  d <- withr::local_tempdir()
  js <- file.path(d, "task.csv")
  writeLines(c('"rt","trial_type","trial_index","stimulus, text"',
               '512,"html-keyboard-response",0,"a, b"'), js)
  iq <- file.path(d, "task.iqdat")
  writeLines(c(paste("date", "time", "subject", "blockcode", "trialcode", "latency", sep = "\t"),
               paste(1, 2, 3, "b", "t", 400, sep = "\t")), iq)
  plain <- file.path(d, "plain.csv")
  writeLines(c("a,b,c", "1,2,3"), plain)
  empty <- file.path(d, "empty.csv")
  file.create(empty)
  expect_true(.bh_is_trial_level_file(js))
  expect_true(.bh_is_trial_level_file(iq))
  expect_false(.bh_is_trial_level_file(plain))
  expect_false(.bh_is_trial_level_file(empty))

  # A wide table with long column names: read.csv(nrows = 1) took minutes
  # here (time quadratic in the number of columns); one line takes a moment.
  wide <- file.path(d, "asv.csv")
  nm <- vapply(seq_len(1600), function(i) strrep("ACGT", 62), "")
  nm <- paste0(nm, seq_along(nm))
  writeLines(c(paste(c("sample", nm), collapse = ","),
               paste(c("S1", rep(0, 1600)), collapse = ",")), wide)
  expect_lt(system.time(.bh_is_trial_level_file(wide))[["elapsed"]], 10)
})

test_that(".bh_is_trial_level_file gives the same answer for every separator", {
  # the header line was split at commas only, so the same jsPsych data with
  # tabs or semicolons was not recognised
  d <- withr::local_tempdir()
  df <- data.frame(trial_type = "html-keyboard-response", trial_index = 0:2,
                   time_elapsed = c(1200, 2500, 3900), rt = c(512, 640, 498))
  utils::write.csv(df, file.path(d, "js.csv"), row.names = FALSE)
  utils::write.table(df, file.path(d, "js.tsv"), sep = "\t", row.names = FALSE)
  utils::write.table(df, file.path(d, "js_semicolon.csv"), sep = ";", dec = ",",
                     row.names = FALSE)
  utils::write.table(df, file.path(d, "js_tab.txt"), sep = "\t", row.names = FALSE)
  for (f in c("js.csv", "js.tsv", "js_semicolon.csv", "js_tab.txt"))
    expect_true(.bh_is_trial_level_file(file.path(d, f)), info = f)

  plain <- file.path(d, "plain.tsv")
  writeLines(c("a\tb\tc", "1\t2\t3"), plain)
  expect_false(.bh_is_trial_level_file(plain))
  prose <- file.path(d, "notes.txt")
  writeLines("The trial_type, the rt and the trial_index are described below.", prose)
  expect_false(.bh_is_trial_level_file(prose))
})

test_that("a column with value labels but no variable label gets no variable label (U145)", {
  # attr(x, "label") partially matches "labels": the first value code became
  # the variable label
  df <- data.frame(q1 = haven::labelled(c(1, 2), labels = c(Yes = 1, No = 2)),
                   q2 = haven::labelled(c(1, 2), labels = c(Yes = 1, No = 2), label = "Question 2"))
  lab <- metacheck:::.extract_haven_labels(df, "data.sav")
  expect_false("1" %in% lab$label)
  expect_true("Question 2" %in% lab$label)
  expect_equal(metacheck:::.pad_to(1:2, 4), c(1L, 2L, NA, NA))
})

test_that("blank column names collide; 1e5 digits; Latin-1 text; UTF-8 with NA cells (U56, U59, U63, U64)", {
  # a blank name's collision could not be looked up
  coll <- data_check_colname_collisions(c("", "", "x"))
  expect_true("" %in% names(coll))
  # 1e5 gave its digits as "1e+05", with coercion warnings
  expect_no_warning(metacheck:::.scale_typo_of(1e5, 1, 7))
  expect_equal(metacheck:::.scale_typo_of(1e5, 1, 7), metacheck:::.scale_typo_of(100000L, 1, 7))
  # an 8-bit (Latin-1) text file stopped text_peek()
  f <- withr::local_tempfile(fileext = ".txt")
  writeBin(c(charToRaw("caf"), as.raw(0xe9), charToRaw(" notes\nline 2\n")), f)
  expect_equal(text_peek(f)[1], "café notes")
  # a UTF-8 file with an "NA" cell was re-read as Latin-1 ("é" became "Ã©")
  csv <- withr::local_tempfile(fileext = ".csv")
  writeLines(enc2utf8(c("name,score", "café,1", "NA,2")), csv, useBytes = TRUE)
  d <- data_read_head(csv)
  expect_true("café" %in% d[[1]])
})

test_that("text_peek reads a large UTF-8 file whose first part ends inside a character", {
  # Russian words, two bytes for each letter: the first 65,536 bytes end
  # after the first byte of a letter, which made the whole text invalid UTF-8,
  # so that all of it was read as Latin-1
  word <- intToUtf8(c(1080, 1084, 1103, 44, 1075, 1086, 1088, 1086, 1076))
  f <- withr::local_tempfile(fileext = ".csv")
  writeBin(charToRaw(enc2utf8(paste(rep(word, 7000), collapse = "\n"))), f)
  expect_equal(text_peek(f, 2), c(word, word))

  # a Latin-1 file of that size is still read as Latin-1
  l1 <- withr::local_tempfile(fileext = ".txt")
  writeBin(rep(c(charToRaw("caf"), as.raw(0xe9), charToRaw(" notes\n")), 8000), l1)
  expect_equal(text_peek(l1, 1), paste0("caf", intToUtf8(233), " notes"))
})

test_that("text_peek reads UTF-16 text without a byte order mark in either byte order", {
  # "UTF-16" without a mark is read as big-endian; Windows writes little-endian
  for (enc in c("UTF-16LE", "UTF-16BE")) {
    f <- withr::local_tempfile(fileext = ".txt")
    writeBin(iconv("id,name\n1,Anna\n", "UTF-8", enc, toRaw = TRUE)[[1]], f)
    expect_equal(text_peek(f, 2), c("id,name", "1,Anna"), info = enc)
  }
})

test_that("a UTF-16 text file (E-Prime export) is read, not reported empty (U217)", {
  f <- withr::local_tempfile(fileext = ".txt")
  txt <- "Subject\tTrial\tRT\n1\t1\t512\n1\t2\t498\n"
  con <- file(f, "wb")
  writeBin(as.raw(c(0xff, 0xfe)), con)
  writeBin(iconv(txt, "UTF-8", "UTF-16LE", toRaw = TRUE)[[1]], con)
  close(con)
  d <- data_read_head(f)
  expect_equal(names(d), c("Subject", "Trial", "RT"))
  expect_equal(nrow(d), 2)
})

test_that("codebook ranges V1-V10 expand; a column without a group gets no other group's label (U58)", {
  cols <- data.frame(paper_id = "p", source_file = "d.csv", column_name = c("V1", "V10", "Q3"),
                     group = NA_character_)
  cb <- data.frame(codebook_variable = c("V1-V10", "Q1-5"), label = c("Item", "Question"),
                   codebook_source = "cb.txt", group = NA_character_)
  r <- match_column_labels(cols, cb)
  expect_equal(r$label, c("Item", "Item", "Question"))
  # a label scoped to study 2 is not applied to a column without a group
  cb2 <- data.frame(codebook_variable = "Q3", label = "Study 2 question",
                    codebook_source = "cb.txt", group = "study2")
  r2 <- match_column_labels(cols[3, ], cb2)
  expect_false(isTRUE(r2$label_status == "labelled"))
})

test_that("variable labels in .rds and .RData files are kept (U61)", {
  # head() dropped the label attribute of plain and factor columns
  df <- data.frame(age = c(20, 30, 40), grp = factor(c("a", "b", "a")))
  attr(df$age, "label") <- "Age in years"; attr(df$grp, "label") <- "Group"
  f <- withr::local_tempfile(fileext = ".rds"); saveRDS(df, f)
  d <- data_read_head(f)
  expect_equal(attr(d$age, "label", exact = TRUE), "Age in years")
  expect_equal(attr(d$grp, "label", exact = TRUE), "Group")
  f2 <- withr::local_tempfile(fileext = ".RData"); dat <- df; save(dat, file = f2)
  expect_equal(attr(data_read_head(f2)$age, "label", exact = TRUE), "Age in years")
})

test_that(".strip_rtf keeps lines and characters, without the font table (U215)", {
  # an RTF codebook reached the model as one line starting with the font
  # table, without escaped characters
  rtf <- paste0(
    "{\\rtf1\\ansi{\\fonttbl{\\f0\\fswiss Times;}{\\f1 Arial;}}",
    "{\\colortbl;\\red0\\green0\\blue0;}",
    "\\pard\\f0 age: Age of the participant in years\\par ",
    "caf\\'e9 \\u233? and \\{braces\\} and a back\\\\slash\\par ",
    "gender: 1 = male, 2 = female}")
  out <- strsplit(metacheck:::.strip_rtf(rtf), "\n")[[1]]
  expect_equal(out, c("age: Age of the participant in years",
                      "café é and {braces} and a back\\slash",
                      "gender: 1 = male, 2 = female"))
})

test_that("data_check counts the files it extracted columns from (U99)", {
  # an .RData file without data counted as extracted
  llm_use(FALSE)
  d <- withr::local_tempdir()
  write.csv(data.frame(a = 1:3, b = 4:6), file.path(d, "one.csv"), row.names = FALSE)
  save(list = character(0), file = file.path(d, "empty.RData"))
  withr::local_options(metacheck.cache.dir = withr::local_tempdir())
  mo <- suppressMessages(module_run(test_paper("x"), "data_check", local_path = d))
  expect_match(mo$summary_text, "extracted 2 columns from 1 of them", fixed = TRUE)
})

test_that("an .xls that crashes the reader in a separate process is not read (tue_datamanager_check#4)", {
  # an old Mac Excel .xls made readxl crash the whole R process, so there
  # was no report; such a file is now first opened in a separate process
  skip_if_not_installed("readxl")
  skip_if_not_installed("callr")
  src <- readxl::readxl_example("datasets.xls")
  ok <- file.path(withr::local_tempdir(), "ok.xls"); file.copy(src, ok)
  expect_true(.xls_readable(ok))
  expect_true(nrow(data_read_head(ok)) > 0)

  bad <- file.path(withr::local_tempdir(), "bad.xls"); file.copy(src, bad)
  # (the file is opened in a separate process by .run_memory_guarded())
  local_mocked_bindings(.run_memory_guarded = function(...) stop("R session crashed"))
  expect_false(.xls_readable(bad))
  expect_null(data_read_head(bad))
})

test_that("data_check warns about a column that needs an R package to be read (Lakens/tue_datamanager_check#4, item 8a)", {
  llm_use(FALSE)
  d <- withr::local_tempdir()
  span <- asS4(structure(as.numeric(1:20),
                         class = structure("Span", package = "notinstalledpkg")))
  df <- structure(list(id = 1:20, score = round(seq(1, 5, length.out = 20), 1), span = span),
                  class = "data.frame", row.names = 1:20)
  saveRDS(df, file.path(d, "trials.rds"))

  mo <- module_run(test_paper("x"), "data_check", local_path = d, local_only = TRUE)
  expect_equal(mo$table$needs_package[mo$table$column_name == "span"],
               "Span, from the R package notinstalledpkg")
  expect_equal(mo$table$needs_package[mo$table$column_name == "id"], "")
  f <- mo$findings[mo$findings$check == "Needs an R package", ]
  expect_equal(f$column, "span")
  expect_match(f$detail, "type Span, from the R package notinstalledpkg, so the file cannot be read without that package")
  expect_false(mo$traffic_light == "green")
})

test_that("data_check warns about an .rds file made with save() (Lakens/tue_datamanager_check#5, item 3)", {
  llm_use(FALSE)
  d <- withr::local_tempdir()
  # as in OSF zy7u6: only named number vectors, no data frame
  v1 <- c(o = 1, c = 2); v2 <- c(o = 3, c = 4)
  save(v1, v2, file = file.path(d, "demos.rds"))
  utils::write.csv(data.frame(x = 1:20, y = 20:1), file.path(d, "other.csv"), row.names = FALSE)
  mo <- module_run(test_paper("x"), "data_check", local_path = d, local_only = TRUE)
  f <- mo$findings[mo$findings$check == "R workspace named .rds", ]
  expect_equal(f$source_file, "demos.rds")
  expect_match(f$detail, "saved with save(), not saveRDS()", fixed = TRUE)
  expect_false(mo$traffic_light == "green")
  expect_match(mo$summary_text, "saved with save() instead of saveRDS()", fixed = TRUE)
})

test_that("the column checks count each value as often as it occurs (#554)", {
  # They work on each distinct value once; a value that occurs 90 times must
  # still weigh 90 times, not once.
  tc <- metacheck:::.text_counts(c(" a", "a", "b", NA, " a", "a "))
  expect_equal(tc$values, c("a", "b", NA))
  expect_equal(tc$n, c(4L, 1L, 1L))
  expect_equal(metacheck:::.text_counts(factor(c("x", "y", "x")), trim = FALSE),
               list(values = c("x", "y"), n = c(2L, 1L)))
  expect_equal(metacheck:::.parse_comma_numeric(c("1,5", NA, "x", "1,5")),
               c(1.5, NA, NA, 1.5))
  expect_equal(metacheck:::.median_nchar(c("ab", "ab", "abcdef")), 2)

  # 90% numbers: flagged, each unparseable value listed once
  r <- data_check_numeric_in_text(c(rep("1", 45), rep("2", 45), rep("n/a", 10)))
  expect_true(r$problem)
  expect_equal(r$values, "n/a")
  expect_match(r$message, "90% numeric")
  # 3 distinct values, of which 2 numbers, but 2% numbers: not flagged
  expect_false(data_check_numeric_in_text(c("1", "2", rep("n/a", 98)))$problem)

  # one email in many rows of text is still a disclosure; its count is reported
  r <- data_check_pii_values(c(rep("abc", 50), rep("ann@uni.nl", 3)))
  expect_true(r$problem)
  expect_match(r$message, "3 values")

  # a long text repeated in most rows is not free text (few distinct values)
  long <- "the participant said that the task was long and quite boring today"
  expect_false(data_check_pii_freetext(rep(long, 20))$problem)

  # a column naming files in 9 of 10 rows, with two kinds of files
  df <- data.frame(f = c(rep("a.csv", 5), rep("b.R", 4), "x"))
  expect_true(data_is_manifest(df, c("a.csv", "b.R")))
  df <- data.frame(f = c("a.csv", "b.R", rep("x", 8)))
  expect_false(data_is_manifest(df, c("a.csv", "b.R")))

  expect_equal(data_check_whitespace(c(rep("Male ", 3), "Male", " Male"))$values,
               c("Male ", " Male"))
  expect_true(data_check_empty(c(NA, "", rep("  ", 10)))$problem)
})

test_that("the column checks give the same result on values counted once (.text_precount)", {
  cols <- list(
    c(" a", "a", "A", NA, "", "12", " 12 ", "x@example.org"),
    factor(c("yes", "Yes ", "no", NA)),
    as.Date("2020-01-01") + 0:3,
    c(TRUE, NA, FALSE),
    list("a", 1, NA, "a "),
    c(NA_character_, ""),
    c(1.5, NA, 3),
    character(0))
  for (x in cols) {
    xt <- .text_precount(x)
    expect_equal(data_check_empty(xt), data_check_empty(x))
    expect_equal(data_check_case_issues(xt), data_check_case_issues(x))
    expect_equal(data_check_whitespace(xt), data_check_whitespace(x))
    expect_equal(data_check_numeric_in_text(xt), data_check_numeric_in_text(x))
    expect_equal(data_check_pii_values(xt), data_check_pii_values(x))
    expect_equal(data_check_pii_freetext(xt), data_check_pii_freetext(x))
  }
  # numbers and columns without values are not counted
  expect_identical(.text_precount(c(1.5, NA)), c(1.5, NA))
  expect_identical(.text_precount(character(0)), character(0))
  xt <- .text_precount(c(" a", "a", "b", NA, " a", "a "))
  expect_equal(.text_counts(xt), .text_counts(c(" a", "a", "b", NA, " a", "a ")))
  expect_equal(.text_counts(xt, trim = FALSE),
               .text_counts(c(" a", "a", "b", NA, " a", "a "), trim = FALSE))
})

test_that(".numeric_col_fraction counts the columns that hold only numbers", {
  df <- data.frame(a = c("1", " 2 ", ""), b = c("x", "1", "2"), c = c("", NA, ""),
                   d = c("1e3", "-4", "3.5"))
  expect_equal(.numeric_col_fraction(df), 0.5)
  # a table without a text column
  expect_equal(.numeric_col_fraction(data.frame(a = 1:2, b = c(NA, NA))), 0.5)
  expect_equal(.numeric_col_fraction(data.frame()), 0)
})

test_that(".parse_comma_numeric reads commas that can only separate thousands", {
  # "1,200,000" was NA, and "12,500" next to it 12.5
  expect_equal(.parse_comma_numeric(c("1,200,000", "950", "12,500", "3,400.50", NA)),
               c(1200000, 950, 12500, 3400.5, NA))
  expect_equal(.parse_comma_numeric("-1,000,000"), -1e6)
  expect_equal(data_col_type("income", c("1,200,000", "950", "12,500"))$numeric_values,
               c(1200000, 950, 12500))
  # without such a value a comma is a decimal comma, as before
  expect_equal(.parse_comma_numeric(c("1,200", "950", "12,5")), c(1.2, 950, 12.5))
  expect_equal(.parse_comma_numeric(c("1,5,3", "1.200,5")), c(NA_real_, NA_real_))
})

test_that("data_check reads every sheet of a spreadsheet that holds a table (#555)", {
  skip_if_not_installed("openxlsx")
  withr::local_options(metacheck.llm.use = FALSE)
  d <- withr::local_tempdir()
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "README")
  openxlsx::writeData(wb, "README", data.frame(about = c("Harvest data", "see the other sheets"),
                                               more = c(NA, "x")))
  openxlsx::addWorksheet(wb, "plants")
  openxlsx::writeData(wb, "plants", data.frame(id = 1:6, weight = c(2.5, 3.1, 2.8, 4, 3, 2)))
  openxlsx::addWorksheet(wb, "soil")
  openxlsx::writeData(wb, "soil", data.frame(id = 1:6, ph = c(6.5, 7.1, 6.8, 7, 6.2, 6.9)))
  openxlsx::addWorksheet(wb, "vars")
  openxlsx::writeData(wb, "vars", data.frame(variable = c("id", "weight"),
                                             description = c("the plant", "in grams")))
  openxlsx::saveWorkbook(wb, file.path(d, "harvest.xlsx"))
  # one table besides a README: the file keeps its own name
  wb2 <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb2, "Notes")
  openxlsx::writeData(wb2, "Notes", data.frame(a = "text", b = "more"))
  openxlsx::addWorksheet(wb2, "data")
  openxlsx::writeData(wb2, "data", data.frame(x = 1:5, y = 5:1))
  openxlsx::saveWorkbook(wb2, file.path(d, "single.xlsx"))
  utils::write.csv(data.frame(u = 1:3), file.path(d, "plain.csv"), row.names = FALSE)

  mo <- module_run(test_paper("x"), "data_check", local_path = d, local_only = TRUE)
  cols <- mo$table
  expect_setequal(cols$column_name[cols$source_file == "harvest.xlsx [plants]"], c("id", "weight"))
  expect_setequal(cols$column_name[cols$source_file == "harvest.xlsx [soil]"], c("id", "ph"))
  expect_equal(unique(cols$sheet[cols$source_file == "harvest.xlsx [soil]"]), "soil")
  # the README and the codebook sheet are not data
  expect_false(any(grepl("README|vars", cols$source_file)))
  expect_false(any(c("about", "variable", "description") %in% cols$column_name))
  expect_setequal(cols$column_name[cols$source_file == "single.xlsx"], c("x", "y"))
  expect_equal(unique(cols$sheet[cols$source_file == "single.xlsx"]), "data")
  expect_true(is.na(unique(cols$sheet[cols$source_file == "plain.csv"])))
  # each sheet has its own preview, and a file counts once
  expect_true(all(c("harvest.xlsx [plants]", "harvest.xlsx [soil]", "single.xlsx") %in%
                    names(mo$previews)))
  expect_match(mo$summary_text %||% paste(mo$report, collapse = " "), "3 of them|from 3", all = FALSE)
})

test_that("a spreadsheet with only notes is still reported as before (#555)", {
  expect_true(all(metacheck:::.sheet_is_notes(c("README", "read me", " Notes ", "Metadata", "Codebook"))))
  expect_false(any(metacheck:::.sheet_is_notes(c("data", "notes_2020", "Sheet1"))))
  expect_null(metacheck:::.data_file_sheets("x.csv"))
})

test_that("a column of numbers skips the text work and gives the same results (#554)", {
  # a whole number of 13 or more digits can be a card number; its share of the
  # column counts every value, the ones not written as text too
  r <- data_check_pii_values(c(4111111111111111, rep(1.5, 2), NaN, NA))
  expect_true(r$problem)
  expect_match(r$message, "credit_card (1 value, 25%)", fixed = TRUE)
  # below 13 digits or with decimals it cannot
  expect_false(data_check_pii_values(c(123456789012, 1.5, 2.5))$problem)
  expect_false(data_check_pii_values(c(1234567890123.5, 2.5, 3.5))$problem)
  # fewer than three values are not looked at
  expect_false(data_check_pii_values(c(4111111111111111, NA))$problem)
  # a column of numbers or logicals names no files; one holding text does
  df <- data.frame(n = 1:10, l = rep(TRUE, 10), f = rep(c("a.csv", "b.R"), 5))
  expect_true(data_is_manifest(df, c("a.csv", "b.R")))
  expect_false(data_is_manifest(df[, c("n", "l")], c("1", "2", "a.csv")))
  # a column of numbers is never long free text; long text is
  expect_false(identical(data_col_type("v", rnorm(30))$col_type, "text"))
  long <- paste(rep("word", 12), collapse = " ")
  expect_equal(data_col_type("v", paste(long, seq_len(30)))$col_type, "text")
  # spaces are trimmed from text, and a number is written as before
  expect_equal(metacheck:::.text_counts(c(1.5, 1.5, 2))$values, c("1.5", "2"))
  expect_true(metacheck:::.plain_number(1:2))
  expect_false(metacheck:::.plain_number(as.Date("2020-01-01")))
})

test_that("a page of an R package's website is not taken for a rendered analysis", {
  # its help pages hold examples with their output; recovering them gave
  # scripts of up to 10 MB
  p <- withr::local_tempfile(fileext = ".html")
  writeLines(c("<!DOCTYPE html>",
               "<!-- Generated by pkgdown: do not edit by hand --><html><head></head><body>",
               "<pre class=\"r\"><code>plot(1)</code></pre></body></html>"), p)
  expect_true(is.na(metacheck:::.html_sniff_kind(p)))
  writeLines(c("<html><head><meta name=\"generator\" content=\"pandoc\" /></head><body>",
               "<pre class=\"r\"><code>plot(1)</code></pre></body></html>"), p)
  expect_equal(metacheck:::.html_sniff_kind(p), "rmd")
})

test_that("data_check finishes when the only file is an archive that cannot be opened (#703)", {
  d <- file.path(tempdir(), "dc_703"); unlink(d, recursive = TRUE); dir.create(d)
  withr::defer(unlink(d, recursive = TRUE))
  csv <- file.path(d, "a.csv"); zip <- file.path(tempdir(), "dc_703_full.zip")
  writeLines(paste(1:5000, collapse = ","), csv)
  utils::zip(zip, csv, flags = "-j -q")
  unlink(csv)
  # cut off: no central directory, as the zip of 10.5061/dryad.2959s
  writeBin(readBin(zip, "raw", 300), file.path(d, "data and scripts.zip"))
  unlink(zip)
  mo <- suppressMessages(module_run(test_paper("x"), "data_check", local_path = d, local_only = TRUE))
  expect_equal(nrow(mo$table), 0)
  expect_equal(mo$traffic_light, "yellow")
  expect_match(mo$summary_text, "1 archive in the repository could not be opened")
  expect_match(mo$summary_text, "We found no files to analyse.")
  expect_true(any(grepl("`data and scripts.zip` could not be opened (it is damaged or incomplete)",
                        mo$report, fixed = TRUE)))
  expect_equal(nrow(mo$summary_table), 1)
})

test_that("data_check and code_check refuse a repository over max_files_per_repo before reading its files (#702)", {
  d <- file.path(tempdir(), "dc_702"); unlink(d, recursive = TRUE); dir.create(d)
  withr::defer(unlink(d, recursive = TRUE))
  for (i in 1:5) writeLines(c("a,b", "1,2"), file.path(d, sprintf("d%d.csv", i)))
  writeLines("x <- 1", file.path(d, "a.R"))
  dc <- suppressMessages(suppressWarnings(
    module_run(test_paper("x"), "data_check", local_path = d, local_only = TRUE, max_files_per_repo = 3)))
  expect_equal(nrow(dc$table), 0)
  expect_equal(dc$traffic_light, "yellow")
  expect_match(dc$summary_text, "holds 6 files, exceeding the 3-file cap")
  cc <- suppressMessages(suppressWarnings(
    module_run(test_paper("x"), "code_check", local_path = d, local_only = TRUE, max_files_per_repo = 3)))
  expect_equal(nrow(cc$table), 0)
  expect_equal(cc$traffic_light, "yellow")
  expect_match(cc$summary_text, "holds 6 files, exceeding the 3-file cap")
  # under the default (100,000) nothing is refused
  dc <- suppressMessages(module_run(test_paper("x"), "data_check", local_path = d, local_only = TRUE))
  expect_gt(nrow(dc$table), 0)
  expect_equal(nrow(.repos_over_count(data.frame(repo_url = c("a", "a", "b")), 1)), 1)
  expect_equal(nrow(.repos_over_count(data.frame(repo_url = "a"), Inf)), 0)
})

test_that("the checks after data_check name a repository it refused for its number of files (#706)", {
  p <- test_paper("x")
  msg <- .repo_count_message("https://doi.org/10.5281/zenodo.3826426", 369548, 100000)
  refused <- data.frame(repo_url = "https://doi.org/10.5281/zenodo.3826426", n_files = 369548L, message = msg)
  none <- data.frame(paper_id = character(0), file_name = character(0), file_path = character(0),
                     repo_url = character(0), file_url = character(0), file_location = character(0),
                     file_size = numeric(0))
  dc <- structure(list(module = "data_check", paper = p, table = none, structure = none,
                       count_refused = refused, traffic_light = "yellow",
                       summary_table = data.frame(paper_id = p$paper_id), prev_outputs = list()),
                  class = "metacheck_module_output")
  cc <- suppressMessages(module_run(dc, "code_check", download = FALSE))
  expect_equal(cc$traffic_light, "yellow")
  expect_match(cc$summary_text, "holds 369548 files, exceeding the 100000-file cap", fixed = TRUE)
  expect_equal(cc$count_refused$repo_url, refused$repo_url)
  cb <- suppressMessages(module_run(dc, "codebook_check"))
  expect_equal(cb$traffic_light, "yellow")
  expect_match(cb$summary_text, "exceeding the 100000-file cap", fixed = TRUE)
  ps <- suppressMessages(module_run(dc, "psychds_check"))
  expect_equal(ps$traffic_light, "yellow")
  expect_match(ps$summary_text, "exceeding the 100000-file cap", fixed = TRUE)
  rc <- suppressMessages(module_run(cc, "reproducibility_check", execute = FALSE))
  expect_equal(rc$traffic_light, "yellow")
  expect_match(rc$summary_text, "exceeding the 100000-file cap", fixed = TRUE)
  # nothing refused: as before
  expect_null(.count_refused_note("x", refused[0, ]))
  expect_equal(nrow(.count_refused_add(refused, refused)), 1)
  expect_equal(nrow(.count_refused_add(refused[0, ], NULL)), 0)
})

test_that("reproducibility_check runs when code_check's files_written holds only NA (#695, point 41)", {
  # a paper with only a JASP file: the column is logical, and strsplit() stopped
  # on it with "non-character argument" (mp20202538)
  p <- test_paper("x")
  ct <- data.frame(paper_id = p$paper_id, file_name = "a.jasp", file_path = "a.jasp",
                   repo_url = "r", language = "JASP", files_written = NA)
  cc <- structure(list(module = "code_check", paper = p, table = ct,
                       summary_table = data.frame(paper_id = p$paper_id), prev_outputs = list()),
                  class = "metacheck_module_output")
  expect_no_error(rc <- suppressMessages(module_run(cc, "reproducibility_check", execute = FALSE)))
  expect_false(identical(rc$traffic_light, "fail"))
})

test_that(".data_group_from_path() reads only paths that can hold a study label, with the same results (#702)", {
  p <- c("Study 1/data.csv", "pilot/x.csv", "Pilot Study 1A/a.csv", "exp2/b.csv", "text1.csv",
         "study2_2019.csv", "a/b/c", NA, "", "index2.csv", "Study 1/data.csv")
  expect_equal(.data_group_from_path(p),
               c("ex1", "pilot1", "pilot1a", "ex2", NA, "ex2", NA, NA, NA, NA, "ex1"))
  expect_equal(.data_group_from_path(character(0)), character(0))
})

test_that("data_check counts a Git LFS pointer once when a file listing is set aside", {
  llm_use(FALSE)
  # after a table that lists the other files was set aside as documentation,
  # the pointer was counted again as a file that was "not downloaded"
  d <- withr::local_tempdir()
  writeLines(c("version https://git-lfs.github.com/spec/v1", "oid sha256:ab", "size 734003200"),
             file.path(d, "large_data.csv"))
  utils::write.csv(data.frame(id = 1:12, score = 12:1), file.path(d, "study1.csv"),
                   row.names = FALSE)
  writeLines("notes", file.path(d, "notes.txt"))
  utils::write.csv(data.frame(type = c("data", "data", "doc"),
                              file = c("large_data.csv", "study1.csv", "notes.txt")),
                   file.path(d, "files.csv"), row.names = FALSE)
  dc <- suppressMessages(module_run(test_paper("x"), "data_check", local_path = d, local_only = TRUE))
  expect_match(dc$summary_text, "1 file is a Git LFS pointer")
  expect_no_match(dc$summary_text, "not downloaded")
})

test_that("data_check names Git LFS pointers and opens zips inside zips (#700)", {
  d <- file.path(tempdir(), "dc700"); unlink(d, recursive = TRUE); dir.create(d)
  withr::defer(unlink(d, recursive = TRUE))
  writeLines(c("version https://git-lfs.github.com/spec/v1", "oid sha256:ab", "size 734003200"),
             file.path(d, "large_data.csv"))
  # nested.zip holds level1.csv and level1.zip, which holds level2.csv
  w <- file.path(tempdir(), "dc700_build"); unlink(w, recursive = TRUE); dir.create(w)
  withr::defer(unlink(w, recursive = TRUE))
  writeLines(c("a,b", "1,2"), file.path(w, "level2.csv"))
  writeLines(c("c,d", "3,4"), file.path(w, "level1.csv"))
  withr::with_dir(w, {
    utils::zip("level1.zip", "level2.csv", flags = "-q")
    utils::zip(file.path(d, "nested.zip"), c("level1.csv", "level1.zip"), flags = "-q")
  })
  dc <- suppressMessages(module_run(test_paper("x"), "data_check", local_path = d, local_only = TRUE))
  expect_match(dc$summary_text, "1 file is a Git LFS pointer")
  expect_equal(dc$traffic_light, "yellow")
  expect_true(all(c("level1.csv", "level2.csv") %in% dc$structure$file_name))
})

test_that("unnamed, empty columns at the right end of a table are left out (#695, point 31)", {
  d <- data.frame(a = 1:3, b = c("x", NA, ""), V3 = NA, V4 = c("", " ", NA))
  out <- .drop_trailing_blank_cols(d)
  expect_equal(names(out), c("a", "b"))
  expect_equal(attr(out, "blank_cols_dropped"), 2)
  # one with a name or a value stops it; so does a column in the middle
  expect_equal(names(.drop_trailing_blank_cols(data.frame(a = 1:3, V2 = NA, keep = 1:3, V4 = NA))),
               c("a", "V2", "keep"))
  expect_equal(names(.drop_trailing_blank_cols(data.frame(a = 1:3, named_empty = NA))), c("a", "named_empty"))
  # read from a file, as a spreadsheet export with every column gives it
  f <- withr::local_tempfile(fileext = ".csv")
  writeLines(c(paste0("id,score", strrep(",", 50)), paste0("1,3", strrep(",", 50)), paste0("2,4", strrep(",", 50))), f)
  expect_equal(ncol(data_read_head(f, n_rows = Inf)), 2)
})

test_that("tables beyond max_previews_size are kept with their first 1000 rows (#733)", {
  llm_use(FALSE)
  d <- withr::local_tempdir()
  dir.create(file.path(d, "data"))
  set.seed(4)
  for (s in 1:2) {
    df <- data.frame(participant_id = 1:1500, rt = round(rnorm(1500, 600, 80)),
                     age = sample(18:60, 1500, TRUE))
    utils::write.csv(df, file.path(d, "data", paste0("study", s, ".csv")), row.names = FALSE)
  }

  # by default both tables are kept whole
  mo <- module_run(test_paper("x"), "data_check", local_path = d, local_only = TRUE)
  expect_equal(unname(vapply(mo$previews, nrow, integer(1))), c(1500L, 1500L))
  expect_equal(nrow(mo$previews_partial), 0L)

  # room for one table and a half: the second is kept with its first 1000 rows
  one_mb <- as.numeric(utils::object.size(mo$previews[[1]])) / 1e6
  mo <- module_run(test_paper("x"), "data_check", local_path = d, local_only = TRUE,
                   max_previews_size = 1.5 * one_mb)
  expect_equal(unname(vapply(mo$previews, nrow, integer(1))), c(1500L, 1000L))
  expect_equal(mo$previews_partial$source_file, names(mo$previews)[2])
  expect_equal(mo$previews_partial$n_rows, 1500L)
  expect_equal(mo$previews_partial$kept_rows, 1000L)
  # its columns are still described from all its rows
  partial <- mo$table[mo$table$source_file == names(mo$previews)[2], ]
  expect_true(all(partial$n == 1500))
  expect_true(any(grepl("could not be kept whole in memory", mo$report, fixed = TRUE)))

  # with no room at all, each table keeps its first 1000 rows
  mo <- module_run(test_paper("x"), "data_check", local_path = d, local_only = TRUE,
                   max_previews_size = 0)
  expect_equal(unname(vapply(mo$previews, nrow, integer(1))), c(1000L, 1000L))
})

test_that("data_check checks both of two columns that have the same name", {
  llm_use(FALSE)
  # the second "contact" column holds e-mail addresses; the values of the
  # first column were checked twice and those of the second never
  d <- withr::local_tempdir()
  dir.create(file.path(d, "data"))
  writeLines(c("id,contact,contact,score,age",
               paste0(1:12, ",none,person", 1:12, "@example.org,", 1:12, ",", 20 + 1:12)),
             file.path(d, "data", "d.csv"))

  mo <- module_run(test_paper("x"), "data_check", local_path = d, local_only = TRUE)
  expect_equal(mo$table$column_name, c("id", "contact", "contact", "score", "age"))
  pii <- mo$findings[mo$findings$check == "Personal info (values)", ]
  expect_equal(pii$column, "contact")
  expect_equal(mo$demographics$column, "age")
})

test_that("data_check checks a trial-level file it can read like other data files (DC-3)", {
  llm_use(FALSE)
  # a jsPsych file was held out of every check, though nothing else read it:
  # its column of e-mail addresses was not reported
  d <- withr::local_tempdir()
  dir.create(file.path(d, "data"))
  writeLines(c("rt,trial_type,trial_index,email",
               paste0(500 + 1:12, ",html-keyboard-response,", 0:11, ",person", 1:12, "@example.org")),
             file.path(d, "data", "task.csv"))
  # an Inquisit file is not read as a table: recognised, and said to be unchecked
  writeLines(c(paste("date", "time", "subject", "blockcode", "trialcode", "latency", sep = "\t"),
               paste(1, 2, 3, "b", "t", 400, sep = "\t")), file.path(d, "data", "task.iqdat"))

  mo <- module_run(test_paper("x"), "data_check", local_path = d, local_only = TRUE)
  expect_equal(mo$summary_table$data_file_n, 1)
  expect_equal(mo$summary_table$column_n, 4)
  pii <- mo$findings[mo$findings$column %in% "email", ]
  expect_true(all(pii$source_file == "task.csv"))
  expect_true("Personal info (values)" %in% pii$check)
  expect_match(mo$summary_text, "2 trial-level data files", fixed = TRUE)
  expect_match(mo$summary_text, "they are checked like other data files", fixed = TRUE)
  expect_match(mo$summary_text, "1 of them is in a format we cannot read as a table, so it was not checked",
               fixed = TRUE)
})

test_that("a codebook column 'scoring' is a coding-instruction column only (DC-16)", {
  cols <- c("variable", "label", "scoring")
  expect_true(is.na(.find_value_label_col(cols)))
  expect_equal(.find_coding_instruction_col(cols), "scoring")
  # the value-label names still count
  expect_equal(.find_value_label_col(c("variable", "values", "scoring")), "values")
  expect_equal(.find_value_label_col(c("variable", "Value Labels")), "Value Labels")
})

test_that(".col_shape_level gives the shape, and a level only with evidence", {
  set.seed(1)
  n <- 40
  d <- data.frame(
    pid = sprintf("P%03d", seq_len(n)),
    row = seq_len(n),
    rt_ms = sample(200:2000, n),
    half = rep(c("a", "b"), each = n / 2),
    good = sample(1:7, n, TRUE), moral = sample(1:7, n, TRUE),
    kind = sample(1:7, n, TRUE), fair = sample(1:7, n, TRUE),
    children = sample(0:4, n, TRUE),
    score = round(stats::rnorm(n), 2),
    stringsAsFactors = FALSE)
  d$good[1:2] <- c(1, 7); d$moral[1:2] <- c(1, 7)
  d$kind[1:2] <- c(1, 7); d$fair[1:2] <- c(1, 7)
  tmp <- withr::local_tempdir()
  dir.create(file.path(tmp, "data"))
  utils::write.csv(d, file.path(tmp, "data", "study.csv"), row.names = FALSE)
  withr::local_options(metacheck.llm.use = FALSE)
  res <- suppressMessages(module_run(test_paper("x"), "data_check",
                                     local_path = tmp, local_only = TRUE))
  cols <- res$table
  get <- function(v, what) cols[[what]][cols$column_name == v]
  expect_false(anyNA(cols$measurement_level))
  # every value differs: text, or whole numbers without gaps
  expect_equal(get("pid", "shape"), "all different")
  expect_equal(get("pid", "role"), "identifier")
  expect_equal(get("row", "role"), "identifier")
  # whole numbers that all differ but have gaps are a measure
  expect_equal(get("rt_ms", "role"), "measure")
  # every value equally often: set by the design
  expect_equal(get("half", "shape"), "two values")
  expect_equal(get("half", "role"), "design")
  # four neighbouring columns with the same range are rating items
  for (v in c("good", "moral", "kind", "fair")) {
    expect_equal(get(v, "shape"), "few whole numbers")
    expect_equal(get(v, "measurement_level"), "ordinal")
    expect_equal(get(v, "level_source"), "neighbouring columns with the same range")
  }
  # a few whole numbers on their own: rating, codes or count, so unknown
  expect_equal(get("children", "measurement_level"), "unknown")
  expect_equal(get("children", "level_source"), "none")
  # decimals: interval or ratio, not known which
  expect_equal(get("score", "shape"), "signed numbers")
  expect_equal(get("score", "measurement_level"), "continuous")

  # fewer than 30 values: the shape cannot be told
  few <- .col_shape_level(data.frame(
    representation = "numeric", measurement_level = NA_character_,
    role = "measure", n = 10L, n_unique = 5L, min = 1, max = 5, whole = TRUE,
    stringsAsFactors = FALSE))
  expect_equal(few$shape, "too few values")
  expect_equal(few$measurement_level, "unknown")
})

test_that("data_check finds codes paired with text, scale scores and the unit of a table", {
  withr::local_options(metacheck.llm.use = FALSE)
  set.seed(3)
  n_p <- 20; n_t <- 6
  long <- data.frame(
    row = seq_len(n_p * n_t),
    subjID = rep(sprintf("s%02d", seq_len(n_p)), each = n_t),
    age = rep(sample(18:60, n_p, TRUE), each = n_t),
    sex = rep(sample(c("f", "m"), n_p, TRUE), each = n_t),
    cnd = rep(c(1, 2, 3), times = n_p * n_t / 3),
    cond = rep(c("low", "middle", "high"), times = n_p * n_t / 3),
    yes_no = rep(c(0, 1), times = n_p * n_t / 2),
    answer = rep(c("no", "yes"), times = n_p * n_t / 2),
    rt = round(stats::runif(n_p * n_t, 300, 900)),
    stringsAsFactors = FALSE)
  items <- as.data.frame(matrix(sample(1:5, 60 * 4, TRUE), ncol = 4,
                                dimnames = list(NULL, paste0("rse_", 1:4))))
  wide <- cbind(data.frame(Response.ID = sprintf("R_%03d", 1:60), stringsAsFactors = FALSE),
                items, rse_mean = round(rowMeans(items), 2), rse_total = rowSums(items),
                other = round(stats::rnorm(60), 2))
  d <- withr::local_tempdir()
  dir.create(file.path(d, "data"))
  utils::write.csv(long, file.path(d, "data", "long.csv"), row.names = FALSE)
  utils::write.csv(wide, file.path(d, "data", "wide.csv"), row.names = FALSE)
  utils::write.csv(wide[1:10, ], file.path(d, "data", "small.csv"), row.names = FALSE)
  # every participant answers every item: neither identifier is the unit alone
  crossed <- expand.grid(item_id = sprintf("word%02d", 1:12), subjID = sprintf("s%02d", 1:10),
                         stringsAsFactors = FALSE)
  crossed$frequency <- rep(round(stats::runif(12, 1, 7), 2), times = 10)
  crossed$rt <- round(stats::runif(120, 300, 900))
  utils::write.csv(crossed, file.path(d, "data", "crossed.csv"), row.names = FALSE)
  # two participants in each group: the group's identifier repeats, and a
  # text column of codes differs in every row
  dyads <- data.frame(label = sprintf("p%03d", 1:80), group_id = rep(sprintf("g%02d", 1:40), each = 2),
                      comment = sprintf("answer number %d of the session", 1:80),
                      payoff = round(stats::runif(80), 2), stringsAsFactors = FALSE)
  utils::write.csv(dyads, file.path(d, "data", "dyads.csv"), row.names = FALSE)
  # ... but not a column of sentences that differs in every row
  utils::write.csv(dyads[-1], file.path(d, "data", "groups.csv"), row.names = FALSE)
  cols <- suppressMessages(module_run(test_paper("x"), "data_check",
                                      local_path = d, local_only = TRUE))$table
  get <- function(file, v, what) cols[[what]][basename(cols$source_file) == file & cols$column_name == v]

  # codes that pair one to one with a text column are categories, with labels
  expect_equal(get("long.csv", "cnd", "labels_from"), "cond")
  expect_equal(get("long.csv", "cnd", "measurement_level"), "nominal")
  expect_equal(get("long.csv", "cnd", "level_source"), "pairs one to one with a text column")
  expect_equal(jsonlite::fromJSON(get("long.csv", "cnd", "paired_labels")),
               list(`1` = "low", `2` = "middle", `3` = "high"))
  # two values pair by coincidence too often: not used
  expect_true(is.na(get("long.csv", "yes_no", "labels_from")))

  # a column that equals the mean or the sum of the items is their score
  expect_equal(get("wide.csv", "rse_mean", "score_of"), "mean of 4 items: rse_1 to rse_4")
  expect_equal(get("wide.csv", "rse_total", "score_of"), "sum of 4 items: rse_1 to rse_4")
  expect_equal(get("wide.csv", "rse_total", "measurement_level"), "continuous")
  expect_equal(get("wide.csv", "rse_total", "level_source"), "equals the mean or sum of items")
  expect_true(is.na(get("wide.csv", "other", "score_of")))

  # the unit: an identifier by its name ("subjID", "Response.ID"); the row
  # number, which also differs in every row, decides nothing
  expect_equal(unique(cols$table_kind[basename(cols$source_file) == "long.csv"]), "several rows per unit")
  expect_equal(get("long.csv", "rt", "unit_column"), "subjID")
  expect_equal(get("long.csv", "rt", "rows_per_unit"), n_t)
  expect_equal(get("long.csv", "rt", "unit_evidence"), "identifier by its name")
  # two identifiers that repeat are units together, when they tell the rows apart
  expect_equal(get("crossed.csv", "rt", "table_kind"), "one row per combination of units")
  expect_equal(get("crossed.csv", "rt", "unit_column"), "item_id + subjID")
  expect_equal(get("crossed.csv", "rt", "rows_per_unit"), 1)
  expect_match(get("crossed.csv", "rt", "unit_evidence"), "together they tell 100% of the rows apart")
  expect_equal(get("wide.csv", "other", "table_kind"), "one row per unit")
  expect_equal(get("wide.csv", "other", "unit_column"), "Response.ID")
  expect_equal(get("small.csv", "other", "table_kind"), "few rows")
  # a text column of codes that differs in every row comes before an
  # identifier that repeats; a column of sentences does not
  expect_equal(get("dyads.csv", "payoff", "table_kind"), "one row per unit")
  expect_equal(get("dyads.csv", "payoff", "unit_column"), "label")
  expect_equal(get("dyads.csv", "payoff", "unit_evidence"), "every value differs")
  expect_equal(get("groups.csv", "payoff", "table_kind"), "several rows per unit")
  expect_equal(get("groups.csv", "payoff", "unit_column"), "group_id")
})

test_that("data_check finds recoded copies, and scores of items of which some were reversed", {
  withr::local_options(metacheck.llm.use = FALSE)
  withr::local_seed(11)
  n <- 80
  trait <- stats::rnorm(n)
  key <- c(1, -1, 1, -1, -1, 1, 1)          # items 2, 4 and 5 are worded the other way
  items <- sapply(key, function(s) pmin(5, pmax(1, round(3 + s * trait + stats::rnorm(n, 0, .7)))))
  colnames(items) <- paste0("bsc", 1:7)
  scored <- items
  scored[, key < 0] <- 6 - scored[, key < 0]
  dat <- data.frame(id = sprintf("p%02d", 1:n), items,
                    bscr2 = 6 - items[, 2], bscr4 = 6 - items[, 4], bscr5 = 6 - items[, 5],
                    bsc_mean = round(rowMeans(scored), 2),
                    group = sample(1:3, n, TRUE), session = sample(1:3, n, TRUE),
                    stringsAsFactors = FALSE)
  dat$group_c <- dat$group - 2
  # the answers to item 1 as text beside their codes
  dat$bsc1_text <- c("never", "rarely", "sometimes", "often", "always")[dat$bsc1]
  d <- withr::local_tempdir()
  utils::write.csv(dat, file.path(d, "scales.csv"), row.names = FALSE)
  cols <- suppressMessages(module_run(test_paper("x"), "data_check",
                                      local_path = d, local_only = TRUE))$table
  get <- function(v, what) cols[[what]][cols$column_name == v]

  # a reversed item stored beside the raw one is its copy, and says how;
  # the copy is the column whose name is the other's name with a tag
  expect_equal(get("bscr2", "copy_of"), "bsc2")
  expect_equal(get("bscr2", "copy_how"), "reversed: 6 - x")
  expect_equal(get("group_c", "copy_of"), "group")
  expect_equal(get("group_c", "copy_how"), "shifted: x - 2")
  expect_true(is.na(get("bsc2", "copy_of")))
  expect_true(is.na(get("session", "copy_of")))
  # a text column is the copy of the codes it labels
  expect_equal(get("bsc1_text", "copy_of"), "bsc1")
  expect_match(get("bsc1_text", "copy_how"), "^labels: 1 = never, 2 = rarely")
  # a mean taken after reversing items 2, 4 and 5 is the score of the block
  expect_equal(get("bsc_mean", "score_of"),
               "mean of 7 items, 3 reversed (bsc2, bsc4, bsc5): bsc1 to bsc7")

  # two page timers that are empty in the same rows (the other condition's
  # respondents) and differ in every row with a value are not copies
  t1 <- c(round(stats::runif(40, 1, 60), 3), rep(NA, 120))
  t2 <- c(t1[1:40] + round(stats::runif(40, 0, 5), 3), rep(NA, 120))
  rc <- metacheck:::.recoded_copies(data.frame(Q3_First_Click = t1, Q3_Last_Click = t2),
                                    c(TRUE, TRUE), c(40L, 40L), 160L)
  expect_true(all(is.na(rc$copy_of)))

  # how a copy recodes, directly
  expect_equal(metacheck:::.copy_how(1:5, c(2, 4, 6, 8, 10)), "linear: 0 + 2 x")
  expect_equal(metacheck:::.copy_how(1:3, c(0, 1, 1.5)), "recoded: 1 = 0, 2 = 1, 3 = 1.5")
  expect_equal(metacheck:::.copy_how(c(1, 2, NA), c(1, 2, 3)), "identical")

  # codebook_check: the copies form no scale of their own, and no scale holds
  # a copy or the score; the original items stay together
  mo <- suppressMessages(report_module_run(test_paper("x"), c("data_check", "codebook_check"),
                                    args = list(data_check = list(local_path = d, local_only = TRUE),
                                                codebook_check = list(extract_scales = TRUE))))
  scale_items <- lapply(mo$codebook_check$scales_osd, function(o)
    vapply(o$definition$items, function(it) it$id, ""))
  expect_false(any(c("bscr2", "bscr4", "bscr5", "bsc_mean") %in% unlist(scale_items)))
  expect_true(any(vapply(scale_items, function(x) all(paste0("bsc", 1:7) %in% x), logical(1))))

  # the same in an SPSS file, where the items are numbers with value labels
  skip_if_not_installed("haven")
  d2 <- withr::local_tempdir()
  sav <- dat[, c("id", paste0("bsc", 1:7), "bscr2", "bscr4", "bscr5", "bsc_mean")]
  for (v in c(paste0("bsc", 1:7), "bscr2", "bscr4", "bscr5"))
    sav[[v]] <- haven::labelled(as.numeric(sav[[v]]), c(never = 1, always = 5))
  haven::write_sav(sav, file.path(d2, "scales.sav"))
  cols2 <- suppressMessages(module_run(test_paper("x"), "data_check",
                                       local_path = d2, local_only = TRUE))$table
  expect_equal(cols2$copy_of[cols2$column_name == "bscr4"], "bsc4")
  expect_equal(cols2$score_of[cols2$column_name == "bsc_mean"],
               "mean of 7 items, 3 reversed (bsc2, bsc4, bsc5): bsc1 to bsc7")
})

test_that("the header row is found below titles, banners and group labels", {
  rows_of <- function(...) lapply(list(...), as.character)

  # header on the first row: nothing changes
  plain <- rows_of(c("id", "rt", "acc"), c(1, 512, 1), c(2, 640, 0), c(3, 498, 1))
  expect_equal(.detect_header_row(plain)$header_row, 1L)
  # a file of numbers without a header: no row of data becomes the header
  numbers <- rows_of(c(1, 1, 3, 2), c(2, 1, 4, 2), c(3, 2, 3, 1), c(4, 2, 1, 1))
  expect_equal(.detect_header_row(numbers)$header_row, 1L)
  # a table of text with its header on the first row
  text <- rows_of(c("author", "design", "country"), c("Barry", "review", "USA"),
                  c("Lee", "trial", "Korea"), c("Smit", "review", "NL"))
  expect_equal(.detect_header_row(text)$header_row, 1L)

  # a title above the header of a table of numbers (found before as well)
  titled <- rows_of(c("Exported by lab software", "", ""), c("id", "rt", "acc"),
                    c(1, 512, 1), c(2, 640, 0), c(3, 498, 1))
  expect_equal(.detect_header_row(titled)$header_row, 2L)
  # a banner, one label repeated over the columns (found before as well)
  banner <- rows_of(c("CDA", "CDA", "CDA", "CDA"), c("Participant", "Reject", "-100", "0"),
                    c(1, 0, 0.2, 0.4), c(2, 0, 0.1, 0.3), c(3, 1, 0.5, 0.2))
  expect_equal(.detect_header_row(banner)$header_row, 2L)

  # titles and an empty row above the header of a table of text
  text_titled <- rows_of(c("Table 1", "", "", ""), c("Study characteristics", "", "", ""),
                         c("", "", "", ""), c("Author", "Design", "Level", "Country"),
                         c("Barry", "review", "school", "USA"), c("Lee", "trial", "home", "Korea"),
                         c("Smit", "review", "school", "NL"))
  det <- .detect_header_row(text_titled)
  expect_equal(det$header_row, 4L)
  expect_equal(det$data_row, 5L)
  expect_null(det$names)
  # ... but not the first line of a block of notes, which names fewer columns
  # than a row below it fills
  notes <- rows_of(c("About this study", "", ""), c("Start", "April 2022", ""),
                   c("End", "May 2023", ""), c("Instrument", "Source", "Translation"),
                   c("Sleep", "adapted", "own"))
  expect_equal(.detect_header_row(notes)$header_row, 1L)
  # ... and not when the row below the title holds a number: that is data
  text_data <- rows_of(c("Table 1", "", "", ""), c("Barry", "2015", "school", "USA"),
                       c("Lee", "2016", "home", "Korea"), c("Smit", "2017", "school", "NL"))
  expect_equal(.detect_header_row(text_data)$header_row, 1L)

  # a header of two rows: group labels above names that repeat in each group
  two_rows <- rows_of(c("ID", "Easy", "", "", "Hard", "", ""),
                      c("", "M", "SD", "N", "M", "SD", "N"),
                      c(1, 0.5, 0.1, 20, 0.7, 0.2, 21), c(2, 0.4, 0.2, 22, 0.6, 0.1, 19),
                      c(3, 0.6, 0.1, 21, 0.8, 0.3, 20))
  det <- .detect_header_row(two_rows)
  expect_equal(det$header_row, 2L)
  expect_equal(det$names, c("ID", "Easy: M", "Easy: SD", "Easy: N", "Hard: M", "Hard: SD", "Hard: N"))

  # a header of three rows: a column without a name in the row of names takes
  # the nearest label above it (not the title, which names no column)
  three_rows <- rows_of(c("Results of the first task", "", "", "", "", "", ""),
                        c("Participant", "Minutes", "Accuracy", "", "", "", ""),
                        c("", "", "Old", "", "New", "", ""),
                        c("", "", "small", "large", "small", "large", "all"),
                        c("p1", 25, 0.5, 0.6, 0.7, 0.8, 0.65), c("p2", 31, 0.4, 0.5, 0.6, 0.7, 0.55),
                        c("p3", 28, 0.6, 0.7, 0.8, 0.9, 0.75))
  det <- .detect_header_row(three_rows)
  expect_equal(det$header_row, 4L)
  expect_equal(det$names, c("Participant", "Minutes", "Old: small", "Old: large",
                            "New: small", "New: large", "all"))

  # a row of question texts between the header and the data is left out, and
  # names the column the header has no name for
  labelled <- rows_of(c("pid", "", "q1", "q2"), c("", "choice", "How important is a?", "How important is b?"),
                      c(1, 2, 3, 4), c(2, 1, 5, 4), c(3, 2, 2, 1), c(4, 1, 3, 3))
  # (the header is on the first row here: the rule leaves such a table alone)
  expect_equal(.detect_header_row(labelled)$header_row, 1L)
  labelled <- c(rows_of(c("", "Ratings of the first task", "", "")), labelled)
  det <- .detect_header_row(labelled)
  expect_equal(det$header_row, 2L)
  expect_equal(det$data_row, 4L)
  expect_equal(det$names, c("pid", "choice", "q1", "q2"))
})

test_that("a table is read with the names of a header of two rows", {
  want <- c("ID", "Easy: M", "Easy: SD", "Easy: N", "Hard: M", "Hard: SD", "Hard: N")
  df <- data.frame(a = c("", "1", "2", "3"), b = c("M", "0.5", "0.4", "0.6"),
                   c = c("SD", "0.1", "0.2", "0.1"), d = c("N", "20", "22", "21"),
                   e = c("M", "0.7", "0.6", "0.8"), f = c("SD", "0.2", "0.1", "0.3"),
                   g = c("N", "21", "19", "20"), stringsAsFactors = FALSE)
  raw <- c(list(c("ID", "Easy", "", "", "Hard", "", "")),
           lapply(seq_len(nrow(df)), function(i) as.character(df[i, ])))
  res <- data_promote_header_row(df, raw_rows = raw)
  expect_equal(res$promoted, 1L)
  expect_equal(names(res$df), want)
  expect_equal(nrow(res$df), 3L)
  expect_true(all(vapply(res$df, is.numeric, logical(1))))

  skip_if_not_installed("writexl")
  skip_if_not_installed("readxl")
  f <- tempfile(fileext = ".xlsx")
  on.exit(unlink(f))
  sheet <- as.data.frame(do.call(rbind, c(
    list(c("Results of the first study", "", "", "", "", "", ""), c("ID", "Easy", "", "", "Hard", "", ""),
         c("", "M", "SD", "N", "M", "SD", "N")),
    lapply(1:8, function(i) c(i, 0.5 + i / 100, 0.1, 20 + i, 0.7 + i / 100, 0.2, 30 + i)))),
    stringsAsFactors = FALSE)
  writexl::write_xlsx(sheet, f, col_names = FALSE)
  got <- data_read_head(f, n_rows = Inf)
  expect_equal(names(got), want)
  expect_equal(nrow(got), 8L)
  # (the cells of this file are text: the values are the numbers written)
  expect_equal(as.numeric(got$ID), 1:8)
  expect_equal(as.numeric(got[["Hard: N"]]), 31:38)
})

test_that("data files are not read once the time for reading a paper's files is used up (#839)", {
  # Checks of deposits with 974 to 9,841 data files were stopped from outside
  # at the end of the reading loop. The files not read by then are named.
  llm_use(FALSE)
  d <- withr::local_tempdir()
  for (i in 1:3)
    utils::write.csv(data.frame(id = 1:5, score = 5:1), file.path(d, sprintf("data%d.csv", i)),
                     row.names = FALSE)
  all_read <- module_run(test_paper("x"), "data_check", local_path = d, local_only = TRUE)
  expect_equal(length(unique(all_read$table$source_file)), 3)
  expect_true(all(is.na(all_read$structure$not_read_reason)))
  expect_false(any(grepl("metacheck.max_read_time", all_read$report, fixed = TRUE)))

  # no time at all: the first file is read, the others are not
  withr::local_options(metacheck.max_read_time = 0)
  late <- module_run(test_paper("x"), "data_check", local_path = d, local_only = TRUE)
  expect_equal(length(unique(late$table$source_file)), 1)
  expect_equal(sum(grepl("metacheck.max_read_time", late$structure$not_read_reason, fixed = TRUE)), 2)
  expect_true(any(grepl("2 data files were not read, because the 0 minutes for reading",
                        late$report, fixed = TRUE)))

  # no limit
  withr::local_options(metacheck.max_read_time = Inf)
  unlimited <- module_run(test_paper("x"), "data_check", local_path = d, local_only = TRUE)
  expect_equal(length(unique(unlimited$table$source_file)), 3)
})

test_that("data_check does not download the files of installed software (#920)", {
  # a committed node_modules folder held 19,426 of a repository's 24,021
  # files, on which data_check spent its 15 minutes of downloading
  llm_use(FALSE)
  paper <- test_paper()
  files <- c("data.csv", "README.md",
             "node_modules/seedrandom/test/data.csv",
             "node_modules/seedrandom/README.md",
             "node_modules/seedrandom/package.json")
  tbl <- data.frame(paper_id = paper_id(paper), repo_url = "https://github.com/a/b",
                    file_name = basename(files), file_path = files,
                    file_url = paste0("https://raw.githubusercontent.com/a/b/HEAD/", files),
                    file_location = NA_character_, file_size = 100)
  asked <- character(0)
  local_mocked_bindings(download_repo_files = function(files, ...) {
    asked <<- c(asked, files$file_path)
    files
  })
  fake <- structure(list(module = "repo_check", table = tbl, paper = paper,
                         summary_table = data.frame(paper_id = paper_id(paper))),
                    class = "metacheck_module_output")
  mo <- suppressMessages(suppressWarnings(module_run(fake, "data_check")))
  expect_true(all(c("data.csv", "README.md") %in% asked))
  expect_false(any(grepl("node_modules", asked)))
  soft <- grepl("node_modules", mo$structure$file_path)
  expect_true(all(mo$structure$data_type[soft] == "materials"))
  # only the authors' own data file is counted as not read
  expect_match(mo$summary_text, "1 tabular data file could not be read", fixed = TRUE)

  # not with download = "all" either
  asked <- character(0)
  mo <- suppressMessages(suppressWarnings(
    module_run(fake, "data_check", download = "all", skip_types = character(0))))
  expect_true("data.csv" %in% asked)
  expect_false(any(grepl("node_modules", asked)))

  # nor when the code will run
  withr::local_options(metacheck.download_for_run = TRUE)
  asked <- character(0)
  mo <- suppressMessages(suppressWarnings(module_run(fake, "data_check")))
  expect_true("data.csv" %in% asked)
  expect_false(any(grepl("node_modules", asked)))
})
