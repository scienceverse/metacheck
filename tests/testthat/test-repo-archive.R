# A small repository folder with every kind of file the archive treats
# differently. Made here, so no test depends on a download.
make_repo <- function(dir) {
  dir.create(file.path(dir, "data"), recursive = TRUE)
  dir.create(file.path(dir, "code"))
  utils::write.csv(datasets::iris, file.path(dir, "data", "iris.csv"), row.names = FALSE)
  saveRDS(datasets::mtcars, file.path(dir, "data", "mtcars.rds"))
  cars <- datasets::cars
  save(cars, file = file.path(dir, "data", "cars.RData"))
  con <- gzfile(file.path(dir, "data", "notes.txt.gz"), "wb", compression = 9)
  writeLines(rep("a line of text", 200), con)
  close(con)
  writeLines(c("x <- read.csv('data/iris.csv')", "summary(x)"), file.path(dir, "code", "analysis.R"))
  writeLines("About these files", file.path(dir, "README.md"))
  file.create(file.path(dir, "data", "empty.csv"))
  writeBin(as.raw(c(0x89, 0x50, 0x4e, 0x47, 1:50)), file.path(dir, "figure1.png"))
  writeBin(as.raw(sample(0:255, 500, replace = TRUE)), file.path(dir, "sound.wav"))
  invisible(dir)
}

test_that("an archive restores every stored file byte for byte", {
  repo <- make_repo(withr::local_tempdir())
  arc <- file.path(withr::local_tempdir(), "archive")
  x <- repo_archive_pack(repo, arc, quiet = TRUE)

  expect_setequal(x$path[!x$keep], c("figure1.png", "sound.wav"))
  expect_true(all(x$reason[!x$keep] == "image, sound or video"))
  expect_true(all(x$keep[x$path != "figure1.png" & x$path != "sound.wav"]))

  # R's own gzip-wrapped files are stored without their wrapping
  form <- stats::setNames(x$form, x$path)
  expect_equal(form[["data/mtcars.rds"]], "gzip")
  expect_equal(form[["data/cars.RData"]], "gzip")
  expect_equal(form[["data/notes.txt.gz"]], "gzip")
  expect_equal(form[["data/iris.csv"]], "plain")

  dest <- withr::local_tempdir()
  res <- repo_archive_unpack(arc, dest, quiet = TRUE)
  expect_true(all(res$restored))
  expect_true(all(res$identical))
  kept <- x$path[x$keep]
  expect_equal(unname(tools::md5sum(file.path(dest, kept))),
               unname(tools::md5sum(file.path(repo, kept))))
  expect_false(file.exists(file.path(dest, "figure1.png")))
  expect_equal(readRDS(file.path(dest, "data", "mtcars.rds")), datasets::mtcars)
})

test_that("files are spread over blocks and still restored", {
  repo <- make_repo(withr::local_tempdir())
  arc <- file.path(withr::local_tempdir(), "archive")
  # a block limit below the size of one file: every file starts a new block
  x <- repo_archive_pack(repo, arc, block_size = 0.0001, quiet = TRUE)
  expect_gt(max(x$block, na.rm = TRUE), 3)
  res <- repo_archive_unpack(arc, withr::local_tempdir(), quiet = TRUE)
  expect_true(all(res$identical))
})

test_that("a gzip file R cannot wrap identically is kept whole, or by content", {
  repo <- withr::local_tempdir()
  # gzip bytes R does not write: the content stored without compression
  content <- charToRaw(paste(rep("some text ", 50), collapse = ""))
  crc <- as.raw(utils::tail(.gzip_raw(content), 8))
  n <- length(content)
  len <- as.raw(c(n %% 256, n %/% 256))
  stored_block <- c(as.raw(1), len, xor(len, as.raw(c(255, 255))), content)
  writeBin(c(as.raw(c(0x1f, 0x8b, 8, 0, 0, 0, 0, 0, 0, 3)), stored_block, crc),
           file.path(repo, "odd.csv.gz"))
  expect_equal(.gunzip_raw(readBin(file.path(repo, "odd.csv.gz"), "raw", 1e4)), content)

  arc <- file.path(withr::local_tempdir(), "exact")
  x <- repo_archive_pack(repo, arc, rewrap = "exact", quiet = TRUE)
  expect_equal(x$form, "plain")
  res <- repo_archive_unpack(arc, withr::local_tempdir(), quiet = TRUE)
  expect_true(res$identical)

  arc2 <- file.path(withr::local_tempdir(), "content")
  x2 <- repo_archive_pack(repo, arc2, quiet = TRUE)
  expect_equal(x2$form, "gzip-content")
  dest <- withr::local_tempdir()
  res2 <- repo_archive_unpack(arc2, dest, quiet = TRUE)
  expect_false(res2$identical)
  expect_true(res2$content_identical)
  expect_equal(.gunzip_raw(readBin(file.path(dest, "odd.csv.gz"), "raw", 1e4)), content)
})

test_that("an archive is unpacked and its files are stored, not the archive", {
  repo <- withr::local_tempdir()
  src <- withr::local_tempdir()
  utils::write.csv(datasets::iris, file.path(src, "a.csv"))
  utils::write.csv(datasets::cars, file.path(src, "b.csv"))
  writeBin(as.raw(1:60), file.path(src, "plot.png"))
  zipfile <- file.path(repo, "deposit.zip")
  withr::with_dir(src, utils::zip(zipfile, c("a.csv", "b.csv", "plot.png"), flags = "-q"))
  skip_if_not(file.exists(zipfile), "no zip program")
  # the cache already has one of the files unpacked
  dir.create(paste0(zipfile, ".contents"))
  file.copy(file.path(src, "a.csv"), paste0(zipfile, ".contents"))

  arc <- file.path(withr::local_tempdir(), "archive")
  x <- repo_archive_pack(repo, arc, quiet = TRUE)
  keep <- stats::setNames(x$keep, x$path)
  expect_false(keep[["deposit.zip"]])
  expect_true(keep[["deposit.zip.contents/a.csv"]])
  expect_true(keep[["deposit.zip.contents/b.csv"]])
  expect_false(keep[["deposit.zip.contents/plot.png"]])
  expect_equal(sum(x$path == "deposit.zip.contents/a.csv"), 1)

  dest <- withr::local_tempdir()
  res <- repo_archive_unpack(arc, dest, quiet = TRUE)
  expect_true(all(res$identical))
  expect_setequal(list.files(dest, recursive = TRUE),
                  c("deposit.zip.contents/a.csv", "deposit.zip.contents/b.csv"))
  expect_equal(unname(tools::md5sum(file.path(dest, "deposit.zip.contents", "b.csv"))),
               unname(tools::md5sum(file.path(src, "b.csv"))))
})

test_that("an archive inside an archive is unpacked, a damaged one is stored as it is", {
  repo <- withr::local_tempdir()
  src <- withr::local_tempdir()
  utils::write.csv(datasets::iris, file.path(src, "inner.csv"))
  withr::with_dir(src, utils::zip("inner.zip", "inner.csv", flags = "-q"))
  skip_if_not(file.exists(file.path(src, "inner.zip")), "no zip program")
  withr::with_dir(src, utils::zip(file.path(repo, "outer.zip"), "inner.zip", flags = "-q"))
  writeBin(c(as.raw(c(0x50, 0x4b, 0x03, 0x04)), as.raw(rep(7, 100))), file.path(repo, "broken.zip"))

  x <- repo_archive_pack(repo, file.path(withr::local_tempdir(), "archive"), quiet = TRUE)
  keep <- stats::setNames(x$keep, x$path)
  expect_false(keep[["outer.zip"]])
  expect_false(keep[["outer.zip.contents/inner.zip"]])
  expect_true(keep[["outer.zip.contents/inner.zip.contents/inner.csv"]])
  expect_true(keep[["broken.zip"]])
  # an .xlsx is a zip file too, and is a file in its own right
  expect_false(.archive_is_unpackable(file.path(repo, "outer.zip"), "sheet.xlsx"))
})

test_that("a zip whose member names start with '/' is unpacked, not stored whole (#756)", {
  # a stored member, written byte by byte as in test-zip-peek.R
  le <- function(x, n) as.raw((x %/% 256^(0:(n - 1))) %% 256)
  nm <- charToRaw("/raw_data.csv"); dat <- charToRaw("a,b\n1,2\n")
  fixed <- c(le(20, 2), le(0, 2), le(0, 2), le(0, 2), le(0, 2), le(metacheck:::.crc32(dat), 4),
             le(length(dat), 4), le(length(dat), 4), le(length(nm), 2), le(0, 2))
  local <- c(as.raw(c(0x50, 0x4b, 0x03, 0x04)), fixed, nm, dat)
  central <- c(as.raw(c(0x50, 0x4b, 0x01, 0x02)), le(20, 2), fixed, le(0, 2), le(0, 2),
               le(0, 2), le(0, 4), le(0, 4), nm)
  end <- c(as.raw(c(0x50, 0x4b, 0x05, 0x06)), le(0, 2), le(0, 2), le(1, 2), le(1, 2),
           le(length(central), 4), le(length(local), 4), le(0, 2))
  dir <- withr::local_tempdir()
  writeBin(c(local, central, end), file.path(dir, "box.zip"))
  sel <- metacheck:::.archive_select(dir, withr::local_tempdir())
  expect_equal(sel$reason[sel$path == "box.zip"], "archive: its files are stored instead")
  expect_true("box.zip.contents/raw_data.csv" %in% sel$path)
})

test_that("files a program adds and installed software are not stored (#756)", {
  repo <- withr::local_tempdir()
  src <- withr::local_tempdir()
  dir.create(file.path(src, "__MACOSX"))
  dir.create(file.path(src, "task", "node_modules", "jspsych"), recursive = TRUE)
  utils::write.csv(datasets::iris, file.path(src, "a.csv"))
  writeLines("x", file.path(src, "__MACOSX", "._a.csv"))
  writeLines("x <- 1", file.path(src, "task", "node_modules", "jspsych", "index.js"))
  writeLines("x <- 1", file.path(src, "task", "experiment.js"))
  zipfile <- file.path(repo, "deposit.zip")
  withr::with_dir(src, utils::zip(zipfile, c("a.csv", "__MACOSX/._a.csv",
    "task/node_modules/jspsych/index.js", "task/experiment.js"), flags = "-q"))
  skip_if_not(file.exists(zipfile), "no zip program")
  writeLines("x", file.path(repo, ".DS_Store"))

  x <- .archive_select(repo)
  keep <- stats::setNames(x$keep, x$path)
  why <- stats::setNames(x$reason, x$path)
  expect_true(keep[["deposit.zip.contents/a.csv"]])
  expect_true(keep[["deposit.zip.contents/task/experiment.js"]])
  expect_false(keep[["deposit.zip.contents/__MACOSX/._a.csv"]])
  expect_match(why[["deposit.zip.contents/__MACOSX/._a.csv"]], "^not for a repository")
  expect_false(keep[[".DS_Store"]])
  expect_false(keep[["deposit.zip.contents/task/node_modules/jspsych/index.js"]])
  expect_match(why[["deposit.zip.contents/task/node_modules/jspsych/index.js"]], "installed software")

  # only a file that can be an archive by its name is opened
  expect_equal(.archive_maybe_archive(c("a.zip", "b.tar.gz", "c.7z", "d.RAR", "README",
                                        "e.csv", "f.xlsx", ".archive_members/123.csv")),
               c(TRUE, TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, TRUE))
  expect_equal(.archive_not_stored(c("__MACOSX/a.csv", "x/.DS_Store", "renv/library/R/a.R",
                                     "lib/site-packages/b.py", "data/a.csv")),
               c(TRUE, TRUE, TRUE, TRUE, FALSE))
})

test_that("a .tif is stored only when it is a grid with coordinates", {
  tif <- function(path, tag) {
    # a little-endian TIFF with one directory entry
    writeBin(c(charToRaw("II"), as.raw(c(42, 0, 8, 0, 0, 0, 1, 0)),
               as.raw(c(tag %% 256, tag %/% 256)), as.raw(rep(0, 10)), as.raw(rep(0, 4))), path)
  }
  repo <- withr::local_tempdir()
  tif(file.path(repo, "elevation.tif"), 34735)   # GeoKey directory
  tif(file.path(repo, "photo.tif"), 256)         # image width only
  expect_true(.tif_is_map_grid(file.path(repo, "elevation.tif")))
  expect_false(.tif_is_map_grid(file.path(repo, "photo.tif")))
  x <- .archive_select(repo)
  expect_true(x$keep[x$path == "elevation.tif"])
  expect_false(x$keep[x$path == "photo.tif"])
})

test_that("repo_cache_archive stores each repository and skips finished ones", {
  cache <- withr::local_tempdir()
  make_repo(file.path(cache, "osf.io_abcde"))
  make_repo(file.path(cache, "doi.org_10.5281_zenodo.1"))
  out <- withr::local_tempdir()
  res <- repo_cache_archive(out, cache_dir = cache, quiet = TRUE)
  expect_equal(nrow(res), 2)
  expect_true(all(res$stored == 7))
  again <- repo_cache_archive(out, cache_dir = cache, quiet = TRUE)
  expect_equal(again$bytes_archive, res$bytes_archive)
})

test_that("the strongest xz level is used only for a block it can make smaller", {
  expect_equal(.archive_xz_level(9, 1024), 6L)
  expect_equal(.archive_xz_level(9, 8 * 1024^2), 6L)
  expect_equal(.archive_xz_level(9, 9 * 1024^2), 9L)
  expect_equal(.archive_xz_level(3, 1024), 3L)
})

test_that("a MATLAB file is stored with its variables decompressed and restored with the same variables", {
  # a version 5 file with one compressed and one plain element, compressed
  # as MATLAB does not (level 1), so R cannot give back the same bytes
  header <- c(charToRaw("MATLAB 5.0 MAT-file"), as.raw(rep(32, 105)), as.raw(c(0, 1)), charToRaw("IM"))
  variable <- as.raw(rep(c(14, 0, 0, 0, 48, 0, 0, 0, 1:48), 20))
  f <- tempfile(); con <- gzfile(f, "wb", compression = 1); writeBin(variable, con); close(con)
  deflated <- readBin(f, "raw", file.size(f)); deflated <- deflated[11:(length(deflated) - 8)]
  adler <- function(x) { a <- 1; b <- 0; for (v in as.integer(x)) { a <- (a + v) %% 65521; b <- (b + a) %% 65521 }
    as.raw(c(b %/% 256, b %% 256, a %/% 256, a %% 256)) }
  zl <- c(as.raw(c(0x78, 0x01)), deflated, adler(variable))
  plain <- as.raw(c(14, 0, 0, 0, 8, 0, 0, 0, 1:8))
  mat <- c(header, as.raw(c(15, 0, 0, 0)), .mat_raw(length(zl), FALSE), zl, plain)
  repo <- withr::local_tempdir()
  writeBin(mat, file.path(repo, "results.mat"))
  expect_equal(memDecompress(zl, "gzip"), variable)

  arc <- file.path(withr::local_tempdir(), "archive")
  x <- repo_archive_pack(repo, arc, quiet = TRUE)
  expect_equal(x$form, "mat-content")
  expect_equal(x$stored_size, 128 + 8 + length(variable) + length(plain))
  dest <- withr::local_tempdir()
  res <- repo_archive_unpack(arc, dest, quiet = TRUE)
  expect_true(res$restored)
  expect_false(res$identical)
  expect_true(res$content_identical)
  back <- readBin(file.path(dest, "results.mat"), "raw", 1e5)
  expect_equal(.mat_recode(back, decompress = TRUE), .mat_recode(mat, decompress = TRUE))

  # with rewrap = "exact" the file is stored as it is
  x2 <- repo_archive_pack(repo, file.path(withr::local_tempdir(), "archive"), rewrap = "exact", quiet = TRUE)
  expect_equal(x2$form, "plain")
})

test_that("a large gzip-wrapped file is stored by its content without being held in memory", {
  repo <- withr::local_tempdir()
  f <- file.path(repo, "big.csv.gz")
  con <- gzfile(f, "wb", compression = 1)
  writeLines(sprintf("%d,%s", 1:20000, "some text that repeats"), con)
  close(con)
  got <- .archive_gz_stream(f)
  expect_equal(readLines(got$file, n = 2), c("1,some text that repeats", "2,some text that repeats"))
  expect_equal(got$size, file.size(got$file))
  # a file of two gzip parts is not unwrapped: only the last part's length is recorded
  two <- file.path(withr::local_tempdir(), "two.gz")
  writeBin(c(readBin(f, "raw", 1e7), readBin(f, "raw", 1e7)), two)
  expect_null(.archive_gz_stream(two))
  expect_null(.archive_gz_stream(file.path(repo, "absent.gz")))

  # stored and restored through the path for large files
  local_mocked_bindings(.archive_gz_unwrap = function(...) NULL,
                        .archive_unwrap = function(path, rewrap = "content", tmp_dir = tempdir()) {
                          big <- .archive_gz_stream(path, tmp_dir); big$form <- "gzip-content"; big })
  arc <- file.path(withr::local_tempdir(), "archive")
  x <- repo_archive_pack(repo, arc, quiet = TRUE)
  expect_equal(x$form, "gzip-content")
  expect_true(is.na(x$gz_header))
  dest <- withr::local_tempdir()
  res <- repo_archive_unpack(arc, dest, quiet = TRUE)
  expect_true(res$restored)
  expect_true(res$content_identical)
  expect_equal(readLines(file.path(dest, "big.csv.gz")), readLines(f))
  expect_equal(list.files(dest), "big.csv.gz")
})

test_that("a compressed .tif grid is stored without its compression and restored with the same grid", {
  skip_if_not_installed("sf")
  # a small grid with coordinates, written by GDAL with LZW compression
  asc <- file.path(withr::local_tempdir(), "grid.asc")
  writeLines(c("ncols 40", "nrows 30", "xllcorner 100", "yllcorner 200", "cellsize 10", "NODATA_value -9999",
               vapply(1:30, function(r) paste(rep(c(r, -9999, r * 2, 7), 10), collapse = " "), "")), asc)
  repo <- withr::local_tempdir()
  tif <- file.path(repo, "elevation.tif")
  sf::gdal_utils("translate", asc, tif, options = c("-co", "COMPRESS=LZW", "-a_srs", "EPSG:28992"), quiet = TRUE)
  expect_true(.tif_is_map_grid(tif))
  expect_equal(.tif_compression(tif), "LZW")

  arc <- file.path(withr::local_tempdir(), "archive")
  x <- repo_archive_pack(repo, arc, quiet = TRUE)
  expect_equal(x$form, "tif-content")
  expect_equal(x$tif_compression, "LZW")
  expect_gt(x$stored_size, x$size)

  dest <- withr::local_tempdir()
  res <- repo_archive_unpack(arc, dest, quiet = TRUE)
  expect_true(res$restored)
  expect_true(res$content_identical)
  back <- file.path(dest, "elevation.tif")
  expect_equal(.tif_compression(back), "LZW")
  expect_true(.tif_same_description(tif, back))
  expect_equal(.tif_values_hash(back), .tif_values_hash(tif))
  expect_equal(list.files(dest), "elevation.tif")

  # a grid without compression, and any grid with rewrap = "exact", is stored as it is
  plain <- file.path(repo, "plain.tif")
  sf::gdal_utils("translate", asc, plain, quiet = TRUE)
  expect_true(is.na(.tif_compression(plain)))
  x2 <- repo_archive_pack(repo, file.path(withr::local_tempdir(), "archive"), rewrap = "exact", quiet = TRUE)
  expect_true(all(x2$form == "plain"))
})

test_that("a .7z file is unpacked only when it holds files that are not stored", {
  skip_if_not_installed("archive")
  src <- withr::local_tempdir()
  dir.create(file.path(src, "with_picture", "sub"), recursive = TRUE)
  dir.create(file.path(src, "data_only"))
  write.csv(data.frame(a = 1:50, b = rnorm(50)), file.path(src, "with_picture", "sub", "values.csv"), row.names = FALSE)
  writeBin(as.raw(c(0x89, 0x50, 0x4e, 0x47, 1:40)), file.path(src, "with_picture", "figure.png"))
  write.csv(data.frame(a = 1:50), file.path(src, "data_only", "values.csv"), row.names = FALSE)
  writeLines("x <- 1", file.path(src, "data_only", "analysis.R"))

  repo <- withr::local_tempdir()
  withr::with_dir(file.path(src, "with_picture"),
                  archive::archive_write_files(file.path(repo, "mixed.7z"), c("sub/values.csv", "figure.png"), format = "7zip"))
  withr::with_dir(file.path(src, "data_only"),
                  archive::archive_write_files(file.path(repo, "clean.7z"), c("values.csv", "analysis.R"), format = "7zip"))
  expect_true(.archive_is_7z_rar(file.path(repo, "mixed.7z")))
  expect_true(.archive_7z_rar_worth_unpacking(file.path(repo, "mixed.7z")))
  expect_false(.archive_7z_rar_worth_unpacking(file.path(repo, "clean.7z")))

  arc <- file.path(withr::local_tempdir(), "archive")
  x <- repo_archive_pack(repo, arc, quiet = TRUE)
  expect_false(x$keep[x$path == "mixed.7z"])
  expect_match(x$reason[x$path == "mixed.7z"], "^archive:")
  expect_true(x$keep[x$path == "mixed.7z.contents/sub/values.csv"])
  expect_false(x$keep[x$path == "mixed.7z.contents/figure.png"])
  expect_true(x$keep[x$path == "clean.7z"])
  expect_false(any(grepl("^clean.7z.contents", x$path)))

  dest <- withr::local_tempdir()
  res <- repo_archive_unpack(arc, dest, quiet = TRUE)
  expect_true(all(res$restored & res$identical))
  expect_setequal(list.files(dest, recursive = TRUE), c("clean.7z", "mixed.7z.contents/sub/values.csv"))
  expect_identical(readLines(file.path(dest, "mixed.7z.contents", "sub", "values.csv")),
                   readLines(file.path(src, "with_picture", "sub", "values.csv")))
})

test_that("an archive keeps the files code needs to run and leaves out only media", {
  repo <- withr::local_tempdir()
  dir.create(file.path(repo, "model_output", "fits"), recursive = TRUE)
  dir.create(file.path(repo, "lib"))
  writeLines("x <- 1", file.path(repo, "analysis.R"))
  writeLines("[paths]", file.path(repo, "phyluce.conf"))
  writeLines("user=a", file.path(repo, "c3p0.properties"))
  writeLines("KEY=1", file.path(repo, ".env"))
  writeLines("all:", file.path(repo, "rules.mk"))
  file.create(file.path(repo, "model_output", "fits", ".gitkeep"))
  for (f in c("lib/_fast.pyd", "lib/fast.so", "lib/fast.dll", "lib/tool.jar", "lib/f.mexw64"))
    writeBin(as.raw(c(0, 1, 2, 3, 0, 9)), file.path(repo, f))
  for (f in c("plot.png", "tone.wav", "clip.mp4", "face.ttf", "part.stl"))
    writeBin(as.raw(c(0, 1, 2, 3, 0, 9)), file.path(repo, f))

  arc <- file.path(withr::local_tempdir(), "archive")
  x <- repo_archive_pack(repo, arc, quiet = TRUE)
  expect_setequal(x$path[!x$keep], c("plot.png", "tone.wav", "clip.mp4", "face.ttf", "part.stl"))
  expect_true(all(nzchar(x$reason[!x$keep])))
  expect_true(all(x$keep[x$path %in% c("phyluce.conf", "c3p0.properties", ".env", "rules.mk",
                                       "model_output/fits/.gitkeep", "lib/_fast.pyd", "lib/fast.so",
                                       "lib/fast.dll", "lib/tool.jar", "lib/f.mexw64")]))

  # restored: the folder the scripts write to exists again, the module is byte for byte the same
  out <- withr::local_tempdir()
  repo_archive_unpack(arc, out, quiet = TRUE)
  expect_true(dir.exists(file.path(out, "model_output", "fits")))
  expect_equal(unname(tools::md5sum(file.path(out, "lib", "_fast.pyd"))),
               unname(tools::md5sum(file.path(repo, "lib", "_fast.pyd"))))
  expect_false(file.exists(file.path(out, "plot.png")))
})

test_that("only the members of a zip that may be stored are unpacked (#771)", {
  repo <- withr::local_tempdir()
  src <- withr::local_tempdir()
  dir.create(file.path(src, "task", "node_modules", "pkg"), recursive = TRUE)
  utils::write.csv(datasets::iris, file.path(src, "a.csv"))
  writeBin(as.raw(c(0x89, 0x50, 0x4e, 0x47, 1:40)), file.path(src, "figure.png"))
  writeLines("{}", file.path(src, "task", "node_modules", "pkg", "package.json"))
  zipfile <- file.path(repo, "deposit.zip")
  withr::with_dir(src, utils::zip(zipfile, c("a.csv", "figure.png", "task/node_modules/pkg/package.json"), flags = "-q"))
  skip_if_not(file.exists(zipfile), "no zip program")

  tmp <- withr::local_tempdir()
  x <- .archive_select(repo, tmp_dir = tmp)
  # every member is listed with its size, from the zip's table of contents
  expect_setequal(x$path, c("deposit.zip", "deposit.zip.contents/a.csv", "deposit.zip.contents/figure.png",
                            "deposit.zip.contents/task/node_modules/pkg/package.json"))
  expect_equal(x$size[x$path == "deposit.zip.contents/figure.png"], 44)
  expect_equal(x$size[x$path == "deposit.zip.contents/task/node_modules/pkg/package.json"],
               file.size(file.path(src, "task", "node_modules", "pkg", "package.json")))
  expect_true(x$keep[x$path == "deposit.zip.contents/a.csv"])
  expect_match(x$reason[x$path == "deposit.zip.contents/figure.png"], "image, sound or video")
  expect_match(x$reason[grepl("package.json", x$path)], "installed software")
  # only the data file was written to disk
  written <- list.files(attr(x, "tmp"), recursive = TRUE)
  expect_equal(written, "a.csv")
  expect_true(is.na(x$source[x$path == "deposit.zip.contents/figure.png"]))

  expect_equal(.archive_member_wanted(c("a.csv", "b.png", "__MACOSX/._a.csv", "node_modules/x/y.js",
                                        "inner.zip", "map.tif", "README", "fonts/x.ttf")),
               c(TRUE, FALSE, FALSE, FALSE, TRUE, TRUE, TRUE, FALSE))
})
