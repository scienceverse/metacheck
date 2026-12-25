# A folder of downloads with every kind of file repo_files_to_store() treats
# differently. Made here, so no test depends on a download.
make_downloads <- function(dir) {
  osf <- file.path(dir, "osf.io_abcde")
  gh <- file.path(dir, "github.com_a_b")
  for (d in c(file.path(osf, c("figures", "stimuli", "data.zip.contents", ".archive_members/osf.io_download_x_.contents")),
              file.path(gh, c("images", "node_modules/pkg", "__MACOSX"))))
    dir.create(d, recursive = TRUE)
  writeLines(c('d <- read.csv("data.csv")',
               'imgs <- list.files("stimuli", pattern = "\\\\.jpg$")',
               'ggsave("figures/fig1.png")',
               'knitr::include_graphics("images/design.png")'), file.path(osf, "analysis.R"))
  writeLines("x,y\n1,2", file.path(osf, "data.csv"))
  file.create(file.path(osf, "figures", "fig1.png"))
  file.create(file.path(osf, "stimuli", c("face1.jpg", "face2.jpg")))
  file.create(file.path(osf, c("codebook.pdf", "paper.pdf", "talk.mp4")))
  # a zip data_check unpacked beside itself, and a whole copy of an archive
  file.create(file.path(osf, "data.zip"))
  writeLines("x\n1", file.path(osf, "data.zip.contents", "inner.csv"))
  file.create(file.path(osf, ".archive_members", "osf.io_download_x_"))
  writeLines("y\n2", file.path(osf, ".archive_members", "osf.io_download_x_.contents", "member.csv"))
  file.create(file.path(osf, ".archive_members", "osf.io_download_x_.contents", "logo.png"))
  file.create(file.path(gh, "images", c("design.png", "banner.png")))
  writeLines("module.exports = 1", file.path(gh, "node_modules", "pkg", "index.js"))
  file.create(file.path(gh, "__MACOSX", "._data.csv"))
  invisible(dir)
}

test_that("repo_files_to_store keeps what the checks and the code use", {
  dir <- make_downloads(withr::local_tempdir())
  x <- repo_files_to_store(dir)
  expect_named(x, c("path", "size", "store", "reason"))
  expect_setequal(x$path[x$store], c(
    "osf.io_abcde/analysis.R", "osf.io_abcde/data.csv", "osf.io_abcde/codebook.pdf",
    "osf.io_abcde/stimuli/face1.jpg", "osf.io_abcde/stimuli/face2.jpg", "osf.io_abcde/data.zip",
    "osf.io_abcde/.archive_members/osf.io_download_x_.contents/member.csv",
    "github.com_a_b/images/design.png"))
  why <- stats::setNames(x$reason, x$path)
  expect_equal(why[["osf.io_abcde/figures/fig1.png"]], "image, sound, video or document the code does not read")
  expect_equal(why[["osf.io_abcde/paper.pdf"]], "image, sound, video or document the code does not read")
  expect_equal(why[["github.com_a_b/images/banner.png"]], "image, sound, video or document the code does not read")
  expect_equal(why[["osf.io_abcde/data.zip.contents/inner.csv"]], "unpacked from an archive that is stored")
  expect_equal(why[["osf.io_abcde/.archive_members/osf.io_download_x_"]],
               "a copy of an archive whose unpacked files are stored")
  expect_equal(why[["github.com_a_b/node_modules/pkg/index.js"]], "installed software (a folder such as node_modules)")
  expect_match(why[["github.com_a_b/__MACOSX/._data.csv"]], "^not for a repository")
  expect_true(all(is.na(x$reason[x$store])))
})

test_that("repo_files_to_store keeps an unpacked folder without its archive", {
  dir <- withr::local_tempdir()
  dir.create(file.path(dir, "r", "data.zip.contents"), recursive = TRUE)
  writeLines("x\n1", file.path(dir, "r", "data.zip.contents", "inner.csv"))
  x <- repo_files_to_store(dir)
  expect_true(x$store)
})

test_that("repo_files_to_store takes an empty folder and refuses another value", {
  x <- repo_files_to_store(withr::local_tempdir())
  expect_equal(nrow(x), 0)
  expect_named(x, c("path", "size", "store", "reason"))
  expect_error(repo_files_to_store(file.path(tempdir(), "not_there_at_all")), "must be a folder")
  expect_error(repo_files_to_store(bad_arg))
})
