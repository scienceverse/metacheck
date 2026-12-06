url <- "https://raw.githubusercontent.com/dyne/file-extension-list/refs/heads/master/pub/extensions.json"

jtypes <- jsonlite::read_json(url, simplifyVector = TRUE)
types <- dplyr::tibble(
  ext = names(jtypes),
  type = I(jtypes)
) |> tidyr::unnest_longer(type)

types$type[types$type == "sheet"] <- "data"

extensions <- list()
extensions[["code"]] <- data.frame(
  # "Rds" was listed here as well as under "data" below; lowercased, both are
  # "rds" (R's saved-object format, which is data), so it is listed there only.
  ext = c("R", "Rmd", "qmd", "quarto",
          "Rd",
          "ado","dss",
          "Rnw", "jl", "ipynb",
          "ts", "dart", "sol", "vue", "svelte", "gradle")
)
extensions[["config"]] <- data.frame(
  ext = c("gitignore", "git", "yml", "yaml", "config", "Rproj",
          "make", "mk", "cmake", "lock", "env", "toml", "ini", "cfg",
          "bak", "tmp", "old", "orig", "swp")
)
extensions[["data"]] <- data.frame(
  ext = c("rds", "RData", "rda", "sav", "zsav", "por",
          "dta", "sas7bdat", "xpt", "sd7", "jasp",
          "omv", "arff", "sav.gz", "csv.sav", "gen",
          "gdt", "gdtb", "dft", "wf1",
          "dat", "json", "tsv", "csv",
          "parquet", "feather", "orc", "ndjson", "geojson",
          # MATLAB binary array/workspace file. Not source code (MATLAB
          # scripts are .m); it holds saved variables, so it belongs with the
          # other scientific data containers below.
          "mat",
          # Genomic sequence formats, gzip-compressed (the common convention
          # for these, since sequence files compress well). A bare
          # tools::file_ext() lookup (used by .ext_registry's data_type
          # lock) only ever sees "gz" for a compound name like
          # "sample.fasta.gz", which is itself classified "archive" -- these
          # compound extensions are matched directly against the whole
          # filename instead (see file_category()'s own per-extension regex
          # scan), so a real sequence file is not misread as a generic
          # archive. Confirmed against real corpus files that were falling
          # through to "unknown" (data_availability validation).
          "fasta.gz", "fa.gz", "fq.gz", "fastq.gz")
)
extensions[["archive"]] <- data.frame(
  ext = c("z", "lzop", "sz")
)
extensions[["audio"]] <- data.frame(
  ext = c("amr", "aif", "mka")
)
extensions[["image"]] <- data.frame(
  ext = c("ico", "raw", "nef", "cr2", "cr3", "arw", "psb", "jp2")
)
extensions[["video"]] <- data.frame(
  ext = c("hevc")
)
extensions[["text"]] <- data.frame(
  ext = c("odg", "odf", "rtx", "abw")
)
extensions[["font"]] <- data.frame(
  ext = c("pfb", "pfm")
)
extensions[["stats"]] <- data.frame(
  ext = c( "sas", "por", "jasp", "sps", "spss", "DO", "spv", "spo")
)
# The file a survey program saves a questionnaire in: the questions, the answer
# options with their codes and the flow, so both materials and a codebook. Only
# formats with an extension of their own, each confirmed in the maker's
# documentation; programs that save a questionnaire as .xml, .xlsx, .json or
# .csv (SoSci Survey, formr, REDCap, XLSForm) cannot be told by the extension.
#   qsf                 Qualtrics survey
#   lss lsa lsg lsq lsl LimeSurvey: survey structure, survey archive (with the
#                       responses), question group, question, label set
#   sss                 Triple-S definition file
#   mdd                 IBM/Unicom Data Collection questionnaire definition
#   fmf                 CSPro forms (not its dictionary, .dcf: that extension
#                       is also the publishing record RStudio writes, the only
#                       .dcf files in 2,645 cached repositories)
#   qes epx             EpiData / Epi Info questionnaire; EpiData project
extensions[["survey"]] <- data.frame(
  ext = c("qsf", "lss", "lsa", "lsg", "lsq", "lsl", "sss", "mdd", "fmf",
          "qes", "epx")
)

# Extensions that had no type and occur in three or more of 2,645 cached
# repositories (2026-12-05), and their near relations. Each has the type whose
# class in the data check (.file_type_crosswalk) is the class the data check's
# own rules already give that extension, so the two tables agree. Left out as
# they mean different things in different deposits: in, out, map, key, pro,
# def, spec, adf, lyr, hex, history, ds_store, and names without an extension;
# and am, as the data check calls Makefile.am code by its name.
more <- list(
  # parts of a shape file and other geographic data; sequences, trees and
  # BLAST databases; tables, databases and saved objects; data of PsychoPy
  # and Inquisit
  data = c("dbf", "shp", "shx", "prj", "cpg", "sbn", "sbx", "qpj", "gpkg", "ovr",
           "tfw", "grd", "gri", "asc", "nc", "h5", "hdf5",
           "fasta", "fa", "fastq", "fq", "nex", "tre", "nwk", "newick", "tree",
           "trees", "phy", "bed", "nhr", "nin", "nsq",
           "tab", "data", "db", "sqlite", "sqlite3", "xlsm", "rsave", "pkl", "npy",
           "pth", "ply", "psydat", "iqdat"),
  code = c("stan", "nlogo", "pyx", "ino", "smk", "mako", "nb"),
  config = c("ac", "ld", "sln", "csproj", "pubxml", "user", "properties",
             "conf", "plist", "settings", "project", "rbuildignore",
             "gitattributes", "gitmodules", "gitkeep", "covrignore", "nojekyll",
             "prettierrc", "pylintrc", "editorconfig", "coveragerc"),
  exec = c("o", "so", "pyd", "mexw64", "elf"),
  image = c("icns"),
  # the file an experiment program saves the experiment in (PsychoPy,
  # OpenSesame, Inquisit, E-Prime) and E-Prime's own data files
  experiment = c("psyexp", "osexp", "iqx", "es2", "es3", "ebs2", "ebs3", "edat2",
                 "edat3"),
  # lists of references and the citation file of a deposit
  reference = c("bib", "csl", "ris", "enl", "cff"),
  # styles and sources of LaTeX
  typesetting = c("bst", "sty", "cls", "latex", "ltx")
)
for (nm in names(more)) {
  extensions[[nm]] <- rbind(extensions[[nm]], data.frame(ext = more[[nm]]))
}

for (nm in names(extensions)) {
  extensions[[nm]]$type <- nm
}


file_types <- do.call(dplyr::bind_rows, c(list(types), extensions))
file_types$ext <- tolower(file_types$ext)

# One type per extension. The community list and the lists above disagreed on
# 27 extensions, which then had two rows each: every left_join(..., file_types,
# by = "ext") (GitHub, GitLab, DSpace, PsychArchives and ResearchBox listings)
# duplicated those files' rows, and file_category() saw a type such as
# "code;data", which none of its firm rules match. Each gets the type that fits
# how it occurs in a research repository (decided 2026-10-13):
#   - data, not code/stats: saved data (jsPsych/JSON exports, R objects, SPSS
#     portable files, JASP files, which bundle the dataset with its analyses)
#   - code, not exec/web: shell scripts and program source (experiments
#     written in JavaScript, server scripts)
#   - web, not code: html/htm are usually a rendered report or output page
#   - 3ds/yuv: two media types that both count as materials; one is kept
type_override <- c(
  json = "data", rds = "data", por = "data", jasp = "data",
  sh = "code", bash = "code", zsh = "code", ksh = "code", csh = "code",
  fish = "code", bat = "code",
  js = "code", jsx = "code", ts = "code", tsx = "code", php = "code",
  php3 = "code",
  php4 = "code", php5 = "code", phtml = "code", asp = "code", aspx = "code",
  jsp = "code", inc = "code",
  html = "web", htm = "web",
  `3ds` = "3D", yuv = "video"
)
over <- file_types$ext %in% names(type_override)
file_types$type[over] <- unname(type_override[file_types$ext[over]])

file_types <- unique(file_types) |>
  dplyr::arrange(ext)
stopifnot(!anyDuplicated(file_types$ext))

usethis::use_data(file_types, overwrite = TRUE, compress = "xz")
usethis::use_r("file_types")



