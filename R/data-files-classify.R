# Helpers for the data_check module.
#
# Ported from the `datacheck` pipeline (0_index.R / helper.R), rewritten to
# build on metacheck's existing file-handling (`file_category()`,
# `file_types`) rather than datacheck's standalone rule tables. The LLM path
# from datacheck is deliberately NOT ported here: these helpers are rules-only
# and run with `llm_use(FALSE)`. The module upgrades to an LLM classifier only
# when `llm_use(TRUE)` (see data_check.R).

# -- File-type crosswalk ------------------------------------------------------

# data_check's semantic file types. A file's finer documentation ROLE (is this
# row the root readme? a codebook? plain supplemental text?) is NOT part of
# this vocabulary -- that is `.data_doc_role()`, a separate, orthogonal column.
# `data_type` answers "what kind of repository content is this" (drives
# Psych-DS folder placement and the report grouping); `doc_role` answers "which
# specific documentation artifact is this" (drives root-vs-per-study placement
# and codebook-parser selection). Splitting these two axes avoids needing a
# top-level slot for every documentation sub-kind, which is what the old 9-way
# scheme did (readme/codebook/supplemental as three separate top-level types).
.data_check_types <- c(
  "data", "code", "documentation", "materials", "output", "unknown"
)

# Map metacheck's coarse `file_types$type` values onto data_check's semantic
# types. Used as the fallback layer after the name-based rules in
# `file_category()` (readme / codebook) have had first refusal.
#
# `materials` covers everything a participant/experimenter interacts with
# directly rather than an analytic artifact: stimuli/media (audio/video/image/
# 3D/font) AND runnable software (installers, experiment-runner scripts,
# compiled binaries) -- both are needed to REPLICATE the study procedure, as
# opposed to `data`/`code`, which are needed to RE-USE or REPRODUCE results.
# `documentation` covers everything that explains the data/study rather than
# being data/code/materials itself: readme, codebook, and supplemental text
# (preprints, slide decks, Word docs).
#
# Archives (.zip/.tar/...) are NOT a content type: a zip is a container, never
# itself research content, so it crosswalks to `unknown` only for the case it
# could not be opened/peeked (an unreadable format, or peeking disabled) -- once
# opened, its contents are classified normally and the container's own row is
# dropped, not relabelled (see inst/modules/data_check.R's archive-expansion
# step). A `.csv.gz` is, for every purpose, a `.csv` -- the archive layer is
# purely a delivery mechanism.
.file_type_crosswalk <- c(
  data    = "data",
  code    = "code",
  stats   = "code",       # SPSS/SAS/Stata syntax -> code
  # a questionnaire saved by a survey program (Triple-S .sss, ...) is what the
  # participant saw; a Qualtrics .qsf and a LimeSurvey .lss are documentation
  # by their own rule in .ext_registry, because parse_qsf() and parse_lss()
  # can read them as a codebook
  survey  = "materials",
  experiment = "materials",     # PsychoPy / OpenSesame / Inquisit / E-Prime files
  reference = "documentation",  # .bib, .csl, CITATION.cff
  typesetting = "documentation", # LaTeX styles and sources
  exec    = "materials",  # exe/dll/app/... -> materials (runnable, not analytic)
  config  = "materials",  # yaml/ini/toml/... -> materials
  audio   = "materials",
  video   = "materials",
  image   = "materials",
  `3D`    = "materials",
  font    = "materials",
  book    = "documentation",
  slide   = "documentation",
  text    = "documentation",
  web     = "documentation",
  archive = "unknown"
)

# -- Unified extension registry -----------------------------------------------
#
# ONE table, keyed by extension, replacing what used to be six independent
# hardcoded lists that could (and did) silently disagree: .fixed_ext_type,
# .readable_extensions, code_lang()'s grepl chain (R/code_check.R),
# .code_predownload()'s candidate regex (R/code_check.R), and
# .psychds_encoding_format()'s mimes vector (R/psychds-convert.R). Two real
# disagreements this merge fixes: .psychds_encoding_format() had no entry for
# "omv" even though .jasp and .omv are treated as siblings everywhere else in
# the package (a jamovi file got no schema.org MIME type while its JASP
# counterpart did); and "por" (SPSS portable) had a MIME type asserted with no
# reader anywhere (now real: haven::read_por(), see data_read_head()).
#
# Columns:
#   ext       - lowercase extension, no dot (registry key)
#   data_type - data_check semantic type (see .data_check_types); replaces
#               .fixed_ext_type. NA when format alone does not fix the type
#               (data_classify_files() falls through to keyword/crosswalk).
#   readable  - TRUE when metacheck has an actual tabular reader for this
#               format (data_read_head()'s switch); replaces
#               .readable_extensions. A new reader branch added there must
#               get readable = TRUE here, or the format is downloaded but
#               never parsed.
#   code_lang - the programming language code_check treats this extension as;
#               replaces code_lang()'s grepl chain. NA for non-code formats.
#   mime      - schema.org encodingFormat for Psych-DS DataDownload entries;
#               replaces .psychds_encoding_format()'s mimes vector. NA when
#               no standard MIME type applies/is asserted.
#
# A row's `data_type` is FORMAT-LOCKED: nothing past Tier 1 of
# data_classify_files() (no filename/folder keyword, no coarse crosswalk) can
# override it -- the extension is stronger evidence of what a file actually
# IS than any name is (a real .csv/.R/.sav found under a mislabelled
# "Materials/" folder is still data/code).
.ext_registry <- (function() {
  r <- function(ext, data_type = NA_character_, readable = FALSE,
               code_lang = NA_character_, mime = NA_character_) {
    data.frame(ext = ext, data_type = data_type, readable = readable,
              code_lang = code_lang, mime = mime, stringsAsFactors = FALSE)
  }
  dplyr::bind_rows(
    # -- Code --------------------------------------------------------------
    # .ipynb's LANGUAGE is content-dependent (see code_lang()'s own roxygen:
    # of 144 real corpus notebooks, 126 declared Python and 7 declared R via
    # in-file metadata) -- registered as data_type "code" (format-locked
    # regardless of kernel) but code_lang left NA here; code_lang() keeps its
    # own .ipynb_lang() content-sniff as a post-lookup special case.
    #
    # .qmd is Quarto, and (unlike .Rmd, which is R/knitr by construction)
    # explicitly polyglot -- the same document can run knitr (R) or Jupyter
    # (Python, Julia, ...) depending on its YAML `engine`/`jupyter:` field or
    # chunk fences. Previously format-locked to code_lang = "R" here, which
    # meant every .qmd was purled with the R-only code_extract_r()/
    # knitr::purl() regardless of its actual engine (issue #180). code_lang
    # left NA, same treatment as .ipynb: code_lang()'s own .qmd_lang()
    # content-sniff decides R vs Python when the file is available locally,
    # falling back to "R" (Quarto's and this registry's own prior default)
    # when it is not.
    r("r",    "code", readable = FALSE, code_lang = "R",    mime = "text/x-r-source"),
    r("rmd",  "code", readable = FALSE, code_lang = "R"),
    r("qmd",  "code", readable = FALSE, code_lang = NA),
    r("ipynb","code", readable = FALSE, code_lang = NA),
    r("py",   "code", readable = FALSE, code_lang = "Python", mime = "text/x-python"),
    r("do",   "code", readable = FALSE, code_lang = "Stata"),
    r("ado",  "code", readable = FALSE, code_lang = "Stata"),
    r("sps",  "code", readable = FALSE, code_lang = "SPSS"),
    r("sas",  "code", readable = FALSE, code_lang = "SAS"),
    r("inp",  "code", readable = FALSE, code_lang = "Mplus"),
    r("m",    "code", readable = FALSE, code_lang = "MATLAB"),
    # NetLogo agent-based-model source, confirmed against real corpus
    # evidence (issue #456) -- source code, not data, despite the issue's own
    # suggested fix grouping it with the data-extension gaps below it came in
    # with.
    r("nlogo","code", readable = FALSE, code_lang = "NetLogo"),
    # Computational models saved by their modelling software: Simulink (.slx)
    # and COMSOL Multiphysics (.mph). TU/e's archiving guidelines list
    # "Code, Script, Computational model" as one component.
    r("slx",  "code", readable = FALSE),
    r("mph",  "code", readable = FALSE),
    # Julia source. Previously recognised as "code" only via metacheck::file_types'
    # coarse crosswalk (used by data_classify_files()), with no row at all
    # here -- so code_lang() returned NA and code_check() never treated a
    # real .jl file as a candidate even though data_check already typed it
    # "code" (issue #456).
    r("jl",   "code", readable = FALSE, code_lang = "Julia"),
    # Probabilistic-programming / cognitive-modelling source, confirmed
    # against real corpus examples: .stan (Stan model code), .wppl (WebPPL,
    # confirmed as source under a node_modules/ package, not data), .mpt
    # (MultiTree cognitive-model files). .sbatch/.sbt are build/job scripts
    # (SLURM batch job; Scala build tool).
    r("stan", "code"), r("wppl", "code"), r("mpt", "code"),
    r("sbatch","code"), r("sbt", "code"),
    # .mjs/.cjs are JavaScript module-system variants, sibling to .js
    # (confirmed against real corpus source files, e.g. WebGazer's
    # src/dom_util.mjs). .typ is Typst source (confirmed under a Quarto
    # apaquarto extension's typst/ folder). .spwb is IBM SPSS Statistics'
    # modern Workbook format (v28+, a ZIP container bundling syntax +
    # descriptive text -- successor to the older plain-text .sps).
    r("mjs", "code"), r("cjs", "code"), r("typ", "code"), r("spwb", "code"),
    # A .jasp/.omv bundles a dataset with its analyses -- a binary (zip)
    # archive, so it is both a code_lang() ("JASP"/"jamovi", listed not
    # analysed) AND readable as data (import_jasp()/import_omv() recover a
    # labelled data frame, treated exactly like .sav). data_type stays "data"
    # (file_category()'s sure_class already keys ft=="data;stats" -> "data";
    # the dataset is the primary artifact, the bundled analyses are recovered
    # separately as the code file).
    r("jasp", "data", readable = TRUE,  code_lang = "JASP",   mime = "application/x-jasp"),
    r("omv",  "data", readable = TRUE,  code_lang = "jamovi", mime = "application/x-jamovi"),
    # Reproducibility/build config for a code project -- goes WITH the .Rmd/
    # .qmd it configures (a _quarto.yml, an .Rproj, an renv.lock) rather than
    # documentation or materials. Previously these fell through to the coarse
    # "config" crosswalk category, which lands on "materials" -- wrong: a
    # .lock/.yaml/.Rproj is project scaffolding for the ANALYSIS, not
    # participant-facing stimuli/software.
    r("yaml", "code"), r("yml", "code"), r("toml", "code"),
    r("ini",  "code"), r("lock","code"), r("rproj","code"),

    # -- Data --------------------------------------------------------------
    # MATLAB source (.m) is code; MATLAB's own binary data container (.mat)
    # is data, never code -- distinct extensions, no ambiguity between them
    # (unlike .out below, whose reclassification-after-download logic does
    # not apply here: nothing about a .mat's CONTENT could make it code, so
    # no downstream content check is needed the way .out gets one).
    r("mat",  "data", readable = FALSE),
    # csv/tsv/dat/xlsx/xls/ods/fods are deliberately NOT format-locked here
    # (data_type = NA): each is readable as a table (readable = TRUE feeds
    # .readable_extensions/data_format()) but the file's data_check TYPE stays
    # decided by file_category()'s coarse crosswalk (csv/dat/xls/xlsx/ods all
    # already resolve to "data" there via metacheck::file_types' own coarse
    # "data" category -- confirmed in data/file_types.rda) and Tier 2 keyword
    # rules, exactly as before this registry existed: a real corpus
    # "README.txt" or "codebook.xlsx" must still reach the keyword layer, the
    # same way a genuine ".csv" named "Materials - Exp 2.csv" should still
    # become "materials", not get force-locked to "data" by extension alone.
    # .txt is a stronger case of the same thing: its OWN coarse type is "text"
    # (documentation-leaning), not "data", so locking it here would have been
    # wrong in the other direction too.
    r("csv",  NA,     readable = TRUE,  mime = "text/csv"),
    r("tsv",  NA,     readable = TRUE,  mime = "text/tab-separated-values"),
    r("txt",  NA,     readable = TRUE,  mime = "text/plain"),
    r("dat",  NA,     readable = TRUE),
    r("json", NA,     readable = FALSE, mime = "application/json"),
    r("xlsx", NA,     readable = TRUE,
      mime = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet"),
    r("xls",  NA,     readable = TRUE,  mime = "application/vnd.ms-excel"),
    r("ods",  NA,     readable = TRUE,
      mime = "application/vnd.oasis.opendocument.spreadsheet"),
    r("fods", NA,     readable = TRUE,
      mime = "application/vnd.oasis.opendocument.spreadsheet"),
    r("sav",  "data", readable = TRUE,  mime = "application/x-spss-sav"),
    r("dta",  "data", readable = TRUE,  mime = "application/x-stata-dta"),
    r("sas7bdat", "data", readable = TRUE, mime = "application/x-sas-data"),
    # SPSS portable format: real reader via haven::read_por() (added to
    # data_read_head()'s switch alongside sav/dta/sas7bdat) -- previously had
    # a MIME type asserted with no reader anywhere in the package.
    r("por",  "data", readable = TRUE,  mime = "application/x-spss-por"),
    r("rds",  "data", readable = TRUE,  mime = "application/x-r-rds"),
    r("rda",  "data", readable = TRUE,  mime = "application/x-r-data"),
    r("rdata","data", readable = TRUE,  mime = "application/x-r-data"),
    # Binary scientific-data containers that name-based rules miss (they
    # would otherwise fall through to "unknown"). These hold research data,
    # not assets. None have a metacheck reader (readable = FALSE) yet.
    r("npy",  "data", readable = FALSE),
    r("npz",  "data", readable = FALSE),
    r("h5",   "data", readable = FALSE),
    r("hdf5", "data", readable = FALSE),
    r("hdf",  "data", readable = FALSE),
    r("fif",  "data", readable = FALSE),
    r("pkl",  "data", readable = FALSE),
    r("pickle","data",readable = FALSE),
    r("pk",   "data", readable = FALSE),
    r("ft",   "data", readable = FALSE),
    r("feather","data",readable = FALSE),
    r("parquet","data",readable = FALSE),
    r("textgrid","data",readable = FALSE),
    # Value Change Dump: signals recorded over time by a logic analyser or a
    # circuit simulation (21 such files of measurements in a TU/e physics data
    # package were "unknown").
    r("vcd",  "data", readable = FALSE),
    # Genomic sequence formats. Confirmed against real corpus files
    # (data_availability validation) that these were falling through to
    # "unknown" -- e.g. a paper whose only listed files were compressed
    # FASTA/FASTQ sequence files was wrongly read as having no data
    # available at all, when real sequencing data was genuinely present.
    r("fasta","data", readable = FALSE),
    r("fa",   "data", readable = FALSE),
    r("fq",   "data", readable = FALSE),
    r("fastq","data", readable = FALSE),
    # GIS vector data. ESRI Shapefile components only make sense as a set --
    # a .shp without its sidecar files is not independently openable -- so
    # all components are locked to "data" together, the same way .edat/
    # .edat2 are treated as one family elsewhere in this registry. .gpkg
    # (GeoPackage) is the Shapefile's modern single-file successor. Extension
    # alone is unambiguous evidence of research data for all of these.
    # Confirmed against real corpus evidence (BES validation corpus, issue
    # #441): previously these had no Tier-1 rule at all and depended
    # entirely on Tier 2's folder/filename-keyword fallback, so e.g. a bare
    # "shoreline.shp" at the root of an archive fell through to "unknown".
    r("shp",  "data", readable = FALSE),
    r("dbf",  "data", readable = FALSE),
    r("shx",  "data", readable = FALSE),
    r("prj",  "data", readable = FALSE),
    r("sbn",  "data", readable = FALSE),
    r("sbx",  "data", readable = FALSE),
    r("cpg",  "data", readable = FALSE),
    r("gpkg", "data", readable = FALSE),
    # GIS raster data and its sidecar files (#488): a world file (.tfw/.tifw)
    # georeferences a raster, .ovr holds a raster's overview pyramids, and
    # NetCDF (.nc), raster-package grids (.grd/.gri), band files (.bil) and
    # GDAL virtual rasters (.vrt) are raster datasets themselves. KML/KMZ
    # (Google Earth) is vector data; metacheck::file_types calls it "image".
    # The rasters these describe are mostly .tif, which is handled by
    # .is_geotiff() in data_classify_files(), since a .tif can also be a photo.
    r("tfw",  "data", readable = FALSE),
    r("tifw", "data", readable = FALSE),
    r("ovr",  "data", readable = FALSE),
    r("nc",   "data", readable = FALSE),
    r("grd",  "data", readable = FALSE),
    r("gri",  "data", readable = FALSE),
    r("bil",  "data", readable = FALSE),
    r("vrt",  "data", readable = FALSE),
    r("kml",  "data", readable = FALSE),
    r("kmz",  "data", readable = FALSE),
    # Phylogenetic tree formats (Nexus, Newick, Phylip) -- confirmed corpus
    # evidence (issue #441) of papers citing these as their archived data
    # format, previously falling through to "unknown" with no Tier-1 rule.
    r("nex",  "data", readable = FALSE),
    r("nwk",  "data", readable = FALSE),
    r("tre",  "data", readable = FALSE),
    r("phy",  "data", readable = FALSE),
    # Mass spectrometry data formats -- same corpus-confirmed gap as above.
    r("mzxml","data", readable = FALSE),
    r("mztab","data", readable = FALSE),
    # 3D point-cloud/mesh SCAN data (e.g. a specimen or environment capture).
    # Deliberately separate from .stl, which stays under the existing "3D"
    # coarse crosswalk (-> materials): in practice .stl much more often names
    # a 3D-PRINTABLE model than a scan of research content, a distinction
    # worth preserving rather than merging the two extensions' treatment.
    r("ply",  "data", readable = FALSE),
    # Generic plain-text tabular data -- a real, if informal, convention
    # distinct from ".txt" (whose own coarse type is "text"/documentation-
    # leaning, not data). Genuinely ambiguous with ".tab" as a document
    # abbreviation in some fields, but corpus evidence (issue #441) is
    # specifically these being cited as data files.
    r("tab",   "data", readable = TRUE),
    r("table", "data", readable = TRUE),
    # Corpus-confirmed data formats with no prior Tier-1 rule (issue #456):
    # .rdat is R's dput()-based ASCII data dump (distinct from the already
    # format-locked binary .rda/.rdata above); .str is STRUCTURE
    # population-genetics software input; .dtg is DTAG marine-mammal
    # biologging sensor output.
    r("rdat",  "data", readable = FALSE),
    r("str",   "data", readable = FALSE),
    r("dtg",   "data", readable = FALSE),
    # Trial-level behavioural-task data. Inquisit .iqdat is tab-delimited
    # TEXT, so it is real, readable research data and downloads under the
    # default `download = "data"`; its paradata can be extracted.
    r("iqdat","data", readable = FALSE),
    # Per-participant / per-tool research data confirmed from real corpus
    # examples (.metacheck_repo_cache, 849 cached repositories): .topd (raw
    # per-participant behavioural files, e.g. "plt_10mo/01-1-1009.topd"),
    # .psydat (PsychoPy's own binary per-participant data file), .set
    # (EEGLAB dataset, paired with .fdt), .numbers (Apple Numbers
    # spreadsheet, same family as .xlsx/.ods -- no metacheck reader yet).
    r("topd",  "data", readable = FALSE),
    r("psydat","data", readable = FALSE),
    r("set",   "data", readable = FALSE),
    r("numbers","data",readable = FALSE),
    # E-Prime MERGED data output (sibling of .edat/.edat2, but the merged
    # multi-participant export rather than a single-participant recording).
    r("emrg2", "data", readable = FALSE),
    # NVivo (qualitative analysis software) project file: bundles coded
    # qualitative source content (text/audio/video/image) plus the
    # researcher's analytic annotations on it.
    r("nvp",   "data", readable = FALSE),
    # Other qualitative-analysis-software project files -- same treatment as
    # .nvp (coded source content + analytic annotations). NOT corpus-
    # confirmed (see the EEG/neuroimaging block above for why); .qdpx is the
    # REFI-QDA vendor-neutral exchange format used across ATLAS.ti/MAXQDA/
    # NVivo/Dedoose alike, so it is the single most likely of these to
    # actually appear in an open-science deposit.
    r("qdpx",   "data", readable = FALSE),  # REFI-QDA exchange format
    r("atlproj","data", readable = FALSE),  # ATLAS.ti project
    # Physiological/EEG recording formats. .edf is European Data Format;
    # .vmrk/.vhdr are BrainVision's marker/header files (paired with a
    # binary .eeg data file); .acq is BIOPAC AcqKnowledge data (confirmed
    # against uwmadison-chm/bioread's own test fixtures).
    r("edf",  "data", readable = FALSE),
    r("vmrk", "data", readable = FALSE),
    r("vhdr", "data", readable = FALSE),
    r("acq",  "data", readable = FALSE),
    # NLP parse/annotation formats (confirmed against the naturalstories
    # corpus: languageMIT/naturalstories/parses/{penn,stanford,ud}/...) --
    # derived linguistic data, not source code.
    r("conllx","data",readable = FALSE),
    r("tok",  "data", readable = FALSE),
    r("t2c",  "data", readable = FALSE),
    r("consfeatures","data",readable = FALSE),
    r("depfeatures","data",readable = FALSE),
    # EEG/physiological/neuroimaging RAW DATA formats. UNLIKE every other row
    # in this registry, these are NOT confirmed against a real example in
    # .metacheck_repo_cache (a dedicated search found zero occurrences across
    # all 849 cached repositories -- this corpus skews behavioural/survey,
    # not neuroimaging/EEG-hardware studies). Added anyway because they are
    # standardised, unambiguous formats with essentially no collision risk
    # against anything else in this registry (.fif is the one overlap, and it
    # already resolves to "data" above for the same reason). Revisit/verify
    # against a real example if one turns up.
    r("bdf",  "data", readable = FALSE),  # BioSemi EEG
    r("cnt",  "data", readable = FALSE),  # Neuroscan/ANT Neuro EEG
    r("gdf",  "data", readable = FALSE),  # g.tec EEG
    r("mff",  "data", readable = FALSE),  # EGI Netstation EEG
    r("xdf",  "data", readable = FALSE),  # Lab Streaming Layer
    r("nii",  "data", readable = FALSE),  # NIfTI (fMRI)
    r("dcm",  "data", readable = FALSE),  # DICOM (medical imaging)
    r("mnc",  "data", readable = FALSE),  # MINC (neuroimaging)
    r("mgz",  "data", readable = FALSE),  # FreeSurfer
    r("mgh",  "data", readable = FALSE),  # FreeSurfer
    r("gii",  "data", readable = FALSE),  # GIFTI (surface neuroimaging)
    # Database files holding real research data (psiturk participant
    # records, WebGazer training data).
    r("db",     "data", readable = FALSE),
    r("sqlite", "data", readable = FALSE),
    # .asc is generic ASCII text; in real corpus context it is an SR
    # Research EyeLink eye-tracking data export (confirmed under an
    # "Eye-Tracking/data/" folder).
    r("asc", "data", readable = FALSE),

    # -- Materials ---------------------------------------------------------
    r("exe",  "materials"), r("dmg",  "materials"), r("app",  "materials"),
    r("jar",  "materials"), r("msi",  "materials"), r("deb",  "materials"),
    r("rpm",  "materials"),
    # Compiled binaries / installer packages, not source: elf is a compiled
    # Linux binary; msix/msixbundle are Windows installer packages; jnlp is a
    # Java Web Start launcher (XML pointing at a Java app to fetch and run).
    r("elf",  "materials"), r("msix", "materials"), r("msixbundle", "materials"),
    r("jnlp", "materials"),
    # Shell scripts are code the authors wrote to run their analysis (in one
    # deposit the 9 .sh files were the pipeline its README describes), not
    # materials; they were code in repo_check's counts and materials in its
    # File Classification (#648). metacheck does not run them, so no code_lang.
    r("sh",   "code"), r("bash", "code"), r("zsh",  "code"),
    r("bat",  "code"), r("cmd",  "code"), r("ps1",  "code"),
    r("dll",  "materials"), r("so",   "materials"), r("dylib","materials"),
    r("lua",  "materials"), r("psyexp","materials"), r("osexp","materials"),
    # E-Prime .edat/.edat2 are proprietary BINARY (OLE compound documents)
    # that metacheck cannot read at all -- .eprime_is_export() rejects them,
    # so a downloaded .edat always fails to parse and yields nothing. The
    # analysable data lives in E-Prime's plain-.txt export (detected from
    # content via .eprime_is_export()). So .edat/.edat2 are classed
    # "materials": recorded in the manifest as present, but never downloaded.
    r("edat", "materials"), r("edat2","materials"),
    # Experiment-runner project/task files confirmed against real corpus
    # examples: .iqx is Inquisit's own experiment-script format (sibling to
    # .iqdat's data output); .resx/.pdb/.manifest/.cache/.myapp/.settings/
    # .sln/.user/.vbproj/.suo are Visual Studio IDE/build scaffolding bundled
    # alongside one corpus study's custom VB experiment program (not research
    # content, but part of the runnable software); .a7p/.ebs/.ebs2/.es/.es2/
    # .wndpos/.exp are DirectRT/Inquisit-family task-definition files;
    # .pde is a Processing/DMDX-style stimulus-presentation file; .mexw64 is
    # a compiled MATLAB MEX binary (Windows); .binarypb is a compiled
    # MediaPipe model binary (WebGazer eye-tracking). .opf is Datavyu (video
    # coding tool, Databrary spinoff) -- confirmed via databrary/pyvyu, a
    # library built specifically to parse Datavyu .opf files; the sampled
    # "costly_template.opf" name suggests a coding-scheme template
    # (apparatus) rather than coded results.
    r("iqx",      "materials"), r("resources", "materials"),
    r("resx",     "materials"), r("pdb",       "materials"),
    r("manifest", "materials"), r("cache",     "materials"),
    r("myapp",    "materials"), r("settings",  "materials"),
    r("sln",      "materials"), r("user",      "materials"),
    r("vbproj",   "materials"), r("suo",       "materials"),
    r("a7p",      "materials"), r("ebs",       "materials"),
    r("ebs2",     "materials"), r("es",        "materials"),
    r("es2",      "materials"), r("wndpos",    "materials"),
    r("exp",      "materials"), r("pde",       "materials"),
    r("mexw64",   "materials"), r("binarypb",  "materials"),
    r("opf",      "materials"),
    # Build/cache artifacts: automatically generated byproducts of running
    # code, not authored content or research data -- .pyc (Python bytecode,
    # confirmed under __pycache__/), .map (JS source maps for vendor
    # libraries like Bootstrap/jQuery, confirmed under a docs/deps/ folder),
    # .rdb/.rdx (R's own knitr lazy-load cache pair, confirmed via knitr's
    # own cache.R source using tools:::makeLazyLoadDB). Filed as materials
    # (the "bundled with the software/tooling, not itself analytic content"
    # bucket), matching the earlier IDE/build-scaffolding batch above.
    r("pyc", "materials"), r("map", "materials"),
    r("rdb", "materials"), r("rdx", "materials"),

    # -- Output ------------------------------------------------------------
    # .spv/.smcl have full readers (import_stat_output()/import_stata_smcl(),
    # R/spv.R, R/stata.R) that recover their embedded analysis syntax as a
    # sibling code file -- the .spv/.smcl row ITSELF still stays data_type
    # "output" (see .code_expand_spv()/.code_expand_smcl(), R/code_check.R);
    # only the recovered syntax becomes a checked code file.
    r("spv",  "output", readable = FALSE),
    r("smcl", "output", readable = FALSE),
    r("fig",  "output", readable = FALSE),
    # A .pgf is a figure written for LaTeX (matplotlib's PGF backend), the
    # figures of a paper as the code produced them.
    r("pgf",  "output", readable = FALSE),
    # A .out is Mplus's rendered output. Unlike .spv/.smcl (unambiguously
    # SPSS/Stata-specific), ".out" is a generic extension also used for
    # compiled Unix binaries and unrelated tool logs, so a false positive
    # here is genuinely possible from extension alone -- classification
    # still keys on the extension (content can't be checked before a file is
    # downloaded), but data_check() reclassifies any downloaded .out back to
    # "unknown" if .mplus_is_genuine_output() (R/mplus.R) rejects it.
    r("out",  "output", readable = FALSE),
    # .rout is an R console transcript (Rscript's own ".Rout" convention,
    # confirmed against real corpus examples under a "PACE R_Code..." study)
    # -- a rendered run log, not source. .amosoutput/.amp/.amw/.bk1/.bk2/
    # .amosp are AMOS SEM software's own output-file family (confirmed
    # against one corpus study's CFA_AMOS/ folder). .afdesign (Affinity
    # Designer) and .pt (PyTorch torch.save() model checkpoint) are both
    # GENERATED artifacts from running analysis/training code -- an editable
    # source figure and a trained-model checkpoint respectively, not raw
    # collected data.
    r("rout",       "output"), r("amosoutput", "output"),
    r("amp",        "output"), r("amw",        "output"),
    r("bk1",        "output"), r("bk2",        "output"),
    r("amosp",      "output"), r("afdesign",   "output"),
    r("pt",         "output"),

    # -- Documentation -----------------------------------------------------
    # A Qualtrics survey-definition file (.qsf) is the survey's own codebook:
    # it carries every question's wording and its response options with
    # coded values (see parse_qsf()). Classing it as documentation (with
    # doc_role "codebook") makes it download under the default
    # `download = "data"` and routes it into codebook_check's parser.
    r("qsf",  "documentation"),
    # A LimeSurvey survey-structure file (.lss) is the same for LimeSurvey:
    # parse_lss() reads its questions and coded answer options.
    r("lss",  "documentation"),
    # A Stata plain-text log (`log using foo.log`, the un-marked-up sibling
    # of .smcl -- both come from Stata's own `log using` command) is treated
    # as documentation for now: no confirmed real-corpus example exists to
    # validate a "is this genuinely Stata output" sniffer against (unlike
    # .out, which DOES have .mplus_is_genuine_output() built and verified).
    # Revisit if/when a real .log example turns up.
    r("log",  "documentation"),
    # Bibliography / manuscript-typesetting support files (LaTeX/citation
    # tooling), confirmed against real corpus examples (bibliography/
    # library.bib, apa.csl, plos2015.bst, wlscirep.cls, jabbrv.sty) --
    # explanatory/reference material for the manuscript, not analytic
    # content. .cff is the Citation File Format; .gdoc/.url are shortcut
    # files pointing at external documents (Google Docs, OSF links); .aux/
    # .fff/.thmx are LaTeX/Office build byproducts of a rendered document;
    # .dcf is an R-package-style DESCRIPTION-format metadata file; .drawio
    # is diagram source. .key (Apple Keynote) is locked to documentation
    # here rather than left to the materials/ folder-keyword rule: it is
    # fundamentally a slide-deck format like .pptx, even though some corpus
    # examples sit inside a "Materials/" folder.
    r("bib", "documentation"), r("csl", "documentation"),
    r("bst", "documentation"), r("cls", "documentation"),
    r("sty", "documentation"), r("cff", "documentation"),
    r("gdoc","documentation"), r("url", "documentation"),
    r("aux", "documentation"), r("fff", "documentation"),
    r("thmx","documentation"), r("dcf", "documentation"),
    r("drawio","documentation"), r("key", "documentation"),
    # Stata's help files, which come with every Stata command a deposit
    # bundles (#648: 20 .sthlp/.hlp files beside the .ado files in one
    # deposit's extra_ados/ folder were "unknown")
    r("sthlp", "documentation"), r("hlp", "documentation"),
    # .cgi is a generic Common-Gateway-Interface script marker; in real
    # corpus context it names a saved Ovid literature-search results
    # webpage ("ovidweb.cgi"), not an executable script -- reference
    # material for a literature search, not analytic content.
    r("cgi", "documentation")
  )
})()

# Text-document formats the "data" name keyword never turns into data (see
# data_classify_files()).
# A web page or Markdown file is a document too: "data_report.html", a knitted
# report, was classed as data for the word in its name (#648, K8d).
.document_exts <- c("doc", "docx", "odt", "pdf", "rtf", "html", "htm", "md")

# Which .tif/.tiff files in a listing are GIS rasters rather than images: those
# in a folder that also holds a GIS file (a shapefile part, a world file, a
# GDAL sidecar, another raster format). Judged per folder, so a deposit's
# photos/ folder keeps its images while its maps/ folder counts as data. When
# only base names are given, the whole listing counts as one folder.
# `path` is the listing's file paths (or names); returns a logical vector.
.is_geotiff <- function(path) {
  p <- tolower(gsub("\\\\", "/", path))
  dir <- dirname(p)
  gis <- grepl("\\.(shp|shx|prj|cpg|sbn|sbx|gpkg|geojson|tfw|tifw|ovr|nc|grd|gri|bil|vrt|kml|kmz)$|\\.aux\\.xml$", p)
  grepl("\\.tiff?$", p) & dir %in% dir[gis]
}

# Format-locked lookup used by data_classify_files() Tier 1. Kept as a plain
# named vector (not the full data frame) so existing `.fixed_ext_type[ext]`
# call sites are untouched; built from .ext_registry so it can never drift
# from the readable/code_lang/mime columns derived from the same rows.
.fixed_ext_type <- stats::setNames(
  .ext_registry$data_type[!is.na(.ext_registry$data_type)],
  .ext_registry$ext[!is.na(.ext_registry$data_type)]
)

#' Classify repository files into data_check semantic types
#'
#' Rules-only classifier used by the `data_check` module when the LLM is off.
#' Layers metacheck's `file_category()` (name-based readme/codebook/data/code
#' rules) over an extension crosswalk built on `metacheck::file_types`, then
#' applies format-locked extension overrides.
#'
#' @param file_name a character vector of file names (basenames)
#' @param file_path optional character vector, same length as `file_name`: the
#'   full repo-relative path of each file (e.g. `"ResearchBox 801/Materials/
#'   Informant Survey_Redacted.pdf"`). When supplied, a keyword found ANYWHERE
#'   in the path (a folder segment OR the filename itself -- see the Tier 2
#'   keyword table below) reclassifies a file. A researcher's own naming,
#'   whether the folder or the file, is a stronger, more deliberate signal
#'   than a generic extension like `.pdf`/`.docx`/`.txt`, which could hold
#'   anything (a PDF questionnaire is materials; a PDF preprint is
#'   documentation; the extension alone cannot tell them apart, but the
#'   author's own naming can). Does NOT override a format-locked type
#'   (`.fixed_ext_type`, or `file_category()`'s own hard rules): a genuine
#'   `.csv`/`.R`/`.sav` found under a mislabelled "Materials/" folder still
#'   classifies by its real format, since the extension is stronger evidence
#'   of what the file actually IS than a name is. `NULL` (the default)
#'   disables this layer entirely, unchanged from before.
#' @param group optional vector, same length as `file_name`: the repository
#'   each file is in. Code in a folder named after a release of a program
#'   (`"jspsych-6.3.1/"`) is material by others only when its repository also
#'   holds code outside that folder; the authors' own code released from
#'   GitHub sits in such a folder too (`"analysis-v2.1.0/"`). `NULL` counts
#'   all files as one repository.
#'
#' @returns a character vector of data_check types (see `.data_check_types`);
#'   `"unknown"` when no rule fires. See `.data_doc_role()` for the finer
#'   readme/codebook/supplemental distinction within `"documentation"`.
#' @author Daniel Lakens and Levi Baruch
#' @export
#'
#' @examples
#' data_classify_files(c("data.csv", "analysis.R", "README.md", "codebook.xlsx"))
data_classify_files <- function(file_name, file_path = NULL, group = NULL) {
  n <- length(file_name)
  if (n == 0) return(character(0))
  # a name that is not valid UTF-8 (a zip's old Windows name) stopped the
  # string functions below with "invalid multibyte string" (U76); it is
  # classified from a valid copy (only the classes are returned)
  file_name <- .utf8_lines(as.character(file_name))
  if (!is.null(file_path)) file_path <- .utf8_lines(as.character(file_path))

  # -- Tier 1: format-locked classification ----------------------------------
  # Nothing below this point can override a Tier 1 result. `file_category()`'s
  # hard rules (sure_class: stats/data/code, and the .jasp/.por data+stats
  # compound) key on the file's actual FORMAT, not its name -- translate its
  # old-style labels ("readme", "codebook") into the 6-way data_check
  # vocabulary here so only this one place needs to know about that mapping.
  cat_raw <- file_category(file_name)$file_category
  cat <- dplyr::case_when(
    cat_raw %in% c("readme", "codebook") ~ "documentation",
    .default = cat_raw
  )
  ext <- tolower(tools::file_ext(file_name))
  fixed <- unname(.fixed_ext_type[ext])
  locked <- dplyr::coalesce(fixed, cat)          # fixed extension wins over cat_raw

  # -- Tier 2: keyword-in-name overrides -------------------------------------
  # An explicit category word in the researcher's own folder or file naming
  # ("Materials/", "Results.docx", "analysis_code.zip") is a more deliberate,
  # direct signal than a generic extension like .pdf/.docx/.txt/.html/.zip,
  # each of which could hold almost anything. Checked as whole NAME TOKENS --
  # bounded by "/", "_", "-", ".", space, or start/end of string -- never as a
  # bare substring: R regex's \b treats "_" as a word character, so \b alone
  # would silently miss "my_output_log.html" (verified directly against that
  # string, not by reasoning about the regex), and a bare substring match
  # would wrongly fire on "metadata.csv" or "encoding.csv" for "data".
  # Ordered most-specific-first so a compound (codebook, prereg) is claimed
  # before a shorter generic word (code, data) could grab part of it.
  path_for_kw <- if (!is.null(file_path)) {
    ifelse(is.na(file_path) | !nzchar(file_path %||% ""), file_name, file_path)
  } else file_name
  path_lc <- tolower(path_for_kw)

  tok <- function(pattern) paste0("(^|[/_. -])(", pattern, ")($|[/_. -])")
  keyword_rules <- list(
    list(type = "documentation", pattern = "readme"),
    list(type = "documentation", pattern = "code[ _.-]?book"),
    list(type = "documentation", pattern = "pre[ _-]?reg(istration)?"),
    list(type = "materials",     pattern = "materials|stimuli|stimulus"),
    list(type = "data",          pattern = "data"),
    list(type = "code",          pattern = "code|script"),
    list(type = "output",        pattern = "output|results")
  )

  # FIRST match wins: once a rule has claimed a row (type != locked), a LATER
  # rule must not overwrite it -- e.g. "code_book.csv" matches BOTH the
  # codebook pattern (rule 2) and the bare code|script pattern (rule 6), and
  # without this guard rule 6 would silently clobber rule 2's correct
  # "documentation" back to the wrong "code" on every subsequent iteration
  # (caught by testing the exact string "code_book.csv", not by reasoning
  # about the loop).
  coarse <- filetype(file_name)                  # named vector, may be "a;b"
  coarse_first <- sub(";.*$", "", unname(coarse))
  type <- locked
  claimed <- !is.na(locked)
  for (rule in keyword_rules) {
    hit <- grepl(tok(rule$pattern), path_lc) & is.na(fixed) & !claimed
    # A text document is almost never a data file, so "data" in its name or
    # folder describes what it documents: "Data description.docx" is the
    # deposit's README (#487), and a PDF in "Data/" is not a dataset. It
    # falls through to the crosswalk below, which makes it documentation.
    if (rule$type == "data") hit <- hit & !ext %in% .document_exts
    # Media files are never code; "data" can still claim them. Five extensions
    # that file_types lists with the media are not media in a code folder:
    # OpenSCAD programs, machine instructions, module files, subtitles and
    # GPS tracks.
    if (rule$type == "code")
      hit <- hit & (!coarse_first %in% c("image", "audio", "video", "3D", "font") |
                      ext %in% c("scad", "gcode", "mod", "srt", "gpx"))
    type[hit] <- rule$type
    claimed <- claimed | hit
  }

  # -- GeoTIFF ----------------------------------------------------------------
  # A .tif is a photograph or a raster dataset, and the crosswalk below would
  # call it an image (materials). Next to GIS files it is the raster: a
  # land-cover map beside the study's shapefiles (#488). Files are only
  # listed, not read, at this point, so the TIFF's own geographic tags
  # cannot be checked. A .tif a keyword rule already placed keeps its type.
  is_tif <- ext %in% c("tif", "tiff") & !claimed
  if (any(is_tif)) type[is_tif & .is_geotiff(path_for_kw)] <- "data"
  # A GDAL sidecar ("map.tif.aux.xml") holds a raster's georeferencing and
  # statistics; its ".xml" extension alone would make it code.
  type[grepl("\\.aux\\.xml$", path_lc)] <- "data"

  # -- Tier 3: coarse crosswalk fallback -------------------------------------
  # Whatever Tier 1/2 left unresolved falls back to metacheck::file_types via
  # .file_type_crosswalk (e.g. image -> materials, text -> documentation).
  crosswalked <- unname(.file_type_crosswalk[coarse_first])
  type <- ifelse(is.na(type), crosswalked, type)

  # ro-crate-metadata.json and dataset_description.json are collection-level
  # documentation (see .data_doc_role()), never code or data -- without this
  # override their .json extension would crosswalk to "code"/"data" via the
  # coarse file_types table (D90).
  type[grepl("^(ro-crate-metadata|dataset_description)\\.json$",
             tolower(basename(file_name)))] <- "documentation"

  # A licence file without an extension (LICENSE, LICENCE, COPYING) is the
  # deposit's licence, like LICENSE.md; with no extension nothing above
  # recognised it, and it was "unknown".
  base_lc <- tolower(basename(file_name))
  type[grepl("^(licen[sc]e|copying)$", base_lc)] <- "documentation"
  # A licence that names what it covers ("LICENSE_code_MIT.txt",
  # "license_data.txt") is a licence too, not code or data for the word in its
  # name (#648, K8d); only as a text document.
  type[grepl("^(licen[sc]e|copying)[_. -]", base_lc) &
         ext %in% c("", "txt", "md", "rst", "html", "htm", "pdf", "rtf")] <- "documentation"
  # A list of the packages a program needs (requirements.txt, Pipfile) belongs
  # with the code that uses it; as a .txt it was classified as documentation.
  type[grepl("^(requirements|constraints)([_.-][a-z0-9]+)*\\.(txt|in)$|^pipfile(\\.lock)?$",
             base_lc)] <- "code"
  # A file that builds or runs the analysis has a fixed name without an
  # extension (Makefile, Dockerfile, Snakefile, Binder's postBuild), and a
  # project's notices are named like its licence (NOTICE, NEWS, CHANGELOG);
  # all were "unknown" (#648: 290 files in 68 of 563 papers had no extension).
  # Only files nothing else typed ("makefile.txt" stays documentation).
  type[is.na(type) & grepl("^(makefile|gnumakefile|dockerfile|containerfile|snakefile|vagrantfile|justfile|postbuild)([_.-][a-z0-9_]+)?$",
                           base_lc)] <- "code"
  type[is.na(type) & grepl("^(notice|news|changelog|changes|authors|contributors|citation|copyright)$",
                           base_lc)] <- "documentation"

  type[is.na(type)] <- "unknown"

  # Code by others that the deposit bundles (a library, a toolbox, Stata
  # packages; see .is_others_code_path()) is material the analysis uses, not
  # the authors' code (#648, K5). Only code: data in such a folder stays data.
  type[type == "code" & .is_others_code_path(path_for_kw, is_code = type == "code",
                                             group = group)] <- "materials"

  # A single compressed file ("scan.nii.gz", "trials.csv.gz", not a .tar.gz)
  # holds one file, which is what it is (see .file_type_crosswalk); as an
  # archive it was "unknown" until data_check opened it. data_check still
  # downloads and opens it by its name (.is_single_compress()).
  gz <- type == "unknown" & .is_single_compress(file_name)
  if (any(gz)) {
    strip <- function(x) sub("\\.(gz|bz2|xz)$", "", x, ignore.case = TRUE)
    inner <- data_classify_files(strip(file_name[gz]),
                                 if (!is.null(file_path)) strip(path_for_kw[gz]))
    type[gz] <- inner
  }
  type
}

# Configuration files of an R package's build, test and website services
# (see .is_r_package_file() below for why they are left out of its check).
.is_r_package_service_file <- function(path) {
  base <- tolower(basename(path))
  base %in% c(".travis.yml", "codecov.yml", ".codecov.yml", "appveyor.yml",
              ".appveyor.yml", ".gitlab-ci.yml", "_pkgdown.yml", ".covrignore",
              ".rbuildignore", ".lintr") |
    grepl("(^|/)\\.(github|circleci)/", path, ignore.case = TRUE)
}

#' Identify files that belong to an R package's own source tree
#'
#' An R package repository (or a package kept in a subfolder of a larger
#' repository) is not itself research data or analysis code -- it is
#' reusable software infrastructure, and its `.R` files, `DESCRIPTION`,
#' `NAMESPACE`, `man/`, and `tests/` are package scaffolding rather than
#' the study's data/code. Detected by the standard CRAN/R-package fingerprint:
#' a `DESCRIPTION` file containing a `Package:` field, plus a `NAMESPACE`
#' file, both directly inside the same folder. Only that folder's own
#' fingerprint is checked (not, say, `DESCRIPTION` and `NAMESPACE` sitting in
#' two different folders that happen to share a repository).
#'
#' A repository can hold more than one R package (e.g. a monorepo of
#' packages), and a package can sit in a subfolder rather than at the
#' repository root, so detection runs per folder rather than assuming the
#' whole repository is-or-isn't a package.
#'
#' Detection works from file NAMES alone (no download needed): a `DESCRIPTION`
#' file and a `NAMESPACE` file directly inside the same folder is the
#' fingerprint every R package has, whether on CRAN or in a git repository
#' that has been through `devtools::document()`/`R CMD build` at least once.
#' Only files that are actually PART of the package -- `DESCRIPTION`/
#' `NAMESPACE` themselves, and anything under that folder's `R/`, `man/`,
#' `tests/`, `vignettes/`, `data/`, `inst/`, or `src/` subdirectories -- are
#' candidates for exclusion; a sibling file sitting directly in the same
#' folder (e.g. a study's `analysis.R` kept alongside a package it depends
#' on) is NOT swept in just because it shares that folder.
#'
#' A package detected at the REPOSITORY ROOT is only excluded if at least one
#' file OUTSIDE it classifies (via `data_classify_files()`, the same rules-
#' based classifier `data_check` itself uses) as real `"data"` or `"code"` --
#' not merely present, since packaging scaffolding (`.gitignore`, `LICENSE`,
#' `README`, a `Flowchart.png` a README embeds, `*.Rproj`, CI config, etc.)
#' commonly sits alongside a package's DESCRIPTION/NAMESPACE without being
#' the study's own content. This distinguishes two real cases that both
#' fingerprint as "DESCRIPTION+NAMESPACE at the root": a study that shares
#' its own data and analysis code AS an R package (the package IS the
#' deposit -- nothing to exclude, since nothing data/code-shaped lives
#' outside the package for the study's content to be) versus a study's
#' repository that happens to bundle a vendored copy of someone else's
#' package alongside the study's own files (here the vendored package's
#' DESCRIPTION/NAMESPACE sits alongside the study's own real data/code, so
#' only the vendored package's own files are excluded). The same check holds
#' for a package in a subfolder: a paper's own package can sit one folder
#' down with nothing beside it ("good 2/" in github.com/afernandez1303/good,
#' 10.1111/2041-210X.14387, #505), and leaving it out left the paper with no
#' files at all. The check is made once for the repository: files of any
#' package do not count as content outside the packages, so a repository of
#' nothing but packages keeps all of them.
#'
#' @param file_path a character vector of repo-relative file paths (as found
#'   in `all_files$file_path`, all belonging to the same `repo_url`)
#'
#' @returns a logical vector, same length as `file_path`: `TRUE` for every
#'   file that is part of a detected R package (the `DESCRIPTION`/`NAMESPACE`
#'   themselves, plus their standard package subdirectories) AND that package
#'   is being excluded (packages are only excluded when real data or code is
#'   in the repository outside every package, wherever the package sits).
#' @keywords internal
.is_r_package_file <- function(file_path) {
  n <- length(file_path)
  if (n == 0) return(logical(0))

  known <- !is.na(file_path) & nzchar(file_path)
  path <- gsub("\\\\", "/", ifelse(known, file_path, "<na>"))
  dir  <- dirname(path)
  dir[path == basename(path)] <- "."
  base_lc <- toupper(basename(path))

  has_description <- known & base_lc == "DESCRIPTION"
  has_namespace   <- known & base_lc == "NAMESPACE"

  pkg_dirs <- intersect(dir[has_description], dir[has_namespace])
  if (length(pkg_dirs) == 0) return(rep(FALSE, n))

  # the package's own DESCRIPTION/NAMESPACE, or anything under one of its
  # standard subdirectories -- NOT every file that merely sits in the same
  # folder as those two. Compared as PATH SEGMENTS (split on "/"), never as a
  # substring match, so e.g. "analysis.R" at package root is not mistaken for
  # living under an "R" subdirectory just because its extension is ".R".
  pkg_subdirs <- c("R", "man", "tests", "vignettes", "data", "inst", "src")
  member_of <- function(i) {
    d <- dir[i]
    for (pd in pkg_dirs) {
      if (identical(d, pd)) {
        if (base_lc[i] %in% c("DESCRIPTION", "NAMESPACE")) return(pd)
        next
      }
      rel <- if (identical(pd, ".")) d else {
        prefix <- paste0(pd, "/")
        if (!startsWith(d, prefix)) NA_character_
        else substr(d, nchar(prefix) + 1L, nchar(d))
      }
      if (!is.na(rel) && strsplit(rel, "/", fixed = TRUE)[[1]][1] %in% pkg_subdirs) {
        return(pd)
      }
    }
    NA_character_
  }
  owner <- vapply(seq_len(n), member_of, character(1))
  is_pkg_member <- known & !is.na(owner)

  outside_idx <- which(!is_pkg_member & known)
  # an RStudio project marker (e.g. "BaBA.Rproj") classifies as "code" by
  # extension alone under data_classify_files(), but it is packaging
  # config, not a real analysis script -- exclude it here rather than loosen
  # the general-purpose classifier just for this one packaging artifact.
  outside_idx <- outside_idx[!grepl("\\.rproj$", basename(path[outside_idx]), ignore.case = TRUE)]
  # The same holds for the configuration files of a package's build, test
  # and website services (Travis, AppVeyor, GitHub Actions, codecov,
  # pkgdown, ...): .yml files classify as "code" by extension, so a
  # .travis.yml or codecov.yml next to a root-level package made the
  # package look vendored and discarded all of its real files (#469).
  # Matched by exact name or folder, not every .yml: a paper's own
  # config.yml can be real analysis settings. These files are only left
  # out of this decision; they stay in the file list.
  outside_idx <- outside_idx[!.is_r_package_service_file(path[outside_idx])]
  # A README is not data or code, also when written as R Markdown (the
  # README.Rmd from which a package's README.md is made classifies as code
  # by its extension); repo_check counts it as a README (.is_readme_name()).
  outside_idx <- outside_idx[!.is_readme_name(basename(path[outside_idx]))]
  outside_types <- data_classify_files(basename(path[outside_idx]), path[outside_idx])
  if (!any(outside_types %in% c("data", "code"))) {
    # nothing data/code-shaped outside the packages, wherever they sit: the
    # packages ARE the deposit, so none of their files is excluded (#505)
    is_pkg_member[] <- FALSE
  }

  is_pkg_member
}

#' A name for each file that is unique within one data_check run
#'
#' `data_check` keeps every table it reads, and every column and finding of
#' it, under this name (`source_file`), and `codebook_check` looks the tables
#' up by it. The file name alone is not unique: a measurement repository can
#' hold a `log.csv` in every scan folder, and keyed by name only one of them
#' was kept and checked. The name is the file name when no other file has it,
#' so nothing changes for most repositories; else the file's path in the
#' repository; and where even that repeats (the same path in two
#' repositories), the repository's name in front.
#'
#' @param file_name a character vector of file names (basenames)
#' @param file_path a character vector of paths in the repository, or NULL
#' @param repo a character vector naming each file's repository, or NULL
#'
#' @returns a character vector of unique names, as long as `file_name`
#' @keywords internal
.data_source_keys <- function(file_name, file_path = NULL, repo = NULL) {
  key <- as.character(file_name)
  repeated <- function(x) x %in% x[duplicated(x)]
  if (!is.null(file_path)) {
    path <- gsub("\\\\", "/", as.character(file_path))
    use <- repeated(key) & !is.na(path) & nzchar(path)
    key[use] <- path[use]
  }
  if (!is.null(repo)) {
    use <- repeated(key) & !is.na(repo) & nzchar(repo)
    key[use] <- paste0(repo[use], ": ", key[use])
  }
  make.unique(key, sep = " #")
}

#' Classify a documentation file's fine-grained role
#'
#' Within `data_classify_files()`'s coarse `"documentation"` type, distinguish
#' the specific artifact: the (collection-level) readme, a codebook, or plain
#' supplemental text (preprints, slide decks, Word docs). This is the axis
#' `psychds_check` uses to decide root-vs-per-study placement and that
#' `codebook_check` uses to select which files to parse -- orthogonal to
#' `data_type`, which only says "this is documentation of some kind."
#'
#' `ro-crate-metadata.json` is treated as a `"readme"` role: like a README, it
#' is collection-level (root, singular), never assigned to a single study.
#'
#' @param file_name a character vector of file names (basenames)
#' @param data_type the type of each file as `data_classify_files()` gave it
#'   with the folder path, so that the role agrees with it; `NULL` (the
#'   default) classifies the files here, by their names alone
#'
#' @returns a character vector: `"readme"`, `"license"`, `"codebook"`,
#'   `"supplemental"`, or `NA` for files that are not
#'   `data_type == "documentation"`.
#' @keywords internal
.data_doc_role <- function(file_name, data_type = NULL) {
  n <- length(file_name)
  if (n == 0) return(character(0))

  # The caller's classification when it has one: classifying again here, by
  # the name without the folder, took most of this function's time and could
  # contradict it ("Materials/notes.pdf" is materials, "notes.pdf" alone is
  # documentation).
  is_doc <- (data_type %||% data_classify_files(file_name)) %in% "documentation"
  cat_raw <- file_category(file_name)$file_category
  ext <- tolower(tools::file_ext(file_name))
  base <- basename(file_name)
  # A "Data description" file is the README by its name, in whatever folder it
  # lies (see below), so for these few files the name alone still decides.
  is_descr <- grepl("^data(set)?[ _.-]?descriptions?($|[ _.-])", tolower(base))
  descr_doc <- is_descr & is_doc
  if (!is.null(data_type) && any(is_descr))
    descr_doc[is_descr] <-
      data_classify_files(file_name[is_descr]) %in% "documentation"

  role <- dplyr::case_when(
    cat_raw == "readme" ~ "readme",
    grepl("^(ro-crate-metadata|dataset_description)\\.json$", base, ignore.case = TRUE) ~ "readme",
    grepl("^readme($|\\.)", tolower(base)) ~ "readme",
    # "Data description.docx" (title, creators, licence, folder layout and a
    # description of every file) is the deposit's README under another name
    # (#487). Only a documentation file gets the role, so a
    # "data_description.csv" table is not affected.
    descr_doc ~ "readme",
    # A LICENSE file is collection-level, like the readme (one licence for the
    # whole deposit, not per-study), so it gets the same root placement in
    # convert_psychds()'s target_of() -- see psychds_check.R.
    grepl("^(licen[sc]e|copying)($|\\.)", tolower(base)) ~ "license",
    cat_raw == "codebook" ~ "codebook",
    ext %in% c("qsf", "lss") ~ "codebook",
    is_doc ~ "supplemental",
    .default = NA_character_
  )
  role[!is_doc & is.na(role)] <- NA_character_
  role
}

# -- Data format (tabular vs raw) ---------------------------------------------

# The SINGLE source of truth for "can metacheck read this as a table": every
# extension with a branch in data_read_head()'s switch, and nothing else. Keep
# the two in lockstep -- adding a reader branch without adding its extension here
# (via .ext_registry's `readable` column) leaves the format downloaded but
# never read; adding it here without a reader branch makes data_read_head()
# return NULL for a file we promised was tabular.
#
# Three separate behaviours are derived from this one vector, which is why it
# must be capability-based rather than a hand-maintained wish list:
#   * data_format()  -> "tabular"/"raw", which gates DOWNLOADING in data_check
#   * psychds_check  -> which data files are converted to a Psych-DS _data.csv
#   * .psychds_write_data_csv() -> the converter that actually reads the bytes
# Previously this was maintained as its own hand-typed vector, itself already
# a fix for three EARLIER divergent lists (.ods was readable but never
# converted; formats with no reader branch were downloaded and silently read
# as NULL) -- now derived from .ext_registry so a new reader branch only needs
# updating in one place (the registry's `readable` column) instead of two.
.readable_extensions <- .ext_registry$ext[.ext_registry$readable]

#' Classify a data file as tabular or raw
#'
#' `"tabular"` means metacheck has a reader for the format (see
#' `.readable_extensions`), so the file can be downloaded, parsed for columns,
#' and converted to a Psych-DS CSV. Everything else is `"raw"`: it is recorded
#' and archived with its true extension, but never parsed as a table.
#'
#' @param ext a character vector of file extensions (no leading dot); case is
#'   ignored.
#'
#' @returns `"tabular"` or `"raw"` for each element (never `NA`; unknown
#'   extensions fall back to `"raw"`, since an unrecognised format has no
#'   reader).
#' @author Daniel Lakens and Levi Baruch
#' @export
#'
#' @examples
#' data_format(c("csv", "edf", "mp4", "sav"))
data_format <- function(ext) {
  ifelse(tolower(ext) %in% .readable_extensions, "tabular", "raw")
}

# The distinct text values of a column, in the order they first appear, with
# how often each occurs: as.character() and, with `trim`, trimws() are applied
# to each distinct value once, and values that become the same text are
# counted together. data_check's column checks work on these instead of on
# every value: a large data file repeats its values many times, and running
# trimws(), tolower() and gsub() on each of 160,000 values per column took
# most of data_check's time (#554). The checks give the same results, since
# each depends only on which values occur and how often. A column that is not
# a plain vector (a data frame or list inside the table) is turned into text
# first, as before. A number written as text has no spaces to trim.
.text_counts <- function(x, trim = TRUE) {
  # a column that was counted before (.text_precount())
  if (inherits(x, "text_counted")) return(if (trim) x$trimmed else x$raw)
  if (!is.atomic(x)) x <- as.character(x)
  if (!length(x)) return(list(values = character(0), n = integer(0)))
  u <- unique(x)
  n <- tabulate(match(x, u), nbins = length(u))
  s <- as.character(u)
  if (trim && !.plain_number(x)) s <- trimws(s)
  s_u <- unique(s)
  list(values = s_u, n = as.vector(rowsum(n, match(s, s_u))))
}

# The distinct text values of a column, counted once for the column checks
# that each call .text_counts() on it (data_check_empty(),
# data_check_case_issues(), data_check_whitespace(),
# data_check_numeric_in_text(), data_check_pii_values() and
# data_check_pii_freetext()): data_check runs them in turn on the same column,
# and each counted its values again. A column of numbers, which those checks
# do not turn into text, and a column without values are given back as they
# are.
.text_precount <- function(x) {
  if (is.numeric(x) || !length(x) || inherits(x, "text_counted")) return(x)
  raw <- .text_counts(x, trim = FALSE)
  s <- trimws(raw$values)
  s_u <- unique(s)
  structure(list(raw = raw,
                 trimmed = list(values = s_u,
                                n = as.vector(rowsum(raw$n, match(s, s_u)))),
                 length = length(x)),
            class = "text_counted")
}

# A plain column of numbers, not one with a class of its own (such as a date
# or a labelled column), which is written as text in its own way. Writing such
# a column of all-different numbers as text is what costs time in the checks,
# and most of them can tell without it: a table of 12,000 rows and 1,037 columns
# of model estimates took longer with the distinct values than without (#554).
.plain_number <- function(x) is.numeric(x) && !is.object(x)

# as.numeric(gsub(",", ".", as.character(x), fixed = TRUE)), with the text
# work done once per distinct value (see .text_counts()). When a value of the
# column shows that its commas separate thousands, they are removed instead:
# "1,200,000" became NA and, next to it, "12,500" became 12.5.
.parse_comma_numeric <- function(x) {
  parse <- function(s) {
    # "1,200,000" and "3,400.50" can only be thousands separators; "1,200"
    # alone can also be a decimal comma, and is read as one
    grouped <- grepl("^-?\\d{1,3}(,\\d{3})+(\\.\\d+)?$", s)
    if (any(grouped & grepl(",.*[,.]", s)))
      s[grouped] <- gsub(",", "", s[grouped], fixed = TRUE)
    suppressWarnings(as.numeric(gsub(",", ".", s, fixed = TRUE)))
  }
  if (!is.atomic(x)) return(parse(as.character(x)))
  # a plain number needs no text
  if (.plain_number(x)) return(as.numeric(x))
  u <- unique(x)
  parse(as.character(u))[match(x, u)]
}

# stats::median(nchar(as.character(x))), with the text work done once per
# distinct value (see .text_counts()).
.median_nchar <- function(x) {
  if (!is.atomic(x)) return(stats::median(nchar(as.character(x))))
  u <- unique(x)
  stats::median(rep(nchar(as.character(u)), tabulate(match(x, u), nbins = length(u))))
}

#' Detect a file manifest / table-of-contents masquerading as tabular data
#'
#' A manifest (e.g. a "table of contents" CSV) is structurally a valid tabular
#' file, so extension-based classification treats it as data. It is
#' distinguished from real research data by content, using the repository's own
#' file list as ground truth: a manifest has a column in which most values name
#' other files in the repository. This is name- and header-agnostic -- it does
#' not rely on the file or its columns being *called* anything in particular.
#'
#' To avoid demoting genuine data that merely references assets (e.g. a
#' `stimulus` column of image filenames), a candidate column must both reach the
#' `threshold` of file references and reference at least `min_exts` distinct file
#' extensions (a manifest points across code/data/docs; an asset column is
#' usually one extension).
#'
#' @param df a data.frame (the read tabular file)
#' @param repo_files a character vector of the other file names/paths in the
#'   same repository (basenames are compared)
#' @param threshold minimum fraction of a column's non-empty values that must
#'   resolve to repository files
#' @param min_exts minimum number of distinct referenced file extensions
#'
#' @returns `TRUE` when `df` looks like a file manifest, else `FALSE`.
#' @export
#' @keywords internal
#' @examples
#' files <- c("data.csv", "analysis.R", "codebook.pdf")
#' data_is_manifest(data.frame(file = files, size = c(10, 2, 5)), files)
#' data_is_manifest(data.frame(id = 1:3, rt = c(512, 640, 498)), files)
data_is_manifest <- function(df, repo_files, threshold = 0.8, min_exts = 2L) {
  if (is.null(df) || nrow(df) == 0 || ncol(df) == 0) return(FALSE)
  repo_files <- repo_files[!is.na(repo_files) & nzchar(repo_files)]
  if (length(repo_files) == 0) return(FALSE)
  repo_base <- tolower(basename(gsub("\\\\", "/", repo_files)))

  for (col in df) {
    # a column of numbers or of TRUE/FALSE does not name files
    if (.plain_number(col) || is.logical(col)) next
    # each distinct value once, weighed by how often it occurs (#554)
    tc <- .text_counts(col)
    keep <- !is.na(tc$values) & nzchar(tc$values)
    vals <- tolower(tc$values[keep])
    n <- tc$n[keep]
    if (length(vals) == 0) next
    vbase <- basename(gsub("\\\\", "/", vals))
    is_ref <- vbase %in% repo_base
    if (sum(n[is_ref]) / sum(n) < threshold) next
    exts <- tools::file_ext(vals[is_ref])
    exts <- exts[nzchar(exts)]
    if (length(unique(exts)) >= min_exts) return(TRUE)
  }
  FALSE
}

