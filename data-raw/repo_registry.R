# Writes inst/extdata/repo_registry.tsv, the repositories registered at
# re3data.org that registry_links() recognises (#755, #660), from
# data-raw/repo_tables/re3data.csv (made by data-raw/re3data.R). Run from
# the package folder:
#   Rscript data-raw/repo_registry.R
#
# Kept: data providers that authors can deposit in (upload "open" or
# "restricted"; a source that holds only data of others, such as a
# statistical office, has upload "closed" and stays "third_party" in
# open_practices), that have not ended, and that have a web address.
# Left out: the repositories metacheck reads with a finder of its own (their
# hosts, from the package's own host lists), the sites whose links mean
# something else as often as a deposit (GitHub, the Internet Archive, DOI
# and Handle resolvers, ...), and, for the sites that hold many services
# (ncbi.nlm.nih.gov, ebi.ac.uk), the entries without a path.
# Names: the repository's name and its additional names. A name of several
# words counts whatever its capitals; a name of one word only when it is an
# abbreviation (two capitals or a digit, four characters or more), so that
# "wwPDB" is found and "Edmond" or "Archive" is not. A name whose words are all
# general ("Research Data Archive") is left out. A few names that papers use
# but re3data does not give, or that these rules leave out, are added by hand
# (`extra_names`, below).
suppressMessages(pkgload::load_all(".", quiet = TRUE))
src <- "data-raw/repo_tables/re3data.csv"
out <- "inst/extdata/repo_registry.tsv"
d <- read.csv(src, colClasses = "character", na.strings = "", encoding = "UTF-8")
message(nrow(d), " records")

has <- function(x, what) grepl(what, x %||% "", ignore.case = TRUE)
keep <- has(d$provider, "dataProvider") & has(d$upload, "open|restricted") &
  (is.na(d$end) | !nzchar(d$end)) & !is.na(d$url) & nzchar(d$url)
d <- d[keep, , drop = FALSE]
message(nrow(d), " data providers that take deposits and have not ended")

# host and path of the address
url <- trimws(d$url)
host <- tolower(sub("^www\\.", "", sub("^(?:https?://)?([^/?#]+).*$", "\\1", url, perl = TRUE)))
path <- sub("[?#].*$", "", sub("^(?:https?://)?[^/?#]+", "", url, perl = TRUE))
path <- sub("/+$", "", path)
# a page's file name is not part of where the repository lives
path <- sub("/[^/]*\\.(html?|php|aspx?|jsp|cgi|do|pl)$", "", path, ignore.case = TRUE)
path <- sub("/+$", "", path)
path[!nzchar(path) | path == "/"] <- NA_character_

# hosts other finders read, and hosts whose links are not deposits
other <- c(
  "osf.io", "github.com", "gitlab.com", "bitbucket.org", "sourceforge.net", "zenodo.org",
  "figshare.com", "datadryad.org", "dryad.org", "dataverse.org", "dataverse.harvard.edu",
  "researchbox.org", "psycharchives.org", "data.mendeley.com", "mendeley.com", "ldbase.org",
  "data.4tu.nl", "4tu.nl", "cran.r-project.org", "r-project.org", "icpsr.umich.edu", "openicpsr.org",
  "ddbj.nig.ac.jp", "dataone.org", "doi.org", "dx.doi.org", "hdl.handle.net", "handle.net",
  "archive.org", "web.archive.org", "wikipedia.org", "wikidata.org", "wikimedia.org",
  "google.com", "drive.google.com", "dropbox.com", "onedrive.live.com", "box.com", "kaggle.com",
  "huggingface.co", "researchgate.net", "academia.edu", "orcid.org", "crossref.org", "datacite.org",
  "re3data.org", "fairsharing.org", "europa.eu", "ec.europa.eu", "data.gov", "nature.com",
  "springer.com", "elsevier.com", "wiley.com", "sciencedirect.com", "plos.org", "frontiersin.org",
  "youtube.com", "twitter.com", "x.com", "facebook.com", "linkedin.com",
  # trial registries are registrations, not deposits (prereg_check, #662)
  "clinicaltrials.gov", "isrctn.com", "drks.de", "anzctr.org.au", "aspredicted.org",
  .dspace7_hosts(), .dspace_legacy_hosts(), .dataverse_hosts(), .eprints_hosts(), .invenio_hosts(),
  .ckan_hosts(), .dataone_hosts(), .figshare_vanity_hosts())
other <- unique(tolower(sub("^www\\.", "", other)))
on_other <- host %in% other | vapply(host, \(h) any(endsWith(h, paste0(".", other))), logical(1))
# the services of these sites are told apart by their paths; GEO, SRA,
# BioProject, ENA, ArrayExpress and BioStudies have a finder of their own
path_only <- c("ncbi.nlm.nih.gov", "ebi.ac.uk", "nlm.nih.gov", "nih.gov", "noaa.gov", "nasa.gov",
               "usgs.gov", "cdc.gov", "ucsd.edu", "stanford.edu", "harvard.edu", "mit.edu",
               "ox.ac.uk", "cam.ac.uk")
in_path_only <- host %in% path_only | vapply(host, \(h) any(endsWith(h, paste0(".", path_only))), logical(1))
seq_paths <- "^/(geo|sra|bioproject|biosample|ena|arrayexpress|biostudies)(/|$)"
drop <- on_other | (in_path_only & (is.na(path) | grepl(seq_paths, path, ignore.case = TRUE)))
message(sum(drop), " left out for their host (another finder, or a site whose links are not deposits)")
d <- d[!drop, , drop = FALSE]; host <- host[!drop]; path <- path[!drop]; url <- url[!drop]

# the names that count in a sentence
general <- c("data", "dataset", "datasets", "archive", "archives", "repository", "repositories",
             "database", "databases", "open", "research", "center", "centre", "portal", "university",
             "institute", "institut", "national", "library", "digital", "collection", "collections",
             "science", "sciences", "scientific", "service", "services", "project", "system", "resource",
             "resources", "network", "platform", "bank", "base", "hub", "commons", "cloud", "lab",
             "laboratory", "group", "program", "programme", "information", "knowledge", "share",
             "sharing", "access", "public", "world", "global", "international", "european", "europe",
             "american", "general", "central", "online", "web", "site", "home", "search", "catalog",
             "catalogue", "index", "register", "registry", "infrastructure", "initiative", "office",
             "federal", "state", "government", "department", "ministry", "agency", "foundation",
             "society", "association", "council", "observatory", "survey", "study", "studies",
             "social", "health", "medical", "clinical", "biological", "environmental", "earth",
             "climate", "ocean", "marine", "geological", "space", "physics", "chemistry", "biology",
             "genomics", "imaging", "image", "images", "text", "texts", "corpus", "corpora", "language",
             "linguistic", "humanities", "history", "historical", "cultural", "heritage", "economic",
             "economics", "statistics", "statistical", "census", "the", "of", "for", "and", "in", "on",
             "at", "to", "a", "an", "de", "la", "le", "les", "des", "du", "del", "der", "die", "das",
             "und", "für", "van", "voor", "en", "et", "y", "e", "di", "da", "do", "dos", "das", "el",
             "los", "las", "para", "por", "com", "org", "net", "edu", "gov", "www", "http", "https")
is_abbr <- function(x) !grepl(" ", x, fixed = TRUE) & nchar(x) >= 4 &
  (nchar(gsub("[^A-Z]", "", x)) >= 2 | grepl("[0-9]", x))
clean <- function(x) {
  x <- trimws(gsub("\\s+", " ", gsub("[\t|]", " ", x)))
  # an earlier name is a name too ("formerly: EMDataBank")
  x <- sub("^(formerly|previously|früher|ehemals|anciennement|now)\\s*:?\\s+", "", x, ignore.case = TRUE)
  x <- sub("^[[:punct:]]+", "", x); x <- sub("[[:punct:]]+$", "", x)
  x
}
# abbreviations that are also words, which a heading or an emphasised word
# writes in capitals
words_in_capitals <- c("ASAP", "BIOS", "BIRD", "BOARD", "CAPE", "CARD", "CATH", "CLUES", "CORD", "DARE",
                       "DISS", "DOOR", "EMMA", "GAGE", "GLOBE", "IDEAS", "MAST", "MIDAS", "MINT", "NODE",
                       "OPAL", "RADAR", "RING", "ROAD", "STORE", "TERN", "TESS", "THIN", "TROVE", "WISER",
                       "ZINC", "ALEXA", "AHEAD", "APIS", "BOND", "CLEAN", "CLEAR", "FORS", "INDI", "SAWS",
                       "WALS", "RUNG", "PURR", "DRUM", "DASH", "SIMPLE", "SHARE", "FIRST", "SECOND", "MODEL",
                       "MODELS", "DATA", "SCALE", "SCALES", "TASK", "TASKS", "TRIAL", "STUDY", "SAMPLE",
                       "TABLE", "FIGURE", "METHOD", "METHODS", "RESULTS", "GENERAL", "TOTAL", "OPEN",
                       "ACCESS", "CORE", "PANEL", "WAVE", "GRID", "LINK", "STAR", "STARS", "SUN", "MOON",
                       "COVID", "COVID19", "IMPACT", "TRAILS", "TRY")
# additional names that re3data gives but that are not names of the
# repository: a species, a host institution, a kind of data (found by running
# the finder over the stored papers), and an ontology, which is not a place to deposit in
not_names <- c("Dictyostelium discoideum", "Queensland University of Technology", "Climate Models",
               "Met office", "Historical Time Series", "Plant Trait Database", "National Forest Inventory",
               "genotypes and phenotypes", "Gene Ontology")
names_of <- function(i) {
  nm <- clean(unique(c(d$name[[i]], unlist(strsplit(d$additional_names[[i]] %||% "", " | ", fixed = TRUE)))))
  nm <- nm[!is.na(nm) & nzchar(nm)]
  # a name in brackets after another ("Protein Data Bank (PDB)") is two names
  br <- regmatches(nm, gregexpr("\\(([^()]{2,60})\\)", nm))
  nm <- c(sub("\\s*\\([^()]*\\)", "", nm), gsub("[()]", "", unlist(br)))
  # a bracket that is not closed ("(formerly") is cut off with what follows
  nm <- sub("\\s*\\([^)]*$", "", nm)
  nm <- clean(nm); nm <- nm[nzchar(nm)]
  # a description is not a name ("A service of the U.S. National Institutes
  # of Health"): at most six words
  nm <- nm[lengths(strsplit(nm, " ", fixed = TRUE)) <= 6]
  words <- strsplit(tolower(gsub("[^[:alnum:] ]", " ", nm)), " +")
  multi <- grepl(" ", nm, fixed = TRUE)
  letters_n <- nchar(gsub("[^[:alpha:]]", "", nm))
  # a name of several words has a capital letter (not "genotypes and
  # phenotypes") and is not an institution the main name does not name
  institution <- grepl("universit|hochschule|college|institut", nm, ignore.case = TRUE) &
    !grepl("universit|hochschule|college|institut", d$name[[i]], ignore.case = TRUE)
  ok_multi <- multi & letters_n >= 8 & grepl("[A-Z]", nm) & !institution &
    !vapply(words, \(w) all(w %in% general | nchar(w) <= 1), logical(1))
  ok_abbr <- !multi & is_abbr(nm) & !tolower(nm) %in% general & !nm %in% words_in_capitals
  unique(nm[(ok_multi | ok_abbr) & !nm %in% not_names])
}
nm <- vapply(seq_len(nrow(d)), \(i) paste(names_of(i), collapse = "|"), character(1))
# names that papers use but re3data does not give, or that the rules above
# leave out, by re3data id (#857): most papers name the Protein Data Bank by
# that name or "PDB" (three letters), and re3data gives neither as such; the
# Worldwide Protein Data Bank is the joint archive of its members
extra_names <- c(r3d100011104 = "Protein Data Bank|PDB")
for (id in names(extra_names)) {
  i <- match(id, d$id)
  if (is.na(i)) { message("not in the table, so not given its extra names: ", id); next }
  nm[i] <- paste(unique(c(strsplit(nm[i], "|", fixed = TRUE)[[1]], strsplit(extra_names[[id]], "|", fixed = TRUE)[[1]])),
                 collapse = "|")
}
# a name two repositories share counts for neither
all_nm <- unlist(strsplit(nm, "|", fixed = TRUE))
shared <- unique(all_nm[duplicated(tolower(all_nm))])
nm <- vapply(strsplit(nm, "|", fixed = TRUE), \(x) paste(setdiff(x, shared), collapse = "|"), character(1))
message(sum(nzchar(nm)), " repositories with a name that counts; ", length(shared), " shared names left out")

tbl <- data.frame(id = d$id, name = d$name, url = url, host = host, path = path, names = nm,
                  access = gsub(" \\| ", "|", d$access %||% ""), type = gsub(" \\| ", "|", d$type %||% ""))
# controlled-access platforms that re3data does not register (#660): the data
# cannot be opened, but a paper that names one says where its data are
tbl <- rbind(tbl, data.frame(
  id = c("hand-ukbiobank", "hand-allofus", "hand-opensafely", "hand-23andme"),
  name = c("UK Biobank", "All of Us Research Program", "OpenSAFELY", "23andMe Research"),
  url = c("https://www.ukbiobank.ac.uk/", "https://www.researchallofus.org/", "https://www.opensafely.org/",
          "https://research.23andme.com/"),
  host = c("ukbiobank.ac.uk", "researchallofus.org", "opensafely.org", "research.23andme.com"),
  path = NA_character_,
  names = c("UK Biobank|UKB Biobank", "All of Us Research Program|All of Us Researcher Workbench",
            "OpenSAFELY", "23andMe Research"),
  access = "restricted", type = "disciplinary"))
tbl <- tbl[order(tbl$host, tbl$path, na.last = TRUE), , drop = FALSE]
for (cc in names(tbl)) tbl[[cc]] <- gsub("[\t\r\n]", " ", tbl[[cc]])
dir.create(dirname(out), showWarnings = FALSE, recursive = TRUE)
write.table(tbl, out, sep = "\t", quote = FALSE, row.names = FALSE, na = "", fileEncoding = "UTF-8")
message(nrow(tbl), " repositories written to ", out)
