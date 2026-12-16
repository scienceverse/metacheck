# Writes inst/extdata/prereg_registries.tsv, the study registries whose
# registration numbers registration_ids() finds in a paper, and which
# prereg_check reports. Run from the package folder:
#   Rscript data-raw/prereg_registries.R
#
# One row per form of registration number. A registry with more than one form
# (the Japanese registries: jRCT, UMIN, JapicCTI, JMA; the Dutch: NTR, NL,
# NL-OMON) has a row for each. Covered: the WHO's primary registries (whose
# records the WHO's International Clinical Trials Registry Platform, ICTRP,
# also shows), ClinicalTrials.gov, the EU registers, and the registries of
# systematic reviews, the social sciences and animal research. The OSF and
# AsPredicted are not here: prereg_check reads them with finders of its own.
#
# Columns:
#   registry   short key
#   name       the registry's name, as the report gives it
#   pattern    PCRE for the number, matched with case; registration_ids() puts
#              (?<![A-Za-z0-9]) before it and (?![A-Za-z0-9]) after it
#   canonical  the replacement that makes the number's usual form from the
#              match ("ISRCTN 12345678" -> "ISRCTN12345678"), for sub()
#   context    NA, or a PCRE (without case) that the sentence or link must
#              also hold: for a number whose form alone is too general
#              ("NL7254", an EudraCT number)
#   example    a real-form number, which the checks below match
#   url        the address of the record: {id} is the number, {digits} its
#              digits, {num} its digits without leading zeros; NA when the
#              registry has no address made from the number
#   read_via   how its records can be read: the registry's API ("ctgov",
#              "isrctn", "ctis"), its downloadable text ("euctr"), the WHO
#              ICTRP's copy ("ictrp"), or "none"; metacheck does not read
#              these yet
#   field      clinical, systematic review, social science or animal research
#
# The forms of the numbers follow the registries' own descriptions, and for
# ClinicalTrials.gov, ISRCTN, EudraCT, CTIS, ANZCTR and ChiCTR those used by
# RegCheck (https://github.com/JamieCummins/regcheck, AGPL-3.0).

ictrp <- "https://trialsearch.who.int/Trial2.aspx?TrialID={id}"
ictrp_jp <- "https://trialsearch.who.int/Trial2.aspx?TrialID=JPRN-{id}"

reg <- tibble::tribble(
  ~registry, ~name, ~pattern, ~canonical, ~context, ~example, ~url, ~read_via, ~field,
  "ctgov", "ClinicalTrials.gov", "NCT\\s?(\\d{8})", "NCT\\1", NA, "NCT01234567",
    "https://clinicaltrials.gov/study/{id}", "ctgov", "clinical",
  "isrctn", "ISRCTN registry", "ISRCTN[\\s-]*(\\d{8})", "ISRCTN\\1", NA, "ISRCTN12345678",
    "https://www.isrctn.com/{id}", "isrctn", "clinical",
  "ctis", "EU Clinical Trials Information System (CTIS)", "(\\d{4}-5\\d{5}-\\d{2}-\\d{2})", "\\1", NA, "2023-501234-12-00",
    "https://euclinicaltrials.eu/search-for-clinical-trials/?lang=en&EUCT={id}", "ctis", "clinical",
  "euctr", "EU Clinical Trials Register (EudraCT)", "(?<!-)(\\d{4}-\\d{6}-\\d{2})(?!-\\d)", "\\1",
    "EudraCT|EU-?CTR|EU Clinical Trials? Regist|clinicaltrialsregister", "2004-001234-12",
    "https://www.clinicaltrialsregister.eu/ctr-search/search?query=eudract_number:{id}", "euctr", "clinical",
  "anzctr", "Australian New Zealand Clinical Trials Registry (ANZCTR)", "ACTRN\\s?(\\d{14})", "ACTRN\\1", NA, "ACTRN12618000123456",
    "https://www.anzctr.org.au/Trial/Registration/TrialReview.aspx?ACTRN={digits}", "ictrp", "clinical",
  "chictr", "Chinese Clinical Trial Registry (ChiCTR)", "ChiCTR(\\d{10}|(?:-[A-Z]{2,4}){1,2}-\\d{8})", "ChiCTR\\1", NA, "ChiCTR2000029308",
    ictrp, "ictrp", "clinical",
  "drks", "German Clinical Trials Register (DRKS)", "DRKS\\s?(\\d{8})", "DRKS\\1", NA, "DRKS00012345",
    "https://drks.de/search/en/trial/{id}", "ictrp", "clinical",
  "ctri", "Clinical Trials Registry - India (CTRI)", "CTRI/(\\d{4}/\\d{2,3}/\\d{6})", "CTRI/\\1", NA, "CTRI/2020/05/025013",
    ictrp, "ictrp", "clinical",
  "jrct", "Japan Registry of Clinical Trials (jRCT)", "jRCT([a-z]?\\d{9,10})", "jRCT\\1", NA, "jRCTs031180001",
    "https://jrct.niph.go.jp/en-latest-detail/{id}", "ictrp", "clinical",
  "umin", "UMIN Clinical Trials Registry (UMIN-CTR)", "UMIN\\s?(\\d{9})", "UMIN\\1", NA, "UMIN000012345",
    ictrp_jp, "ictrp", "clinical",
  "japic", "JAPIC Clinical Trials Information (JapicCTI)", "JapicCTI-?(\\d{6})", "JapicCTI-\\1", NA, "JapicCTI-121234",
    ictrp_jp, "ictrp", "clinical",
  "jma", "JMA Center for Clinical Trials (JMACCT)", "JMA-IIA(\\d{5})", "JMA-IIA\\1", NA, "JMA-IIA00123",
    ictrp_jp, "ictrp", "clinical",
  "pactr", "Pan African Clinical Trials Registry (PACTR)", "PACTR(\\d{12,16})", "PACTR\\1", NA, "PACTR201812804455281",
    ictrp, "ictrp", "clinical",
  "irct", "Iranian Registry of Clinical Trials (IRCT)", "IRCT(\\d{6,16}N\\d{1,3})", "IRCT\\1", NA, "IRCT20150303021315N1",
    ictrp, "ictrp", "clinical",
  "omon", "Overview of Medical Research in the Netherlands (OMON)", "NL-OMON(\\d{3,6})", "NL-OMON\\1", NA, "NL-OMON12345",
    "https://onderzoekmetmensen.nl/en/trial/{digits}", "ictrp", "clinical",
  "ntr", "Netherlands Trial Register (NTR)", "NTR\\s?(\\d{3,5})", "NTR\\1", NA, "NTR1234",
    ictrp, "ictrp", "clinical",
  "nl", "Netherlands Trial Register (NTR)", "NL(\\d{4,5})", "NL\\1",
    "Netherlands Trial Regist|Dutch Trial Regist|Nederlands Trial Register|trialregister\\.nl|\\bNTR\\b|onderzoekmetmensen", "NL7254",
    ictrp, "ictrp", "clinical",
  "rebec", "Brazilian Clinical Trials Registry (ReBEC)", "RBR-([0-9a-z]{6,8})", "RBR-\\1", NA, "RBR-7j4wbk",
    "https://ensaiosclinicos.gov.br/rg/{id}", "ictrp", "clinical",
  "rpcec", "Cuban Public Registry of Clinical Trials (RPCEC)", "RPCEC(\\d{8})", "RPCEC\\1", NA, "RPCEC00000320",
    ictrp, "ictrp", "clinical",
  "repec", "Peruvian Clinical Trial Registry (REPEC)", "PER-(\\d{3}-\\d{2})", "PER-\\1",
    "REPEC|Peru|ensayosclinicos", "PER-012-19",
    ictrp, "ictrp", "clinical",
  "tctr", "Thai Clinical Trials Registry (TCTR)", "TCTR(\\d{11})", "TCTR\\1", NA, "TCTR20200101001",
    "https://www.thaiclinicaltrials.org/show/{id}", "ictrp", "clinical",
  "slctr", "Sri Lanka Clinical Trials Registry (SLCTR)", "SLCTR/(\\d{4}/\\d{3})", "SLCTR/\\1", NA, "SLCTR/2019/012",
    ictrp, "ictrp", "clinical",
  "cris", "Clinical Research Information Service, Korea (CRiS)", "KCT(\\d{7})", "KCT\\1", NA, "KCT0001234",
    ictrp, "ictrp", "clinical",
  "lbctr", "Lebanese Clinical Trials Registry (LBCTR)", "LBCTR(\\d{10})", "LBCTR\\1", NA, "LBCTR2019010123",
    ictrp, "ictrp", "clinical",
  "itmctr", "International Traditional Medicine Clinical Trial Registry (ITMCTR)", "ITMCTR(\\d{10,13})", "ITMCTR\\1", NA, "ITMCTR2021000123",
    ictrp, "ictrp", "clinical",
  "hkuctr", "HKU Clinical Trials Registry (HKUCTR)", "HKUCTR-(\\d{3,5})", "HKUCTR-\\1", NA, "HKUCTR-1234",
    NA, "none", "clinical",
  "eupas", "EU PAS Register (HMA-EMA Catalogue of real-world data studies)", "EUPAS(\\d{3,6})", "EUPAS\\1", NA, "EUPAS12345",
    NA, "none", "clinical",
  "utn", "WHO Universal Trial Number", "U(\\d{4}-\\d{4}-\\d{4})", "U\\1", NA, "U1111-1234-5678",
    NA, "none", "clinical",
  "prospero", "PROSPERO", "CRD\\s?(4\\d{10,13})", "CRD\\1", NA, "CRD42020123456",
    "https://www.crd.york.ac.uk/PROSPERO/view/{id}", "none", "systematic review",
  "inplasy", "INPLASY", "INPLASY\\s?(\\d{9,10})", "INPLASY\\1", NA, "INPLASY202050001",
    NA, "none", "systematic review",
  "researchregistry", "Research Registry", "(researchregistry|reviewregistry)(\\d{1,5})", "\\1\\2", NA, "researchregistry1234",
    NA, "none", "clinical",
  "aea", "AEA RCT Registry", "AEARCTR-(\\d{7})", "AEARCTR-\\1", NA, "AEARCTR-0001234",
    "https://www.socialscienceregistry.org/trials/{num}", "none", "social science",
  "egap", "EGAP Registry", "(20\\d{6}[A-Z]{2})", "\\1", "EGAP", "20150708AA",
    NA, "none", "social science",
  "ridie", "Registry for International Development Impact Evaluations (RIDIE)", "RIDIE-STUDY-ID-([0-9a-f]{12,14})", "RIDIE-STUDY-ID-\\1", NA,
    "RIDIE-STUDY-ID-5a1b2c3d4e5f6", NA, "none", "social science",
  "pcte", "PreclinicalTrials.eu", "PCTE(\\d{7})", "PCTE\\1", NA, "PCTE0000405",
    NA, "none", "animal research",
  "asr", "Animal Study Registry", "10\\.17590/asr\\.(\\d{7})", "10.17590/asr.\\1", NA, "10.17590/asr.0000123",
    "https://doi.org/{id}", "none", "animal research"
)

# ── checks ────────────────────────────────────────────────────────────────────
stopifnot(!anyDuplicated(reg$registry), !anyNA(reg$pattern), !anyNA(reg$canonical),
          all(reg$read_via %in% c("ctgov", "isrctn", "ctis", "euctr", "ictrp", "none")))
wrap <- function(p) paste0("(?<![A-Za-z0-9])", p, "(?![A-Za-z0-9])")
for (i in seq_len(nrow(reg))) {
  rx <- wrap(reg$pattern[i])
  # each example is found, and is already in its usual form
  if (!grepl(rx, reg$example[i], perl = TRUE))
    stop(reg$registry[i], ": the example is not matched")
  if (!identical(sub(reg$pattern[i], reg$canonical[i], reg$example[i], perl = TRUE), reg$example[i]))
    stop(reg$registry[i], ": the example is not in canonical form")
  # and no other row's number, unless that row needs a context
  other <- setdiff(seq_len(nrow(reg)), i)
  hit <- other[vapply(other, \(j) grepl(rx, reg$example[j], perl = TRUE), logical(1))]
  if (length(hit) && is.na(reg$context[i]))
    stop(reg$registry[i], " also matches the example of ", paste(reg$registry[hit], collapse = ", "))
}
# the space and hyphen variants a paper writes come out in the usual form
variants <- c(ctgov = "NCT 01234567", isrctn = "ISRCTN 12345678", isrctn = "ISRCTN-12345678",
              anzctr = "ACTRN 12618000123456", prospero = "CRD 42020123456")
for (k in seq_along(variants)) {
  i <- match(names(variants)[k], reg$registry)
  m <- regmatches(variants[[k]], regexpr(wrap(reg$pattern[i]), variants[[k]], perl = TRUE))
  stopifnot(identical(sub(reg$pattern[i], reg$canonical[i], m, perl = TRUE), reg$example[i]))
}

out <- "inst/extdata/prereg_registries.tsv"
utils::write.table(reg, out, sep = "\t", quote = FALSE, row.names = FALSE, na = "", fileEncoding = "UTF-8")
message(nrow(reg), " forms of registration number, ", length(unique(reg$name)), " registries, written to ", out)
