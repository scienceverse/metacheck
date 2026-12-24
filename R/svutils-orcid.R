#' CRediT Roles
#'
#' @param display Whether to display the category names, explanations, or abbreviations
#'
#' @return list of roles
#' @export
#' @keywords internal
#'
#' @examples
#' credit_roles()
credit_roles <- function(display = c("explain", "names", "abbr")) {
  roles <- list(
    "Conceptualization" = "Ideas; formulation or evolution of overarching research goals and aims.",
    "Data curation" = "Management activities to annotate (produce metadata), scrub data and maintain research data (including software code, where it is necessary for interpreting the data itself) for initial use and later re-use.",
    "Formal analysis" = "Application of statistical, mathematical, computational, or other formal techniques to analyse or synthesize study data.",
    "Funding acquisition" = "Acquisition of the financial support for the project leading to this publication.",
    "Investigation" = "Conducting a research and investigation process, specifically performing the experiments, or data/evidence collection.",
    "Methodology" = "Development or design of methodology; creation of models.",
    "Project administration" = "Management and coordination responsibility for the research activity planning and execution.",
    "Resources" = "Provision of study materials, reagents, materials, patients, laboratory samples, animals, instrumentation, computing resources, or other analysis tools.",
    "Software" = "Programming, software development; designing computer programs; implementation of the computer code and supporting algorithms; testing of existing code components.",
    "Supervision" = "Oversight and leadership responsibility for the research activity planning and execution, including mentorship external to the core team.",
    "Validation" = "Verification, whether as a part of the activity or separate, of the overall replication/reproducibility of results/experiments and other research outputs.",
    "Visualization" = "Preparation, creation and/or presentation of the published work, specifically visualization/data presentation.",
    "Writing - original draft" = "Preparation, creation and/or presentation of the published work, specifically writing the initial draft (including substantive translation).",
    "Writing - review & editing" = "Preparation, creation and/or presentation of the published work by those from the original research group, specifically critical review, commentary or revision -- including pre- or post-publication stages."
  )

  abbr <- c(
    "con",
    "dat",
    "ana",
    "fun",
    "inv",
    "met",
    "adm",
    "res",
    "sof",
    "sup",
    "val",
    "vis",
    "dra",
    "edi"
  )

  if ("explain" == display[1]) {
    for (i in 1:length(roles)) {
      cname <- names(roles)[i]
      cdesc <- roles[[i]]
      paste0("[", i, "/", abbr[i], "] ", cname, ": ", cdesc, "\n") |>
        cat()
    }
  } else if ("abbr" == display[1]) {
    abbr
  } else {
    names(roles)
  }
}




#' Check validity of ORCiD
#'
#' @param orcid a 16-character ORCiD in bare or URL format
#'
#' @return a formatted 16-character ORCiD or FALSE
#' @export
#' @keywords internal
#'
#' @examples
#' check_orcid("0000-0002-7523-5539")
#' check_orcid("0000-0002-0247-239X")
#' check_orcid("https://orcid.org/0000-0002-0247-239X")
#' check_orcid("0000-0002-0247-2394") # incorrect, return FALSE
check_orcid <- function(orcid) {
  # NA, or an X anywhere but the check digit, stopped the checksum loop below
  # ("missing value where TRUE/FALSE needed", U14): neither is a valid ORCiD
  if (length(orcid) != 1 || is.na(orcid)) return(FALSE)
  baseDigits <- gsub("[^0-9X]", "", orcid)

  if (!grepl("^[0-9]{15}[0-9X]$", baseDigits)) {
    if (verbose()) {
      warning("The ORCiD ", orcid, " is not valid.")
    }
    return(FALSE)
  }

  total <- 0
  for (i in 1:(nchar(baseDigits) - 1)) {
    digit <- substr(baseDigits, i, i) |> as.integer()
    total <- (total + digit) * 2
  }
  remainder <- total %% 11
  result <- (12 - remainder) %% 11
  result <- ifelse(result == 10, "X", result)

  if (result == substr(baseDigits, 16, 16)) {
    paste(substr(baseDigits, 1, 4),
          substr(baseDigits, 5, 8),
          substr(baseDigits, 9, 12),
          substr(baseDigits, 13, 16),
          sep = "-"
    )
  } else {
    if (verbose()) {
      warning("The ORCiD ", orcid, " is not valid.")
    }
    return(FALSE)
  }
}


# Opens the answer of ORCID's public API at `path`; apart from the two functions
# below so that the tests can replace it
.orcid_open <- function(path) url(paste0("https://pub.orcid.org/v3.0/", path), "rb")


#' Get ORCiD from Name
#'
#' @param family The family (last) name to search for
#' @param given An optional given (first) name to search for. Initials will be converted from, e.g., L M to L\* M\*
#'
#' @return A vector of matching ORCiDs
#' @export
#' @keywords internal
#'
#' @examples
#' \donttest{
#' if (online("pub.orcid.org")) {
#'   # the ORCID server can be busy; then this says why
#'   tryCatch(get_orcid("DeBruine", "Lisa"),
#'            error = function(e) message(conditionMessage(e)))
#' }
#' }
get_orcid <- function(family, given = "*") {
  if (is.null(family) || trimws(family) == "") {
    stop("You must include a family name")
  }

  if (is.null(given) || trimws(given) == "") {
    given <- "*"
  }

  query <- "search/?q=family-name:%s+AND+given-names:%s"

  given2 <- given |>
    trimws() |>
    gsub("^(\\w)\\.?$", "\\1\\*", x = _) |> # single initial
    gsub("^(.)\\.?\\s", "\\1\\* ", x = _) |> # initial initial
    gsub("\\s(.)\\.?$", " \\1\\*", x = _) |> # ending initial
    gsub("\\s(.)\\.?\\s", " \\1\\* ", x = _) |> # internal initial
    utils::URLencode()

  family2 <- trimws(family) |> utils::URLencode()
  url <- sprintf(query, family2, given2) |> .orcid_open()
  on.exit(close(url))

  xml <- tryCatch(xml2::read_xml(url), error = function(e) {})
  if (is.null(xml)) {
    warning("ORCID search failed")
    return("")
  }

  # the paths have prefixes, so the search needs the document's namespaces
  ns <- xml2::xml_ns(xml)
  orcid <- .xml_find_text(xml, "//common:path", ns = ns)

  n <- length(orcid)
  if (n == 0) {
    message("No ORCID found for ", given, " ", family)
  } else if (n > 1) {
    message("Multiple (", n, ") ORCIDs found for ", given, " ", family)
  }

  return(orcid)
}


#' Get Person Details for ORCiD
#'
#' @param orcid a vector of ORCiDs
#'
#' @return A data frame of details
#' @export
#' @keywords internal
#'
#' @examples
#' \donttest{
#' orcids <- c("0000-0002-0247-239X", "0000-0002-7523-5539")
#' orcid_person(orcids)
#' }
orcid_person <- function(orcid) {
  details <- lapply(orcid, \(x) {
    path <- file.path(x, "person")

    xml <- tryCatch(
      {
        url <- suppressWarnings(.orcid_open(path))
        on.exit(close(url))
        xml2::read_xml(url)
      },
      error = function(e) {
        e$message
      }
    )

    if (is.character(xml)) {
      return(data.frame(
        orcid = x,
        error = xml
      ))
    }

    ns <- xml2::xml_ns(xml)

    list(
      orcid = x,
      # name  = .xml_find_text(xml, "//personal-details:credit-name", ";"),
      given = .xml_find_text(xml, "//personal-details:given-names", " ", ns = ns),
      family = .xml_find_text(xml, "//personal-details:family-name", " ", ns = ns),
      email = .xml_find_text(xml, "//email:email //email:email", ns = ns) |> list(),
      country = .xml_find_text(xml, "//address:country", ";", ns = ns),
      keywords = .xml_find_text(xml, "//keyword:content", ns = ns) |> list(),
      urls = .xml_find_text(xml, "//researcher-url:url", ns = ns) |> list()
    )
  })

  dplyr::bind_rows(details)
}
