#' Classify repository governance and long-term archival suitability
#'
#' Assesses whether linked research repositories are non-commercial (e.g.
#' Zenodo, PsychArchives, 4TU.ResearchData, Dataverse, Dryad, ICPSR, OSF) or
#' commercial (e.g. GitHub, Figshare, Mendeley Data, Google Drive) and whether
#' they meet long-term archival standards (persistent identifier, versioned /
#' immutable deposit, preservation policy; #571).
#'
#' @param repo_type character vector of repository types (as returned by
#'   `repo_check` / `.repository_links()`)
#' @param repo_url character vector of repository URLs (same length as
#'   `repo_type`)
#'
#' @returns a data frame with columns `repo_url`, `repo_type`, `governance`
#'   (`"non_commercial"`, `"commercial"`, `"unknown"`), `archival` (`TRUE`,
#'   `FALSE`, `NA`), and `archival_note`
#' @export
repo_archival_info <- function(repo_type, repo_url = rep(NA_character_, length(repo_type))) {
  n <- length(repo_type)
  if (!n) {
    return(data.frame(
      repo_url = character(0), repo_type = character(0),
      governance = character(0), archival = logical(0),
      archival_note = character(0), stringsAsFactors = FALSE
    ))
  }
  rt <- tolower(as.character(repo_type))
  ru <- as.character(repo_url)

  governance <- rep("unknown", n)
  archival <- rep(NA, n)
  note <- rep("Governance and archival preservation status could not be determined automatically.", n)

  # Non-commercial archival repositories (persistent DOI/Handle + preservation)
  nc_archival <- c(
    "zenodo", "dspace", "psycharchives", "dspace7", "researchdata4tu",
    "dataverse", "dryad", "icpsr", "reshare", "dataone", "ldbase", "fsd",
    "seq", "geo", "bioproject", "sra", "ena", "arrayexpress", "ddbj"
  )
  idx <- rt %in% nc_archival
  governance[idx] <- "non_commercial"
  archival[idx] <- TRUE
  note[idx] <- "Non-commercial repository with persistent identifiers and long-term preservation."

  # CRAN: non-commercial, versioned archive of R packages
  idx <- rt == "cran"
  governance[idx] <- "non_commercial"
  archival[idx] <- TRUE
  note[idx] <- "Non-commercial community archive (CRAN)."

  # CKAN: typically public/government/institutional portals
  idx <- rt == "ckan"
  governance[idx] <- "non_commercial"
  archival[idx] <- TRUE
  note[idx] <- "Public or institutional data portal (CKAN)."

  # OSF: non-profit (COS), archival ONLY when frozen as a registration/DOI
  idx <- rt == "osf"
  if (any(idx)) {
    governance[idx] <- "non_commercial"
    is_reg <- grepl("osf\\.io/registrations/|10\\.17605/osf\\.io/", ru[idx], ignore.case = TRUE, perl = TRUE)
    archival[idx] <- is_reg
    note[idx] <- ifelse(
      is_reg,
      "Non-profit OSF registration (frozen archival snapshot with persistent identifier).",
      "Non-profit OSF project, but mutable unless frozen as a registration or archived on Zenodo/PsychArchives."
    )
  }

  # Commercial repositories WITH DOI/archival preservation
  idx <- rt %in% c("figshare", "mendeley")
  governance[idx] <- "commercial"
  archival[idx] <- TRUE
  note[idx] <- "Commercial platform (mints DOIs, but operated by a commercial entity)."

  # Commercial / mutable code hosts (no archival guarantee unless archived via Zenodo)
  idx <- rt %in% c("github", "gitlab", "bitbucket")
  governance[idx] <- "commercial"
  archival[idx] <- FALSE
  note[idx] <- "Commercial code host; mutable repository without long-term archival guarantee (archive a release on Zenodo or Software Heritage)."

  # ResearchBox: non-archival hosting
  idx <- rt == "researchbox"
  governance[idx] <- "commercial"
  archival[idx] <- FALSE
  note[idx] <- "ResearchBox does not provide persistent DOIs or certified long-term archival preservation."

  # File-sharing services (Google Drive, Dropbox, OneDrive, etc.)
  idx <- rt == "file_share"
  governance[idx] <- "commercial"
  archival[idx] <- FALSE
  note[idx] <- "Commercial file-sharing service; not a research repository and unsuitable for long-term archiving."

  # Commercial hosts appearing under registry/unknown URLs
  commercial_hosts <- grepl(
    "(?:figshare\\.com|github\\.com|gitlab\\.com|bitbucket\\.org|mendeley\\.com|kaggle\\.com|huggingface\\.co|codeocean\\.com|dropbox\\.com|drive\\.google\\.com|onedrive\\.live\\.com)",
    ru, ignore.case = TRUE, perl = TRUE
  )
  idx_com <- rt %in% c("registry", "unknown", "datacite") & commercial_hosts
  if (any(idx_com)) {
    governance[idx_com] <- "commercial"
    is_mutable <- grepl("(?:github\\.com|gitlab\\.com|bitbucket\\.org|huggingface\\.co|kaggle\\.com|dropbox\\.com|drive\\.google\\.com)",
                        ru[idx_com], ignore.case = TRUE, perl = TRUE)
    archival[idx_com] <- !is_mutable
    note[idx_com] <- ifelse(
      is_mutable,
      "Commercial platform without guaranteed long-term archival immutability.",
      "Commercial repository."
    )
  }

  # Non-commercial re3data registry entries (institutional / disciplinary)
  idx_reg <- rt == "registry" & !commercial_hosts
  if (any(idx_reg)) {
    governance[idx_reg] <- "non_commercial"
    archival[idx_reg] <- TRUE
    note[idx_reg] <- "Recognised research data repository in re3data."
  }

  data.frame(
    repo_url = ru,
    repo_type = rt,
    governance = governance,
    archival = archival,
    archival_note = note,
    stringsAsFactors = FALSE
  )
}
