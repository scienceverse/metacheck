# The repositories metacheck reads, as the functions that find their links in
# a paper: one list, used by repo_check (which reads the repositories) and by
# open_practices (which asks whether a sentence names one), so that a new
# repository is added in one place. The name of each is the `repo_type` its
# links get; the last five give each link its own `repo_type`.
.repository_finders <- list(
  osf = function(paper) {
    found <- osf_links(paper)
    # not the badge links of Psychological Science
    if ("href" %in% names(found)) found <- found[!grepl("tvyxz", found$href), , drop = FALSE]
    found
  },
  github = function(paper) github_links(paper),
  gitlab = function(paper) gitlab_links(paper),
  researchbox = function(paper) rbox_links(paper),
  dspace = function(paper) dspace_links(paper),
  dspace7 = function(paper) dspace7_links(paper),
  # Zenodo and the other Invenio installations (#636)
  zenodo = function(paper) invenio_links(paper),
  dataverse = function(paper) dataverse_links(paper),
  figshare = function(paper) figshare_links(paper),
  dryad = function(paper) dryad_links(paper),
  # ReShare and the other EPrints repositories (#637)
  reshare = function(paper) eprints_links(paper),
  researchdata4tu = function(paper) researchdata4tu_links(paper),
  mendeley = function(paper) mendeley_links(paper),
  dataone = function(paper) dataone_links(paper),
  ldbase = function(paper) ldbase_links(paper),
  # CKAN data portals (#637)
  ckan = function(paper) ckan_links(paper),
  # GEO, the INSDC archives (BioProject, SRA, ENA, DDBJ) and ArrayExpress,
  # mostly named by accession number (#660); each row names its archive
  seq = function(paper) seq_archive_links(paper),
  # a deposit cited by its Handle (hdl.handle.net/...), as the address the
  # Handle leads to, when that is a repository read here (#660, #466)
  handle = function(paper) handle_links(paper),
  # R packages on CRAN, the paper's own or ones it uses (#478, #660)
  cran = function(paper) cran_links(paper),
  # replication packages at ICPSR and openICPSR, with the AEA Data and Code
  # Repository (economics journals)
  icpsr = function(paper) icpsr_links(paper),
  # the other repositories registered at re3data.org, by link or by name:
  # listed, not read (#755, #660)
  registry = function(paper) registry_links(paper)
)

# The finders whose links name their own repository type; a failure of one of
# them gives no links instead of stopping the check
.repository_finders_typed <- c("seq", "handle", "cran", "icpsr", "registry")

#' The repository links of a paper, per repository
#'
#' @param paper a paper object or paperlist object
#' @param except names of finders to leave out (see `.repository_finders`)
#' @returns a named list with one table of links per finder, each with at
#'   least the columns `paper_id`, `href` and `repo_type`
#' @noRd
.repository_links <- function(paper, except = character(0)) {
  empty <- dplyr::tibble(paper_id = character(), href = character(), repo_type = character())
  finders <- .repository_finders[setdiff(names(.repository_finders), except)]
  out <- lapply(names(finders), function(n) {
    if (n %in% .repository_finders_typed) {
      tryCatch(finders[[n]](paper), error = \(e) empty)
    } else {
      found <- finders[[n]](paper)
      found$repo_type <- rep(n, nrow(found))
      found
    }
  })
  out <- stats::setNames(out, names(finders))
  # a link another finder found is that finder's, not the registry's: the
  # registry leaves out the hosts the other finders read, but a repository
  # can register more than one address
  reg <- out[["registry"]]
  if (is.data.frame(reg) && nrow(reg)) {
    others <- unlist(lapply(out[setdiff(names(out), "registry")], function(x)
      if (is.data.frame(x) && nrow(x)) paste(x$paper_id, .own_core(x$href)) else character(0)))
    out[["registry"]] <- reg[!paste(reg$paper_id, .own_core(reg$href)) %in% others, , drop = FALSE]
  }
  out
}
