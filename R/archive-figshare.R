# Figshare (https://figshare.com) is a single hosted service (unlike
# Dataverse's many independent installations), so detection here keys off one
# host the same way zenodo_links() does -- an institutional "white-label"
# instance (e.g. tandf.figshare.com) is also matched, since Figshare's API is
# reached at the same api.figshare.com regardless of which branded subdomain a
# reader followed.
#
# Every article is reachable through the same Figshare REST API
# (https://docs.figshare.com/), verified live 2026-08-16 against article
# 18093368 (api.figshare.com/v2/articles/18093368): field names below
# (title/doi/authors/license/files) were read from that real response, not
# guessed from documentation.
#
# Every function below takes a `host` argument (default "api.figshare.com")
# because 4TU.ResearchData's Djehuty platform (data.4tu.nl, DOI prefix
# 10.4121) is a documented backward-compatible implementation of this same
# Figshare v2 API -- verified live 2026-08-16: GET data.4tu.nl/v2/articles/
# <id-or-uuid> returns the identical field set (title/doi/authors/license/
# files, files[].id/name/size/download_url/computed_md5) as api.figshare.com,
# just at a different host and accepting either a numeric id or a uuid for the
# same article. See archive-4tu.R for the thin researchdata4tu_*() wrappers
# that call these functions with host = "data.4tu.nl". Searched DataCite's
# client registry (api.datacite.org/clients?query=djehuty) 2026-09-11 for any
# other institution running the same separate software -- 4TU is the only one.
#
# Separately, many institutions run a "branded" Figshare page on their OWN
# domain (not a *.figshare.com subdomain) while the content itself still lives
# on the real figshare.com service -- e.g. a paper may cite
# "figshare.le.ac.uk/articles/..." rather than "figshare.com/articles/...".
# These are NOT separate software like 4TU: verified live 2026-09-11, every
# vanity domain below answers /v2/articles/1 with Figshare's single-page-app
# shell (HTTP 202, empty HTML body) rather than a real API response -- the
# same thing every *.figshare.com institutional subdomain does -- so file
# access for all of them still goes through api.figshare.com regardless of
# which address a paper's citation used. See .figshare_vanity_hosts() below
# for the list and its source; unlike Dataverse's per-installation host list,
# this one only needs to widen link DETECTION, not the API host used for
# downloads.

# Known custom ("vanity") domains that are a website-only front end for the
# real figshare.com service under an institution's own branding -- found via
# DataCite's public client registry (api.datacite.org/clients?software=figshare,
# 17 results 2026-09-11) and individually confirmed live the same way: none of
# them serve their own API (see the file-level note above for what "confirmed"
# means here). Two more DataCite-listed candidates were left OUT because they
# no longer resolve live: myresearchdata.curtin.edu.au (DNS does not resolve)
# and dra.american.edu (TLS certificate no longer matches the hostname) --
# these may simply be stale entries; re-check before adding.
#
# Extended 2026-09-19 with 15 more institutional instances, found by
# searching DataCite's client registry for "figshare" in the CLIENT NAME
# (api.datacite.org/clients?query=figshare, 35 candidates) and individually
# confirming each live the same way as the original 16 (its landing host
# answers /api/articles/1 with Figshare's own SPA shell, HTTP 202/empty
# HTML body, not a real API response). Several DataCite-listed candidates
# were checked and EXCLUDED because their real platform is something else
# entirely, confirmed by the same live check returning a real API response
# from a DIFFERENT platform rather than Figshare's SPA shell: DataverseNO
# (vjhc.usn, despite a client name match), DTU's Orbit institutional
# repository (dk.dtic; data.dtu.dk below is a SEPARATE, genuinely-Figshare
# DTU service under a different DataCite client), and University of
# Salford's Worktribe platform (bl.salford). Two more clients had no
# usable prefixes to sample from at all (figshare.sage, figshare.test --
# inactive/test accounts) and two resolved to hosts already listed here
# under a different DataCite client id (au.ir -> aura.american.edu,
# bl.ucld -> rdr.ucl.ac.uk).
#
# Monash University's bridges.monash.edu was found separately (its
# DataCite client is named "Monash University", not "figshare", so the
# name search above missed it) via a real paper citing a bare
# 10.26180/... DOI with no host domain in the URL at all -- confirmed
# live the same way as every other host here.
.figshare_vanity_hosts <- function() {
  c(
    "aura.american.edu",        # American University Research Archive (USA)
    "books.openmonographs.org", # Figshare-hosted monograph platform
    "indigo.uic.edu",           # University of Illinois Chicago (USA)
    "figshare.le.ac.uk",        # University of Leicester (UK)
    "drum.um.edu.mt",           # University of Malta
    "data.dtu.dk",              # Technical University of Denmark
    "dro.deakin.edu.au",        # Deakin University (Australia)
    "repository.mmu.ac.uk",     # Manchester Metropolitan University (UK)
    "figshare.unimelb.edu.au",  # University of Melbourne (Australia)
    "ore.exeter.ac.uk",         # Open Research Exeter (UK)
    "figshare.shef.ac.uk",      # University of Sheffield (UK)
    "orda.shef.ac.uk",          # University of Sheffield, ORDA (UK)
    "figshare.warwick.ac.uk",   # University of Warwick (UK)
    "rdr.ucl.ac.uk",            # University College London (UK)
    "zivahub.uct.ac.za",        # University of Cape Town (South Africa)
    "redata.arizona.edu",       # University of Arizona (USA)
    "bridges.monash.edu",       # Monash University (Australia)
    "brunel.figshare.com",      # Brunel University London (UK)
    "city.figshare.com",        # City, University of London (UK)
    "curate.curtin.edu.au",     # Curtin University (Australia)
    "tandf.figshare.com",       # Taylor & Francis (publisher instance)
    "asha.figshare.com",        # American Speech-Language-Hearing Association (publisher instance)
    "smithsonian.figshare.com", # Smithsonian Institution (USA)
    "orcid.figshare.com",       # ORCID (publisher/org instance)
    "plus.figshare.com",        # Figshare+ (publisher-neutral instance)
    "griffith.figshare.com",    # Griffith University (Australia)
    "repository.lboro.ac.uk",   # Loughborough University (UK)
    "nhlbi.figshare.com",       # National Heart, Lung, and Blood Institute (USA)
    "arizona.figshare.com",     # University of Arizona (USA) -- separate DataCite client from redata.arizona.edu above
    "su.figshare.com",          # Stockholm University (Sweden)
    "figshare.swinburne.edu.au",# Swinburne University of Technology (Australia)
    "ucb.figshare.com",         # University College Birmingham (UK)
    "auckland.figshare.com",    # University of Auckland (New Zealand)
    "uc.figshare.com",          # University of Cincinnati (USA)
    "figshare.manchester.ac.uk",# University of Manchester (UK)
    "novasbe.figshare.com",     # Universidade Nova de Lisboa, NOVA SBE (Portugal)
    "figshare.uts.edu.au",      # University of Technology Sydney (Australia)
    "melbourne.figshare.com",   # University of Melbourne (Australia) -- separate DataCite client/host from figshare.unimelb.edu.au above

    # -- added 2026-10-05, issue #461: confirmed live the same way as the
    # hosts above (api.figshare.com's own SPA shell at /api/articles/1,
    # HTTP 202/empty HTML body) --
    "data.lib.vt.edu",                 # VTechData, Virginia Tech (USA)
    "agdatacommons.nal.usda.gov",      # USDA Ag Data Commons (USA)
    "adelaide.figshare.com"            # University of Adelaide (Australia)
  )
}

# DOI-prefix -> host, for the institutional Figshare instances above whose
# own DOI prefix differs from the generic 10.6084/m9.figshare.* form (the
# same problem .dataverse_doi_prefix_hosts()/.dryad_doi_prefixes() solve
# for their own platforms): a paper citing a bare institutional DOI with
# no host domain anywhere in the URL (e.g. "https://doi.org/10.26180/
# 19095317.v1" for Monash, never naming bridges.monash.edu) is otherwise
# invisible to figshare_links()'s bare-mention fallback, which only
# recognised 10.6084. Each prefix below was individually confirmed live
# 2026-09-19 the same way as the hosts above (a real sample DOI under this
# exact prefix, from DataCite's own registry, resolves to this exact
# host). Two already-listed hosts (ore.exeter.ac.uk, orda.shef.ac.uk) had
# no prefix of their own recorded before this pass; they do now.
.figshare_doi_prefix_hosts <- function() {
  list(
    "10.17633" = "brunel.figshare.com",
    "10.25383" = "city.figshare.com",
    "10.25917" = "curate.curtin.edu.au",
    "10.26187" = "dro.deakin.edu.au",
    "10.60809" = "drum.um.edu.mt",
    "10.23641" = "asha.figshare.com",
    "10.25573" = "smithsonian.figshare.com",
    "10.23640" = "orcid.figshare.com",
    "10.25452" = "plus.figshare.com",
    "10.57831" = "griffith.figshare.com",
    "10.17028" = "repository.lboro.ac.uk",
    "10.26174" = "repository.lboro.ac.uk",
    "10.23634" = "repository.mmu.ac.uk",
    "10.25858" = "repository.mmu.ac.uk",
    "10.83056" = "repository.mmu.ac.uk",
    "10.25444" = "nhlbi.figshare.com",
    "10.24378" = "ore.exeter.ac.uk",
    "10.15131" = "orda.shef.ac.uk",
    "10.25422" = "arizona.figshare.com",
    "10.17045" = "su.figshare.com",
    "10.25916" = "figshare.swinburne.edu.au",
    "10.83399" = "ucb.figshare.com",
    "10.17608" = "auckland.figshare.com",
    "10.25375" = "zivahub.uct.ac.za",
    "10.60696" = "uc.figshare.com",
    "10.48420" = "figshare.manchester.ac.uk",
    "10.82444" = "figshare.warwick.ac.uk",
    "10.60580" = "novasbe.figshare.com",
    "10.71741" = "figshare.uts.edu.au",
    "10.26180" = "bridges.monash.edu",
    "10.26188" = "melbourne.figshare.com",

    # -- added 2026-10-05, issue #461 (real sample DOIs under these exact
    # prefixes confirmed live, same way as the prefixes above) --
    "10.5522" = "rdr.ucl.ac.uk",                  # UCL (host already listed above; only its prefix was missing)
    "10.7294" = "data.lib.vt.edu",                # VTechData -- NOT Dryad, despite being near Dryad's own prefix range (see archive-dryad.R)
    "10.15482" = "agdatacommons.nal.usda.gov",    # USDA Ag Data Commons
    "10.25909" = "adelaide.figshare.com"          # University of Adelaide
  )
}

# Regex fragment matching real figshare.com, its alternate root domain
# figsh.com (confirmed live 2026-09-11 via pennbrook.figsh.com, listed under
# the official figshare.com client in DataCite's registry), or any of the
# vanity hosts above. Combines with an optional subdomain prefix the same way
# the plain "figshare.com" match always has, so a URL like
# "sub.figshare.le.ac.uk/..." still matches its listed host.
.figshare_host_regex <- function() {
  vanity <- paste(gsub("\\.", "\\\\.", .figshare_vanity_hosts()), collapse = "|")
  paste0("figshare\\.com|figsh\\.com|", vanity)
}

#' Find Figshare Links in Papers
#'
#' Get all Figshare links: real hyperlinks from the paper's own `url` table,
#' plus a body-text fallback for a BARE mention (a DOI like
#' "10.6084/m9.figshare.1234567" is routinely cited without any URL scheme at
#' all) that the source PDF/HTML never encoded as an actual hyperlink -- the
#' `url` table only ever contains links the source document itself made
#' clickable. Same two-tier approach `zenodo_links()` uses.
#'
#' @param paper a paper object or paperlist object
#'
#' @returns a table with the Figshare url in the first (text) column
#' @export
#'
#' @examples
#' paper <- demopaper()
#' figshare_links(paper)
figshare_links <- function(paper) {
  href <- text <- NULL

  # A branded instance (tandf.figshare.com, rsc.figshare.com, ...) is still
  # Figshare -- every one of them is served by the same api.figshare.com, so
  # the host match is deliberately "any subdomain of figshare.com" rather than
  # a fixed list the way Dataverse needs one for its independent installations.
  # The vanity hosts (figshare.le.ac.uk, orda.shef.ac.uk, ...) are the same
  # story on an institution's own domain rather than a figshare.com subdomain
  # -- see .figshare_vanity_hosts() above.
  host_regex <- .figshare_host_regex()
  # Institutional prefixes (10.26180 for Monash, etc. -- see
  # .figshare_doi_prefix_hosts()) matched alongside 10.6084 so a URL
  # carrying either shape is found here too, not just via .figshare_id()'s
  # bare-DOI branch below (found_href/other_fs both need it, since a real
  # hyperlink using an institutional DOI is just as possible as a bare one).
  doi_prefix_regex <- paste(
    gsub("\\.", "\\\\.", c("10.6084", names(.figshare_doi_prefix_hosts()))),
    collapse = "|"
  )
  found_href <- .paper_links(paper) |>
    dplyr::filter(grepl(paste0(host_regex, "|", doi_prefix_regex), href, ignore.case = TRUE))

  fs_bare_regex <- paste0(
    "(?:https?://)?(?:[a-z0-9.-]+\\.)?(?:", host_regex, ")/(?:articles|ndownloader|projects|collections|s)/[A-Za-z0-9/_.-]*",
    "|(?:https?://)?(?:doi\\.org/)?10\\.6084/m9\\.figshare\\.[0-9]+(?:\\.v[0-9]+)?",
    # an institution's DOI can have a "/" in its suffix (UCL's
    # 10.5522/04/14484084.v1, Ag Data Commons' 10.15482/USDA.ADC/1529590),
    # which cut the link at its second "/" before (#634)
    "|(?:https?://)?(?:doi\\.org/)?(?:", doi_prefix_regex, ")/[A-Za-z0-9._-]+(?:/[A-Za-z0-9._-]+)?(?:\\.v[0-9]+)?"
  )
  other_fs <- text_search(paper, fs_bare_regex, return = "match", perl = TRUE) |>
    dplyr::select(href = text, dplyr::any_of(c("text_id", "paper_id")))

  # See osf_links() for why this normalization is needed: a real hyperlink and
  # a bare body-text mention of the same repo commonly differ only by a
  # trailing slash, and left un-normalized that turns one repo into two
  # throughout repo_check.
  links <- dplyr::bind_rows(found_href, other_fs) |>
    dplyr::mutate(href = sub("/+$", "", href)) |>
    unique()

  links$figshare_url <- links$href
  links$figshare_id <- .figshare_id(links$figshare_url)

  # A private "share link" (figshare.com/s/<hash>) carries no article id
  # anywhere in the URL -- the hash IS the whole identifier, resolved only by
  # Figshare's own front end after an AWS WAF bot challenge (verified live
  # 2026-08-30: a plain HTTP request gets an explicit "we need to verify
  # you're not a robot... this requires JavaScript" challenge page, not real
  # content). There is no documented, plain-HTTP API endpoint that accepts
  # this token (the /v2/account/articles/{id}/private_links/{token} family
  # is for the OWNER managing their own links, not a third party resolving
  # someone else's). Flagged rather than silently dropped, so a paper citing
  # one is visibly reported as "found a Figshare link, could not resolve it"
  # instead of looking like no Figshare link existed at all.
  links$figshare_unsupported <- grepl("figshare\\.com/s/[A-Za-z0-9]+",
                                      links$figshare_url, ignore.case = TRUE) &
    is.na(links$figshare_id)

  return(links)
}

#' Get Figshare article ID from URL or DOI
#'
#' @param figshare_url a vector of URLs or DOIs to figshare articles
#'
#' @returns a character vector of numeric article IDs
#' @keywords internal
.figshare_id <- function(figshare_url) {
  if (length(figshare_url) == 0) {
    return(character(0))
  }

  if (length(figshare_url) > 1) {
    return(vapply(figshare_url, .figshare_id, character(1), USE.NAMES = FALSE))
  }

  # handle single figshare_url ----
  figshare_url <- trimws(as.character(figshare_url))

  if (is.na(figshare_url) || !nzchar(figshare_url)) {
    return(NA_character_)
  }

  if (grepl("^[0-9]+$", figshare_url)) {
    return(figshare_url)
  }

  # A DOI carries the article id as its final segment, optionally followed by
  # a version (10.6084/m9.figshare.18093368.v1) -- the version is dropped, so
  # .figshare_id() always resolves to the latest version via the plain
  # /articles/{id} endpoint, matching how .zenodo_id() drops nothing (Zenodo
  # has no separate version suffix) but is otherwise the same pattern family.
  #
  # The /articles/ path patterns match any recognised Figshare host (real
  # figshare.com/figsh.com subdomains AND the vanity hosts in
  # .figshare_vanity_hosts()), because a vanity-domain citation
  # (figshare.le.ac.uk/articles/dataset/.../12345678) carries the id in the
  # same path shape -- only the download/ndownloader host never varies (see
  # the file-level note above: vanity hosts serve no API of their own, so a
  # file is always actually fetched from figshare.com regardless of which
  # host a paper cited).
  # Not every Figshare article URL carries a resource-type segment
  # (dataset/software/media/...) -- an older or simply plainer citation
  # can read "figshare.com/articles/<slug>/<id>" with the id directly
  # after the slug, no type keyword in between. Confirmed live 2026-09-19:
  # https://figshare.com/articles/PxW_dataset/6934484 is a real Figshare
  # article at exactly that two-segment shape (api.figshare.com/v2/
  # articles/6934484 resolves); it was detected by figshare_links() as a
  # figshare_url but silently got NA here, since neither the three-segment
  # (type/name/id) pattern below nor the bare-id pattern matched it. The
  # two-segment pattern must come AFTER the three-segment one: `[^/]+`
  # cannot itself span a `/`, so it does not actually match (let alone
  # mis-match) a three-segment URL, but keeping the more specific pattern
  # first is still the safer order to read and extend.
  # An institutional Figshare instance's own DOI prefix (10.26180 for
  # Monash, etc. -- see .figshare_doi_prefix_hosts()) carries the article
  # id as its suffix, the same shape as 10.6084/m9.figshare.<id> but
  # without the literal "m9.figshare." segment -- confirmed live
  # 2026-09-19: https://doi.org/10.26180/19095317.v1 resolves to Monash
  # article id 19095317. Some institutions insert their own short
  # sub-prefix before the numeric id instead (10.25375/uct.14618526.v1
  # for ZivaHub/UCT -- confirmed live to resolve to article id 14618526,
  # NOT a literal id "uct.14618526"), so the id itself is anchored as the
  # LAST all-digit segment rather than assumed to sit immediately after
  # the DOI prefix. Matched here as its own pattern rather than folded
  # into the bare-id pattern below, since that one requires an
  # already-known host in the URL itself, which a bare institutional DOI
  # never carries. Some institutions chain more than one such sub-prefix
  # segment before the id (10.17608/k6.auckland.25808182.v2 for Auckland,
  # 10.15131/shef.data.13712533 for Sheffield/ORDA) rather than just one
  # (uct. above) -- confirmed live 2026-09-29, both resolving to the
  # article ids captured here. The sub-prefix segment is therefore matched
  # zero or more times, not zero-or-one, so any number of them are skipped
  # before the trailing numeric id.
  #
  # UCL (10.5522) separates its sub-prefix from the id with a literal "/"
  # rather than "." (10.5522/04/14484084.v1 -- confirmed live 2026-10-06,
  # issue #465) -- the skip-group below matches a trailing "." OR "/" after
  # each sub-prefix segment, not just ".", to cover this shape too.
  #
  # Two of the hosts added in #464 (VTechData 10.7294, USDA Ag Data Commons
  # 10.15482) are excluded from inst_prefix_regex entirely: their DOI
  # suffix is a handle-style code (10.7294/WSDX-AJ44) or embeds an
  # unrelated numeric accession number that is NOT the figshare article id
  # (10.15482/USDA.ADC/1402049 -- confirmed live 2026-10-06 that figshare's
  # own API resolves this DOI to article id 24852405, not 1402049). Letting
  # either match this pattern would silently produce a WRONG id instead of
  # NA, which is worse -- see .figshare_doi_lookup() below for how these two
  # are actually resolved, via the API's own DOI-lookup endpoint rather
  # than string parsing. (Adelaide, 10.25909, is NOT excluded here despite
  # also needing that same fallback sometimes -- see
  # .figshare_doi_lookup_fallback_prefixes()'s header comment just below for
  # why it stays in this digit-only pattern too.)
  numeric_fallback_hosts <- .figshare_doi_prefix_hosts()
  numeric_fallback_hosts[.figshare_doi_lookup_prefixes()] <- NULL
  inst_prefix_regex <- paste(
    gsub("\\.", "\\\\.", names(numeric_fallback_hosts)), collapse = "|"
  )
  host_regex <- .figshare_host_regex()
  patterns <- c(
    "10\\.6084/m9\\.figshare\\.([0-9]+)",
    paste0("(?:", host_regex, ")/articles/(?:dataset|[a-z]+)/[^/]+/([0-9]+)"),
    paste0("(?:", host_regex, ")/articles/[^/]+/([0-9]+)"),
    paste0("(?:", host_regex, ")/articles/([0-9]+)"),
    # ndownloader.figshare.com/files/<n> is not read: <n> is the number of a
    # file, not of an article, and was asked for as /v2/articles/<n>. Such a
    # link is reported as a Figshare link that could not be resolved.
    # Anchored on a non-digit boundary after the id (a following "." or
    # ".vN", or end-of-string), not end-of-string alone: a trailing
    # sentence period from ordinary prose ("...19095317.v1.") is common
    # enough in real extracted paper text to be worth tolerating, and
    # anchoring purely on `$` silently returned NA for it -- found live
    # 2026-09-19 via a real corpus paper's citation ending in exactly this
    # shape. The boundary excludes a-z specifically (not just any non-digit)
    # so this pattern can never partially match into a hex-shaped id like
    # Adelaide's 5b581a5a151da and return just its leading "5" -- confirmed
    # live 2026-10-06 (issue #465) that doing so silently produced a
    # truncated, wrong id instead of correctly falling through to NA (which
    # is what lets figshare_retrieve()'s DOI-lookup fallback pick it up
    # instead -- see .figshare_doi_lookup_fallback_prefixes()).
    paste0("(?:", inst_prefix_regex, ")/(?:[a-z0-9]+[./])*([0-9]+)(?:\\.v[0-9]+)?(?:[^0-9a-z]|$)")
  )

  for (pattern in patterns) {
    match <- regexec(pattern, figshare_url, perl = TRUE, ignore.case = TRUE)
    groups <- regmatches(figshare_url, match)[[1]]
    if (length(groups) >= 2) {
      return(groups[[2]])
    }
  }

  return(NA_character_)
}

# DOI prefixes whose article id can NEVER be string-parsed from the
# citation text -- the DOI suffix is a handle-style code (VTechData) or
# embeds a numeric accession that is NOT the figshare article id (USDA Ag
# Data Commons), confirmed live 2026-10-06 (issue #465). These are excluded
# from .figshare_id()'s digit-only fallback pattern entirely (see its
# header comment), since letting either match there would silently produce
# a WRONG id. Resolved instead via .figshare_doi_lookup()'s API call. Kept
# as its own small function (rather than inlined where used) since both
# .figshare_id() and .figshare_doi_lookup_fallback_prefixes() need this
# exact list.
.figshare_doi_lookup_prefixes <- function() {
  c("10.7294", "10.15482")
}

# DOI prefixes eligible for the DOI-lookup fallback in figshare_retrieve()
# -- a superset of .figshare_doi_lookup_prefixes() that ALSO includes
# Adelaide (10.25909), confirmed live 2026-10-06 (issue #465) to mint both
# shapes: most of its DOIs carry a plain numeric suffix that IS the real
# figshare article id (10.25909/33113177 resolves directly to article id
# 33113177, so .figshare_id()'s ordinary digit-only pattern stays able to
# match 10.25909 and is correct for this, the common, case), but older
# records use an opaque hex-shaped suffix that is NOT an id at all
# (10.25909/5b581a5a151da resolves via the API to article id 6859511 -- no
# numeric substring of the DOI is the real id, same situation as
# VTechData/USDA). Unlike those two, Adelaide is NOT excluded from
# .figshare_id()'s digit pattern, since doing so would break the common
# numeric case -- a hex DOI simply fails every pattern there and falls
# through to NA on its own, which is exactly what triggers this fallback.
.figshare_doi_lookup_fallback_prefixes <- function() {
  c(.figshare_doi_lookup_prefixes(), "10.25909")
}

# Pull the bare DOI (10.<prefix>/<suffix>) out of a URL or already-bare DOI
# string, for one of .figshare_doi_lookup_fallback_prefixes()'s hosts
# specifically -- e.g. "https://doi.org/10.7294/WSDX-AJ44" or
# "10.7294/WSDX-AJ44" both give "10.7294/WSDX-AJ44". Unlike .figshare_id()'s
# other patterns, the full DOI (not just a trailing id segment) is needed
# here, since the whole thing is passed to the API's own doi= lookup
# parameter rather than parsed further.
.figshare_doi_lookup_doi <- function(figshare_url) {
  if (length(figshare_url) == 0) return(character(0))
  if (length(figshare_url) > 1) {
    return(vapply(figshare_url, .figshare_doi_lookup_doi, character(1), USE.NAMES = FALSE))
  }

  prefix_regex <- paste(gsub("\\.", "\\\\.", .figshare_doi_lookup_fallback_prefixes()), collapse = "|")
  pattern <- paste0("((?:", prefix_regex, ")/[A-Za-z0-9._/-]+?)(?:\\.v[0-9]+)?(?:[^A-Za-z0-9._/-]|$)")
  match <- regexec(pattern, figshare_url, perl = TRUE, ignore.case = TRUE)
  groups <- regmatches(figshare_url, match)[[1]]
  if (length(groups) >= 2) return(groups[[2]])
  NA_character_
}

# Resolve a figshare article id from a DOI via the API's own
# GET /v2/articles?doi=<doi> lookup, for the hosts in
# .figshare_doi_lookup_prefixes() whose DOI suffix carries no numeric
# article id at all (confirmed live 2026-10-06, issue #465: VTechData's
# 10.7294/WSDX-AJ44 resolves to article id 14096975, USDA Ag Data Commons'
# 10.15482/USDA.ADC/1402049 resolves to article id 24852405 -- neither id
# appears anywhere in the DOI itself). Confirmed live the same day that this
# endpoint needs no authentication for a public article, the same as every
# other read in this file (see .figshare_headers()).
.figshare_doi_lookup <- function(doi, host = "api.figshare.com", pb = NULL) {
  if (is.null(pb)) {
    pb <- pb(NA, "(:spin) :what")
    on.exit(pb$terminate())
  }

  paste0("* Resolving Figshare article id for DOI ", doi, "...") |>
    list(what = _) |>
    pb$tick(0, tokens = _)

  api_url <- paste0("https://", host, "/v2/articles?doi=", utils::URLencode(doi, reserved = TRUE))

  resp <- .batch_query(api_url, msg = NULL,
                       req_func = \(req) .figshare_headers(req, host = host))[[1]]

  if (is.null(resp) || httr2::resp_status(resp) != 200) {
    return(NA_character_)
  }

  rec <- tryCatch(httr2::resp_body_json(resp), error = \(e) NULL)
  if (is.null(rec) || length(rec) == 0) return(NA_character_)

  as.character(rec[[1]]$id %empty_or% NA_character_)
}

# Get a Figshare PROJECT id from a URL, e.g.
# "figshare.com/projects/PERICLES_-_Heritage_values/133332" -> "133332".
# Kept entirely separate from .figshare_id() (rather than adding a project
# pattern to that function's own list) because a project id and an article
# id are different resource types on different API paths -- an article id
# from .figshare_id() is used directly as .../v2/articles/{id}, while a
# project id needs .../v2/projects/{id}/articles first to find the article
# ids it actually contains (see .figshare_project_articles()). Conflating
# the two would silently 404 (or worse, alias onto an unrelated article that
# happens to share the same numeric id) rather than erroring clearly.
.figshare_project_id <- function(figshare_url) {
  if (length(figshare_url) == 0) return(character(0))
  if (length(figshare_url) > 1) return(vapply(figshare_url, .figshare_project_id, character(1), USE.NAMES = FALSE))

  figshare_url <- trimws(as.character(figshare_url))
  if (is.na(figshare_url) || !nzchar(figshare_url)) return(NA_character_)

  # The project's numeric id is always the LAST path segment -- confirmed
  # live against https://figshare.com/projects/PERICLES_-_Heritage_values/133332,
  # whose project name segment itself can contain further slashes' worth of
  # punctuation-adjacent characters, so anchoring on "the segment right
  # after /projects/" would be wrong; anchoring on "the trailing digits"
  # is not. Host is any recognised Figshare address (see .figshare_host_regex()
  # / .figshare_vanity_hosts()), not just literal figshare.com, for the same
  # reason .figshare_id()'s /articles/ patterns widened -- a vanity-domain
  # citation carries the same path shape.
  match <- regexec(paste0("(?:", .figshare_host_regex(), ")/projects/[^/]+/([0-9]+)/?$"),
                   figshare_url, perl = TRUE, ignore.case = TRUE)
  groups <- regmatches(figshare_url, match)[[1]]
  if (length(groups) >= 2) return(groups[[2]])
  NA_character_
}

# List the article ids a Figshare PROJECT contains, via the public
# GET /v2/projects/{id}/articles endpoint (verified live 2026-08-30, and
# documented as a "Public endpoints" entry not requiring authentication --
# https://docs.figshare.com/old_docs/api/projects/ -- unlike the
# /v2/account/projects/ family, which is for a signed-in user's OWN
# projects). Paginated at page_size=100; a project bundling more than that
# many articles is realistically rare for a single paper's supplementary
# data, but the loop still follows pagination properly rather than assuming
# one page is always enough.
.figshare_project_articles <- function(project_id, host = "api.figshare.com", pb = NULL) {
  if (is.null(pb)) {
    pb <- pb(NA, "(:spin) :what")
    on.exit(pb$terminate())
  }

  all_ids <- character(0)
  page <- 1L
  repeat {
    api_url <- sprintf("https://%s/v2/projects/%s/articles?page=%d&page_size=100",
                       host, project_id, page)
    resp <- .batch_query(api_url, msg = NULL,
                         req_func = \(req) .figshare_headers(req, host = host))[[1]]
    if (is.null(resp) || httr2::resp_status(resp) != 200) {
      if (length(all_ids) == 0) {
        warning("Figshare project ", project_id, " could not be found on ", host,
                call. = FALSE)
      }
      break
    }
    rec <- tryCatch(httr2::resp_body_json(resp), error = \(e) NULL)
    if (is.null(rec) || length(rec) == 0) break

    # %empty_or% (not %||%) because a$id can come back as a length-zero
    # value rather than NULL; vapply(..., character(1)) requires exactly
    # length 1 from every call.
    ids <- vapply(rec, function(a) as.character(a$id %empty_or% NA_character_), character(1))
    all_ids <- c(all_ids, ids[!is.na(ids)])

    if (length(rec) < 100) break   # last page
    page <- page + 1L
  }
  unique(all_ids)
}

# Get a Figshare COLLECTION id from a URL or DOI, e.g.
# "figshare.com/collections/some_name/8742785" -> "8742785". Mirrors
# .figshare_project_id() exactly -- a collection is a different bundling
# resource from a project (grouping already-published articles from
# possibly different authors/accounts, rather than one account's own
# in-progress work), on its own API path, but the URL and id-extraction
# shape is identical. Kept separate rather than folded into
# .figshare_project_id() for the same reason that function gives for staying
# separate from .figshare_id(): conflating resource types risks a silent
# wrong-endpoint call rather than a clear NA. Confirmed live 2026-09-29
# (issue #434): a real collection (figshare.com/collections/x/8742785)
# answers HTTP 202 at that URL (the same SPA-shell response every other
# recognised Figshare resource type gives) and its id resolves against
# /v2/collections/{id}.
#
# A collection DOI (10.6084/m9.figshare.c.<id>, the literal ".c." segment
# marking it as a collection rather than an article -- confirmed live
# 2026-09-29 against 10.6084/m9.figshare.c.6190228, which redirects to
# figshare.com/collections/.../6190228, the SAME numeric id) needs its own
# pattern here: it carries no "/collections/" path segment at all, so the
# URL pattern above never matches it, and .figshare_id()'s own DOI pattern
# ("10\\.6084/m9\\.figshare\\.([0-9]+)") also never matches it, since
# [0-9]+ cannot match the literal "c" -- confirmed by direct test, so a
# collection DOI was never at risk of being silently misidentified as an
# article id either, just invisible to both functions until now. Only the
# literal 10.6084 prefix is checked here (not the institutional prefixes in
# .figshare_doi_prefix_hosts()): no institutional-collection-DOI citation
# has been found yet to confirm whether those platforms even mint them the
# same way.
.figshare_collection_id <- function(figshare_url) {
  if (length(figshare_url) == 0) return(character(0))
  if (length(figshare_url) > 1) return(vapply(figshare_url, .figshare_collection_id, character(1), USE.NAMES = FALSE))

  figshare_url <- trimws(as.character(figshare_url))
  if (is.na(figshare_url) || !nzchar(figshare_url)) return(NA_character_)

  match <- regexec(paste0("(?:", .figshare_host_regex(), ")/collections/[^/]+/([0-9]+)/?$"),
                   figshare_url, perl = TRUE, ignore.case = TRUE)
  groups <- regmatches(figshare_url, match)[[1]]
  if (length(groups) >= 2) return(groups[[2]])

  doi_match <- regexec("10\\.6084/m9\\.figshare\\.c\\.([0-9]+)",
                       figshare_url, perl = TRUE, ignore.case = TRUE)
  doi_groups <- regmatches(figshare_url, doi_match)[[1]]
  if (length(doi_groups) >= 2) return(doi_groups[[2]])

  NA_character_
}

# List the article ids a Figshare COLLECTION contains, via the public GET
# /v2/collections/{id}/articles endpoint (confirmed live 2026-09-29, same
# "Public endpoints" family as /v2/projects/{id}/articles -- no
# authentication needed). Mirrors .figshare_project_articles() exactly,
# including its pagination handling.
.figshare_collection_articles <- function(collection_id, host = "api.figshare.com", pb = NULL) {
  if (is.null(pb)) {
    pb <- pb(NA, "(:spin) :what")
    on.exit(pb$terminate())
  }

  all_ids <- character(0)
  page <- 1L
  repeat {
    api_url <- sprintf("https://%s/v2/collections/%s/articles?page=%d&page_size=100",
                       host, collection_id, page)
    resp <- .batch_query(api_url, msg = NULL,
                         req_func = \(req) .figshare_headers(req, host = host))[[1]]
    if (is.null(resp) || httr2::resp_status(resp) != 200) {
      if (length(all_ids) == 0) {
        warning("Figshare collection ", collection_id, " could not be found on ", host,
                call. = FALSE)
      }
      break
    }
    rec <- tryCatch(httr2::resp_body_json(resp), error = \(e) NULL)
    if (is.null(rec) || length(rec) == 0) break

    ids <- vapply(rec, function(a) as.character(a$id %empty_or% NA_character_), character(1))
    all_ids <- c(all_ids, ids[!is.na(ids)])

    if (length(rec) < 100) break   # last page
    page <- page + 1L
  }
  unique(all_ids)
}

#' Retrieve info from Figshare by URL
#'
#' @param figshare_url a Figshare URL or DOI, or a table containing them
#'   (e.g., as created by [figshare_links()])
#' @param id_col the index or name of the column that contains Figshare URLs,
#'   if `figshare_url` is a table
#' @param host the Figshare-compatible API host to query. Default
#'   `"api.figshare.com"`; [researchdata4tu_info()] calls this with
#'   `"data.4tu.nl"` instead (see the note at the top of this file).
#' @param pb a progress bar passed from another function
#' @param cache if `TRUE`, reuse a previously cached listing for an article
#'   already looked up (see [repo_info_cache_clear()]) instead of re-querying the
#'   API. Off by default.
#'
#' @returns a data frame of information
#' @export
#' @examples
#' \donttest{
#' if (online("api.figshare.com")) {
#'     figshare_info("https://doi.org/10.6084/m9.figshare.18093368.v1")
#' }
#' }
figshare_info <- function(figshare_url, id_col = 1, host = "api.figshare.com",
                          pb = NULL, cache = FALSE) {
  if (!online(host)) {
    stop(host, " seems to be offline")
  }

  if (is.null(pb)) {
    pb <- pb(NA, "(:spin) :what")
    pb$tick(0, list(what = "Figshare Retrieve"))
    on.exit(pb$terminate())
  }

  if (is.data.frame(figshare_url)) {
    table <- figshare_url
    table$figshare_url <- table[[id_col]]
    # A caller passing figshare_links()'s own output back in (the
    # documented, normal usage) already has a figshare_id column of its
    # own; ids below recomputes it independently, and left joining ids
    # onto a table that already has that name produces figshare_id.x/.y
    # suffixes instead of a plain figshare_id column -- silently breaking
    # the SECOND join further down (by = "figshare_id"), which then errors
    # with "must be present in the data" only when an article isn't found
    # (confirmed live 2026-09-19). Dropped here so ids's own recomputed
    # values are always what flows through, never stale/duplicated ones.
    # Same fix applied identically across every archive-*.R file sharing
    # this table/ids/left_join shape (dataone, dataverse, dryad, mendeley,
    # reshare, zenodo).
    table$figshare_id <- NULL
  } else {
    # as.character() first: a list of links (a list column of a table) made
    # data.frame() give one column per link, and the joins below stopped
    raw_urls <- unique(as.character(figshare_url))
    raw_urls <- raw_urls[!is.na(raw_urls)]
    table <- data.frame(figshare_url = raw_urls)
  }

  ids <- data.frame(
    figshare_url = table$figshare_url,
    figshare_id = .figshare_id(table$figshare_url)
  ) |>
    unique()
  ids <- ids[!is.na(ids$figshare_url), , drop = FALSE]

  # A PROJECT url (figshare.com/projects/<name>/<id>) has no article id of
  # its own -- .figshare_id() correctly returns NA for it, since a project
  # bundles multiple articles rather than being one. Expand each such url
  # into one row per article the project actually contains (one project url
  # -> N article-id rows, the same shape as if the paper had cited N
  # separate article urls directly), via the public projects/{id}/articles
  # endpoint. A project with zero articles, or one .figshare_project_id()
  # fails to resolve at all, simply contributes no rows here and its url
  # stays NA in `ids` -- reported the same way any other unresolvable
  # Figshare link already is, not a special case.
  unresolved <- is.na(ids$figshare_id)
  if (any(unresolved)) {
    project_urls <- ids$figshare_url[unresolved]
    project_ids <- .figshare_project_id(project_urls)
    has_project <- !is.na(project_ids)
    if (any(has_project)) {
      project_rows <- Map(function(url, proj_id) {
        article_ids <- .figshare_project_articles(proj_id, host = host, pb = pb)
        if (length(article_ids) == 0) return(NULL)
        data.frame(figshare_url = url, figshare_id = article_ids, stringsAsFactors = FALSE)
      }, project_urls[has_project], project_ids[has_project])
      project_rows <- project_rows[!vapply(project_rows, is.null, logical(1))]
      if (length(project_rows) > 0) {
        # Drop the original NA-id placeholder rows for urls that just
        # successfully expanded into real article rows, so a project ends
        # up as N article rows, not N+1 (the extra one carrying no id, no
        # title, no doi -- confirmed live: without this, figshare_info() on
        # a project url returned 9 rows for an 8-article project).
        expanded_urls <- unique(vapply(project_rows, function(r) r$figshare_url[[1]], character(1)))
        ids <- ids[!(ids$figshare_url %in% expanded_urls & is.na(ids$figshare_id)), , drop = FALSE]
        ids <- dplyr::bind_rows(ids, do.call(rbind, project_rows)) |> unique()
      }
    }
  }

  # A COLLECTION url (figshare.com/collections/<name>/<id>) is expanded the
  # same way a project is, just above -- see .figshare_collection_id()'s
  # header comment (issue #434) for why collections are a separate resource
  # type from projects despite the identical expansion shape.
  unresolved <- is.na(ids$figshare_id)
  if (any(unresolved)) {
    collection_urls <- ids$figshare_url[unresolved]
    collection_ids <- .figshare_collection_id(collection_urls)
    has_collection <- !is.na(collection_ids)
    if (any(has_collection)) {
      collection_rows <- Map(function(url, coll_id) {
        article_ids <- .figshare_collection_articles(coll_id, host = host, pb = pb)
        if (length(article_ids) == 0) return(NULL)
        data.frame(figshare_url = url, figshare_id = article_ids, stringsAsFactors = FALSE)
      }, collection_urls[has_collection], collection_ids[has_collection])
      collection_rows <- collection_rows[!vapply(collection_rows, is.null, logical(1))]
      if (length(collection_rows) > 0) {
        expanded_urls <- unique(vapply(collection_rows, function(r) r$figshare_url[[1]], character(1)))
        ids <- ids[!(ids$figshare_url %in% expanded_urls & is.na(ids$figshare_id)), , drop = FALSE]
        ids <- dplyr::bind_rows(ids, do.call(rbind, collection_rows)) |> unique()
      }
    }
  }

  # A DOI under one of .figshare_doi_lookup_prefixes()'s hosts (VTechData,
  # USDA Ag Data Commons) carries no numeric article id anywhere in its own
  # text -- see .figshare_id()'s header comment and issue #465. Resolved
  # here via the API's own doi= lookup instead, the same one-url-at-a-time
  # shape as the project/collection expansions above (a bare article id, not
  # one that bundles several, so each resolves to at most one row rather
  # than N).
  unresolved <- is.na(ids$figshare_id)
  if (any(unresolved)) {
    lookup_urls <- ids$figshare_url[unresolved]
    lookup_dois <- .figshare_doi_lookup_doi(lookup_urls)
    has_doi <- !is.na(lookup_dois)
    if (any(has_doi)) {
      resolved_ids <- vapply(lookup_dois[has_doi], function(doi) {
        .figshare_doi_lookup(doi, host = host, pb = pb) %||% NA_character_
      }, character(1))
      doi_rows <- data.frame(
        figshare_url = lookup_urls[has_doi],
        figshare_id = resolved_ids,
        stringsAsFactors = FALSE
      )
      doi_rows <- doi_rows[!is.na(doi_rows$figshare_id), , drop = FALSE]
      if (nrow(doi_rows) > 0) {
        expanded_urls <- unique(doi_rows$figshare_url)
        ids <- ids[!(ids$figshare_url %in% expanded_urls & is.na(ids$figshare_id)), , drop = FALSE]
        ids <- dplyr::bind_rows(ids, doi_rows) |> unique()
      }
    }
  }

  valid_ids <- unique(stats::na.omit(ids$figshare_id))

  if (length(valid_ids) == 0) {
    ("No valid Figshare links") |>
      list(what = _) |>
      pb$tick(0, tokens = _)
    return(dplyr::left_join(table, ids, by = "figshare_url"))
  }

  paste0(
    "Starting Figshare retrieval for ",
    length(valid_ids), " article",
    ifelse(length(valid_ids) == 1, "", "s"), "..."
  ) |>
    list(what = _) |>
    pb$tick(0, tokens = _)

  id_info <- vector("list", length(valid_ids))
  for (i in seq_along(valid_ids)) {
    id <- valid_ids[[i]]
    # host is part of the key: researchdata4tu_info() reuses this same
    # worker against a DIFFERENT host (data.4tu.nl), whose ids are not
    # guaranteed distinct from api.figshare.com's own id space.
    ckey <- paste(host, id)
    cached <- if (isTRUE(cache)) .repo_info_cache_get("figshare", ckey, need = "related") else NULL
    if (!is.null(cached)) {
      id_info[[i]] <- cached
    } else {
      id_info[[i]] <- .figshare_info(id, host = host, pb = pb)
      if (isTRUE(cache) && .repo_info_ok(id_info[[i]]))
        .repo_info_cache_put("figshare", ckey, id_info[[i]])
    }
  }

  info <- do.call(dplyr::bind_rows, id_info)

  data <- table |>
    dplyr::left_join(ids, by = "figshare_url") |>
    dplyr::left_join(info, by = "figshare_id", suffix = c("", ".figshare"))

  paste0("...Figshare retrieval complete!") |>
    list(what = _) |>
    pb$tick(0, tokens = _)

  return(data)
}

#' Retrieve info from one Figshare article
#'
#' @param figshare_id a Figshare article ID
#' @param host the Figshare-compatible API host to query
#' @param pb a progress bar passed from another function
#'
#' @returns a data frame of information
#' @keywords internal
.figshare_info <- function(figshare_id, host = "api.figshare.com", pb = NULL) {
  if (is.null(pb)) {
    pb <- pb(NA, "(:spin) :what")
    on.exit(pb$terminate())
  }

  paste0("* Retrieving info from Figshare article ", figshare_id, "...") |>
    list(what = _) |>
    pb$tick(0, tokens = _)

  obj <- data.frame(figshare_id = as.character(figshare_id))

  api_url <- sprintf("https://%s/v2/articles/%s", host, figshare_id)

  resp <- .batch_query(api_url, msg = NULL,
                       req_func = \(req) .figshare_headers(req, host = host))[[1]]

  if (is.null(resp) || httr2::resp_status(resp) != 200) {
    warning(figshare_id, " could not be found on ", host, call. = FALSE)
    obj$error <- "unfound"
    return(obj)
  }

  rec <- tryCatch(httr2::resp_body_json(resp), error = \(e) NULL)
  if (is.null(rec)) {
    obj$error <- "parse_error"
    return(obj)
  }
  # A 200 answer without the record's title, DOI and files is a failed lookup,
  # not an empty record: 4TU answered so for 10.4121/14199176 on 2026-11-20,
  # the empty listing was saved in the cache, and the paper had no data or code
  # in every later run, while the record has 6 files (#711)
  if (!nzchar(rec$title %empty_or% "") && !nzchar(rec$doi %empty_or% "") &&
      !length(rec$files %||% list())) {
    warning(figshare_id, ": ", host, " answered without the record's title, DOI or files",
            call. = FALSE)
    obj$error <- "empty_response"
    return(obj)
  }

  authors_field <- rec$authors
  authors <- if (is.list(authors_field)) {
    # %empty_or% (not %||%) because a$full_name can come back as a
    # length-zero value rather than NULL; vapply(..., character(1))
    # requires exactly length 1 from every call.
    vapply(authors_field, function(a) a$full_name %empty_or% NA_character_, character(1))
  } else {
    character(0)
  }

  # Scalar fields use %empty_or% (not %||%) because a JSON field can come
  # back as a length-zero value (e.g. an empty array) rather than NULL; %||%
  # would let that through unchanged and break the $<- assignment above with
  # "replacement has 0 rows". List-wrapped fields (authors, files) don't
  # need it: wrapping in list() always yields length 1.
  obj$title <-            rec$title %empty_or% NA_character_
  obj$doi <-              rec$doi %empty_or% NA_character_
  obj$publication_date <- rec$published_date %empty_or% NA_character_
  obj$updated_date <-     rec$modified_date %empty_or% NA_character_
  obj$authors <-          list(authors)
  # who made it (ORCID iDs), what kind of record it is ("dataset",
  # "software", "preprint", "journal contribution"), what it says, and the
  # article it belongs to (resource_doi): they tell the paper's own deposit
  # from one it reuses (#634), and come in this same answer
  obj$orcids <-           .meta_orcids(lapply(authors_field %||% list(), \(a) a$orcid_id))
  obj$resource_type <-    rec$defined_type_name %empty_or% NA_character_
  obj$description <-      .meta_text(rec$description %||% "")
  obj$related <-          {
    rd <- rec$resource_doi %empty_or% ""
    mats <- vapply(rec$related_materials %||% list(), \(m) {
      i <- m$identifier %empty_or% ""
      if (nzchar(i)) paste0(m$relation %empty_or% "related", ":", i) else NA_character_
    }, character(1))
    v <- c(if (nzchar(rd)) paste0("IsSupplementTo:", rd), mats[!is.na(mats)])
    if (length(v)) paste(unique(v), collapse = " | ") else NA_character_
  }
  obj$license <-          .field_or_value(rec$license, "name") %empty_or% NA_character_

  files <- rec$files %||% list()

  # Figshare's own API specification describes the article response's
  # `files` as a "List of up to 10 article files" (docs.figshare.com,
  # swagger.json, checked 2026-10-13). In practice it returned all 103 files
  # of article 33328980 that day, so the cap may not be enforced -- but if it
  # ever is, a listing cut short would silently look like a complete one. The
  # article's own `size` is the total of ALL its files (equal to the sum of
  # the listed sizes for articles 28052888, 33328980 and 18093368, checked
  # 2026-10-13), so a shortfall is the signal to fetch the full list from the
  # paged files endpoint instead.
  listed <- sum(vapply(files, \(f) as.numeric(f$size %empty_or% 0), numeric(1)),
                na.rm = TRUE)
  total <- suppressWarnings(as.numeric(rec$size %empty_or% NA_real_))
  if (!is.na(total) && listed < total) {
    all_files <- .figshare_article_files(figshare_id, host = host)
    if (length(all_files) > length(files)) files <- all_files
  }

  # Figshare keeps an article's folder layout (e.g. Experiment_1/,
  # Experiment_2/ in article 28052888) out of `files`, in a separate
  # `folder_structure` object mapping each file id to its folder ("" for the
  # top level) -- confirmed live 2026-10-13. Ignored, every file looked as if
  # it sat at the top level, and two files with the same name in different
  # folders overwrote each other on download. Each file entry gets a `path`
  # ("<folder>/<name>", or just the name at the top level) for callers to use
  # in place of the bare name; entries are otherwise left exactly as Figshare
  # sent them.
  folders <- rec$folder_structure %||% list()
  files <- lapply(files, \(f) {
    folder <- folders[[as.character(f$id %empty_or% "")]] %empty_or% ""
    f$path <- .repo_file_path(f$name %empty_or% NA_character_, folder)
    f
  })
  obj$files <-            list(files)

  return(obj)
}

# A file's path inside its Figshare article or Dataverse dataset:
# "<folder>/<name>", or just the name when the folder is empty/absent. The
# folder text comes from the record's metadata and becomes part of a path
# written to disk by figshare_file_download() and dataverse_file_download(),
# so "", "." and ".." segments are dropped -- a folder named "../x" must not
# place a file outside the download directory.
.repo_file_path <- function(name, folder = "") {
  if (is.null(name) || length(name) != 1 || is.na(name)) return(NA_character_)
  folder <- as.character(folder %empty_or% "")
  if (is.na(folder)) folder <- ""
  parts <- strsplit(folder, "[/\\\\]")[[1]]
  parts <- parts[nzchar(parts) & !parts %in% c(".", "..")]
  if (length(parts) == 0) return(name)
  paste(c(parts, name), collapse = "/")
}

# Every file of one article, from the paged /v2/articles/{id}/files endpoint
# (the fallback .figshare_info() uses when the article response's own
# `files` list looks cut short). page_size = 1000 is accepted (confirmed live
# 2026-10-13: 103 files in one page for article 33328980, and page 2 then
# came back empty), so one request normally suffices; a page shorter than
# page_size marks the end. Returns NULL when the endpoint cannot be read
# (e.g. a Figshare-compatible host that lacks it), leaving the caller with
# the list it already had.
.figshare_article_files <- function(figshare_id, host = "api.figshare.com",
                                    page_size = 1000, max_pages = 50) {
  out <- list()
  for (page in seq_len(max_pages)) {
    # Figshare asks for no more than 1 request/second (docs.figshare.com,
    # "Rate limiting"); .batch_query() no longer sleeps after a lone request.
    if (page > 1) Sys.sleep(1)
    api_url <- sprintf("https://%s/v2/articles/%s/files?page=%d&page_size=%d",
                       host, figshare_id, page, page_size)
    resp <- .batch_query(api_url, msg = NULL,
                         req_func = \(req) .figshare_headers(req, host = host))[[1]]
    if (is.null(resp) || httr2::resp_status(resp) != 200) {
      return(if (length(out) > 0) out else NULL)
    }
    batch <- tryCatch(httr2::resp_body_json(resp), error = \(e) NULL)
    if (!is.list(batch)) return(if (length(out) > 0) out else NULL)
    out <- c(out, batch)
    if (length(batch) < page_size) break
  }
  out
}

# Add the right auth header to a Figshare-compatible API/download request.
# Public articles are readable without a token (verified live against
# article 18093368: "is_public": true, retrieved with no Authorization
# header); a token only unlocks private articles, so it is added whenever one
# is set rather than being required. It does NOT buy a higher request rate:
# Figshare's documentation says "We do not have automatic rate limiting in
# place for API requests" and asks callers to stay at or below 1 request per
# second either way (https://docs.figshare.com/, "Rate limiting", checked
# 2026-10-13) -- an earlier version of this comment claimed otherwise.
#
# `host` selects WHICH token to look up: real Figshare uses figshare_pat(),
# while 4TU.ResearchData (host = "data.4tu.nl") uses its own separate
# researchdata4tu_pat() -- a token from one is meaningless to the other (see
# archive-4tu.R). This function does not itself dispatch on `host`: it is
# only ever called with `host = "data.4tu.nl"` via researchdata4tu_*()'s
# withr::local_options() override of figshare_pat()'s own option (or, for a
# plain file URL outside that call chain, .auth_for_url() in
# repo-download.R looks up .researchdata4tu_pat() directly instead of
# calling this function at all) -- `host` is accepted here only so callers
# in archive-figshare.R and .figshare_info() have one consistent signature
# to call regardless of which host they are querying.
.figshare_headers <- function(req, host = "api.figshare.com") {
  req <- req |> httr2::req_headers(`User-Agent` = "metacheck")
  pat <- tryCatch(figshare_pat(), error = \(e) "")
  if (nzchar(pat %||% "")) {
    req <- req |> httr2::req_headers(Authorization = sprintf("token %s", pat))
  }
  req
}

#' Set or get a Figshare API token
#'
#' Figshare issues personal access tokens from account settings
#' (https://figshare.com/account/applications). A token is optional for
#' reading public articles and is used here only to read private ones (it
#' does not raise any request limit: Figshare documents no automatic rate
#' limiting and asks for at most 1 request per second either way), unlike
#' Dataverse where a token is per-installation.
#'
#' Store it as the `FIGSHARE_PAT` environment variable so it is read every
#' time R starts.
#'
#' @param pat the token to set, or NULL to get the current token
#'
#' @returns the current token (character; `""` when none is set)
#' @export
#'
#' @examples
#' figshare_pat() # returns "" unless a token is set
figshare_pat <- function(pat = NULL) {
  .figshare_pat(pat)
}

.figshare_pat <- function(pat = NULL) {
  opt <- "metacheck.figshare.pat"
  env <- "FIGSHARE_PAT"

  if (is.null(pat)) {
    return(getOption(opt) %||% Sys.getenv(env))
  }
  if (!is.character(pat) || length(pat) != 1 || is.na(pat)) {
    stop("Set figshare_pat with a single string containing your Figshare token",
         call. = FALSE)
  }
  args <- list(pat)
  names(args) <- opt
  do.call(options, args)
  invisible(pat)
}

#' Download all files from a Figshare article
#'
#' Creates a directory for the article and downloads all of its files.
#' Returns (invisibly) a data frame with file info.
#'
#' Files are downloaded one by one, each from its own `download_url`. Figshare
#' does document a whole-article zip (`GET /v2/articles/{id}/download`, which
#' redirects to `ndownloader.figshare.com/articles/<id>/versions/<v>` and
#' serves `application/zip` with a `Content-Length`, verified 2026-10-13), but
#' it is not used here: it always contains every file, so it cannot honour the
#' size limits below, and how it lays out files kept in folders was not
#' verified. Files in folders (Figshare's `folder_structure`) are saved under
#' those folders. A `.zip` already present in the article is handled the same
#' way `dataverse_file_download()` handles one: fetched whole and left as a
#' zip unless `unzip_types` asks for only specific members out of it.
#'
#' You can limit downloads to only files under a specific size (defaults to
#' 100 MB) and to a maximum download size (defaults to 500 MB): the smallest
#' files are kept while they fit and the rest omitted, as in
#' [download_repo_files()]. Omitted files will be listed as messages in
#' verbose mode, and included in the returned data frame with the `downloaded`
#' column value set to FALSE.
#'
#' @param figshare_id a Figshare article ID, URL, or DOI
#' @param download_to path to download to; there is no default, because CRAN does not allow writing into the
#'   working directory unless you ask for it
#' @param max_file_size maximum file size to download (in MB) - set to NULL or
#'   Inf for no restrictions
#' @param max_download_size maximum total size to download - set to NULL or
#'   Inf for no restrictions
#' @param unzip_types file categories to extract from `.zip` files in the
#'   article rather than downloading the zip whole, named as
#'   [data_classify_files()] names them: `"data"`, `"code"`, `"materials"`,
#'   `"documentation"`, `"output"`, `"unknown"`. More than one may be given.
#'   `NULL` (the default) downloads zips whole and leaves them zipped, as
#'   before. `max_file_size` applies to each extracted member rather than to
#'   the archive.
#' @param host the Figshare-compatible API host to query. Default
#'   `"api.figshare.com"`; [researchdata4tu_file_download()] calls this with
#'   `"data.4tu.nl"` instead (see the note at the top of this file).
#' @param pb a progress bar passed from another function
#'
#' @returns data frame of file info. When members are extracted from a zip, its
#'   row reports the zip with `extracted` giving the number of members written;
#'   `size_on_disk` and `checksum_ok` are then `NA`, because what is on disk is
#'   the members rather than the archive Figshare published a size and MD5 for.
#' @export
#'
#' @examples
#' \donttest{
#' if (online("api.figshare.com")) {
#'   dl <- figshare_file_download("18093368",
#'                                download_to = file.path(tempdir(), "figshare"),
#'                                max_download_size = 10)
#' }
#' }
figshare_file_download <- function(figshare_id,
                                   download_to,
                                   max_file_size = 100,
                                   max_download_size = 500,
                                   unzip_types = NULL,
                                   host = "api.figshare.com",
                                   pb = NULL) {
  # 4TU.ResearchData's API takes a record's uuid as its id, but
  # .figshare_id() drops a uuid, so an article known only by its uuid was
  # not downloaded (U41)
  given <- as.character(figshare_id)
  figshare_id <- .figshare_id(given)
  if (identical(host, "data.4tu.nl")) {
    is_uuid <- grepl("^[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}$",
                     given, ignore.case = TRUE)
    figshare_id[is_uuid] <- given[is_uuid]
  }
  figshare_id <- figshare_id |>
    stats::na.omit() |>
    unique()
  if (length(figshare_id) == 0) return(NULL)

  if (is.null(pb)) {
    pb <- pb(NA, "(:spin) :what")
    pb$tick(0, list(what = "Figshare File Download"))
    on.exit(pb$terminate())
  }

  # --- iterate over multiple articles ----
  if (length(figshare_id) > 1) {
    paste0(
      "Starting downloads for ", length(figshare_id), " Figshare article",
      ifelse(length(figshare_id) == 1, "", "s"), "...\n"
    ) |>
      list(what = _) |>
      pb$tick(0, tokens = _)

    dl_list <- lapply(figshare_id, function(x) {
      tryCatch(
        figshare_file_download(
          x,
          download_to = download_to,
          max_file_size = max_file_size,
          max_download_size = max_download_size,
          unzip_types = unzip_types,
          host = host,
          pb = pb
        ),
        error = function(e) {
          warning(x, " resulted in an error:\n  ", conditionMessage(e), "\n")
          return(NULL)
        }
      )
    })

    dl_list <- dl_list[!vapply(dl_list, is.null, logical(1))]
    if (length(dl_list) == 0) return(NULL)

    dl <- dplyr::bind_rows(dl_list)
    paste0(
      "...Completed downloads for ", length(figshare_id), " Figshare article",
      ifelse(length(figshare_id) == 1, "", "s")
    ) |>
      list(what = _) |>
      pb$tick(0, tokens = _)
    return(dl)
  }

  # --- retrieve article contents ----
  paste0("Starting retrieval for Figshare article ", figshare_id) |>
    list(what = _) |>
    pb$tick(0, tokens = _)
  contents <- suppressMessages(.figshare_info(figshare_id, host = host, pb = pb))

  files_list <- list()
  if ("files" %in% names(contents) && nrow(contents) > 0) {
    files_list <- contents$files[[1]]
  }

  if (is.null(files_list) || length(files_list) == 0) {
    paste0("- ", figshare_id, " contained no files") |>
      list(what = _) |>
      pb$tick(0, tokens = _)
    return(NULL)
  }

  # Build a flat table from entries (verified live field names: id, name,
  # size, computed_md5, download_url -- see .figshare_info()).
  # %empty_or% (not %||%) because a field can come back as a length-zero
  # value rather than NULL; %||% letting that through would break
  # dplyr::tibble()'s recycling with a "must be size 1, not 0" error.
  rows <- lapply(files_list, function(x) {
    dplyr::tibble(
      id       = as.character(x$id %empty_or% NA_character_),
      key      = x$name %empty_or% NA_character_,
      size     = as.numeric(x$size %empty_or% NA_real_),
      checksum = x$computed_md5 %empty_or% NA_character_,
      self     = x$download_url %empty_or% NA_character_,
      # folder-qualified path from the article's folder_structure (see
      # .figshare_info()); the bare name for a top-level file, or for an
      # entry cached before `path` existed.
      rel      = x$path %empty_or% x$name %empty_or% NA_character_
    )
  })

  files <- dplyr::bind_rows(rows)
  if (nrow(files) == 0) {
    message("- ", figshare_id, " contained no files")
    return(NULL)
  }

  # A zip we were asked to look inside is exempt from the size caps below, for
  # the same reason zenodo_file_download() exempts it: the caps measure the
  # file Figshare would send, and for these we have decided not to transfer
  # that -- only selected members are fetched, each capped individually by
  # `max_file_size` at extraction time.
  unzippable <- rep(FALSE, nrow(files))
  if (!is.null(unzip_types) && length(unzip_types) > 0)
    unzippable <- .is_zip(files$key) & !is.na(files$self) & nzchar(files$self %||% "")

  # --- size filters (MB) ----
  # Omitted files stay in the table with downloaded = FALSE, as documented;
  # they were dropped from it (U36).
  omit <- .omit_for_size(files$size, files$key, unzippable,
                         max_file_size, max_download_size, pb)

  if (all(omit)) {
    paste0("- All files omitted due to size constraints") |>
      list(what = _) |>
      pb$tick(0, tokens = _)
    return(invisible(.all_omitted_table(files, list(figshare_id = as.character(figshare_id)))))
  }

  # --- target directory (avoid overwrite) ----
  download_to <- normalizePath(download_to, winslash = "/", mustWork = FALSE)
  folder_name <- paste0("figshare_", figshare_id)
  if (dir.exists(download_to)) {
    download_to <- file.path(download_to, folder_name)
  }
  # the base name is kept as it is: stripping "_<digits>" on each pass also
  # stripped the deposit id of "figshare_<id>", so the next download went to
  # "figshare_1" instead of "figshare_<id>_1" (U37)
  i <- 0L
  base <- download_to
  while (dir.exists(download_to)) {
    i <- i + 1L
    download_to <- paste0(base, "_", i)
  }
  dir.create(download_to, showWarnings = FALSE, recursive = FALSE)
  paste0("- Created directory ", download_to) |>
    list(what = _) |>
    pb$tick(0, tokens = _)

  # --- download into temp, then copy to target ----
  temppath <- tempfile()
  on.exit(unlink(temppath, recursive = TRUE), add = TRUE)
  dir.create(temppath)

  n <- nrow(files)
  files$downloaded <- FALSE
  files$extracted <- NA_integer_
  failed <- data.frame(key = character(0), member = character(0),
                       error = character(0), stringsAsFactors = FALSE)

  for (i in seq_len(n)) {
    if (omit[i]) next   # left out for its size (U36)
    # --- selected members out of a zip, instead of the whole zip ----
    if (unzippable[i]) {
      paste0("Reading zip contents of ", files$key[[i]]) |>
        list(what = _) |>
        pb$tick(0, tokens = _)
      got <- tryCatch(
        .figshare_zip_members(files$self[[i]], dest = download_to,
                              keep_types = unzip_types,
                              max_file_size = max_file_size,
                              size = files$size[[i]]),
        error = \(e) NULL)
      if (!is.null(got)) {
        files$extracted[i] <- sum(got$ok %in% TRUE)
        files$downloaded[i] <- TRUE
        paste0("- extracted ", files$extracted[i], " file",
               plural(files$extracted[i]), " from ", files$key[[i]]) |>
          list(what = _) |>
          pb$tick(0, tokens = _)
        # A member that failed to extract left a row with ok == FALSE; report
        # what actually went wrong instead of only counting successes, so a
        # transient failure worth retrying can be told apart from one that
        # will not resolve on its own (#429).
        bad <- got[!(got$ok %in% TRUE), , drop = FALSE]
        if (nrow(bad) > 0) {
          failed <- rbind(failed, data.frame(
            key = files$key[[i]], member = bad$name, error = bad$error,
            stringsAsFactors = FALSE))
          for (j in seq_len(nrow(bad)))
            paste0("  - failed to extract ", bad$name[j], ": ", bad$error[j]) |>
              list(what = _) |>
              pb$tick(0, tokens = _)
        }
        next
      }
      paste0("- could not read ", files$key[[i]],
             " without downloading it; fetching the whole archive") |>
        list(what = _) |>
        pb$tick(0, tokens = _)
    }

    ok <- FALSE
    if (!is.na(files$self[[i]]) && nzchar(files$self[[i]])) {
      target_path <- file.path(temppath, files$id[[i]])
      resp <- tryCatch(
        {
          httr2::request(files$self[[i]]) |>
            .figshare_headers() |>
            httr2::req_timeout(600) |>
            httr2::req_error(is_error = \(resp) FALSE) |>
            httr2::req_perform()
        },
        error = \(e) NULL
      )
      if (!is.null(resp) && httr2::resp_status(resp) == 200) {
        writeBin(.resp_bytes(resp), target_path)
        ok <- TRUE
      }
    }
    files$downloaded[i] <- isTRUE(ok)
    paste0("Downloading file ", i, " of ", n) |>
      list(what = _) |>
      pb$tick(0, tokens = _)
  }

  # copy to flat target directory using original filename if available
  files$path <- NA_character_
  for (i in seq_len(nrow(files))) {
    if (!is.na(files$extracted[i])) next
    if (isTRUE(files$downloaded[i])) {
      from <- file.path(temppath, files$id[[i]])
      # Saved under its folder inside the article (files$rel), so the
      # article's own layout is kept and same-named files in different
      # folders no longer overwrite each other.
      fname <- if (!is.na(files$rel[[i]]) && nzchar(files$rel[[i]])) {
        files$rel[[i]]
      } else if (!is.na(files$key[[i]]) && nzchar(files$key[[i]])) {
        files$key[[i]]
      } else {
        files$id[[i]]
      }
      to <- file.path(download_to, fname)
      dir.create(dirname(to), showWarnings = FALSE, recursive = TRUE)
      file.copy(from, to, overwrite = TRUE)
      files$path[[i]] <- fname
    }
  }

  # --- verify what actually reached the disk ----
  files <- .figshare_verify_downloads(files, download_to)

  n_missing <- sum(!files$downloaded & !omit)   # omitted files were never meant to arrive
  if (n_missing > 0) {
    worst <- files[!files$downloaded & !omit, ]
    warning(sprintf(
      "%d of %d file%s from Figshare article %s did not arrive intact (e.g. %s). The returned table marks %s downloaded = FALSE. Run again to retry.",
      n_missing, nrow(files), plural(nrow(files)), figshare_id,
      paste(utils::head(worst$key, 3), collapse = ", "),
      if (n_missing == 1) "it" else "them"), call. = FALSE)
  }

  # --- return table ----
  files$folder <- basename(download_to)
  files$figshare_id <- as.character(figshare_id)
  files <- files[, c("folder", "figshare_id", "id", "key", "path", "size",
                     "size_on_disk", "checksum", "checksum_ok", "self",
                     "downloaded", "extracted")]
  attr(files, "failed") <- failed

  invisible(files)
}

#' Fetch selected files out of a .zip in a Figshare article without downloading it
#'
#' A zip published on Figshare is often mostly material a reader does not
#' need: stimuli, images, or videos alongside the few data files. Figshare
#' serves its per-file download URLs with byte-range support and every member
#' of a zip is compressed on its own, so individual members can be pulled out
#' of the archive while the rest is never transferred (see
#' `.zip_member_fetch()`, shared with the identical Zenodo/Dataverse path).
#'
#' @param url the file's `download_url`
#' @param dest directory to write the extracted members into
#' @param keep_types file categories worth extracting, as
#'   [data_classify_files()] names them; the default keeps data and
#'   documentation and skips materials, matching [zip_decision()]
#' @param max_file_size largest member to extract (in MB), applied per member
#'   exactly as the article-level cap is applied per file
#' @param size the zip's size in bytes as the article lists it, or `NULL`.
#'   Passed on to [zip_peek()], which otherwise sends a `HEAD` request to learn
#'   it -- and a Figshare `download_url` redirects to a signed Amazon S3
#'   address that answers `HEAD` with 403 (verified 2026-10-13 on file
#'   51618395), so without the size every peek began with a request that
#'   could only fail.
#'
#' @returns a data frame with one row per extracted member (`name`, `path`,
#'   `size`, `ok`), or `NULL` when the archive could not be listed and the
#'   caller should download it whole instead
#' @keywords internal
.figshare_zip_members <- function(url, dest,
                                  keep_types = c("data", "documentation"),
                                  max_file_size = 100, size = NULL) {
  listing <- tryCatch(zip_peek(url, size = size), error = \(e) NULL)
  if (is.null(listing) || nrow(listing) == 0) return(NULL)

  types <- data_classify_files(basename(listing$name))
  keep <- types %in% keep_types

  if (!is.null(max_file_size) && is.finite(max_file_size) && max_file_size > 0)
    keep <- keep & !is.na(listing$size) &
      listing$size <= max_file_size * 1024 * 1024

  if (!any(keep)) return(listing[0, c("name", "size"), drop = FALSE])

  .zip_fetch_members(url, names = listing$name[keep], dest = dest)
}

#' Check downloaded Figshare files against the file system
#'
#' Mirrors [`.zenodo_verify_downloads()`]/[`.dataverse_verify_downloads()`]:
#' confirms every file the download planned to save is present, is the size
#' Figshare reported, and (when Figshare published a computed_md5) matches
#' the checksum.
#'
#' A row whose `extracted` count is set is exempt from both checks, for the
#' same reason as the Zenodo/Dataverse case: Figshare's size and checksum
#' describe the zip as published, and that zip was deliberately never
#' downloaded -- only chosen members were, each verified against the CRC32 in
#' the archive's own central directory as it is extracted.
#'
#' @param files the file table being built, with `path`, `size`, `checksum`,
#'   and `downloaded` columns, and optionally `extracted`
#' @param download_to the folder the article was saved in
#'
#' @returns `files` with `downloaded` corrected against the file system, plus
#'   `size_on_disk` and `checksum_ok` columns
#' @keywords internal
.figshare_verify_downloads <- function(files, download_to) {
  if (is.null(files) || nrow(files) == 0) return(files)

  unzipped <- if ("extracted" %in% names(files)) !is.na(files$extracted)
              else rep(FALSE, nrow(files))

  files$size_on_disk <- NA_real_
  files$checksum_ok <- NA

  if (!"path" %in% names(files)) {
    files$downloaded <- FALSE
    return(files)
  }

  has_path <- !is.na(files$path)
  full <- rep(NA_character_, nrow(files))
  full[has_path] <- file.path(download_to, files$path[has_path])

  on_disk <- rep(FALSE, nrow(files))
  on_disk[has_path] <- file.exists(full[has_path]) & !dir.exists(full[has_path])
  files$size_on_disk[on_disk] <- file.size(full[on_disk])

  ok <- on_disk & !is.na(files$size_on_disk)

  expected <- suppressWarnings(as.numeric(files$size %||% rep(NA_real_, nrow(files))))
  ok <- ok & (is.na(expected) | files$size_on_disk == expected) %in% TRUE

  # Figshare's computed_md5 is always MD5 (unlike Dataverse, which may publish
  # SHA-1 instead), so no type check is needed before hashing.
  to_hash <- which(ok & !is.na(files$checksum) &
                     grepl("^[0-9a-f]{32}$", files$checksum, ignore.case = TRUE))
  for (i in to_hash) {
    got <- tryCatch(unname(tools::md5sum(full[[i]])), error = \(e) NA_character_)
    files$checksum_ok[[i]] <- identical(tolower(got), tolower(files$checksum[[i]]))
  }
  ok <- ok & !(files$checksum_ok %in% FALSE)

  files$downloaded <- ok & files$downloaded %in% TRUE

  if (any(unzipped)) files$downloaded[unzipped] <- TRUE
  files
}
