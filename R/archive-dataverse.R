# Dataverse (https://dataverse.org) is open-source repository software, not a
# single host: hundreds of independent installations run it, each on its own
# domain (Harvard Dataverse at dataverse.harvard.edu, the demo/test instance at
# demo.dataverse.org, DataverseNL, institutional installs at universities...).
# Unlike Zenodo or the OSF, there is no single hostname or DOI prefix that
# reliably marks a link as Dataverse -- a bare "10.7910/DVN/..." DOI, for
# example, is Harvard's prefix but is not guaranteed to belong to Dataverse
# specifically. So detection here matches a maintained list of known Dataverse
# hosts (see .dataverse_hosts()) rather than a DOI pattern, mirroring how
# researchbox_links() and psycharchives_links() key off their own host(s).
#
# Checked against the psychsci corpus (2026-08-14, 13 real hyperlinks across 3
# hosts: dataverse.harvard.edu x10, dataverse.nl x1, dataverse.unc.edu x1, no
# bare-DOI mentions at all) -- every real citation carried the hostname, which
# is what makes a host list viable rather than a DOI-prefix guess.
#
# Every installation exposes the same Dataverse REST API
# (https://guides.dataverse.org/en/latest/api/), so once a host is recognised,
# every function below (info, file listing, download) works identically
# regardless of which installation the link points at.

# Known Dataverse installations. Extend this list as more are found in real
# papers; an installation not on this list is simply never recognised as
# Dataverse (its links fall through unclassified, the same as any other
# unrecognised URL -- there is no false-positive risk from under-listing, only
# a missed repository).
#
# The European block below (2026-08-16) and the Africa/Asia/North America/
# South America block further down (2026-09-11) were both sourced from the
# crowdsourced IQSS/dataverse-installations list
# (github.com/IQSS/dataverse-installations, data/data.json) and individually
# verified live against each host's own GET /api/info/version -- the endpoint
# every real Dataverse installation answers -- rather than trusted as listed.
# That list is not fully reliable: it wrongly includes
# reshare.ukdataservice.ac.uk (confirmed live to be EPrints, not Dataverse:
# /api/info/version returns 404, and see archive-reshare.R) and zenodo.org
# (not Dataverse at all). Hosts that failed verification (DNS did not
# resolve, or answered 404) were left OUT rather than added on the list's
# word alone: snd.gu.se (Sweden; SND appears to have moved to
# researchdata.se), dataverse.nioz.nl, datashare.ed.ac.uk, and roughly a
# dozen .de/.ie/.uk/.bg/.ch hosts that no longer resolve (dataverse.tcd.ie,
# dataverse.uni-koeln.de, dataverse.uni-mannheim.de, dataverse.ul.ie,
# rdmc.manchester.ac.uk, dataverse.swansea.ac.uk, dataverse.tind.io,
# data.unece.org, dataverse.mpi-sws.org, keen.zih.tu-dresden.de,
# dataverse.uni-sofia.bg) -- these may simply be stale list entries, or may
# be back up later; re-check before adding.
#
# The 2026-09-11 pass checked every host in the registry not already on this
# list (101 candidates) and kept only the 71 that answered /api/info/version
# with a real version number. 30 more failed live (mostly a WAF blocking the
# request with 403, a redirect to a login page, or DNS/connection failures)
# and were left out for the same reason as the ones above -- a failure here
# does not mean the installation is fake, only that this check could not
# confirm it right now: dataverse.tdl.org, archive.data.jhu.edu,
# dataverse.ada.edu.au, dataspace.ust.hk, dvn.fudan.edu.cn,
# dataverse.nioz.nl, dataverse.acg.maine.edu/dvn, datahub.polen.fccn.pt,
# research-data.urosario.edu.co, dataverse.unr.edu.ar, opendata.pku.edu.cn,
# data.scielo.org, and about a dozen more that timed out entirely rather than
# answering; re-check before adding.
.dataverse_hosts <- function() {
  c(
    "dataverse.harvard.edu",   # Harvard Dataverse, the flagship instance
    "demo.dataverse.org",      # Dataverse demo/test instance
    "dataverse.nl",            # DataverseNL
    "dataverse.unc.edu",       # UNC Dataverse
    "abacus.library.ubc.ca",   # Abacus (UBC)
    "borealisdata.ca",         # Borealis (Canadian national repository)
    "dataverse.icrisat.org",
    "data.aussda.at",          # AUSSDA (Austria)
    "darus.uni-stuttgart.de",  # DaRUS (U. Stuttgart)
    "dataverse.lib.virginia.edu",

    # -- Europe, verified live 2026-08-16 (see note above) --
    "dataverse.adp.fdv.uni-lj.si",       # ADP, Slovenian Social Science Data Archives
    "bonndata.uni-bonn.de",              # bonndata (U. Bonn, Germany)
    "dataverse.bsc.es",                  # BSC Dataverse (Spain)
    "dataverse.cirad.fr",                # CIRAD Dataverse (France)
    "data.crossda.hr",                   # CROSSDA (Croatia)
    "archivdv.soc.cas.cz",               # CSDA Dataverse (Czechia)
    "dare.uol.de",                       # dare (Germany)
    "dataverse.ird.fr",                  # Data Suds (France)
    "data.sciencespo.fr",                # data.sciencespo (France)
    "datadoi.ee",                        # DATADOI (Estonia)
    "edatos.consorciomadrono.es",        # Dataverse e-cienciaDatos (Spain)
    "dv.dataverse.lv",                   # DataverseLV (Latvia)
    "dataverse.no",                      # DataverseNO (Norway)
    "dataverse.rhi.hi.is",               # DATICE (Iceland)
    "dataverse.deic.dk",                 # DeiC Dataverse (Denmark)
    "edmond.mpdl.mpg.de",                # Edmond, Max Planck Digital Library (Germany)
    "health-study-hub.de",               # Health Study Hub (Germany)
    "heidata.uni-heidelberg.de",         # HeiDATA (U. Heidelberg, Germany)
    "dataverse.iza.org",                 # IDSC Dataverse, IZA (Germany)
    "datasets.iisg.amsterdam",           # IISH Dataverse (Netherlands)
    "dataverse.pushdom.ru",              # Institute of Russian Literature Dataverse (Russia)
    "data.fdz.ioer.de",                  # ioerDATA (Germany)
    "dataverse.ipgp.fr",                 # IPGP Research Collection (France)
    "issda.ucd.ie",                      # ISSDA Dataverse (Ireland)
    "dataverse.iit.it",                  # Italian Institute of Technology (Italy)
    "data.fz-juelich.de",                # Jülich DATA (Germany)
    "rdr.kuleuven.be",                   # KU Leuven RDR (Belgium)
    "lida.dataverse.lt",                 # LiDA, Lithuanian Data Archive
    "lore.list.lu",                      # LORE, LIST Open Repository (Luxembourg)
    "portal.odissei.nl",                 # ODISSEI Portal (Netherlands)
    "dataverse.uclouvain.be",            # Open Data @ UCLouvain (Belgium)
    "dataverse.openforestdata.pl",       # Open Forest Data (Poland)
    "osnadata.ub.uni-osnabrueck.de",     # osnaData (Germany)
    "entrepot.recherche.data.gouv.fr",   # Recherche Data Gouv (France, national repository)
    "repod.icm.edu.pl",                  # RepOD (Poland)
    "dataverse.rsu.lv",                  # RSU Dataverse (Latvia)
    "archaeology.datastations.nl",       # DANS Data Station Archaeology (Netherlands)
    "lifesciences.datastations.nl",      # DANS Data Station Life Sciences (Netherlands)
    "phys-techsciences.datastations.nl", # DANS Data Station Physical/Technical Sciences (Netherlands)
    "ssh.datastations.nl",               # DANS Data Station Social Sciences and Humanities (Netherlands)

    # -- Africa, Asia, North America, South America, verified live
    # 2026-09-11 (see note above) --
    # -- Africa --
    "dataverse.bhp.org.bw",                   # Botswana Harvard Data (Botswana)
    "data.worldagroforestry.org",             # World Agroforestry - Research Data Repository (Kenya)
    # -- Asia --
    "researchdata.cuhk.edu.hk",               # CUHK Research Data Repository (Hong Kong)
    "researchdata.lib.polyu.edu.hk",          # PolyU Research Data Repository (Hong Kong)
    "data.brin.go.id",                        # BRIN Dataverse (Indonesia)
    "data.cifor.org",                         # CIFOR (Indonesia)
    "dataverse.theacss.org",                  # ACSS Dataverse (Lebanon)
    "data.mel.cgiar.org",                     # MELDATA (Lebanon)
    "researchdata.nie.edu.sg",                # NIE Data Repository (Singapore)
    "dataverse.lib.nycu.edu.tw",              # NYCU Dataverse (Taiwan)
    # -- Europe (additional, outside the 2026-08-16 pass above) --
    "www.sodha.be",                           # SODHA (Belgium)
    "dataverse.uliege.be",                    # ULiège Open Data Repository (Belgium)
    "data.goettingen-research-online.de",     # Göttingen Research Online (Germany)
    "infraverse.zih.tu-dresden.de",           # KEEN Data Management Platform (Germany)
    "planetary-data-portal.org",              # TRR170-DB (Germany)
    "data.tu-dortmund.de",                    # TUDOdata (Germany)
    "datarepository.unive.it",                # Università Ca' Foscari Venezia Datarepository (Italy)
    "dataverse.unimi.it",                     # Università degli Studi di Milano (Italy)
    "danebadawcze.uw.edu.pl",                 # Dane Badawcze UW (Poland)
    "uken.rodbuk.pl",                         # RODBUK UKEN (Poland)
    "rodbuk.pl",                              # RODBUK (Poland)
    "agh.rodbuk.pl",                          # RODBUK AGH (Poland)
    "pk.rodbuk.pl",                           # RODBUK PK (Poland)
    "uek.rodbuk.pl",                          # RODBUK UEK (Poland)
    "uj.rodbuk.pl",                           # RODBUK UJ (Poland)
    "sano.rodbuk.pl",                         # Sano (Poland)
    "ifj.rodbuk.pl",                          # Henryk Niewodniczański Institute of Nuclear Physics PAS (Poland)
    "akf.rodbuk.pl",                          # University of Physical Culture in Krakow (Poland)
    "uwr.rodbuk.pl",                          # University of Wroclaw (Poland)
    "dataportal.ing.pan.pl",                  # Institute of Geophysics, Polish Academy of Sciences (Poland)
    "dataverse.csuc.cat",                     # CORA. Research Data Repository (RDR) (Spain)
    "opendata.nas.gov.ua",                    # DataverseUA (Ukraine)
    # -- North America --
    "dataverse.lib.unb.ca",                   # UNB Libraries Dataverse (Canada)
    "dataverse.tec.ac.cr",                    # Repositorio TECdatos (Costa Rica)
    "data.cimmyt.org",                        # CIMMYT Research Data (Mexico)
    "datahub.tec.mx",                         # Tecnológico de Monterrey Data Hub (Mexico)
    "dataverse.asu.edu",                      # ASU Library Research Data Repository (USA)
    "dataverse.dartmouth.edu",                # Dartmouth Dataverse (USA)
    "dataverse.fiu.edu",                      # Florida International University Research Data Portal (USA)
    "dataverse.orc.gmu.edu",                  # George Mason University Dataverse (USA)
    "dataverse.jpl.nasa.gov",                 # JPL Open Repository (USA)
    "dataverse.whoi.edu",                     # MBLWHOI Library Dataverse (USA)
    "data.qdr.syr.edu",                       # QDR Main Collection (USA)
    "datasets.lib.berkeley.edu",              # UC Berkeley Library Dataverse (USA)
    "dataverse.ucla.edu",                     # UCLA Dataverse (USA)
    "dataverse.udel.edu",                     # UD Dataverse (USA)
    "dataverse.carc.usc.edu",                 # USC Dataverse (USA)
    "dataverse.vtti.vt.edu",                  # VTTI (USA)
    "dataverse.arcc.uwyo.edu",                # Wyoming Data Repository (USA)
    "dataverse.yale.edu",                     # Yale Dataverse (USA)
    # -- South America --
    "datos.unlp.edu.ar",                      # U. Nacional de La Plata data repository (Argentina)
    "arcadados.fiocruz.br",                   # Arca Dados (Brazil)
    "dataverse.cidacs.org",                   # CIDACS (Brazil)
    "dataverse.cbpf.br",                      # Centro Brasileiro de Pesquisas Físicas (Brazil)
    "dataverse.ideal.ufpb.br",                # DataPB (Brazil)
    "domusdados.unifesp.br",                  # Domus Dados (Brazil)
    "dataverse.fgv.br",                       # FGV Dataverse (Brazil)
    "repositoriopesquisas.ibict.br",          # IBICT (Brazil)
    "repositorio.soildata.mapbiomas.org",     # Repositório SoilData (Brazil)
    "datospararesiliencia.cl",                # Datos para Resiliencia (Chile)
    "datos.usach.cl",                         # Repositorio de Datos de Investigación USACH (Chile)
    "datos.uchile.cl",                        # U. de Chile research data repository (Chile)
    "datav.udec.cl",                          # U. de Concepción research data repository (Chile)
    "opendata.cesa.edu.co",                   # CESA data repository (Colombia)
    "investigacionartes.mincultura.gov.co",   # Ministerio de las Culturas, las Artes y los Saberes (Colombia)
    "papyrus-datos.co",                       # PAPYRUS (Colombia)
    "datosinvestigacion.udistrital.edu.co",   # U. Distrital Francisco José de Caldas (Colombia)
    "indata.cedia.edu.ec",                    # Indata (Ecuador)
    "data.cipotato.org",                      # International Potato Center (Peru)
    "datos.pucp.edu.pe",                      # Pontificia U. Católica del Perú (Peru)
    "redata.anii.org.uy"                      # Redata (Uruguay)

    # researchdata.se (SND, Sweden) NOT added here (issue #461): every
    # /api/info/version path tried live 2026-10-05 (bare domain, /sv
    # locale prefix, snd.se) 404s or fails to resolve, and the bare domain's
    # own robots.txt looks like a generic Drupal portal, not a Dataverse
    # installation -- could not reproduce the issue's live confirmation from
    # here; re-check before adding.
  ) |>
    # and the hosts the repository survey found (#636; R/repo-tables.R)
    c(.dataverse_hosts_survey())
}

# Regex fragment matching any known host, for use inside a larger pattern.
.dataverse_host_regex <- function() {
  paste(gsub("\\.", "\\\\.", .dataverse_hosts()), collapse = "|")
}

# A bare DOI with no host domain anywhere in its URL (e.g.
# "https://doi.org/10.18167/DVN1/T0DMFJ" for CIRAD Dataverse, with no
# "dataverse.cirad.fr" string to match .dataverse_host_regex()) is invisible
# to dataverse_links() even when the host itself is already a recognised
# installation -- confirmed live against a real paper's Data Availability
# Statement. Unlike Dryad (a single host, so any of its DOI prefixes
# unambiguously means Dryad), the file header above explains why Dataverse
# detection deliberately does NOT key off a bare DOI prefix in general:
# hundreds of independent installations means a bare prefix is not
# guaranteed to belong to Dataverse specifically. This resolves that
# ambiguity the same way -- not with a wildcard, but with an explicit,
# per-HOST allowlist: each prefix below was individually confirmed
# (2026-09-19) via DataCite's own DOI index (a `url:*host*` search finding
# real DOIs whose landing page resolves to that exact, already-known-
# Dataverse host) to genuinely belong to that specific installation, so a
# bare DOI under one of these prefixes can be resolved to its host with the
# same confidence as a URL that carried the hostname explicitly. 87 of the
# 121 known hosts were confirmably resolved this way; a host absent here
# is simply not yet mapped, not assumed to have no DOI prefix at all.
#
# A few prefixes are shared across multiple related hosts (a consortium
# DataCite account -- rodbuk.pl's Polish university family, DANS's
# datastations.nl portal family): kept attached to every host DataCite
# confirms it actually serving DOIs under, since dataverse_host feeds
# directly into the live API call URL and picking the wrong one of several
# genuinely-plausible hosts would break retrieval, not just misattribute a
# citation.
#
# Re-derived 2026-09-19 (see NEWS.md): the original version of this table
# was built by sampling only the first 25 DOIs returned per host by
# DataCite's `url:*host*` search, which badly under-counted any host with
# more real DOIs than that -- 63 of the 121 known hosts, some by orders of
# magnitude (dataverse.harvard.edu alone has 817,836 real DOIs; the sampled
# version only ever saw its dominant prefix, 10.7910, and missed the
# 10.26300 prefix entirely). This was caught when a paper citing
# 10.7939/DVN/M6Q2PE -- the University of Alberta's legacy Dataverse
# prefix, since migrated onto the shared Borealis platform at
# borealisdata.ca -- failed to resolve, even though borealisdata.ca was
# already a known host: it was mapped to only its dominant prefix
# (10.5683), not the 5 others it also genuinely serves. Every host below
# was re-queried using DataCite's facet aggregation
# (`disable-facets=false` on the `/dois` search), which returns every
# distinct DOI prefix actually in use for a query, with its real count, in
# one request -- not a sample.
#
# That facet-aggregation re-derivation still let one false entry through:
# dataverse.no's list wrongly included 10.6084 (removed 2026-09-29, issue
# #434). 10.6084 is Figshare's own globally-registered prefix (DataCite
# confirms its only client is figshare.ars, with zero DOIs registered to any
# dataverse.no client) -- the facet aggregation apparently picked it up from
# a dataverse.no-hosted record that merely REFERENCED a 10.6084 Figshare DOI
# (e.g. a related-identifier field), not one dataverse.no itself issued.
# Caught when a real citation of a Figshare collection DOI
# (10.6084/m9.figshare.c.6190228, confirmed live to redirect to
# figshare.com/collections/...) was misrouted through dataverse_links() and
# failed retrieval against dataverse.no, even though figshare_links() also
# matched the same DOI correctly on its own.
.dataverse_doi_prefix_hosts <- function() {
  x <- list(
    "agh.rodbuk.pl" = "10.58032",
    "akf.rodbuk.pl" = "10.58145",
    "arcadados.fiocruz.br" = "10.35078",
    "archaeology.datastations.nl" = "10.17026",
    "phys-techsciences.datastations.nl" = "10.17026", # shared with the 3 other DANS Data Stations -- see .dataverse_host_from_doi()
    "archivdv.soc.cas.cz" = "10.14473",
    "borealisdata.ca" = c("10.14285", "10.23685", "10.34990", "10.5203", "10.5683", "10.7939"),
    "danebadawcze.uw.edu.pl" = "10.58132",
    "dare.uol.de" = "10.57782",
    "data.aussda.at" = "10.11587",
    "data.cimmyt.org" = "10.71682",
    "data.cipotato.org" = "10.21223",
    "data.crossda.hr" = "10.23669",
    "data.fdz.ioer.de" = "10.71830",
    "data.qdr.syr.edu" = "10.5064",
    "data.sciencespo.fr" = "10.21410",
    "data.worldagroforestry.org" = "10.34725",
    "datadoi.ee" = c("10.15155", "10.23659", "10.23673"),
    "datahub.tec.mx" = "10.57687",
    "dataportal.ing.pan.pl" = "10.60871",
    "datarepository.unive.it" = "10.71731",
    "datasets.lib.berkeley.edu" = "10.60503",
    "datav.udec.cl" = "10.48665",
    "dataverse.arcc.uwyo.edu" = "10.15786",
    "dataverse.asu.edu" = "10.48349",
    "dataverse.bsc.es" = "10.82201",
    "dataverse.carc.usc.edu" = "10.34728",
    "dataverse.cidacs.org" = "10.57833",
    "dataverse.cirad.fr" = "10.18167",
    "dataverse.csuc.cat" = "10.34810",
    "dataverse.dartmouth.edu" = "10.21989",
    "dataverse.deic.dk" = "10.60612",
    "dataverse.fiu.edu" = "10.34703",
    "dataverse.harvard.edu" = c("10.26300", "10.7910"),
    "dataverse.icrisat.org" = "10.21421",
    "dataverse.ideal.ufpb.br" = c("10.48472", "10.71650"),
    "dataverse.iit.it" = "10.48557",
    "dataverse.ipgp.fr" = "10.18715",
    "dataverse.ird.fr" = "10.23708",
    "dataverse.jpl.nasa.gov" = c("10.48577", "10.48588"),
    "dataverse.lib.nycu.edu.tw" = "10.57770",
    "dataverse.lib.unb.ca" = "10.25545",
    "dataverse.lib.virginia.edu" = "10.18130",
    "dataverse.nl" = "10.34894",
    "dataverse.no" = c("10.18710", "10.23642"),
    "dataverse.openforestdata.pl" = "10.48370",
    "dataverse.orc.gmu.edu" = "10.13021",
    "dataverse.rhi.hi.is" = "10.34881",
    "dataverse.rsu.lv" = "10.48510",
    "dataverse.theacss.org" = "10.25825",
    "dataverse.ucla.edu" = "10.25346",
    "dataverse.udel.edu" = "10.82252",
    "dataverse.uliege.be" = "10.58119",
    "dataverse.unc.edu" = "10.15139",
    "dataverse.unimi.it" = "10.13130",
    "dataverse.vtti.vt.edu" = "10.15787",
    "dataverse.whoi.edu" = "10.26027",
    "dataverse.yale.edu" = "10.60600",
    "datos.uchile.cl" = "10.34691",
    "datos.usach.cl" = "10.60547",
    "datospararesiliencia.cl" = "10.71578",
    "dv.dataverse.lv" = "10.71782",
    "edatos.consorciomadrono.es" = "10.21950",
    "edmond.mpdl.mpg.de" = "10.17617",
    "entrepot.recherche.data.gouv.fr" = c("10.12763", "10.15454", "10.17180", "10.57745"),
    "ifj.rodbuk.pl" = "10.48733",
    "indata.cedia.edu.ec" = "10.48661",
    "investigacionartes.mincultura.gov.co" = "10.82294",
    "issda.ucd.ie" = "10.7929",
    "lifesciences.datastations.nl" = "10.17026",
    "lore.list.lu" = "10.57828",
    "opendata.nas.gov.ua" = "10.48788",
    "pk.rodbuk.pl" = "10.58099",
    "portal.odissei.nl" = "10.57934",
    "rdr.kuleuven.be" = "10.48804",
    "redata.anii.org.uy" = "10.60895",
    "repod.icm.edu.pl" = "10.18150",
    "repositorio.soildata.mapbiomas.org" = "10.60502",
    "researchdata.cuhk.edu.hk" = "10.48668",
    "researchdata.lib.polyu.edu.hk" = "10.60933",
    "researchdata.nie.edu.sg" = "10.25340",
    "rodbuk.pl" = c("10.26106", "10.34616", "10.48733", "10.57903", "10.58032", "10.58099", "10.58116", "10.58145", "10.71580"),
    "sano.rodbuk.pl" = "10.71580",
    "ssh.datastations.nl" = "10.17026",
    "uek.rodbuk.pl" = "10.58116",
    "uj.rodbuk.pl" = c("10.26106", "10.57903"),
    "uwr.rodbuk.pl" = "10.34616",
    "www.sodha.be" = "10.34934"
  )
  # and the prefixes the repository survey found (#636; R/repo-tables.R),
  # under the hand-written entry's name when it writes the host with "www."
  s <- .dataverse_doi_prefix_hosts_survey()
  key <- sub("^www\\.", "", tolower(names(x)))
  for (h in names(s)) {
    k <- match(h, key)
    if (is.na(k)) x[[h]] <- s[[h]] else x[[k]] <- unique(c(x[[k]], s[[h]]))
  }
  x
}

# Regex fragment matching any known Dataverse DOI prefix, for use inside a
# larger pattern (mirrors .dataverse_host_regex(), one level down).
.dataverse_doi_prefix_regex <- function() {
  prefixes <- unique(unlist(.dataverse_doi_prefix_hosts()))
  paste(gsub("\\.", "\\\\.", prefixes), collapse = "|")
}

# host for a DOI whose prefix is in .dataverse_doi_prefix_hosts(), vectorised.
# Returns NA where the prefix is unrecognised. A prefix shared by more than
# one host (confirmed live 2026-09-29, issue #432: DANS operates FOUR
# separate installations -- archaeology/lifesciences/phys-techsciences/ssh
# .datastations.nl -- all under the single shared prefix 10.17026) cannot be
# resolved from the prefix alone; picking "the first listed host" for those
# was confirmed wrong for a real paper (10.17026/dans-2b8-gx7j genuinely
# lives on lifesciences.datastations.nl, not archaeology.datastations.nl,
# the first-listed host sharing that prefix). Resolved instead via
# .dataverse_resolve_doi_host(), which reads the URL the DOI is registered to
# -- the same place any human reader following the citation would land.
.dataverse_host_from_doi <- function(doi) {
  doi <- as.character(doi)
  out <- rep(NA_character_, length(doi))
  has_doi <- !is.na(doi) & nzchar(doi)
  if (!any(has_doi)) return(out)

  prefix_hosts <- .dataverse_doi_prefix_hosts()
  px <- sub("^(10\\.\\d+).*", "\\1", doi)

  # Build prefix -> hosts (plural) so a shared prefix is detected rather
  # than silently collapsed to whichever host happens to be looped first.
  prefix_to_hosts <- list()
  for (host in names(prefix_hosts)) {
    for (prefix in prefix_hosts[[host]]) {
      prefix_to_hosts[[prefix]] <- c(prefix_to_hosts[[prefix]], host)
    }
  }

  for (i in which(has_doi)) {
    candidates <- prefix_to_hosts[[px[i]]]
    if (is.null(candidates)) next
    if (length(candidates) == 1) {
      out[i] <- candidates
    } else {
      out[i] <- .dataverse_resolve_doi_host(doi[i], candidates)
    }
  }
  out
}

# Same-session memo of .dataverse_resolve_doi_host() results, keyed by the
# lower-cased DOI (DOIs are case-insensitive). The same shared-prefix DOI is
# resolved at least twice per pipeline run -- once by dataverse_links() and
# again by dataverse_info(), each through its own .dataverse_parse() call --
# and the answer cannot change within a session.
.dataverse_doi_host_cache <- new.env(parent = emptyenv())

# Resolve which of several candidate hosts a DOI actually belongs to from the
# DOI's own registered landing URL -- see .dataverse_host_from_doi()'s header
# comment. Falls back to the first candidate if the DOI cannot be looked up
# or its URL is on none of them, keeping the previous (sometimes-wrong, but
# never worse) behaviour rather than turning a resolvable citation into an
# unresolvable one.
#
# Asks the doi.org handle API (https://doi.org/api/handles/<doi>?type=URL)
# for the registered URL instead of following doi.org's redirect: the
# redirect also downloads the installation's whole landing page, which took
# ~3.8 s against ~0.35 s for the handle record (measured 2026-10-13 on DANS
# 10.17026/dans-2b8-gx7j, whose handle record names
# lifesciences.datastations.nl/citation?persistentId=...). The handle API
# answers a DOI case-insensitively and returns responseCode 100 with no
# values for a DOI that does not exist (both confirmed live 2026-10-13).
#
# The registered URL's hostname is compared EXACTLY against each candidate,
# not as a substring: the Polish RODBUK family shares prefixes between
# rodbuk.pl and its subdomains (e.g. 10.26106 is listed for both rodbuk.pl
# and uj.rodbuk.pl), and "rodbuk.pl" is a substring of every
# "<x>.rodbuk.pl" URL, so the earlier substring test returned rodbuk.pl for
# a DOI registered at uj.rodbuk.pl whenever rodbuk.pl came first in the list.
.dataverse_resolve_doi_host <- function(doi, candidates) {
  key <- tolower(doi)
  if (exists(key, envir = .dataverse_doi_host_cache, inherits = FALSE)) {
    return(get(key, envir = .dataverse_doi_host_cache, inherits = FALSE))
  }

  # NULL = the lookup itself failed (network error, unreadable reply): not
  # memoised, so a later call can try again. A readable reply -- with or
  # without a URL in it -- is a definite answer and is memoised.
  rec <- tryCatch({
    resp <- httr2::request(paste0("https://doi.org/api/handles/",
                                  utils::URLencode(doi), "?type=URL")) |>
      httr2::req_timeout(30) |>
      httr2::req_error(is_error = \(resp) FALSE) |>
      httr2::req_perform()
    httr2::resp_body_json(resp)
  }, error = \(e) NULL)

  urls <- vapply(rec$values %||% list(), \(v) {
    if (identical(v$type, "URL")) as.character(v$data$value %empty_or% NA_character_)
    else NA_character_
  }, character(1))
  urls <- urls[!is.na(urls)]
  resolved_hosts <- tolower(vapply(urls, \(u) {
    tryCatch(httr2::url_parse(u)$hostname %empty_or% NA_character_,
             error = \(e) NA_character_)
  }, character(1)))

  hit <- candidates[tolower(candidates) %in% resolved_hosts]
  host <- if (length(hit) > 0) hit[[1]] else candidates[[1]]

  if (!is.null(rec)) assign(key, host, envir = .dataverse_doi_host_cache)
  host
}

#' Find Dataverse Links in Papers
#'
#' Get all Dataverse links: real hyperlinks from the paper's own `url` table,
#' matched against a list of known Dataverse installations (see
#' [dataverse_links()]'s source for the list; Dataverse is open-source software
#' run by many independent hosts, unlike Zenodo, so there is no single hostname
#' or DOI prefix to match against everything). Same two-tier hyperlink +
#' bare-mention approach `zenodo_links()` uses, applied per known host.
#'
#' @param paper a paper object or paperlist object
#'
#' @returns a table with the Dataverse url in the first (text) column
#' @export
#'
#' @examples
#' paper <- demopaper()
#' dataverse_links(paper)
dataverse_links <- function(paper) {
  href <- text <- NULL

  found_href <- .paper_links(paper) |>
    dplyr::filter(grepl(.dataverse_host_regex(), href, ignore.case = TRUE))

  # A bare mention (no scheme, e.g. "dataverse.harvard.edu/dataset.xhtml?...")
  # the source PDF/HTML never encoded as an actual hyperlink -- the `url` table
  # only ever contains links the source document itself made clickable.
  dv_bare_regex <- paste0(
    "(?:https?://)?(?:www\\.)?(?:", .dataverse_host_regex(), ")",
    "/[A-Za-z0-9/danddoi:._?=&%-]*"
  )
  other_dv <- text_search(paper, dv_bare_regex, return = "match", perl = TRUE) |>
    dplyr::select(href = text, dplyr::any_of(c("text_id", "paper_id")))

  # A citation carrying only a bare DOI, with no host domain string anywhere
  # in the URL at all (e.g. "https://doi.org/10.18167/DVN1/T0DMFJ" for CIRAD
  # Dataverse -- confirmed live: the real paper's Data Availability Statement
  # names the DOI, never the host), is invisible to both patterns above.
  # Matched separately against .dataverse_doi_prefix_hosts()'s
  # individually-verified prefix allowlist -- see that function's own header
  # comment for why a prefix-only match is safe here despite the file
  # header's general caution against DOI-prefix detection for Dataverse.
  dv_doi_regex <- paste0(
    "(?:https?://)?(?:doi\\.org/)?(?:", .dataverse_doi_prefix_regex(), ")/[A-Za-z0-9/._-]+"
  )
  other_dv_doi <- text_search(paper, dv_doi_regex, return = "match", perl = TRUE) |>
    dplyr::select(href = text, dplyr::any_of(c("text_id", "paper_id")))

  # See osf_links() for why this normalization is needed: a real hyperlink and
  # a bare body-text mention of the same repo commonly differ only by a
  # trailing slash, and left un-normalized that turns one repo into two
  # throughout repo_check.
  links <- dplyr::bind_rows(found_href, other_dv, other_dv_doi) |>
    dplyr::mutate(href = sub("/+$", "", href)) |>
    unique()

  links$dataverse_url <- links$href
  parsed <- .dataverse_parse(links$dataverse_url)
  links$dataverse_host <- parsed$host
  links$dataverse_doi <- parsed$doi

  return(links)
}

# Parse a Dataverse URL into its host and persistentId (DOI), vectorised.
#
# Dataverse dataset pages carry the DOI as a query parameter in one of two
# forms: "?persistentId=doi:10.xxxx/YYYY" (dataset.xhtml, citation, and the API
# itself all use this) or a bare "/dataset.xhtml?id=<internal id>" (an
# installation's own numeric id, not a DOI -- returned as NA here, since the
# API calls below need the persistentId, not this internal id).
#
# @param url a character vector of Dataverse URLs
# @returns a data.frame(host, doi), one row per url, both NA when unparseable
# @keywords internal
.dataverse_parse <- function(url) {
  url <- as.character(url)
  host <- rep(NA_character_, length(url))
  doi  <- rep(NA_character_, length(url))

  has_url <- !is.na(url) & nzchar(url)
  if (!any(has_url)) return(data.frame(host = host, doi = doi))

  # Each match goes back to its own URL: regmatches() drops the URLs without
  # a match, and putting its output back by position gave a URL without a
  # host the next URL's host (U31). The host must not continue into a longer
  # host name: dataverse.no is not dataverse.northwestern.edu (U155).
  host_pat <- paste0("(?:", .dataverse_host_regex(), ")(?![A-Za-z0-9-])")
  m <- regexpr(host_pat, url, ignore.case = TRUE, perl = TRUE)
  len <- attr(m, "match.length")
  hit <- has_url & !is.na(m) & m > 0
  host[hit] <- tolower(substring(url[hit], m[hit], m[hit] + len[hit] - 1L))

  # The label's ":" may be percent-encoded ("persistentId=doi%3A10.7910..."),
  # as a copied link often has it; the value is decoded below.
  # A value whose %-escapes decode to invalid UTF-8 ("%FF") is no DOI: kept,
  # it stopped the later string functions for every URL in the call (U39).
  decode <- function(x) {
    d <- .url_decode(x)
    if (validUTF8(d)) d else NA_character_
  }
  doi_pattern <- "persistentId=doi(?::|%3A)([^&\\s\"']+)"
  doi_m <- regmatches(url, regexec(doi_pattern, url, ignore.case = TRUE, perl = TRUE))
  doi <- vapply(doi_m, function(m) {
    if (length(m) < 2) NA_character_ else decode(m[[2]])
  }, character(1))

  # A dataset with a Handle instead of a DOI ("?persistentId=hdl:10411/B2VWDH"
  # on dataverse.nl, #476) is kept with its "hdl:" label, so .dataverse_info()
  # asks the API for that persistentId as it is; a DOI is kept without its
  # label, as before. The API accepts the Handle (verified in #476: dataset
  # 8988, persistentUrl https://doi.org/10.34894/OL0XG2).
  hdl_m <- regmatches(url, regexec("persistentId=hdl(?::|%3A)([^&\\s\"']+)", url,
                                   ignore.case = TRUE, perl = TRUE))
  hdl <- vapply(hdl_m, function(m) {
    h <- if (length(m) < 2) NA_character_ else decode(m[[2]])
    if (is.na(h)) NA_character_ else paste0("hdl:", h)
  }, character(1))
  doi[is.na(doi)] <- hdl[is.na(doi)]

  # A bare DOI citation (e.g. "https://doi.org/10.18167/DVN1/T0DMFJ") carries
  # neither a dataset.xhtml host page nor a persistentId query param -- both
  # extractions above return NA for it. Recovered here from a plain
  # "10.xxxx/..." pattern in the URL, but ONLY when it isn't already
  # host-resolved (a real dataset.xhtml page can incidentally contain a
  # 10.xxxx-shaped substring elsewhere that isn't the dataset's own DOI, so
  # this fallback is deliberately host-scoped, not a blanket second attempt).
  # Not for a URL WITH a persistentId that could not be decoded (U39): the
  # bare pattern stopped at its "%" and gave a cut-off DOI ("10.7910/DVN/AB"
  # for "...DVN/AB%FFCD"), possibly another dataset's.
  has_pid <- grepl("persistentId=(doi|hdl)(:|%3A)", url, ignore.case = TRUE)
  bare_doi_needed <- is.na(doi) & has_url & !has_pid
  if (any(bare_doi_needed)) {
    bare_m <- regmatches(url, regexec("(10\\.\\d+/[A-Za-z0-9/._-]+)", url, perl = TRUE))
    bare_doi <- vapply(bare_m, function(m) if (length(m) < 2) NA_character_ else m[[2]], character(1))
    doi[bare_doi_needed] <- bare_doi[bare_doi_needed]
  }

  # A DOI never legitimately ends in a bare ".": when the persistentId sits at
  # the very end of a URL, sentence-final punctuation from the source PDF/HTML
  # is sometimes captured as part of the href itself (observed live in the
  # psychsci corpus, paper 0956797617748679: the same dataset cited twice, once
  # as "...OE9BNP" and once as "...OE9BNP." -- the latter is not a different
  # dataset, just a period the source document's own hyperlink swallowed).
  # Left unstripped this looks like two datasets and doubles the API calls,
  # each failing on the "." variant.
  doi <- sub("\\.$", "", doi)

  # host resolution for a bare-DOI citation, which the host-regex pass above
  # cannot recover since no host string is anywhere in that URL -- see
  # .dataverse_doi_prefix_hosts()'s header comment for why this per-host
  # verified allowlist is safe where a general DOI-prefix guess would not be.
  host_needed <- has_url & (is.na(host) | !nzchar(host %||% "")) & !is.na(doi)
  if (any(host_needed)) {
    host[host_needed] <- .dataverse_host_from_doi(doi[host_needed])
  }

  data.frame(host = host, doi = doi, stringsAsFactors = FALSE)
}

#' Retrieve info from Dataverse by URL
#'
#' @param dataverse_url a Dataverse dataset URL (or DOI, if `host` is also
#'   given), or a table containing them (e.g., as created by
#'   [dataverse_links()])
#' @param id_col the index or name of the column that contains Dataverse URLs,
#'   if `dataverse_url` is a table
#' @param pb a progress bar passed from another function
#' @param cache if `TRUE`, reuse a previously cached listing for a dataset
#'   already looked up (see [repo_info_cache_clear()]) instead of re-querying the
#'   installation's API. Off by default.
#'
#' @returns a data frame of information
#' @export
#' @examples
#' \donttest{
#' if (online("dataverse.harvard.edu")) {
#'     dataverse_info(paste0("https://dataverse.harvard.edu/dataset.xhtml?",
#'                           "persistentId=doi:10.7910/DVN/GGDUND"))
#' }
#' }
dataverse_info <- function(dataverse_url, id_col = 1, pb = NULL, cache = FALSE) {
  if (is.null(pb)) {
    pb <- pb(NA, "(:spin) :what")
    pb$tick(0, list(what = "Dataverse Retrieve"))
    on.exit(pb$terminate())
  }

  if (is.data.frame(dataverse_url)) {
    table <- dataverse_url
    table$dataverse_url <- table[[id_col]]
    # A caller passing dataverse_links()'s own output back in (the
    # documented, normal usage) already has dataverse_host/dataverse_doi
    # columns of its own; ids below recomputes both independently, and
    # left joining ids onto a table that already has those names produces
    # .x/.y-suffixed duplicates instead of plain columns -- silently
    # breaking the SECOND join further down (by = c("dataverse_host",
    # "dataverse_doi")), which then errors with "must be present in the
    # data" only when a dataset isn't found (confirmed live 2026-09-19).
    # Dropped here so ids's own recomputed values are always what flows
    # through, never stale/duplicated ones. Same fix applied identically
    # across every archive-*.R file sharing this table/ids/left_join shape
    # (4tu, dataone, dryad, figshare, mendeley, reshare, zenodo).
    table$dataverse_host <- NULL
    table$dataverse_doi <- NULL
  } else {
    raw_urls <- unique(dataverse_url) |> stats::na.omit()
    table <- data.frame(dataverse_url = raw_urls)
  }

  parsed <- .dataverse_parse(table$dataverse_url)
  ids <- data.frame(
    dataverse_url = table$dataverse_url,
    dataverse_host = parsed$host,
    dataverse_doi = parsed$doi
  ) |> unique()
  ids <- ids[!is.na(ids$dataverse_url), , drop = FALSE]
  valid <- ids[!is.na(ids$dataverse_host) & !is.na(ids$dataverse_doi), , drop = FALSE]
  # One query per DATASET, not per url: dataverse_links() routinely returns
  # two different urls for one dataset -- the dataset.xhtml link itself plus
  # the bare DOI its own other_dv_doi pattern finds INSIDE that same link --
  # and `ids` (unique on url, host and doi together) keeps both, so the loop
  # below fetched the same dataset JSON twice (measured 2026-10-13 on Harvard
  # doi:10.7910/DVN/SVVULN). The join further down is keyed on (host, doi)
  # alone, so every url still receives the one result.
  valid <- valid[!duplicated(valid[, c("dataverse_host", "dataverse_doi")]), , drop = FALSE]

  if (nrow(valid) == 0) {
    ("No valid Dataverse links") |>
      list(what = _) |>
      pb$tick(0, tokens = _)
    return(dplyr::left_join(table, ids, by = "dataverse_url"))
  }

  # Only the first link's host was checked: with that host unreachable the
  # whole call stopped, although the other hosts could be read.
  if (!.any_host_online(valid$dataverse_host)) {
    stop(paste(unique(valid$dataverse_host), collapse = ", "), " seems to be offline")
  }

  paste0(
    "Starting Dataverse retrieval for ",
    nrow(valid), " dataset",
    ifelse(nrow(valid) == 1, "", "s"), "..."
  ) |>
    list(what = _) |>
    pb$tick(0, tokens = _)

  id_info <- vector("list", nrow(valid))
  for (i in seq_len(nrow(valid))) {
    # Dataverse has no single host (see this file's own top-of-file
    # comment), so the cache key must include the installation, not just
    # the DOI -- the same DOI-shaped string is meaningless without it.
    ckey <- paste(valid$dataverse_host[[i]], valid$dataverse_doi[[i]])
    cached <- if (isTRUE(cache)) .repo_info_cache_get("dataverse", ckey, need = "related") else NULL
    if (!is.null(cached)) {
      id_info[[i]] <- cached
    } else {
      id_info[[i]] <- .dataverse_info(valid$dataverse_host[[i]], valid$dataverse_doi[[i]], pb = pb)
      if (isTRUE(cache) && .repo_info_ok(id_info[[i]]))
        .repo_info_cache_put("dataverse", ckey, id_info[[i]])
    }
  }

  info <- do.call(dplyr::bind_rows, id_info)

  data <- table |>
    dplyr::left_join(ids, by = "dataverse_url") |>
    dplyr::left_join(info, by = c("dataverse_host", "dataverse_doi"), suffix = c("", ".dataverse"))

  paste0("...Dataverse retrieval complete!") |>
    list(what = _) |>
    pb$tick(0, tokens = _)

  return(data)
}

#' Retrieve info from one Dataverse dataset
#'
#' @param host the Dataverse installation's hostname (e.g. "dataverse.harvard.edu")
#' @param doi the dataset's persistentId (a DOI, e.g. "10.7910/DVN/GGDUND")
#' @param pb a progress bar passed from another function
#'
#' @returns a data frame of information
#' @keywords internal
.dataverse_info <- function(host, doi, pb = NULL) {
  if (is.null(pb)) {
    pb <- pb(NA, "(:spin) :what")
    on.exit(pb$terminate())
  }

  paste0("* Retrieving info from ", host, " (", doi, ")...") |>
    list(what = _) |>
    pb$tick(0, tokens = _)

  obj <- data.frame(dataverse_host = host, dataverse_doi = doi)

  # A Handle carries its own "hdl:" label (see .dataverse_parse()).
  pid <- if (startsWith(doi, "hdl:")) doi else paste0("doi:", doi)
  api_url <- sprintf(
    "https://%s/api/datasets/:persistentId/?persistentId=%s",
    host, pid)

  resp <- .batch_query(api_url, msg = NULL, req_func = .dataverse_headers)[[1]]

  if (is.null(resp) || httr2::resp_status(resp) != 200) {
    warning(doi, " could not be found on ", host, call. = FALSE)
    obj$error <- "unfound"
    return(obj)
  }

  rec <- tryCatch(httr2::resp_body_json(resp), error = \(e) NULL)
  # data given as a plain string is not a dataset record: data$latestVersion
  # stopped on it (U34)
  if (is.null(rec) || !is.list(rec$data)) {
    obj$error <- "parse_error"
    return(obj)
  }

  data <- rec$data
  version <- data$latestVersion %||% list()
  fields <- version$metadataBlocks$citation$fields %||% list()

  field_val <- function(type_name) {
    for (f in fields) {
      if (identical(f$typeName, type_name)) return(f$value)
    }
    NULL
  }

  title <- field_val("title")
  authors_field <- field_val("author")
  authors <- if (is.list(authors_field)) {
    # %empty_or% (not %||%) because a field can come back as a length-zero
    # value rather than NULL; vapply(..., character(1)) requires exactly
    # length 1 from every call, so %||% letting that through would error
    # ("values must be length 1").
    vapply(authors_field, function(a) {
      a$authorName$value %empty_or% NA_character_
    }, character(1))
  } else {
    character(0)
  }

  # Scalar fields use %empty_or% (not %||%) because a JSON field can come
  # back as a length-zero value (e.g. an empty array) rather than NULL; %||%
  # would let that through unchanged and break the $<- assignment above with
  # "replacement has 0 rows". List-wrapped fields (authors, files) don't
  # need it: wrapping in list() always yields length 1.
  obj$title <-            title %empty_or% NA_character_
  obj$doi <-              data$persistentUrl %empty_or% NA_character_
  obj$publication_date <- version$releaseTime %empty_or% data$publicationDate %empty_or% NA_character_
  obj$updated_date <-     version$lastUpdateTime %empty_or% NA_character_
  obj$authors <-          list(authors)
  # who made it (ORCID iDs), what it says, and the publication it belongs to
  # (relatedPublication): they tell the paper's own deposit from one it
  # reuses (#634), and come in this same answer
  obj$orcids <-           .meta_orcids(lapply(if (is.list(authors_field)) authors_field else list(),
                                              \(a) a$authorIdentifier$value))
  obj$description <-      .meta_text(lapply(field_val("dsDescription") %||% list(),
                                            \(d) d$dsDescriptionValue$value))
  obj$related <-          {
    pubs <- field_val("publication") %||% list()
    v <- vapply(if (is.list(pubs)) pubs else list(), \(p) {
      i <- p$publicationIDNumber$value %empty_or% p$publicationURL$value %empty_or% ""
      if (nzchar(i)) paste0("IsSupplementTo:", i) else NA_character_
    }, character(1))
    v <- v[!is.na(v)]
    if (length(v)) paste(unique(v), collapse = " | ") else NA_character_
  }
  obj$license <-          .field_or_value(version$license, "name") %empty_or% NA_character_
  obj$files <-            list(version$files %||% list())

  return(obj)
}

# Add the right auth header to a Dataverse API/download request. Dataverse
# uses a single per-installation API token (X-Dataverse-key), unlike OSF/
# Zenodo's Bearer tokens -- named per-host with .dataverse_pat() below, since a
# token issued by one installation is meaningless to any other.
#
# A key the installation refuses answers 401 ("Bad API key") even for a
# public dataset (checked 2026-10-28 on dataverse.harvard.edu), so each
# installation's key is checked once per R process and left out when refused
# (see .key_use()).
.dataverse_headers <- function(req) {
  host <- tryCatch(httr2::url_parse(req$url)$hostname, error = \(e) NULL)
  req <- req |> httr2::req_headers(`User-Agent` = "metacheck")
  pat <- tryCatch(
    .key_use("dataverse", .dataverse_pat(host), id = paste("Dataverse", host),
             check = \(key) .key_check_request(
               sprintf("https://%s/api/users/:me", host),
               list(`X-Dataverse-key` = key))),
    error = \(e) "")
  if (nzchar(pat %||% "")) {
    req <- req |> httr2::req_headers(`X-Dataverse-key` = pat)
  }
  req
}

#' Set or get a Dataverse API token
#'
#' Dataverse installations each issue their own API token (unlike Zenodo/OSF,
#' which are single services) -- a token from `dataverse.harvard.edu` is
#' meaningless to `dataverse.nl`. Tokens are therefore stored per host.
#'
#' Create a token by signing in to the installation, opening your account page,
#' and selecting "API Token".
#'
#' Store it as an environment variable named `DATAVERSE_PAT_<HOST>`, with the
#' host uppercased and every `.` replaced by `_` (e.g.
#' `DATAVERSE_PAT_DATAVERSE_HARVARD_EDU`), so it is read every time R starts.
#'
#' @param host the Dataverse installation's hostname (e.g. "dataverse.harvard.edu")
#' @param pat the token to set, or NULL to get the current token
#'
#' @returns the current token (character; `""` when none is set)
#' @export
#'
#' @examples
#' dataverse_pat("dataverse.harvard.edu") # returns "" unless a token is set
dataverse_pat <- function(host, pat = NULL) {
  .dataverse_pat(host, pat)
}

.dataverse_pat <- function(host, pat = NULL) {
  key <- toupper(gsub("[^A-Za-z0-9]+", "_", host %||% ""))
  opt <- paste0("metacheck.dataverse.pat.", key)
  env <- paste0("DATAVERSE_PAT_", key)

  if (is.null(pat)) {
    return(getOption(opt) %||% Sys.getenv(env))
  }
  if (!is.character(pat) || length(pat) != 1 || is.na(pat)) {
    stop("Set dataverse_pat with a single string containing your Dataverse token",
         call. = FALSE)
  }
  args <- list(pat)
  names(args) <- opt
  do.call(options, args)
  invisible(pat)
}

# The name, size and download URL of one entry of a Dataverse file listing.
# A tabular file Dataverse converted on upload (an SPSS .sav, a Stata .dta or
# a .csv made into a .tab; the listing then gives originalFileFormat) is taken
# as it was uploaded: /api/access/datafile/<id> sends the converted .tab, while
# the listing's checksum is the original's, so every such file failed the
# checksum and was reported as damaged (#582). With ?format=original Dataverse
# sends the original, which matches the checksum, is the file the authors'
# own code reads, and keeps an SPSS file's value labels. Its name is the
# listed name with the original's extension (originalFileName as a fallback),
# its size originalFileSize.
# `path` is the name with the folder Dataverse lists the file in
# (directoryLabel) before it, so two files with one name in different folders
# are written to different places; `name` stays the bare name.
.dataverse_file_entry <- function(x, host) {
  df <- x$dataFile %||% list()
  name <- x$label %empty_or% df$filename %empty_or% NA_character_
  size <- as.numeric(df$filesize %empty_or% NA_real_)
  url <- if (length(df$id) > 0)
    sprintf("https://%s/api/access/datafile/%s", host, df$id) else NA_character_
  orig_format <- df$originalFileFormat %empty_or% NA_character_
  if (!is.na(orig_format) && nzchar(orig_format) && !is.na(url)) {
    orig_name <- df$originalFileName %empty_or% NA_character_
    orig_ext <- if (!is.na(orig_name)) tools::file_ext(orig_name) else ""
    if (!is.na(name) && nzchar(orig_ext)) {
      name <- paste0(tools::file_path_sans_ext(name), ".", orig_ext)
    } else if (!is.na(orig_name)) {
      name <- orig_name
    }
    # the converted file's size does not describe the original: unknown when
    # the listing does not give the original's
    size <- as.numeric(df$originalFileSize %empty_or% NA_real_)
    url <- paste0(url, "?format=original")
  }
  path <- .repo_file_path(name, x$directoryLabel %empty_or% "")
  list(name = name, path = path, size = size, url = url)
}

#' Download all files from a Dataverse dataset
#'
#' Creates a directory for the dataset and downloads all of its files. Returns
#' (invisibly) a data frame with file info.
#'
#' You can limit downloads to only files under a specific size (defaults to
#' 100 MB) and to a maximum download size (defaults to 500 MB): the smallest
#' files are kept while they fit and the rest omitted, as in
#' [download_repo_files()]. Omitted files will be listed as messages in
#' verbose mode, and included in the returned data frame with the `downloaded`
#' column value set to FALSE.
#'
#' A `.zip` in the dataset is normally fetched whole and left as a zip. Set
#' `unzip_types` to pull only the files you want out of it instead: Dataverse's
#' file-download endpoint honours byte-range requests (verified 2026-08-14
#' against demo.dataverse.org: `HEAD`/`Range` both return `Accept-Ranges: bytes`
#' and a `206 Partial Content` response) and each member of a zip is compressed
#' separately, so the wanted members can be read out of the archive while the
#' rest is never transferred -- the same mechanism [zenodo_file_download()]
#' uses. When the archive cannot be read that way, it is downloaded whole as
#' before, so this never loses a file -- it only avoids transferring one.
#'
#' @param host the Dataverse installation's hostname (e.g. "dataverse.harvard.edu")
#' @param doi the dataset's persistentId (a DOI, e.g. "10.7910/DVN/GGDUND")
#' @param download_to path to download to; there is no default, because CRAN does not allow writing into the
#'   working directory unless you ask for it
#' @param max_file_size maximum file size to download (in MB) - set to NULL or
#'   Inf for no restrictions
#' @param max_download_size maximum total size to download - set to NULL or
#'   Inf for no restrictions
#' @param unzip_types file categories to extract from `.zip` files in the
#'   dataset rather than downloading the zip whole, named as
#'   [data_classify_files()] names them: `"data"`, `"code"`, `"materials"`,
#'   `"documentation"`, `"output"`, `"unknown"`. More than one may be given.
#'   `NULL` (the default) downloads zips whole and leaves them zipped, as
#'   before. `max_file_size` applies to each extracted member rather than to
#'   the archive.
#' @param pb a progress bar passed from another function
#'
#' @returns data frame of file info. When members are extracted from a zip, its
#'   row reports the zip with `extracted` giving the number of members written;
#'   `size_on_disk` and `checksum_ok` are then `NA`, because what is on disk is
#'   the members rather than the archive Dataverse published a size and MD5 for.
#' @export
#'
#' @examples
#' \donttest{
#' if (online("dataverse.harvard.edu")) {
#'   dl <- dataverse_file_download("dataverse.harvard.edu", "10.7910/DVN/GGDUND",
#'                                 download_to = file.path(tempdir(), "dataverse"),
#'                                 max_download_size = 10)
#' }
#' }
dataverse_file_download <- function(host, doi,
                                    download_to,
                                    max_file_size = 100,
                                    max_download_size = 500,
                                    unzip_types = NULL,
                                    pb = NULL) {
  if (length(host) == 0 || length(doi) == 0) return(NULL)

  if (is.null(pb)) {
    pb <- pb(NA, "(:spin) :what")
    pb$tick(0, list(what = "Dataverse File Download"))
    on.exit(pb$terminate())
  }

  # --- iterate over multiple datasets (vectorised host/doi) ----
  if (length(host) > 1 || length(doi) > 1) {
    host <- rep_len(host, max(length(host), length(doi)))
    doi  <- rep_len(doi,  max(length(host), length(doi)))
    pairs <- unique(data.frame(host = host, doi = doi, stringsAsFactors = FALSE))

    paste0(
      "Starting downloads for ", nrow(pairs), " Dataverse dataset",
      ifelse(nrow(pairs) == 1, "", "s"), "...\n"
    ) |>
      list(what = _) |>
      pb$tick(0, tokens = _)

    dl_list <- lapply(seq_len(nrow(pairs)), function(i) {
      tryCatch(
        dataverse_file_download(
          pairs$host[[i]], pairs$doi[[i]],
          download_to = download_to,
          max_file_size = max_file_size,
          max_download_size = max_download_size,
          unzip_types = unzip_types,
          pb = pb
        ),
        error = function(e) {
          warning(pairs$doi[[i]], " resulted in an error:\n  ", conditionMessage(e), "\n")
          return(NULL)
        }
      )
    })

    dl_list <- dl_list[!vapply(dl_list, is.null, logical(1))]
    if (length(dl_list) == 0) return(NULL)

    dl <- dplyr::bind_rows(dl_list)
    paste0(
      "...Completed downloads for ", nrow(pairs), " Dataverse dataset",
      ifelse(nrow(pairs) == 1, "", "s")
    ) |>
      list(what = _) |>
      pb$tick(0, tokens = _)
    return(dl)
  }

  if (is.null(host) || is.na(host) || !nzchar(host) ||
      is.null(doi) || is.na(doi) || !nzchar(doi)) return(NULL)

  # --- retrieve dataset contents ----
  paste0("Starting retrieval for ", doi, " on ", host) |>
    list(what = _) |>
    pb$tick(0, tokens = _)
  contents <- suppressMessages(.dataverse_info(host, doi, pb = pb))

  files_list <- list()
  if ("files" %in% names(contents) && nrow(contents) > 0) {
    files_list <- contents$files[[1]]
  }

  if (is.null(files_list) || length(files_list) == 0) {
    paste0("- ", doi, " contained no files") |>
      list(what = _) |>
      pb$tick(0, tokens = _)
    return(NULL)
  }

  # Build a flat table from nested entries. Dataverse's file listing nests the
  # actual file metadata under "dataFile"; `id` is the numeric datafile id the
  # download endpoint (/api/access/datafile/<id>) takes.
  # %empty_or% (not %||%) because a field can come back as a length-zero
  # value rather than NULL; %||% letting that through would break
  # dplyr::tibble()'s recycling with a "must be size 1, not 0" error.
  rows <- lapply(files_list, function(x) {
    df <- x$dataFile %||% list()
    # a file Dataverse converted (a .tab made from a .sav) as it was uploaded,
    # see .dataverse_file_entry() (#582)
    fe <- .dataverse_file_entry(x, host)
    dplyr::tibble(
      id       = as.character(df$id %empty_or% NA_character_),
      key      = fe$path,
      size     = fe$size,
      checksum = (df$checksum$value %empty_or% NA_character_),
      checksum_type = tolower(df$checksum$type %empty_or% NA_character_),
      self     = fe$url
    )
  })

  files <- dplyr::bind_rows(rows)
  if (nrow(files) == 0) {
    message("- ", doi, " contained no files")
    return(NULL)
  }

  # A zip we were asked to look inside is exempt from the size caps below, for
  # the same reason zenodo_file_download() exempts it: the caps measure the
  # file Dataverse would send, and for these we have decided not to transfer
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
    return(invisible(.all_omitted_table(files, list(dataverse_host = host, dataverse_doi = doi))))
  }

  # --- target directory (avoid overwrite) ----
  download_to <- normalizePath(download_to, winslash = "/", mustWork = FALSE)
  folder_name <- gsub("[^A-Za-z0-9._-]+", "_", doi)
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

  # No bulk whole-dataset archive path here (unlike Zenodo's files-archive):
  # Dataverse's /api/access/dataset/:persistentId endpoint zips the WHOLE
  # dataset regardless of the file selection above, so it would defeat the
  # size filters and the per-file API-token auth just applied. It also never
  # reports its size in advance (verified live 2026-09-24, issue #424), which
  # is why download_repo_files() in repo-download.R no longer uses it either;
  # this per-record download always goes file by file (or member by member,
  # for a zip named in unzip_types).
  for (i in seq_len(n)) {
    if (omit[i]) next   # left out for its size (U36)
    # --- selected members out of a zip, instead of the whole zip ----
    if (unzippable[i]) {
      paste0("Reading zip contents of ", files$key[[i]]) |>
        list(what = _) |>
        pb$tick(0, tokens = _)
      got <- tryCatch(
        .dataverse_zip_members(files$self[[i]], dest = download_to,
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
            .dataverse_headers() |>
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
      fname <- if (!is.na(files$key[[i]]) && nzchar(files$key[[i]])) files$key[[i]] else files$id[[i]]
      to <- file.path(download_to, fname)
      dir.create(dirname(to), showWarnings = FALSE, recursive = TRUE)
      file.copy(from, to, overwrite = TRUE)
      files$path[[i]] <- fname
    }
  }

  # --- verify what actually reached the disk ----
  files <- .dataverse_verify_downloads(files, download_to)

  n_missing <- sum(!files$downloaded & !omit)   # omitted files were never meant to arrive
  if (n_missing > 0) {
    worst <- files[!files$downloaded & !omit, ]
    warning(sprintf(
      "%d of %d file%s from Dataverse dataset %s did not arrive intact (e.g. %s). The returned table marks %s downloaded = FALSE. Run again to retry.",
      n_missing, nrow(files), plural(nrow(files)), doi,
      paste(utils::head(worst$key, 3), collapse = ", "),
      if (n_missing == 1) "it" else "them"), call. = FALSE)
  }

  # --- return table ----
  files$folder <- basename(download_to)
  files$dataverse_host <- host
  files$dataverse_doi <- doi
  files <- files[, c("folder", "dataverse_host", "dataverse_doi", "id", "key",
                     "path", "size", "size_on_disk", "checksum", "checksum_ok",
                     "self", "downloaded", "extracted")]
  attr(files, "failed") <- failed

  invisible(files)
}

#' Fetch selected files out of a .zip in a Dataverse dataset without downloading it
#'
#' A zip published on Dataverse is often mostly material a reader does not
#' need: stimuli, images, or videos alongside the few data files. Dataverse
#' serves its per-file download URLs with byte-range support (verified
#' 2026-08-14 against demo.dataverse.org), and every member of a zip is
#' compressed on its own, so individual members can be pulled out of the
#' archive while the rest is never transferred (see `.zip_member_fetch()`,
#' shared with the identical Zenodo path).
#'
#' As with Zenodo, this is not possible for every archive: `.7z`, `.rar` and
#' `.tar.gz` compress all their files as one stream, so nothing inside can be
#' read without decompressing everything before it. Both cases fall back to
#' downloading the archive whole.
#'
#' @param url the file's download URL (`/api/access/datafile/<id>`)
#' @param dest directory to write the extracted members into
#' @param keep_types file categories worth extracting, as
#'   [data_classify_files()] names them; the default keeps data and
#'   documentation and skips materials, matching [zip_decision()]
#' @param max_file_size largest member to extract (in MB), applied per member
#'   exactly as the dataset-level cap is applied per file
#' @param size the zip's size in bytes as Dataverse lists it (`filesize`), or
#'   `NULL`. Passed on to [zip_peek()] so it does not have to send a `HEAD`
#'   request to learn it.
#'
#' @returns a data frame with one row per extracted member (`name`, `path`,
#'   `size`, `ok`), or `NULL` when the archive could not be listed and the
#'   caller should download it whole instead
#' @keywords internal
.dataverse_zip_members <- function(url, dest,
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

#' Check downloaded Dataverse files against the file system
#'
#' Mirrors [`.zenodo_verify_downloads()`]: confirms every file the download
#' planned to save is present, is the size Dataverse reported, and (when
#' Dataverse published an MD5 or SHA-1) matches the checksum.
#'
#' A row whose `extracted` count is set is exempt from both checks, for the
#' same reason as the Zenodo case: Dataverse's size and checksum describe the
#' zip as published, and that zip was deliberately never downloaded -- only
#' chosen members were, each verified against the CRC32 in the archive's own
#' central directory as it is extracted.
#'
#' @param files the file table being built, with `path`, `size`, `checksum`,
#'   `checksum_type`, and `downloaded` columns, and optionally `extracted`
#' @param download_to the folder the dataset was saved in
#'
#' @returns `files` with `downloaded` corrected against the file system, plus
#'   `size_on_disk` and `checksum_ok` columns
#' @keywords internal
.dataverse_verify_downloads <- function(files, download_to) {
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

  # Dataverse publishes MD5 (default) or SHA-1, named by `checksum_type`.
  # tools::md5sum() only computes MD5, so only that type is verified here; a
  # SHA-1-only dataset falls back to the size check alone, same as Zenodo does
  # for a file with no checksum at all.
  is_md5 <- !is.na(files$checksum_type) & files$checksum_type == "md5"
  to_hash <- which(ok & is_md5 & !is.na(files$checksum) &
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
