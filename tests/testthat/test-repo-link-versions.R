test_that(".repo_link_joined gives the joined form only before a link's part", {
  # a Dryad DOI cut in the middle, a name cut inside a word
  expect_equal(.repo_link_joined("10.5061/dryad.4mw6m",
                                 "Data are at 10.5061/dryad.4mw6m 906h."),
               "10.5061/dryad.4mw6m906h")
  expect_equal(.repo_link_joined("https://github.com/kun-ecolo",
                                 "Code: https://github.com/kun-ecolo gy/SER and more."),
               "https://github.com/kun-ecology/SER")
  # an ordinary word after a repository's link gives no other form
  expect_length(.repo_link_joined("https://github.com/x/y",
                                  "see https://github.com/x/y for The code"), 0)
  # after an account, any word is tried, as a space can fall anywhere in its
  # name; the account stays unless the joined form exists (#634)
  expect_equal(.repo_link_joined("https://github.com/J0vid/",
                                 "see https://github.com/J0vid/ Color images"),
               "https://github.com/J0vid/Color")
  expect_equal(.repo_link_joined("github.com/crs", "Aust (2022). https://github.com/crs h/papaja"),
               "github.com/crsh/papaja")
  # up to three words, the longest form first
  expect_equal(.repo_link_joined("github.com/keras",
                                 "Keras Tuner. https://github.com/keras -team/keras -tuner"),
               c("github.com/keras-team/keras-tuner", "github.com/keras-team/keras"))
  expect_equal(.repo_link_joined("github.com/matthewmoscou",
                                 "Available from: https://github.com/matthewmoscou/ QKphylogeny"),
               "github.com/matthewmoscou/QKphylogeny")
  # a link found without the "/" that ends it in the text
  expect_equal(.repo_link_joined("github.com/zhoupc",
                                 "Analyses: https://github.com/zhoupc/ OASIS_matlab here."),
               "github.com/zhoupc/OASIS_matlab")
  # after a hyphen, the form without it is tried first
  expect_equal(.repo_link_joined("https://github.com/group/ionic-",
                                 "at https://github.com/group/ionic- glass-formers."),
               c("https://github.com/group/ionicglass-formers",
                 "https://github.com/group/ionic-glass-formers"))
})

test_that(".repo_links_tidy repairs damage from reading the PDF (#634)", {
  repos <- data.frame(paper_id = "p", repo_type = "x", repo_url = c(
    # security wrappers
    "https://nam04.safelinks.protection.outlook.com/?url=https%3A%2F%2Fdatadryad.org%2Fstash%2Fshare%2Fabc&data=05",
    "https://urldefense.proofpoint.com/v2/url?u=https-3A__osf.io_ab12c&d=DwM",
    "https://protect.checkpoint.com/v2/___https://researchbox.org/3218___.YzJ1OnN0",
    # two links run together
    "https://doi.org/10.48329/zrvz-6a47.org/10.1186/s12916-025-04514-z",
    "http://doi.org/10.1525/collabra.48.pr10.1525/collabra.48.pr",
    "github.com/gabehassler/PhylogeneticFactorAnalysis.https",
    # home pages and a DOI's prefix alone
    "https://zenodo.org/", "http://osf.io", "doi.org/10.5281",
    # a link cut inside a name beside its longer form; an account beside its repository
    "10.6084/m9", "10.6084/m9.figshare.27262470",
    "github.com/XiaoyangSu", "https://github.com/XiaoyangSu/AccuCor",
    # a digit after it may be another record: both stay
    "10.5281/zenodo.12345", "10.5281/zenodo.123456"))
  paper <- test_paper("No text needed here.")
  paper$paper_id <- "p"
  expect_equal(.repo_links_tidy(repos, paper)$repo_url, c(
    "https://datadryad.org/stash/share/abc",
    "https://osf.io/ab12c",
    "https://researchbox.org/3218",
    "https://doi.org/10.48329/zrvz-6a47",
    "http://doi.org/10.1525/collabra.48.pr",
    "github.com/gabehassler/PhylogeneticFactorAnalysis",
    # a shorter link that may be whole is left to .repo_links_joined()
    "10.6084/m9", "10.6084/m9.figshare.27262470",
    "https://github.com/XiaoyangSu/AccuCor",
    "10.5281/zenodo.12345", "10.5281/zenodo.123456"))
  # names that share a beginning are two repositories
  repos <- data.frame(paper_id = "p", repo_type = "github",
                      repo_url = c("https://github.com/mastodon-sc/mastodon",
                                   "https://github.com/mastodon-sc/mastodon-averoflab",
                                   "https://github.com/x/Raina-", "https://github.com/x/Raina-lab"))
  expect_equal(.repo_links_tidy(repos, paper)$repo_url, repos$repo_url[c(1, 2, 4)])
  # Proofpoint's newer wrapper writes "https:/"
  expect_equal(.repo_link_unwrapped("https://urldefense.com/v3/__https:/github.com/marhabaie/dmel-nanos-targets__;!!KGKeukY!zR8"),
               "https://github.com/marhabaie/dmel-nanos-targets")
  # a DOI written right after the link in the text, where the link stopped
  repos <- data.frame(paper_id = "p", repo_type = "dryad",
                      repo_url = "doi.org/10.5061/dryad.w0vt4b8sh10")
  paper <- test_paper("Life Sci. 2008. http://dx.doi.org/10.5061/dryad.w0vt4b8sh10.1007/s00018-008-8182-3")
  paper$paper_id <- "p"
  expect_equal(.repo_links_tidy(repos, paper)$repo_url, "doi.org/10.5061/dryad.w0vt4b8sh")
  # a link with nothing wrong is kept as it is
  repos <- data.frame(paper_id = "p", repo_type = "osf", repo_url = "https://osf.io/ab12c")
  expect_equal(.repo_links_tidy(repos, paper), repos)
  # an OSF identifier written twice or run into the next; a DataONE
  # identifier without "/"; the rest of a separator after a cut
  repos <- data.frame(paper_id = "p", repo_type = c("osf", "osf", "osf", "osf", "dataone", "osf"),
                      repo_url = c("https://osf.io/3bh67", "http://osf.io/3bh673bh67",
                                   "http://osf.io/3bh67c9pag", "https://osf.io/c9pag", "knb.341.1",
                                   "https://osf.io/j7kt2/;%20%20https://rr.peercommunityin.org/x"))
  # ("http://osf.io/3bh67", what is left of the first, is the same address as
  # "https://osf.io/3bh67" and is not kept twice, #648)
  expect_equal(.repo_links_tidy(repos, paper)$repo_url,
               c("https://osf.io/3bh67", "https://osf.io/c9pag",
                 "knb.341.1", "https://osf.io/j7kt2/"))
  # an OSF link cut inside its identifier, beside its whole form
  repos <- data.frame(paper_id = "p", repo_type = "osf",
                      repo_url = c("https://doi.org/10.17605/osf.io/zry5", "https://doi.org/10.17605/osf.io/zry5b"))
  expect_equal(.repo_links_tidy(repos, paper)$repo_url, "https://doi.org/10.17605/osf.io/zry5b")
  # a longer form that repeats the link's end is the reader writing it twice
  repos <- data.frame(paper_id = "p", repo_type = "github",
                      repo_url = c("https://github.com/o/Vaccine-Policy", "https://github.com/o/Vaccine-PolicyPolicy"))
  expect_equal(.repo_links_tidy(repos, paper)$repo_url, repos$repo_url)
})

test_that(".repo_links_tidy keeps one row for an address written in two ways (#648)", {
  repos <- data.frame(paper_id = "p", repo_type = c("github", "github", "osf", "osf", "zenodo", "zenodo", "github", "github"),
                      repo_url = c("github.com/OpenSAFELY-Core", "www.github.com/OpenSAFELY-Core",
                                   "osf.io/abcde/", "https://osf.io/abcde",
                                   "https://doi.org/10.5281/ZENODO.123", "10.5281/zenodo.123",
                                   # capitals in a name may matter: both stay
                                   "github.com/A/Repo", "github.com/A/repo"))
  paper <- test_paper("No text needed here.")
  paper$paper_id <- "p"
  expect_equal(.repo_links_tidy(repos, paper)$repo_url,
               c("github.com/OpenSAFELY-Core", "https://osf.io/abcde",
                 "https://doi.org/10.5281/ZENODO.123", "github.com/A/Repo", "github.com/A/repo"))
  # the same address on two platforms' lists, or in two papers, is not merged
  repos <- data.frame(paper_id = c("p", "p", "q"), repo_type = c("zenodo", "dataverse", "zenodo"),
                      repo_url = c("10.5281/zenodo.1", "https://doi.org/10.5281/zenodo.1", "10.5281/zenodo.1"))
  paper <- paperlist(paper, test_paper("Nothing."))
  names(paper) <- c("p", "q"); paper[[2]]$paper_id <- "q"
  expect_equal(nrow(.repo_links_tidy(repos, paper)), 3L)
})

test_that("an OSF project is one repository however it is written (#648, K8c)", {
  expect_equal(.repo_link_same_key(c("https://doi.org/10.17605/OSF.IO/W4Q6J", "osf.io/w4q6j",
                                     "https://osf.io/qhwds/overview?view_only=abc", "osf.io/pcjnb/files/qkx9f")),
               c("osf.io/w4q6j", "osf.io/w4q6j", "osf.io/qhwds", "osf.io/pcjnb"))
  repos <- data.frame(paper_id = "p", repo_type = "osf",
                      repo_url = c("osf.io/qhwds", "https://osf.io/qhwds/overview?view_only=abc",
                                   "https://osf.io/pcjnb/files/qkx9f", "osf.io/pcjnb",
                                   "https://osf.io/zzzzz/files/osfstorage/1"))
  paper <- test_paper("No text needed here.")
  paper$paper_id <- "p"
  # the form with the view-only key is kept, as only it opens a private
  # project; the project before a file in it; a file alone stays
  expect_equal(.repo_links_tidy(repos, paper)$repo_url,
               c("https://osf.io/qhwds/overview?view_only=abc", "osf.io/pcjnb",
                 "https://osf.io/zzzzz/files/osfstorage/1"))
})

test_that(".repo_link_without_hyphen changes the owner and repository only", {
  expect_equal(.repo_link_without_hyphen("github.com/Betha-nyL/DeepKoopman"),
               "github.com/BethanyL/DeepKoopman")
  expect_equal(.repo_link_without_hyphen("https://gitlab.com/a-b/c-d"),
               c("https://gitlab.com/ab/c-d", "https://gitlab.com/a-b/cd"))
  expect_length(.repo_link_without_hyphen("https://github.com/owner/repo"), 0)
  expect_length(.repo_link_without_hyphen("https://zenodo.org/records/1"), 0)
})

test_that(".repo_links_joined keeps a link that exists as written", {
  # no request is made for a link without another form
  repos <- data.frame(paper_id = "p", repo_url = "https://github.com/x/y",
                      repo_type = "github")
  paper <- test_paper("The code is at https://github.com/x/y for The analyses.")
  paper$paper_id <- "p"
  expect_equal(.repo_links_joined(repos, paper), repos)
})

test_that(".repo_links_joined replaces a link that exists only joined", {
  skip_on_cran()
  skip_if_not(online("github.com"))
  skip_if_not(online("doi.org"))
  repos <- data.frame(paper_id = "p",
                      repo_url = c("10.5061/dryad.4mw6m", "https://github.com/kun-ecolo"),
                      repo_type = c("dryad", "github"))
  paper <- test_paper(c("Data are at 10.5061/dryad.4mw6m 906h.",
                        "Code: https://github.com/kun-ecolo gy/SER and more."))
  paper$paper_id <- "p"
  obs <- .repo_links_joined(repos, paper)
  expect_equal(obs$repo_url, c("10.5061/dryad.4mw6m906h",
                               "https://github.com/kun-ecology/SER"))
  # a link cut short beside its longer form that exists is left out; two
  # repositories whose names share a beginning both stay (#634)
  repos <- data.frame(paper_id = "p", repo_type = c("figshare", "figshare", "github", "github"),
                      repo_url = c("10.6084/m9", "10.6084/m9.figshare.27262470",
                                   "https://github.com/mastodon-sc/mastodon",
                                   "https://github.com/mastodon-sc/mastodon-averoflab"))
  paper <- test_paper("No split links here.")
  paper$paper_id <- "p"
  expect_equal(.repo_links_joined(repos, paper)$repo_url, repos$repo_url[2:4])
  expect_equal(.repo_link_unhyphenated("github.com/Betha-nyL/DeepKoopman", github_repo),
               "github.com/BethanyL/DeepKoopman")
})

test_that("a link whose ending was written twice gets its single form when the PDF's links have it (#634)", {
  hrefs <- c("https://github.com/wrshoemaker/macroeco_phylo", "https://example.org")
  expect_equal(.repo_link_undoubled(c("https://github.com/wrshoemaker/macroeco_phylophylo",
                                      "https://github.com/HoverflyLab/SampSamp",
                                      "https://github.com/x/plain"), hrefs),
               c("https://github.com/wrshoemaker/macroeco_phylo",
                 "https://github.com/HoverflyLab/SampSamp",
                 "https://github.com/x/plain"))
  # without the paper's own link list nothing changes
  expect_equal(.repo_link_undoubled("https://github.com/a/PolicyPolicy", character(0)),
               "https://github.com/a/PolicyPolicy")
  # in repo_check's tidying, from the paper's `url` table
  paper <- test_paper("Code: https://github.com/wrshoemaker/macroeco_phylophylo")
  paper$paper_id <- "p"
  paper$url <- data.frame(href = "https://github.com/wrshoemaker/macroeco_phylo/", text_id = 1L)
  repos <- data.frame(paper_id = "p", repo_type = "github",
                      repo_url = "https://github.com/wrshoemaker/macroeco_phylophylo")
  expect_equal(.repo_links_tidy(repos, paper)$repo_url, "https://github.com/wrshoemaker/macroeco_phylo")
})

test_that(".repo_links_cut_short asks about each link once", {
  repos <- data.frame(paper_id = "p", repo_type = "github",
                      repo_url = c("https://github.com/lab/proj", "https://github.com/lab/proj-data",
                                   "https://github.com/lab/proj-code", "https://github.com/lab/proj-code-v2",
                                   "https://github.com/lab/pro"))
  asked <- character(0)
  exists_rule <- function(u) !grepl("pro(j)?$", u)
  local_mocked_bindings(
    .repo_link_exists = function(url, repo_type) { asked <<- c(asked, url); exists_rule(url) },
    .package = "metacheck")
  # the two shortest links do not exist, the longer forms do
  expect_equal(.repo_links_cut_short(repos), c(TRUE, FALSE, FALSE, FALSE, TRUE))
  expect_false(any(duplicated(asked)))
  # no link can be checked: none is dropped
  asked <- character(0)
  exists_rule <- function(u) NA
  expect_equal(.repo_links_cut_short(repos), rep(FALSE, 5))
  expect_false(any(duplicated(asked)))
})
