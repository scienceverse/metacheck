test_that("exists", {
  expect_true(is.function(metacheck::get_orcid))
  expect_no_error(helplist <- help(get_orcid, metacheck))

  expect_true(is.function(metacheck::orcid_person))
  expect_no_error(helplist <- help(orcid_person, metacheck))
})

test_that("errors", {
  expect_error(get_orcid(bad_arg))
  expect_error(orcid_person(bad_arg))
})


# The answers of ORCID's public API in the two tests below are written by hand
# with the elements the functions read; .orcid_open() is replaced.
test_that("get_orcid", {
  exp <- "0000-0002-7523-5539"
  found <- exp
  asked <- NULL
  local_mocked_bindings(.orcid_open = function(path) {
    asked <<- path
    xml <- paste0(
      '<search:search xmlns:search="http://www.orcid.org/ns/search" ',
      'xmlns:common="http://www.orcid.org/ns/common">',
      paste0("<search:result><common:orcid-identifier><common:path>", found,
             "</common:path></common:orcid-identifier></search:result>", collapse = ""),
      "</search:search>")
    rawConnection(charToRaw(xml))
  })

  expect_equal(get_orcid("DeBruine", "Lisa"), exp)
  expect_equal(asked, "search/?q=family-name:DeBruine+AND+given-names:Lisa")

  # an initial is searched as the start of a name
  expect_equal(get_orcid("DeBruine", "L"), exp)
  expect_equal(asked, "search/?q=family-name:DeBruine+AND+given-names:L*")
  get_orcid("DeBruine", "L.")
  expect_equal(asked, "search/?q=family-name:DeBruine+AND+given-names:L*")
  get_orcid("DeBruine", "L. M.")
  expect_equal(asked, "search/?q=family-name:DeBruine+AND+given-names:L*%20M*")

  # without a given name everyone with the family name is found
  found <- c(exp, "0000-0002-0247-239X")
  expect_message(obs <- get_orcid("DeBruine"), "Multiple (2) ORCIDs found", fixed = TRUE)
  expect_equal(obs, found)
  expect_equal(asked, "search/?q=family-name:DeBruine+AND+given-names:*")
})

test_that("orcid_person", {
  asked <- NULL
  local_mocked_bindings(.orcid_open = function(path) {
    asked <<- c(asked, path)
    if (!startsWith(path, "0000-0002-7523-5539/")) stop("cannot open the connection")
    ns <- c("person", "personal-details", "email", "address", "keyword", "researcher-url")
    xml <- paste0(
      "<person:person ", paste0("xmlns:", ns, '="http://www.orcid.org/ns/', ns, '"', collapse = " "), ">",
      "<person:name><personal-details:given-names>Lisa</personal-details:given-names>",
      "<personal-details:family-name>DeBruine</personal-details:family-name></person:name>",
      "<researcher-url:researcher-urls><researcher-url:researcher-url>",
      "<researcher-url:url>https://example.org</researcher-url:url>",
      "</researcher-url:researcher-url></researcher-url:researcher-urls>",
      "<email:emails><email:email><email:email>a@example.org</email:email></email:email>",
      "<email:email><email:email>b@example.org</email:email></email:email></email:emails>",
      "<address:addresses><address:address><address:country>GB</address:country>",
      "</address:address></address:addresses>",
      "<keyword:keywords><keyword:keyword><keyword:content>faces</keyword:content>",
      "</keyword:keyword></keyword:keywords></person:person>")
    rawConnection(charToRaw(xml))
  })

  orcid <- "0000-0002-7523-5539"
  person <- orcid_person(orcid)
  expect_equal(asked, "0000-0002-7523-5539/person")
  expect_equal(person$orcid, orcid)
  expect_equal(person$given, "Lisa")
  expect_equal(person$family, "DeBruine")
  expect_equal(person$country, "GB")
  expect_equal(person$email[[1]], c("a@example.org", "b@example.org"))
  expect_equal(person$keywords[[1]], "faces")
  expect_equal(person$urls[[1]], "https://example.org")

  # a person who cannot be read is a row with the error
  two <- orcid_person(c(orcid, "0000-0002-0247-239X"))
  expect_equal(two$error, c(NA, "cannot open the connection"))
})
