# bibr export schema 12.6: bibr-export-v12.6.schema.json is a copy of bibr's
# strict (producer) schema for 12.6, docs/schema/bibr-export-v12.schema.json,
# with everything metacheck reads from a publisher's XML (the tables
# supplement, subject, related, contributor, review and review_text, the
# dates, copyright, statements and counts of the metadata, affiliation.ror,
# funding.funder_doi and recipients, bib.relation, figure.alt_text and
# image_file, table.header_rows), from bibr's branch
# schema-12-6-all-publisher-fields. publisher_xml_12_6.json and
# publisher_xml_full_12_6.json are bibr's conformance examples
# (tests/fixtures/schema_conformance/valid/from_publisher_xml.json and
# publisher_xml.json).

# Validate a JSON file against the strict bibr 12.6 schema (needs jsonvalidate)
expect_valid_bibr126 <- function(path) {
  schema <- testthat::test_path("fixtures", "bibr12",
                                "bibr-export-v12.6.schema.json")
  valid <- jsonvalidate::json_validate(path, schema, engine = "ajv",
                                       verbose = TRUE, greedy = TRUE)
  errors <- attr(valid, "errors")
  details <- if (is.null(errors)) "" else
    paste(utils::head(paste(errors$instancePath, errors$message), 10),
          collapse = "\n")
  testthat::expect(isTRUE(as.vector(valid)),
                   paste(basename(path), "is not valid bibr 12.6:\n", details))
  invisible(path)
}
