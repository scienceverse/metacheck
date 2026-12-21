# api.R
# Plumber API for metacheck
# Accepts bibr JSON uploads for single-paper analysis

library(plumber)
library(metacheck)

source("utils/helpers.R", local = TRUE)

# --- LLM configuration (env-driven, per-deploy) -----------------------------
if (configure_llm()) {
  logger::log_info("LLM enabled: {metacheck::llm_model()}")
} else {
  logger::log_info("No local model or Gemini key configured. LLM modules will use fallbacks.")
}

#* @apiTitle metacheck API
#* @apiDescription API for analyzing academic papers. Upload bibr JSON (from the bibr extraction pipeline) to extract metadata, authors, references, and run metacheck modules.

#* @plumber
function(pr) {
  # Paper analysis endpoints - upload bibr JSON to analyze.
  #
  # The restricted parser set is load-bearing: each handler parses the
  # multipart upload itself (parse_upload(), utils/helpers.R, which reads
  # req$bodyRaw with webutils::parse_http(), in any order of a part's headers,
  # #498) and reads the file with .read_bibr. "multi" must stay registered —
  # plumber's body-read step fills req$bodyRaw, and without it the handler sees
  # an empty body and every upload fails (the "none" parser breaks exactly this
  # way). Restricting the inner parsers
  # to "octet" keeps file parts as raw bytes: with plumber's defaults the
  # application/json file part (the Content-Type clients set for a .json
  # upload) would be JSON-parsed a *second* time — wasteful on payloads up to
  # the 50MB cap — and a malformed body would throw an uncaught 500 in
  # plumber's parse phase, before the handler's read_paper()/error_response()
  # can turn it into a clean 400.
  plumber::pr_set_serializer(pr, plain_json_serializer())
  paper_pr <- plumber::pr("endpoints/paper.R")
  plumber::pr_set_parsers(paper_pr, c("multi", "octet"))
  plumber::pr_set_serializer(paper_pr, plain_json_serializer())
  plumber::pr_mount(pr, "/paper", paper_pr)
}

#* Health check endpoint
#* @get /health
function() {
  list(status = "ok", timestamp = Sys.time())
}
