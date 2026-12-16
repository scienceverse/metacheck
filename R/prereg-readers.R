# The registries whose registrations prereg_check reads, by their read_via
# in inst/extdata/prereg_registries.tsv: for each, the function that reads
# its registrations (a table of registration_ids() rows in, the rows with
# the fields added out, with `error`), and the function that writes its part
# of the report. A reader for another registry is added here.
.prereg_readers <- function() {
  list(
    ctgov = list(info = ctgov_info, report = .prereg_ctgov_report),
    prospero = list(info = prospero_info, report = .prereg_prospero_report)
  )
}
