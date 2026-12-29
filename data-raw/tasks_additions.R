# Tasks that the Cognitive Atlas does not list (dot-probe task, self-paced
# reading task, dictator game), written by hand in data-raw/tasks_additions.csv
# (name, acronym, description) and appended to `tasks`. The Atlas stays the
# starting point: a name that `tasks` or `scales` already has is not added.
#
# Sourced at the end of data-raw/tasks.R. To add names without harvesting the
# Atlas again:
#   load("data/tasks.rda"); load("data/scales.rda")
#   source("data-raw/tasks_additions.R")
#   usethis::use_data(tasks, overwrite = TRUE, compress = "xz")
#
# The added rows have source "metacheck" and an empty atlas_id and url.

additions <- utils::read.csv(file.path("data-raw", "tasks_additions.csv"),
                             colClasses = "character", encoding = "UTF-8")
if (!"source" %in% names(tasks)) tasks$source <- "cognitive_atlas"
# (a second run replaces the earlier additions)
tasks <- tasks[tasks$source == "cognitive_atlas", , drop = FALSE]

# the same name with or without "task", "test", "paradigm" is the same task
add_key <- function(x) {
  x <- gsub("\\b(task|test|paradigm|procedure)s?\\b", "", tolower(x))
  gsub("[^a-z0-9]", "", x)
}
known <- c(add_key(tasks$name), add_key(scales$name))
additions <- additions[!add_key(additions$name) %in% known &
                         !duplicated(add_key(additions$name)), , drop = FALSE]

added <- data.frame(
  code = toupper(gsub("^-+|-+$", "", gsub("[^A-Za-z0-9]+", "-", additions$name))),
  name = additions$name,
  acronym = additions$acronym,
  atlas_id = "",
  description = additions$description,
  citation = "",
  pmid = "",
  url = "",
  n_conditions = 0L,
  n_contrasts = 0L,
  n_computable = 0L,
  indicators = "",
  text_ok = TRUE,
  source = "metacheck"
)
tasks <- rbind(tasks, added[names(tasks)])
rownames(tasks) <- NULL
message(sprintf("tasks: %d added by hand (data-raw/tasks_additions.csv)", nrow(added)))
