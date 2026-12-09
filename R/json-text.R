# Fast JSON text for the metadata files (ro-crate-metadata.json).

# JSON text of `obj` as jsonlite::toJSON(obj, auto_unbox = TRUE, na = "null",
# null = "null", digits = 4) writes it, compact. jsonlite decides how to write
# every value by itself (an S4 method per value), which takes 3 to 5 ms for
# each variable of an RO-Crate (74 s for the 21,791 variables of ResearchBox
# 6652). Here jsonlite formats all numbers in one call and all strings in one
# call, and only the brackets and commas are put around them value by value.
# Handles what the metadata holds: lists (named: an object; unnamed: an
# array), NULL, and character, numeric, integer and logical vectors.
.json_text <- function(obj, digits = 4) {
  pick <- function(test) rapply(list(obj), function(v) if (test(v)) unclass(v), classes = "ANY", how = "unlist")
  num <- pick(is.double)
  int <- pick(is.integer)
  chr <- pick(is.character)
  num_txt <- if (length(num)) {
    j <- as.character(jsonlite::toJSON(unname(num), digits = digits, na = "null"))
    strsplit(substr(j, 2, nchar(j) - 1), ",", fixed = TRUE)[[1]]
  } else character(0)
  int_txt <- if (length(int)) {
    j <- as.character(jsonlite::toJSON(unname(int), na = "null"))
    strsplit(substr(j, 2, nchar(j) - 1), ",", fixed = TRUE)[[1]]
  } else character(0)
  chr_txt <- .json_strings(unname(chr))
  at <- new.env(parent = emptyenv()); at$n <- 0L; at$i <- 0L; at$c <- 0L
  take <- function(type, k) {
    if (type == "n") { i <- at$n + seq_len(k); at$n <- at$n + k; num_txt[i] }
    else if (type == "i") { i <- at$i + seq_len(k); at$i <- at$i + k; int_txt[i] }
    else { i <- at$c + seq_len(k); at$c <- at$c + k; chr_txt[i] }
  }
  # the keys of objects as JSON strings, each escaped once (most repeat)
  key_txt <- character(0)
  keys <- function(nm) {
    k <- key_txt[nm]
    if (anyNA(k)) {
      new <- unique(nm[is.na(k)])
      key_txt[new] <<- .json_strings(new)
      k <- key_txt[nm]
    }
    k
  }
  walk <- function(x) {
    if (is.null(x)) return("null")
    if (is.list(x)) {
      nm <- names(x)
      # Empty list: paste0(character(0), ":", character(0)) would give ":" (U270)
      if (!length(x)) return(if (is.null(nm)) "[]" else "{}")
      parts <- vapply(x, walk, character(1), USE.NAMES = FALSE)
      # a missing or empty name is written as the position, as jsonlite does
      if (!is.null(nm) && !all(nzchar(nm) & !is.na(nm))) {
        no <- !nzchar(nm) | is.na(nm)
        nm[no] <- as.character(which(no))
      }
      if (!is.null(nm))
        return(paste0("{", paste0(keys(nm), ":", parts, collapse = ","), "}"))
      return(paste0("[", paste(parts, collapse = ","), "]"))
    }
    v <- if (is.integer(x)) take("i", length(x))
         else if (is.double(x)) take("n", length(x))
         else if (is.character(x)) take("c", length(x))
         else if (is.logical(x)) ifelse(is.na(x), "null", ifelse(x, "true", "false"))
         else stop("no JSON for a value of class ", class(x)[1])
    if (length(x) == 1 && !inherits(x, "AsIs")) v else paste0("[", paste(v, collapse = ","), "]")
  }
  out <- walk(obj)
  # every value used once, in the order collected: else the text is wrong
  if (at$n != length(num_txt) || at$i != length(int_txt) || at$c != length(chr_txt))
    stop("the values of the object could not be matched to the JSON text")
  out
}

# Strings as JSON string literals, escaped as jsonlite escapes them; NA is null.
.json_strings <- function(x) {
  if (!length(x)) return(character(0))
  out <- enc2utf8(x)
  special <- !is.na(out) & grepl("[\"\\\\[:cntrl:]]", out, useBytes = TRUE)
  if (any(special)) {
    j <- vapply(out[special], function(s) as.character(jsonlite::toJSON(s, auto_unbox = TRUE)),
                character(1), USE.NAMES = FALSE)
    out[special] <- substr(j, 2, nchar(j) - 1)
  }
  out <- paste0("\"", out, "\"")
  out[is.na(x)] <- "null"
  out
}
