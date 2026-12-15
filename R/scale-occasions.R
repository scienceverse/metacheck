# The occasions of a scale: the same items answered more than once (at waves,
# time points, rounds, trials, or for each of several stimuli), which a data
# file stores as one set of columns per occasion (B2I_happy_W1, B2I_happy_W3).
# codebook_check finds each such set as a scale of its own; the records of
# one scale's occasions are made one record (.osd_merge_occasions()), whose
# `_metacheck$occasions` lists each occasion with its own columns, and the
# RO-Crate describes each occasion's columns as a scale that points to that
# one record (.osd_occasion_views()).

# The words that, before a number, say the number counts a time or an
# occasion (W1, T0, Time_2, R8, day3, session2), and the words that are an
# occasion themselves (pre_happy, post_happy), compared without letter case.
.occasion_number_words <- c("w", "t", "r", "wave", "time", "timepoint", "tp", "round",
                            "day", "session", "sess", "trial", "block", "visit", "phase",
                            "occasion", "week", "month", "run")
.occasion_words <- c("pre", "post", "baseline", "followup", "fu", "before", "after")

# The pieces of a column name: runs of digits, runs of letters, and runs of
# anything else (B2I_happy_W1: "B", "2", "I", "_", "happy", "_", "W", "1").
.occasion_pieces <- function(x) regmatches(x, gregexpr("[0-9]+|[A-Za-z]+|[^A-Za-z0-9]+", x))

# Where the columns `a` and `b` of two scales differ as two occasions of one
# set of items: list(pos, a, b, word), or NULL. They do when both have the
# same number of columns (at least 2, none shared) and the columns pair one
# to one so that each pair differs in one piece only (.occasion_pieces()), at
# the same place, where all of `a` have one value and all of `b` another.
# `word` is the letters before that piece when it is a number (W for W1, Time
# for Time_2), else "".
.occasion_marker <- function(a, b) {
  if (length(a) < 2 || length(a) != length(b) || length(intersect(a, b))) return(NULL)
  pa <- .occasion_pieces(a)
  pb <- .occasion_pieces(b)
  nb <- lengths(pb)
  keyb <- vapply(pb, paste, "", collapse = "\x01")
  p1 <- pa[[1]]
  for (j in which(nb == length(p1))) {
    diff <- which(pb[[j]] != p1)
    if (length(diff) != 1) next
    pos <- diff
    va <- p1[pos]
    vb <- pb[[j]][pos]
    same_a <- all(vapply(pa, function(p) length(p) == length(p1) && p[pos] == va, logical(1)))
    if (!same_a) next
    swapped <- vapply(pa, function(p) { p[pos] <- vb; paste(p, collapse = "\x01") }, "")
    if (!setequal(swapped, keyb) || anyDuplicated(swapped)) next
    word <- ""
    if (grepl("^[0-9]+$", va)) {
      before <- if (pos > 1) p1[pos - 1] else ""
      if (!grepl("^[A-Za-z]+$", before) && pos > 2 && grepl("^[^A-Za-z0-9]{1,2}$", before))
        before <- p1[pos - 2]
      if (grepl("^[A-Za-z]+$", before)) word <- before
    }
    return(list(pos = pos, a = va, b = vb, word = word))
  }
  NULL
}

# The wording of the items `ids` of scale record `o`, NA where an item has
# none (its text is its column name), as its letters only (numbers and
# punctuation taken out), so that the wording of two occasions can be
# compared ("T0 - Have you bet" and "T1: have you bet" are one).
.occasion_wording <- function(o, ids) {
  tr <- o$translations$default %||% list()
  from_name <- unlist(o[["_metacheck"]]$item_text_from_column_name)
  w <- vapply(ids, function(i) {
    t <- tr[[i]]
    if (is.null(t) || !is.character(t) || !nzchar(t) || identical(t, i) || i %in% from_name)
      return(NA_character_)
    tolower(trimws(gsub("[^\\p{L}]+", " ", t, perl = TRUE)))
  }, character(1))
  unname(w)
}

# Whether two scale records `a` and `b` (OSD lists) are occasions of one
# scale: their columns differ as two occasions (.occasion_marker()) and
# either the difference names a time or an occasion (a number after one of
# .occasion_number_words, or two of .occasion_words), or every item has
# wording in both, the items of each have different wordings (an instruction
# repeated as every item's text says nothing of which item it is), and the
# wordings pair up the same without their numbers. Returns the marker (see
# .occasion_marker()) with `timed` (whether the difference names a time or
# an occasion), or NULL.
.occasion_pair <- function(a, b) {
  ia <- vapply(a$definition$items %||% list(), function(it) as.character(it$id %||% ""), "")
  ib <- vapply(b$definition$items %||% list(), function(it) as.character(it$id %||% ""), "")
  m <- .occasion_marker(ia, ib)
  if (is.null(m)) return(NULL)
  timed <- if (nzchar(m$word)) tolower(m$word) %in% .occasion_number_words else
    all(tolower(c(m$a, m$b)) %in% .occasion_words)
  m$timed <- timed
  if (timed) return(m)
  # the columns of b in the order of a's items
  key <- function(x, v) vapply(.occasion_pieces(x), function(p) { p[m$pos] <- v; paste(p, collapse = "\x01") }, "")
  ib <- ib[match(key(ia, m$b), key(ib, m$b))]
  wa <- .occasion_wording(a, ia)
  wb <- .occasion_wording(b, ib)
  if (!anyNA(wa) && !anyNA(wb) && !anyDuplicated(wa) && identical(wa, wb)) m else NULL
}

# How well a record is named, to choose the record that stands for all
# occasions: a known instrument, then one named in the paper, ..., unnamed.
.occasion_name_rank <- function(o) {
  name <- o$definition$scale_info$name %||% ""
  if (!length(name) || is.na(name[1]) || !nzchar(name[1])) return(9L)
  src <- o[["_metacheck"]]$scale_source %||% ""
  r <- match(src, c("dictionary", "matched", "task_matched", "manuscript",
                    "topic", "self_generated", "column_names"))
  if (is.na(r)) 7L else r
}

# The scale records `osds` (codebook_check's scales_osd) with the records of
# one scale's occasions (.occasion_pair(), also through others: W1 with W3,
# W3 with W5) made one. That record is the best named of them
# (.occasion_name_rank(), else the first), with `_metacheck$occasions`: for
# each occasion, in the order of their labels, its label (the pieces of its
# column names in which the occasions differ, as W1 or T0), its columns in
# the order of the record's items, and its own source_files, reliability,
# reliability_by_file, evidence, rule_p and rule_sources. Records with the
# same columns (one set stored in several files) are one occasion, with the
# files of all. An occasion that is joined to the others only by its wording
# and shares no data file with them is the same scale under other column
# names in another file, not another occasion: it has no label. Records are
# compared only with records of as many items, so the work grows with the
# number of records of one size, not with the number of columns.
.osd_merge_occasions <- function(osds) {
  if (length(osds) < 2) return(osds)
  ids <- lapply(osds, function(o) vapply(o$definition$items %||% list(),
                                         function(it) as.character(it$id %||% ""), ""))
  n <- lengths(ids)
  parent <- seq_along(osds)
  find <- function(i) { while (parent[i] != i) i <- parent[i]; i }
  marks <- list()
  for (size in unique(n[n >= 2])) {
    at <- which(n == size)
    if (length(at) < 2) next
    for (x in seq_along(at)[-length(at)]) for (y in (x + 1L):length(at)) {
      i <- at[x]; j <- at[y]
      m <- .occasion_pair(osds[[i]], osds[[j]])
      if (is.null(m)) next
      marks[[length(marks) + 1L]] <- list(i = i, j = j, pos = m$pos, timed = m$timed)
      ri <- find(i); rj <- find(j)
      if (ri != rj) parent[max(ri, rj)] <- min(ri, rj)
    }
  }
  if (!length(marks)) return(osds)
  root <- vapply(seq_along(osds), find, integer(1))
  linked <- unique(root[unlist(lapply(marks, function(k) c(k$i, k$j)))])
  # a record with the same columns as one of a scale's occasions (the same
  # set in another file, which codebook_check kept apart) is that occasion
  colkey <- vapply(ids, function(x) paste(sort(x), collapse = "\x01"), "")
  for (i in which(!root %in% linked & n >= 2)) {
    j <- which(colkey == colkey[i] & root %in% linked)[1]
    if (!is.na(j)) root[i] <- root[j]
  }
  timed_in <- unlist(lapply(Filter(function(k) isTRUE(k$timed), marks), function(k) c(k$i, k$j)))
  files_of <- function(i) unlist(osds[[i]][["_metacheck"]]$source_files)
  rel_by_file <- function(mc) mc$reliability_by_file %||%
    (if (!is.null(mc$reliability$file)) stats::setNames(list(mc$reliability), mc$reliability$file))
  drop <- integer(0)
  for (g in linked) {
    members <- which(root == g)
    pos <- sort(unique(unlist(lapply(Filter(function(k) k$i %in% members, marks), `[[`, "pos"))))
    keys <- lapply(members, function(i) vapply(.occasion_pieces(ids[[i]]), function(p) {
      p[pos[pos <= length(p)]] <- "\x01"; paste(p, collapse = "\x02")
    }, ""))
    main <- members[order(vapply(osds[members], .occasion_name_rank, integer(1)), members)[1]]
    k0 <- keys[[match(main, members)]]
    # an occasion whose columns do not pair with the main record's stays apart
    fits <- vapply(keys, function(k) setequal(k, k0) && !anyDuplicated(k), logical(1))
    members <- members[fits]
    keys <- keys[fits]
    # one occasion per set of columns: its best named record (the main record
    # for its own set), with the files of all its records
    sets <- split(seq_along(members), colkey[members])
    if (length(sets) < 2) next
    occ <- lapply(sets, function(ks) {
      ks <- ks[order(members[ks] != main, vapply(osds[members[ks]], .occasion_name_rank, integer(1)), members[ks])]
      i <- members[ks[1]]
      mc <- osds[[i]][["_metacheck"]] %||% list()
      rb <- do.call(c, lapply(members[ks], function(m) rel_by_file(osds[[m]][["_metacheck"]])))
      rb <- rb[!duplicated(names(rb))]
      list(i = i, key = keys[[ks[1]]], all = members[ks],
           files = unique(unlist(lapply(members[ks], files_of))),
           mc = mc, rb = if (length(rb) > 1) rb else mc$reliability_by_file)
    })
    # the pieces in which the occasions differ, a number with the letters
    # before it (W1, Time_2), as the occasion's label; none for a set joined
    # only by its wording that shares no data file with the others (the same
    # scale under other column names in another file)
    label <- function(o) {
      shares <- any(o$files %in% unlist(lapply(Filter(function(x) !identical(x$i, o$i), occ), `[[`, "files")))
      if (!any(o$all %in% timed_in) && !shares) return("")
      p <- .occasion_pieces(ids[[o$i]][1])[[1]]
      vapply(pos, function(q) {
        if (!grepl("^[0-9]+$", p[q]) || q < 2) return(p[q])
        if (grepl("^[A-Za-z]+$", p[q - 1])) return(paste0(p[q - 1], p[q]))
        if (q > 2 && grepl("^[^A-Za-z0-9]{1,2}$", p[q - 1]) && grepl("^[A-Za-z]+$", p[q - 2]))
          return(paste0(p[q - 2], p[q - 1], p[q]))
        p[q]
      }, "") |> paste(collapse = " ")
    }
    labels <- vapply(occ, label, "")
    num <- suppressWarnings(as.numeric(gsub("[^0-9]+", "", labels)))
    # (in the order of time: pre and before before post and after)
    when <- match(tolower(labels), .occasion_words)
    when <- c(1, 2, 1, 3, 3, 1, 2)[when]
    ord <- order(!nzchar(labels), when, gsub("[0-9]+", "", labels), num, labels,
                 vapply(occ, function(o) o$i != main, logical(1)))
    occasions <- lapply(ord, function(k) {
      o <- occ[[k]]
      Filter(Negate(is.null), list(
        label = if (nzchar(labels[k])) labels[k],
        columns = as.list(ids[[o$i]][match(k0, o$key)]), source_files = as.list(o$files),
        reliability = o$mc$reliability, reliability_by_file = o$rb,
        evidence = o$mc$evidence, rule_p = o$mc$rule_p, rule_sources = o$mc$rule_sources))
    })
    osds[[main]][["_metacheck"]]$occasions <- occasions
    drop <- c(drop, setdiff(members, main))
  }
  if (length(drop)) osds[-drop] else osds
}

# The scale records `osds` as the RO-Crate describes them: a record with
# occasions (.osd_merge_occasions()) as one record per occasion, with that
# occasion's columns as its items and its own source_files, reliability,
# evidence and rule, and attributes "occasion" (its label) and "osd" (the
# record itself, which every occasion points to); other records as they are.
.osd_occasion_views <- function(osds) {
  out <- list()
  for (o in osds %||% list()) {
    occ <- o[["_metacheck"]]$occasions
    if (!length(occ)) {
      out[[length(out) + 1L]] <- o
      next
    }
    for (oc in occ) {
      v <- o
      cols <- unlist(oc$columns)
      v$definition$items <- lapply(seq_along(cols), function(k) {
        it <- o$definition$items[[k]]
        it$id <- cols[k]
        it
      })
      mc <- o[["_metacheck"]]
      mc$occasions <- NULL
      for (f in c("source_files", "reliability", "reliability_by_file", "evidence",
                  "rule_p", "rule_sources")) mc[f] <- list(oc[[f]])
      v[["_metacheck"]] <- Filter(Negate(is.null), mc)
      attr(v, "occasion") <- oc$label   # NULL for the same scale in another file
      attr(v, "osd") <- o
      out[[length(out) + 1L]] <- v
    }
  }
  out
}
