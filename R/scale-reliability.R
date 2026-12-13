# Reliability of the items of one scale
#
# Used by codebook_check for every scale it reports (definition$metacheck$
# reliability of the OpenScales record, see .osd_add_reliability()).

#' Reliability of the items of one scale
#'
#' Computed on the rows in which every item has a value. Items that correlate
#' negatively with the others (their loading on the first principal component
#' of the correlations has the sign of the minority, see .reversed_items())
#' are reversed first, as lowest + highest - x, the way authors score a scale
#' with reverse-worded items; `reversed` names them, and `alpha_as_stored`
#' gives Cronbach's alpha of the items as they are in the file. When the two
#' differ, reverse-worded items were not recoded in the file.
#'
#' * `alpha`: Cronbach's alpha, from the variances of the items and of their
#'   sum (Cronbach, 1951). For items of two values it equals KR-20.
#' * `alpha_standardized`: alpha of the standardized items, from the mean
#'   correlation between items: k r / (1 + (k - 1) r).
#' * `omega_total`: McDonald's omega total (McDonald, 1999) from a model with
#'   one factor fitted to the items' correlations by maximum likelihood
#'   (stats::factanal()): (sum of loadings)^2 / ((sum of loadings)^2 + sum of
#'   unique variances). Unlike alpha it does not assume that every item
#'   measures the factor equally well. NA when the model cannot be fitted,
#'   and for more than 100 items.
#' * `mean_r`: the mean correlation between items.
#' * `item_rest_r`: each item's correlation with the sum of the other items
#'   (after the reversal); a low or negative value marks an item that does
#'   not go with the rest.
#'
#' @param items a data frame of the scale's items (numbers, numbers with
#'   value labels, or text of numbers)
#' @param min_rows the fewest complete rows to compute anything on
#' @returns a list: n_items, n_complete, alpha, alpha_standardized,
#'   omega_total, mean_r, alpha_as_stored, reversed (item names),
#'   item_rest_r (named by item), dropped (items without variation), and
#'   note when nothing could be computed
#' @noRd
.scale_reliability <- function(items, min_rows = 10L) {
  num <- lapply(items, function(x) {
    if (inherits(x, "haven_labelled") || is.factor(x)) x <- as.vector(unclass(x))
    if (!is.numeric(x)) x <- suppressWarnings(as.numeric(as.character(x)))
    as.numeric(x)
  })
  X <- as.matrix(as.data.frame(num, check.names = FALSE))
  colnames(X) <- names(items)
  out <- list(n_items = ncol(X), n_complete = 0L, alpha = NA_real_,
              alpha_standardized = NA_real_, omega_total = NA_real_,
              mean_r = NA_real_, alpha_as_stored = NA_real_,
              reversed = character(0), item_rest_r = NULL, dropped = character(0))
  X <- X[stats::complete.cases(X), , drop = FALSE]
  out$n_complete <- nrow(X)
  if (nrow(X) < min_rows) {
    out$note <- sprintf("fewer than %d rows with a value for every item", min_rows)
    return(out)
  }
  varies <- apply(X, 2, stats::var) > 0
  out$dropped <- colnames(X)[!varies]
  X <- X[, varies, drop = FALSE]
  k <- ncol(X)
  if (k < 2) {
    out$note <- "fewer than two items that vary"
    return(out)
  }
  alpha_of <- function(M) {
    k / (k - 1) * (1 - sum(apply(M, 2, stats::var)) / stats::var(rowSums(M)))
  }
  out$alpha_as_stored <- alpha_of(X)
  rev <- .reversed_items(X)
  if (any(rev)) {
    X[, rev] <- sum(range(X)) - X[, rev]
    out$reversed <- colnames(X)[rev]
  }
  R <- stats::cor(X)
  out$alpha <- alpha_of(X)
  out$mean_r <- mean(R[upper.tri(R)])
  out$alpha_standardized <- k * out$mean_r / (1 + (k - 1) * out$mean_r)
  out$item_rest_r <- stats::setNames(vapply(seq_len(k), function(j)
    stats::cor(X[, j], rowSums(X[, -j, drop = FALSE])), numeric(1)), colnames(X))
  # omega needs a fitted factor model, which takes long for many items; a
  # block of more than 100 items is rarely one scale
  if (k >= 3 && k <= 100) {
    fa <- tryCatch(suppressWarnings(stats::factanal(covmat = R, factors = 1,
                                                    n.obs = nrow(X))),
                   error = function(e) NULL)
    if (!is.null(fa)) {
      l <- sum(fa$loadings[, 1])
      out$omega_total <- l^2 / (l^2 + sum(fa$uniquenesses))
    }
  }
  out
}

#' Parallel versions of a block of items
#'
#' A survey that shows the same questions in two or more versions (a desktop
#' and a mobile layout, or one per condition) stores each version in its own
#' columns, and each respondent answers one version. No row then has a value
#' for every item of the block, so nothing can be computed on the block as a
#' whole. Two items belong to the same version when at least half of the
#' respondents of the item with fewer respondents answered both. The block
#' holds parallel versions when this gives two or more versions with the
#' same number of items (at least two), each with at least `min_rows` rows in
#' which all of its items have a value.
#'
#' @param items a data frame of the block's items
#' @param min_rows the fewest complete rows each version needs
#' @param max_items blocks with more items are not checked (the comparison
#'   of every pair of items grows with the square of their number)
#' @returns a list of character vectors (the items of each version), or NULL
#'   when the block does not hold parallel versions
#' @noRd
.scale_versions <- function(items, min_rows = 10L, max_items = 200L) {
  k <- ncol(items)
  if (k < 4 || k > max_items) return(NULL)
  A <- !is.na(as.matrix(as.data.frame(lapply(items, function(x)
    if (is.list(x)) NA else x))))
  n_resp <- colSums(A)
  if (any(n_resp == 0)) return(NULL)
  both <- crossprod(A)
  link <- both >= 0.5 * outer(n_resp, n_resp, pmin)
  # versions: the groups of items connected by links
  grp <- seq_len(k)
  repeat {
    new <- apply(link, 1, function(l) min(grp[l]))
    if (identical(new, grp)) break
    grp <- new
  }
  parts <- unname(split(names(items), grp))
  if (length(parts) < 2 || length(unique(lengths(parts))) != 1 ||
      lengths(parts)[1] < 2) return(NULL)
  complete <- vapply(parts, function(p) sum(stats::complete.cases(items[p])), 1L)
  if (any(complete < min_rows)) return(NULL)
  parts
}
