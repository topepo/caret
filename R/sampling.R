#' Down- and Up-Sampling Imbalanced Data
#'
#' `downSample` will randomly sample a data set so that all classes have the
#' same frequency as the minority class. `upSample` samples with replacement to
#' make the class distributions equal
#'
#' Simple random sampling is used to down-sample for the majority class(es).
#' Note that the minority class data are left intact and that the samples will
#' be re-ordered in the down-sampled version.
#'
#' For up-sampling, all the original data are left intact and additional
#' samples are added to the minority classes with replacement.
#'
#' @aliases downSample upSample
#' @param x a matrix or data frame of predictor variables
#' @param y a factor variable with the class memberships
#' @param list should the function return `list(x, y)` or bind `x` and `y`
#'   together? If `FALSE`, the output will be coerced to a data frame.
#' @param yname if `list = FALSE`, a label for the class column
#' @return Either a data frame or a list with elements `x` and `y`.
#' @author Max Kuhn
#' @keywords utilities
#' @examples
#'
#' ## A ridiculous example...
#' data(oil)
#' table(oilType)
#' downSample(fattyAcids, oilType)
#'
#' upSample(fattyAcids, oilType)
#'
#' @export downSample
downSample <- function(x, y, list = FALSE, yname = "Class") {
  if (!is.data.frame(x)) {
    x <- as.data.frame(x, stringsAsFactors = TRUE)
  }
  if (!is.factor(y)) {
    warning(
      "Down-sampling requires a factor variable as the response. The original data was returned."
    )
    return(list(x = x, y = y))
  }

  minClass <- min(table(y))
  groups <- sampling_groups(x, y)
  rows <- lapply(groups, function(i) i[sample.int(length(i), minClass)])
  rows <- unlist(rows, use.names = FALSE)
  x <- x[rows, , drop = FALSE]
  rownames(x) <- NULL
  y <- y[rows]
  if (list) {
    ## `x` was coerced to a data frame on the way in, so it stays one here
    out <- list(x = x, y = y)
  } else {
    out <- cbind(x, y)
    colnames(out)[ncol(out)] <- yname
  }
  out
}


#' @export
upSample <- function(x, y, list = FALSE, yname = "Class") {
  if (!is.data.frame(x)) {
    x <- as.data.frame(x, stringsAsFactors = TRUE)
  }
  if (!is.factor(y)) {
    warning(
      "Up-sampling requires a factor variable as the response. The original data was returned."
    )
    return(list(x = x, y = y))
  }

  maxClass <- max(table(y))
  groups <- sampling_groups(x, y)
  rows <- lapply(groups, function(i) {
    extra <- maxClass - length(i)
    if (extra > 0 && length(i) > 0) {
      i <- c(i, i[sample.int(length(i), extra, replace = TRUE)])
    }
    i
  })
  rows <- unlist(rows, use.names = FALSE)
  x <- x[rows, , drop = FALSE]
  rownames(x) <- NULL
  y <- y[rows]
  if (list) {
    ## `x` was coerced to a data frame on the way in, so it stays one here
    out <- list(x = x, y = y)
  } else {
    out <- cbind(x, y)
    colnames(out)[ncol(out)] <- yname
  }
  out
}

sampling_groups <- function(x, y) {
  if (length(y) != nrow(x)) {
    stop("The number of rows in x must match the length of y.")
  }
  split(seq_along(y), y)
}
