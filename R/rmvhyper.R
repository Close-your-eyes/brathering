#' Generate Multivariate Hypergeometric Draws
#'
#' Sample marble counts from an urn containing any number of marble types.
#' Sampling is without replacement within each draw. The urn is reset to its
#' original contents before the next draw.
#'
#' @param nn A single non-negative whole number giving the number of independent
#'   draws to generate.
#' @param marbles A non-empty named numeric vector of non-negative whole counts.
#'   Each element gives the number of marbles of one type in the urn. Names must
#'   be unique, non-missing, and non-empty.
#' @param k A single non-negative whole number giving the number of marbles
#'   picked in each draw. Must not exceed the total number of marbles in the urn.
#'
#' @details Each marble type is sampled conditionally using
#'   \code{stats::rhyper()}. The last type receives the remaining picks.
#'   Set \code{k = 2} for pairs, \code{k = 3} for triplets, or use a larger value
#'   for larger multiplets. Use \code{set.seed()} for reproducible results.
#'
#' @return A numeric matrix with \code{nn} rows and one column per marble type.
#'   Column names match \code{names(marbles)}. Each row contains non-negative
#'   whole counts that sum to \code{k}. A zero value of \code{nn} returns a matrix
#'   with zero rows and the same named columns.
#'
#' @seealso \code{\link{mvhyper_frequencies}}, \code{\link[stats]{rhyper}}
#'
#' @examples
#' set.seed(123)
#' urn <- c(red = 10, blue = 7, green = 4)
#'
#' # Generate pairs and count how often each distinct pair occurs.
#' pairs <- rmvhyper(nn = 1000, marbles = urn, k = 2)
#' head(pairs)
#' mvhyper_frequencies(pairs)
#'
#' # Use k = 3 for triplets.
#' triplets <- rmvhyper(nn = 1000, marbles = urn, k = 3)
#' mvhyper_frequencies(triplets)
#'
#' @export
rmvhyper <- function(nn, marbles, k) {
  valid_counts <- function(x) {
    is.numeric(x) && !is.complex(x) && is.null(dim(x)) &&
      all(is.finite(x) & x >= 0 & x == floor(x))
  }
  if (length(nn) != 1L || !valid_counts(nn))
    stop("nn must be one non-negative whole number.")
  if (!length(marbles) || !valid_counts(marbles))
    stop("marbles must be a non-empty numeric vector of non-negative whole counts.")
  nm <- names(marbles)
  if (is.null(nm) || anyNA(nm) || any(!nzchar(nm)) || anyDuplicated(nm))
    stop("marbles must have unique, non-empty names.")
  total <- sum(marbles)
  if (!is.finite(total))
    stop("The total number of marbles must be finite.")
  if (length(k) != 1L || !valid_counts(k) || k > total)
    stop("k must be one whole number between zero and the total urn count.")

  result <- matrix(0, nrow = nn, ncol = length(marbles),
                   dimnames = list(NULL, nm))
  if (nn == 0L) return(result)

  left <- rep(k, nn)
  for (j in seq_len(length(marbles) - 1L)) {
    result[, j] <- stats::rhyper(nn, marbles[j], total - marbles[j], left)
    left <- left - result[, j]
    total <- total - marbles[j]
  }
  result[, length(marbles)] <- left
  result
}

#' Count Observed Multivariate Hypergeometric Outcomes
#'
#' Count how often each distinct row of marble counts occurs, treating different
#' picking orders with the same marble counts as the same outcome.
#'
#' @param draws A numeric matrix of finite, non-negative whole counts, typically
#'   returned by \code{\link{rmvhyper}}. Must have at least one column, with unique,
#'   non-missing, non-empty column names.
#'
#' @return A data frame with one row per observed outcome. The original columns
#'   contain numeric marble counts. An additional numeric column named
#'   \code{frequency} contains the number of occurrences. A character column
#'   named \code{outcome} labels each outcome, for example \code{"red+blue"} or
#'   \code{"red+red+blue"}. Labels follow the input column order and repeat each
#'   marble name according to its count. For an outcome with no marbles, the
#'   label is an empty string. If an added column name is already in use, a
#'   numeric suffix makes it unique. Unobserved outcomes are omitted. Input with
#'   zero rows returns zero rows with both additional columns.
#'
#' @seealso \code{\link{rmvhyper}}
#'
#' @examples
#' draws <- rbind(
#'   c(red = 1, blue = 1),
#'   c(red = 2, blue = 0),
#'   c(red = 1, blue = 1)
#' )
#' frequencies <- mvhyper_frequencies(draws)
#' frequencies
#' frequencies[, c("outcome", "frequency")]
#'
#' @export
mvhyper_frequencies <- function(draws) {
    if (!is.matrix(draws) || !is.numeric(draws) || is.complex(draws) ||
        ncol(draws) == 0L ||
        any(!is.finite(draws) | draws < 0 | draws != floor(draws)))
        stop("draws must be a numeric matrix of finite, non-negative whole counts.")
    nm <- colnames(draws)
    if (is.null(nm) || anyNA(nm) || any(!nzchar(nm)) || anyDuplicated(nm))
        stop("draws must have unique, non-empty column names.")

    output_names <- make.unique(c(nm, "frequency", "outcome"))
    if (nrow(draws) == 0L) {
        result <- as.data.frame(draws, optional = TRUE)
        result[[ncol(draws) + 1L]] <- numeric(0)
        result[[ncol(draws) + 2L]] <- character(0)
        names(result) <- output_names
        return(result)
    }

    result <- stats::aggregate(
        list(frequency = rep.int(1L, nrow(draws))),
        by = as.data.frame(draws, optional = TRUE),
        FUN = sum
    )
    counts <- as.matrix(result[seq_along(nm)])
    result[[ncol(result) + 1L]] <- apply(counts, 1L, function(x) {
        paste(rep(nm, times = x), collapse = "+")
    })
    names(result) <- output_names
    rownames(result) <- NULL
    result
}
