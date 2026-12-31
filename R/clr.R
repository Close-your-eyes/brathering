#' Centered log-ratio calculation
#'
#' Transform the positive components of each composition using the log of
#' each component minus the mean log of the positive components. Inputs do
#' not need to sum to one. As a zero-preserving extension of ordinary CLR,
#' zeros are returned unchanged and excluded from the mean; missing values
#' are likewise preserved and excluded. Negative and infinite values are
#' not supported.
#'
#' @param x A numeric vector, matrix or numeric data frame.
#' @param margin For two-dimensional inputs, 1 transforms rows and 2
#'   transforms columns.
#' @returns A numeric vector, matrix or data frame of the same shape as `x`.
#' @export
#' @md
#'
#' @examples
#' clr(c(0.2, 0.3, 0.5))
#' clr(c(NA, 0.2, NA, 0.3, 0, 0.5, 0))
#' clr(rbind(c(2, 3, 5), c(3, 3, 4)))
clr <- function(x, margin = 1) {
    if (!is.numeric(margin) || is.complex(margin) || length(margin) != 1L || is.na(margin) ||
        !margin %in% c(1, 2)) {
        stop("margin must be 1 (rows) or 2 (columns).", call. = FALSE)
    }

    isdf <- is.data.frame(x)
    if (isdf || length(dim(x)) == 2L) x <- as.matrix(x)
    if ((!is.null(dim(x)) && !is.matrix(x)) || !is.numeric(x) || is.complex(x)) {
        stop("x must be a real numeric vector or matrix.", call. = FALSE)
    }
    if (any(is.infinite(x)) || any(x < 0, na.rm = TRUE)) {
        stop("x must contain only nonnegative finite values or NA.", call. = FALSE)
    }

    clr_base <- function(v) {
        out <- as.double(v)
        names(out) <- names(v)
        positive <- which(!is.na(v) & v > 0)
        logs <- log(v[positive])
        if (length(logs)) out[positive] <- logs - mean(logs)
        out
    }

    if (is.null(dim(x))) return(clr_base(x))

    # Allocate the output in its original shape, including singleton and
    # empty dimensions. Index the requested margin without transposing x.
    out <- x * 1.0
    if (margin == 1) {
        for (i in seq_len(nrow(x))) out[i, ] <- clr_base(x[i, ])
    } else {
        for (i in seq_len(ncol(x))) out[, i] <- clr_base(x[, i])
    }
    if (isdf) out <- as.data.frame(out, optional = TRUE)
    out
}
