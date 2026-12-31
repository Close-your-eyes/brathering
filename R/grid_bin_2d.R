#' Aggregate 2D coordinates onto a regular square grid
#'
#' Assigns observations to their nearest position on a regular
#' two-dimensional square grid and aggregates their associated
#' numeric values.
#'
#' @param x A data frame or matrix with three numeric columns
#'   in the following order: x-coordinate, y-coordinate, and
#'   color value.
#' @param bins Numeric. Desired approximate number of grid positions.
#'   Values between 0 and 1 specify a fraction of the total number
#'   of input observations. Values greater than or equal to 1
#'   specify an absolute number of grid positions.
#'   Default is 1000.
#' @param mode Character. Method for determining the grid resolution:
#'   \describe{
#'     \item{\code{occupied}}{Target the number of occupied grid
#'       positions, excluding empty bins.}
#'     \item{\code{theoretical}}{Target the total number of grid
#'       positions across the rectangular bounding box, including
#'       empty bins.}
#'   }
#' @param FUN Function or character string specifying the aggregation
#'   function applied to the color values within each bin.
#'   Must return a single numeric value. Default is \code{mean}.
#' @param na_rm Logical. Whether to remove missing color values before
#'   aggregation. Default is TRUE.
#' @param ... Additional arguments passed to \code{FUN}.
#'
#' @details
#' Grid spacing is identical in both coordinate dimensions.
#' The spacing is determined iteratively to approximate the
#' requested number of grid positions.
#'
#' Each observation is assigned to exactly one grid position.
#' Empty bins are omitted from the output regardless of
#' \code{mode}. Bins containing only missing color values
#' return NA when \code{na_rm = TRUE}.
#'
#' The requested number of grid positions is approximate because
#' not every number of bins can be achieved with a square grid.
#'
#' @return A data frame containing the following columns:
#'   \describe{
#'     \item{x}{X-coordinate of the grid position.}
#'     \item{y}{Y-coordinate of the grid position.}
#'     \item{color}{Aggregated color value.}
#'     \item{n}{Number of observations assigned to the bin.}
#'   }
#'   Additional attributes include \code{grid_spacing},
#'   \code{n_occupied}, and \code{n_theoretical}.
#'
#' @export
#'
#' @examples
#' set.seed(1)
#'
#' x <- data.frame(
#'   x = rnorm(1000),
#'   y = rnorm(1000),
#'   color = runif(1000)
#' )
#'
#' grid_bin_2d(x, bins = 100)
#' grid_bin_2d(x, bins = 100, mode = "theoretical")
#' grid_bin_2d(x, bins = 100, FUN = median)
#' grid_bin_2d(x, bins = 100, FUN = quantile, probs = 0.9)
grid_bin_2d <- function(x,
                        bins = 1000,
                        mode = c("occupied", "theoretical"),
                        FUN = mean,
                        na_rm = TRUE,
                        ...) {

    mode <- match.arg(mode)
    FUN <- match.fun(FUN)

    # Validate input
    stopifnot(is.data.frame(x) || is.matrix(x))

    x <- as.data.frame(x)

    stopifnot(
        ncol(x) == 3L,
        nrow(x) > 0L,
        all(vapply(x, is.numeric, logical(1))),
        length(bins) == 1L,
        is.numeric(bins),
        is.finite(bins),
        bins > 0,
        bins < 1 || bins == floor(bins),
        is.logical(na_rm),
        length(na_rm) == 1L,
        !is.na(na_rm)
    )

    xy <- as.matrix(x[, 1:2, drop = FALSE])
    color <- x[[3L]]

    stopifnot(all(is.finite(xy)))

    # Center coordinates
    origin <- apply(xy, 2, function(v) mean(range(v)))
    z <- sweep(xy, 2, origin, "-")

    z_min <- apply(z, 2, min)
    z_max <- apply(z, 2, max)
    span <- max(z_max - z_min)

    # Assign observations to nearest grid positions
    indices <- function(h) {
        floor(z / h + 0.5)
    }

    # Count all possible grid positions
    theoretical_count <- function(h) {
        lower <- floor(z_min / h + 0.5)
        upper <- floor(z_max / h + 0.5)

        prod(upper - lower + 1)
    }

    # Select grid counting method
    grid_count <- switch(
        mode,
        occupied = function(h) nrow(unique(indices(h))),
        theoretical = theoretical_count
    )

    # Convert fractional grid resolution to absolute count
    if (bins < 1) {
        bins <- max(1, round(bins * nrow(x)))
    }

    target <- if (mode == "occupied") {
        min(bins, nrow(unique(xy)))
    } else {
        bins
    }

    # Adapt grid spacing
    if (span == 0) {

        h <- 1

    } else {

        lo <- span * 1e-12
        hi <- 2 * span

        h <- hi
        best_error <- abs(grid_count(h) - target)

        for (i in seq_len(30)) {

            if (best_error == 0) break

            mid <- exp((log(lo) + log(hi)) / 2)
            k <- grid_count(mid)
            error <- abs(k - target)

            if (error < best_error) {
                h <- mid
                best_error <- error
            }

            if (k > target) {
                lo <- mid
            } else {
                hi <- mid
            }
        }
    }

    # Group observations by grid position
    idx <- indices(h)
    id <- paste(idx[, 1], idx[, 2], sep = ":")

    first <- !duplicated(id)
    groups <- split(color, factor(id, levels = id[first]))

    # Aggregate color values
    aggregate_bin <- function(v) {

        if (na_rm) {
            v <- v[!is.na(v)]
        }

        if (!length(v)) return(NA_real_)

        ans <- FUN(v, ...)

        if (!is.numeric(ans) || length(ans) != 1L) {
            stop("FUN must return one numeric value per bin.")
        }

        as.numeric(ans)
    }

    # Assemble result
    result <- data.frame(
        x = origin[1] + h * idx[first, 1],
        y = origin[2] + h * idx[first, 2],
        color = vapply(
            groups, aggregate_bin, numeric(1),
            USE.NAMES = FALSE
        ),
        n = lengths(groups),
        row.names = NULL
    )

    names(result)[1:3] <- names(x)[1:3]

    attr(result, "grid_spacing") <- h
    attr(result, "n_occupied") <- nrow(result)
    attr(result, "n_theoretical") <- theoretical_count(h)

    return(result)
}
