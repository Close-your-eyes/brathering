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
#' not every number of bins can be achieved with a square grid. Grid
#' calculations use scaled centered coordinates to avoid arithmetic overflow
#' and underflow for extreme finite inputs. If no representable finite grid
#' can be found, an error is returned instead of non-finite coordinates.
#'
#' @return A data frame containing the following columns:
#'   \describe{
#'     \item{x}{X-coordinate of the grid position.}
#'     \item{y}{Y-coordinate of the grid position.}
#'     \item{color}{Aggregated color value.}
#'     \item{n}{Number of observations assigned to the bin.}
#'   }
#'   The first three names are inherited from the input. The count column
#'   is always named \code{n}; conflicting or duplicate input names are
#'   given unique suffixes.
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
        all(vapply(x, function(v) is.numeric(v) && !is.complex(v) && is.null(dim(v)), logical(1))),
        length(bins) == 1L,
        is.numeric(bins),
        !is.complex(bins),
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

    # Compute midpoints without overflowing the subtraction for opposite
    # extreme endpoints. For nearby or subnormal endpoints, the ordinary
    # difference preserves precision better than halving both endpoints.
    origin <- apply(xy, 2, function(v) {
        r <- range(v)
        delta <- r[2L] - r[1L]
        if (is.finite(delta)) r[1L] + delta / 2 else r[1L] / 2 + r[2L] / 2
    })
    z <- sweep(xy, 2, origin, "-")

    # Normalize centered deviations by a power of two. This avoids overflow
    # of the total span and underflow of the search's lower spacing bound,
    # without letting a large constant coordinate dominate a small varying
    # coordinate on the other axis.
    max_dev <- max(abs(z))
    unit <- if (max_dev == 0) 1 else 2^max(-1074, min(1023, floor(log2(max_dev))))
    z <- z / unit
    z_min <- apply(z, 2, min)
    z_max <- apply(z, 2, max)
    span <- max(z_max - z_min)

    grid_centers <- function(idx, j, h) {
        offset <- h * idx
        centers <- origin[j] + offset * unit
        # When the displacement itself overflows but cancels against the
        # origin, try addition in scaled units before rescaling.
        bad <- !is.finite(centers)
        if (any(bad)) centers[bad] <- (origin[j] / unit + offset[bad]) * unit
        centers
    }

    valid_spacing <- function(h) {
        spacing <- h * unit
        if (!is.finite(spacing) || spacing <= 0) return(FALSE)
        # The nearest grid indices are monotone on each axis, so testing
        # just their extremes suffices and avoids allocating every center
        # during the iterative search.
        all(vapply(1:2, function(j) {
            edge <- floor(c(z_min[j], z_max[j]) / h + 0.5)
            all(is.finite(grid_centers(edge, j, h)))
        }, logical(1)))
    }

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

    # Adapt grid spacing in the normalized domain, but only accept
    # spacings and occupied grid centers representable in the input units.
    if (span == 0) {
        h <- 1
    } else {
        min_positive <- .Machine$double.xmin * .Machine$double.eps
        lo <- max(span * 1e-12, min_positive / unit)
        hi <- min(max(2 * span, 4 * max(abs(z))), .Machine$double.xmax / unit)
        if (!is.finite(hi) || hi < lo) {
            stop("No representable positive grid spacing for these coordinates.", call. = FALSE)
        }
        h <- NA_real_
        best_error <- Inf
        consider <- function(candidate) {
            # Round the candidate through the representable spacing in the
            # original units, important for subnormal coordinates.
            spacing <- candidate * unit
            if (!is.finite(spacing) || spacing <= 0) return(NA_real_)
            candidate <- spacing / unit
            k <- grid_count(candidate)
            error <- abs(k - target)
            if (error < best_error && valid_spacing(candidate)) {
                h <<- candidate
                best_error <<- error
            }
            k
        }
        low_bound <- lo
        high_bound <- hi
        consider(hi)
        for (i in seq_len(30)) {
            if (best_error == 0) break
            mid <- exp((log(lo) + log(hi)) / 2)
            if (mid <= lo || mid >= hi) break
            k <- consider(mid)
            if (is.na(k) || k > target) lo <- mid else hi <- mid
        }
        if (best_error != 0) consider(low_bound)
        if (is.na(h)) {
            # Some extreme points lie at the representable numeric limit:
            # nearby grid positions may round outside it. Check additional
            # spacings before declaring that a finite grid cannot be found.
            for (candidate in exp(seq(log(low_bound), log(high_bound), length.out = 65))) {
                consider(candidate)
                if (best_error == 0) break
            }
        }
        if (is.na(h)) {
            stop("Could not find a finite grid for these coordinates.", call. = FALSE)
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

        if (!is.numeric(ans) || is.complex(ans) || length(ans) != 1L) {
            stop("FUN must return one numeric value per bin.")
        }

        as.numeric(ans)
    }

    # Assemble result
    result <- data.frame(
        x = grid_centers(idx[first, 1], 1L, h),
        y = grid_centers(idx[first, 2], 2L, h),
        color = vapply(
            groups, aggregate_bin, numeric(1),
            USE.NAMES = FALSE
        ),
        n = lengths(groups),
        row.names = NULL
    )

    input_names <- names(x)[1:3]
    missing_names <- is.na(input_names) | !nzchar(input_names)
    input_names[missing_names] <- c("x", "y", "color")[missing_names]
    names(result)[1:3] <- make.unique(c("n", input_names))[-1L]

    if (!all(is.finite(as.matrix(result[, 1:2, drop = FALSE])))) {
        stop("Grid coordinates are not representable as finite numbers.", call. = FALSE)
    }
    attr(result, "grid_spacing") <- h * unit
    attr(result, "n_occupied") <- nrow(result)
    attr(result, "n_theoretical") <- theoretical_count(h)

    return(result)
}
