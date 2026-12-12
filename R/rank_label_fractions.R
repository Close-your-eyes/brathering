#' Plot cumulative label fractions along a ranking
#'
#' Calculate the fraction of each label among the first \eqn{r} observations
#' at every rank \eqn{r}, and create a line plot of these fractions.
#'
#' @param x A non-empty character vector of labels in rank order, or a named
#'   numeric vector of scores. Numeric input is sorted by score, and its names
#'   are used as labels. Labels may repeat but must not be missing or empty.
#'   Numeric scores must not be missing.
#' @param decreasing Logical; whether to sort numeric input from highest to
#'   lowest score. Defaults to `TRUE`. Ignored for character input.
#'
#' @details
#' Character input retains its supplied order. Tied numeric scores retain
#' their input order.
#'
#' At each rank, fractions sum to one. Each label's fraction at the final rank
#' equals its proportion in the full input.
#'
#' @returns A named list with:
#' \describe{
#'   \item{df}{A tibble with one row per rank and label combination, containing
#'     `rank` (position in the ranking), `label`, and `fraction` (the label's
#'     cumulative count divided by rank).}
#'   \item{plot}{A ggplot object showing cumulative fractions by label.}
#' }
#'
#' @export
#'
#' @examples
#' # Labels already in rank order
#' result <- rank_label_fractions(c("A", "B", "A", "C", "A"))
#' result$df
#' result$plot
#'
#' # Sort scores from highest to lowest, using names as labels
#' scores <- c(A = 9, B = 4, A = 7, C = 2)
#' result <- rank_label_fractions(scores)
#' result$plot
#'
#' # Sort scores from lowest to highest
#' rank_label_fractions(scores, decreasing = FALSE)$plot
rank_label_fractions <- function(x, decreasing = TRUE) {
    if (!is.null(dim(x)) || length(x) == 0L) {
        stop("x must be a non-empty vector.")
    }

    if (is.numeric(x)) {
        if (is.null(names(x)) || anyNA(x)) {
            stop("Numeric input must have names and no missing values.")
        }
        x <- names(x)[order(x, decreasing = decreasing)]
    } else if (!is.character(x)) {
        stop("x must be a character vector or a named numeric vector.")
    }

    if (anyNA(x) || any(!nzchar(x))) {
        stop("Labels must be non-missing and non-empty.")
    }

    df <- dplyr::tibble(rank = seq_along(x), label = x) |>
        dplyr::count(rank, label, name = "n") |>
        tidyr::complete(rank, label, fill = list(n = 0L)) |>
        dplyr::group_by(label) |>
        dplyr::arrange(rank, .by_group = TRUE) |>
        dplyr::mutate(fraction = cumsum(n) / rank) |>
        dplyr::ungroup() |>
        dplyr::select(rank, label, fraction) |>
        dplyr::arrange(rank, label)

    plot <- ggplot2::ggplot(df, ggplot2::aes(x = rank, y = fraction, colour = label)) +
        ggplot2::geom_line()

    list(df = df, plot = plot)
}
