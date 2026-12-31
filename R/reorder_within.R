#' Reorder axis text across facets or any column
#'
#' @param x axis variable
#' @param by ordering variable, probably numeric
#' @param within group variable, e.g. facet variable
#' @param fun what to apply 'by'
#' @param sep internal separator
#'
#' @returns A factor whose levels encode the grouping variable and the
#'   within-group ordering.
#' @export
#'
#' @examples
#' df <- data.frame(item = rep(c("a", "b"), 2),
#'                  value = c(1, 3, 4, 2),
#'                  group = rep(c("first", "second"), each = 2))
#' reorder_within(df$item, df$value, df$group)
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   ggplot2::ggplot(df, ggplot2::aes(
#'     x = reorder_within(item, value, group), y = value
#'   )) +
#'     ggplot2::geom_col() +
#'     ggplot2::facet_wrap(~group, scales = "free_x") +
#'     scale_x_reordered()
#' }
reorder_within <- function(x, by, within, fun = mean, sep = "___") {
    new_x <- paste(x, within, sep = sep)
    stats::reorder(new_x, by, FUN = fun)
}

#' Fix axis text from reorder_within
#'
#' @param ... args to ggplot2::scale_x_discrete
#' @param sep internal separator
#'
#' @returns A ggplot2 discrete x-axis scale.
#' @export
#'
#' @examples
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   df <- data.frame(item = rep(c("a", "b"), 2),
#'                    value = c(1, 3, 4, 2),
#'                    group = rep(c("first", "second"), each = 2))
#'   ggplot2::ggplot(df, ggplot2::aes(
#'     x = reorder_within(item, value, group), y = value
#'   )) +
#'     ggplot2::geom_col() +
#'     ggplot2::facet_wrap(~group, scales = "free_x") +
#'     scale_x_reordered()
#' }
scale_x_reordered <- function(..., sep = "___") {
    brathering:::.ensure_packages(c("ggplot2"))
    reg <- paste0(sep, ".+$")
    ggplot2::scale_x_discrete(labels = function(x) gsub(reg, "", x), ...)
}

#' Fix axis text from reorder_within
#'
#' @param ... args to ggplot2::scale_y_discrete
#' @param sep internal separator
#'
#' @returns A ggplot2 discrete y-axis scale.
#' @export
#'
#' @examples
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   df <- data.frame(item = rep(c("a", "b"), 2),
#'                    value = c(1, 3, 4, 2),
#'                    group = rep(c("first", "second"), each = 2))
#'   ggplot2::ggplot(df, ggplot2::aes(
#'     x = value, y = reorder_within(item, value, group)
#'   )) +
#'     ggplot2::geom_col() +
#'     ggplot2::facet_wrap(~group, scales = "free_y") +
#'     scale_y_reordered()
#' }
scale_y_reordered <- function(..., sep = "___") {
    brathering:::.ensure_packages(c("ggplot2"))
    reg <- paste0(sep, ".+$")
    ggplot2::scale_y_discrete(labels = function(x) gsub(reg, "", x), ...)
}
