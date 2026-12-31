#' Tidyr separate but distinct
#'
#' Separate unique values of the column to be separated. Intended to increase
#' speed for large data frames with many repeated values in col.
#'
#' @param data data frame
#' @param col column to separate
#' @param into see tidyr::separate
#' @param sep see tidyr::separate
#' @param ... args to see tidyr::separate
#' @param remove see tidyr::separate
#'
#' @returns data frame
#' @importFrom rlang .data
#' @export
#'
#' @examples
#' df <- tibble::tibble(
#'   id = 1:6,
#'   code = rep(c("X001-101", "X002-102", "X003-103"), 2)
#' )
#' separate2(df, code, c("a", "b"), "-")
#' separate2(df, code, c("a", "b"), "-", remove = TRUE)
#'
#' # Compare the result against tidyr with the same remove setting.
#' identical(separate2(df, code, c("a", "b"), "-", remove = TRUE),
#'           tidyr::separate(df, code, into = c("a", "b"), sep = "-"))
separate2 <- function(data, col, into, sep, ..., remove = FALSE) {
    col <- rlang::enquo(col)

    lookup <- data |>
        dplyr::distinct(!!col) |>
        tidyr::separate(
            col = !!col,
            into = into,
            sep = sep,
            remove = FALSE,
            ...
        )

    data <- data |>
        dplyr::left_join(lookup, by = rlang::quo_name(col))
    if (remove) {
        data <- dplyr::select(data, -!!col)
    }

    return(data)
}






