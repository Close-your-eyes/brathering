#' Vector list to membership matrix or incidence matrix
#'
#' Create a membership matrix where positive entries indicate membership.
#' Repeated elements within a vector are counted in its row.
#' Names of x become rows, unique elements in x become columns.
#'
#' @param x (named) list of vectors
#'
#' @returns A sparse matrix of membership counts (binary if each input
#'   vector contains no repeated elements).
#' @export
#'
#' @examples
#' if (requireNamespace("Matrix", quietly = TRUE)) {
#'   # Small sets, such as groups of genes (no external data required).
#'   sets <- list(set_a = c("A", "B"), set_b = c("B", "C"))
#'   list_to_binary_matrix(sets)
#'
#'   # Repeated values are counted in the corresponding matrix cell.
#'   factors <- list("12" = c(2, 2, 3), "15" = c(3, 5))
#'   list_to_binary_matrix(factors)
#' }
list_to_binary_matrix <- function(x) {
    brathering:::.ensure_packages(c("Matrix"))

    if (is.null(names(x))) {
        names(x) <- as.character(seq_along(x))
    }

    y <- sort(unique(unlist(x)))
    mat <- Matrix::sparseMatrix(
        i = rep(seq_along(x),lengths(x)), # rows
        j = match(unlist(x), y), # columns
        x = 1,
        dims = c(length(x), length(y)),
        dimnames = list(names(x), y)
    )
    return(mat)
}
