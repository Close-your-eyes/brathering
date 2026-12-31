#' Matrix to long data frame
#'
#' First step towards plotting with ggplot.
#'
#' @param x matrix or wide data frame
#' @param rownames_to column name that will hold rownames(mat)
#' @param colnames_to column name that will hold colnames(mat)
#' @param row_col_type how to return row and col indices
#' @param values_to column name that will hold values of mat
#' @param keep_diagonal set to FALSE to remove entries
#' on the diagonal nrow(x) == ncol(x)
#'
#' @returns data frame in long format
#' @export
#' @importFrom rlang %||%
#'
#' @examples
#' mat <- matrix(1:6, nrow = 3,
#'               dimnames = list(letters[1:3], LETTERS[1:2]))
#' df <- mat_to_df_long(mat, values_to = "score")
#' df
#' df_long_to_mat(df, to_rows = "rname", to_cols = "cname", values = "score")
#'
#' if (requireNamespace("fcexpr", quietly = TRUE) &&
#'     requireNamespace("ggplot2", quietly = TRUE)) {
#'   fcexpr::heatmap_long_df(df, groups = "cname", features = "rname",
#'                          values = "score")
#' }
mat_to_df_long <- function(
        x,
        rownames_to = "rname",
        colnames_to = "cname",
        values_to   = "value",
        row_col_type = c("factor", "character", "numeric", "char", "num", "f", "c", "n"),
        keep_diagonal = T) {

    row_col_type <- rlang::arg_match(row_col_type)


    nr <- nrow(x)
    nc <- ncol(x)

    rn <- rownames(x) %||% as.character(seq_len(nr))
    cn <- colnames(x) %||% as.character(seq_len(nc))

    # Same row-major ordering as pivot_longer()
    # Follow R's native column-major matrix storage order
    r <- rep(rn, times = nc)
    c <- rep(cn, each = nr)

    if (row_col_type %in% c("f", "factor")) {
        r <- factor(r, levels = unique(rn))
        c <- factor(c, levels = unique(cn))
    } else if (row_col_type %in% c("numeric", "num", "n")) {
        r <- as.numeric(r)
        c <- as.numeric(c)
    } else {
        r <- as.character(r)
        c <- as.character(c)
    }

    names(r) <- NULL
    names(c) <- NULL

    if (!keep_diagonal) {
        keep <- as.vector(row(x) != col(x))

        r <- r[keep]
        c <- c[keep]
        x <- as.vector(x)[keep]
    } else {
        x <- as.vector(x)
    }
    if (is.list(x)) {
        x <- purrr::list_c(x) # why suddenly needed?
    }

    df <- tibble::new_tibble(
        stats::setNames(
            list(r, c, x),
            c(rownames_to, colnames_to, values_to)
        ),
        nrow = length(x)
    )

    return(df)
}

#' @rdname mat_to_df_long
mat_to_df_long_legacy <- function(x,
                                  rownames_to = "rname",
                                  colnames_to = "cname",
                                  values_to = "value",
                                  row_col_type = c("factor", "char", "num", "character", "numeric")) {

    message("legacy version with tidyr::pivot_longer: uses much more memory and is slower.")

    row_col_type <- rlang::arg_match(row_col_type)

    if (is.null(rownames(x))) {
        rownames(x) <- as.character(1:nrow(x))
    }
    if (is.null(colnames(x))) {
        colnames(x) <- as.character(1:ncol(x))
    }
    z <- x |>
        as.data.frame() |>
        tibble::rownames_to_column(rownames_to) |>
        tidyr::pivot_longer(
            -dplyr::all_of(rownames_to),
            names_to = colnames_to,
            values_to = values_to)
    if (row_col_type == "factor") {
        z[[rownames_to]] <- factor(z[[rownames_to]], levels = unique(rownames(x)))
        z[[colnames_to]] <- factor(z[[colnames_to]], levels = unique(colnames(x)))
    } else if (row_col_type %in% c("numeric", "num")) {
        z[[rownames_to]] <- as.numeric(z[[rownames_to]])
        z[[colnames_to]] <- as.numeric(z[[colnames_to]])
    } else if (row_col_type %in% c("character", "char")) {
        z[[rownames_to]] <- as.character(z[[rownames_to]])
        z[[colnames_to]] <- as.character(z[[colnames_to]])
    }

    return(z)
    # dplyr::mutate(!!rlang::sym(rownames_to) := factor(!!rlang::sym(rownames_to), rownames(x))) |>
    # dplyr::mutate(!!rlang::sym(colnames_to) := factor(!!rlang::sym(colnames_to), colnames(x)))
}
