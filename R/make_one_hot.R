#' Create one-hot encoded variables
#'
#' Converts a character, factor, or other atomic vector into a one-hot encoded
#' data frame. Each unique value in the input becomes a column, and each row
#' contains a 1 for the observed category and 0 otherwise. Missing values
#' (including NaN) form a single explicit `<NA>` category if present.
#' Categories are ordered by first occurrence, and unused factor levels are
#' omitted. Empty labels are named `<empty>`; colliding display labels receive
#' unique suffixes.

#'
#' If a data frame is supplied, a column containing the categorical variable
#' must be specified via `col`, unless the data frame contains exactly one
#' column.
#'
#' @param x A vector to encode, or a data frame containing the variable to
#'   encode.
#' @param col Optional character string giving the name of the column in `x`
#'   to encode when `x` is a data frame. If `x` has a single column, that
#'   column is used automatically.
#'
#' @returns A data frame of integer one-hot indicator variables, with a row
#'   for every observation and a column for each observed category.
#' @md
#'
#' @export
#'
#' @examples
#' # Encode a vector
#' make_one_hot(c("a", "b", "a", "c"))
#'
#' # Encode a factor
#' make_one_hot(factor(c("low", "high", "low")))
#'
#' # Encode a column from a data frame
#' df <- data.frame(group = c("a", "b", "a", "c"))
#' make_one_hot(df)
#'
#' # Specify a column in a multi-column data frame
#' df <- data.frame(
#'   id = 1:3,
#'   group = c("a", "b", "a")
#' )
#' make_one_hot(df, col = "group")
make_one_hot <- function(x, col = NULL) {
    if (is.data.frame(x)) {
        if (is.null(col)) {
            if (ncol(x) != 1L) stop("col must name a column of x.", call. = FALSE)
            col <- names(x)[1L]
        }
        if (!is.character(col) || length(col) != 1L || is.na(col) ||
            !col %in% names(x)) {
            stop("col not found.", call. = FALSE)
        }
        x <- x[[col]]
    }
    if (!is.atomic(x) || !is.null(dim(x))) {
        stop("x must be an atomic vector or a data frame column.", call. = FALSE)
    }

    # match() uses the category values rather than factor level codes or
    # display strings, and maps missing values without propagating NA through
    # the indicators. Normalize NaN and any other missing value to NA first.
    if (is.factor(x)) x <- as.character(x)
    missing <- is.na(x)
    if (any(missing)) x[missing] <- NA
    levels <- unique(x)
    codes <- match(x, levels)
    labels <- as.character(levels)
    labels[is.na(levels) | is.na(labels)] <- "<NA>"
    labels[!nzchar(labels)] <- "<empty>"
    labels <- make.unique(labels)
    columns <- lapply(seq_along(levels), function(i) as.integer(codes == i))
    names(columns) <- labels
    as.data.frame(columns, optional = TRUE, stringsAsFactors = FALSE)
}
