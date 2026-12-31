#' Record Data Frame Column Types
#'
#' Records the primary class of each column in a data frame. For factor
#' columns, the factor levels are stored in the `"factor_levels"` attribute
#' of the returned vector. The resulting
#' named character vector can be supplied to [coltypes_apply_by_name()] to
#' restore column types after importing or transforming data. Ordered factors
#' are recorded as `"ordered"` and retain their level order.
#'
#' @param df A data frame or data-frame-like object.
#'
#' @return A named character vector containing the class of each column.
#'   Factor levels are stored as a named list in the `"factor_levels"`
#'   attribute.
#' @md
#' @export
#'
#' @examples
#' df <- data.frame(
#'   id = 1:3,
#'   group = factor(
#'     c("control", "treatment", "control"),
#'     levels = c("control", "treatment", "unknown")
#'   )
#' )
#'
#' coltypes <- coltypes_record(df)
#' coltypes
#' attr(coltypes, "factor_levels")
coltypes_record <- function(df) {
    coltypes <- purrr::map_chr(df, function(x) {
        if (is.ordered(x)) "ordered" else if (is.factor(x)) "factor" else class(x)[[1L]]
    })

    factor_levels <- purrr::map(
        df[vapply(df, is.factor, logical(1))],
        levels
    )

    attr(coltypes, "factor_levels") <- factor_levels

    coltypes
}


#' Apply Column Types by Name
#'
#' Converts selected columns of a data frame to the types specified in a
#' named character vector. When `coltypes` was created by
#' [coltypes_record()], stored factor levels are restored to their respective
#' columns, including levels not present in the current data. Ordered factors
#' are restored as ordered factors. Converting a factor to integer or numeric
#' uses its displayed labels, not its internal level codes.
#'
#' Supported types are `"integer"`, `"numeric"`, `"character"`, `"logical"`,
#' `"factor"`, `"ordered"`, `"Date"`, and `"POSIXct"`. Unrecognized types leave the
#' corresponding columns unchanged.
#'
#' @param df A data frame or data-frame-like object.
#' @param coltypes A named character vector containing the desired column
#'   types. Factor levels may be supplied through its `"factor_levels"`
#'   attribute.
#'
#' @return `df` with the specified columns converted to their requested
#'   types.
#' @md
#' @export
#'
#' @examples
#' original <- data.frame(
#'   id = 1:3,
#'   group = factor(
#'     c("control", "treatment", "control"),
#'     levels = c("control", "treatment", "unknown")
#'   )
#' )
#'
#' coltypes <- coltypes_record(original)
#'
#' imported <- data.frame(
#'   id = c("1", "2"),
#'   group = c("treatment", "control")
#' )
#'
#' restored <- coltypes_apply_by_name(imported, coltypes)
#' levels(restored$group)
coltypes_apply_by_name <- function(df, coltypes) {
    if (!is.character(coltypes) || anyNA(coltypes) ||
        (length(coltypes) && (is.null(names(coltypes)) || anyNA(names(coltypes)) ||
            any(!nzchar(names(coltypes))) || anyDuplicated(names(coltypes))))) {
        stop("coltypes must be a named character vector with unique column names.", call. = FALSE)
    }
    if (!length(coltypes)) return(df)
    if (!all(names(coltypes) %in% names(df))) {
        stop("Unknown column(s): ", paste(setdiff(names(coltypes), names(df)), collapse = ", "),
             call. = FALSE)
    }
    factor_levels <- attr(coltypes, "factor_levels")

    df[names(coltypes)] <- Map(
        function(name, type) {
            x <- df[[name]]
            # Numeric coercion of a factor directly returns internal codes.
            if (is.factor(x) && type %in% c("integer", "numeric")) x <- as.character(x)
            as_stored_factor <- function(ordered) {
                stored_levels <- factor_levels[[name]]
                if (is.null(stored_levels)) {
                    factor(x, ordered = ordered)
                } else {
                    factor(x, levels = stored_levels, ordered = ordered)
                }
            }

            switch(
                type,
                integer   = as.integer(x),
                numeric   = as.numeric(x),
                character = as.character(x),
                logical   = as.logical(x),
                factor    = as_stored_factor(FALSE),
                ordered   = as_stored_factor(TRUE),
                Date    = as.Date(x),
                POSIXct = as.POSIXct(x),
                x
            )
        },
        names(coltypes),
        unname(coltypes)
    )

    df
}
