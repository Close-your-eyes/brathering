#' Count common word groups from a vector of characters
#'
#' Splits each string into words and counts each occurrence of a group of
#' word positions. Repeated occurrences within the same string are counted
#' separately. Missing strings and empty tokens are ignored.
#'
#' @param x Character vector.
#' @param split A single regular expression used to split each string.
#' @param collapse Separator used to join the words of a group.
#' @param min_len Minimum number of words in a group (a positive integer).
#' @param consecutive_only Whether groups must contain consecutive word
#'   positions. If FALSE, nonconsecutive combinations are also counted.
#' @returns A data frame with integer `count` and character `subset` columns,
#'   sorted by decreasing frequency.
#' @md
#' @export
#'
#' @examples
#' x <- c("this is a vector", "this is a list", "this is a vector group", "a list is what")
#' count_subset_word_groups(x)
#' count_subset_word_groups(x, collapse = "_")
#' count_subset_word_groups(x, min_len = 2, consecutive_only = FALSE)
count_subset_word_groups <- function(x,
                                     split = " ",
                                     collapse = split,
                                     min_len = 1,
                                     consecutive_only = T) {
    if (!is.character(x) || !is.null(dim(x))) {
        stop("x must be a character vector.", call. = FALSE)
    }
    scalar_string <- function(s) is.character(s) && length(s) == 1L && !is.na(s)
    if (!scalar_string(split) || !scalar_string(collapse)) {
        stop("split and collapse must be single character strings.", call. = FALSE)
    }
    if (!is.numeric(min_len) || is.complex(min_len) || length(min_len) != 1L ||
        !is.finite(min_len) || min_len < 1 || min_len != floor(min_len) ||
        min_len > .Machine$integer.max) {
        stop("min_len must be a positive integer.", call. = FALSE)
    }
    if (!is.logical(consecutive_only) || length(consecutive_only) != 1L ||
        is.na(consecutive_only)) {
        stop("consecutive_only must be TRUE or FALSE.", call. = FALSE)
    }

    words <- strsplit(x[!is.na(x)], split = split)
    words <- lapply(words, function(w) w[nzchar(w)])
    groups <- unlist(lapply(words[lengths(words) >= min_len], make_subsets,
                            collapse = collapse, min_len = min_len,
                            consecutive_only = consecutive_only), use.names = FALSE)
    tab <- sort(table(groups), decreasing = TRUE)
    data.frame(count = as.integer(tab), subset = as.character(names(tab)),
               stringsAsFactors = FALSE)
}

make_subsets <- function(x, collapse = "_", min_len = 1, consecutive_only = T) {
    # combnn() now returns a list grouped by selection length, rather than a
    # wrapper containing a `combs` element. Flatten one level only so each
    # vector of words remains a separate group.
    grouped <- combnn(x = x, order_matters = FALSE, repeats_allowed = FALSE,
                      min_len = min_len, consecutive_only = consecutive_only)
    groups <- unlist(grouped, recursive = FALSE, use.names = FALSE)
    vapply(groups, paste, character(1), collapse = collapse, USE.NAMES = FALSE)
}
