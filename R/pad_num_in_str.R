#' Pad one or more numbers in strings to equal length(s)
#'
#' Intended for subsequent sorting. Only runs of digits are padded; other
#' text, missing values and strings without digits are preserved.
#'
#' @param x Character or numeric vector.
#' @param pad A single padding character passed to [stringr::str_pad()].
#' @param len A nonnegative whole number (one width for all numbers),
#'   `"overall_max"` (the longest digit run across the input), `"indwise_max"`
#'   (the longest digit run at each common position), or a vector of widths,
#'   one for each common position. Common positions are determined across
#'   strings that contain at least one digit run.
#' @param len_indwise_remain Nonnegative whole-number width for digit runs
#'   beyond the common positions, when using index-wise padding.
#' @returns A character vector of modified strings.
#' @md
#' @export
#'
#' @examples
#' x <- c("w344r5t6", "w3r1t69", "w3r3t7q98")
#' pad_num_in_str(x)
#' pad_num_in_str(x, pad = "1")
#' pad_num_in_str(x, len = 2)
#' pad_num_in_str(x, len = 5)
#' pad_num_in_str(x, len = "indwise_max")
#' pad_num_in_str(x, len = "indwise_max", len_indwise_remain = 5)
#' pad_num_in_str(x, len = c(4, 2, 3))
#' pad_num_in_str(c(1, 20, 200))
pad_num_in_str <- function(x, pad = "0", len = "overall_max", len_indwise_remain = 1) {
    valid_widths <- function(w) {
        is.numeric(w) && !is.complex(w) && length(w) > 0L &&
            all(is.finite(w) & w >= 0 & w == floor(w) & w <= .Machine$integer.max)
    }
    numeric_len <- valid_widths(len)
    named_len <- is.character(len) && length(len) == 1L && !is.na(len) &&
        len %in% c("overall_max", "indwise_max")
    if (!numeric_len && !named_len) {
        stop("len must be overall_max, indwise_max, or nonnegative whole-number widths.",
             call. = FALSE)
    }
    if (!valid_widths(len_indwise_remain) || length(len_indwise_remain) != 1L) {
        stop("len_indwise_remain must be a nonnegative whole number.", call. = FALSE)
    }
    if (!is.character(pad) || length(pad) != 1L || is.na(pad) || nchar(pad) != 1L) {
        stop("pad must be a single character.", call. = FALSE)
    }

    original_names <- names(x)
    x <- as.character(x)
    names(x) <- original_names
    parts <- strsplit_at_num(x)
    positions <- lapply(parts, function(p) which(!is.na(p) & grepl("^[0-9]+$", p)))
    runs <- Map(function(p, i) p[i], parts, positions)
    active <- which(lengths(runs) > 0L)
    if (!length(active)) return(x)

    if (numeric_len && length(len) == 1L) {
        widths <- len
        indexwise <- FALSE
    } else if (named_len && len == "overall_max") {
        widths <- max(nchar(unlist(runs[active], use.names = FALSE)))
        indexwise <- FALSE
    } else {
        indexwise <- TRUE
        common <- min(lengths(runs)[active])
        if (numeric_len) {
            if (length(len) != common) {
                stop("A vector of len widths must have length ", common,
                     " (the number of common digit-run positions).", call. = FALSE)
            }
            widths <- len
        } else {
            widths <- vapply(seq_len(common), function(i) {
                max(vapply(runs[active], function(r) nchar(r[[i]]), integer(1)))
            }, integer(1))
        }
    }

    # Pad the runs of each original string directly, without transposing a
    # potentially empty list or comparing vector-valued widths with strings.
    for (i in active) {
        w <- if (indexwise) {
            c(widths, rep(len_indwise_remain, length(runs[[i]]) - length(widths)))
        } else widths
        parts[[i]][positions[[i]]] <- stringr::str_pad(runs[[i]], width = w, pad = pad)
        x[i] <- paste0(parts[[i]], collapse = "")
    }
    x
}
