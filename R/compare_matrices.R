#' Find matching rows/cols of matrices by hashing
#'
#' @param x1,x2 Two matrices or Matrix objects.
#' @param margin 1 compares rows, 2 compares columns.
#' @param match_names If TRUE, align the opposite dimension by its shared
#'   names, in the order found in `x1`. Otherwise that dimension must have
#'   the same length in both matrices and is compared positionally.
#' @param chunk_size Positive whole number of rows or columns to hash at once
#'   in each matrix, to limit dense temporary allocations.
#' @param ncores Reserved for compatibility. Hashing is currently sequential.
#' @return A data frame with `hash`, `ind1` and `ind2`. Indices refer to the
#'   original compared rows or columns; unmatched entries have a missing
#'   index in the other matrix. Duplicate hashes yield all matching pairs.
#' @details Hashes compare the serialized values of individual rows or columns
#'   (including their storage type, but not their names). They are not a
#'   tolerance-based comparison of numeric data.
#' @md
#' @export
#'
#' @examples
#' x1 <- matrix(1:6, nrow = 2)
#' x2 <- cbind(x1, c(7L, 8L))
#' compare_matrices(x1, x2)
#' A <- matrix(rnorm(15), nrow = 5, ncol = 3)
#' rownames(A) <- paste0("row", 1:5)
#' B <- matrix(rnorm(20), nrow = 5, ncol = 4)
#' rownames(B) <- paste0("row", 3:7)
#' compare_matrices(A, B, match_names = TRUE)
compare_matrices <- function(x1,
                             x2,
                             margin = 2,
                             match_names = F,
                             chunk_size = 500,
                             ncores = 0) {
    if (!all(vapply(list(x1, x2), function(x) {
        is.matrix(x) || inherits(x, "Matrix")
    }, logical(1)))) {
        stop("x1 and x2 must be matrices.", call. = FALSE)
    }
    if (!is.numeric(margin) || is.complex(margin) || length(margin) != 1L || is.na(margin) ||
        !margin %in% c(1, 2)) {
        stop("margin must be 1 (rows) or 2 (columns).", call. = FALSE)
    }
    if (!is.logical(match_names) || length(match_names) != 1L || is.na(match_names)) {
        stop("match_names must be TRUE or FALSE.", call. = FALSE)
    }
    if (!is.numeric(chunk_size) || is.complex(chunk_size) ||
        length(chunk_size) != 1L || !is.finite(chunk_size) ||
        chunk_size < 1 || chunk_size != floor(chunk_size)) {
        stop("chunk_size must be a positive whole number.", call. = FALSE)
    }
    if (!requireNamespace("digest", quietly = TRUE)) {
        stop("Install the digest package to compare matrices.", call. = FALSE)
    }

    # Align the dimension opposite the one being hashed. The compared
    # dimension is not subsetted, so its original indices are retained.
    opposite <- 3L - margin
    if (match_names) {
        a <- dimnames(x1)[[opposite]]
        b <- dimnames(x2)[[opposite]]
        valid_names <- function(n) {
            !is.null(n) && !anyNA(n) && all(nzchar(n)) && !anyDuplicated(n)
        }
        if (!valid_names(a) || !valid_names(b)) {
            stop("match_names requires unique, nonempty names in both matrices' opposite dimensions.",
                 call. = FALSE)
        }
        shared <- intersect(a, b)
        if (!length(shared)) stop("No shared names in the opposite dimension.", call. = FALSE)
        i <- match(shared, a)
        j <- match(shared, b)
        if (margin == 1) {
            x1 <- x1[, i, drop = FALSE]
            x2 <- x2[, j, drop = FALSE]
        } else {
            x1 <- x1[i, , drop = FALSE]
            x2 <- x2[j, , drop = FALSE]
        }
    } else if (dim(x1)[opposite] != dim(x2)[opposite]) {
        stop("Unequal lengths in the opposite dimension; use match_names to align named matrices.",
             call. = FALSE)
    }
    if (dim(x1)[opposite] == 0L) {
        stop("The opposite dimension must contain at least one element.", call. = FALSE)
    }

    hash_chunks <- function(x) {
        n <- dim(x)[margin]
        hashes <- character(n)
        if (!n) return(hashes)
        for (start in seq.int(1, n, by = chunk_size)) {
            idx <- seq.int(start, min(n, start + chunk_size - 1))
            block <- if (margin == 1) x[idx, , drop = FALSE] else x[, idx, drop = FALSE]
            hashes[idx] <- hash_matrix(block, margin = margin)
        }
        hashes
    }
    h1 <- hash_chunks(x1)
    h2 <- hash_chunks(x2)

    if (anyDuplicated(h1)) message("duplicates in x1.")
    if (anyDuplicated(h2)) message("duplicates in x2.")
    message("number of intersecting indices in x1 and x2: ",
            length(intersect(unique(h1), unique(h2))))
    df1 <- data.frame(hash = h1, ind1 = seq_along(h1))
    df2 <- data.frame(hash = h2, ind2 = seq_along(h2))
    dplyr::full_join(df1, df2, by = "hash")
}

hash_matrix <- function(x, margin = 1) {
    # Densify only the current chunk. Explicit indexing is safe for singleton
    # dimensions and gives consistent unnamed vectors for hashing.
    x <- as.matrix(x)
    vapply(seq_len(dim(x)[margin]), function(i) {
        v <- if (margin == 1) x[i, ] else x[, i]
        digest::digest(unname(v), algo = "xxhash64")
    }, character(1))
}
