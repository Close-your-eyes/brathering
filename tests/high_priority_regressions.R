library(brathering)

fails <- function(expr) inherits(try(force(expr), silent = TRUE), "try-error")

# CLR: vector and matrix inputs, both margins, singleton dimensions, zeros,
# missing values, scale invariance and invalid observations.
ref <- function(v) {
    out <- v * 1.0
    i <- which(!is.na(v) & v > 0)
    if (length(i)) out[i] <- log(v[i]) - mean(log(v[i]))
    out
}
v <- c(a = 0.2, b = 0.3, c = 0.5)
stopifnot(isTRUE(all.equal(clr(v), ref(v))),
          isTRUE(all.equal(clr(v * 100), clr(v))),
          identical(clr(c(0, NA_real_, NaN)), c(0, NA_real_, NaN)),
          isTRUE(all.equal(clr(c(NA, 0.2, 0, 0.3)), ref(c(NA, 0.2, 0, 0.3)))),
          fails(clr(c(-1, 2))), fails(clr(c(1, Inf))), fails(clr(v, margin = 3)))
m <- matrix(c(2, 8, 6, 4, 1, 3), nrow = 2,
            dimnames = list(c("r1", "r2"), c("x", "y", "z")))
stopifnot(isTRUE(all.equal(clr(m, 1), t(apply(m, 1, ref)))),
          isTRUE(all.equal(clr(m, 2), apply(m, 2, ref))),
          identical(dim(clr(m[1, , drop = FALSE], 2)), c(1L, 3L)),
          identical(dim(clr(m[, 1, drop = FALSE], 1)), c(2L, 1L)),
          identical(dim(clr(m[FALSE, , drop = FALSE])), c(0L, 3L)),
          isTRUE(all.equal(clr(as.data.frame(m)), as.data.frame(clr(m)))))

if (requireNamespace("digest", quietly = TRUE)) {
    # Compare matrices of different sizes along the compared dimension,
    # singleton chunks, both alignment axes, and empty compared dimensions.
    x <- matrix(1:4, nrow = 2)
    y <- cbind(x, c(8L, 9L))
    xy <- compare_matrices(x, y, chunk_size = 1)
    yx <- compare_matrices(y, x, chunk_size = 2)
    stopifnot(identical(xy$ind1, c(1L, 2L, NA_integer_)),
              identical(xy$ind2, 1:3), identical(yx$ind1, 1:3),
              identical(yx$ind2, c(1L, 2L, NA_integer_)),
              fails(compare_matrices(x, y, margin = 1)),
              fails(compare_matrices(x, y, margin = 3)),
              fails(compare_matrices(x, y, chunk_size = 0)))
    a <- matrix(1:6, 2, dimnames = list(c("r1", "r2"), c("a", "b", "c")))
    b <- a[c("r2", "r1"), c("c", "a", "b")]
    cols <- compare_matrices(a, b, margin = 2, match_names = TRUE, chunk_size = 2)
    rows <- compare_matrices(a, b, margin = 1, match_names = TRUE, chunk_size = 1)
    stopifnot(identical(cols$ind1, 1:3), identical(cols$ind2, c(2L, 3L, 1L)),
              identical(rows$ind1, 1:2), identical(rows$ind2, c(2L, 1L)),
              fails(compare_matrices(a, unname(b), match_names = TRUE)))
    partial <- compare_matrices(a, b["r2", , drop = FALSE], match_names = TRUE)
    stopifnot(identical(partial$ind2, c(2L, 3L, 1L)))
    empty <- compare_matrices(x[, FALSE, drop = FALSE], y)
    stopifnot(nrow(empty) == 3L, all(is.na(empty$ind1)), identical(empty$ind2, 1:3))
    if (requireNamespace("Matrix", quietly = TRUE)) {
        sparse <- Matrix::Matrix(x, sparse = TRUE)
        stopifnot(identical(compare_matrices(sparse, sparse, chunk_size = 1)$ind2, 1:2))
    }
}

# The public row_scale() must load and call the registered native routine.
# Retained row names and scaling attributes must be aligned after filtering.
if (requireNamespace("Matrix", quietly = TRUE)) {
    x <- rbind(good = c(1, 2, 3), constant = c(1, 1, 1), missing = c(NA, 1, 2),
               other = c(3, 5, 7))
    colnames(x) <- c("a", "b", "c")
    y <- row_scale(x)
    stopifnot(identical(rownames(y), c("good", "other")),
              identical(colnames(y), colnames(x)),
              isTRUE(all.equal(as.vector(y[1, ]), c(-1, 0, 1))),
              isTRUE(all.equal(as.vector(y[2, ]), c(-1, 0, 1))),
              identical(attr(y, "scaled:center"), c(good = 2, other = 5)),
              identical(attr(y, "scaled:scale"), c(good = 1, other = 2)))
    all_rows <- row_scale(x, drop.na.rows = FALSE)
    stopifnot(nrow(all_rows) == 4L, length(attr(all_rows, "scaled:center")) == 4L,
              all(is.na(all_rows["constant", ])),
              nrow(row_scale(x, rows = "constant")) == 0L,
              length(attr(row_scale(x, rows = "constant"), "scaled:scale")) == 0L,
              is.null(attr(row_scale(x, center = FALSE, scale = FALSE), "scaled:center")),
              identical(dim(row_scale(diag(2), drop.na.rows = FALSE)), c(2L, 2L)))
}

# Gunzip: literal special characters, binary contents, successful overwrite
# only when requested, no input clobbering and no partial output on corruption.
if (nzchar(Sys.which("gzip")) && requireNamespace("processx", quietly = TRUE)) {
    (function() {
        root <- tempfile("gzip-tests-")
        dir.create(root)
        on.exit(unlink(root, recursive = TRUE), add = TRUE)
        archive <- file.path(root, "file with space & apostrophe's.gz")
        payload <- as.raw(rep(0:255, 100))
        con <- gzfile(archive, "wb")
        writeBin(payload, con)
        close(con)
        original <- readBin(archive, "raw", n = file.info(archive)$size)
        out <- gunzip(archive, out_dir = file.path(root, "output folder"))
        stopifnot(identical(readBin(out, "raw", n = length(payload)), payload),
                  identical(readBin(archive, "raw", n = length(original)), original),
                  fails(gunzip(archive, out_file = basename(archive), overwrite = TRUE)),
                  fails(gunzip(archive, out_dir = dirname(out))))
        alternate <- toupper(basename(archive))
        if (file.exists(file.path(root, alternate))) {
            stopifnot(fails(gunzip(archive, out_file = alternate, overwrite = TRUE)))
        }
        writeLines("old", out)
        stopifnot(identical(gunzip(archive, basename(out), dirname(out), overwrite = TRUE), out),
                  identical(readBin(out, "raw", n = length(payload)), payload))
        damaged <- file.path(root, "truncated.gz")
        writeBin(head(original, -5L), damaged)
        stopifnot(fails(gunzip(damaged)), !file.exists(file.path(root, "truncated")),
                  fails(gunzip(damaged, basename(out), dirname(out), overwrite = TRUE)),
                  identical(readBin(out, "raw", n = length(payload)), payload))
        plain <- file.path(root, "plain.gz")
        writeLines("not gzip", plain)
        stopifnot(fails(gunzip(plain)), !file.exists(file.path(root, "plain")),
                  !any(grepl("^\\.gunzip-", list.files(root, recursive = TRUE, all.files = TRUE))))
    })()
}

# Rename safety: Unicode alias preflight, sibling swaps, symlink rejection,
# and rollback of earlier child and parent moves following an injected failure.
(function() {
    root <- tempfile("rename-tests-")
    dir.create(root)
    on.exit(unlink(root, recursive = TRUE), add = TRUE)
    a <- file.path(root, "source.txt")
    occupied <- file.path(root, "\u00e9.txt")
    alias <- file.path(root, "e\u0301.txt")
    writeLines("source", a)
    writeLines("occupied", occupied)
    stopifnot(fails(rename_portable_paths(a, alias)),
              fails(rename_portable_paths(a, alias, dry_run = FALSE)),
              identical(readLines(a), "source"), identical(readLines(occupied), "occupied"),
              !any(grepl("^\\.portable-", list.files(root, all.files = TRUE))))
    b <- file.path(root, "second.txt")
    writeLines("second", b)
    rename_portable_paths(c(a, b), c(b, a), dry_run = FALSE)
    stopifnot(identical(readLines(a), "second"), identical(readLines(b), "source"))

    outside <- tempfile("rename-outside-")
    dir.create(outside)
    on.exit(unlink(outside, recursive = TRUE), add = TRUE)
    writeLines("outside", file.path(outside, "original"))
    link <- file.path(root, "link")
    if (isTRUE(suppressWarnings(file.symlink(outside, link)))) {
        stopifnot(fails(rename_portable_paths(file.path(link, "original"), file.path(link, "renamed"))),
                  fails(rename_portable_paths(file.path(link, "original"), file.path(link, "renamed"),
                                             dry_run = FALSE)),
                  file.exists(file.path(outside, "original")))
        new_link <- file.path(root, "link2")
        rename_portable_paths(link, new_link, dry_run = FALSE)
        stopifnot(file.exists(file.path(new_link, "original")))
        unlink(new_link)
    }

    dir.create(file.path(root, "a folder"))
    dir.create(file.path(root, "b folder"))
    before <- file.path(root, c("a folder", "b folder"), c("before-a", "before-b"))
    after <- file.path(root, c("a-folder", "b-folder"), c("after-a", "after-b"))
    writeLines("A", before[1])
    writeLines("B", before[2])
    plan <- rename_portable_paths(before, after)
    stopifnot(nrow(plan) == 4L)
    calls <- 0L
    inject_failure <- function(from, to) {
        calls <<- calls + 1L
        if (calls == 8L) return(FALSE)
        file.rename(from, to)
    }
    err <- tryCatch(brathering:::.portable_execute_renames(plan, rename_file = inject_failure),
                    error = identity)
    stopifnot(inherits(err, "error"), grepl("rolled back", conditionMessage(err)),
              all(file.exists(before)), !any(file.exists(after)),
              identical(readLines(before[1]), "A"), identical(readLines(before[2]), "B"),
              !any(grepl("\\.portable-", list.files(root, recursive = TRUE, all.files = TRUE))))
    rename_portable_paths(before, after, dry_run = FALSE)
    stopifnot(all(file.exists(after)), !any(file.exists(before)))
})()
