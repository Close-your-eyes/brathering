#' Decompress a gzip archive on disk
#'
#' Decompresses a gzip stream using the gzip executable, without invoking a
#' shell. The input archive is retained. Output is staged in a temporary file
#' and published only after gzip exits successfully, including its integrity
#' check. Requires the optional processx package and gzip on PATH.
#'
#' @param file A path to a gzip archive.
#' @param out_dir Optional destination directory; defaults to the input's
#'   directory. It is created if necessary.
#' @param out_file Optional destination filename (not a path); defaults to
#'   the input basename without its final `.gz` suffix.
#' @param overwrite Logical; allow replacement of an existing output file?
#'   Defaults to FALSE. The input archive can never be the destination.
#' @return The output file path, on success.
#' @md
#' @export
#' @examples
#' if (nzchar(Sys.which("gzip")) && requireNamespace("processx", quietly = TRUE)) {
#'     archive <- tempfile(fileext = ".gz")
#'     con <- gzfile(archive, "wt")
#'     writeLines("example", con)
#'     close(con)
#'     output <- gunzip(archive)
#'     readLines(output)
#'     unlink(c(archive, output))
#' }
gunzip <- function(file, out_file = NULL, out_dir = NULL, overwrite = FALSE) {
    scalar_path <- function(x) {
        is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
    }
    if (!scalar_path(file)) stop("file must be a nonempty path.", call. = FALSE)
    if (!is.logical(overwrite) || length(overwrite) != 1L || is.na(overwrite)) {
        stop("overwrite must be TRUE or FALSE.", call. = FALSE)
    }
    file <- path.expand(file)
    if (!file.exists(file) || dir.exists(file)) stop("Input file not found.", call. = FALSE)
    if (is.null(out_dir)) out_dir <- dirname(file)
    if (!scalar_path(out_dir)) stop("out_dir must be a nonempty path.", call. = FALSE)
    out_dir <- path.expand(out_dir)
    if (file.exists(out_dir) && !dir.exists(out_dir)) out_dir <- dirname(out_dir)
    if (is.null(out_file)) {
        if (!grepl("\\.gz$", basename(file), ignore.case = TRUE)) {
            stop("Supply out_file for an archive without a .gz extension.", call. = FALSE)
        }
        out_file <- sub("\\.gz$", "", basename(file), ignore.case = TRUE)
    }
    if (!scalar_path(out_file) || out_file %in% c(".", "..") ||
        grepl("/", out_file, fixed = TRUE) ||
        (.Platform$OS.type == "windows" && grepl("\\\\|:", out_file))) {
        stop("out_file must be a filename, not a path.", call. = FALSE)
    }
    gzip <- unname(Sys.which("gzip"))
    if (!nzchar(gzip)) stop("The gzip executable was not found on PATH.", call. = FALSE)
    if (!requireNamespace("processx", quietly = TRUE)) {
        stop("Install the processx package to decompress gzip archives.", call. = FALSE)
    }
    if (!dir.exists(out_dir) && !dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)) {
        stop("Could not create output directory: ", out_dir, call. = FALSE)
    }
    out <- file.path(out_dir, out_file)
    input <- normalizePath(file, winslash = "/", mustWork = TRUE)
    check_destination <- function() {
        # list.files also notices a dangling symbolic link on disk.
        exists <- file.exists(out) || out_file %in% list.files(out_dir, all.files = TRUE, no.. = TRUE)
        if (dir.exists(out)) stop("Output path is a directory: ", out, call. = FALSE)
        if (file.exists(out) && identical(normalizePath(out, winslash = "/", mustWork = TRUE), input)) {
            stop("The output must not be the input archive.", call. = FALSE)
        }
        if (exists && !overwrite) stop("Output already exists: ", out, call. = FALSE)
    }
    check_destination()

    staged <- tempfile(".gunzip-", tmpdir = out_dir)
    log <- tempfile("gunzip-log-")
    on.exit(unlink(c(staged, log)), add = TRUE)
    result <- processx::run(gzip, c("-d", "-c", "--", input),
                            stdout = staged, stderr = log, error_on_status = FALSE)
    if (result$status != 0L || !file.exists(staged)) {
        detail <- if (file.exists(log)) paste(readLines(log, warn = FALSE), collapse = "\n") else ""
        stop("gzip failed (exit status ", result$status, "): ", detail, call. = FALSE)
    }
    # Recheck after the potentially lengthy decompression. No successful
    # output is reported unless it was actually published.
    check_destination()
    if (!isTRUE(file.rename(staged, out))) {
        stop("Could not publish the decompressed file: ", out, call. = FALSE)
    }
    out
}
