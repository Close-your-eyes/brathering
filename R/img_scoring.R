#' Score images interactively
#'
#' Display images in input order and prompt for a whole-number score from 1
#' through `x` in the R console.
#'
#' @param paths A character vector of image paths or a data frame with
#'   `image_path` and `score` columns. When resuming from a data frame, only
#'   rows with `NA` scores are displayed.
#' @param x A positive whole number giving the highest allowed score. The
#'   default is 5. When resuming a partial result, omitting `x` reuses its
#'   saved maximum.
#' @param preload If `TRUE` (the default), decode all unscored images into
#'   memory before the first prompt. Use `FALSE` to load each image on demand.
#'
#' @details
#' Type `q` or `quit` at a score prompt to return a partial result. Pass that
#' data frame back to `img_scoring()` to resume. Use `saveRDS()` and
#' `readRDS()` to preserve the scores and scale across R sessions.
#'
#' File extensions are matched case-insensitively. The function reports and
#' omits paths without a recognized image extension. Displaying images
#' requires an interactive R session and the `magick` package.
#'
#' @return A data frame with `image_path` and integer `score` columns in input
#'   order. Unscored images have `NA` scores. Any additional columns in the
#'   input data frame are preserved. A partial result stores the maximum
#'   score in its `score_max` attribute. Results are returned to the caller;
#'   the function does not assign them to the global environment.
#' @md
#' @export
#' @examples
#' \dontrun{
#' paths <- list.files("images", full.names = TRUE)
#' partial <- img_scoring(paths, x = 10)  # Type q to quit early.
#' scores <- img_scoring(partial)
#' }
img_scoring <- function(paths, x = 5L, preload = TRUE) {
    results <- NULL
    if (is.data.frame(paths)) {
        results <- paths
        if (!all(c("image_path", "score") %in% names(results))) {
            stop("A data frame must have image_path and score columns.")
        }
        paths <- results[["image_path"]]
        saved_x <- attr(results, "score_max", exact = TRUE)
        if (missing(x) && !is.null(saved_x)) {
            x <- saved_x
        }
    }

    if (!is.character(paths) || !is.null(dim(paths))) {
        stop("paths must be a character vector of image paths.")
    }
    if (length(x) != 1L || !is.numeric(x) || is.complex(x) || !is.finite(x) ||
        x < 1 || x > .Machine$integer.max || x != floor(x)) {
        stop("x must be a positive whole number within R's integer range.")
    }
    if (!is.logical(preload) || length(preload) != 1L || is.na(preload)) {
        stop("preload must be TRUE or FALSE.")
    }

    image_extensions <- c(
        "apng", "avif", "bmp", "cur", "dib", "gif", "heic", "heif", "ico",
        "jfif", "jp2", "jpe", "jpeg", "jpg", "jxl", "pbm", "pgm", "png",
        "pnm", "ppm", "psd", "qoi", "svg", "svgz", "tga", "tif", "tiff",
        "webp", "xbm", "xpm"
    )
    keep <- tolower(tools::file_ext(paths)) %in% image_extensions
    if (any(!keep)) {
        skipped <- encodeString(paths[!keep], quote = '"')
        message(
            sprintf("Skipped %d path(s) without a recognized image extension:\n", length(skipped)),
            paste0("  ", skipped, collapse = "\n")
        )
        paths <- paths[keep]
        if (!is.null(results)) {
            results <- results[keep, , drop = FALSE]
        }
    }

    if (is.null(results)) {
        results <- data.frame(image_path = unname(paths), score = rep(NA_integer_, length(paths)))
    }
    scores <- results[["score"]]
    if (!is.null(dim(scores)) ||
        !((is.numeric(scores) && !is.complex(scores)) ||
          (is.logical(scores) && all(is.na(scores))))) {
        stop("The score column must contain numbers or NA values.")
    }
    pending <- which(is.na(scores))
    scored <- scores[!is.na(scores)]
    if (any(!is.finite(scored) | scored < 1 | scored > x | scored != floor(scored))) {
        stop(sprintf("Existing scores must be whole numbers from 1 to %d.", x))
    }
    results[["score"]] <- as.integer(scores)
    attr(results, "score_max") <- NULL

    if (length(pending) == 0L) {
        return(results)
    }
    if (!interactive()) {
        stop("Run img_scoring() in an interactive R console.")
    }
    if (!requireNamespace("magick", quietly = TRUE)) {
        stop("Install the magick package with install.packages('magick').")
    }

    read_image <- function(path) {
        image <- magick::image_read(path)[1L]
        grDevices::as.raster(image, native = TRUE)
    }

    if (preload) {
        message(sprintf("Loading %d unscored images...", length(pending)))
        images <- lapply(paths[pending], read_image)
    }

    for (j in seq_along(pending)) {
        i <- pending[[j]]
        image <- if (preload) images[[j]] else read_image(paths[[i]])
        width <- ncol(image)
        height <- nrow(image)
        graphics::plot.new()
        graphics::plot.window(c(0, width), c(0, height), asp = 1, xaxs = "i", yaxs = "i")
        graphics::rasterImage(image, 0, 0, width, height)
        cat(sprintf("\nImage %d of %d: %s\n", i, length(paths), paths[[i]]))

        repeat {
            answer <- trimws(readline(sprintf("Score (1 to %d, q to quit): ", x)))
            if (tolower(answer) %in% c("q", "quit")) {
                attr(results, "score_max") <- as.integer(x)
                return(results)
            }
            score <- suppressWarnings(as.numeric(answer))
            if (is.finite(score) && score >= 1 && score <= x && score == floor(score)) {
                results[["score"]][[i]] <- as.integer(score)
                break
            }
            cat(sprintf("Enter a whole number from 1 to %d.\n", x))
        }
    }

    return(results)
}
