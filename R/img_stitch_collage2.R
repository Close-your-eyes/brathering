#' Stitch images into a collage
#'
#' Arrange images from left to right and top to bottom. Control padding and
#' proportional scaling independently along rows and columns.
#'
#' @param images A character vector of image file paths or a `magick-image`
#'   object. Each image frame occupies one cell, in input order.
#' @param rows A positive whole number of rows. Defaults to `1` when `cols` is
#'   `NULL`. Images are distributed as evenly as possible, with any extra
#'   images going to the first rows. Empty rows are omitted.
#' @param cols A positive whole number of columns, or `NULL` to use `rows`.
#'   Each row fills to this count before the next row begins. Supply either
#'   `rows` or `cols` to control the layout.
#' @param row_mode `"pad"` (the default), `"scale"`, or one of these values per
#'   occupied row. `"pad"` uses the tallest height in each row and centers
#'   shorter images vertically. `"scale"` uses the shortest height as the
#'   scaling target. Use `NULL` to apply only `col_mode`.
#' @param background Background color for padding, gaps, and empty cells.
#'   Defaults to `"white"`. Use `"none"` for a transparent background.
#' @param row_gap Vertical gap between rows in pixels, as a non-negative whole
#'   number. Defaults to `0`.
#' @param col_gap Horizontal gap between columns in pixels, as a non-negative
#'   whole number. Defaults to `0`.
#' @param col_mode `"pad"` (the default), `"scale"`, or one of these values per
#'   occupied column. `"pad"` uses the widest width in each column and centers
#'   narrower images horizontally. `"scale"` uses the narrowest width as the
#'   scaling target. Use `NULL` to apply only `row_mode`.
#'
#' @details
#' Scaling preserves aspect ratios. When both modes are `"scale"` throughout,
#' the image with the smallest pixel area supplies the cell width and height.
#' Each image is shrunk as needed to fit those dimensions and centered in its
#' cell. With mixed mode vectors, the reference is chosen from the images
#' scaled on both axes, and their row and column limits also apply.
#'
#' If both modes are `NULL`, rows use `"pad"`.
#'
#' @return A single-frame `magick-image` containing the collage. Save it with
#'   `magick::image_write()`.
#' @md
#' @export
#' @examples
#' if (requireNamespace("magick", quietly = TRUE)) {
#'   photos <- magick::image_join(
#'     magick::image_blank(120, 80, "steelblue"),
#'     magick::image_blank(80, 120, "gold"),
#'     magick::image_blank(100, 100, "tomato")
#'   )
#'   padded <- img_stitch_collage2(photos, cols = 2, row_gap = 8, col_gap = 8)
#'   scaled <- img_stitch_collage2(photos, cols = 2, row_mode = "scale",
#'                                col_mode = "scale")
#'   magick::image_info(scaled)
#' }
img_stitch_collage2 <- function(images,
                                rows = 1,
                                cols = NULL,
                                row_mode = "pad",
                                background = "white",
                                row_gap = 0,
                                col_gap = 0,
                                col_mode = "pad") {
    if (!missing(rows) && !is.null(rows) && !is.null(cols)) {
        stop("Supply only one of rows or cols.", call. = FALSE)
    }
    count <- if (is.null(cols)) rows else cols
    if (!is.numeric(count) || length(count) != 1L || !is.finite(count) ||
        count < 1 || count != floor(count)) {
        stop("rows or cols must be a positive whole number.", call. = FALSE)
    }

    for (gap in list(row_gap, col_gap)) {
        if (!is.numeric(gap) || length(gap) != 1L || !is.finite(gap) ||
            gap < 0 || gap > .Machine$integer.max || gap != floor(gap)) {
            stop("row_gap and col_gap must be non-negative whole pixel counts.",
                 call. = FALSE)
        }
    }

    if (length(images) == 0L) {
        stop("Supply at least one image.", call. = FALSE)
    }
    if (is.character(images)) {
        images <- magick::image_read(images)
    }
    if (!inherits(images, "magick-image")) {
        stop("images must be file paths or a magick-image object.", call. = FALSE)
    }

    positions <- seq_along(images)
    image_count <- length(positions)
    if (is.null(cols)) {
        row_count <- min(rows, image_count)
        row_numbers <- seq_len(row_count)
        base_size <- image_count %/% row_count
        rows_with_extra <- image_count %% row_count
        row_sizes <- base_size + (row_numbers <= rows_with_extra)
        row_ids <- rep.int(row_numbers, row_sizes)
    } else {
        row_ids <- (positions - 1L) %/% cols + 1L
    }
    row_indices <- split(positions, row_ids)
    col_ids <- sequence(lengths(row_indices))
    col_indices <- split(positions, col_ids)
    if (is.null(row_mode) && is.null(col_mode)) {
        row_mode <- "pad"
    }

    plan_axis <- function(sizes, groups, axis_mode, argument) {
        group_count <- length(groups)
        if (is.null(axis_mode)) {
            return(list(target = rep(NA_integer_, group_count),
                        scale = rep(FALSE, group_count)))
        }
        if (!length(axis_mode) %in% c(1L, group_count) ||
            !all(axis_mode %in% c("pad", "scale"))) {
            stop(sprintf('%s needs "pad" or "scale", once or as a vector of length %d.',
                         argument, group_count),
                 call. = FALSE)
        }
        scale <- rep_len(axis_mode == "scale", group_count)
        target <- vapply(seq_along(groups), function(i) {
            values <- sizes[groups[[i]]]
            if (scale[i]) min(values) else max(values)
        }, integer(1L))
        list(target = target, scale = scale)
    }

    append_with_gap <- function(parts, gap, stack = FALSE) {
        if (gap > 0 && length(parts) > 1L) {
            size <- magick::image_info(parts[1L])
            spacer <- if (stack) {
                magick::image_blank(size$width, gap, color = background)
            } else {
                magick::image_blank(gap, size$height, color = background)
            }
            spaced <- rep(list(spacer), 2L * length(parts) - 1L)
            spaced[seq.int(1L, length(spaced), by = 2L)] <-
                lapply(seq_along(parts), function(i) parts[i])
            parts <- magick::image_join(spaced)
        }
        magick::image_append(parts, stack = stack)
    }

    images <- magick::image_repage(images)
    info <- magick::image_info(images)
    row_plan <- plan_axis(info$height, row_indices, row_mode, "row_mode")
    col_plan <- plan_axis(info$width, col_indices, col_mode, "col_mode")
    scale_both <- row_plan$scale[row_ids] & col_plan$scale[col_ids]
    if (any(scale_both)) {
        candidates <- which(scale_both)
        areas <- as.double(info$width[candidates]) * info$height[candidates]
        smallest <- candidates[which.min(areas)]
        reference_size <- c(info$width[smallest], info$height[smallest])
        if (all(scale_both)) {
            col_plan$target[] <- reference_size[1L]
            row_plan$target[] <- reference_size[2L]
        }
    }

    tiles <- lapply(positions, function(i) {
        image <- images[i]
        row <- row_ids[i]
        col <- col_ids[i]
        size <- c(info$width[i], info$height[i])
        bounds <- c(col_plan$target[col], row_plan$target[row])
        scale_axes <- c(col_plan$scale[col], row_plan$scale[row])
        limits <- ifelse(scale_axes, bounds, NA_integer_)
        if (scale_both[i]) {
            limits <- pmin(limits, reference_size)
        }
        if (any(size > limits, na.rm = TRUE)) {
            geometry <- paste(ifelse(is.na(limits), "", limits), collapse = "x")
            image <- magick::image_resize(image, geometry)
            resized <- magick::image_info(image)
            size <- c(resized$width, resized$height)
        }
        bounds[is.na(bounds)] <- size[is.na(bounds)]
        if (any(bounds != size)) {
            image <- magick::image_extent(image, sprintf("%dx%d", bounds[1L], bounds[2L]),
                                          gravity = "center", color = background)
        }
        image
    })

    by_column <- is.null(row_mode)
    groups <- if (by_column) col_indices else row_indices
    inner_gap <- if (by_column) row_gap else col_gap
    outer_gap <- if (by_column) col_gap else row_gap
    strips <- lapply(groups, function(group) {
        append_with_gap(magick::image_join(tiles[group]), inner_gap, stack = by_column)
    })

    strip_info <- magick::image_info(magick::image_join(strips))
    widths <- strip_info$width
    heights <- strip_info$height
    if (by_column) {
        heights[] <- max(heights)
    } else {
        widths[] <- max(widths)
    }
    gravity <- if (!by_column && !is.null(col_mode)) "west" else "center"
    aligned <- lapply(seq_along(strips), function(i) {
        magick::image_extent(strips[[i]], sprintf("%dx%d", widths[i], heights[i]),
                             gravity = gravity, color = background)
    })

    append_with_gap(magick::image_join(aligned), outer_gap, stack = !by_column)
}
