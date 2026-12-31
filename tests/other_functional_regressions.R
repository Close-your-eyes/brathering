library(brathering)

fails <- function(expr) inherits(try(force(expr), silent = TRUE), "try-error")

# Number padding: scalar, vector, overall and index-wise widths, uneven digit
# counts, and nonnumeric, missing and empty entries.
x <- c("w344r5t6", "w3r1t69", "w3r3t7q98")
stopifnot(
    identical(pad_num_in_str(x, len = "overall_max"),
              c("w344r005t006", "w003r001t069", "w003r003t007q098")),
    identical(pad_num_in_str(x, len = "indwise_max"),
              c("w344r5t06", "w003r1t69", "w003r3t07q98")),
    identical(pad_num_in_str(x, len = c(4, 2, 3), len_indwise_remain = 4),
              c("w0344r05t006", "w0003r01t069", "w0003r03t007q0098")),
    identical(pad_num_in_str(c("a1b2", "a123", "none", NA, ""),
                             len = "indwise_max", len_indwise_remain = 2),
              c("a001b02", "a123", "none", NA, "")),
    identical(pad_num_in_str(c("Inf", "Infinity", NA, "", "none")),
              c("Inf", "Infinity", NA, "", "none")),
    identical(pad_num_in_str(character()), character()),
    identical(pad_num_in_str(c(1, 20, 200)), c("001", "020", "200")),
    fails(pad_num_in_str(x, len = c(1, 2))), fails(pad_num_in_str(x, len = NA)),
    fails(pad_num_in_str(x, len = 1.5)), fails(pad_num_in_str(x, pad = "00"))
)

# Word-group frequencies; count occurrences at distinct positions, including
# repeated words, and preserve the result schema when no groups exist.
if (requireNamespace("gtools", quietly = TRUE)) {
    out <- count_subset_word_groups(c("a b a", "a b", NA, ""))
    counts <- setNames(out$count, out$subset)
    stopifnot(identical(unname(counts[c("a", "b", "a b", "b a", "a b a")]),
                        c(3L, 2L, 2L, 1L, 1L)),
              all(diff(out$count) <= 0), !anyNA(out$subset))
    nonconsecutive <- count_subset_word_groups("a b c", collapse = "_", min_len = 2,
                                                consecutive_only = FALSE)
    consecutive <- count_subset_word_groups("a b c", collapse = "_", min_len = 2)
    stopifnot(setequal(nonconsecutive$subset, c("a_b", "a_c", "b_c", "a_b_c")),
              setequal(consecutive$subset, c("a_b", "b_c", "a_b_c")),
              identical(count_subset_word_groups(character()),
                        data.frame(count = integer(), subset = character())),
              identical(count_subset_word_groups(c("a", "", NA), min_len = 3),
                        data.frame(count = integer(), subset = character())),
              fails(count_subset_word_groups("a b", min_len = 0)))
}

# One-hot encoding: factors in first-observed order, explicit missing category,
# no unused levels, no invalid/missing or duplicate column names.
f <- factor(c("low", "high", NA, "low"), levels = c("high", "low", "unused"))
enc <- make_one_hot(f)
stopifnot(identical(names(enc), c("low", "high", "<NA>")),
          identical(enc$low, c(1L, 0L, 0L, 1L)),
          identical(enc[["<NA>"]], c(0L, 0L, 1L, 0L)),
          all(rowSums(enc) == 1), !anyNA(enc),
          identical(make_one_hot(data.frame(group = f)), enc),
          identical(make_one_hot(data.frame(id = seq_along(f), group = f), col = "group"), enc),
          fails(make_one_hot(data.frame(group = f), col = "wrong")),
          identical(dim(make_one_hot(character())), c(0L, 0L)))
enc_missing <- make_one_hot(c(1, NA, NaN, 2))
enc_collision <- make_one_hot(c("<NA>", NA, "", "<empty>"))
stopifnot(identical(names(enc_missing), c("1", "<NA>", "2")),
          identical(enc_missing[["<NA>"]], c(0L, 1L, 1L, 0L)),
          all(rowSums(enc_collision) == 1), !anyDuplicated(names(enc_collision)),
          all(nzchar(names(enc_collision))), !anyNA(names(enc_collision)))
# A factor may contain both a literal NA level and a missing factor code.
# Both display as NA and must use the same missing-value indicator.
explicit_na <- factor(c("a", NA, "b"), exclude = NULL)
explicit_na[3L] <- NA_integer_
enc_na_factor <- make_one_hot(explicit_na)
stopifnot(identical(names(enc_na_factor), c("a", "<NA>")),
          identical(enc_na_factor[["<NA>"]], c(0L, 1L, 1L)))

# Type recording/restoration: preserve ordered levels, including unused
# levels, and convert the labels of factors rather than their integer codes.
original <- data.frame(id = c(20L, 10L),
                       group = ordered(c("medium", "low"), levels = c("low", "medium", "high")),
                       category = factor(c("x", "y"), levels = c("y", "x", "z")))
recorded <- coltypes_record(original)
stopifnot(identical(unname(recorded[["group"]]), "ordered"),
          identical(attr(recorded, "factor_levels")$group, c("low", "medium", "high")))
imported <- data.frame(id = factor(c("20", "10")), group = c("medium", "low"),
                       category = c("x", "y"))
restored <- coltypes_apply_by_name(imported, recorded)
stopifnot(identical(restored, original), is.ordered(restored$group), !is.ordered(restored$category),
          identical(coltypes_apply_by_name(data.frame(id = factor(c("1.5", "2.5", NA))),
                                           c(id = "numeric"))$id, c(1.5, 2.5, NA_real_)),
          is.ordered(coltypes_apply_by_name(data.frame(group = c("a", "b")),
                                             c(group = "ordered"))$group),
          !is.ordered(coltypes_apply_by_name(data.frame(group = original$group),
                                             c(group = "factor"))$group),
          identical(coltypes_apply_by_name(imported, character()), imported),
          fails(coltypes_apply_by_name(imported, c(nonexistent = "numeric"))))

# Grid binning: count name is always 'n', input names are unique, and even
# extreme finite coordinates and subnormal spacings cannot produce NaNs.
check_grid <- function(x, bins = 2, mode = "occupied") {
    out <- grid_bin_2d(x, bins = bins, mode = mode)
    stopifnot(all(is.finite(as.matrix(out[, 1:2, drop = FALSE]))),
              is.finite(attr(out, "grid_spacing")), attr(out, "grid_spacing") > 0,
              all(out$n > 0L), sum(out$n) == nrow(x),
              identical(attr(out, "n_occupied"), nrow(out)),
              !anyDuplicated(names(out)), tail(names(out), 1) == "n")
    out
}
x <- data.frame(n = c(0, 0, 10, 10), y = c(0, 0, 10, 10), color = c(1, NA, 3, 5))
grid <- check_grid(x)
stopifnot(identical(names(grid), c("n.1", "y", "color", "n")),
          identical(grid$color, c(1, 4)), identical(grid$n, c(2L, 2L)))
names(x) <- c("n", "n", "n")
stopifnot(!anyDuplicated(names(check_grid(x))))
for (mode in c("occupied", "theoretical")) {
    check_grid(data.frame(x = c(-1e308, 1e308), y = c(1, 2), color = c(1, 2)), mode = mode)
    check_grid(data.frame(x = c(-.Machine$double.xmax, .Machine$double.xmax),
                          y = c(1, 2), color = c(1, 2)), bins = 10, mode = mode)
    tiny <- .Machine$double.xmin * .Machine$double.eps
    check_grid(data.frame(x = c(0, tiny), y = c(0, 0), color = c(1, 2)), mode = mode)
    different_scales <- check_grid(data.frame(x = c(1e308, 1e308),
                                               y = c(1e-300, 3e-300), color = c(1, 2)),
                                   bins = 5, mode = mode)
    if (mode == "occupied") stopifnot(nrow(different_scales) == 2L)
    constant <- check_grid(data.frame(x = c(1e308, 1e308), y = c(tiny, tiny),
                                      color = c(NA_real_, NA_real_)), mode = mode)
    stopifnot(nrow(constant) == 1L, constant$x == 1e308, constant$y == tiny,
              is.na(constant$color), constant$n == 2L)
}

# CLI option handling can be tested without opening a browser or touching
# real image folders. The default launcher must be the exported img_sorter.
cli <- brathering:::.image_sorter_cli
stopifnot(identical(formals(cli)$launch, quote(img_sorter)))
parsed <- cli(c("--input", "my images", "--mode", "copy", "--rate", "0.5",
                "--port", "4000", "--recursive", "--no-browser"), launch = function(...) list(...))
stopifnot(identical(parsed, list(input_dir = "my images", mode = "copy", rate = 0.5,
                                port = 4000, recursive = TRUE, launch_browser = FALSE)),
          fails(cli(c("--rate"), launch = function(...) list(...))),
          any(grepl("img_sorter.R", capture.output(cli("--help")), fixed = TRUE)))

# Score a synthetic image in a PDF graphics device with an injected console
# response. Neither completed nor partial/resumed results should mutate a
# caller's existing global scoring_results variable.
if (requireNamespace("magick", quietly = TRUE)) {
    (function() {
        root <- tempfile("score-tests-")
        dir.create(root)
        on.exit(unlink(root, recursive = TRUE), add = TRUE)
        image <- file.path(root, "test.png")
        magick::image_write(magick::image_blank(16, 16, "white"), image)
        grDevices::pdf(file.path(root, "scores.pdf"))
        on.exit(grDevices::dev.off(), add = TRUE, after = FALSE)
        previous <- exists("scoring_results", envir = .GlobalEnv, inherits = FALSE)
        if (previous) saved <- get("scoring_results", envir = .GlobalEnv, inherits = FALSE)
        assign("scoring_results", "sentinel", envir = .GlobalEnv)
        on.exit(if (previous) assign("scoring_results", saved, envir = .GlobalEnv) else
                    rm("scoring_results", envir = .GlobalEnv), add = TRUE)
        score <- img_scoring
        env <- new.env(parent = environment(score))
        env$interactive <- function() TRUE
        env$readline <- function(...) "3"
        environment(score) <- env
        complete <- score(image, x = 5, preload = FALSE)
        stopifnot(identical(complete$score, 3L),
                  identical(get("scoring_results", envir = .GlobalEnv), "sentinel"))
        env$readline <- function(...) "q"
        partial <- score(image, x = 10, preload = TRUE)
        stopifnot(is.na(partial$score), identical(attr(partial, "score_max"), 10L))
        env$readline <- function(...) "8"
        resumed <- score(partial, preload = FALSE)
        stopifnot(identical(resumed$score, 8L),
                  identical(get("scoring_results", envir = .GlobalEnv), "sentinel"))
    })()
}
