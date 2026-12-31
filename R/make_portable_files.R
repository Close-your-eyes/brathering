#' Make file paths portable
#'
#' Sanitize the final component of each path and, optionally, a specified
#' number of parent directory names. Path separators, roots, drive
#' prefixes, UNC server/share names, leading home-directory references,
#' and the special directory components `.` and `..` are preserved.
#' Both forward and backslashes are interpreted as path separators on
#' all platforms. Windows device namespace paths are not supported.
#'
#' @param x character vector of file paths or bare file names
#' @param allow single printable ASCII characters allowed in addition to
#'   ASCII letters and digits; Windows-forbidden characters are not allowed
#' @param repl literal replacement for a run of disallowed characters;
#'   an empty string removes the run. Disallowed characters at the ends
#'   of components are removed. Must not contain Windows-forbidden characters.
#' @param urldecode decode percent-encoded bytes within each component
#' @param make_unique make the resulting names unique, ignoring case?
#' @param repl_empty nonempty portable replacement for stems that become empty
#' @param try_deunicode use the optional deunicode package for additional
#'   transliteration, if installed; otherwise warn and use stringi alone
#'
#' @param levels a single nonnegative whole number or `Inf`. The final path
#'   component is always sanitized if it is an ordinary name. The nearest
#'   `levels` ordinary parent directory components are also sanitized:
#'   0 (the default) means only the final component, 1 also includes its
#'   containing directory, and `Inf` includes all parent directories.
#'
#' @md
#' @return character vector of modified paths, preserving missing values
#' @details
#' Levels count ordinary parent directory components, starting from the end of
#' the supplied path, without resolving the path against the filesystem.
#' Roots, drive prefixes, UNC authorities/shares, leading home references
#' and the special components `.` and `..` are preserved and do not count
#' towards the limit. A trailing separator identifies a final directory
#' component, which is treated like the final filename.
#'
#' Selected components are transliterated to ASCII, runs of disallowed
#' characters are replaced, Windows-reserved names and trailing dots/spaces
#' are avoided, and each sanitized component is limited to 255 bytes.
#' Conventional extensions and compound compressed extensions (gz, bz2,
#' xz) are preserved and sanitized separately from the filename stem.
#' Extension separator dots are structural and are retained even when
#' omitted from `allow`. Leading dots in dotfiles are retained if allowed.
#' Names which are too long are truncated, retaining the extension and
#' uniqueness suffix where possible.
#'
#' With `make_unique = TRUE`, uniqueness is checked on complete paths,
#' case-insensitively and after lexical normalization of separators and
#' directory references. Only ordinary final components can be renamed.
#' Existing files and filesystem aliases (such as symbolic links) are
#' not checked.
#' @export
#'
#' @examples
#' make_portable_filepath(file.path("my", "file", "path",
#'                                  c("n\u00e4me1", "n\u00e6me2",
#'                                    "name~3!", "name!!4")))
#' make_portable_filepath("path%20withspace/file!!1")
#' make_portable_filepath("path%20withspace/file!!1", urldecode = FALSE)
#' x <- "top folder/sub folder/file!.txt"
#' make_portable_filepath(x, levels = 0)
#' make_portable_filepath(x, levels = 1)
#' make_portable_filepath(x, levels = 2)
#' make_portable_filepath(x, levels = Inf)
#' make_portable_filepath(c("foo.foo", "a.tar.gz", "a.\u00e9"))
#' make_portable_filepath(c("file.txt", "FILE.txt"), make_unique = TRUE)
#' if (requireNamespace("deunicode", quietly = TRUE)) {
#'     make_portable_filepath(c("\u5317\u4eb0", "\U0001f984\u2623"),
#'                            try_deunicode = TRUE)
#' }
#' # Use rename_portable_paths() to rename file trees on disk.
make_portable_filepath <- function(x,
                                   allow = c("-", "."),
                                   repl = "_",
                                   urldecode = TRUE,
                                   make_unique = FALSE,
                                   repl_empty = "x",
                                   try_deunicode = FALSE,
                                   levels = 0) {

    if (!is.numeric(levels) || is.complex(levels) || length(levels) != 1L ||
        is.na(levels) || levels < 0 || levels != floor(levels)) {
        stop("levels must be a nonnegative whole number or Inf.", call. = FALSE)
    }

    settings <- .portable_settings(allow, repl, urldecode, make_unique,
                                   repl_empty, try_deunicode)
    parts <- lapply(as.character(x), .portable_path_parts,
                    settings = settings, levels = levels)

    .portable_finish(parts, settings, key = .portable_path_key)
}

.portable_check_flag <- function(x, arg) {
    if (!is.logical(x) || length(x) != 1L || is.na(x)) {
        stop(arg, " must be TRUE or FALSE.", call. = FALSE)
    }
}

# Check printable ASCII without allowing Windows-forbidden characters,
# including separators. In particular, a backslash is not a valid repl.
.portable_safe_chars <- function(x) {
    !is.na(x) & !grepl("[^ -~]", x, perl = TRUE) &
        !grepl('[<>:"/\\\\|?*]', x, perl = TRUE)
}

.portable_reserved <- function(x) {
    grepl("^(CON|PRN|AUX|NUL|COM[0-9]|LPT[0-9]|CONIN\\$|CONOUT\\$) *(\\.|$)",
          x, ignore.case = TRUE, perl = TRUE)
}

make_regex_pattern <- function(x = c(".", "-")) {
    if (is.null(x)) x <- character()
    if (!is.character(x) || anyNA(x) || any(nchar(x) != 1L) ||
        any(!.portable_safe_chars(x))) {
        stop("allow must contain single, portable ASCII characters.",
             call. = FALSE)
    }
    # Literal hex escapes also work for ], [, -, ^ and other metacharacters.
    escaped <- sprintf("\\x%02X", utf8ToInt(paste0(unique(x), collapse = "")))
    paste0("[^A-Za-z0-9", paste0(escaped, collapse = ""), "]+")
}

.portable_settings <- function(allow, repl, urldecode, make_unique,
                               repl_empty, try_deunicode) {
    .portable_check_flag(urldecode, "urldecode")
    .portable_check_flag(make_unique, "make_unique")
    .portable_check_flag(try_deunicode, "try_deunicode")
    pattern <- make_regex_pattern(allow)

    if (!is.character(repl) || length(repl) != 1L ||
        !.portable_safe_chars(repl)) {
        stop("repl must be a single portable ASCII string.", call. = FALSE)
    }
    if (!is.character(repl_empty) || length(repl_empty) != 1L ||
        !.portable_safe_chars(repl_empty) || !nzchar(repl_empty) ||
        nchar(repl_empty, type = "bytes") > 255L ||
        grepl("[. ]$", repl_empty) || .portable_reserved(repl_empty)) {
        stop("repl_empty must be a nonempty portable filename of up to 255 bytes.",
             call. = FALSE)
    }

    brathering:::.ensure_package("stringi")
    if (try_deunicode && !requireNamespace("deunicode", quietly = TRUE)) {
        warning("deunicode is not installed; using stringi alone.",
                call. = FALSE)
        try_deunicode <- FALSE
    }
    # A generated suffix must survive the sanitizer and fit within the limit.
    sep <- if ("." %in% allow) "." else if (nzchar(repl)) repl else
        if ("-" %in% allow) "-" else ""
    # Keep suffixes small even if repl is an unusually long string.
    sep <- substr(sep, 1L, 1L)
    list(pattern = pattern, repl = repl, urldecode = urldecode,
         make_unique = make_unique, repl_empty = repl_empty,
         try_deunicode = try_deunicode, sep = sep)
}

.portable_decode <- function(x, settings) {
    x <- suppressWarnings(stringi::stri_enc_toutf8(x, validate = TRUE))
    if (settings$urldecode) {
        # URLdecode() throws on malformed percent escapes and embedded NULs.
        # Decode valid escapes only; treat an encoded NUL as a control byte.
        x <- gsub("%(?![[:xdigit:]]{2})", "%25", x, perl = TRUE)
        x <- gsub("%00", "%01", x, fixed = TRUE)
        x <- utils::URLdecode(x)
        Encoding(x) <- "UTF-8"
    }
    # Invalid encoded UTF-8 is replaced, not allowed to break transliteration.
    suppressWarnings(stringi::stri_enc_toutf8(x, validate = TRUE))
}

.portable_clean <- function(x, settings) {
    x <- stringi::stri_trans_general(x, "Any-Latin; Latin-ASCII")
    if (settings$try_deunicode) {
        x <- deunicode::deunicode(x)
    }
    # Trim disallowed runs at either end; replace interior runs literally.
    p <- settings$pattern
    x <- sub(paste0("^", p), "", x, perl = TRUE)
    x <- sub(paste0(p, "$"), "", x, perl = TRUE)
    x <- gsub(p, settings$repl, x, perl = TRUE)
    sub("[. ]+$", "", x, perl = TRUE)
}

.portable_split_extension <- function(x) {
    # Split by position rather than replacing occurrences of the stem.
    # Recognize a compression suffix followed by an optional inner extension.
    extension <- character()
    if (grepl("\\.(gz|bz2|xz)$", x, ignore.case = TRUE, perl = TRUE)) {
        i <- regexpr("\\.(gz|bz2|xz)$", x, ignore.case = TRUE, perl = TRUE)[1L]
        prefix <- substr(x, 1L, i - 1L)
        if (grepl("[^.]", prefix)) {
            extension <- substring(x, i + 1L)
            x <- prefix
        }
    }
    i <- regexpr("\\.[\\p{L}\\p{M}\\p{N}]+$", x, perl = TRUE)[1L]
    if (i > 0L && grepl("[^.]", substr(x, 1L, i - 1L))) {
        extension <- c(substring(x, i + 1L), extension)
        x <- substr(x, 1L, i - 1L)
    }
    list(stem = x, extension = extension)
}

.portable_filename_parts <- function(x, settings, directory = FALSE) {
    if (is.na(x)) {
        return(list(path = NA_character_, rename = FALSE))
    }
    x <- .portable_decode(x, settings)
    p <- if (directory) list(stem = x, extension = character()) else
        .portable_split_extension(x)
    stem <- .portable_clean(p$stem, settings)
    if (!nzchar(stem)) {
        stem <- settings$repl_empty
    }
    ext <- vapply(p$extension, .portable_clean, character(1), settings = settings)
    ext <- ext[nzchar(ext)]
    ext <- if (length(ext)) paste0(".", paste(ext, collapse = ".")) else ""
    list(stem = stem, ext = ext, prefix = "", tail = "", rename = TRUE)
}

.portable_compose <- function(p, suffix = "") {
    # Both stem and extension are ASCII, so character counts equal byte counts.
    ext <- substr(p$ext, 1L, 254L - nchar(suffix))
    ext <- sub("[. ]+$", "", ext, perl = TRUE)
    room <- 255L - nchar(ext) - nchar(suffix)
    stem <- substr(p$stem, 1L, room)
    if (!nzchar(suffix) && !nzchar(ext)) {
        stem <- sub("[. ]+$", "", stem, perl = TRUE)
    }
    if (!nzchar(stem)) {
        stem <- "x"
    }
    name <- paste0(stem, suffix, ext)
    # Check after transliteration, suffixing and truncation.
    if (.portable_reserved(name) ||
        (isTRUE(p$protect_home) && startsWith(name, "~"))) {
        name <- paste0("x", substr(stem, 1L, room - 1L), suffix, ext)
    }
    paste0(p$prefix, name, p$tail)
}

.portable_path_parts <- function(x, settings, levels) {
    if (is.na(x)) {
        return(list(path = NA_character_, rename = FALSE))
    }
    if (!nzchar(x)) {
        p <- .portable_filename_parts(x, settings)
        p$protect_home <- TRUE
        return(p)
    }
    # A Windows device namespace has special parsing rules; do not silently
    # corrupt it. Ordinary drive-relative, rooted and UNC paths are supported.
    if (grepl("^[\\\\/]{2}[?.][\\\\/]", x, perl = TRUE)) {
        stop("Windows device namespace paths are not supported.", call. = FALSE)
    }
    drive <- if (grepl("^[A-Za-z]:", x)) substr(x, 1L, 2L) else ""
    rest <- substring(x, nchar(drive) + 1L)
    m <- gregexpr("[^/\\\\]+", rest, perl = TRUE)
    components <- regmatches(rest, m)[[1L]]
    if (!length(components)) {
        return(list(path = x, rename = FALSE))
    }
    # Keep UNC authority/share names and leading ~ / ~user references intact.
    unc <- !nzchar(drive) && grepl("^[\\\\/]{2}[^\\\\/]", rest, perl = TRUE)
    home <- !nzchar(drive) && grepl("^~[^/\\\\]*($|[/\\\\])", rest, perl = TRUE)
    protected <- seq_along(components) <= (if (unc) 2L else if (home) 1L else 0L)
    protected <- protected | components %in% c(".", "..")
    last <- length(components)
    end_sep <- regexpr("[/\\\\]+$", rest, perl = TRUE)
    tail_length <- if (end_sep[1L] > 0L) attr(end_sep, "match.length") else 0L
    trailing <- tail_length > 0L
    # Select the nearest ordinary parent components. Protected components
    # are skipped without consuming a level.
    parents <- which(seq_along(components) < last & !protected)
    parents <- utils::tail(parents, min(levels, length(parents)))
    for (i in parents) {
        folder <- .portable_filename_parts(components[i], settings, directory = TRUE)
        folder$protect_home <- i == 1L && !nzchar(drive) &&
            !grepl("^[/\\\\]", rest, perl = TRUE)
        components[i] <- .portable_compose(folder)
    }
    if (protected[last]) {
        regmatches(rest, m) <- list(components)
        return(list(path = paste0(drive, rest), rename = FALSE))
    }
    p <- .portable_filename_parts(components[last], settings, directory = trailing)
    # Rebuild around the original separator runs, including trailing slashes.
    components[last] <- ""
    regmatches(rest, m) <- list(components)
    p$prefix <- paste0(drive, substr(rest, 1L, nchar(rest) - tail_length))
    p$tail <- if (tail_length) substring(x, nchar(x) - tail_length + 1L) else ""
    p$protect_home <- !nzchar(p$prefix)
    p
}

.portable_path_key <- function(x) {
    # Lexical comparison only; never resolve symlinks or expand home paths.
    x <- gsub("\\", "/", x, fixed = TRUE)
    drive <- if (grepl("^[A-Za-z]:", x)) substr(x, 1L, 2L) else ""
    x <- substring(x, nchar(drive) + 1L)
    unc <- !nzchar(drive) && grepl("^//[^/]", x)
    absolute <- startsWith(x, "/")
    bits <- strsplit(x, "/", fixed = TRUE)[[1L]]
    bits <- bits[nzchar(bits)]
    anchor <- if (unc) min(2L, length(bits)) else
        if (length(bits) && !absolute && !nzchar(drive) && startsWith(bits[1L], "~")) 1L else 0L
    stack <- utils::head(bits, anchor)
    remaining <- if (anchor) bits[-seq_len(anchor)] else bits
    for (b in remaining) {
        if (b == ".") {
            next
        }
        if (b == "..") {
            if (length(stack) > anchor && utils::tail(stack, 1L) != "..") {
                stack <- utils::head(stack, -1L)
            } else if (!absolute) {
                stack <- c(stack, b)
            }
        } else {
            stack <- c(stack, b)
        }
    }
    root <- if (unc) "//" else if (absolute) "/" else ""
    stringi::stri_trans_casefold(paste0(drive, root, paste(stack, collapse = "/")))
}

.portable_finish <- function(parts, settings, key) {
    out <- vapply(parts, function(p) {
        if (p$rename) .portable_compose(p) else p$path
    }, character(1))
    if (!settings$make_unique || !length(out)) {
        return(out)
    }
    valid <- which(!is.na(out))
    keys <- vapply(out[valid], key, character(1), USE.NAMES = FALSE)
    # Reserve original outputs too, so numbered names are not needlessly
    # renamed when encountered after an earlier collision.
    occupied <- new.env(hash = TRUE, parent = emptyenv())
    seen <- new.env(hash = TRUE, parent = emptyenv())
    counters <- new.env(hash = TRUE, parent = emptyenv())
    # Environment keys cannot be empty (e.g. the normalized key for ".").
    keys <- paste0("path:", keys)
    for (k in keys) assign(k, TRUE, occupied)
    # Non-renamable paths take precedence over names that can be changed.
    for (j in seq_along(valid)) {
        if (!parts[[valid[j]]]$rename) assign(keys[j], TRUE, seen)
    }
    for (j in seq_along(valid)) {
        i <- valid[j]
        k <- keys[j]
        if (!parts[[i]]$rename || !exists(k, seen, inherits = FALSE)) {
            assign(k, TRUE, seen)
            next
        }
        n <- if (exists(k, counters, inherits = FALSE))
            get(k, counters, inherits = FALSE) else 1L
        repeat {
            candidate <- .portable_compose(parts[[i]], paste0(settings$sep, n))
            candidate_key <- paste0("path:", key(candidate))
            if (!exists(candidate_key, occupied, inherits = FALSE)) {
                break
            }
            n <- n + 1L
        }
        assign(k, n + 1L, counters)
        out[i] <- candidate
        assign(candidate_key, TRUE, occupied)
        assign(candidate_key, TRUE, seen)
    }
    out
}
