# Rename an existing directory tree according to two equally sized vectors
# of before/after paths. No sanitization is performed here.
#
# plan_portable_renames() is the internal planner. The public function
# rename_portable_paths() returns the plan by default and executes it only
# with dry_run = FALSE.
#
# The mapping must preserve hierarchy (no arbitrary reparenting or merging).
# Existing unrelated destinations, inconsistent parent mappings, and
# case-insensitive target collisions are rejected. Symlinks may be renamed
# as entries but are not traversed within the tree; their targets are not rewritten.
# Operations are not transactional; avoid concurrent modifications.

.portable_rename_is_link <- function(x) {
    if (.Platform$OS.type == "windows") {
        links <- unname(fs::is_link(x))
        return(!is.na(links) & links)
    }
    target <- Sys.readlink(x)
    !is.na(target) & nzchar(target)
}

.portable_rename_exists <- function(x) {
    file.exists(x) | .portable_rename_is_link(x)
}

.portable_rename_key <- function(x) {
    # Case folding alone does not equate composed and decomposed Unicode.
    stringi::stri_trans_nfc(stringi::stri_trans_casefold(stringi::stri_trans_nfc(x)))
}

.portable_rename_system_alias <- function(x) {
    # macOS exposes these exact, root-level aliases. Do not treat arbitrary
    # shared ancestors as trusted: even a one-file mapping could otherwise
    # traverse a user-created link and rename a file outside the tree.
    allowed <- c("/tmp" = "/private/tmp", "/var" = "/private/var", "/etc" = "/private/etc")
    out <- rep(FALSE, length(x))
    if (!identical(Sys.info()[["sysname"]], "Darwin")) return(out)
    i <- which(x %in% names(allowed))
    if (length(i)) {
        targets <- Sys.readlink(x[i])
        targets <- ifelse(startsWith(targets, "/"), targets, paste0("/", targets))
        out[i] <- !is.na(targets) & targets == unname(allowed[x[i]])
    }
    out
}

# Parse absolute/relative paths without resolving symlinks or changing
# literal backslashes in POSIX filenames. Reject ".." because lexical
# normalization could change paths through symlinks.
.portable_rename_parse <- function(x) {
    windows <- .Platform$OS.type == "windows"
    x <- path.expand(x)
    if (windows) {
        x <- gsub("\\", "/", x, fixed = TRUE)
        if (grepl("^//[?.]/", x) || grepl("^[A-Za-z]:($|[^/])", x) ||
            grepl("^/[^/]", x) || identical(x, "/")) {
            stop("Unsupported Windows path: ", x, call. = FALSE)
        }
    }

    absolute <- if (windows) grepl("^([A-Za-z]:/|//)", x) else startsWith(x, "/")
    if (!absolute) {
        x <- paste0(getwd(), "/", x)
    }
    if (windows && grepl("^//", x)) {
        m <- regexpr("^//[^/]+/[^/]+", x)
        if (m[1L] < 0L) stop("Invalid UNC path: ", x, call. = FALSE)
        root <- paste0(regmatches(x, m), "/")
        rest <- substring(x, nchar(root))
    } else if (windows) {
        root <- substr(x, 1L, 3L)
        rest <- substring(x, 4L)
    } else {
        root <- "/"
        rest <- x
    }

    parts <- strsplit(rest, "/", fixed = TRUE)[[1L]]
    parts <- parts[nzchar(parts) & parts != "."]
    if (any(parts == "..")) {
        stop("Resolve '..' components before supplying paths: ", x, call. = FALSE)
    }
    list(root = root, parts = parts)
}

plan_portable_renames <- function(before, after) {
    before <- as.character(before)
    after <- as.character(after)
    if (length(before) != length(after) || anyNA(before) || anyNA(after) ||
        any(!nzchar(before)) || any(!nzchar(after))) {
        stop("before and after must be equally sized vectors of nonempty paths.",
             call. = FALSE)
    }

    empty <- data.frame(from = character(), to = character(),
                        final_path = character())
    if (!length(before)) return(empty)

    if (!requireNamespace("stringi", quietly = TRUE)) {
        stop("Install the stringi package to plan portable renames.", call. = FALSE)
    }
    if (.Platform$OS.type == "windows" && !requireNamespace("fs", quietly = TRUE)) {
        stop("Install the fs package to plan portable renames on Windows.", call. = FALSE)
    }

    # Include every ancestor, so a directory can never be assigned two
    # different destinations by different descendants.
    mappings <- Map(function(old, new) {
        a <- .portable_rename_parse(old)
        b <- .portable_rename_parse(new)
        aroot <- a$root
        broot <- b$root
        if (.Platform$OS.type == "windows") {
            aroot <- tolower(aroot)
            broot <- tolower(broot)
        }
        n <- length(a$parts)
        if (aroot != broot || n != length(b$parts)) {
            stop("Not an in-place rename: ", old, " -> ", new, call. = FALSE)
        }
        if (!n) return(NULL)
        prefix <- function(root, parts) {
            vapply(seq_along(parts), function(i) {
                paste0(root, paste(parts[seq_len(i)], collapse = "/"))
            }, character(1))
        }
        from <- prefix(a$root, a$parts)
        final <- prefix(a$root, b$parts)
        parent <- c(a$root, utils::head(from, -1L))
        data.frame(from = from, final_path = final, parent = parent,
                   old_name = a$parts, new_name = b$parts,
                   depth = seq_len(n), is_ancestor = seq_len(n) < n,
                   stringsAsFactors = FALSE)
    }, before, after)

    m <- do.call(rbind, mappings)
    if (is.null(m) || !nrow(m)) return(empty)

    # A path may be both explicitly listed and inferred from a child.
    # Combine ancestor flags before removing duplicate mappings.
    bad <- duplicated(m$from) & !duplicated(m[c("from", "final_path")])
    if (any(bad)) {
        stop("Inconsistent destinations for: ", m$from[which(bad)[1L]],
             call. = FALSE)
    }
    ancestors <- unique(m$from[m$is_ancestor])
    m <- m[!duplicated(m$from), , drop = FALSE]

    links <- ancestors[.portable_rename_is_link(ancestors)]
    changed_ancestors <- m$from[m$old_name != m$new_name]
    if (any(!.portable_rename_system_alias(links) | links %in% changed_ancestors)) {
        stop("The mapping traverses a symbolic link. Supply paths through real directories instead.",
             call. = FALSE)
    }

    # Refuse directory merges and all other final-path collisions, even on a
    # case-sensitive filesystem.
    keys <- .portable_rename_key(m$final_path)
    if (anyDuplicated(keys)) {
        stop("Multiple source paths map to the same destination: ",
             m$final_path[anyDuplicated(keys)], call. = FALSE)
    }

    groups <- split(seq_len(nrow(m)), m$parent)
    # Detect mixed spellings such as /var/... and /private/var/... referring
    # to the same physical parent directory before staging any operation.
    parents <- names(groups)
    if (anyDuplicated(.portable_rename_key(normalizePath(parents, winslash = "/", mustWork = TRUE)))) {
        stop("Multiple source directory paths refer to the same directory.", call. = FALSE)
    }
    for (idx in groups) {
        g <- m[idx, , drop = FALSE]
        parent <- g$parent[1L]
        if (!dir.exists(parent) || file.access(parent, 4L) != 0L) {
            stop("Missing or unreadable source directory: ", parent,
                 call. = FALSE)
        }
        # Exact source names, including dangling links and hidden files.
        entries <- list.files(parent, all.files = TRUE, no.. = TRUE)
        missing <- !g$old_name %in% entries
        if (any(missing)) {
            stop("Source path not found: ", g$from[which(missing)[1L]],
                 call. = FALSE)
        }
        changed <- g$old_name != g$new_name
        if (!any(changed)) next
        moving <- g$old_name[changed]
        occupied <- entries[!entries %in% moving]
        destination <- paste0(sub("/$", "", parent), "/", g$new_name[changed])
        new_keys <- .portable_rename_key(g$new_name[changed])
        collision <- new_keys %in% .portable_rename_key(occupied) |
            (.portable_rename_exists(destination) &
                 !new_keys %in% .portable_rename_key(moving))
        if (any(collision)) {
            stop("Destination conflicts with an unchanged entry: ",
                 g$final_path[changed][which(collision)[1L]], call. = FALSE)
        }
    }

    m <- m[m$old_name != m$new_name, , drop = FALSE]
    if (!nrow(m)) return(empty)
    m <- m[order(-m$depth, m$parent, m$old_name), , drop = FALSE]
    result <- data.frame(from = m$from,
                         to = paste0(sub("/$", "", m$parent), "/", m$new_name),
                         final_path = m$final_path,
                         stringsAsFactors = FALSE)
    rownames(result) <- NULL
    result
}

#' Rename files and directories in place
#'
#' Rename existing filesystem entries according to corresponding vectors of
#' source and destination paths, for example paths before and after applying
#' [make_portable_filepath()]. No additional filename sanitization or copying
#' is performed. Parent-directory renames are inferred from the path mappings
#' and processed after their descendants.
#'
#' @param before character vector of existing file or directory paths
#' @param after character vector of corresponding destination paths, of the
#'   same length as `before`. The mapping must preserve the directory hierarchy.
#' @param dry_run logical scalar; if TRUE (the default), validate the mapping
#'   and return the planned renames without changing the filesystem. If FALSE,
#'   execute the same validated plan.
#'
#' @return A data frame with columns `from` (the original path), `to`
#'   (the immediate destination before any parent-directory renames), and
#'   `final_path` (the destination after all renames). Rows are ordered by
#'   execution order. Returned invisibly when `dry_run = FALSE`.
#' @details
#' Include empty directories explicitly if their names should be changed.
#' Inconsistent parent mappings, directory merges, and conflicts with existing
#' destinations are rejected before any rename is attempted. Destination
#' collision checks ignore case and canonical Unicode spelling and also
#' check whether each destination already exists. Changed siblings are
#' staged under temporary names to support swaps and case-only renames.
#'
#' Relative and absolute paths are accepted, but `..` components must be
#' resolved before supplying paths. Traversal through symbolic links is
#' rejected, except for unchanged standard macOS root aliases `/tmp`, `/var`
#' and `/etc`. Links themselves may be renamed without rewriting their targets.
#'
#' If execution fails or is interrupted, the function attempts to roll back
#' completed renames in reverse order. Rollback is best effort, not a
#' transaction: another filesystem error or concurrent change can prevent
#' recovery. Preview the plan, back up important data and avoid concurrent
#' changes to the mapped tree.
#'
#' @md
#' @export
#'
#' @examples
#'
#' root <- tempfile("portable-")
#' dir.create(root)
#' dir.create(file.path(root, "my folder"))
#' before <- file.path(root, "my folder", "file!.txt")
#' file.create(before)
#' after <- make_portable_filepath(before, levels = 1)
#' rename_portable_paths(before, after)
#' rename_portable_paths(before, after, dry_run = FALSE)
#' unlink(root, recursive = TRUE)
rename_portable_paths <- function(before, after, dry_run = TRUE) {

    .ensure_package("stringi")

    if (.Platform$OS.type == "windows") {
        .ensure_package("fs")
    }

    if (!is.logical(dry_run) || length(dry_run) != 1L || is.na(dry_run)) {
        stop("dry_run must be TRUE or FALSE.", call. = FALSE)
    }
    plan <- plan_portable_renames(before, after)
    if (dry_run) return(plan)
    if (!nrow(plan)) return(invisible(plan))

    .portable_execute_renames(plan)
    invisible(plan)
}

# Kept separate from planning to permit deterministic tests of recovery.
.portable_execute_renames <- function(plan, rename_file = file.rename) {
    # Process groups in the already validated deepest-first order.
    parent <- dirname(plan$from)
    groups <- split(seq_len(nrow(plan)), factor(parent, levels = unique(parent)))
    moved_from <- moved_to <- character(2L * nrow(plan))
    n_moves <- 0L

    move <- function(from, to) {
        if (.portable_rename_exists(to)) {
            stop("Destination already exists: ", to, call. = FALSE)
        }
        if (!isTRUE(rename_file(from, to))) {
            stop("Could not rename: ", from, " -> ", to, call. = FALSE)
        }
    }
    record_move <- function(from, to) {
        # Do not let an interrupt occur between a successful rename and
        # recording the information needed to undo it.
        suspendInterrupts({
            move(from, to)
            n_moves <<- n_moves + 1L
            moved_from[n_moves] <<- from
            moved_to[n_moves] <<- to
        })
    }
    recover <- function(e) {
        suspendInterrupts({
            reason <- conditionMessage(e)
            if (!nzchar(reason)) reason <- "Rename interrupted."
            # Undo final sibling moves before their staging moves, and
            # restore renamed parents before their descendants.
            for (i in rev(seq_len(n_moves))) {
                failure <- tryCatch({
                    move(moved_to[i], moved_from[i])
                    NULL
                }, error = identity)
                if (!is.null(failure)) {
                    pending <- rev(seq_len(i))
                    print(data.frame(from = moved_to[pending], to = moved_from[pending]),
                          row.names = FALSE)
                    stop(reason, " Rollback incomplete: ", conditionMessage(failure),
                         ". Remaining reverse operations are printed above.", call. = FALSE)
                }
            }
            if (n_moves) stop(reason, " Completed renames were rolled back.", call. = FALSE)
            stop(reason, call. = FALSE)
        })
    }

    tryCatch({
        for (idx in groups) {
            g <- plan[idx, , drop = FALSE]
            # Temporary staging resolves swaps and case-only renames.
            g$temp <- vapply(seq_len(nrow(g)), function(i) {
                tempfile(".portable-", tmpdir = dirname(g$from[i]))
            }, character(1))
            if (any(!.portable_rename_exists(g$from))) {
                stop("A source path disappeared since planning.", call. = FALSE)
            }
            for (i in seq_len(nrow(g))) record_move(g$from[i], g$temp[i])
            for (i in seq_len(nrow(g))) record_move(g$temp[i], g$to[i])
        }
    }, error = recover, interrupt = recover)
    invisible(plan)
}
