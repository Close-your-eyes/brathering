library(brathering)

(function() {
    root <- tempfile("portable-renames-")
    dir.create(root)
    on.exit(unlink(root, recursive = TRUE), add = TRUE)
    dir.create(file.path(root, "my folder"))
    dir.create(file.path(root, "my folder", "empty folder"))
    file <- file.path(root, "my folder", "file!.txt")
    writeLines("original contents", file)

    before <- c(file, file.path(root, "my folder", "empty folder"))
    after <- file.path(root, "my_folder", c("file.txt", "empty_folder"))
    original_entries <- list.files(root, recursive = TRUE,
                                   include.dirs = TRUE, all.files = TRUE)

    # Dry run is the default, returns a visible plan, and changes nothing.
    preview <- withVisible(rename_portable_paths(before, after))
    stopifnot(
        preview$visible,
        identical(names(preview$value), c("from", "to", "final_path")),
        nrow(preview$value) == 3L,
        identical(preview$value, rename_portable_paths(before, after, dry_run = TRUE)),
        identical(original_entries, list.files(root, recursive = TRUE,
                                              include.dirs = TRUE, all.files = TRUE)),
        identical(readLines(file), "original contents"),
        !any(file.exists(after))
    )

    # Invalid dry_run values are rejected before execution.
    for (flag in list(NA, logical(), c(TRUE, FALSE), 0, "FALSE")) {
        stopifnot(inherits(try(rename_portable_paths(before, after, dry_run = flag),
                              silent = TRUE), "try-error"))
    }
    stopifnot(file.exists(file))

    # Execution returns the same plan invisibly and moves files and directories.
    executed <- withVisible(rename_portable_paths(before, after, dry_run = FALSE))
    stopifnot(
        !executed$visible,
        identical(executed$value, preview$value),
        identical(readLines(after[1L]), "original contents"),
        dir.exists(after[2L]),
        !dir.exists(file.path(root, "my folder"))
    )

    # The planner remains internal; the public function is exported.
    stopifnot(
        "rename_portable_paths" %in% getNamespaceExports("brathering"),
        !("plan_portable_renames" %in% getNamespaceExports("brathering"))
    )

    # Empty input and no-op mappings also return correctly shaped plans.
    stopifnot(
        identical(names(rename_portable_paths(character(), character())),
                  c("from", "to", "final_path")),
        nrow(rename_portable_paths(after, after)) == 0L,
        !withVisible(rename_portable_paths(after, after, dry_run = FALSE))$visible
    )

    # Both dry run and execution reject a conflicting destination before moving.
    occupied <- file.path(root, "occupied.txt")
    writeLines("keep", occupied)
    for (flag in c(TRUE, FALSE)) {
        stopifnot(inherits(try(rename_portable_paths(after[1L], occupied, dry_run = flag),
                              silent = TRUE), "try-error"))
        stopifnot(identical(readLines(after[1L]), "original contents"),
                  identical(readLines(occupied), "keep"))
    }
})()
