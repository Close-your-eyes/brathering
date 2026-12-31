library(brathering)

# Extensions are extracted by position, including compound extensions.
stopifnot(identical(
    make_portable_filepath(c("a.a", "foo.foo", "a.tar.gz", "foo.tar.GZ",
                             ".gitignore", ".profile.gz", "a.\u00e9")),
    c("a.a", "foo.foo", "a.tar.gz", "foo.tar.GZ", ".gitignore",
      ".profile.gz", "a.e")
))
unicode_ext <- make_portable_filepath("a.\u5317\u4e0d")
stopifnot(grepl("^a\\.[A-Za-z0-9_]+$", unicode_ext))

# Empty and missing values are handled after cleaning; path references stay intact.
stopifnot(identical(
    make_portable_filepath(c("", "!!!", ".", "..", " ", "\U0001f984", NA),
                           repl_empty = "EMPTY"),
    c("EMPTY", "EMPTY", ".", "..", "EMPTY", "EMPTY", NA_character_)
))
stopifnot(identical(make_portable_filepath(character()), character()))
stopifnot(identical(make_portable_filepath(NA_character_), NA_character_))

# Invalid runs, literal replacements and allowed regex metacharacters.
stopifnot(identical(
    make_portable_filepath(c("a!!b", "a!!!!b"), repl = "XX"),
    rep("aXXb", 2)
))
stopifnot(identical(make_portable_filepath("a!b", repl = "$"), "a$b"))
stopifnot(identical(make_portable_filepath("a!b", repl = ""), "ab"))
stopifnot(identical(
    make_portable_filepath(c("a!b", "a[b", "a]b", "a^b", "a--b"),
                           allow = c("[", "]", "^", "-")),
    c("a_b", "a[b", "a]b", "a^b", "a--b")
))
stopifnot(identical(make_portable_filepath("a!b", allow = "]"), "a_b"))
stopifnot(inherits(try(make_portable_filepath("x", allow = ":"), silent = TRUE),
                   "try-error"))
stopifnot(inherits(try(make_portable_filepath("x", repl = "/"), silent = TRUE),
                   "try-error"))
stopifnot(inherits(try(make_portable_filepath("x", repl = "\\1"), silent = TRUE),
                   "try-error"))
stopifnot(inherits(try(make_portable_filepath("x", repl_empty = "NUL"), silent = TRUE),
                   "try-error"))
stopifnot(inherits(try(make_portable_filepath("x", urldecode = NA), silent = TRUE),
                   "try-error"))

# ASCII and platform constraints apply to complete names after transliteration.
stopifnot(identical(
    make_portable_filepath(c("CON", "C\u00d6N.txt", "\uff23\uff2f\uff2e.txt",
                             "NUL.txt", "COM1.png", "LPT9.tar.gz", "a.")),
    c("xCON", "xCON.txt", "xCON.txt", "xNUL.txt", "xCOM1.png", "xLPT9.tar.gz", "a")
))
long <- make_portable_filepath(rep(paste0(strrep("a", 255), ".txt"), 3),
                               make_unique = TRUE)
stopifnot(all(nchar(long, type = "bytes") == 255L),
          all(endsWith(long, ".txt")), !anyDuplicated(long))
long_ext <- make_portable_filepath(rep(paste0("abc.", strrep("z", 300)), 2),
                                   make_unique = TRUE)
stopifnot(all(nchar(long_ext, type = "bytes") <= 255L), !anyDuplicated(long_ext))

# Uniqueness is based on final names, not the pre-sanitized stems.
stopifnot(identical(
    make_portable_filepath(c("a", "a", "a_1"), allow = character(),
                           make_unique = TRUE),
    c("a", "a_2", "a_1")
))
stopifnot(identical(
    make_portable_filepath(c("a.txt", "A.txt", "a.csv", NA, NA),
                           make_unique = TRUE),
    c("a.txt", "A.1.txt", "a.csv", NA_character_, NA_character_)
))
stopifnot(!anyDuplicated(tolower(make_portable_filepath(
    c("a.txt", "a.txt", "a_1.txt"), allow = "-", make_unique = TRUE
))))

# Decode valid percent escapes only, and never let encoded separators
# or special directory components become structural path elements.
stopifnot(identical(
    make_portable_filepath(c("caf%C3%A9.txt", "a%00b", "a%ZZb", "a%2Fb")),
    c("cafe.txt", "a_b", "a_ZZb", "a_b")
))
stopifnot(identical(make_portable_filepath("a%20b", urldecode = FALSE), "a_20b"))
stopifnot(identical(
    make_portable_filepath(c("dir%2Fname/a.txt", "%2E%2E/a.txt"),
                           levels = Inf),
    c("dir_name/a.txt", "x/a.txt")
))

# Preserve relative/absolute paths, anchors, separator runs and directory
# references, independently of the host operating system.
paths <- c("file.txt", "./file.txt", "../file.txt", "a/../file.txt",
           "/file.txt", "/", "a//b/f", "C:/file.txt", "C:foo.txt", "C:/",
           "C:\\Users\\foo.txt", "\\\\server\\share\\foo.txt",
           "//server/share/foo.txt", "//server/share", "~/file.txt",
           "~alice/file.txt", "a/folder//", ".", "..", "a/.", NA)
for (n in c(0, 1, Inf)) {
    stopifnot(identical(make_portable_filepath(paths, levels = n),
                       paths))
}
stopifnot(identical(
    make_portable_filepath(c("my folder/file!.txt", "foo.foo/f.txt",
                             "!!!/f.txt", "C:\\my folder\\file!.txt",
                             "dir!/name!/", "//server/share/my dir/a.txt"),
                           levels = Inf),
    c("my_folder/file.txt", "foo.foo/f.txt", "x/f.txt",
      "C:\\my_folder\\file.txt", "dir/name/", "//server/share/my_dir/a.txt")
))
stopifnot(identical(
    make_portable_filepath("my folder/file!.txt", levels = 0),
    "my folder/file.txt"
))
stopifnot(identical(
    make_portable_filepath(c("a/f.txt", "b/f.txt", "./f.txt", "f.txt",
                             "a/../f.txt", "a!/X.txt", "A?/x.txt"),
                           levels = Inf, make_unique = TRUE),
    c("a/f.txt", "b/f.txt", "./f.txt", "f.1.txt", "a/../f.2.txt",
      "a/X.txt", "A/x.1.txt")
))
stopifnot(identical(
    make_portable_filepath(c("C:/a/f.txt", "c:\\A\\F.txt"), make_unique = TRUE),
    c("C:/a/f.txt", "c:\\A\\F.1.txt")
))
stopifnot(identical(make_portable_filepath(c("dir", "dir/."),
                                          make_unique = TRUE),
                    c("dir.1", "dir/.")))
stopifnot(identical(make_portable_filepath("!~alice/f", allow = "~",
                                         levels = Inf),
                    "x~alice/f"))
stopifnot(identical(make_portable_filepath("", repl_empty = "EMPTY"), "EMPTY"))
stopifnot(inherits(try(make_portable_filepath("\\\\?\\C:\\foo.txt"), silent = TRUE),
                   "try-error"))

# deunicode is optional: no compiler checks, prompts, or installation.
if (requireNamespace("deunicode", quietly = TRUE)) {
    stopifnot(nzchar(make_portable_filepath("\U0001f984", try_deunicode = TRUE)))
} else {
    warned <- FALSE
    result <- withCallingHandlers(
        make_portable_filepath("a.txt", try_deunicode = TRUE),
        warning = function(w) {
            warned <<- grepl("deunicode is not installed", conditionMessage(w),
                             fixed = TRUE)
            invokeRestart("muffleWarning")
        }
    )
    stopifnot(warned, identical(result, "a.txt"))
}

# A single path API supports a bounded number of parent directory levels.
path <- "top folder/middle folder/bottom folder/file!.txt"
expected <- c("top folder/middle folder/bottom folder/file.txt",
              "top folder/middle folder/bottom_folder/file.txt",
              "top folder/middle_folder/bottom_folder/file.txt",
              "top_folder/middle_folder/bottom_folder/file.txt")
stopifnot(identical(
    vapply(0:3, function(n) make_portable_filepath(path, levels = n), character(1)),
    expected
))
stopifnot(identical(make_portable_filepath(path, levels = Inf), expected[4L]),
          identical(make_portable_filepath(path, levels = 100), expected[4L]),
          identical(make_portable_filepath(path), expected[1L]))
# Protected anchors/references do not consume levels; separators are preserved.
stopifnot(identical(
    make_portable_filepath(c("top folder/sub folder/./f!.txt",
                             "/top folder/sub folder/f!.txt",
                             "C:\\top folder\\sub folder\\f!.txt",
                             "//my server/my share/top folder/f!.txt",
                             "~/top folder/f!.txt", "top folder/sub folder//",
                             "top folder/./.."),
                           levels = 1),
    c("top folder/sub_folder/./f.txt",
      "/top folder/sub_folder/f.txt",
      "C:\\top folder\\sub_folder\\f.txt",
      "//my server/my share/top_folder/f.txt",
      "~/top_folder/f.txt", "top_folder/sub_folder//",
      "top_folder/./..")
))
stopifnot(identical(make_portable_filepath(c("a.txt", NA, "", "/"), levels = Inf),
                    c("a.txt", NA_character_, "x", "/")))

# Bare filenames use the same path API; separators are always structural.
stopifnot(identical(make_portable_filepath(c("a!.txt", "b?.tar.gz", NA), levels = 0),
                    c("a.txt", "b.tar.gz", NA_character_)),
          identical(make_portable_filepath("a/b.txt", levels = 0), "a/b.txt"),
          identical(make_portable_filepath("a\\b.txt", levels = 0), "a\\b.txt"))

# Uniqueness continues to be computed on final complete paths.
stopifnot(identical(
    make_portable_filepath(c("top folder/a!/f.txt", "top folder/a?/f.txt"),
                           levels = 1, make_unique = TRUE),
    c("top folder/a/f.txt", "top folder/a/f.1.txt")
))
for (bad in list(-1, -Inf, 0.5, NA_real_, NaN, "1", TRUE, c(1, 2), NULL, 1i)) {
    stopifnot(inherits(try(make_portable_filepath(path, levels = bad), silent = TRUE),
                       "try-error"))
}

# The public signature has only the unified path arguments.
stopifnot(identical(names(formals(make_portable_filepath)),
                    c("x", "allow", "repl", "urldecode", "make_unique",
                      "repl_empty", "try_deunicode", "levels")))
