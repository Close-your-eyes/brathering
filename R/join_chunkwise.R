#' Join large number of data frames chunkwise
#'
#' It is quicker with a reasonable number of chunk.
#'
#' @param df_list list of data frames
#' @param join_fun function to use for joining; must be one of dplyrs functions
#' @param join_by column(s) to join by; passed to "by" arg of join_fun
#' @param chunks number of chunks
#' @param progress print progress bar?
#' @param rm_invalid remove invalid list elements (e.g, no data frame or
#' no join_by column)
#'
#' @return a single data frame
#' @export
#'
#' @examples
#' df_list <- list(
#'   data.frame(id = 1:3, a = 4:6),
#'   data.frame(id = 2:4, b = 7:9),
#'   data.frame(id = 1:2, c = 10:11),
#'   data.frame(id = 3:4, d = 12:13)
#' )
#' join_chunkwise(df_list, join_by = "id", chunks = 2)
join_chunkwise <- function(df_list,
                           join_fun = dplyr::full_join,
                           join_by,
                           chunks = length(df_list)/10,
                           progress = F,
                           rm_invalid = F) {


    stopifnot("join_by is missing" = !missing(join_by),
              "df_list must be a list." = is.list(df_list),
              "chunks must be numeric." = is.numeric(chunks),
              "chunks must be length one." = length(chunks) == 1,
              "chunks must be greater than zero." = chunks > 0)

    if (!all(inds <- purrr::map_lgl(df_list, is.data.frame))) {
        if (rm_invalid) {
            df_list <- df_list[inds]
        } else {
            stop("df_list contains non data frame objects.")
        }
    }
    if (!all(inds <- purrr::map_lgl(df_list, ~join_by %in% names(.x)))) {
        if (rm_invalid) {
            df_list <- df_list[inds]
        } else {
            stop("join_by is not found in every df_list.")
        }
    }

    join_fun <- match.fun(join_fun)

    #chunks <- min(chunks, length(df_list))
    if (chunks > length(df_list)/2) {
        message("chunks is set to length(df_list)/2 to have at least two elements per chunk.")
        chunks <- length(df_list)/2
    }
    if (chunks > 1) {
        splits <- length(df_list)/chunks
        df_list <- split(df_list, ceiling(seq_along(df_list)/splits))
        df_list <- purrr::map(
            df_list,
            purrr::reduce,
            join_fun,
            by = join_by,
            .progress = progress
        )
    }
    # final join
    df_list <- purrr::reduce(df_list, join_fun, by = join_by)

    invisible(df_list)
}

