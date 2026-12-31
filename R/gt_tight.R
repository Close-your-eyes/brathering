#' Make a tight gt table by default
#'
#' @param df data frame
#' @param font_size font size
#' @param font_family family
#'
#' @returns gt table
#' @export
#'
#' @examples
#' if (requireNamespace("gt", quietly = TRUE)) {
#'   df <- data.frame(x = c("FIB", "MES", "PT"), y = c(12, 8, 20))
#'   gt_tight(df) |>
#'     gt::tab_style(
#'       style = gt::cell_fill(color = "lightgreen"),
#'       locations = gt::cells_body(columns = c(x, y),
#'                                  rows = x %in% c("FIB", "MES"))
#'     )
#' }
gt_tight <- function(df,
                     font_size = 11,
                     font_family = "Arial") {
    brathering:::.ensure_packages(c("gt"))
    gt::gt(df) |>
        gt::tab_options(
            table.font.size = gt::px(font_size),
            table.font.names = font_family,
            data_row.padding = gt::px(0),
            column_labels.padding = gt::px(0),
            table.border.top.width = gt::px(0),
            #table.border.bottom.width = gt::px(0),
            #heading.border.bottom.width = gt::px(0),
            #row_group.border.top.width = gt::px(0),
            #row_group.border.bottom.width = gt::px(0),
            column_labels.border.top.width = gt::px(0),
            #column_labels.border.bottom.width = gt::px(0),
            #table_body.border.top.width = gt::px(0),
            table_body.border.bottom.width = gt::px(0)
        )

    # gt::opt_css(
    #   css = "
    #     .gt_table {
    #       border-collapse: collapse !important;
    #       margin: 0 !important;
    #     }
    #     .gt_row, .gt_col_headings, .gt_heading, .gt_footnote {
    #       padding: 0px !important;
    #     }
    #     .gt_col_heading {
    #       font-weight: 600 !important;
    #     }
    #     .gt_row {
    #       border-bottom: none !important;
    #     }
    #     ")

}
