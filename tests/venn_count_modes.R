library(brathering)

# venn_plot uses optional plotting dependencies.
packages <- c("ComplexUpset", "limma", "scales", "ggforce", "ggplot2", "Gmisc")
if (all(vapply(packages, requireNamespace, logical(1), quietly = TRUE))) {
    (function() {
        pdf_file <- tempfile(fileext = ".pdf")
        grDevices::pdf(pdf_file)
        on.exit({ grDevices::dev.off(); unlink(pdf_file) }, add = TRUE)

        # x occurs twice in A and once in B; missing pairs are ignored.
        dat <- data.frame(
            obs = c("x", "x", "x", "y", "z", NA, "ignored"),
            cat = c("A", "A", "B", "A", "B", "A", NA)
        )
        default <- venn_plot(dat)
        unique <- venn_plot(dat, count_mode = "unique")
        summed <- venn_plot(dat, count_mode = "sum")
        stopifnot(
            identical(default$data, unique$data),
            identical(unique$data$Counts, c(0, 1, 1, 1)),
            identical(summed$data$Counts, c(0, 1, 1, 3)),
            sum(summed$data$Counts) == 5,
            isTRUE(all.equal(summed$data$Counts_rel_total, c(0, .2, .2, .6))),
            summed$data$Counts_rel_A[4] == 3/4,
            summed$data$Counts_rel_B[4] == 3/4,
            identical(summed$data$label_total[4], "3 (60 %)"),
            inherits(try(venn_plot(dat, count_mode = "invalid"), silent = TRUE),
                     "try-error")
        )
        print(summed$plot)

        # All renderers should use the same weighted region counts.
        limma_sum <- venn_plot(dat, limma_plot = TRUE, count_mode = "sum")
        stopifnot(identical(summed$data, limma_sum$data))
        upset_unique <- venn_plot(dat, upset_plot = TRUE)
        upset_sum <- venn_plot(dat, upset_plot = TRUE, count_mode = "sum")
        intersection_rows <- function(x) rowSums(x) == ncol(x)
        stopifnot(nrow(upset_unique$data) == 3,
                  nrow(upset_sum$data) == 5,
                  sum(intersection_rows(upset_unique$data)) == 1,
                  sum(intersection_rows(upset_sum$data)) == 3)
        print(upset_sum$plot)

        # An observation in three sets contributes to the exact three-way
        # intersection, not separately to the two-way intersections.
        dat3 <- data.frame(
            obs = c("x", "x", "x", "x", "y", "y", "z"),
            cat = c("A", "A", "B", "C", "A", "B", "C")
        )
        region <- function(x, members) {
            keep <- vapply(seq_len(nrow(x)), function(i) {
                identical(as.logical(unlist(x[i, LETTERS[1:3]])), members)
            }, logical(1))
            x$Counts[keep]
        }
        summed3 <- venn_plot(dat3, count_mode = "sum")
        stopifnot(region(summed3$data, c(TRUE, TRUE, TRUE)) == 4,
                  region(summed3$data, c(TRUE, TRUE, FALSE)) == 2,
                  region(summed3$data, c(FALSE, TRUE, TRUE)) == 0,
                  sum(summed3$data$Counts) == nrow(dat3))
        print(summed3$plot)

        # Automatic backends for five and six sets.
        dat5 <- rbind(dat3, data.frame(obs = c("d", "e"), cat = c("D", "E")))
        summed5 <- venn_plot(dat5, count_mode = "sum")
        stopifnot(is.null(summed5$data_circ),
                  sum(summed5$data$Counts) == nrow(dat5))
        dat6 <- rbind(dat5, data.frame(obs = "f", cat = "F"))
        summed6 <- venn_plot(dat6, count_mode = "sum")
        stopifnot(is.null(summed6$data_circ),
                  ncol(summed6$data) == 6L,
                  nrow(summed6$data) == nrow(dat6))
    })()
}
