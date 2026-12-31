#' Outlier detection in high dimensional space
#'
#' For Seurat leverage score is calculated. For mclust cluster identities are
#' calculated followed by heuristic for outlier decision. Leverage score is
#' fast but may fail with very few observations.
#' Returned columns:
#' hdout: HDoutliers::HDoutliers
#' db: dbscan::dbsca
#' lvs: Seurat::LeverageScore
#' mah: stats::mahalanobis
#' lof: Rlof::lof
#' mv: mvoutlier::pcout
#' rb: robustbase::covMcd
#' mcl: mclust::Mclust
#'
#' @param df data frame or matrix with numeric columns only
#' @param pca run pca on df?
#' @param pcs number of components for pca
#' @param methods methods for outlier detection
#' @param return instead of outlier classification, return numeric result from
#' algorithm where possible (Seurat, mahalanobis, Rlof, mclust); for mclust
#' classification
#' @param lof_cores passed to cores of Rlof::lof
#'
#' @return matrix with cols being results from different outlier estimations
#' @export
#'
#' @examples
#' \dontrun{
#' library(ggplot2)
#' df <- brathering:::generate_datasets(row_powers = 4, col_seq = 10)[[1]]
#' um <- fcexpr::ff_calc_umap_tsne(exprs = as.matrix(df))
#' pc <- fcexpr::ff_calc_pca(exprs = as.matrix(df))[["x"]][,c(1,2)]
#' outmat <- brathering::outlier(df)
#'
#' dfres <- dplyr::bind_cols(as.data.frame(um), as.data.frame(pc),
#' as.data.frame(outmat))
#' dfres <- tidyr::pivot_longer(dfres, -c(UMAP_1, UMAP_2, PC1, PC2),
#' names_to = "method", values_to = "outlier")
#'
#' ggplot(dfres, aes(UMAP_1, UMAP_2)) +
#'     geom_point(aes(color = as.factor(outlier))) +
#'     facet_wrap(vars(method))
#'
#' ggplot(dfres, aes(PC1, PC2)) +
#'     geom_point(aes(color = as.factor(outlier))) +
#'     facet_wrap(vars(method))
#' # benchmark:
#' # for larger data exclude Rlof which uses a lot of resources:
#' df <- brathering:::generate_datasets(row_powers = 4, col_seq = 2)[[1]]
#' # unlist(as.list(formals(brathering::outlier)$methods)[-1])
#' mark <- bench::mark(
#'     HDoutliers  = brathering::outlier(df, pca = FALSE, methods = "HDoutliers"),
#'     dbscan      = brathering::outlier(df, pca = FALSE, methods = "dbscan"),
#'     Seurat      = brathering::outlier(df, pca = FALSE, methods = "Seurat"),
#'     mahalanobis = brathering::outlier(df, pca = FALSE, methods = "mahalanobis"),
#'     Rlof        = brathering::outlier(df, pca = FALSE, methods = "Rlof"),
#'     mvoutlier   = brathering::outlier(df, pca = FALSE, methods = "mvoutlier"),
#'     robustbase  = brathering::outlier(df, pca = FALSE, methods = "robustbase"),
#'     mclust      = brathering::outlier(df, pca = FALSE, methods = "mclust"),
#'     check = FALSE)
#'
#' # |expression  |      min|   median|   itr/sec| mem_alloc| gc/sec| n_itr| n_gc| total_time|
#' # |:-----------|--------:|--------:|---------:|---------:|------:|-----:|----:|----------:|
#' # |HDoutliers  |   24.6ms|   26.5ms|   31.8877|   16.22MB| 1.9930|    16|    1|   501.76ms|
#' # |dbscan      |  60.26ms|  60.69ms|   16.1279|  703.98KB| 0.0000|     9|    0|   558.04ms|
#' # |Seurat      |  20.77ms|  21.35ms|   41.4810|   72.66MB| 0.0000|    21|    0|   506.25ms|
#' # |mahalanobis | 255.22µs| 337.27µs| 2935.7615|    1.03MB| 0.0000|  1468|    0|   500.04ms|
#' # |Rlof        |    5.22s|    5.22s|    0.1916|    8.79GB| 0.7663|     1|    4|      5.22s|
#' # |mvoutlier   |   9.75ms|  10.31ms|   83.7210|    9.95MB| 1.9027|    44|    1|   525.55ms|
#' # |robustbase  |  30.03ms|  33.01ms|   30.1547|    4.79MB| 0.0000|    16|    0|    530.6ms|
#' # |mclust      |    7.49s|    7.49s|    0.1336|  664.98MB| 0.0000|     1|    0|      7.49s|
#'     }
outlier <- function(df,
                    pca = T,
                    pcs = 2,
                    return = c("outlier", "numeric"),
                    methods = c(
                      "HDoutliers",
                      "dbscan",
                      "Seurat",
                      "mahalanobis",
                      "Rlof",
                      "mvoutlier",
                      "robustbase",
                      "mclust"
                    ),
                    lof_cores = 1) {

    stopifnot(is.logical(pca),
              is.numeric(pcs))
    return <- rlang::arg_match(return)
    methods <- rlang::arg_match(methods, multiple = T)

    to_install <- intersect(c(
      "HDoutliers",
      "dbscan",
      "Seurat",
      "Rlof",
      "mvoutlier",
      "robustbase",
      "mclust"
    ), methods)
    brathering:::.ensure_packages(to_install)

    if (pca && pcs < ncol(df)) {
        df <- stats::prcomp(df)[["x"]][,c(1:pcs)]
    } else {
        df <- as.matrix(df)
    }

    ## 1
    hdout <- NULL
    if ("HDoutliers" %in% methods) {
        hdout <- HDoutliers::HDoutliers(df)
        hdout <- as.numeric(1:nrow(df) %in% hdout)
    }

    ## 2
    db <- NULL
    if ("dbscan" %in% methods) {
        db <- dbscan::dbscan(df, eps = 0.5)
        db <- as.numeric(db[["cluster"]] == 0)
    }

    ## 3
    lvs <- NULL
    if ("Seurat" %in% methods) {
        try(expr = {
            lvs <- Seurat::LeverageScore(t(as.matrix(df)))
            if (return == "outlier") {
                lvs <- as.numeric(outlier1d(lvs, return = "vec", minsum = 3))
            }
            #lvsquant <- quantile(lvs, 0)
        }, silent = T)
    }
    ## 4
    mah <- NULL
    if ("mahalanobis" %in% methods) {
        mah <- stats::mahalanobis(df, colMeans(df), stats::cov(df))
        if (return == "outlier") {
            mah <- as.numeric(mah >= stats::qchisq(0.99, df = 2))
        }
    }

    ## 5
    lof <- NULL
    if ("Rlof" %in% methods) {
        lof <- Rlof::lof(df, k = min(c(50, nrow(df)/2)), cores = lof_cores)
        if (return == "outlier") {
            lof <- as.numeric(lof > 1.5)
        }
    }

    ## 6
    #pr <- stats::prcomp(df, scale. = T)
    #pr <- as.numeric(outlier1d(x = pr$x[,1], return = "vec", minsum = 3))

    ## 7
    mv <- NULL
    if ("mvoutlier" %in% methods) {
        mv <- mvoutlier::pcout(df, outbound = 0.04)
        mv <- as.numeric(mv$wfinal01 != 1)
    }

    ## 8
    rb <- NULL
    if ("robustbase" %in% methods) {
        rb <- robustbase::covMcd(df, nsamp = 1000)
        rb <- as.numeric(rb$mcd.wt != 1)
    }

    ## 9
    mcl <- NULL
    if ("mclust" %in% methods) {
        #library(mclust)
        mclustBIC <- mclust::mclustBIC
        mcl <- mclust::Mclust(df, verbose = F)
        mclt <- table(mcl[["classification"]])
        if (return == "outlier") {
            fractions <- mclt/nrow(df)
            if (any(fractions < 0.2)) {
                # max. 20 % outliers possible
                # many groups of similar size --> no outlier
                mcl <- 0 # no outliers
            } else if (any(fractions > 0.8)) {
                # when there is one large group, the other groups are outlier
                mcl <- as.numeric(mcl[["classification"]] != names(which.max(mclt)))
            } else if (any(fractions <= 0.1)) {
                # small groups are outliers
                mcl <- as.numeric(mcl[["classification"]] != names(mclt)[which(fractions <= 0.1)])
            } else {
                # the smallest group is outlier
                mcl <- as.numeric(mcl[["classification"]] == names(which.min(mclt)))
            }
        } else {
            mcl <- mcl[["classification"]]
        }
    }

    out <- cbind(hdout, db, lvs, mah, lof, mv, rb, mcl)
    if (!is.null(rownames(df))) {
      rownames(out) <- rownames(df)
    }

    return(out)
}


#' Simple methods for outlier detection in 1D
#'
#' Three methods for outlier detection in 1 dimension:
#' 1st and 3rd quartile +/- 1.5*IQR, zscore > 1.5, hampel filter using
#' median +/- 3*MAD. When return is mat results from all methods are returned.
#' If return is vec results are collapsed by summation and minsum becomes
#' relevant.
#'
#' @param x numeric vector
#' @param return type to return
#' @param minsum 1,2 or 3: minimum number of methods
#' indicating an outlier, only if return is vec
#'
#' @return matrix or vector
#' @export
#'
#' @examples
#' x <- c(rnorm(1000), rnorm(20,mean = 10))
#' outlier1d(x, minsum = 3)
outlier1d <- function(x, return = c("vec", "mat"), minsum = 3) {
    return <- rlang::arg_match(return)

    mat <- as.matrix(data.frame(IQR = IQRout(x),
                                zscore = zscore(x),
                                hampel = hampel(x)))
    if (return == "mat") {
        return(mat)
    } else {
        return(apply(mat, 1, function(y) sum(y) >= minsum))
    }
}



IQRout <- function(x, fact = 1.5) {
    iqr <- stats::IQR(x)
    quants <- stats::quantile(x, c(0.25, 0.75))
    outlier <- as.numeric(x < (quants[1] - fact*iqr) | x > (quants[2] + fact*iqr))
    return(outlier)
}

hampel <- function(x, fact = 3) {
    lb <- stats::median(x) - fact * stats::mad(x, constant = 1)
    ub <- stats::median(x) + fact * stats::mad(x, constant = 1)
    outlier <- as.numeric(x < lb | x > ub)
    return(outlier)
}

zscore <- function(x, fact = 1.5) {
    outlier <- as.numeric(abs(scale(x)[,1]) > fact)
    return(outlier)
}



#' Generate Normal Datasets with Injected Outliers
#'
#' Generate a dataset for each combination of row count and column count,
#' with standard normal values and randomly injected shifts.
#'
#' @param row_powers Numeric vector of non-negative integer exponents. Each
#'   dataset has `10^r_power` rows for a given exponent.
#' @param col_seq Numeric vector of positive integer column counts.
#' @param outlier_frac Non-negative numeric scalar controlling the number of
#'   outlier injections per dataset: `ceiling(outlier_frac * n_rows)`.
#'   Defaults to `0.01`.
#' @param seed Integer seed passed to [set.seed()] for reproducibility.
#'   Defaults to `123`.
#'
#' @details
#' Initial values are drawn independently from a standard normal distribution.
#' Each outlier injection selects a row and column at random and adds a value
#' drawn from a normal distribution with mean 10 and standard deviation 5.
#'
#' Cells are selected with replacement, so a cell may receive multiple
#' injections. Consequently, `outlier_frac` does not specify the proportion
#' of distinct cells or rows containing outliers.
#'
#' This function resets and advances R's global random-number generator state.
#'
#' @returns A named list of data frames. Names follow the pattern
#'   \code{df_r} followed by the row count, \code{_c}, and the column count;
#'   columns are named \code{V1}, \code{V2}, and so on.
#'
#' @export
#'
#' @examples
#' datasets <- generate_datasets(
#'   row_powers = c(2, 3),
#'   col_seq = c(2, 5),
#'   outlier_frac = 0.01,
#'   seed = 123
#' )
generate_datasets <- function(row_powers = c(2,4,6),
                              col_seq = c(2, 10, 50),
                              outlier_frac = 0.01, seed = 123) {
    set.seed(seed)
    datasets <- list()

    for (r_power in row_powers) {
        n_rows <- 10^r_power
        for (n_cols in col_seq) {
            df_name <- paste0("df_r", n_rows, "_c", n_cols)

            # Generate normal data
            df <- matrix(stats::rnorm(n_rows * n_cols), nrow = n_rows, ncol = n_cols)

            # Inject outliers
            n_outliers <- ceiling(outlier_frac * n_rows)
            if (n_outliers > 0) {
                for (i in 1:n_outliers) {
                    row_idx <- sample(1:n_rows, 1)
                    col_idx <- sample(1:n_cols, 1)
                    df[row_idx, col_idx] <- df[row_idx, col_idx] + stats::rnorm(1, mean = 10, sd = 5)  # Large shift
                }
            }

            df <- as.data.frame(df)
            colnames(df) <- paste0("V", 1:n_cols)
            datasets[[df_name]] <- df
        }
    }
    return(datasets)
}
