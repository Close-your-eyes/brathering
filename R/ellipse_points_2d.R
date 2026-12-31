#' Sample points on ellipse with cov matrix
#'
#' @param mu center coordinates
#' @param covmat covariance matrix
#' @param n number of points
#' @param c Nonnegative scaling factor for the covariance matrix;
#'   semi-axis lengths are proportional to \code{sqrt(c)}.
#' @param tol Numeric tolerance for detecting negative scale factors and
#'   negative covariance eigenvalues.
#'
#' @returns An \code{n} by 2 matrix with columns \code{x} and \code{y}.
#' @export
#'
#' @examples
#' pts <- ellipse_points_2d()
#' plot(pts, asp = 1, type = "l", xlim = c(-4, 4), ylim = c(-4, 4))
#' lines(ellipse_points_2d(c = 3), col = "firebrick")
#' lines(ellipse_points_2d(mu = c(1, 1), covmat = c(4, 0, 0, 1)),
#'       col = "cornflowerblue")
#' lines(ellipse_points_2d(mu = c(-1, -1), covmat = c(4, 1, 1, 1)),
#'       col = "forestgreen")
#' lines(ellipse_points_2d(mu = c(-1, -1), covmat = c(4, -1, -1, 1)),
#'       col = "hotpink")
ellipse_points_2d <- function(mu = c(0,0),
                              covmat = matrix(c(1, 0, 0, 1), nrow = 2),
                              n = 100,
                              c = 1,
                              tol = 1e-10) {

    if (!is.matrix(covmat)) {
        covmat <- matrix(covmat, nrow = 2)
    }

    if (!all(dim(covmat) == c(2, 2))) {
        stop("covmat must be a 2x2 matrix.")
    }

    if (length(mu) != 2) {
        stop("mu must have length 2.")
    }

    if (c < -tol) {
        stop("c must be nonnegative.")
    }

    # if (max(abs(covmat - t(covmat))) > tol) {
    #     stop("covmat must be symmetric.")
    # }

    eig <- eigen(covmat, symmetric = TRUE)
    if (any(eig$values < -tol)) {
        stop("covmat must be positive semidefinite; negative eigenvalues found.")
    }

    # clamp tiny negative values caused by roundoff
    lam <- pmax(eig$values, 0)

    angles <- seq(0, 2 * pi, length.out = n)

    # Eigen decomposition
    eig <- eigen(covmat)
    Q <- eig$vectors
    L <- diag(sqrt(eig$values * c))

    # Unit circle
    circle <- rbind(cos(angles), sin(angles))

    # Transform
    ellipse <- t(Q %*% L %*% circle)
    colnames(ellipse) <- c("x", "y")
    # Shift by mean
    ellipse <- sweep(ellipse, 2, mu, "+")

    return(ellipse)
}



#' Rotate a two-dimensional covariance matrix
#'
#' @param covmat A 2 by 2 covariance matrix or a numeric vector of length 4
#'   in column-major order.
#' @param theta Rotation angle in radians.
#'
#' @returns The rotated 2 by 2 covariance matrix.
#' @export
#'
#' @examples
#' covmat <- diag(c(4, 1))
#' plot(ellipse_points_2d(covmat = covmat), type = "l", asp = 1,
#'      xlim = c(-2, 2), ylim = c(-2, 2))
#' lines(ellipse_points_2d(covmat = rotate_cov_2d(covmat, pi / 2)),
#'       col = "firebrick")
#' lines(ellipse_points_2d(covmat = rotate_cov_2d(covmat, pi / 4)),
#'       col = "forestgreen")
rotate_cov_2d <- function(covmat = c(1,0, 0,1),
                       theta = pi*0) {
    if (!is.matrix(covmat)) {
        covmat <- matrix(covmat, nrow = 2)
    }
    R <- matrix(c(
        cos(theta), -sin(theta),
        sin(theta),  cos(theta)
    ), nrow = 2, byrow = TRUE)

    covmat2 <- R %*% covmat %*% t(R)
    return(covmat2)
}


#' Generate Points on an Ellipsoid
#'
#' This function generates points on the surface of an ellipsoid defined by a center \code{mu} and a covariance matrix \code{covmat}.
#' The ellipsoid is scaled by the factor \code{c} (typically 1 for standard deviation ellipses).
#'
#' @param mu A numeric vector of length 3 specifying the center of the ellipsoid (default \code{c(0,0,0)}).
#' @param covmat A 3x3 covariance matrix (or a vector of 9 elements) defining the shape of the ellipsoid.
#'   If a vector is provided, it is converted to a 3x3 matrix in column-major order.
#' @param n_theta Number of points in the azimuthal angle (theta) direction (default 50).
#' @param n_phi Number of points in the polar angle (phi) direction (default 25).
#' @param c Scaling factor for the ellipsoid (default 1). Controls the size (e.g., c=1 for 1 standard deviation).
#'
#' @keywords internal
#' @return A matrix with 3 columns ("x", "y", "z") and \code{n_theta * n_phi} rows, representing points on the ellipsoid surface.
#'
#' @examples
#' # This is an internal helper, not part of the exported API.
#' pts <- brathering:::ellipsoid_points_3d()
#' head(pts)
#' pts2 <- brathering:::ellipsoid_points_3d(covmat = diag(c(5, 1, 1)))
#' pts3 <- brathering:::ellipsoid_points_3d(
#'   mu = c(2, -1, 3), covmat = diag(c(2, 3, 1)), c = 2
#' )
#' rotated <- brathering:::ellipsoid_points_3d(
#'   covmat = rotate_cov_3d(diag(c(5, 1, 1)), Rz = pi / 4)
#' )
ellipsoid_points_3d <- function(mu = c(0,0,0),
                                covmat = c(1,0,0, 0,1,0, 0,0,1),
                                n_theta = 50,
                                n_phi = 25,
                                c = 1) {
    if (!is.matrix(covmat)) {
        covmat <- matrix(covmat, nrow = 3)
    }
    eig <- eigen(covmat)
    Q <- eig$vectors
    A <- Q %*% diag(sqrt(eig$values * c))

    theta <- seq(0, 2*pi, length.out = n_theta)
    phi   <- seq(0, pi, length.out = n_phi)

    grid <- expand.grid(theta = theta, phi = phi)

    # unit sphere points
    u <- rbind(
        cos(grid$theta) * sin(grid$phi),
        sin(grid$theta) * sin(grid$phi),
        cos(grid$phi)
    )

    # transform sphere -> ellipsoid
    pts <- t(A %*% u)
    pts <- sweep(pts, 2, mu, "+")

    colnames(pts) <- c("x", "y", "z")
    pts
}

#' Sample random points on an ellipsoid
#'
#' @param mu Numeric vector of length 3 giving the center of the ellipsoid.
#' @param covmat Symmetric positive semidefinite 3 by 3 covariance matrix,
#'   or a numeric vector of length 9 in column-major order.
#' @param n Number of random points to generate.
#' @param c Nonnegative scaling factor for the covariance matrix;
#'   semi-axis lengths are proportional to \code{sqrt(c)}.
#'
#' @returns An \code{n} by 3 matrix with columns \code{x}, \code{y},
#'   and \code{z}. Points are generated by transforming random unit-sphere
#'   directions, not by uniformly sampling ellipsoid surface area.
#' @export
#'
#' @examples
#' set.seed(1)
#' pts <- ellipsoid_points_3d_ran(covmat = diag(c(4, 1, 1)), n = 100)
#' head(pts)
ellipsoid_points_3d_ran <- function(
        mu = c(0,0,0),
        covmat = c(1,0,0, 0,1,0, 0,0,1),
        n = 1000,
        c = 1
) {
    if (!is.matrix(covmat)) {
        covmat <- matrix(covmat, nrow = 3)
    }
    eig <- eigen(covmat)
    Q <- eig$vectors
    A <- Q %*% diag(sqrt(eig$values * c))

    U <- matrix(stats::rnorm(3 * n), nrow = 3)
    U <- sweep(U, 2, sqrt(colSums(U^2)), "/")  # normalize columns

    pts <- t(A %*% U)
    pts <- sweep(pts, 2, mu, "+")

    colnames(pts) <- c("x", "y", "z")
    pts
}




#' Rotate a three-dimensional covariance matrix
#'
#' @param covmat A 3 by 3 covariance matrix or a numeric vector of length 9
#'   in column-major order.
#' @param Rx Rotation about the x-axis in radians.
#' @param Ry Rotation about the y-axis in radians.
#' @param Rz Rotation about the z-axis in radians.
#'
#' @returns The rotated 3 by 3 covariance matrix, applying the x-, y-,
#'   then z-axis rotations.
#' @export
#'
#' @examples
#' rotate_cov_3d(diag(c(4, 2, 1)), Rz = pi / 4)
rotate_cov_3d <- function(covmat = c(1,0,0, 0,1,0, 0,0,1),
                          Rx = 0*pi,
                          Ry = 0*pi,
                          Rz = 0*pi) {
    if (!is.matrix(covmat)) {
        covmat <- matrix(covmat, nrow = 3)
    }
    rot_x <- function(theta) {
        matrix(c(
            1, 0, 0,
            0, cos(theta), -sin(theta),
            0, sin(theta),  cos(theta)
        ), 3, 3, byrow = TRUE)
    }

    rot_y <- function(theta) {
        matrix(c(
            cos(theta), 0, sin(theta),
            0, 1, 0,
            -sin(theta), 0, cos(theta)
        ), 3, 3, byrow = TRUE)
    }

    rot_z <- function(theta) {
        matrix(c(
            cos(theta), -sin(theta), 0,
            sin(theta),  cos(theta), 0,
            0, 0, 1
        ), 3, 3, byrow = TRUE)
    }
    R <- rot_z(Rz) %*% rot_y(Ry) %*% rot_x(Rx)
    covmat_rot <- R %*% covmat %*% t(R)
    return(covmat_rot)
}



#' Get rotation matrix for nD
#'
#' Rotates the plane of 2 dimensions
#'
#' @param n total dimensions
#' @param i dim1 to rotate
#' @param j dim2 to rotate
#' @param theta angle in radians
#'
#' @returns An \code{n} by \code{n} Givens rotation matrix.
#' @export
#'
#' @examples
#' # Combine multiple rotations
#' R <- diag(4)
#' R <- givens_rotation(4, 1, 2, pi/6) %*% R
#' R <- givens_rotation(4, 2, 3, pi/4) %*% R
#' R <- givens_rotation(4, 3, 4, pi/3) %*% R
givens_rotation <- function(n, i, j, theta) {
    R <- diag(n)

    R[i, i] <- cos(theta)
    R[j, j] <- cos(theta)
    R[i, j] <- -sin(theta)
    R[j, i] <-  sin(theta)

    R
}
