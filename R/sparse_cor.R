#' Compute exact Pearson or Spearman correlation on a sparse dgCMatrix
#'
#' Computes pairwise correlations across columns of a sparse
#' \code{dgCMatrix} using \code{Matrix::crossprod()} without materialising a
#' dense \code{nrow(X) x ncol(X)} matrix. Falls back to
#' \code{stats::cor(as.matrix(X), method = method)} for unsupported matrix
#' classes, \code{method = "kendall"}, missing values, or (for Spearman)
#' negative entries.
#'
#' @param X Numeric matrix or sparse \code{dgCMatrix}.
#' @param method One of \code{"spearman"}, \code{"pearson"}, or
#'   \code{"kendall"} (abbreviations supported via \code{match.arg}).
#' @returns Correlation matrix with column names preserved.
#' @keywords internal
#' @importFrom stats cor
#' @importFrom methods is
sparse_cor <- function(X, method = "spearman") {
    method <- match.arg(method, choices = c("spearman", "pearson", "kendall"))
    if (method == "kendall" ||
        !methods::is(X, "dgCMatrix") ||
        !requireNamespace("Matrix", quietly = TRUE)) {
        return(stats::cor(as.matrix(X), method = method))
    }
    x_vals <- X@x
    if (any(!is.finite(x_vals))) {
        return(stats::cor(as.matrix(X), method = method))
    }
    n <- nrow(X)
    k <- ncol(X)
    cn <- colnames(X)
    if (n <= 1L || k == 0L) {
        return(stats::cor(as.matrix(X), method = method))
    }

    if (method == "spearman") {
        if (any(x_vals < 0)) {
            return(stats::cor(as.matrix(X), method = method))
        }
        p <- X@p
        delta_x <- numeric(length(x_vals))
        a <- numeric(k)
        diag_var <- numeric(k)
        for (j in seq_len(k)) {
            s <- p[j] + 1L
            e <- p[j + 1L]
            if (s > e) {
                a[j] <- 0
                diag_var[j] <- 0
                next
            }
            col_vals <- x_vals[s:e]
            pos <- col_vals > 0
            m_j <- sum(pos)
            if (m_j == 0L) {
                a[j] <- 0
                diag_var[j] <- 0
                next
            }
            z_j <- n - m_j
            ## Zero entries tie at rank (z_j + 1) / 2.
            ## Shifting all ranks by -(z_j + 1) / 2 makes zero entries exactly 0,
            ## preserving sparsity while giving exact centered cross-products:
            ##   delta_pos = rank(pos, "average") + (z_j - 1) / 2
            ##   mean(delta) = m_j / 2
            r_pos <- rank(col_vals[pos], ties.method = "average")
            delta_pos <- r_pos + (z_j - 1) / 2
            delta_col <- numeric(length(col_vals))
            delta_col[pos] <- delta_pos
            delta_x[s:e] <- delta_col
            a_j <- m_j / 2
            a[j] <- a_j
            ## Exact cancellation-free column variance
            diag_var[j] <- if (length(unique(col_vals[pos])) == 1L && z_j == 0L) {
                0
            } else {
                sum((delta_pos - a_j)^2) + z_j * (a_j^2)
            }
        }
        D <- Matrix::drop0(
            methods::new("dgCMatrix", i = X@i, p = X@p, x = delta_x, Dim = X@Dim)
        )
        cov_mat <- as.matrix(Matrix::crossprod(D)) - n * tcrossprod(a)
        diag_var[diag_var <= 0] <- NA_real_
        sd_vec <- sqrt(diag_var)
        cor_mat <- cov_mat / tcrossprod(sd_vec)
        diag(cor_mat) <- 1
        dimnames(cor_mat) <- list(cn, cn)
        return(cor_mat)
    }

    ## Pearson on finite dgCMatrix
    mu <- Matrix::colMeans(X)
    cov_mat <- as.matrix(Matrix::crossprod(X)) - n * tcrossprod(mu)
    p <- X@p
    x_vals <- X@x
    diag_var <- numeric(k)
    for (j in seq_len(k)) {
        s <- p[j] + 1L
        e <- p[j + 1L]
        m_j <- if (s <= e) e - s + 1L else 0L
        if (m_j == 0L) {
            diag_var[j] <- 0
        } else {
            col_vals <- x_vals[s:e]
            mu_j <- mu[j]
            z_j <- n - m_j
            diag_var[j] <- if (z_j == 0L && all(col_vals == col_vals[1L])) {
                0
            } else {
                sum((col_vals - mu_j)^2) + z_j * (mu_j^2)
            }
        }
    }
    diag_var[diag_var <= 0] <- NA_real_
    sd_vec <- sqrt(diag_var)
    cor_mat <- cov_mat / tcrossprod(sd_vec)
    diag(cor_mat) <- 1
    dimnames(cor_mat) <- list(cn, cn)
    return(cor_mat)
}
