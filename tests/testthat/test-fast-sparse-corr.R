test_that("sparse_cor matches stats::cor across ties, constants, and fallbacks", {
    set.seed(123)
    n <- 1000
    k <- 6
    M <- Matrix::rsparsematrix(n, k, density = 0.15)
    M@x <- round(abs(M@x) * 5, 1)
    M[, 2] <- 0
    M[, 5] <- 3.25
    colnames(M) <- paste0("Sample_", seq_len(k))
    Md <- as.matrix(M)

    for (meth in c("spearman", "pearson")) {
        ref <- suppressWarnings(stats::cor(Md, method = meth))
        cand <- suppressWarnings(sparse_cor(M, method = meth))
        expect_identical(dimnames(cand), dimnames(ref))
        expect_identical(is.na(cand), is.na(ref))
        expect_equal(cand, ref, tolerance = 1e-13)
    }

    ## Negative values fall back cleanly for Spearman
    M_neg <- M
    M_neg[1, 1] <- -2.0
    expect_equal(
        suppressWarnings(sparse_cor(M_neg, method = "spearman")),
        suppressWarnings(stats::cor(as.matrix(M_neg), method = "spearman")),
        tolerance = 1e-13
    )

    ## Missing values fall back cleanly for Pearson
    M_na <- M
    M_na[4, 3] <- NA_real_
    expect_equal(
        suppressWarnings(sparse_cor(M_na, method = "pearson")),
        suppressWarnings(stats::cor(as.matrix(M_na), method = "pearson")),
        tolerance = 1e-13
    )

    ## Kendall falls back cleanly
    expect_equal(
        suppressWarnings(sparse_cor(M[, c(1, 3, 4)], method = "kendall")),
        suppressWarnings(stats::cor(Md[, c(1, 3, 4)], method = "kendall")),
        tolerance = 1e-13
    )
})
