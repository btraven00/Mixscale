test_that("vectorized cor produces same results as cor.test() inline", {
  set.seed(99)
  n_genes <- 50
  n_regs  <- 10

  X <- matrix(rnorm(n_genes * n_regs), nrow = n_genes,
              dimnames = list(paste0("g", seq_len(n_genes)),
                              paste0("r", seq_len(n_regs))))
  y <- rnorm(n_genes)

  # old approach
  old_pvec <- apply(X, 2, function(x) cor.test(x, y)$p.value)
  old_cor  <- apply(X, 2, cor, y)

  # new vectorized approach
  r       <- cor(y, X)[1, ]
  t_stat  <- r * sqrt((n_genes - 2) / (1 - r^2))
  new_pvec <- 2 * pt(-abs(t_stat), df = n_genes - 2)

  expect_equal(new_pvec, old_pvec, tolerance = 1e-10)
  expect_equal(r, old_cor, tolerance = 1e-14)
})

test_that("vectorized cor is faster than cor.test loop on larger matrix", {
  skip_on_cran()
  set.seed(7)
  n_genes <- 500
  n_regs  <- 100
  X <- matrix(rnorm(n_genes * n_regs), nrow = n_genes)
  y <- rnorm(n_genes)
  n <- n_genes

  t_old <- system.time(
    for (j in seq_len(5)) {
      apply(X, 2, function(x) cor.test(x, y)$p.value)
    }
  )["elapsed"]

  t_new <- system.time(
    for (j in seq_len(5)) {
      r      <- cor(y, X)[1, ]
      t_stat <- r * sqrt((n - 2) / (1 - r^2))
      2 * pt(-abs(t_stat), df = n - 2)
    }
  )["elapsed"]

  expect_lt(t_new, t_old)
})
