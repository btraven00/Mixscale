test_that("vectorized cor p-values match cor.test()", {
  set.seed(42)
  X <- matrix(rnorm(100 * 20), nrow = 100)
  y <- rnorm(100)
  n <- nrow(X)

  # reference: original cor.test approach
  ref_pvec <- apply(X, 2, function(x) cor.test(x, y)$p.value)

  # new vectorized approach
  r <- cor(y, X)[1, ]
  t_stat <- r * sqrt((n - 2) / (1 - r^2))
  new_pvec <- 2 * pt(-abs(t_stat), df = n - 2)

  expect_equal(new_pvec, ref_pvec, tolerance = 1e-10)
})
