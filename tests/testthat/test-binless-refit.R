test_that("refitting a binless VPC uses the new lambda for observed and simulated quantiles", {
  # Synthetic curved observations and three simulation replicates.
  time <- seq_len(30)
  obs <- data.frame(time, dv = 10 + sin(time / 4) + cos(time * 1.7) / 4)
  sim <- data.frame(dv = rep(obs$dv, 3) + sin(seq_len(3 * nrow(obs))) / 5)
  make_vpc <- function() {
    simulated(observed(obs, x = time, yobs = dv), sim, ysim = dv)
  }
  fit <- function(vpc, lambda) {
    vpcstats(binless(vpc, optimize = FALSE, lambda = rep(lambda, 3)))
  }

  vpc <- make_vpc()
  fresh <- make_vpc()
  first <- fit(vpc, 1)
  refit <- fit(vpc, 4)
  expect_identical(vpc$obs, fresh$obs)
  expect_identical(vpc$sim, fresh$sim)

  expected <- fit(fresh, 4)
  expect_false(isTRUE(all.equal(first$stats$y, expected$stats$y)))
  expect_false(isTRUE(all.equal(first$stats$md, expected$stats$md)))
  expect_equal(refit$stats, expected$stats)
})
