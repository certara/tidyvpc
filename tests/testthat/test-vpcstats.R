test_that("simulated.tidyvpcobj detects row count mismatches", {
  vpcobj_o <-
    observed(o = data.frame(
      x = 0:1,
      y = c(0, 2),
      pred = c(0, 2.5)
    ),
    x = x,
    yobs = y)
  expect_silent(simulated(
    vpcobj_o,
    data = data.frame(x = 0:1, y = c(0, 3)),
    xsim = x,
    ysim = y
  ))
  expect_warning(
    simulated(
      vpcobj_o,
      data = data.frame(x = 0:2, y = c(0, 3, 4)),
      x = x,
      ysim = y
    ),
    regexp = "The simulated data is not a replicate of the observed data. Ensure that you filtered your observed data to remove MDV rows. If this is intentional, use the `xsim` and `repl` arguments for non-replicate support.",
    fixed = TRUE
  )
})

test_that("simulated.tidyvpcobj detects x-variable mismatches", {
  vpcobj_o <-
    observed(o = data.frame(
      x = 0:1,
      y = c(0, 2),
      pred = c(0, 2.5)
    ),
    x = x,
    yobs = y)
  expect_silent(simulated(
    vpcobj_o,
    data = data.frame(x = c(0:1, 0:1), y = c(0, 3, 0, 4)),
    xsim = x,
    ysim = y
  ))
  expect_warning(
    simulated(
      vpcobj_o,
      data = data.frame(x = c(0:2, 1), y = c(0, 3, 0, 4)),
      xsim = x,
      ysim = y
    ),
    regexp = "Values of `xsim` do not match observed data x-values.",
    fixed = TRUE
  )
})

test_that("predcorrect.tidyvpcobj", {
  # Prevent division by zero for prediction correction
  vpcobj_o <-
    observed(o = data.frame(
      x = 0:1,
      y = c(0, 2),
      pred = c(0, 2.5)
    ),
    x = x,
    yobs = y)
  vpcobj_s <-
    simulated(
      vpcobj_o,
      data = data.frame(x = 0:1, y = c(0, 3)),
      xsim = x,
      ysim = y
    )
  vpcobj_b <- binning(vpcobj_s, bin = x)
  expect_warning(
    vpcobj_predcorr <- predcorrect(vpcobj_b, pred = pred, varcorr = TRUE),
    regexp = "at least 2 simulation replicates"
  )
  expect_equal(vpcobj_predcorr$obs$ypc, c(0, 2))
  expect_equal(vpcobj_predcorr$obs$ypcvc, vpcobj_predcorr$obs$ypc)
  expect_equal(vpcobj_predcorr$sim$ypcvc, vpcobj_predcorr$sim$ypc)
})

test_that("predcorrect.tidyvpcobj with variance correction", {
  vpcobj_o <-
    observed(o = data.frame(
      x = 0:1,
      y = c(0, 2, 1, 3),
      pred = c(1, 2, 0, 4)
    ),
    x = x,
    yobs = y)
  vpcobj_s <-
    simulated(
      vpcobj_o,
      data = data.frame(x = 0:1, y = c(0, 1, 1, 2, 1, 3, 0, 4)),
      xsim = x,
      ysim = y
    )
  vpcobj_b <- binning(vpcobj_s, bin = x)
  expect_warning(
    vpcobj_bp <- predcorrect(vpcobj_b, pred = pred, varcorr = TRUE),
    regexp = "1 observation\\(s\\) with zero or NA simulated SD"
  )
  vpcobj_p <- predcorrect(vpcobj_s, pred = pred, varcorr = TRUE)
  expect_warning(
    vpcobj_pb <- binning(vpcobj_p, bin = x),
    regexp = "1 observation\\(s\\) with zero or NA simulated SD"
  )
  expect_equal(vpcobj_bp$sim$ypcvc, vpcobj_pb$sim$ypcvc)
  expect_true(all(is.finite(vpcobj_bp$obs$ypcvc)))
  expect_true(all(is.finite(vpcobj_bp$sim$ypcvc)))
})

test_that("predcorrect.tidyvpcobj variance correction scales the prediction-corrected value", {
  set.seed(1)
  obs <- data.frame(x = rep(1:2, 6), pred = rep(c(1, 10), each = 6) * rep(c(1, 0.8), 6))
  obs$y <- obs$pred * exp(stats::rnorm(nrow(obs), 0, 0.3))
  sim <- data.frame(x = rep(obs$x, 20), y = rep(obs$pred, 20) * exp(stats::rnorm(nrow(obs) * 20, 0, 0.3)))
  vpc <- observed(obs, x = x, yobs = y)
  vpc <- simulated(vpc, sim, ysim = y)
  vpc <- binning(vpc, bin = x)
  vpc <- predcorrect(vpc, pred = pred, varcorr = TRUE)

  mpred <- stats::ave(obs$pred, obs$x, FUN = stats::median)
  ypc <- mpred / obs$pred * obs$y
  sdi <- apply(matrix(vpc$sim$ypc, nrow = nrow(obs)), 1, stats::sd)
  k <- stats::ave(sdi, obs$x, FUN = stats::median) / sdi
  expected_obs <- mpred + (ypc - mpred) * k
  expected_sim <- rep(mpred, 20) + (vpc$sim$ypc - rep(mpred, 20)) * rep(k, 20)
  expect_equal(vpc$obs$ypcvc, expected_obs)
  expect_equal(vpc$sim$ypcvc, expected_sim)
})

test_that("predcorrect.tidyvpcobj variance correction handles zero-SD and pre-dose PRED == 0 bins", {
  set.seed(2)
  obs <- data.frame(x = c(0, 0, 1, 1), y = c(0, 0, 1.5, 2.5), pred = c(0, 0, 1, 3))
  sim <- data.frame(
    x = rep(obs$x, 10),
    y = as.vector(replicate(10, c(0, 0, 1 * exp(stats::rnorm(1, 0, 0.2)), 3 * exp(stats::rnorm(1, 0, 0.2)))))
  )
  vpc <- observed(obs, x = x, yobs = y)
  vpc <- simulated(vpc, sim, ysim = y)
  vpc <- binning(vpc, bin = x)
  expect_warning(
    vpc <- predcorrect(vpc, pred = pred, varcorr = TRUE),
    regexp = "2 observation\\(s\\) with zero or NA simulated SD"
  )
  vpc <- vpcstats(vpc)

  expect_equal(vpc$obs$ypcvc[1:2], c(0, 0))
  expect_true(all(is.finite(vpc$obs$ypcvc)))
  expect_true(all(is.finite(vpc$sim$ypcvc)))
  expect_equal(vpc$stats[bin == "0", y], c(0, 0, 0))
  expect_equal(vpc$stats[bin == "0", md], c(0, 0, 0))
})

test_that("predcorrect.tidyvpcobj variance correction works on log scale", {
  set.seed(42)
  obs <- data.frame(x = rep(1:2, 6), pred = log(rep(c(1, 10), each = 6) * rep(c(1, 0.8), 6)))
  obs$y <- obs$pred + stats::rnorm(nrow(obs), 0, 0.3)
  sim <- data.frame(x = rep(obs$x, 20), y = rep(obs$pred, 20) + stats::rnorm(nrow(obs) * 20, 0, 0.3))
  vpc <- observed(obs, x = x, yobs = y)
  vpc <- simulated(vpc, sim, ysim = y)
  vpc <- binning(vpc, bin = x)
  vpc <- predcorrect(vpc, pred = pred, log = TRUE, varcorr = TRUE)

  mpred <- stats::ave(obs$pred, obs$x, FUN = stats::median)
  ypc <- (mpred - obs$pred) + obs$y
  sdi <- apply(matrix(vpc$sim$ypc, nrow = nrow(obs)), 1, stats::sd)
  k <- stats::ave(sdi, obs$x, FUN = stats::median) / sdi
  expected_obs <- mpred + (ypc - mpred) * k
  expected_sim <- rep(mpred, 20) + (vpc$sim$ypc - rep(mpred, 20)) * rep(k, 20)
  expect_equal(vpc$obs$ypcvc, expected_obs)
  expect_equal(vpc$sim$ypcvc, expected_sim)
})

test_that("predcorrect.tidyvpcobj variance correction handles NAs in simulated y without poisoning bin", {
  set.seed(3)
  obs <- data.frame(x = rep(1, 4), pred = c(1, 2, 3, 4), y = c(1.1, 1.9, 3.2, 3.8))
  sim <- data.frame(x = rep(obs$x, 5), y = rep(obs$pred, 5) * exp(stats::rnorm(20, 0, 0.2)))
  sim$y[1] <- NA_real_

  vpc <- observed(obs, x = x, yobs = y)
  vpc <- simulated(vpc, sim, ysim = y)
  vpc <- binning(vpc, bin = x)
  vpc <- predcorrect(vpc, pred = pred, varcorr = TRUE)

  expect_true(all(is.finite(vpc$obs$ypcvc)))
  expect_true(all(is.finite(vpc$sim$ypcvc[-1])))
  expect_true(is.na(vpc$sim$ypcvc[1]))
})

test_that("nopredcorrect resets varcorr and avoids spurious binning warning", {
  obs <- data.frame(x = c(1, 1, 2, 2), y = c(1, 2, 3, 4), pred = c(1, 2, 3, 4))
  sim <- data.frame(x = rep(obs$x, 3), y = rep(obs$y, 3))
  vpc <- observed(obs, x = x, yobs = y)
  vpc <- simulated(vpc, sim, ysim = y)
  vpc <- predcorrect(vpc, pred = pred, varcorr = TRUE)
  vpc <- nopredcorrect(vpc)

  expect_false(isTRUE(vpc$predcor))
  expect_false(isTRUE(vpc$varcorr))
  expect_silent(binning(vpc, bin = x))
})

test_that("stratify rejects reserved name ypcvc", {
  obs <- data.frame(x = c(1, 2), y = c(1, 2), ypcvc = c("A", "B"))
  sim <- data.frame(x = c(1, 2), y = c(1, 2))
  vpc <- observed(obs, x = x, yobs = y)
  vpc <- simulated(vpc, sim, ysim = y)
  expect_error(stratify(vpc, ~ypcvc), "must not include")
})
