test_that("AR(1) recruitment deviations have the requested dimensions and scale", {
  p <- validate_ttm_project(ttm_example_project())
  p$settings$rec_sd <- 0.6; p$settings$rec_ar1 <- 0.4
  set.seed(1)
  d <- replicate(400, draw_rec_devs(p)[10, "lobster"])
  expect_equal(dim(draw_rec_devs(p)), c(length(p$years), nrow(p$groups)))
  expect_lt(abs(sd(d) - 0.6), 0.08)
  p$settings$rec_sd <- 0
  expect_null(draw_rec_devs(p))
})

test_that("recruitment deviations make biomass vary and are recovered from a trend index", {
  p <- validate_ttm_project(ttm_example_project())
  p$settings$rec_sd <- 0.6; p$settings$rec_ar1 <- 0.4; p$settings$index_avail_sd <- 0.05
  set.seed(7)
  par <- draw_parameters(p, stochastic = TRUE); par$process_dev_seed <- NA
  truth <- par$rec_dev
  drv <- build_drivers(p, "Baseline", par)
  o <- simulate_ttm(p, par, drv)
  p0 <- par; p0$rec_dev[] <- 0; o0 <- simulate_ttm(p, p0, drv)
  hy <- as.character(p$hist_years)
  expect_gt(sd(diff(log(o$B[hy, "parrotfish"]))), sd(diff(log(o0$B[hy, "parrotfish"]))))
  # a precise trend index generated from the true path
  yy <- p$hist_years[p$hist_years >= min(p$hist_years) + 5]
  p$indices <- data.frame(year = yy, index = "parrot_survey", group = "parrotfish",
                          value = 3 * o$B[as.character(yy), "parrotfish"], cv = 0.05, lambda = 1, role = "trend")
  spec <- CaribTTM:::.trend_spec(p)
  set.seed(2)
  post <- replicate(30, condition_rec_devs(p, p0, spec)$dev[as.character(yy[-length(yy)]), "parrotfish"])
  est <- rowMeans(post)
  expect_gt(cor(est, truth[as.character(yy[-length(yy)]), "parrotfish"]), 0.6)
  rc <- condition_rec_devs(p, p0, spec)
  expect_true(all(is.finite(rc$nll)))
})
