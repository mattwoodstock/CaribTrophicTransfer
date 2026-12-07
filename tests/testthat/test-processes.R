test_that("optional processes are off by default and can be switched on", {
  p <- validate_ttm_project(ttm_example_project())
  ps <- process_status(p)
  expect_true(all(!ps$on))
  expect_null(p$disturbances)
  expect_true(all(p$groups$refuge_dependence == 0))
  p$groups$refuge_dependence <- 0.4                    # edit after validation is kept
  p2 <- set_processes(p, habitat_refuge = TRUE)
  expect_true(all(p2$groups$refuge_dependence == 0.4))
  p3 <- set_processes(p2, habitat_refuge = FALSE)
  expect_true(all(p3$groups$refuge_dependence == 0))
  expect_true(all(set_processes(p3, habitat_refuge = TRUE)$groups$refuge_dependence == 0.4))
  expect_false(is.null(set_processes(p, disturbances = TRUE)$disturbances))
  expect_error(set_processes(p, not_a_process = TRUE), "Unknown optional process")
  expect_error(set_processes(p, herbivory_feedback = TRUE), "process_coral_dynamics")
})

test_that("depensation acts only below the critical biomass", {
  d <- CaribTTM:::.depensation(c(0, 0.1, 0.2, 0.35, 1), 0.2)
  expect_equal(d, c(0, 0.5, 1, 1, 1))
  expect_equal(CaribTTM:::.depensation(0.05, 0), 1)
})

test_that("scenarios acting only through off processes are skipped", {
  p <- validate_ttm_project(ttm_example_project())
  expect_false("Hurricane_2025" %in% suppressMessages(scenario_names(p)))
  expect_true("Hurricane_2025" %in% scenario_names(set_processes(p, disturbances = TRUE)))
})
