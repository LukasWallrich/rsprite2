test_that("numerical tolerance does not admit neighbouring reports", {
  # At ten places 1/3 rounds to .3333333333, never .3333333334.
  for (sign in c(-1, 1)) {
    expect_true(GRIM_test(sign * .3333333333, 3))
    failed <- GRIM_test(sign * .3333333334, 3, return_list = TRUE)
    expect_false(failed$passed)
    expect_equal(failed$values, sign * .3333333333, tolerance = 1e-14)
    expect_false(GRIM_test(sign * 1e-11, 3))
    expect_error(GRIM_test(sign * 1e-11, 3, m_prec = 0), "decimal places")
  }
  expect_false(GRIMMER_test(0, 1e-11, 3, 2, 11))
  expect_length(GRIMMER_test(0, 1e-11, 3, 2, 11, return_values = TRUE), 0)
  expect_false(boundary_test(1e-11, 3, 0, 0, 1, 2, 11))
  p <- set_parameters(0, 1e-11, 3, 0, 1, 2, 11,
                      restrictions_exact = list("0" = 3), dont_test = TRUE)
  expect_identical(find_possible_distribution(p)$outcome, "failure")
  # The SD of (0, 1) is sqrt(1/2).
  expect_true(GRIMMER_test(.5, .7071067812, 2))
  expect_false(GRIMMER_test(.5, .7071067811, 2))
})

test_that("integer inputs and decimal scaling do not overflow", {
  expect_true(GRIM_test(0, 50000L, 10, 50000L))
  expect_true(GRIMMER_test(0, 0, 50000L, 10, 10, 50000L))
  # (-2, 0, 2) has SD 2, even when 2 * 10^sd_prec overflows.
  expect_equal(boundary_test(2, 3, 0, -2L, 2L, 2, 308, return_range = TRUE), c(0, 2))
  expect_true(GRIMMER_test(0, 2, 3, 2, 308, min_val = -2, max_val = 2))
})

test_that("the output decimal mark does not affect numerical input", {
  old <- options(OutDec = ",")
  on.exit(options(old))
  expect_false(GRIM_test(5.19, 28))
  expect_true(GRIMMER_test(-1.5, .71, 2))
  expect_true(boundary_test(.71, 2, -1.5, -2, -1))
  expect_equal(set_parameters(1.5, .71, 2, 1, 2)$m_prec, 1)
})

test_that("small variances at a rounding tie retain both reports", {
  # 99 averages of .75 and one of 1 have sample SD exactly .025.
  for (s in c(.02, .03)) {
    expect_equal(GRIMMER_test(.7525, s, 100, 4, 2, 4, 0, 1, return_values = TRUE), .025)
  }
})

test_that("decimal restriction names keep the precision that was supplied", {
  parameters <- function(key) {
    set_parameters(1.5, .71, 2, 1, 2, n_items = 3,
                   restrictions_exact = stats::setNames(list(0), key))
  }
  expect_equal(parameters("1.3")$fixed_values, 4/3)
  expect_error(parameters("1.30"), "exactly one")
  old <- options(OutDec = ",")
  on.exit(options(old))
  p <- parameters("1.33")
  expect_equal(p$fixed_values, 4/3)
  expect_equal(as.numeric(names(p$restrictions_exact)), 4/3)
})

test_that("SD bounds and GRIMMER are distinct necessary conditions", {
  expect_true(boundary_test(.1, 10, 2, 1, 5, 1, 1))
  expect_false(GRIMMER_test(2, .1, 10, 1, 1, 1, 1, 5, quiet = TRUE))
  # No pair summing to four has sample SD rounding to 2.0.
  pairs <- rbind(0:2, 4:2)
  expect_false(any(round(apply(pairs, 2, sd), 1) == 2))
  expect_true(GRIMMER_test(2, 2, 2, 2, 1, min_val = 0, max_val = 4))
})
