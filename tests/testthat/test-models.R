test_that("exponential_model projects correctly with year1/year2", {
  result <- exponential_model(
    pop1         = 100000,
    pop2         = 120000,
    year1        = 2010,
    year2        = 2020,
    target_years = 2020:2025
  )
  expect_s3_class(result, "data.frame")
  expect_equal(names(result), c("year", "population", "model"))
  expect_equal(result$year, 2020:2025)
  expect_equal(result$population[1], 120000)
  expect_true(all(result$population > 0))
  expect_true(all(result$model == "Exponential"))
})

test_that("exponential_model returns growth_rate when target_years=NULL", {
  res <- exponential_model(
    pop1 = 100000, pop2 = 120000,
    year1 = 2010, year2 = 2020,
    target_years = NULL
  )
  expect_type(res, "list")
  expect_true("growth_rate" %in% names(res))
  expect_true(res$growth_rate > 0)
})

test_that("shift_to_date aligns populations to ref_day", {
  res <- shift_to_date(
    pop1    = 100000,
    pop2    = 120000,
    date1   = "2010-07-01",
    date2   = "2020-07-01",
    ref_day = "01/01"
  )
  expect_type(res, "list")
  expect_true(all(c("pop1_shifted","pop2_shifted","year1","year2",
                    "growth_rate_raw","growth_rate_shifted","ref_day")
                  %in% names(res)))
  expect_equal(res$year1, 2010L)
  expect_equal(res$year2, 2020L)
  # pop1 shifted from Jul-1 to Jan-1: should be less than original
  expect_true(res$pop1_shifted < 100000)
  expect_true(res$pop2_shifted < 120000)
})
