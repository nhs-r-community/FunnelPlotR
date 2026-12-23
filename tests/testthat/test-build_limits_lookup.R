test_that("`build limits funcion` works with input and
          returns expected data.frame", {

            z <- build_limits_lookup(10, 250, 0.65, 1.51, draw_adjusted = TRUE
                                     , tau2 = 0.02, data_type = "SR"
                                     , sr_method = "SHMI"
                                     , multiplier = 1, target = 1)


            expect_s3_class(z, "data.frame")
            expect_length(z, 10)
            expect_length(z$number_seq, 1000)


            y <- build_limits_lookup(10, 250, 0.2, 1.0, draw_adjusted = FALSE
                                     , tau2 = 0, data_type = "PR"
                                     , sr_method = "SHMI"
                                     , multiplier = 1, target = 0.5)


            expect_s3_class(y, "data.frame")
            expect_length(y, 10)
            expect_length(y$number_seq, 1000)
            expect_lt(y$ul95[1], 1)
            expect_gt(y$ll95[1], 0)


            x <- build_limits_lookup(10, 250, 0.65, 1.51, draw_adjusted = TRUE
                                     , tau2 = 0.02, data_type = "SR"
                                     , sr_method = "CQC"
                                     , multiplier = 100, target = 1)


            expect_s3_class(x, "data.frame")
            expect_length(x, 10)
            expect_length(x$number_seq, 1000)
            expect_lt(x$ll95[1], 100)
            expect_gt(x$ul95[1], 100)

          })

test_that("CQC limits are squared back to original scale and non-negative", {
  lims <- calculate_limits(
    data.frame(number_seq = c(1.1, 20, 100)),
    data_type = "SR",
    sr_method = "CQC",
    multiplier = 1,
    tau2 = 0.005,
    target = 1,
    draw_adjusted = TRUE
  )

  expect_true(all(lims$odll95 >= 0))
  expect_true(all(lims$odll998 >= 0))
  expect_equal(lims$odll998[1], 0)
  expect_true(all(diff(lims$odll95) >= 0))
  expect_true(all(diff(lims$odll998) >= 0))

  s100 <- 1 / (2 * sqrt(100))
  se100 <- sqrt(s100^2 + 0.005)
  expect_equal(lims$odll95[3], (1 - 1.959964 * se100)^2)
  expect_equal(lims$odul95[3], (1 + 1.959964 * se100)^2)
  expect_equal(lims$odll998[3], (1 - 3.090232 * se100)^2)
  expect_equal(lims$odul998[3], (1 + 3.090232 * se100)^2)

  set.seed(42)
  n <- 200
  expected <- round(exp(runif(n, log(5), log(400))), 1)
  observed <- rpois(n, expected * exp(rnorm(n, 0, 0.25)))
  d <- data.frame(unit = paste0("u", 1:n), obs = observed, exp = expected)
  fp <- funnel_plot(
    d,
    numerator = obs,
    denominator = exp,
    group = unit,
    data_type = "SR",
    sr_method = "CQC",
    limit = 99,
    draw_adjusted = TRUE,
    draw_unadjusted = TRUE
  )

  expect_gt(phi(fp), 1)
  lim <- limits(fp)
  expect_true(all(lim$odll998 >= 0))
  large <- lim[lim$number_seq >= 20, ]
  expect_true(all(large$odll95 < large$ll95))
  expect_true(all(large$odul95 > large$ul95))
  expect_true(all(large$odll998 < large$ll998))
  expect_true(all(large$odul998 > large$ul998))
})
