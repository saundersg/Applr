# CASE: look_diagnose
# diagnose()'s three residual plots.

covers("diagnose.three-panels", "diagnose.restores-par")

judged_output("diagnose", function() diagnose(lm(dist ~ speed, data = cars)), type = "base_graphics",
              title = "Diagnose residual panels",
              checks = "The three plots sit side by side, with the largest residuals labelled.")

test_that("Your own plot layout is put back afterwards.", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  graphics::par(mfrow = c(2, 2))
  diagnose(lm(mpg ~ wt, mtcars))
  expect_equal(graphics::par("mfrow"), c(2, 2))
})
