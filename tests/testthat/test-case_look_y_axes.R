# CASE: look_y_axes
# How the line of a log(mpg) model follows the plot's y-axis.

model <- lm(log(mpg) ~ disp + hp, data = mtcars)

raw <- ggplot(mtcars, aes(disp, mpg)) + geom_point() + geom_slice(model)
expression <- ggplot(mtcars, aes(disp, log(mpg))) + geom_point() + geom_slice(model)
log_scale <- ggplot(mtcars, aes(disp, mpg)) + geom_point() + geom_slice(model) + scale_y_log10()

covers("shared.back-transform.auto", "shared.back-transform.axis-expression",
       "geom_slice.scale-transforms")

judged_output("raw", raw,
              title = "Raw y-axis",
              checks = "On a plain mpg axis, the line is turned back into mpg, which makes it a curve.")
judged_output("expression", expression,
              title = "Log y expression",
              checks = "On a log(mpg) axis, the line stays in log units, which makes it straight.")
judged_output("log_scale", log_scale,
              title = "Log y scale",
              checks = "With scale_y_log10(), the line is straight and the axis still reads in mpg.")

test_that("All three axes show the same predictions, each in its own units.", {
  at <- slice_data(raw)
  held <- list(hp = mean(mtcars$hp))
  expect_equal(at$y, expected_line(model, list(disp = at$x), held, to_y = exp))
  expect_equal(slice_data(expression)$y, log(at$y))
  expect_equal(slice_data(log_scale)$y, log10(at$y))
})
