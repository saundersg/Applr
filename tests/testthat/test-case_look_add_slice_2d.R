# CASE: look_add_slice_2d
# GROUP: slice_2d() and add_slice_2d()
# What add_slice_2d() can't notice: a plot that doesn't match the model. Base R
# doesn't record what a plot shows, so as long as part of the line lands inside
# the plot, it's drawn with no warning.

sepal <- lm(Sepal.Length ~ Petal.Length, data = iris)
logged <- lm(log(Petal.Width) ~ Petal.Length, data = iris)

judged_output("other_data", function() {
  plot(dist ~ speed, data = cars)
  add_slice_2d(lm(hwy ~ cty, data = mpg), x_axis = "cty", col = "red")
}, type = "base_graphics",
              title = "Plot of other data",
              checks = "On a plot of different data, the model's line is still drawn, though it has nothing to do with the points.")
judged_output("other_x_axis", function() {
  plot(Sepal.Length ~ Sepal.Width, data = iris)
  add_slice_2d(sepal, x_axis = "Petal.Length", col = "red")
}, type = "base_graphics",
              title = "Plot of another x",
              checks = "When the plot has a different x-axis from the slice, the line is drawn at the slice's own x values, so it doesn't follow the points.")
judged_output("logged_y_axis", function() {
  plot(log(Petal.Width) ~ Petal.Length, data = iris)
  add_slice_2d(logged, x_axis = "Petal.Length", col = "red")
  add_slice_2d(logged, x_axis = "Petal.Length", back_transform = FALSE, col = "blue")
}, type = "base_graphics",
              title = "Plot of logged y",
              checks = "On a plot of log(y), the line is still drawn in plain y and misses the points (red). With back_transform = FALSE, it follows them (blue).")

test_that("None of these mismatches gives a warning, because part of each line is inside the plot.", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  plot(dist ~ speed, data = cars)
  expect_silent(add_slice_2d(lm(hwy ~ cty, data = mpg), x_axis = "cty"))
  plot(Sepal.Length ~ Sepal.Width, data = iris)
  expect_silent(add_slice_2d(sepal, x_axis = "Petal.Length"))
  plot(log(Petal.Width) ~ Petal.Length, data = iris)
  # Only the message that it's drawn in plain y
  expect_equal(conditions_of(function() add_slice_2d(logged, x_axis = "Petal.Length"))$kinds, "message")
})
