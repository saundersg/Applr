# CASE: look_add_slice_2d
# GROUP: slice_2d() and add_slice_2d()
# Adding slices to a plot, and what add_slice_2d() can't notice: a plot that doesn't match the model. Base R
# doesn't record what a plot shows, so as long as part of the line lands inside
# the plot, it's drawn with no warning.

cars_logged <- lm(log(mpg) ~ disp + hp, data = mtcars)
sepal <- lm(Sepal.Length ~ Petal.Length, data = iris)
logged <- lm(log(Petal.Width) ~ Petal.Length, data = iris)

judged_output("overlay", function() {
  plot(mpg ~ disp, data = mtcars)
  add_slice_2d(cars_logged, hp = min(mtcars$hp), col = "blue")
  add_slice_2d(cars_logged, hp = max(mtcars$hp), col = "red", lty = 2, interval = "confidence")
}, type = "base_graphics",
              title = "Two overlaid slices",
              checks = "add_slice_2d() adds lines to a plot you already have, each in its own style, and leaves the rest alone.")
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

test_that("add_slice_2d() draws exactly the line slice_2d() would, and doesn't move the axes.", {
  m <- lm(mpg ~ disp + hp, mtcars)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  plot(mpg ~ disp, data = mtcars)
  usr <- graphics::par("usr")
  expect_silent(add_slice_2d(m, x_axis = "disp", hp = 150))
  expect_equal(graphics::par("usr"), usr)
  a <- prepare_slice_data(m, "disp", 100, TRUE, "none", list(hp = 150), fn = "add_slice_2d")
  b <- prepare_slice_data(m, "disp", 100, TRUE, "none", list(hp = 150), fn = "slice_2d")
  expect_equal(a$line, b$line)
  expect_equal(a$line$fit, expected_line(m, list(disp = a$line$x), list(hp = 150)))
})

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
