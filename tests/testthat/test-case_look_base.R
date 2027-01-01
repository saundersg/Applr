# CASE: look_base
# GROUP: slice_2d() and add_slice_2d()
# The base graphics plots slice_2d() draws and add_slice_2d() adds to.

logged <- lm(log(mpg) ~ disp + hp, data = mtcars)
below_zero <- lm(mpg ~ hp, data = mtcars)

judged_output("slice_2d_default", function() slice_2d(logged), type = "base_graphics",
              title = "slice_2d() defaults",
              checks = "Given only a model, slice_2d() picks the x-axis, holds the rest at their means, and draws the line as a curve in the response's original units.")
judged_output("slice_2d_styled", function() {
  slice_2d(logged, x_axis = "hp", disp = 75, n = 150, col = "blue", lwd = 2, interval = "prediction")
}, type = "base_graphics",
              title = "Styled slice_2d()",
              checks = "You can choose the x-axis, the held values, the line's style and a ribbon, and the y-axis stretches past the data to fit the ribbon.")
judged_output("add_slice_2d_overlay", function() {
  plot(mpg ~ disp, data = mtcars)
  add_slice_2d(logged, hp = min(mtcars$hp), col = "blue")
  add_slice_2d(logged, hp = max(mtcars$hp), col = "red", lty = 2, interval = "confidence")
}, type = "base_graphics",
              title = "Two overlaid slices",
              checks = "add_slice_2d() adds lines to a plot you already have, each in its own style, and leaves the rest alone.")
judged_output("log_axes", function() {
  slice_2d(below_zero, x_axis = "hp", log = "xy", interval = "prediction", xlab = "Horsepower", main = "Log axes")
}, type = "base_graphics",
              title = "Log axes",
              checks = "On log axes the line stays smooth, a ribbon that goes below 0 runs off the bottom, and your own title and label are used.")

test_that("With a ribbon, the y-axis is tall enough to show all of it.", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  band_at <- function(disp) {
    slice_2d(logged, x_axis = "hp", disp = disp, interval = "prediction")
    prepare_slice_data(logged, "hp", 100, TRUE, "prediction", list(disp = disp))$line
  }
  # One ribbon that rises above every data point, and one that drops below.
  high <- band_at(75)
  expect_gt(max(high$upr), max(mtcars$mpg))
  expect_gte(graphics::par("usr")[4], max(high$upr))
  low <- band_at(450)
  expect_lt(min(low$lwr), min(mtcars$mpg))
  expect_lte(graphics::par("usr")[3], min(low$lwr))
})

test_that("The caption lists held values to 1 decimal, and is empty when nothing is held.", {
  model <- lm(hwy ~ displ * drv + cyl + year, data = mpg)
  # Read from the prepare step: slice_2d() draws the caption and returns nothing
  caption <- suppressMessages(prepare_slice_data(model, "displ", 10, TRUE, "none", list(drv = "f")))$caption_text
  expect_equal(caption, "drv: f; cyl: 5.9; year: 2003.5")
  expect_equal(prepare_slice_data(lm(hwy ~ displ, mpg), "displ", 10, TRUE, "none", list())$caption_text, "")
})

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

test_that("A single line is the color of geom_slice()'s.", {
  one <- prepare_slice_data(below_zero, "hp", 10, TRUE, "none", list())
  expect_equal(one$styles$lines[[1]]$col, GeomSlice$default_aes$colour)
})
