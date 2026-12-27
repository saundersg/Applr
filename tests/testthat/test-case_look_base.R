# CASE: look_base
# Base graphics: slice_2d()'s plot, title, axis labels and caption, a styled
# line with its band, overlaid add_slice_2d() slices, and diagnose()'s
# three panels.

logged <- lm(log(mpg) ~ disp + hp, data = mtcars)

covers("slice_2d.plot-labels", "slice_2d.ylim-covers-band", "slice_2d.graphical-params",
       "add_slice_2d.adds-to-plot", "add_slice_2d.caption-off", "diagnose.three-panels",
       "slice_2d.caption", "slice_2d.caption-nothing-held")
judged_output("slice_2d_default", function() slice_2d(logged), type = "base_graphics",
              title = "slice_2d() defaults",
              purpose = "slice_2d() with defaults on a log(mpg) model: points, back-transformed line, formula title and held-value caption.")
judged_output("slice_2d_styled", function() {
  slice_2d(logged, x_axis = "hp", disp = 250, n = 150, col = "blue", lwd = 2, interval = "prediction")
}, type = "base_graphics",
              title = "Styled slice_2d()",
              purpose = "slice_2d() with a chosen x-axis, held value, n, colour, width and a prediction band whose y-axis covers the band.")
judged_output("add_slice_2d_overlay", function() {
  plot(mpg ~ disp, data = mtcars)
  add_slice_2d(logged, hp = min(mtcars$hp), col = "blue")
  add_slice_2d(logged, hp = max(mtcars$hp), col = "red", lty = 2, interval = "confidence")
}, type = "base_graphics",
              title = "Two overlaid slices",
              purpose = "Two add_slice_2d() slices on the user's own plot, one with a confidence band, in their own styles and with no caption.")
judged_output("diagnose", function() diagnose(lm(dist ~ speed, data = cars)), type = "base_graphics",
              title = "Diagnose residual panels",
              purpose = "diagnose() draws its three residual panels side by side, labelling the largest residuals.")

test_that("with an interval the y-axis covers the band", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  suppressMessages(slice_2d(logged, x_axis = "hp", disp = 250, interval = "prediction"))
  prep <- prepare_slice_data(logged, "hp", 100, TRUE, "prediction", list(disp = 250))
  usr <- graphics::par("usr")
  expect_lte(usr[3], min(prep$line$lwr))
  expect_gte(usr[4], max(prep$line$upr))
})

test_that("slice_2d()'s caption lists held values to 1 decimal, and is empty with none", {
  model <- lm(hwy ~ displ * drv + cyl + year, data = mpg)
  # Read from the prepare step: slice_2d() draws the caption and returns nothing
  caption <- suppressMessages(prepare_slice_data(model, "displ", 10, TRUE, "none", list(drv = "f")))$caption_text
  expect_equal(caption, "drv: f; cyl: 5.9; year: 2003.5")
  expect_equal(prepare_slice_data(lm(hwy ~ displ, mpg), "displ", 10, TRUE, "none", list())$caption_text, "")
})
