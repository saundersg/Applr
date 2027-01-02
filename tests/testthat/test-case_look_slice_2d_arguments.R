# CASE: look_slice_2d_arguments
# GROUP: slice_2d() and add_slice_2d()
# The arguments slice_2d() shares with geom_slice() and geom_slice_text(). Ribbons
# are in look_base and bands in look_slice_2d_groups.

by_weight <- lm(mpg ~ hp + wt + am, data = mtcars)
by_drive <- lm(hwy ~ displ * drv + cyl, data = mpg)
logged <- lm(log(mpg) ~ disp + hp, data = mtcars)

judged_output("predict_vars", function() {
  slice_2d(by_weight, x_axis = "hp", predict_vars = list(wt = c(2, 4), am = c(0, 1)))
}, type = "base_graphics",
              title = "predict_vars",
              checks = "predict_vars holds predictors as it does in geom_slice(). Two predictors with two values each give four lines, and each label names both of its line's values.")
judged_output("full_range", function() {
  slice_2d(by_drive, x_axis = "displ", color = "drv", cyl = 6, full_range = TRUE)
}, type = "base_graphics",
              title = "full_range",
              checks = "With full_range, every group's line spans the plot's whole x range instead of stopping at its own points.")
judged_output("labels_value", function() {
  slice_2d(logged, x_axis = "disp", hp = c(75, 150, 300), labels = "value")
}, type = "base_graphics",
              title = "Value labels",
              checks = "labels = \"value\" leaves the predictor's name off the labels, as geom_slice_text(\"value\") does, and the axis makes less room for them.")
judged_output("labels_off", function() {
  slice_2d(logged, x_axis = "disp", hp = c(75, 300), lty = c(1, 2), labels = FALSE, caption = FALSE,
           main = "Mileage by engine size", sub = "Solid line: 75 horsepower. Dashed line: 300 horsepower.",
           xlab = "Displacement (cu. in.)", ylab = "Miles per gallon")
}, type = "base_graphics",
              title = "Labels off",
              checks = "With labels = FALSE the line ends are bare and the x-axis makes no room for labels. Your own subtitle can say which line is which instead.")
judged_output("back_transform_off", function() {
  slice_2d(logged, x_axis = "disp", hp = c(75, 300), y_axis = "log(mpg)", back_transform = FALSE)
}, type = "base_graphics",
              title = "back_transform and y_axis",
              checks = "The plot can stay in the model's own log units: the y-axis shows log(mpg) for points and lines alike, and the lines are straight.")

test_that("slice_2d() and add_slice_2d() take every geom_slice() argument that has a base R meaning.", {
  # inherit.aes is about aes(), and fullrange is another spelling of full_range
  shared <- setdiff(names(formals(geom_slice)), c("inherit.aes", "fullrange"))
  expect_true(all(shared %in% names(formals(slice_2d))))
  expect_true(all(shared %in% names(formals(add_slice_2d))))
  same_default <- setdiff(shared, c("model", "back_transform", "..."))
  for (arg in same_default) {
    expect_equal(formals(slice_2d)[[arg]], formals(geom_slice)[[arg]], info = arg)
  }
})
