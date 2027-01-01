# CASE: cond_slice_2d
# GROUP: slice_2d() and add_slice_2d()
# Conditions from the base graphics functions: the x-axis, data changed
# since the fit, a slice outside the plot, no plot open, the deprecated xaxis
# argument, and bad values for color, band, y_axis, labels and
# legend, and arguments nothing uses.

model <- lm(mpg ~ wt + hp, data = mtcars)
on_device <- function(code) function() {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  code()
}

raises("x_axis_default", on_device(function() slice_2d(model, hp = 100)), "message",
       "X-axis not specified",
       purpose = "slice_2d() with no x_axis picks the first predictor and says which.")
raises("unknown_argument", on_device(function() slice_2d(model, x_axis = "hp", wtt = 3, wt = 3)), "warning",
       "Ignored `wtt`",
       purpose = "A misspelled predictor is not held anywhere; slice_2d() says it was ignored.")
raises("labels_invalid", function() slice_2d(model, x_axis = "hp", labels = "name"), "error",
       "`labels` must be",
       purpose = "slice_2d() refuses a label style it does not have, and shows the ones it does.")
raises("x_axis_not_string", function() slice_2d(model, x_axis = 1), "error",
       "`x_axis` must be the name of one model predictor",
       purpose = "slice_2d() refuses a number for x_axis, which must name a predictor.")
raises("x_axis_not_found", function() slice_2d(model, x_axis = "disp"), "error",
       '`x_axis` variable "disp" not found in the model.',
       purpose = "slice_2d() refuses an x_axis that is not in the model, listing the predictors.")
raises("x_axis_not_numeric", function() {
  slice_2d(lm(Sepal.Length ~ Species + Sepal.Width, iris), x_axis = "Species")
}, "error", '`x_axis` must be numeric; the class "factor"',
       purpose = "slice_2d() refuses a factor x_axis, naming its class.")
raises("data_changed", function() {
  cars <- mtcars
  m <- lm(mpg ~ wt, data = cars)
  cars$mpg <- cars$mpg + 1
  slice_2d(m, x_axis = "wt")
}, "error", "The data being plotted is not the data `m` was fitted to.",
       purpose = "Data changed since the fit stops slice_2d(), naming the model and how to refit.")
raises("outside_plot", on_device(function() {
  plot(1:2, 1:2)
  add_slice_2d(model, x_axis = "wt", hp = 100)
}), "warning", "Slice is outside the current plot range",
       purpose = "add_slice_2d() on a plot whose range the slice misses warns that the line is outside it.")
raises("no_plot_open", on_device(function() add_slice_2d(model, x_axis = "wt", hp = 100)),
       c("warning", "error"), "plot.new has not been called yet", format = FALSE,
       purpose = "add_slice_2d() with no plot open shows what users get today: Applr's range warning, then base R's plot.new error.")
raises("xaxis_deprecated", on_device(function() slice_2d(model, xaxis = "wt", hp = 100)),
       "warning", "The `xaxis` argument of `slice_2d()` is deprecated.",
       purpose = "slice_2d()'s old `xaxis` argument still works and warns, naming x_axis.")
raises("xaxis_deprecated_add", on_device(function() {
  plot(mpg ~ wt, mtcars)
  add_slice_2d(model, xaxis = "wt", hp = 100)
}), "warning", "The `xaxis` argument of `add_slice_2d()` is deprecated.",
       purpose = "add_slice_2d()'s old `xaxis` argument still works and warns in its own name.")
raises("held_on_axis", on_device(function() slice_2d(model, x_axis = "wt", wt = 3, hp = 100)),
       "warning", "The value given for `wt` is ignored because it is on the x-axis.",
       purpose = "A value given for the x-axis predictor can't be held, so slice_2d() warns and draws the line anyway.")
raises("held_not_level", function() {
  slice_2d(lm(Sepal.Length ~ Petal.Length + Species, iris), x_axis = "Petal.Length", Species = "rosa")
}, "error", '"rosa" is not a level of the model\'s factor `Species`',
       purpose = "A misspelled factor level given in `...` stops slice_2d(), listing the real levels.")
raises("color_on_axis", function() slice_2d(model, x_axis = "wt", color = "wt"), "error",
       "`color` variable `wt` is on the x-axis",
       purpose = "slice_2d() refuses to group by the x-axis predictor, suggesting another.")
raises("color_unknown", function() slice_2d(model, x_axis = "wt", color = "cyll"), "error",
       "`color` must be a predictor in the model or a color; received \"cyll\".",
       purpose = "A `color` that is neither a predictor nor a color stops slice_2d(), listing the predictors.")
raises("band_with_interval", function() slice_2d(model, x_axis = "wt", band = TRUE, interval = "confidence"),
       "error", "cannot be combined in one slice_2d() call",
       purpose = "slice_2d() refuses a band and an interval together, as geom_slice() does, in its own name.")
raises("band_on_factor", on_device(function() {
  slice_2d(lm(Sepal.Length ~ Petal.Length + Species, iris), x_axis = "Petal.Length", band = "Species")
}), c("warning", "message"), "is not numeric, so it has no range",
       purpose = "A band over a factor warns and draws the plain line, pointing slice_2d() users to color.")
raises("y_axis_not_response", function() slice_2d(model, x_axis = "wt", y_axis = "log(hp)"), "error",
       "`y_axis` must be an expression of the model's response",
       purpose = "slice_2d() refuses a y_axis that isn't made from the response, with an example that is.")
raises("legend_position", function() slice_2d(model, x_axis = "wt", legend = "outside"), "error",
       "`legend` must be TRUE, FALSE, or a position in the plot.",
       purpose = "slice_2d() refuses an unknown legend position, listing the ones it knows.")

test_that("when both x_axis and xaxis are given, x_axis wins", {
  prep <- suppressWarnings(suppressMessages(resolve_deprecated_xaxis("hp", "wt", "slice_2d")))
  expect_equal(prep, "hp")
})
