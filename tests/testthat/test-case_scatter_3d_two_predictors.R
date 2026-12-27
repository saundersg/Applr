# CASE: scatter_3d_two_predictors
# scatter_3d() at its simplest: a flat surface over two predictors.

model <- lm(mpg ~ wt + hp, data = mtcars)
widget <- scatter_3d(model, n = 20)

covers("scatter_3d.surface-is-prediction", "scatter_3d.readable-from-any-angle")
judged_output("widget", widget, states = list(
  default = list(eye = list(x = 1.25, y = 1.25, z = 1.25)),
  top = list(eye = list(x = 0, y = 0, z = 2.5)),
  side = list(eye = list(x = 2.5, y = 0, z = 0))
),
              title = "Two-predictor surface",
              checks = "The surface passes through the middle of the points, and both are readable from every angle.")

test_that("The surface is the model's prediction at every pair of predictor values.", {
  built <- plotly::plotly_build(widget)$x$data
  surface <- Filter(function(t) identical(t$type, "surface"), built)[[1]]
  grid <- expand.grid(wt = surface$x, hp = surface$y)
  expected <- matrix(expected_line(model, grid), nrow = length(surface$x))
  expect_equal(matrix(surface$z, nrow = nrow(surface$z)), t(expected))
})
