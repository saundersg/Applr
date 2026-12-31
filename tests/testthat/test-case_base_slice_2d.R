# CASE: base_slice_2d
# GROUP: slice_2d() and add_slice_2d()
# slice_2d() with one predictor on the x-axis and the other held at a value.

model <- lm(mpg ~ wt + hp, data = mtcars)

judged_output("plot", function() slice_2d(model, x_axis = "wt", hp = 150), type = "base_graphics",
              title = "Held value slice",
              checks = "The plot shows the data, the line, the model's formula as its title, and the held value in a caption.")

test_that("The line is the model's prediction with the other predictor held at your value.", {
  prep <- prepare_slice_data(model = model, x_axis = "wt", n = 100, back_transform = TRUE,
                             interval = "none", dots = list(hp = 150), model_name = "model",
                             fn = "slice_2d")
  grid <- seq(min(mtcars$wt), max(mtcars$wt), length.out = 100)
  expect_equal(prep$line$x, grid)
  expect_equal(prep$line$fit, expected_line(model, list(wt = grid), list(hp = 150)))
})
