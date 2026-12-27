# CASE: single_predictor_line
# geom_slice() at its simplest: one predictor, one line.

set.seed(1)
df <- data.frame(x = runif(50, -10, 10))
df$y <- 2 * df$x + 3 + rnorm(50)
model <- lm(y ~ x, data = df)

p <- ggplot(df, aes(x, y)) +
  geom_point() +
  geom_slice(model) +
  labs(title = "Single predictor")

covers("geom_slice.line-is-prediction", "geom_slice.user-theme")
judged_output("plot", p,
              title = "Single predictor line",
              checks = "The line runs through the points, and your plot keeps its own title and theme.")

test_that("The line is the model's prediction at 100 evenly spaced points across the data.", {
  d <- ggplot2::ggplot_build(p)$data[[2]]
  grid <- seq(min(df$x), max(df$x), length.out = 100)
  expect_equal(d$x, grid)
  expect_equal(d$y, expected_line(model, list(x = grid)))
})
