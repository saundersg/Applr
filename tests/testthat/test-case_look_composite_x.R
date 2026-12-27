# CASE: look_composite_x
# Lines on an x-axis that combines several predictors, such as x * x2.

set.seed(123)
n <- 80
dat <- data.frame(x = runif(n, 0.1, 10), x2 = runif(n, 0.1, 10),
                  x3 = sample(c(1, 20, 40), n, replace = TRUE), x4 = sample(c(1, 2), n, replace = TRUE))
dat$y <- log(5 + dat$x + dat$x2 + dat$x3 + 1 / 5 * dat$x * dat$x3 + 80 * dat$x4)
exact <- lm(exp(y) ~ x * x3 + x2 + x4, data = dat)
zig <- data.frame(x = rep(1:10, 2), x2 = rep(c(1, 3), each = 10))
zig$y <- zig$x + 2 * zig$x2 + c(0.3, -0.2)[(1:20 %% 2) + 1]

exact_composite <- ggplot(dat, aes(x = log(5 + x + x2 + x3 + 1 / 5 * x * x3 + 80 * x4), y)) +
  geom_point() + geom_slice(exact)
zigzag <- ggplot(zig, aes(x * x2, y)) + geom_point() + geom_slice(lm(y ~ x + x2, data = zig))

covers("shared.composite-x.exact-fit", "shared.composite-x.zigzag",
       "shared.composite-x.at-data-points", "shared.composite-x.full-range-ignored")

judged_output("exact_composite", exact_composite,
              title = "Exact composite fit",
              checks = "When the axis combines the predictors just as the model does, a perfect model's points all sit on one line.")
judged_output("zigzag", zigzag,
              title = "Zigzag composite axis",
              checks = "When it doesn't, the line zigzags, because points side by side on the axis can have very different predictions.")

set.seed(2)
df <- data.frame(x = runif(30, 0, 5), x2 = runif(30, 0, 5), g = rep(c("a", "b"), 15))
df$y <- 1 + 2 * df$x * df$x2 + ifelse(df$g == "a", 0, 3) + rnorm(30, sd = 0.1)
model <- lm(y ~ x:x2 + g, data = df)

test_that("The perfect model's points are exactly on its line.", {
  d <- slice_data(exact_composite)
  expect_equal(d$y, (dat$y[order(log(5 + dat$x + dat$x2 + dat$x3 + dat$x * dat$x3 / 5 + 80 * dat$x4))]),
               tolerance = 1e-6)
})

test_that("The line joins the predictions for the data's own rows, so n and full_range change nothing.", {
  p <- ggplot(df, aes(x * x2, y, colour = g)) + geom_slice(model, n = 5)
  d <- slice_data(p)
  for (g in c("a", "b")) {
    rows <- df[df$g == g, ]
    rows <- rows[order(rows$x * rows$x2), ]
    line <- d[d$group == match(g, c("a", "b")), ]
    expect_equal(nrow(line), nrow(rows))
    expect_equal(line$x, rows$x * rows$x2)
    expect_equal(line$y, expected_line(model, rows))
  }
  wide <- slice_data(ggplot(df, aes(x * x2, y, colour = g)) +
                       geom_slice(model, n = 5, full_range = TRUE))
  expect_equal(wide, d)
})

test_that("slice_2d() draws the same line for x_axis = \"x * x2\".", {
  prep <- suppressMessages(prepare_slice_data(model, "x * x2", 5, TRUE, "none", list(g = "b")))
  rows <- df[order(df$x * df$x2), ]
  rows$g <- "b"
  expect_equal(prep$line$x, rows$x * rows$x2)
  expect_equal(prep$line$fit, expected_line(model, rows))
})
