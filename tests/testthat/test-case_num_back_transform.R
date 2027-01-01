# CASE: num_back_transform
# GROUP: Several functions
# Predictions of a transformed response land on the plotted y-axis: inverted
# for a raw axis, mapped for an axis expression, or as back_transform says.

held <- list(hp = mean(mtcars$hp))
on_axis <- function(model, y, ...) {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(disp, {{ y }})) + geom_slice(model, n = 15, ...)
  slice_data(p)
}

# Title: Common response transforms
test_that("common response transforms are inverted onto a raw y-axis", {
  cases <- list(
    list(lm(log(mpg) ~ disp + hp, mtcars), exp),
    list(lm(sqrt(mpg) ~ disp + hp, mtcars), function(v) v^2),
    list(lm(1 / mpg ~ disp + hp, mtcars), function(v) 1 / v),
    list(lm(log10(mpg) ~ disp + hp, mtcars), function(v) 10^v),
    list(lm(mpg + 1 ~ disp + hp, mtcars), function(v) v - 1)
  )
  for (cs in cases) {
    d <- on_axis(cs[[1]], mpg)
    expect_equal(d$y, expected_line(cs[[1]], list(disp = d$x), held, to_y = cs[[2]]))
  }
  # slice_2d() does the same with no y-axis to read: it always plots raw mpg
  m <- cases[[1]][[1]]
  prep <- suppressMessages(prepare_slice_data(m, "disp", 15, TRUE, "none", list(hp = 120)))
  expect_equal(prep$line$fit, expected_line(m, list(disp = prep$line$x), list(hp = 120), to_y = exp))
})

# Title: Response axis expression
test_that("an axis expression of the response gets predictions in its own units", {
  logged <- lm(log(mpg) ~ disp + hp, mtcars)
  raw <- lm(mpg ~ disp + hp, mtcars)
  d <- on_axis(logged, log(mpg))
  expect_equal(d$y, expected_line(logged, list(disp = d$x), held))
  d <- on_axis(raw, log(mpg))
  expect_equal(d$y, expected_line(raw, list(disp = d$x), held, to_y = log))
})

# Title: back_transform override
test_that("back_transform overrides the inferred mapping", {
  m <- lm(log(mpg) ~ disp + hp, mtcars)
  d <- on_axis(m, mpg, back_transform = FALSE)
  expect_equal(d$y, expected_line(m, list(disp = d$x), held))
  d <- on_axis(m, mpg, back_transform = function(v) v * 2)
  expect_equal(d$y, expected_line(m, list(disp = d$x), held, to_y = function(v) 2 * v))
  expect_equal(on_axis(m, mpg, back_transform = "LOG")$y, on_axis(m, mpg)$y)
  for (nm in c("log10", "log2", "sqrt", "exp", "inverse", "1/x")) {
    d <- on_axis(m, mpg, back_transform = nm)
    expect_equal(d$y, expected_line(m, list(disp = d$x), held, to_y = back_transform_names[[nm]]), label = nm)
  }
  expect_equal(on_axis(m, mpg, back_transform = TRUE)$y, on_axis(m, mpg)$y)
})

# Title: Override in slice_2d()
test_that("slice_2d() and add_slice_2d() use the back_transform you give, for the line and its ribbon", {
  m <- lm(log(mpg) ~ disp + hp, mtcars)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  # Both draw their line through draw_slice_line(), so catch it there.
  drawn <- NULL
  testthat::local_mocked_bindings(draw_slice_line = function(line, plot_args) drawn <<- line, .package = "Applr")
  double <- function(v) v * 2
  cases <- list(list(FALSE, identity), list(double, double), list("log", exp), list("sqrt", function(v) v^2))
  plot(mpg ~ disp, data = mtcars)
  for (draw in list(slice_2d, add_slice_2d)) {
    for (cs in cases) {
      suppressWarnings(draw(m, x_axis = "disp", hp = 120, back_transform = cs[[1]], interval = "confidence"))
      e <- expected_line(m, list(disp = drawn$x), list(hp = 120), to_y = cs[[2]], interval = "confidence")
      expect_equal(drawn$fit, e$y)
      expect_equal(drawn$lwr, e$ymin)
      expect_equal(drawn$upr, e$ymax)
    }
  }
})

# Title: Nested transforms
test_that("nested transforms are inverted in order", {
  cases <- list(
    list(lm(sqrt(log(mpg)) ~ disp + hp, mtcars), function(v) exp(v^2)),
    list(lm(log(mpg + 1) ~ disp + hp, mtcars), function(v) exp(v) - 1),
    list(lm(2 * log(mpg) ~ disp + hp, mtcars), function(v) exp(v / 2))
  )
  for (cs in cases) {
    d <- on_axis(cs[[1]], mpg)
    expect_equal(d$y, expected_line(cs[[1]], list(disp = d$x), held, to_y = cs[[2]]))
  }
})

# Title: Box-Cox response
test_that("a box_cox(y, lambda) response is inverted (known bug: only the first point)", {
  # KNOWN BUG (for_devs/known_issues.Rmd): the inverse wraps a scalar
  # condition in ifelse(), so only the first prediction survives and the rest
  # are NA. This pins today's behaviour; when it fails, the bug is fixed and
  # the expectation should become the full inverse.
  box_cox <- function(y, lambda) if (lambda == 0) log(y) else (y^lambda - 1) / lambda
  m <- lm(box_cox(mpg, 0.5) ~ disp + hp, mtcars)
  d <- on_axis(m, mpg)
  expected <- expected_line(m, list(disp = d$x), held, to_y = function(v) (0.5 * v + 1)^2)
  expect_equal(d$y[1], expected[1])
  expect_true(all(is.na(d$y[-1])))
})
