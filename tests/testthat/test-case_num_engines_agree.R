# CASE: num_engines_agree
# GROUP: slice_2d() and add_slice_2d()
# slice_2d() and geom_slice() draw the same slice when asked for the same one:
# held values, groups, bands, intervals, full range and transformed axes.

mpg <- ggplot2::mpg
model <- lm(log(hwy) ~ displ * drv + cyl + year, data = mpg)
coloured <- ggplot2::ggplot(mpg, ggplot2::aes(displ, hwy, colour = drv))
plain <- ggplot2::ggplot(mpg, ggplot2::aes(displ, hwy))

# The lines slice_2d() prepares, and that they match a ggplot's
base_lines <- function(..., held = list(), interval = "none", m = model) {
  suppressMessages(prepare_slice_data(m, "displ", 12, TRUE, interval, held, ...))$line
}
expect_same_lines <- function(line, p, from_y = identity) {
  d <- slice_data(p)
  expect_equal(as.integer(line$id), match(d$group, sort(unique(d$group))))
  expect_equal(line$x, d$x)
  if (!is.null(line$fit)) expect_equal(line$fit, from_y(d$y))
  if (!is.null(d$ymin)) {
    expect_equal(line$lwr, from_y(d$ymin))
    expect_equal(line$upr, from_y(d$ymax))
  }
}

# Title: Crossed held values
test_that("several held values are crossed into the same lines", {
  held <- list(cyl = c(4, 8), year = c(1999, 2008), drv = "f")
  expect_same_lines(base_lines(held = held), plain + geom_slice(model, n = 12, predict_vars = held))
  # predict_vars is the same as naming the values in `...`
  expect_equal(base_lines(predict_vars = held), base_lines(held = held))
  line <- base_lines(held = held)
  second <- line[line$id == 2, ]
  expect_equal(second$fit, expected_line(model, list(displ = second$x),
                                         list(cyl = 8, year = 1999, drv = "f"), to_y = exp))
})

# Title: Groups
test_that("color draws the lines that mapping color does, over each group's own range", {
  expect_same_lines(base_lines(color = "drv", held = list(cyl = c(4, 8))),
                    coloured + geom_slice(model, n = 12, predict_vars = list(cyl = c(4, 8))))
  expect_same_lines(base_lines(color = "drv", interval = "confidence"),
                    coloured + geom_slice(model, n = 12, interval = "confidence"))
})

# Title: Predictor named color
test_that("in a model with a predictor named color, color can hold it at a value or group by it", {
  df <- data.frame(x = 1:8, color = rep(c("red", "blue"), 4), y = c(1, 3, 2, 5, 3, 6, 5, 9))
  m <- lm(y ~ x + color, data = df)
  line <- prepare_slice_data(m, "x", 5, TRUE, "none", list(), color = "red")$line
  expect_equal(line$fit, expected_line(m, list(x = line$x), list(color = "red")))
  grouped <- prepare_slice_data(m, "x", 5, TRUE, "none", list(), color = "color")
  expect_equal(grouped$groups, c("blue", "red"))
})

# Title: Full range
test_that("full_range = TRUE extends every group's line over the whole x range", {
  line <- base_lines(color = "drv", full_range = TRUE)
  expect_same_lines(line, coloured + geom_slice(model, n = 12, full_range = TRUE))
  for (one in split(line, line$id)) expect_equal(range(one$x), range(mpg$displ))
  # add_slice_2d() reads the same range off the plot, log axis or not
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  for (log in c("", "x")) {
    plot(hwy ~ displ, data = mpg, log = log)
    expect_equal(open_plot_xlim(), range(mpg$displ))
  }
})

# Title: Projection band
test_that("band spans the same range, whether named, given values or inferred", {
  expect_same_lines(base_lines(color = "drv", band = "cyl", held = list(cyl = c(7, 5))),
                    coloured + geom_slice(model, n = 12, band = "cyl", predict_vars = list(cyl = c(7, 5))))
  m <- lm(hwy ~ displ * drv + cyl, data = mpg)
  line <- base_lines(color = "drv", band = TRUE, m = m)
  expect_same_lines(line, coloured + geom_slice(m, n = 12, band = TRUE))
  # A band has edges, and no line between them
  expect_null(line$fit)
})

# Title: Transformed axes
test_that("log axes and a y_axis expression give the lines the same ggplot axes do", {
  held <- list(drv = "f", cyl = 6, year = 2008)
  logged <- slice_data(plain + geom_slice(model, n = 12, predict_vars = held) + ggplot2::scale_x_log10())
  line <- base_lines(held = held, xlog = TRUE)
  expect_equal(line$x, 10^logged$x)
  expect_equal(line$fit, logged$y)
  expect_same_lines(base_lines(held = held, y_axis = "log10(hwy)"),
                    ggplot2::ggplot(mpg, ggplot2::aes(displ, log10(hwy))) +
                      geom_slice(model, n = 12, predict_vars = held))
})

# Title: add_slice_2d() on log axes
test_that("a slice inside a plot with log axes gives no out-of-range warning", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  m <- lm(hwy ~ displ, data = mpg)
  plot(hwy ~ displ, data = mpg, log = "xy")
  expect_silent(add_slice_2d(m, x_axis = "displ"))
})
