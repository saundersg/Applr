# CASE: look_geom_slice
# The line geom_slice() draws: how it looks and how far it reaches.

model <- lm(hwy ~ displ * drv, data = mpg)
mpg_plot <- ggplot(mpg, aes(displ, hwy, colour = drv)) + geom_point()

styled <- ggplot(iris, aes(Petal.Length, Sepal.Length)) + geom_point() +
  geom_slice(lm(Sepal.Length ~ Petal.Length, data = iris), colour = "firebrick", linewidth = 2, linetype = "dashed")
group_ranges <- mpg_plot + geom_slice(model)
full_range <- mpg_plot + geom_slice(model, full_range = TRUE)

covers("geom_slice.default-look", "geom_slice.fixed-aesthetics", "geom_slice.n-points",
       "geom_slice.range-per-group", "geom_slice.full-range", "geom_slice.na-in-x",
       "geom_slice.empty-group")

judged_output("styled", styled,
              title = "Fixed line styling",
              checks = "The colour, linewidth and linetype you set all reach the line.")
judged_output("group_ranges", group_ranges,
              title = "Lines per group",
              checks = "With a line for each group, each one covers only its own group's data.")
judged_output("full_range", full_range,
              title = "Full-range lines",
              checks = "With full_range = TRUE, every group's line runs across all the data.")

test_that("Without any styling, the line is skyblue.", {
  p <- ggplot(mtcars, aes(wt, mpg)) + geom_slice(lm(mpg ~ wt, mtcars))
  expect_equal(unique(slice_data(p)$colour), "skyblue")
})

test_that("Each line is drawn through exactly n points.", {
  p <- ggplot(mtcars, aes(wt, mpg)) + geom_slice(lm(mpg ~ wt, mtcars), n = 7)
  expect_equal(nrow(slice_data(p)), 7)
})

test_that("Each group's line starts and ends where that group's data does.", {
  p <- ggplot(mpg, aes(displ, hwy, colour = drv)) + geom_slice(model)
  d <- slice_data(p)
  for (g in unique(d$group)) {
    lvl <- levels(factor(mpg$drv))[g]
    expect_equal(range(d$x[d$group == g]), range(mpg$displ[mpg$drv == lvl]))
  }
})

test_that("full_range, or fullrange, stretches every line across all the data.", {
  for (layer in list(geom_slice(model, full_range = TRUE), geom_slice(model, fullrange = TRUE))) {
    p <- ggplot(mpg, aes(displ, hwy, colour = drv)) + layer
    d <- slice_data(p)
    for (g in unique(d$group)) expect_equal(range(d$x[d$group == g]), range(mpg$displ))
  }
})

test_that("Missing x values don't change where the line starts and ends.", {
  df <- data.frame(x = c(1, 2, NA, 4, 5), y = c(2, 4, 5, 8, 11))
  m <- lm(y ~ x, data = df)
  p <- ggplot(df, aes(x, y)) + geom_slice(m)
  d <- suppressWarnings(slice_data(p))
  expect_equal(range(d$x), c(1, 5))
  expect_equal(d$y, expected_line(m, list(x = d$x)))
})

test_that("A group with no data draws nothing, and the other lines aren't affected.", {
  df <- data.frame(x = rep(1:5, 2), g = factor(rep(c("a", "b"), each = 5), levels = c("a", "b", "c")))
  df$y <- df$x * ifelse(df$g == "a", 1, 2)
  m <- lm(y ~ x * g, data = df)
  p <- ggplot(df, aes(x, y, colour = g)) + geom_slice(m)
  d <- slice_data(p)
  expect_equal(sort(unique(d$group)), 1:2)
  expect_equal(d$y[d$group == 2], expected_line(m, list(x = d$x[d$group == 2]), list(g = "b")))
})
