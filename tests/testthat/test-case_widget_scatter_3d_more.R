# CASE: widget_scatter_3d_more
# GROUP: scatter_3d()
# scatter_3d() with more than two predictors, and what it can add to a surface:
# levels, held values, sliders, intervals, slices and residuals.

species <- lm(Sepal.Length ~ Sepal.Width * Species + Petal.Length, iris)
three <- lm(mpg ~ wt * qsec + hp, mtcars)
curved <- lm(mpg ~ wt + I(wt^2) + hp, mtcars)

levels_plot <- scatter_3d(species, n = 15, residuals = TRUE)
slider_plot <- scatter_3d(three, n = 15, mapping = aes(x = wt, y = qsec),
                          slider = "hp", slice = list(qsec = 18))
held_plot <- scatter_3d(three, n = 15, mapping = aes(x = wt, y = qsec),
                        predict_vars = list(hp = c(100, 300)))
interval_plot <- scatter_3d(curved, n = 15, interval = "prediction")

judged_output("levels", levels_plot,
              title = "One surface per level",
              checks = "Each species has its own surface in the colour of its points, stops where its data stops, and is joined to each point by a residual.")
judged_output("held", held_plot,
              title = "One surface per held value",
              checks = "Two values of a predictor that isn't on an axis draw two surfaces, told apart by the legend.")
judged_output("interval", interval_plot,
              title = "Prediction interval",
              checks = "A prediction interval is two fainter surfaces, one above and one below, with nearly every point between them.")
judged_output("slider", slider_plot,
              title = "Slider and slice line",
              checks = "The slider moves the surface and the slice line drawn on it together, while the points and the z-axis stay still.")

# plotly tags built vectors with an apiSrc attribute; the values are what count.
strip_api <- function(x) {
  if (is.list(x)) return(lapply(x, strip_api))
  attr(x, "apiSrc") <- NULL
  x
}
figure <- function(widget) strip_api(plotly::plotly_build(widget)$x)
traces_of <- function(widget, type, mode = NULL) {
  Filter(function(t) t$type == type && (is.null(mode) || t$mode == mode), figure(widget)$data)
}
# The heights a surface should have over its own x and y.
expected_surface <- function(model, trace, x, y, held = list()) {
  grid <- setNames(expand.grid(as.vector(trace$x), as.vector(trace$y)), c(x, y))
  t(matrix(expected_line(model, grid, held), nrow = length(trace$x)))
}

test_that("Each level's surface is the model at that level, over that level's own data.", {
  for (s in traces_of(levels_plot, "surface")) {
    rows <- iris[iris$Species == s$name, ]
    expect_equal(range(s$x), range(rows$Sepal.Width))
    expect_equal(range(s$y), range(rows$Petal.Length))
    expect_equal(unname(s$z), expected_surface(species, s, "Sepal.Width", "Petal.Length", list(Species = s$name)))
  }
})

test_that("Each residual runs from the point to the model's fitted value.", {
  lines <- traces_of(levels_plot, "scatter3d", "lines")
  z <- unlist(lapply(lines, function(t) as.vector(t$z[!is.na(t$z)])))
  expect_equal(z[c(TRUE, FALSE)], iris$Sepal.Length)
  expect_equal(z[c(FALSE, TRUE)], unname(fitted(species)))
})

test_that("At every stop, the slider shows the model at that stop's value.", {
  x <- figure(slider_plot)
  slider <- x$layout$sliders[[1]]
  stops <- seq(min(mtcars$hp), max(mtcars$hp), length.out = 11)
  expect_length(slider$steps, 11)
  for (i in seq_along(stops)) {
    args <- slider$steps[[i]]$args
    shown <- x$data[unlist(args[[2]]) + 1]
    expect_equal(vapply(shown, function(t) t$type, ""), c("surface", "scatter3d"))
    expect_equal(args[[1]]$z[[1]], expected_surface(three, shown[[1]], "wt", "qsec", list(hp = stops[i])))
    expect_equal(args[[1]]$z[[2]], expected_line(three, list(wt = as.vector(shown[[2]]$x)), list(qsec = 18, hp = stops[i])))
  }
  expect_equal(unname(x$data[[1]]$z), slider$steps[[slider$active + 1]]$args[[1]]$z[[1]])
})

test_that("A slice line is the line geom_slice() draws.", {
  line <- traces_of(scatter_3d(curved, n = 20, slice = list(hp = 110)), "scatter3d", "lines")[[1]]
  flat <- slice_data(ggplot(mtcars, aes(wt, mpg)) + geom_slice(curved, n = 20, predict_vars = list(hp = 110)))
  expect_equal(as.vector(line$x), flat$x)
  expect_equal(as.vector(line$z), flat$y)
})

test_that("A slice line is drawn only on the surfaces that reach its value.", {
  sliced <- function(...) {
    lines <- traces_of(scatter_3d(species, n = 5, slice = list(Petal.Length = 4), ...), "scatter3d", "lines")
    vapply(lines, function(t) t$name, "")
  }
  expect_equal(suppressMessages(sliced()), "versicolor")
  expect_equal(suppressMessages(sliced(full_range = TRUE)), levels(iris$Species))
})

test_that("An interval's surfaces are exactly the interval predict() gives.", {
  s <- traces_of(interval_plot, "surface")
  grid <- setNames(expand.grid(as.vector(s[[1]]$x), as.vector(s[[1]]$y)), c("wt", "hp"))
  e <- expected_line(curved, grid, interval = "prediction")
  as_z <- function(v) t(matrix(v, nrow = 15))
  expect_equal(lapply(s, function(t) unname(t$z)), list(as_z(e$y), as_z(e$ymin), as_z(e$ymax)))
})

test_that("A number the formula turns into levels, factor(cyl), gets a surface per level.", {
  model <- lm(mpg ~ wt + factor(cyl) + hp, mtcars)
  s <- traces_of(suppressMessages(scatter_3d(model, n = 5)), "surface")
  expect_equal(vapply(s, function(t) t$name, ""), c("4", "6", "8"))
  expect_equal(unname(s[[2]]$z), expected_surface(model, s[[2]], "wt", "hp", list(cyl = 6)))
})

test_that("autoplot(type = \"3d\") passes on its mapping, and an interval only when asked.", {
  auto <- function(...) autoplot(three, aes(x = wt, y = qsec), type = "3d", summary = FALSE,
                                 predict_vars = list(hp = 110), n = 5, ...)
  expect_length(traces_of(auto(), "surface"), 1)
  expect_length(traces_of(auto(interval = "confidence"), "surface"), 3)
  expect_equal(figure(auto())$layout$scene$yaxis$title, "qsec")
})

test_that("Rows with a missing value are left out quietly, as lm() left them out.", {
  gaps <- transform(mtcars, mpg = replace(mpg, 3, NA), hp = replace(hp, 5, NA))
  expect_no_warning(points <- traces_of(scatter_3d(lm(mpg ~ wt + hp, gaps), n = 5, residuals = TRUE), "scatter3d", "markers"))
  expect_equal(as.vector(points[[1]]$x), mtcars$wt[-c(3, 5)])
})
