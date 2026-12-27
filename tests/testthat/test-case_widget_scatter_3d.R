# CASE: widget_scatter_3d
# The 3D plots scatter_3d() makes of curved and twisted surfaces.

cameras <- list(
  default = list(eye = list(x = 1.25, y = 1.25, z = 1.25)),
  top = list(eye = list(x = 0, y = 0, z = 2.5)),
  side = list(eye = list(x = 2.5, y = 0, z = 0))
)
curved <- scatter_3d(lm(mpg ~ wt + I(wt^2) + hp, mtcars), n = 25, colors = c("purple", "orange"))
twisted <- scatter_3d(lm(Sepal.Length ~ Sepal.Width * Petal.Length, iris), n = 25)

covers("scatter_3d.surface-style", "scatter_3d.twisted-surface",
       "scatter_3d.readable-from-any-angle", "scatter_3d.transformed-response",
       "scatter_3d.points-are-data", "scatter_3d.raw-predictors", "scatter_3d.marker-colours",
       "scatter_3d.axis-titles", "autoplot.type-3d")

judged_output("curved", curved, states = cameras,
              title = "Curved surface",
              checks = "A squared term bends the surface, and the points show through it in the colours you chose.")
judged_output("twisted", twisted, states = cameras,
              title = "Twisted surface",
              checks = "An interaction twists the surface, which shows best from the side.")

# plotly tags built vectors with an apiSrc attribute; the values are what count.
strip_api <- function(x) {
  if (is.list(x)) return(lapply(x, strip_api))
  attr(x, "apiSrc") <- NULL
  x
}
built_traces <- function(widget) strip_api(plotly::plotly_build(widget)$x)
markers_of <- function(x) Filter(function(t) identical(t$type, "scatter3d"), x$data)[[1]]
surface_of <- function(x) Filter(function(t) identical(t$type, "surface"), x$data)[[1]]

test_that("The surface is see-through and has no colour bar of its own.", {
  for (w in list(curved, twisted)) {
    s <- Filter(function(t) identical(t$type, "surface"), plotly::plotly_build(w)$x$data)[[1]]
    expect_equal(s$opacity, 0.6)
    expect_false(s$showscale)
  }
})

test_that("The twisted surface really is twisted, not flat.", {
  s <- Filter(function(t) identical(t$type, "surface"), plotly::plotly_build(twisted)$x$data)[[1]]
  z <- unname(s$z)
  corners <- z[1, 1] + z[25, 25] - z[1, 25] - z[25, 1]
  expect_gt(abs(corners), 0.1)
})

test_that("The points are the model's own data.", {
  x <- built_traces(scatter_3d(lm(mpg ~ wt + hp, mtcars), n = 5))
  m <- markers_of(x)
  expect_equal(m$x, mtcars$wt)
  expect_equal(m$y, mtcars$hp)
  expect_equal(m$z, mtcars$mpg)
})

test_that("A term such as I(wt^2) is drawn over plain wt.", {
  model <- lm(mpg ~ wt + I(wt^2) + hp, mtcars)
  x <- built_traces(scatter_3d(model, n = 6))
  s <- surface_of(x)
  expect_equal(s$x, seq(min(mtcars$wt), max(mtcars$wt), length.out = 6))
  expect_equal(s$y, seq(min(mtcars$hp), max(mtcars$hp), length.out = 6))
  expected <- outer(s$y, s$x, function(hp, wt) expected_line(model, list(wt = wt, hp = hp)))
  expect_equal(unname(s$z), expected)
})

test_that("The points follow the colours you give, with a colour bar named after the response.", {
  x <- built_traces(scatter_3d(lm(mpg ~ wt + hp, mtcars), n = 5, colors = c("purple", "orange")))
  m <- markers_of(x)
  expect_equal(m$marker$color, mtcars$mpg)
  stops <- m$marker$colorscale
  expect_equal(vapply(stops, function(s) as.numeric(s[[1]]), 0), c(0, 1))
  expect_equal(vapply(stops, function(s) s[[2]], ""), c("#A020F0", "#FFA500"))
  expect_equal(m$marker$colorbar$title, "mpg")
  flat <- markers_of(built_traces(scatter_3d(lm(mpg ~ wt + hp, mtcars), n = 5, colors = "red")))
  expect_equal(vapply(flat$marker$colorscale, function(s) s[[2]], ""), c("#FF0000", "#FF0000"))
})

test_that("The axes are named after the predictors and the response.", {
  scene <- built_traces(scatter_3d(lm(mpg ~ wt + hp, mtcars), n = 5))$layout$scene
  expect_equal(c(scene$xaxis$title, scene$yaxis$title, scene$zaxis$title), c("wt", "hp", "mpg"))
})

test_that("autoplot(type = \"3d\") makes the same plot.", {
  model <- lm(mpg ~ wt + hp, mtcars)
  a <- built_traces(autoplot(model, type = "3d", summary = FALSE, n = 5, colors = "red"))
  b <- built_traces(scatter_3d(model, n = 5, colors = "red"))
  expect_equal(surface_of(a)$z, surface_of(b)$z)
  expect_equal(markers_of(a)$marker$colorscale, markers_of(b)$marker$colorscale)
})

test_that("Known issue: with a transformed response such as log(mpg), the surface is on the log scale and the points aren't.", {
  # The surface is predict() on the log scale while the markers are raw mpg,
  # so they don't line up (for_devs/known_issues.Rmd). This pins today's
  # behaviour; when it fails, decide which scale both should use.
  model <- lm(log(mpg) ~ wt + hp, mtcars)
  x <- built_traces(scatter_3d(model, n = 5))
  expect_equal(markers_of(x)$z, mtcars$mpg)
  expect_lt(max(surface_of(x)$z), min(mtcars$mpg))
})
