# CASE: num_misc
# Smaller computed outputs: raw variables recovered from transformed terms,
# the raw StatSlice layer and a glm.

covers("shared.model-data.raw-variables",
       "ggproto_objects.raw-layer", "shared.validation.glm")

# Title: Transformed term axis
test_that("a transformed term slices along its raw variable", {
  m <- lm(mpg ~ I(wt^2) + log(hp), mtcars)
  d <- slice_data(ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + geom_slice(m, n = 10))
  expect_equal(d$y, expected_line(m, list(wt = d$x), list(hp = mean(mtcars$hp))))
})

# Title: Raw layer equivalence
test_that("a raw layer() with StatSlice draws what geom_slice() draws", {
  m <- lm(mpg ~ disp + hp + cyl, mtcars)
  base <- ggplot2::ggplot(mtcars, ggplot2::aes(disp, mpg))
  raw <- base + ggplot2::layer(stat = StatSlice, geom = GeomSlice, position = "identity",
                               inherit.aes = TRUE,
                               params = list(model = m, predict_vars = list(hp = 110),
                                             mapping = ggplot2::aes(disp, mpg)))
  layered <- base + geom_slice(m, predict_vars = list(hp = 110))
  expect_equal(slice_data(raw)[c("x", "y")], slice_data(layered)[c("x", "y")])
})

# Title: glm link scale
test_that("a glm is sliced on the link scale", {
  m <- glm(am ~ wt, family = binomial, data = mtcars)
  d <- slice_data(ggplot2::ggplot(mtcars, ggplot2::aes(wt, am)) + geom_slice(m, n = 10))
  expect_equal(d$y, expected_line(m, list(wt = d$x)))
})
