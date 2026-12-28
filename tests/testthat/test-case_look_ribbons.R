# CASE: look_ribbons
# The ribbons interval = "confidence" and interval = "prediction" add to a line.

model <- lm(hwy ~ displ + I(displ^2), data = mpg)
grouped <- lm(hwy ~ displ + I(displ^2) + displ:drv, data = mpg)
base <- ggplot(mpg, aes(displ, hwy)) + geom_point()
coloured <- ggplot(mpg, aes(displ, hwy, colour = drv)) + geom_point()

confidence <- base + geom_slice(model, interval = "confidence")
prediction <- base + geom_slice(model, interval = "prediction")
colour_set <- base + geom_slice(model, interval = "confidence", colour = "firebrick")
ribbon_per_group <- coloured + geom_slice(grouped, interval = "confidence")
fill_set <- coloured + geom_slice(grouped, interval = "confidence", fill = "grey50")

covers("geom_slice.ribbon-follows-line", "shared.intervals.look",
       "shared.intervals.match-predict", "shared.back-transform.ribbons-upright")

judged_output("confidence", confidence,
              title = "Confidence ribbon",
              checks = "A confidence ribbon hugs the line: narrow where there's plenty of data, wider where there's little.")
judged_output("prediction", prediction,
              title = "Prediction ribbon",
              checks = "A prediction ribbon shows where new points should fall, so it's much wider and covers most of the data.")
judged_output("colour_set", colour_set,
              title = "Fixed ribbon colour",
              checks = "Setting a colour changes the line and its ribbon together.")
judged_output("ribbon_per_group", ribbon_per_group,
              title = "Ribbons per group",
              checks = "Each group's ribbon takes its own line's colour.")

test_that("The ribbon's edges are exactly the interval predict() gives.", {
  for (iv in c("confidence", "prediction")) {
    d <- slice_data(base + geom_slice(model, n = 10, interval = iv))
    e <- expected_line(model, list(displ = d$x), interval = iv)
    expect_equal(d$y, e$y)
    expect_equal(d$ymin, e$ymin)
    expect_equal(d$ymax, e$ymax)
  }
})

test_that("slice_2d()'s ribbon is that same interval.", {
  prep <- prepare_slice_data(model, "displ", 10, TRUE, "prediction", list())
  e <- expected_line(model, list(displ = prep$line$x), interval = "prediction")
  expect_equal(prep$line$lwr, e$ymin)
  expect_equal(prep$line$upr, e$ymax)
})

test_that("When undoing a transform flips high and low, as with 1/y, the ribbon's edges still end up the right way round.", {
  m <- lm(1 / mpg ~ wt, data = mtcars)
  d <- slice_data(ggplot(mtcars, aes(wt, mpg)) + geom_slice(m, n = 10, interval = "confidence"))
  e <- expected_line(m, list(wt = d$x), to_y = function(v) 1 / v, interval = "confidence")
  expect_true(all(d$ymin <= d$y & d$y <= d$ymax))
  expect_equal(d$ymin, e$ymin)
  expect_equal(d$ymax, e$ymax)
  prep <- prepare_slice_data(m, "wt", 10, TRUE, "confidence", list())
  expect_true(all(prep$line$lwr <= prep$line$upr))
})

test_that("Ribbons take the line's colour unless you set fill.", {
  # The swap happens as the ribbon is drawn
  d <- slice_data(ribbon_per_group)
  expect_equal(slice_ribbon_fill(d, GeomSlice$default_aes$fill), d$colour)
  d <- slice_data(fill_set)
  expect_equal(unique(slice_ribbon_fill(d, GeomSlice$default_aes$fill)), "grey50")
})
