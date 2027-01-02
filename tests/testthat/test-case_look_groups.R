# CASE: look_groups
# GROUP: geom_slice()
# How colour and facets choose the value each line is drawn at.

model <- lm(hwy ~ displ * drv + cyl, data = mpg)
mpg_plot <- ggplot(mpg, aes(displ, hwy)) + geom_point()

colour <- ggplot(mpg, aes(displ, hwy, colour = factor(cyl))) + geom_point() +
  geom_slice(model, predict_vars = list(drv = "f"))
facet_wrap <- mpg_plot + geom_slice(model) + facet_wrap(~drv)
facet_grid <- mpg_plot + geom_slice(model, interval = "confidence") + facet_grid(drv ~ cyl)
unused_facet <- ggplot(mtcars, aes(wt, mpg)) + geom_point() + geom_slice(lm(mpg ~ wt, mtcars)) +
  facet_wrap(~gear, labeller = label_both)
species <- lm(Sepal.Length ~ Sepal.Width * Species + Petal.Length, data = iris)
held_overall <- ggplot(iris, aes(Sepal.Width, Sepal.Length, colour = Species)) + geom_point() +
  geom_slice(species)

judged_output("colour", colour,
              title = "Colour by predictor",
              checks = "Colouring by a predictor gives one line for each of its values, except a value with only one x, like 5 cylinders.")
judged_output("facet_wrap", facet_wrap,
              title = "Facet by predictor",
              checks = "Faceting by a predictor draws each panel's line at that panel's value.")
judged_output("facet_grid", facet_grid,
              title = "Facet by two",
              checks = "Faceting by two predictors draws each line at both of its panel's values. Panels with no data, or only one x, get no line.")
judged_output("unused_facet", unused_facet,
              title = "Facet outside model",
              checks = "Faceting by something the model doesn't use repeats the same line in every panel.")
judged_output("held_overall", held_overall,
              title = "Every group held at the overall mean",
              checks = "Petal.Length is held at its overall mean for every species, so the lines sit away from their own points: setosa's far above, virginica's below.")

cyl_mean <- mean(mpg$cyl)
expect_line <- function(line, ...) {
  expect_equal(line$y, expected_line(model, list(displ = line$x), list(...)))
}

test_that("Each colour or linetype group's line is the prediction at that group's value.", {
  d <- slice_data(ggplot(mpg, aes(displ, hwy, colour = drv)) + geom_slice(model, n = 10))
  lv <- levels(factor(mpg$drv))
  for (g in unique(d$group)) expect_line(d[d$group == g, ], drv = lv[g], cyl = cyl_mean)
  d <- slice_data(ggplot(mpg, aes(displ, hwy, linetype = drv)) + geom_slice(model, n = 10))
  for (g in unique(d$group)) expect_line(d[d$group == g, ], drv = lv[g], cyl = cyl_mean)
})

test_that("Each panel's line is the prediction at that panel's value, in facet_wrap() and facet_grid().", {
  lv <- levels(factor(mpg$drv))
  for (facet in list(facet_wrap(~drv), facet_grid(rows = vars(drv)))) {
    d <- slice_data(ggplot(mpg, aes(displ, hwy)) + geom_slice(model, n = 10) + facet)
    for (panel in unique(d$PANEL)) {
      expect_line(d[d$PANEL == panel, ], drv = lv[as.integer(panel)], cyl = cyl_mean)
    }
  }
})

test_that("A number wrapped in factor(), such as colour = factor(cyl), still counts as that number in the model.", {
  d <- slice_data(ggplot(mpg, aes(displ, hwy, colour = factor(cyl))) +
                    geom_slice(model, n = 10, predict_vars = list(drv = "f")))
  cyls <- sort(unique(mpg$cyl))
  for (g in unique(d$group)) expect_line(d[d$group == g, ], drv = "f", cyl = cyls[g])
})

test_that("A facet the model doesn't use changes nothing about the line.", {
  m <- lm(mpg ~ wt, mtcars)
  d <- slice_data(ggplot(mtcars, aes(wt, mpg)) + geom_slice(m, n = 10) +
                    facet_wrap(~gear))
  for (panel in unique(d$PANEL)) {
    line <- d[d$PANEL == panel, ]
    expect_equal(line$y, expected_line(m, list(wt = line$x)))
  }
})
