# CASE: look_autoplot
# The plot autoplot() makes from a model, and what you can change about it.

pdf(NULL, width = 8, height = 6)
model <- lm(hwy ~ displ + drv + cyl, data = mpg)

iris_quick <- autoplot(lm(Petal.Length ~ Sepal.Length + I(Sepal.Length^2):Species, iris), summary = FALSE)
chosen <- autoplot(model, summary = FALSE)
mapped <- autoplot(model, aes(colour = factor(cyl)), summary = FALSE) + facet_wrap(~drv)
other_axis <- autoplot(model, aes(x = cyl, colour = factor(drv)), interval = "none", summary = FALSE)
dev.off()

covers("autoplot.looks-complete", "autoplot.complete-plot", "autoplot.summary-first",
       "autoplot.x-first-numeric", "autoplot.categorical-to-colour-facet",
       "autoplot.mapping-any-column", "autoplot.dots-to-geom-slice",
       "autoplot.facet-before-subtitle", "autoplot.user-facet-after")

judged_output("iris_quick", iris_quick,
              title = "Iris quick look",
              checks = "On its own, autoplot() gives a finished plot: the data, the model's lines with confidence ribbons, and the equation.")
judged_output("chosen", chosen,
              title = "Autoplot's own choices",
              checks = "It gives predictors with few values a colour, then facets, so each line is easy to place.")
judged_output("mapped", mapped,
              title = "Your colour and facets",
              checks = "A colour or facet you choose replaces its own choice.")
judged_output("other_axis", other_axis,
              title = "Another x-axis",
              checks = "You can put a different predictor on the x-axis, and turn the ribbon off.")

quiet_autoplot <- function(...) suppressMessages(autoplot(..., summary = FALSE))
expr_of <- function(p, aes) rlang::as_label(p$mapping[[aes]])

test_that("The plot is the data, a line with a confidence ribbon and the equation, and you can add to it with +.", {
  p <- quiet_autoplot(lm(mpg ~ wt + hp, mtcars))
  expect_s3_class(p$layers[[1]]$geom, "GeomPoint")
  expect_s3_class(p$layers[[2]]$stat, "StatSlice")
  d <- slice_data(p)
  ci <- expected_line(lm(mpg ~ wt + hp, mtcars), list(wt = d$x), list(hp = mean(mtcars$hp)),
                      interval = "confidence")
  expect_equal(d$ymin, ci$ymin)
  expect_match(p$labels$subtitle, "^mpg = ")
  expect_equal((p + labs(title = "T"))$labels$title, "T")
})

test_that("The model's summary() is printed too, unless summary = FALSE.", {
  out <- capture.output(p <- suppressMessages(autoplot(lm(mpg ~ wt, mtcars))))
  expect_true(any(grepl("Residual standard error", out)))
  expect_length(capture.output(quiet_autoplot(lm(mpg ~ wt, mtcars))), 0)
})

test_that("The first numeric predictor goes on the x-axis unless you choose another.", {
  expect_equal(expr_of(quiet_autoplot(lm(hwy ~ drv + displ, mpg)), "x"), "displ")
  expect_equal(expr_of(quiet_autoplot(model, aes(x = cyl)), "x"), "cyl")
  expect_equal(expr_of(quiet_autoplot(model), "y"), "hwy")
})

test_that("The first predictor with few values becomes the colour and the second the facets, unless you choose a colour.", {
  p <- quiet_autoplot(model)
  expect_equal(expr_of(p, "colour"), "drv")
  expect_equal(names(p$facet$params$facets), "cyl")
  p <- quiet_autoplot(lm(hwy ~ displ + cyl, mpg))
  expect_equal(expr_of(p, "colour"), "factor(cyl)")
  p <- quiet_autoplot(model, aes(colour = year))
  expect_equal(expr_of(p, "colour"), "year")
})

test_that("You can map a column of the data the model doesn't use.", {
  p <- quiet_autoplot(lm(mpg ~ wt, mtcars), aes(shape = factor(gear)))
  expect_equal(nrow(layer_data(p, 1)), nrow(mtcars))
  expect_equal(length(unique(layer_data(p, 1)$shape)), 3)
})

test_that("Other arguments go to geom_slice(), and asking for a band drops the ribbon.", {
  d <- slice_data(quiet_autoplot(lm(mpg ~ wt + hp, mtcars), interval = "none",
                                 predict_vars = list(hp = 100)))
  expect_null(d$ymin)
  expect_equal(d$y, expected_line(lm(mpg ~ wt + hp, mtcars), list(wt = d$x), list(hp = 100)))
  d <- slice_data(quiet_autoplot(lm(mpg ~ wt + hp, mtcars), band = "hp"))
  a <- expected_line(lm(mpg ~ wt + hp, mtcars), list(wt = d$x), list(hp = min(mtcars$hp)))
  expect_equal(d$ymax, a)
})

test_that("The subtitle doesn't list the facet variable as held.", {
  s <- quiet_autoplot(model)$labels$subtitle
  expect_false(grepl("cyl =", s, fixed = TRUE))
})

test_that("With a facet added afterwards, each line is still the prediction at its panel's value.", {
  m <- lm(hwy ~ displ + drv + cyl, data = mpg)
  p <- suppressMessages(autoplot(m, aes(colour = factor(cyl)), summary = FALSE)) +
    facet_wrap(~drv)
  d <- slice_data(p)
  lv <- levels(factor(mpg$drv))
  cyls <- sort(unique(mpg$cyl))
  for (k in seq_len(nrow(unique(d[c("PANEL", "group")])))) {
    key <- unique(d[c("PANEL", "group")])[k, ]
    line <- d[d$PANEL == key$PANEL & d$group == key$group, ]
    expect_equal(line$y, expected_line(m, list(displ = line$x), list(drv = lv[as.integer(key$PANEL)], cyl = cyls[key$group])))
  }
})
