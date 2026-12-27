# CASE: look_bands
# Projection bands: one line per group widened into a band across another
# predictor's values.

pdf(NULL, width = 8, height = 6)
model <- lm(hwy ~ displ * drv + cyl, data = mpg)
coloured <- ggplot(mpg, aes(displ, hwy, colour = drv)) + geom_point()
set.seed(123)
n <- 80
dat <- data.frame(x = runif(n, 0.1, 10), x2 = runif(n, 0.1, 10),
                  x3 = sample(c(1, 20, 40), n, replace = TRUE), x4 = sample(c(1, 2), n, replace = TRUE))
dat$y <- log(5 + dat$x + dat$x2 + dat$x3 + 1 / 5 * dat$x * dat$x3 + 80 * dat$x4)
exact <- lm(exp(y) ~ x * x3 + x2 + x4, data = dat)

band_inferred <- coloured + geom_slice(model, band = TRUE) + geom_slice_text()
band_named <- coloured + geom_slice(model, band = "cyl", predict_vars = list(cyl = c(5, 7))) + geom_slice_text()
exact_fit <- ggplot(dat, aes(x, y, colour = factor(x3))) + geom_point() +
  geom_slice(exact, band = "x2", predict_vars = list(x2 = c(0, 10))) +
  facet_wrap(~x4) + geom_slice_text() + geom_slice_subtitle()
dev.off()

covers("shared.band.look", "shared.band.edges-are-predictions", "shared.band.range",
       "shared.band.infer-true", "geom_slice_text.band-edges")

judged_output("band_inferred", band_inferred,
              title = "Inferred band",
              checks = "With band = TRUE, the predictor the plot doesn't show becomes a band across all its values in the data.")
judged_output("band_named", band_named,
              title = "Named band",
              checks = "A band you name yourself runs between the two values you choose.")
judged_output("exact_fit", exact_fit,
              title = "Exact fit in bands",
              checks = "When colour, facets and a band together show every predictor, a perfect model has every point inside its band.")

edges <- function(line, drv, lo, hi) {
  a <- expected_line(model, list(displ = line$x), list(drv = drv, cyl = lo))
  b <- expected_line(model, list(displ = line$x), list(drv = drv, cyl = hi))
  list(ymin = pmin(a, b), ymax = pmax(a, b), y = (a + b) / 2)
}

test_that("The band's edges are the predictions at its two values, with the line halfway between.", {
  d <- slice_data(coloured + geom_slice(model, n = 10, band = "cyl", predict_vars = list(cyl = c(7, 5))))
  lv <- levels(factor(mpg$drv))
  for (g in unique(d$group)) {
    line <- d[d$group == g, ]
    e <- edges(line, lv[g], 5, 7)
    expect_equal(line$ymin, e$ymin)
    expect_equal(line$ymax, e$ymax)
    expect_equal(line$y, e$y)
  }
})

test_that("Without chosen values, the band covers the data's range, and band = TRUE finds the variable by itself.", {
  named <- slice_data(coloured + geom_slice(model, n = 10, band = "cyl"))
  inferred <- slice_data(coloured + geom_slice(model, n = 10, band = TRUE))
  expect_equal(inferred, named)
  e <- edges(named[named$group == 1, ], "4", min(mpg$cyl), max(mpg$cyl))
  expect_equal(named$ymin[named$group == 1], e$ymin)
})

test_that("band = TRUE uses the one variable you gave several values.", {
  m <- lm(hwy ~ displ + cyl + year, data = mpg)
  d <- slice_data(ggplot(mpg, aes(displ, hwy)) +
                    geom_slice(m, n = 10, band = TRUE, predict_vars = list(year = c(1999, 2008), cyl = 6)))
  a <- expected_line(m, list(displ = d$x), list(cyl = 6, year = 1999))
  b <- expected_line(m, list(displ = d$x), list(cyl = 6, year = 2008))
  expect_equal(d$ymin, pmin(a, b))
  expect_equal(d$ymax, pmax(a, b))
})

test_that("Each edge is labelled with the value that made it.", {
  p <- suppressMessages(coloured + geom_slice(model, band = "cyl", predict_vars = list(cyl = c(5, 7))) +
                          geom_slice_text())
  t <- slice_text_data(p)
  expect_equal(sort(unique(t$label)), c("cyl: 5", "cyl: 7"))
  for (i in seq_len(nrow(t))) {
    cyl <- as.numeric(sub("cyl: ", "", t$label[i]))
    drv <- levels(factor(mpg$drv))[t$colour[i] == unique(t$colour)]
    expect_equal(t$y[i], expected_line(model, list(displ = t$x[i]), list(drv = drv, cyl = cyl)))
  }
})

test_that("Every point of the perfect model is inside the band of its own colour and panel.", {
  d <- slice_data(exact_fit)
  inside <- vapply(seq_len(nrow(dat)), function(i) {
    band <- d[d$group == match(dat$x3[i], c(1, 20, 40)) & d$PANEL == dat$x4[i], ]
    edge <- function(side) approx(band$x, band[[side]], dat$x[i], rule = 2)$y
    dat$y[i] >= edge("ymin") - 0.01 && dat$y[i] <= edge("ymax") + 0.01
  }, TRUE)
  expect_true(all(inside))
})
