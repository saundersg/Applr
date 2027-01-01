# CASE: widget_scatter_3d_more
# GROUP: scatter_3d()
# scatter_3d() with more than two predictors, and what it can add to a surface:
# levels, held values, bands, intervals, slices and residuals.

species <- lm(Sepal.Length ~ Sepal.Width * Species + Petal.Length, iris)
three <- lm(mpg ~ wt * qsec + hp, mtcars)
curved <- lm(mpg ~ wt + I(wt^2) + hp, mtcars)

levels_plot <- scatter_3d(species, n = 15, residuals = TRUE)
interval_slice_plot <- scatter_3d(curved, n = 15, interval = "confidence", slice = list(hp = 200))
slice_plot <- scatter_3d(three, n = 15, x = ~wt, y = ~qsec,
                         predict_vars = list(hp = 110), slice = list(qsec = 18))
held_plot <- scatter_3d(three, n = 15, x = ~wt, y = ~qsec,
                        predict_vars = list(hp = c(100, 300)))
held_slices_plot <- scatter_3d(three, n = 15, x = ~wt, y = ~qsec,
                               predict_vars = list(hp = c(100, 300)), slice = list(qsec = c(16, 20)))
interval_plot <- scatter_3d(curved, n = 15, interval = "prediction")
band_plot <- scatter_3d(three, n = 15, x = ~wt, y = ~qsec, band = "hp")
solid_plot <- scatter_3d(three, n = 15, x = ~wt, y = ~qsec, band = "hp", opacity = 1)
few <- lm(mpg ~ wt * cyl, mtcars)
hidden_plot <- scatter_3d(few, n = 15, x = ~wt, y = ~cyl, slice = list(cyl = c(4, 6, 8)), surface = FALSE)
far_held <- lm(Sepal.Length ~ Sepal.Width + Petal.Width + Petal.Length + Species, iris)
far_held_plot <- scatter_3d(far_held, n = 15, x = ~Sepal.Width, y = ~Petal.Width)

judged_output("levels", levels_plot,
              title = "One surface per level",
              checks = "Each species has its own surface in the colour of its points, stops where its data stops, and is joined to each point by a residual.")
judged_output("held", held_plot,
              title = "One surface per held value",
              checks = "Two values of a predictor that isn't on an axis draw two surfaces in one colour, told apart by a label at the corner, as geom_slice_text() labels lines.")
judged_output("interval", interval_plot,
              title = "Prediction interval",
              checks = "A prediction interval is a fainter closed shape around the surface, with nearly every point inside it.")
judged_output("interval_slice", interval_slice_plot,
              title = "Slice line inside an interval",
              checks = "The slice line lies on the prediction surface, and shows through the confidence interval around it.")
judged_output("band", band_plot,
              title = "Band",
              checks = "A band is one closed shape in one colour, labelled at the corner so you can tell which value is the top and which the bottom.")
judged_output("solid", solid_plot,
              title = "Solid band",
              checks = "With opacity = 1, the band is a solid that hides the points inside it. Points outside still show.")
judged_output("slice", slice_plot,
              title = "One held value and one slice line",
              checks = "The text above the plot names the one held value and the one slice. The line lies on the surface from edge to edge.")
judged_output("held_slices", held_slices_plot,
              title = "Several slice lines on several surfaces",
              checks = "Each value of `slice` draws a line on every surface, straight above one another. Lines and surfaces are both labelled with their values.")
judged_output("hidden_surface", hidden_plot,
              title = "Slice lines without the surface",
              checks = "With surface = FALSE, each cylinder count's line runs through that count's own points, with no surface over the counts in between.")
judged_output("levels_held_at_overall_mean", far_held_plot,
              title = "Every level held at the overall mean",
              checks = "Petal.Length is held at its overall mean for every species, so the surfaces sit away from their own points: setosa's far above, virginica's below.")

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
  s <- traces_of(interval_plot, "surface")[1:3]
  grid <- setNames(expand.grid(as.vector(s[[1]]$x), as.vector(s[[1]]$y)), c("wt", "hp"))
  e <- expected_line(curved, grid, interval = "prediction")
  as_z <- function(v) t(matrix(v, nrow = 15))
  expect_equal(lapply(s, function(t) unname(t$z)), list(as_z(e$y), as_z(e$ymin), as_z(e$ymax)))
})

test_that("The sides of an interval or a band run exactly from one sheet's edge to the other's.", {
  for (plot in list(interval_plot, band_plot)) {
    s <- traces_of(plot, "surface")
    wall <- s[[length(s)]]
    sheets <- s[length(s) - 2:1]
    for (i in 1:2) {
      sheet <- sheets[[i]]
      z <- mapply(function(x, y) sheet$z[sheet$y == y, sheet$x == x], wall$x[i, ], wall$y[i, ])
      expect_equal(unname(wall$z[i, ]), z)
    }
    # All the way round: every edge point of the grid, ending where it began
    rim <- expand.grid(x = as.vector(sheet$x), y = as.vector(sheet$y))
    rim <- rim[rim$x %in% range(rim$x) | rim$y %in% range(rim$y), ]
    expect_setequal(paste(wall$x[1, ], wall$y[1, ]), paste(rim$x, rim$y))
    expect_equal(wall$z[, 1], wall$z[, ncol(wall$z)])
  }
})

subtitle_on <- function(widget) strsplit(figure(widget)$layout$title$text, "<br>")[[1]][-1]

test_that("One held value and one slice are named above the plot; several are labelled on it instead.", {
  texts <- function(widget) vapply(traces_of(widget, "scatter3d", "text"), function(t) t$text, "")
  expect_equal(subtitle_on(slice_plot), c("held at: hp = 110", "slice at: qsec = 18"))
  expect_length(texts(slice_plot), 0)
  expect_equal(subtitle_on(held_slices_plot), character())
  expect_setequal(texts(held_slices_plot), c("hp: 100", "hp: 300", "qsec: 16", "qsec: 20"))
})

test_that("A label is the colour of the surface or line it names.", {
  colours <- function(widget) vapply(traces_of(widget, "scatter3d", "text"), function(t) t$textfont$color, "")
  expect_equal(colours(held_slices_plot), c("#87CEEB", "#87CEEB", "black", "black"))
  expect_equal(unique(vapply(traces_of(held_slices_plot, "scatter3d", "lines"), function(t) t$line$color, "")), "black")
  by_species <- suppressMessages(scatter_3d(far_held, n = 5, band = "Petal.Length"))
  sheets <- Filter(function(s) !is.matrix(s$x), traces_of(by_species, "surface"))
  expect_equal(colours(by_species), vapply(sheets, function(s) s$colorscale[[1]][[2]], ""))
})

test_that("A label for a slice line sits on the end of the topmost line.", {
  lines <- traces_of(held_slices_plot, "scatter3d", "lines")
  for (label in Filter(function(t) grepl("qsec", t$text), traces_of(held_slices_plot, "scatter3d", "text"))) {
    ends <- vapply(Filter(function(t) t$y[1] == label$y, lines), function(t) t$z[t$x == label$x], 0)
    expect_length(ends, 2)
    expect_equal(label$z, max(ends))
  }
})

test_that("Opacity sets how solid a surface is, and a band's two sides together are as solid as one surface.", {
  opacities <- function(...) vapply(traces_of(scatter_3d(three, n = 5, x = ~wt, y = ~qsec, ...), "surface"),
                                    function(t) t$opacity, 0)
  expect_equal(opacities(predict_vars = list(hp = 110), opacity = 0.3), 0.3)
  band <- opacities(band = "hp", opacity = 0.3)
  expect_equal(1 - (1 - band[1]) * (1 - band[2]), 0.3)
  expect_equal(opacities(band = "hp", opacity = 1), c(1, 1, 1))
})

test_that("Hiding the surface leaves everything else exactly as it was.", {
  cases <- list(
    list(few, x = ~wt, y = ~cyl, slice = list(cyl = c(4, 6, 8)), residuals = TRUE),
    list(curved, interval = "prediction", slice = list(hp = 200)),
    list(three, x = ~wt, y = ~qsec, band = "hp", slice = list(qsec = c(16, 20))),
    list(species)
  )
  for (args in cases) {
    shown <- figure(do.call(scatter_3d, c(args, n = 5)))
    hidden <- figure(do.call(scatter_3d, c(args, n = 5, surface = FALSE)))
    is_blank <- function(t) identical(t$mode, "text") && all(t$text == "")
    expect_false(any(vapply(hidden$data, function(t) t$type == "surface", NA)))
    expect_equal(Filter(Negate(is_blank), hidden$data), Filter(function(t) t$type != "surface", shown$data))
    expect_equal(hidden$layout, shown$layout)
    # The axes still have to reach as far as the surface did
    for (axis in c("x", "y", "z")) {
      reach <- function(figure) range(unlist(lapply(figure$data, `[[`, axis)), na.rm = TRUE)
      expect_equal(reach(hidden), reach(shown))
    }
  }
})

# The labels from the lowest to the highest, and that each sits on a surface.
labels_on <- function(widget) {
  labels <- traces_of(widget, "scatter3d", "text")
  at <- function(axis) vapply(labels, function(t) as.vector(t[[axis]]), if (axis == "text") "" else 0)
  sheets <- Filter(function(s) !is.matrix(s$x), traces_of(widget, "surface"))
  corners <- vapply(sheets, function(s) s$z[s$y == at("y")[1], s$x == at("x")[1]], 0)
  expect_equal(at("z"), corners)
  at("text")[order(at("z"))]
}

test_that("Several held values draw skyblue surfaces, each labelled at its own height.", {
  s <- traces_of(held_plot, "surface")
  expect_equal(unique(vapply(s, function(t) t$colorscale[[1]][[2]], "")), "#87CEEB")
  expect_equal(labels_on(held_plot), c("hp: 300", "hp: 100"))
})

test_that("Several slice lines are the lines geom_slice() draws for the same values.", {
  lines <- traces_of(held_slices_plot, "scatter3d", "lines")
  flat <- slice_data(ggplot(mtcars, aes(wt, mpg)) +
                       geom_slice(three, n = 15, predict_vars = list(hp = c(100, 300), qsec = c(16, 20))))
  flat <- split(flat$y, flat$group)
  expect_length(lines, 4)
  for (line in lines) {
    expect_true(any(vapply(flat, function(y) isTRUE(all.equal(y, as.vector(line$z))), NA)))
  }
  expect_length(unique(lapply(lines, function(t) as.vector(t$z))), 4)
})

test_that("A band runs between the model at each end of its range, each labelled with its value.", {
  s <- traces_of(band_plot, "surface")
  for (i in 1:2) {
    expect_equal(unname(s[[i]]$z), expected_surface(three, s[[i]], "wt", "qsec", list(hp = range(mtcars$hp)[i])))
  }
  expect_equal(labels_on(band_plot), c("hp: 335", "hp: 52"))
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
  expect_length(traces_of(auto(interval = "confidence"), "surface"), 4)
  expect_equal(figure(auto())$layout$scene$yaxis$title, "qsec")
  expect_equal(figure(auto(y = ~log(qsec)))$layout$scene$yaxis$title, "log(qsec)")
})

test_that("autoplot()'s aes() and scatter_3d()'s formulas make the same plot.", {
  model <- lm(mpg ~ log(disp) + hp + factor(cyl), mtcars)
  a <- autoplot(model, aes(x = log(disp), y = hp, colour = factor(cyl)), type = "3d", summary = FALSE, n = 5)
  b <- scatter_3d(model, n = 5, x = ~log(disp), y = ~hp, color = ~factor(cyl))
  expect_equal(figure(a)$data, figure(b)$data)
  expect_warning(autoplot(model, aes(shape = am), type = "3d", summary = FALSE, n = 5), "does not use the `shape` aesthetic")
})

test_that("Rows with a missing value are left out quietly, as lm() left them out.", {
  gaps <- transform(mtcars, mpg = replace(mpg, 3, NA), hp = replace(hp, 5, NA))
  expect_no_warning(points <- traces_of(scatter_3d(lm(mpg ~ wt + hp, gaps), n = 5, residuals = TRUE), "scatter3d", "markers"))
  expect_equal(as.vector(points[[1]]$x), mtcars$wt[-c(3, 5)])
})
