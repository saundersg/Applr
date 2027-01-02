# CASE: widget_scatter_3d_slices
# GROUP: scatter_3d()
# How scatter_3d() draws slices through a band or an interval, their colours and
# labels, the shadows on the walls, and the spellings of its arguments.

three <- lm(mpg ~ wt * qsec + hp, mtcars)
curved <- lm(mpg ~ wt + I(wt^2) + hp, mtcars)
few <- lm(mpg ~ wt * cyl, mtcars)
gears <- transform(mtcars, am = factor(am, labels = c("automatic", "manual")))
geared <- lm(mpg ~ wt * am + hp, gears)

band_plot <- scatter_3d(three, n = 15, x = ~wt, y = ~qsec, band = "hp", slice = list(qsec = c(16, 20)))
shadow_plot <- scatter_3d(three, n = 15, x = ~wt, y = ~qsec, band = "hp", slice = list(qsec = c(16, 20)),
                          shadow = TRUE)
both_axes_plot <- scatter_3d(curved, n = 15, interval = "prediction", slice = list(wt = 3, hp = c(100, 250)),
                             label = "slice")
shadow_levels_plot <- scatter_3d(geared, n = 15, color = ~am, interval = "confidence", slice = list(hp = 110),
                                 shadow = c("slice", "point"), shadow_on = list(mpg ~ wt, mpg ~ hp, hp ~ wt))
slice_color_plot <- scatter_3d(few, n = 15, x = ~wt, y = ~cyl, interval = "confidence", surface = FALSE,
                               slice = list(cyl = c(4, 6, 8)), slice_color = TRUE, label = "slice", shadow = "slice")

judged_output("band", band_plot,
              title = "Slices through a band",
              checks = "Each slice is an upright sheet filling the band, edged in dark blue along the top and bottom. Nothing sticks out of the band.")
judged_output("both_axes", both_axes_plot,
              title = "Slices on both axes",
              checks = "One slice at a weight crosses two at a horsepower, and their lines meet where they cross. Each label sits at the end of its prediction line.")
judged_output("shadow", shadow_plot,
              title = "Everything's shadow",
              checks = "On the back wall, the slices' shadows make the 2D plot of mpg against wt, with the points and the band's outline. The floor shows where each slice is.")
judged_output("shadow_levels", shadow_levels_plot,
              title = "Shadows in each level's colour, on all three walls",
              checks = "Each level's slice and points cast shadows in their own colour. Edge on and on the floor, a slice's shadow is a straight line.")
judged_output("slice_color", slice_color_plot,
              title = "A colour per slice",
              checks = "With the surface hidden, each cylinder count is a sheet in its own colour, with its label and its shadow to match.")

# band_plot with something changed
band <- function(..., slice = list(qsec = c(16, 20))) {
  scatter_3d(three, n = 15, x = ~wt, y = ~qsec, band = "hp", slice = slice, ...)
}
slice_lines <- function(widget) Filter(function(t) t$name != "shadow", traces_of(widget, "scatter3d", "lines"))
slice_sheets <- function(widget) Filter(function(t) t$opacity == 0.7, traces_of(widget, "surface"))
shadows_of <- function(widget) Filter(function(t) identical(t$name, "shadow"), figure(widget)$data)
labels_of <- function(widget) vapply(traces_of(widget, "scatter3d", "text"), function(t) t$text, "")
subtitle_on <- function(widget) strsplit(figure(widget)$layout$title$text, "<br>")[[1]][-1]
heights <- function(z) lapply(asplit(z, 1), as.vector)

test_that("A slice through a band is the band geom_slice() draws.", {
  sheets <- slice_sheets(band())
  lines <- slice_lines(band())
  for (i in 1:2) {
    flat <- slice_data(ggplot(mtcars, aes(wt, mpg)) +
                         geom_slice(three, n = 15, band = "hp", predict_vars = list(qsec = c(16, 20)[i])))
    between <- lapply(heights(sheets[[i]]$z), sort)
    edges <- lapply(lines[2 * i - 1:0], function(t) sort(as.vector(t$z)))
    flat <- flat[!is.na(flat$ymin), ]
    expect_equal(as.vector(sheets[[i]]$x[1, ]), unique(flat$x))
    expect_setequal(round(unlist(between), 8), round(c(flat$ymin, flat$ymax), 8))
    expect_equal(edges, between, ignore_attr = TRUE)
  }
})

test_that("A slice through an interval is the line and ribbon geom_slice() draws.", {
  plot <- scatter_3d(curved, n = 15, interval = "prediction", slice = list(hp = 200))
  flat <- slice_data(ggplot(mtcars, aes(wt, mpg)) +
                       geom_slice(curved, n = 15, interval = "prediction", predict_vars = list(hp = 200)))
  sheet <- slice_sheets(plot)[[1]]
  expect_equal(unname(heights(sheet$z)), list(flat$ymin, flat$ymax), ignore_attr = TRUE)
  lines <- slice_lines(plot)
  expect_length(lines, 1)
  expect_equal(as.vector(lines[[1]]$z), flat$y)
})

test_that("Slices on both axes are each the line geom_slice() draws along the other axis.", {
  lines <- slice_lines(both_axes_plot)
  expect_length(lines, 3)
  across_hp <- slice_data(ggplot(mtcars, aes(hp, mpg)) + geom_slice(curved, n = 15, predict_vars = list(wt = 3)))
  expect_equal(as.vector(lines[[1]]$y), across_hp$x)
  expect_equal(as.vector(lines[[1]]$z), across_hp$y)
  for (i in 1:2) {
    across_wt <- slice_data(ggplot(mtcars, aes(wt, mpg)) +
                              geom_slice(curved, n = 15, predict_vars = list(hp = c(100, 250)[i])))
    expect_equal(as.vector(lines[[i + 1]]$x), across_wt$x)
    expect_equal(as.vector(lines[[i + 1]]$z), across_wt$y)
  }
})

test_that("A slice's shadow on the wall it faces is the slice itself, flattened.", {
  plot <- band(shadow = "slice", shadow_on = mpg ~ wt)
  cast <- Filter(function(t) t$type == "surface", shadows_of(plot))
  sheets <- slice_sheets(plot)
  wall <- figure(plot)$layout$scene$yaxis$range
  expect_length(cast, 2)
  for (i in 1:2) {
    expect_equal(cast[[i]][c("x", "z")], sheets[[i]][c("x", "z")])
    expect_length(unique(as.vector(cast[[i]]$y)), 1)
    expect_true(cast[[i]]$y[1] > wall[1] && cast[[i]]$y[1] < min(mtcars$qsec))
  }
})

test_that("A surface's shadow reaches from its lowest to its highest point, along each wall.", {
  plot <- scatter_3d(curved, n = 15, shadow = "surface", shadow_on = list(mpg ~ wt, mpg ~ hp, hp ~ wt))
  z <- traces_of(plot, "surface")[[1]]$z
  cast <- shadows_of(plot)
  expect_equal(unname(heights(cast[[1]]$z)), list(apply(z, 2, min), apply(z, 2, max)), ignore_attr = TRUE)
  expect_equal(unname(heights(cast[[2]]$z)), list(apply(z, 1, min), apply(z, 1, max)), ignore_attr = TRUE)
  expect_equal(c(cast[[3]]$x, cast[[3]]$y), c(range(mtcars$wt), range(mtcars$hp)), ignore_attr = TRUE)
})

test_that("Points cast shadows that differ from them only in the direction flattened, in their own colours.", {
  plot <- scatter_3d(geared, n = 5, color = ~am, shadow = "point", shadow_on = mpg ~ wt)
  markers <- traces_of(plot, "scatter3d", "markers")
  expect_equal(vapply(markers, function(t) t$name, ""), c("automatic", "shadow", "manual", "shadow"))
  for (i in c(1, 3)) {
    expect_equal(markers[[i + 1]][c("x", "z")], markers[[i]][c("x", "z")])
    expect_equal(markers[[i + 1]]$marker$color, markers[[i]]$marker$color)
  }
  expect_false(markers[[1]]$marker$color == markers[[3]]$marker$color)
})

test_that("A shadow is 0.3 times as strong as what casts it.", {
  plot <- scatter_3d(curved, n = 5, opacity = 0.5, slice = list(hp = 110), shadow = TRUE, shadow_on = mpg ~ wt)
  expect_equal(vapply(shadows_of(plot), function(t) t$opacity, 0), c(0.15, 0.3, 0.3))
})

test_that("A surface that can't be seen casts no shadow.", {
  for (unseen in list(list(surface = FALSE), list(opacity = 0))) {
    plot <- do.call(scatter_3d, c(list(curved, n = 5, shadow = "surface"), unseen))
    expect_length(shadows_of(plot), 0)
  }
})

test_that("A wall is the same wall whichever axis comes first, and the floor can be named too.", {
  on <- function(wall) plot_seen(band(shadow = TRUE, shadow_on = wall))
  expect_equal(on(mpg ~ wt), on(wt ~ mpg))
  expect_equal(on(list(mpg ~ qsec, qsec ~ wt)), on(list(qsec ~ mpg, wt ~ qsec)))
  flattened <- function(wall) {
    t <- Filter(function(t) t$mode == "markers", Filter(function(t) !is.null(t$mode), shadows_of(band(shadow = "point", shadow_on = wall))))
    names(which(vapply(c(x = "x", y = "y", z = "z"), function(a) length(unique(as.vector(t[[1]][[a]]))) == 1, NA)))
  }
  expect_equal(c(flattened(mpg ~ wt), flattened(mpg ~ qsec), flattened(qsec ~ wt)), c("y", "x", "z"))
})

test_that("A transformed axis can be named as shown or by its variable.", {
  model <- lm(log(mpg) ~ log(disp) + hp, mtcars)
  on <- function(wall) plot_seen(suppressMessages(scatter_3d(model, n = 5, x = ~log(disp), shadow = "point", shadow_on = wall)))
  expect_equal(on(mpg ~ log(disp)), on(disp ~ mpg))
})

test_that("By default, shadows fall on the wall each slice faces and on the floor.", {
  faced <- function(slice, walls) {
    expect_equal(plot_seen(band(shadow = TRUE, slice = slice)),
                 plot_seen(band(shadow = TRUE, slice = slice, shadow_on = walls)))
  }
  faced(list(qsec = 18), list(mpg ~ wt, qsec ~ wt))
  faced(list(wt = 3), list(mpg ~ qsec, qsec ~ wt))
  faced(list(qsec = 18, wt = 3), list(mpg ~ wt, mpg ~ qsec, qsec ~ wt))
})

test_that("Shadows change nothing else on the plot.", {
  plain <- figure(band())
  cast <- figure(band(shadow = TRUE))
  expect_equal(drawn(Filter(function(t) !identical(t$name, "shadow"), cast$data)), drawn(plain$data))
  for (axis in c("x", "y", "z")) {
    range <- cast$layout$scene[[paste0(axis, "axis")]]$range
    reach <- range(unlist(lapply(cast$data, `[[`, axis)))
    expect_true(range[1] < reach[1] && range[2] > reach[2])
  }
})

test_that("Values are labelled on the plot or listed above it, except a band's ends, which are always above.", {
  held <- function(label) scatter_3d(three, n = 5, x = ~wt, y = ~qsec, predict_vars = list(hp = c(100, 300)),
                                     slice = list(qsec = c(16, 20), wt = 3), label = label)
  hp <- c("hp: 100", "hp: 300")
  slices <- c("qsec: 16", "qsec: 20", "wt: 3")
  above_hp <- "held at: hp = 100, 300"
  above_slices <- "slices at: qsec = 16, 20; wt = 3"
  says <- function(label, on, above) {
    expect_setequal(labels_of(held(label)), on)
    expect_equal(subtitle_on(held(label)), above)
  }
  says(TRUE, c(hp, slices), character())
  says(FALSE, character(), c(above_hp, above_slices))
  says("slice", slices, above_hp)
  says("predict_vars", hp, above_slices)
  says(list("slice", "predict_vars"), c(hp, slices), character())
  expect_equal(plot_seen(held(c("band", "predict_vars"))), plot_seen(scatter_3d(
    three, n = 5, x = ~wt, y = ~qsec, predict_vars = list(hp = c(100, 300)), slice = list(qsec = c(16, 20), wt = 3)
  )))
  spans <- "projection band: hp spanning from 52 to 335"
  expect_equal(subtitle_on(band(label = TRUE)), spans)
  expect_setequal(labels_of(band(label = "band")), c("hp: 52", "hp: 335"))
  expect_equal(subtitle_on(band(label = FALSE)), c(spans, "slices at: qsec = 16, 20"))
  expect_length(labels_of(band(label = FALSE)), 0)
})

test_that("One held value and one slice are named above the plot.", {
  plot <- scatter_3d(three, n = 5, x = ~wt, y = ~qsec, predict_vars = list(hp = 110), slice = list(qsec = 18))
  expect_equal(subtitle_on(plot), c("held at: hp = 110", "slice at: qsec = 18"))
  expect_length(labels_of(plot), 0)
})

test_that("A band crossed with held values labels only the part asked for.", {
  model <- lm(mpg ~ wt * qsec + hp + drat, mtcars)
  on <- function(label) sort(labels_of(scatter_3d(model, n = 5, x = ~wt, y = ~qsec, band = "hp",
                                                  predict_vars = list(drat = c(3, 4)), label = label)))
  expect_equal(on("predict_vars"), c("drat: 3", "drat: 4"))
  expect_equal(on("band"), c("hp: 335", "hp: 335", "hp: 52", "hp: 52"))
  expect_equal(on(TRUE), c("drat: 3; hp: 335", "drat: 3; hp: 52", "drat: 4; hp: 335", "drat: 4; hp: 52"))
})

test_that("A slice through a band is labelled at the end of its top edge.", {
  plot <- band(label = "slice")
  for (label in traces_of(plot, "scatter3d", "text")) {
    ends <- vapply(Filter(function(t) t$y[1] == label$y, slice_lines(plot)), function(t) t$z[t$x == label$x], 0)
    expect_length(ends, 2)
    expect_equal(label$z, max(ends))
  }
})

test_that("A slice through an interval is labelled at the end of its prediction line.", {
  lines <- slice_lines(both_axes_plot)
  labels <- traces_of(both_axes_plot, "scatter3d", "text")
  expect_length(labels, 3)
  for (label in labels) {
    at_end <- vapply(lines, function(t) any(t$x == label$x & t$y == label$y & t$z == label$z), NA)
    expect_equal(sum(at_end), 1)
  }
})

test_that("A slice is a shade of its surface, or the colour it is given.", {
  ink <- function(widget) vapply(slice_lines(widget), function(t) t$line$color, "")
  fill <- function(widget) vapply(slice_sheets(widget), function(t) t$colorscale[[1]][[2]], "")
  text <- function(widget) vapply(traces_of(widget, "scatter3d", "text"), function(t) t$textfont$color, "")
  expect_equal(fill(band()), rep("#87CEEB", 2))
  expect_equal(unique(ink(band(label = "slice"))), unique(text(band(label = "slice"))))
  expect_false(unique(ink(band())) == "#87CEEB")

  levels <- scatter_3d(geared, n = 5, color = ~am, interval = "confidence", slice = list(hp = 110))
  points <- vapply(traces_of(levels, "scatter3d", "markers"), function(t) t$marker$color, "")
  expect_equal(fill(levels), points)

  lines <- function(...) scatter_3d(few, n = 5, x = ~wt, y = ~cyl, slice = list(cyl = c(4, 6, 8)), label = "slice", ...)
  expect_length(unique(ink(lines(slice_color = TRUE))), 3)
  expect_equal(ink(lines(slice_color = c("red", "orange", "blue"))), c("#FF0000", "#FFA500", "#0000FF"))
  expect_setequal(text(lines(slice_color = c("red", "orange", "blue"))), c("#FF0000", "#FFA500", "#0000FF"))
  expect_equal(ink(lines(slice_color = "red")), rep("#FF0000", 3))
  expect_equal(plot_seen(lines(slice_color = FALSE)), plot_seen(lines()))
})

test_that("A coloured slice's shadow on the floor is its own colour.", {
  plot <- scatter_3d(few, n = 5, x = ~wt, y = ~cyl, interval = "confidence", slice = list(cyl = c(4, 8)),
                     slice_color = c("red", "blue"), shadow = "slice", shadow_on = cyl ~ wt)
  expect_equal(vapply(shadows_of(plot), function(t) t$line$color, ""), c("#FF0000", "#0000FF"))
})

test_that("British and plural spellings mean the same as the American singular.", {
  base <- list(three, n = 5, x = ~wt, y = ~qsec)
  plot <- function(args) plot_seen(suppressMessages(do.call(scatter_3d, utils::modifyList(base, args))))
  slice <- list(slice = list(qsec = 18))
  cases <- list(
    color = list(color = ~factor(cyl)), colors = list(colors = c("red", "blue")),
    predict_vars = list(predict_vars = list(hp = 110)), interval = list(interval = "confidence"),
    band = list(band = "hp"), slice = slice, slice_color = c(slice, slice_color = "red"),
    surface = list(surface = FALSE), residuals = list(residuals = TRUE), shadow = list(shadow = TRUE),
    label = c(slice, label = "slice"), full_range = list(color = ~factor(cyl), full_range = TRUE)
  )
  # Residuals need every predictor on an axis
  models <- list(residuals = lm(mpg ~ wt + qsec, mtcars))
  expect_setequal(names(cases), unique(Applr:::SURFACE_ARG_ALIASES))
  for (alias in names(Applr:::SURFACE_ARG_ALIASES)) {
    arg <- Applr:::SURFACE_ARG_ALIASES[[alias]]
    base[[1]] <- models[[arg]] %||% three
    same <- cases[[arg]]
    names(same)[names(same) == arg] <- alias
    expect_equal(plot(same), plot(cases[[arg]]), label = alias)
    expect_false(isTRUE(all.equal(plot(cases[[arg]]), plot(list()))), label = paste(arg, "changing nothing"))
  }
  parts <- function(value) plot(c(slice, shadow = value))
  expect_equal(parts("slices"), parts("slice"))
  expect_equal(parts("surfaces"), parts("surface"))
  expect_equal(parts("points"), parts("point"))
  expect_equal(plot(list(band = "hp", label = "bands")), plot(list(band = "hp", label = "band")))
})

test_that("A misspelt spelling still gets the usual help, and autoplot() takes the same spellings.", {
  expect_error(scatter_3d(three, colour = cyl), "`color` must be a formula")
  auto <- function(...) plot_seen(suppressMessages(autoplot(three, type = "3d", summary = FALSE, n = 5, ...)))
  expect_equal(auto(aes(colour = factor(am)), colour = ~factor(cyl)), auto(color = ~factor(cyl)))
  expect_equal(auto(intervals = "confidence"), auto(interval = "confidence"))
})
