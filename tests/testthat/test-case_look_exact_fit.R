# CASE: look_exact_fit
# Precision you can check by eye, once per plot type. The data is made up so each
# model fits it perfectly, and every predictor is visible, so nothing is held and
# any gap between a point and its line is Applr's mistake.

pdf(NULL, width = 8, height = 6)

set.seed(1)
garden <- expand.grid(plant = 1:12, light = c("shade", "sun"), crop = c("bean", "corn", "oats"),
                      soil = c("sand", "loam", "clay"), dose = c(1, 2, 4, 5))
garden$water <- runif(nrow(garden), 1, 4)
garden$weeks <- (garden$plant * 0.8 + runif(nrow(garden), -0.3, 0.3)) / garden$water
garden$yield <- with(garden, {
  wet <- water * weeks - 5
  start <- c(bean = 10, corn = 14, oats = 18)[crop] + ifelse(light == "sun", 1.8, 0)
  slope <- c(sand = -0.3, loam = 0, clay = 0.3)[soil] * c(bean = 1, corn = 0.4, oats = 1.2)[crop]
  bend <- (dose - 3) * c(bean = 0.05, corn = -0.04, oats = 0.04)[crop] * ifelse(light == "sun", 1, 0.4)
  (start + slope * wet + bend * wet^2)^2
})
garden_model <- lm(sqrt(yield) ~ (I(water * weeks) + I((water * weeks)^2)) * dose * soil * crop * light,
                   data = garden)
geom_slice_plot <- ggplot(garden, aes(water * weeks, yield, colour = crop, linetype = light)) +
  geom_slice(garden_model, linewidth = 0.5) + geom_point(size = 0.7) +
  facet_grid(soil ~ dose, labeller = label_both)

tide <- expand.grid(reading = 1:14, moon = c("new", "full"), coast = c("north", "east", "south"),
                    depth = c(1, 2, 5))
tide$hour <- runif(nrow(tide), 0, 10)
tide$level <- with(tide, 10 + c(north = 0, east = 9, south = 18)[coast] +
  c(north = 1, east = 2.5, south = -2)[coast] * sin(hour) + 0.2 * depth * hour +
  ifelse(moon == "full", -0.06, 0.06) * hour^2)
tide_model <- lm(level ~ sin(hour) * coast + hour:depth + I(hour^2):moon, data = tide)
autoplot_plot <- autoplot(tide_model, aes(linetype = moon), interval = "none", summary = FALSE)

wave <- data.frame(a = runif(45, 0, 2), b = runif(45, 0, 2))
wave$c <- seq(1, 14, length.out = 45) - wave$a * wave$b
wave$y <- with(wave, exp(1 + 0.6 * sin(a * b + c) + 0.004 * (a * b + c)^2))
wave_model <- lm(log(y) ~ sin(a * b + c) + I((a * b + c)^2), data = wave)

bed <- subset(garden, dose == 5)
bed_model <- lm(sqrt(yield) ~ (I(water * weeks) + I((water * weeks)^2)) * soil * crop * light, data = bed)

hill <- data.frame(east = runif(150, 0, 9), north = runif(150, 0, 4))
hill$height <- with(hill, 20 + 3 * sin(east) * north - 1.5 * (north - 2)^2 + 0.15 * east^2)
hill_model <- lm(height ~ sin(east) * north + I(north^2) + I(east^2), data = hill)
scatter_3d_plot <- scatter_3d(hill_model, n = 40)
dev.off()

covers("shared.composite-x.exact-fit", "shared.slicing.two-aesthetics", "shared.slicing.numeric-facet",
       "shared.slicing.facets-look")

judged_output("geom_slice", geom_slice_plot,
              title = "Exact geom_slice()",
              checks = "In geom_slice(), all 72 lines go through their own points, though slope and curve change with colour, linetype and both facets, and the x-axis multiplies two predictors.")
judged_output("autoplot", autoplot_plot,
              title = "Exact autoplot()",
              checks = "In autoplot(), each wave goes through its own points and stays smooth between them, in every colour, linetype and panel.")
judged_output("slice_2d", function() slice_2d(wave_model, x_axis = "a * b + c"), type = "base_graphics",
              title = "Exact slice_2d()",
              checks = "In slice_2d(), one line follows every point through a wave, with three predictors combined on the x-axis and a log(y) model drawn in y.")
judged_output("add_slice_2d", function() {
  colours <- c(bean = "firebrick", corn = "forestgreen", oats = "royalblue")
  par(mfrow = c(1, 3))
  for (s in levels(bed$soil)) {
    plot(bed$water * bed$weeks, bed$yield, type = "n", main = s, xlab = "water * weeks", ylab = "yield",
         ylim = c(0, 600))
    points(yield ~ I(water * weeks), data = bed, subset = soil == s,
           col = colours[crop], pch = ifelse(light == "sun", 1, 19))
    for (k in names(colours)) {
      add_slice_2d(bed_model, "water * weeks", soil = s, crop = k, light = "shade", col = colours[[k]])
      add_slice_2d(bed_model, "water * weeks", soil = s, crop = k, light = "sun", col = colours[[k]], lty = 2)
    }
  }
  legend("topleft", c(names(colours), "shade", "sun"), col = c(colours, "black", "black"),
         lty = c(1, 1, 1, 1, 2), pch = c(NA, NA, NA, 19, 1), bty = "n")
}, type = "base_graphics",
              title = "Exact add_slice_2d()",
              checks = "In add_slice_2d(), each added line goes through the points of its own colour and symbol, in every panel.")
judged_output("scatter_3d", scatter_3d_plot, states = list(
  default = list(eye = list(x = 1.5, y = 1.5, z = 1.2)),
  front = list(eye = list(x = 0, y = -2.5, z = 0.3)),
  side = list(eye = list(x = 2.5, y = 0, z = 0.3))
),
              title = "Exact scatter_3d()",
              checks = "In scatter_3d(), the surface cuts through the middle of every point, though it ripples one way, arches the other and twists.")

# Both layers of a plot, in the same order, so row i of one belongs with row i of the other.
in_order <- function(d) d[order(d$PANEL, d$group, d$x), ]

test_that("In geom_slice(), every point is exactly on the line of its own panel, colour and linetype.", {
  line <- in_order(slice_data(geom_slice_plot))
  points <- in_order(layer_data(geom_slice_plot, 2))
  expect_equal(nrow(unique(line[c("PANEL", "colour", "linetype")])), 72)
  expect_equal(line$x, points$x)
  expect_equal(line$y, points$y)
})

test_that("In autoplot(), every point is on the line of its own panel, colour and linetype.", {
  line <- slice_data(autoplot_plot)
  points <- layer_data(autoplot_plot, 1)
  expect_equal(nrow(unique(line[c("PANEL", "colour", "linetype")])), 18)
  for (own in split(points, list(points$PANEL, points$group))) {
    l <- line[line$PANEL == own$PANEL[1] & line$group == own$group[1], ]
    expect_equal(spline(l$x, l$y, xout = own$x)$y, own$y, tolerance = 1e-4)
  }
})

test_that("In slice_2d() and add_slice_2d(), every point is exactly on its own line.", {
  line <- prepare_slice_data(wave_model, "a * b + c", 100, TRUE, "none", list())$line
  expect_equal(line$fit, wave$y)
  sorted <- bed[order(bed$water * bed$weeks), ]
  for (own in split(seq_len(nrow(sorted)), sorted[c("soil", "crop", "light")])) {
    held <- lapply(sorted[own[1], c("soil", "crop", "light")], as.character)
    line <- prepare_slice_data(bed_model, "water * weeks", 100, TRUE, "none", held)$line
    expect_equal(line$fit[own], sorted$yield[own])
  }
})

test_that("In scatter_3d(), every point is on the surface.", {
  traces <- plotly::plotly_build(scatter_3d_plot)$x$data
  s <- Filter(function(t) identical(t$type, "surface"), traces)[[1]]
  surface_at <- function(east, north) {
    along_north <- apply(s$z, 1, function(row) spline(s$x, row, xout = east)$y)
    spline(s$y, along_north, xout = north)$y
  }
  expect_equal(mapply(surface_at, hill$east, hill$north), hill$height, tolerance = 1e-3)
})
