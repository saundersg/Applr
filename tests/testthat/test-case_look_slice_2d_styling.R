# CASE: look_slice_2d_styling
# GROUP: slice_2d() and add_slice_2d()
# Base R's own ways of styling a plot, given to slice_2d() or set with par().

model <- lm(mpg ~ hp + wt, data = mtcars)

judged_output("plot_arguments", function() {
  slice_2d(model, x_axis = "hp", wt = c(2, 4), col = c("blue", "red"), lty = c(1, 2), lwd = 3,
           pch = 1, cex = 1.5, las = 1, bty = "l", main = "Mileage", xlab = "Horsepower",
           col.main = "darkgreen", ylim = c(0, 40))
}, type = "base_graphics",
              title = "plot() arguments",
              checks = "col, lty and lwd style the lines. Everything else styles the plot as in plot(): open points, upright axis numbers, no box, and your own title, label and limits.")
judged_output("par_settings", function() {
  old <- par(family = "serif", cex = 1.3, xaxs = "i", bg = "gray95", mar = c(4, 4, 3, 1))
  on.exit(par(old))
  slice_2d(model, x_axis = "hp", wt = c(2, 4))
}, type = "base_graphics",
              title = "par() settings",
              checks = "Settings made with par() apply: a serif font, bigger text, a gray background and no padding on the x-axis. The labels still fit.")
judged_output("reversed_axis", function() {
  slice_2d(model, x_axis = "hp", wt = c(2, 4), xlim = c(350, 0))
}, type = "base_graphics",
              title = "Reversed x-axis",
              checks = "With the x-axis reversed, each label sits to the left of its line's end, clear of the line.")

test_that("Styling the plot leaves the lines alone, and styling the lines leaves the points alone.", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  calls <- list()
  testthat::local_mocked_bindings(draw_slice_line = function(line, plot_args) {
    calls[[length(calls) + 1]] <<- plot_args
  }, .package = "Applr")
  slice_2d(model, x_axis = "hp", wt = 3, pch = 1, cex = 2, las = 1, axes = FALSE, type = "n")
  slice_2d(model, x_axis = "hp", wt = 3, col = "red", lty = 2, lwd = 4)
  expect_equal(calls, list(list(col = "skyblue", lwd = 2), list(col = "red", lty = 2, lwd = 4)))
})
