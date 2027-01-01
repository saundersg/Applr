# CASE: look_slice_2d_groups
# GROUP: slice_2d() and add_slice_2d()
# How slice_2d() shows several lines: groups get colors, held values get labels
# at the line ends, as with geom_slice() and geom_slice_text().

logged <- lm(log(mpg) ~ disp + hp, data = mtcars)
by_drive <- lm(hwy ~ displ * drv + cyl, data = mpg)
by_weight <- lm(mpg ~ hp + wt + am, data = mtcars)

judged_output("several_values", function() slice_2d(logged, x_axis = "disp", hp = c(75, 150, 300)),
              type = "base_graphics",
              title = "Several held values",
              checks = "Giving a predictor several values draws one line for each. They look alike, and a label at the end of each line gives its value, with just enough room for it.")
judged_output("predict_vars", function() {
  slice_2d(by_weight, x_axis = "hp", predict_vars = list(wt = c(2, 4), am = c(0, 1)))
}, type = "base_graphics",
              title = "Two predictors held",
              checks = "predict_vars holds predictors as it does in geom_slice(). Two predictors with two values each give four lines, and each label names both of its line's values.")
judged_output("groups", function() {
  slice_2d(by_drive, x_axis = "displ", color = "drv", cyl = c(4, 8))
}, type = "base_graphics",
              title = "Groups and held values",
              checks = "Naming a predictor in color gives each group its own line, color and matching points, and lines stop where their group's points do. Each line is labeled with its held value.")
judged_output("band", function() {
  slice_2d(by_drive, x_axis = "displ", color = "drv", band = "cyl", cyl = c(5, 7))
}, type = "base_graphics",
              title = "Bands per group",
              checks = "A band is two edge lines with shading between, one band per group in the group's color, and each edge is labeled with the value that made it.")

test_that("You can give each line its own style, or each group its own color.", {
  styles <- function(..., color = NULL) suppressMessages(
    prepare_slice_data(by_drive, "displ", 10, TRUE, "none", list(cyl = c(4, 8), drv = "f", ...), color = color))$styles$lines
  drawn <- styles(col = c("blue", "red"), lty = 2)
  expect_equal(drawn, list(list(col = "blue", lty = 2, lwd = 2), list(col = "red", lty = 2, lwd = 2)))
  grouped <- suppressMessages(prepare_slice_data(by_drive, "displ", 10, TRUE, "none",
                                                 list(cyl = 6, col = c("red", "green", "blue")), color = "drv"))
  expect_equal(vapply(grouped$styles$lines, `[[`, "", "col"), c("red", "green", "blue"))
  # `color` takes a color too, as it does in geom_slice()
  expect_equal(styles(color = "red"), styles(col = "red"))
})

test_that("Lines look alike unless you style them or group them, as in geom_slice().", {
  lines <- prepare_slice_data(by_weight, "hp", 10, TRUE, "none", list(wt = c(2, 4), am = c(0, 1)))$styles$lines
  expect_length(lines, 4)
  expect_equal(unique(lines), list(list(col = "skyblue", lwd = 2)))
})

test_that("`col` groups by a predictor just as `color` does.", {
  by <- function(...) prepare_slice_data(by_drive, "displ", 10, TRUE, "none", ...)
  expect_equal(by(list(cyl = 6, col = "drv")), by(list(cyl = 6), color = "drv"))
})

test_that("Each label has its line's own values, at the line's right end.", {
  labels <- prepare_slice_data(by_weight, "hp", 10, TRUE, "none", list(wt = c(2, 4), am = c(0, 1)))$labels
  expect_equal(labels$text, c("wt: 2; am: 0", "wt: 4; am: 0", "wt: 2; am: 1", "wt: 4; am: 1"))
  expect_equal(labels$x, rep(max(mtcars$hp), 4))
  expect_equal(labels$y, expected_line(by_weight, list(hp = labels$x, wt = c(2, 4, 2, 4), am = c(0, 0, 1, 1))))
  # A band's edges, per group, each at the end of its group's data
  labels <- prepare_slice_data(by_drive, "displ", 10, TRUE, "none", list(cyl = c(7, 5)), color = "drv", band = "cyl")$labels
  ends <- as.vector(tapply(mpg$displ, mpg$drv, max))
  expect_equal(labels$text, rep(c("cyl: 5", "cyl: 7"), 3))
  expect_equal(labels$y, expected_line(by_drive, list(displ = rep(ends, each = 2), drv = rep(c("4", "f", "r"), each = 2),
                                                      cyl = rep(c(5, 7), 3))))
  expect_null(prepare_slice_data(by_drive, "displ", 10, TRUE, "none", list(cyl = 6), color = "drv")$labels)
})

test_that("The x-axis makes room for the labels and no more, on plain and log axes.", {
  for (log in c("", "x")) {
    grDevices::pdf(NULL, width = 7, height = 5)
    suppressMessages(slice_2d(logged, x_axis = "disp", hp = c(75, 300), log = log))
    usr <- graphics::par("usr")[1:2]
    end <- if (log == "x") log10(max(mtcars$disp)) else max(mtcars$disp)
    room <- (usr[2] - end) / diff(usr) * graphics::par("pin")[1] * 72
    text <- graphics::strwidth("hp: 300", units = "inches", cex = SLICE_LABEL_CEX) * 72
    spare <- room - text - SLICE_LABEL_GAP
    grDevices::dev.off()
    expect_gt(spare, 0)
    expect_lt(spare, 10)
  }
  # Without labels, or with limits of your own, the axis is left alone
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  suppressMessages(slice_2d(logged, x_axis = "disp", hp = c(75, 300), labels = FALSE))
  expect_equal(open_plot_xlim(), range(mtcars$disp))
  suppressMessages(slice_2d(logged, x_axis = "disp", hp = c(75, 300), xlim = c(0, 500)))
  expect_equal(open_plot_xlim(), c(0, 500))
})
