# CASE: num_companions
# GROUP: Several functions
# Adding geom_slice_text(), geom_slice_subtitle() or geom_slice_caption()
# touches no graphics device.

mpg <- ggplot2::mpg
model <- lm(hwy ~ displ * drv + cyl + year, data = mpg)
coloured <- ggplot2::ggplot(mpg, ggplot2::aes(displ, hwy, colour = drv))
quiet <- function(p) suppressMessages(p)

# Title: No device opened
test_that("adding companions opens no device and draws no page", {
  grDevices::graphics.off()
  quiet(coloured + geom_slice(model) + geom_slice_subtitle() + geom_slice_caption())
  expect_equal(grDevices::dev.cur(), c("null device" = 1L))
  quiet(coloured + geom_slice(model, predict_vars = list(cyl = c(4, 8))) + geom_slice_text())
  expect_equal(grDevices::dev.cur(), c("null device" = 1L))
  # With a device already open, nothing is drawn on it: its display list
  # stays empty. (svg() needs cairo, which not every platform has.)
  grDevices::pdf(NULL)
  grDevices::dev.control("enable")
  quiet(coloured + geom_slice(model, predict_vars = list(cyl = c(4, 8))) + geom_slice_text() +
          geom_slice_subtitle())
  expect_length(grDevices::recordPlot()[[1]], 0)
  grDevices::dev.off()
})
