# CASE: look_subtitles
# What geom_slice_subtitle() says about the slice, given the plot and its
# arguments.

pdf(NULL, width = 8, height = 6)
model <- lm(hwy ~ displ + drv + cyl + year, data = mpg)
mpg_plot <- ggplot(mpg, aes(displ, hwy, colour = drv)) + geom_point()

default <- mpg_plot + geom_slice(model) + geom_slice_subtitle()
chosen_values <- mpg_plot + geom_slice(model, predict_vars = list(cyl = c(4, 8), year = 2008)) +
  geom_slice_subtitle()
band <- mpg_plot + geom_slice(model, band = "cyl", predict_vars = list(year = 1999)) +
  geom_slice_subtitle()
no_equation <- mpg_plot + geom_slice(model) + geom_slice_subtitle(model = FALSE)
prepend_append <- mpg_plot + geom_slice(model) +
  geom_slice_subtitle(prepend = "Fitted: ", append = " (mpg data)")
brackets <- mpg_plot + geom_slice(model) + geom_slice_subtitle(style = "brackets")
dev.off()

covers("geom_slice_subtitle.equation-line", "geom_slice_subtitle.held-line",
       "geom_slice_subtitle.band-line", "geom_slice_subtitle.prepend-append",
       "geom_slice_subtitle.dots-to-equation", "geom_slice_subtitle.skips-shown",
       "geom_slice_subtitle.nothing-to-say", "geom_slice_caption.same-text-in-caption")

judged_output("default", default,
              title = "Default subtitle",
              checks = "By default, the equation comes first, then the held values the plot doesn't show.")
judged_output("chosen_values", chosen_values,
              title = "Chosen held values",
              checks = "When you choose the held values, those are listed, with several values for one variable together.")
judged_output("band", band,
              title = "Band line",
              checks = "When a variable is drawn as a band, its range gets its own line instead of being listed as held.")
judged_output("no_equation", no_equation,
              title = "No equation",
              checks = "With model = FALSE, only the held values are left.")
judged_output("prepend_append", prepend_append,
              title = "Prepend and append",
              checks = "Text added with prepend goes before the first line, and with append after the last.")
judged_output("brackets", brackets,
              title = "Chosen equation style",
              checks = "With a style specified, the equation is written the way lm_equation() writes that style, even when the default would fit.")

lines_of <- function(p, what = "subtitle") strsplit(annotation_of(p, what), "\n", fixed = TRUE)[[1]]
held_in <- function(slice) lines_of(slice + geom_slice_subtitle(wrap = FALSE))[2]

test_that("The equation is exactly what lm_equation() writes, in the style asked for.", {
  sliced <- suppressMessages(mpg_plot + geom_slice(model))
  expect_equal(lines_of(sliced + geom_slice_subtitle(wrap = FALSE))[1], lm_equation(model))
  expect_equal(lines_of(sliced + geom_slice_subtitle(wrap = FALSE, style = "raw"))[1],
               lm_equation(model, style = "raw"))
})

test_that("Values nobody chose are the data's means to 4 significant figures, and text values are in quotes.", {
  expect_equal(held_in(mpg_plot + geom_slice(model)), "held at: cyl = 5.889; year = 2004")
  expect_equal(held_in(ggplot(mpg, aes(displ, hwy)) +
                         geom_slice(lm(hwy ~ displ + drv, mpg), predict_vars = list(drv = "r"))),
               'held at: drv = "r"')
})

test_that("Each line says exactly what was asked for: chosen values, the band's range, added text.", {
  expect_equal(tail(lines_of(chosen_values), 1), "held at: cyl = 4, 8; year = 2008")
  expect_equal(tail(lines_of(band), 2),
               c("held at: year = 1999", "projection band: cyl spanning from 4 to 8"))
  expect_equal(lines_of(no_equation), "held at: cyl = 5.889; year = 2004")
  expect_match(annotation_of(prepend_append), "^Fitted: hwy = .* \\(mpg data\\)$")
})

test_that("Anything the plot already shows is left out: on the x-axis, in the legend, in a facet strip or in a line label.", {
  # displ is on x and drv in the legend throughout
  expect_equal(held_in(mpg_plot + facet_wrap(~cyl) + geom_slice(model)), "held at: year = 2004")
  expect_equal(held_in(mpg_plot + geom_slice(model, predict_vars = list(year = c(1999, 2008))) + geom_slice_text()),
               "held at: cyl = 5.889")
})

test_that("With nothing held, the equation stands alone, and without the equation either, no subtitle is added.", {
  simple <- lm(mpg ~ wt, mtcars)
  p <- ggplot(mtcars, aes(wt, mpg)) + geom_slice(simple)
  expect_identical(annotation_of(p + geom_slice_subtitle(wrap = FALSE)), lm_equation(simple))
  expect_identical((p + geom_slice_subtitle(model = FALSE))$labels, p$labels)
})

test_that("A caption says exactly what the subtitle would.", {
  p <- mpg_plot + geom_slice(model)
  expect_identical(annotation_of(p + geom_slice_caption(wrap = FALSE), "caption"),
                   annotation_of(p + geom_slice_subtitle(wrap = FALSE)))
})
