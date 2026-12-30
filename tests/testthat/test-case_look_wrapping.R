# CASE: look_wrapping
# GROUP: geom_slice_subtitle() and geom_slice_caption()
# How geom_slice_subtitle() and geom_slice_caption() fit a long equation to the
# plot. The blank space on the right of a plot is a margin that narrows it.

pdf(NULL, width = 8, height = 6)
model <- lm(Sepal.Length ~ Sepal.Width * Species + Petal.Length, data = iris)
iris_plot <- ggplot(iris, aes(Petal.Length, Sepal.Length, colour = Species)) +
  geom_point() + geom_slice(model)

full_indent <- iris_plot + geom_slice_subtitle()
short_indent <- iris_plot + theme(plot.margin = margin(5, 200, 5, 5)) + geom_slice_subtitle()
full_flush <- iris_plot + theme(plot.margin = margin(5, 240, 5, 5)) + geom_slice_subtitle()
short_flush <- iris_plot + theme(plot.margin = margin(5, 280, 5, 5)) + geom_slice_subtitle()
too_narrow <- iris_plot + theme(plot.margin = margin(5, 325, 5, 5)) + geom_slice_subtitle()
caption <- iris_plot + geom_slice_caption()
short_caption <- iris_plot + theme(plot.margin = margin(5, 320, 5, 5)) + geom_slice_caption()
narrow_caption <- iris_plot + theme(plot.margin = margin(5, 350, 5, 5)) + geom_slice_caption()
dev.off()

judged_output("full_indent", full_indent,
              title = "Wrapped with indent",
              checks = "When the equation is too long for one line, it wraps with each + or - under the start of the right-hand side.")
judged_output("short_indent", short_indent,
              title = "Short names, indented",
              checks = "When full names no longer fit with that indent, factor terms shorten: (Species=\"virginica\") becomes [virginica].")
judged_output("full_flush", full_flush,
              title = "Full names, flush left",
              checks = "When short names don't fit with the indent either, the indent goes and full names return.")
judged_output("short_flush", short_flush,
              title = "Short names, flush left",
              checks = "When full names don't fit even without the indent, short names return.")
judged_output("too_narrow", too_narrow,
              title = "Nothing fits",
              checks = "When nothing fits, full names stay, without the indent, and long lines run past the panel.")
judged_output("caption", caption,
              title = "Wrapped caption",
              checks = "A caption wraps the same way, but right-aligned and never indented.")
judged_output("short_caption", short_caption,
              title = "Caption with short names",
              checks = "When full names no longer fit a caption, factor terms shorten, as in a subtitle.")
judged_output("narrow_caption", narrow_caption,
              title = "Caption on a very narrow plot",
              checks = "When nothing fits a caption, full names stay, and long lines run past the left edge, where they can be cut off.")

lines_at <- function(..., plot = iris_plot) {
  added <- suppressWarnings(suppressMessages(plot + geom_slice_subtitle(...)))
  strsplit(subtitle_of(added), "\n", fixed = TRUE)[[1]]
}
# An indent is ordinary spaces only: pdf() can't draw narrower ones (pad_run()).
blank <- "^ +"

test_that("Every line fits its space on PDF plots 4 to 12 inches wide (PNGs can run slightly over: a known issue).", {
  # KNOWN ISSUE (for_devs/known_issues.Rmd): a Windows png() draws text wider
  # than wrapping measures it, so a line can run slightly past its space there.
  spare <- function(width, element, add) {
    grDevices::pdf(NULL, width = width, height = 5)
    on.exit(grDevices::dev.off())
    g <- ggplotGrob(suppressMessages(iris_plot + add()))
    inches <- function(u) grid::convertWidth(u, "in", valueOnly = TRUE)
    # Both sit in the panel's column, the only one without a fixed width
    fixed <- g$widths[grid::unitType(g$widths) != "null"]
    text <- g$grobs[[which(g$layout$name == element)]]
    width - inches(sum(fixed)) - inches(grid::grobWidth(text))
  }
  for (width in 4:12) {
    expect_gte(spare(width, "subtitle", geom_slice_subtitle), -1e-6)
    expect_gte(spare(width, "caption", geom_slice_caption), -1e-6)
  }
})

test_that("As the space shrinks, the layouts come in the order of the plots.", {
  layout <- vapply(seq(16, 1, by = -0.1), function(width) {
    lines <- lines_at(wrap = width)
    equation <- lines[seq_len(grep("^held at", lines) - 1)]
    if (length(equation) == 1) return("one line")
    paste(if (any(grepl("[", equation, fixed = TRUE))) "short" else "full",
          if (grepl(blank, equation[2])) "indented" else "flush")
  }, "")
  expect_equal(rle(layout)$values,
               c("one line", "full indented", "short indented", "full flush", "short flush", "full flush"))
})

test_that("Lines break only between terms, and nothing is lost or reordered.", {
  for (width in c(10, 6, 4.5, 3.2, 1)) {
    lines <- lines_at(wrap = width, style = "prettier")
    equation <- lines[seq_len(grep("^held at", lines) - 1)]
    expect_gt(length(equation), 1)
    expect_equal(paste(sub(blank, "", equation), collapse = " "), lm_equation(model))
    expect_false(any(grepl("[+-]$", equation)))
  }
})

test_that("Text added with prepend doesn't move the indent away from the right-hand side.", {
  inches <- function(s) with_measuring_device(annotation_width(s, annotation_style(iris_plot, "subtitle")$gp))
  for (prepend in c("", "Fitted: ")) {
    lines <- lines_at(wrap = 6, prepend = prepend)
    expect_match(lines[1], paste0("^", prepend, "Sepal.Length = "))
    indent <- regmatches(lines[2], regexpr(blank, lines[2]))
    expect_equal(inches(indent), inches(paste0(prepend, "Sepal.Length = ")), tolerance = 0.03)
  }
})

test_that("A font that R's pdf() doesn't know still wraps with an indent, instead of stopping with an error.", {
  # KNOWN ISSUE (for_devs/known_issues.Rmd): the indent is the wrong width for
  # such a font, and R warns about the font once per measurement.
  styled <- iris_plot + theme(text = element_text(family = "not a pdf font"))
  subtitle <- suppressWarnings(suppressMessages(styled + geom_slice_subtitle(wrap = 6)))$labels$subtitle
  expect_match(strsplit(subtitle, "\n", fixed = TRUE)[[1]][2], blank)
})

test_that("A style you name yourself is kept however narrow the plot, with no message about shortening.", {
  r <- conditions_of(function() iris_plot + geom_slice_subtitle(wrap = 3.5, style = "prettier"))
  expect_false(any(grepl("shortened", r$messages)))
  subtitle <- subtitle_of(r$value$plot)
  expect_false(grepl("[", subtitle, fixed = TRUE))
  expect_match(subtitle, '(Species="virginica")', fixed = TRUE)
})

test_that("A wrapped caption has no indent on any line.", {
  text <- suppressMessages(iris_plot + geom_slice_caption(wrap = 5))$labels$caption
  lines <- strsplit(text, "\n", fixed = TRUE)[[1]]
  expect_gt(length(lines), 2)
  expect_false(any(grepl(blank, lines)))
})

test_that("A warning says so when nothing fits, and only then.", {
  add <- function(...) suppressMessages(iris_plot + geom_slice_caption(...))
  expect_no_warning(add(wrap = 5))    # full names fit
  expect_no_warning(add(wrap = 2.2))  # only short names fit
  expect_warning(add(wrap = 1), "cannot fit its caption")
  expect_no_warning(add(wrap = FALSE))
})

test_that("Names never shorten when two factors would end up with the same label.", {
  d <- data.frame(x = rep(1:6, 2), a = factor(rep(c("Low", "High"), 6), levels = c("Low", "High")),
                  b = factor(rep(c("Mid", "Mid", "High"), 4), levels = c("Mid", "High")),
                  y = c(2, 5, 4, 8, 6, 9, 3, 6, 5, 9, 7, 11))
  shared_level <- ggplot(d, aes(x, y)) + geom_slice(lm(y ~ x + a + b, data = d))
  for (width in c(3, 2, 1.5, 1)) {
    expect_false(any(grepl("[High]", lines_at(wrap = width, plot = shared_level), fixed = TRUE)))
  }
})

test_that("wrap = FALSE leaves each item on one line.", {
  expect_equal(lines_at(wrap = FALSE), c(lm_equation(model), "held at: Sepal.Width = 3.057"))
})

test_that("Known issue: a single held value can split from its name on a very narrow plot.", {
  # KNOWN ISSUE (for_devs/known_issues.Rmd): with one held value the line is
  # broken at any space. When this fails, the pair stays together.
  expect_equal(tail(lines_at(wrap = 1), 2), c("held at: Sepal.Width", "= 3.057"))
})
