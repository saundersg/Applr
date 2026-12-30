# CASE: look_labels
# The labels geom_slice_text() puts on the lines: what they say and where they sit.

pdf(NULL, width = 8, height = 6)
set.seed(123)
d <- data.frame(x = runif(80, -10, 10), x2 = runif(80, 0, 4),
                g = factor(sample(c("A", "B"), 80, replace = TRUE)))
d$y <- d$x * ifelse(d$g == "A", 0.5, 2) + ifelse(d$g == "A", 5, -5) + 4 * d$x2 + rnorm(80)
model <- lm(y ~ x * g + x2, data = d)
plain <- ggplot(d, aes(x, y)) + geom_point(alpha = 0.5)
coloured <- ggplot(d, aes(x, y, colour = g)) + geom_point(alpha = 0.5)
crossed <- plain + geom_slice(model, predict_vars = list(x2 = c(0, 4), g = c("A", "B")))
two_lines <- plain + geom_slice(model, predict_vars = list(x2 = c(0, 4)))

default <- crossed + geom_slice_text()
value_style <- crossed + geom_slice_text(style = "value")
legend_style <- crossed + geom_slice_text(style = "legend")
group_names <- coloured + geom_slice(model) + geom_slice_text()
colour_by_group <- coloured + geom_slice(model, predict_vars = list(x2 = c(0, 4))) + geom_slice_text()
facets <- plain + geom_slice(model, predict_vars = list(x2 = c(0, 4))) + facet_wrap(~g) + geom_slice_text()
left_offset <- two_lines + geom_slice_text(location = "left", offset = 15, color = "black")
manual_hjust <- two_lines + geom_slice_text(hjust = 0.5, vjust = -0.5)
no_expand <- two_lines + geom_slice_text(expand = FALSE)
dev.off()

covers("geom_slice_text.label-predict-vars", "geom_slice_text.label-group",
       "geom_slice_text.style", "geom_slice_text.colour-follows-line",
       "geom_slice_text.legend-key-colour", "geom_slice_text.legend-headroom",
       "geom_slice_text.offset-points", "geom_slice_text.expand-fits-labels",
       "geom_slice_text.label-per-line", "geom_slice_text.location",
       "geom_slice_text.one-layer-per-slice", "geom_slice_text.expand-keeps-scale",
       "geom_slice_text.date-or-log-axis", "geom_slice_text.facets")

judged_output("default", default,
              title = "Default labels",
              checks = "Each line is labelled at its right end with the values you chose for it, and the plot widens to fit.")
judged_output("value_style", value_style,
              title = "Value-only labels",
              checks = "With style = \"value\", labels leave out the variable names.")
judged_output("legend_style", legend_style,
              title = "Labels with key",
              checks = "With style = \"legend\", a key names the variables once, clear of the labels.")
judged_output("group_names", group_names,
              title = "Labels by group",
              checks = "When only colour tells the lines apart, labels name the group.")
judged_output("colour_by_group", colour_by_group,
              title = "Labels in colour",
              checks = "When predict_vars sets values, labels show those values instead of the group, in their line's colour.")
judged_output("facets", facets,
              title = "Labels in facets",
              checks = "In a faceted plot, every panel has its own labels.")
judged_output("left_offset", left_offset,
              title = "Left offset labels",
              checks = "Labels can go at the left end, further from the line, and in a colour of your own.")
judged_output("manual_hjust", manual_hjust,
              title = "Manual label placement",
              checks = "Setting hjust and vjust places the labels yourself.")
judged_output("no_expand", no_expand,
              title = "Labels without expanding",
              checks = "With expand = FALSE, the plot isn't widened, so labels run off the edge.")

labels_in <- function(p) sort(slice_text_data(p)$label)
key_of <- function(p) {
  Filter(function(l) inherits(l$geom, "GeomText") && !inherits(l$geom, "GeomSliceText"), p$layers)[[1]]$aes_params
}

test_that("Labels list your values in the order you gave the variables, to 4 significant figures.", {
  crossed <- plain + geom_slice(model, predict_vars = list(x2 = c(0, 2.123456), g = c("A", "B")))
  expect_equal(labels_in(crossed + geom_slice_text()),
               c("x2: 0; g: A", "x2: 0; g: B", "x2: 2.123; g: A", "x2: 2.123; g: B"))
  expect_equal(labels_in(crossed + geom_slice_text(style = "value")), c("0; A", "0; B", "2.123; A", "2.123; B"))
  expect_equal(labels_in(crossed + geom_slice_text(style = "legend")), c("0; A", "0; B", "2.123; A", "2.123; B"))
  expect_equal(key_of(crossed + geom_slice_text(style = "legend"))$label, "labels: x2; g")
})

test_that("Labels name the group only when you chose no values, not even a single one.", {
  expect_equal(labels_in(group_names), c("g: A", "g: B"))
  one_value <- coloured + geom_slice(model, predict_vars = list(x2 = 2)) + geom_slice_text()
  expect_equal(labels_in(one_value), c("x2: 2", "x2: 2"))
  expect_equal(labels_in(colour_by_group), c("x2: 0", "x2: 0", "x2: 4", "x2: 4"))
})

test_that("Labels take their line's colour, and so does the key when every line shares one.", {
  t <- slice_text_data(colour_by_group)
  expect_equal(sort(unique(t$colour)), sort(unique(slice_data(colour_by_group)$colour)))
  green <- plain + geom_slice(model, predict_vars = list(x2 = c(0, 4)), colour = "darkgreen") +
    geom_slice_text(style = "legend")
  expect_equal(unname(key_of(green)$colour), "darkgreen")
})

iris_model <- lm(Sepal.Length ~ Sepal.Width + Petal.Length, data = iris)
base <- ggplot(iris, aes(Petal.Length, Sepal.Length))
three <- function(...) suppressMessages(
  base + geom_slice(iris_model, predict_vars = list(Sepal.Width = c(2, 3, 4))) + geom_slice_text(...))

test_that("Each line gets one label, exactly at its right end.", {
  p <- three()
  t <- slice_text_data(p)
  d <- slice_data(p)
  expect_equal(nrow(t), 3)
  for (w in c(2, 3, 4)) {
    label <- t[t$label == paste0("Sepal.Width: ", w), ]
    expect_equal(label$x, max(iris$Petal.Length))
    expect_equal(label$y, expected_line(iris_model, list(Petal.Length = label$x), list(Sepal.Width = w)))
    expect_equal(label$hjust, 0)
  }
})

test_that("With location = \"left\", labels sit just before the left end.", {
  t <- slice_text_data(three(location = "left"))
  expect_equal(unique(t$x), min(iris$Petal.Length))
  expect_equal(unique(t$hjust), 1)
})

test_that("Two geom_slice() layers of the same model are labelled together.", {
  p <- suppressMessages(base +
    geom_slice(iris_model, predict_vars = list(Sepal.Width = 2)) +
    geom_slice(iris_model, predict_vars = list(Sepal.Width = 4), colour = "red") +
    geom_slice_text())
  t <- slice_text_data(p)
  expect_equal(sort(t$label), c("Sepal.Width: 2", "Sepal.Width: 4"))
  expect_equal(t$colour[t$label == "Sepal.Width: 4"], "red")
})

test_that("Widening the plot keeps your x-axis settings and prints no message about replacing them.", {
  p <- base + geom_slice(iris_model, predict_vars = list(Sepal.Width = c(2, 4))) +
    scale_x_continuous("Petal length", limits = c(0, 8), breaks = c(0, 4, 8),
                                expand = expansion(mult = c(0.2, 0.05)))
  msgs <- character()
  p <- withCallingHandlers(p + geom_slice_text(),
                           message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") })
  expect_false(any(grepl("already present", msgs)))
  sc <- p$scales$get_scales("x")
  expect_equal(sc$name, "Petal length")
  expect_equal(sc$limits, c(0, 8))
  expect_equal(sc$breaks, c(0, 4, 8))
  expect_equal(sc$expand[1], 0.2)
  expect_gt(sc$expand[3], 0.05)
  expect_equal(geom_slice_text(expand = FALSE)$expand, FALSE)
  untouched <- suppressMessages(base + geom_slice(iris_model) + geom_slice_text(expand = FALSE))
  expect_null(untouched$scales$get_scales("x"))
})

test_that("A log x-axis stays a log axis.", {
  m <- lm(mpg ~ disp + hp, mtcars)
  p <- suppressMessages(ggplot(mtcars, aes(disp, mpg)) + scale_x_log10() +
                          geom_slice(m, predict_vars = list(hp = c(100, 200))) + geom_slice_text())
  expect_equal(p$scales$get_scales("x")$get_transformation()$name, "log-10")
})
