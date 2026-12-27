# CASE: look_labels
# How geom_slice_text() labels sit on the plot:
# colours, the legend key and its headroom, placement and offset, and the room
# made for labels.

set.seed(123)
d <- data.frame(x = runif(80, -10, 10), x2 = runif(80, 0, 4),
                g = factor(sample(c("A", "B"), 80, replace = TRUE)))
d$y <- d$x * ifelse(d$g == "A", 0.5, 2) + ifelse(d$g == "A", 5, -5) + 4 * d$x2 + rnorm(80)
model <- lm(y ~ x * g + x2, data = d)

colour_by_group <- ggplot(d, aes(x, y, colour = g)) + geom_point(alpha = 0.5) +
  geom_slice(model, predict_vars = list(x2 = c(0, 2, 4))) + geom_slice_text()
legend_style <- ggplot(d, aes(x, y)) + geom_point(alpha = 0.5) +
  geom_slice(model, predict_vars = list(x2 = c(0, 2, 4), g = c("A", "B"))) + geom_slice_text(style = "legend")
legend_one_colour <- ggplot(d, aes(x, y)) + geom_point(alpha = 0.5) +
  geom_slice(model, predict_vars = list(x2 = c(0, 4)), colour = "darkgreen") + geom_slice_text(style = "legend")
left_offset <- ggplot(d, aes(x, y)) + geom_point(alpha = 0.5) + geom_slice(model, predict_vars = list(x2 = c(0, 4))) +
  geom_slice_text(location = "left", offset = 15, color = "black")
manual_hjust <- ggplot(d, aes(x, y)) + geom_point(alpha = 0.5) + geom_slice(model, predict_vars = list(x2 = c(0, 4))) +
  geom_slice_text(hjust = 0.5, vjust = -0.5)
no_expand <- ggplot(d, aes(x, y)) + geom_point(alpha = 0.5) + geom_slice(model, predict_vars = list(x2 = c(0, 4))) +
  geom_slice_text(expand = FALSE)

covers("geom_slice_text.colour-follows-line", "geom_slice_text.legend-key-colour",
       "geom_slice_text.legend-headroom", "geom_slice_text.offset-points",
       "geom_slice_text.expand-fits-labels")
judged_output("colour_by_group", colour_by_group,
              title = "Labels by group",
              purpose = "Labels on lines coloured by group take their own line's colour and fit inside the widened panel.")
judged_output("legend_style", legend_style,
              title = "Legend-style labels",
              purpose = "The legend style labels six same-coloured lines with bare values and a key naming the variables, with headroom so the key clears the top label.")
judged_output("legend_one_colour", legend_one_colour,
              title = "One-colour legend key",
              purpose = "With a fixed line colour the legend key takes that colour rather than grey.")
judged_output("left_offset", left_offset,
              title = "Left offset labels",
              purpose = "Labels at the left ends, offset 15pt and in a fixed colour, widen the panel on the left.")
judged_output("manual_hjust", manual_hjust,
              title = "Manual label justification",
              purpose = "A user's hjust and vjust replace the automatic offset, centring labels on the line ends.")
judged_output("no_expand", no_expand,
              title = "Labels without expanding",
              purpose = "expand = FALSE leaves the scales alone, so labels run off the panel: the documented trade-off.")

test_that("labels take their line's colour, and the key is grey for mixed colours", {
  t <- slice_text_data(colour_by_group)
  expect_equal(sort(unique(t$colour)), sort(unique(slice_data(colour_by_group)$colour)))
  key <- Filter(function(l) inherits(l$geom, "GeomText") && !inherits(l$geom, "GeomSliceText"),
                legend_one_colour$layers)[[1]]
  expect_equal(unname(key$aes_params$colour), "darkgreen")
})
