# CASE: cond_imputation
# GROUP: Several functions
# Imputation messages: one per imputed predictor, once per layer however
# many panels and groups, in the same words from both engines.

mpg <- ggplot2::mpg
d <- data.frame(x = 1:9, f = factor(c("a", "b", "b", "c", "c", "c", "a", "b", "c")),
                s = c("p", "q", "q", "q", "p", "q", "p", "q", "q"), y = c(3, 5, 4, 8, 9, 12, 10, 13, 16))

raises("factor_and_character", function() {
  ggplot2::ggplot(d, ggplot2::aes(x, y)) + geom_slice(lm(y ~ x + f + s, d))
}, c("message", "message"), c('Used most common: "c"', 'Used most common: "q"'),
       purpose = "A factor and a character predictor left unheld are each imputed with their most common value, one message each.")
raises("once_per_layer", function() {
  ggplot2::ggplot(mpg, ggplot2::aes(displ, hwy, colour = drv)) +
    geom_slice(lm(hwy ~ displ * drv + cyl + year, mpg)) + ggplot2::facet_wrap(~fl)
}, c("message", "message"), c("`cyl`", "`year`"),
       purpose = "Two imputed predictors on a plot with three colour groups and seven facets are announced once each, not per panel or group.")
raises("companions_stay_quiet", function() {
  ggplot2::ggplot(mpg, ggplot2::aes(displ, hwy)) +
    geom_slice(lm(hwy ~ displ + cyl + year, mpg), predict_vars = list(year = c(1999, 2008))) +
    geom_slice_text() + geom_slice_subtitle() + geom_slice_caption()
}, "message", "Value for `cyl` not specified",
       purpose = "Text, subtitle and caption layers re-resolve the slice without repeating geom_slice()'s imputation message.")
raises("slice_2d_wording", function() {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  slice_2d(lm(y ~ x + f, d), x_axis = "x")
}, "message", 'Value for `f` not specified - Used most common: "c"',
       purpose = "slice_2d() imputes a factor with its most common value, in the same words as geom_slice().")
raises("slice_2d_unsupported", function() {
  slice_2d(lm(y ~ x + high, transform(d, high = y > 9)), x_axis = "x")
}, "error", 'unsupported class "logical"',
       purpose = "slice_2d() can't impute a logical predictor, and the error names slice_2d(), not geom_slice().")
