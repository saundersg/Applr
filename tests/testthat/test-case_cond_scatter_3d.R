# CASE: cond_scatter_3d
# GROUP: scatter_3d()
# scatter_3d()'s refusals, and that a good model builds with no plotly
# warnings.

built <- function(...) function() plotly::plotly_build(scatter_3d(...))

raises("one_predictor", built(lm(mpg ~ wt, mtcars)), "error", "needs two numeric predictors for its axes",
       purpose = "scatter_3d() refuses a one-predictor model, which has no surface to draw.")
raises("three_predictors", built(lm(mpg ~ wt + hp + qsec, mtcars), n = 10), "message", "Value for `qsec` not specified",
       purpose = "A third numeric predictor is held at its mean, announced as geom_slice() does.")
raises("colour_chosen", built(lm(mpg ~ wt + factor(cyl) + hp, mtcars), n = 10), "message", "one surface per level",
       purpose = "scatter_3d() says which predictor it coloured by and how to hold it at one value instead.")
raises("two_response_variables", built(lm(I(mpg + hp) ~ wt + qsec, mtcars)), "error",
       "needs a single response variable",
       purpose = "scatter_3d() refuses a response built from two variables, which has no single z-axis.")
raises("factor_predictor", built(lm(Sepal.Length ~ Sepal.Width + Species, iris)), "error",
       "but the model has 1",
       purpose = "With one numeric predictor and a factor there's no second axis, so scatter_3d() points to geom_slice().")
raises("factor_in_formula", built(lm(mpg ~ wt + factor(cyl), mtcars)), "error",
       "but the model has 1",
       purpose = "A number converted inside the formula, factor(cyl), counts as a factor, so it can't be the second axis.")
raises("axis_not_predictor", built(lm(mpg ~ wt + hp, mtcars), mapping = aes(y = mpg)), "error",
       "The y-axis `mpg` must use one numeric predictor",
       purpose = "Putting the response on y, as in a 2D plot, is refused with a note that it goes on z.")
raises("held_on_axis", built(lm(mpg ~ wt + hp, mtcars), predict_vars = list(hp = 110), n = 10), "warning",
       "is ignored because it is on an axis",
       purpose = "Holding a predictor that's on an axis is ignored, and the hint offers `slice`.")
raises("slice_not_on_axis", built(lm(mpg ~ wt + hp, mtcars), slice = list(cyl = 6)), "error",
       "`slice` must be a named list",
       purpose = "`slice` only takes the predictors on the axes, and the error names them.")
raises("slice_out_of_range", built(lm(mpg ~ wt + hp, mtcars), slice = list(hp = 900), n = 10), "warning",
       "because no surface reaches it",
       purpose = "A slice beyond the data has no surface to lie on, so none is drawn and the warning gives the range.")
raises("slider_nothing_to_move", built(lm(mpg ~ wt + hp, mtcars), slider = TRUE), "error",
       "has no predictor to move",
       purpose = "A slider needs a predictor that isn't on an axis.")
raises("slider_unknown", built(lm(mpg ~ wt + hp + qsec, mtcars), mapping = aes(x = wt), slider = "wt"), "error",
       "`slider` must be TRUE or the name of one predictor",
       purpose = "A slider can't move an axis, and the error lists what it can move.")
raises("residuals_held", built(lm(mpg ~ wt + hp + qsec, mtcars), predict_vars = list(qsec = 18), residuals = TRUE, n = 10),
       "warning", "Residuals are not drawn",
       purpose = "With a predictor held, the gap to the surface isn't a residual, so none are drawn.")
raises("not_a_model", built(NULL), "error", "needs a fitted model",
       purpose = "scatter_3d(NULL) names scatter_3d() in its error.")
raises("builds_quietly", built(lm(mpg ~ wt + hp, mtcars), n = 10), character(),
       purpose = "A good two-predictor model builds its widget with no plotly warnings.")
