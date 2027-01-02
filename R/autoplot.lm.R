# autoplot.lm() — a complete ggplot from a fitted lm() in one call.
#
# The method builds the scatter of the model's own data with a geom_slice()
# line through it, so everything slice-shaped (imputation of invisible
# predictors, back-transformation of a transformed response, intervals via
# `...`) is geom_slice()'s job; autoplot.lm() only has to recover the data
# and choose the axes. The method must be registered (S3method(autoplot, lm)
# in NAMESPACE, via the roxygen @export below) or autoplot(model) falls
# through to ggplot2's autoplot.default — the feasts/ggtime packages register
# theirs the same way.

# Re-export the generic so autoplot(model) works with only Applr attached.
#' @importFrom ggplot2 autoplot
#' @export
ggplot2::autoplot

# TRUE for a predictor that groups into a few discrete levels rather than
# varying continuously: non-numeric, or numeric with only a handful of distinct
# values (like cyl's 4/6/8). Such a predictor is worth showing as a colour
# instead of holding at one value.
categorical_like <- function(column) {
  !is.numeric(column) || length(unique(column[!is.na(column)])) <= 5
}

# The expression that colours a plot by `var`. A numeric few-value predictor is
# wrapped in factor() so it groups into discrete levels instead of stretching
# across a continuous colour scale.
discrete_colour_expr <- function(var, column) {
  if (is.numeric(column)) call("factor", as.name(var)) else as.name(var)
}

#' Automatically plot a linear model
#'
#' `autoplot()` turns a fitted [lm()] into a complete ggplot in one call: the
#' data the model was fitted to as a scatter, with a [geom_slice()] prediction
#' line — and, by default, its confidence ribbon — through it. The result is a
#' regular ggplot, so it can be extended with `+` as usual (labels, scales,
#' more layers).
#'
#' Pass `type = "3d"` for a model with at least two numeric predictors to get an
#' interactive [scatter_3d()] surface instead of the 2-D slice. `predict_vars`,
#' `interval`, `band`, `back_transform` and `full_range` mean the same in both,
#' and `...` also takes [scatter_3d()]'s own arguments, such as `slice`. The
#' response moves to the z-axis, so there `mapping = aes(x = , y = )` chooses two
#' predictors.
#'
#' The model's *first numeric* predictor goes on the x-axis (override with
#' `mapping = aes(x = ...)`) and the raw response variable goes on the y-axis.
#' A predictor that groups into a few discrete lines rather than varying
#' continuously — non-numeric, or numeric with at most five distinct values
#' (like `cyl`'s 4/6/8) — is worth showing, not holding at one value: the first
#' such predictor not already on the plot becomes `aes(color = ...)` (one slice
#' line per level) and a second one facets the plot. Everything past that
#' is handled by [geom_slice()] and reported on the console: predictors not
#' visible on the plot are imputed (mean for numeric, most common value for
#' factor/character), and a transformed response such as `lm(log(y) ~ x)` is
#' automatically back-transformed to match the raw y-axis.
#'
#' @param object A linear model fitted by [lm()] **with a `data` argument** —
#'   the data is recovered from the model, so `lm(y ~ x, data = your_data)`
#'   works but `lm(your_data$y ~ your_data$x)` does not.
#' @param mapping Aesthetics created with [ggplot2::aes()], passed to
#'   [ggplot2::ggplot()] — for example `mapping = aes(color = factor(cyl))`.
#'   They resolve against the model's full data frame, so a column the model
#'   never mentions (such as `cyl` above) still works. An entry named `x`
#'   chooses the x-axis (`mapping = aes(x = hp)`), overriding the default first
#'   numeric predictor; an entry named `y` overrides the response axis.
#' @param type `"2d"` (default) for a [geom_slice()] ggplot, or `"3d"` for an
#'   interactive [scatter_3d()] surface (needs at least two numeric predictors).
#' @param summary Whether to print `summary(object)` to the console before
#'   returning the plot (default `TRUE`). Printing it up front means you can
#'   refit the model and inspect its coefficients from inside the same
#'   `autoplot()` call; pass `summary = FALSE` to suppress it.
#' @param interval The ribbon drawn around the slice line, passed to
#'   [geom_slice()]: `"confidence"` (default) for the mean's confidence
#'   interval, `"prediction"` for a single new observation's interval, or
#'   `"none"` for a bare line. When `type = "3d"` the default is `"none"`.
#' @param ... Passed on to [geom_slice()] — for example
#'   `predict_vars = list(hp = 110)` to choose the slice, or fixed aesthetics
#'   such as `color = "red"` — or to [scatter_3d()] when `type = "3d"`.
#'
#' @returns A ggplot of the model's data with a slice of the model drawn
#'   through it, or — when `type = "3d"` — a plotly surface from [scatter_3d()].
#'
#' @seealso [geom_slice()], which draws the line and handles everything
#'   slice-shaped; [scatter_3d()] for the interactive surface; and
#'   [geom_slice_subtitle()] / [geom_slice_text()] to annotate the result.
#'
#' @examples
#' library(ggplot2)
#'
#' # A complete plot from a model in one call; summary() prints to the console
#' autoplot(lm(Petal.Length ~ Sepal.Length + I(Sepal.Length^2):Species, iris))
#'
#' # Predictors that group into a few values become color, then facets
#' model <- lm(hwy ~ displ + drv + cyl, data = mpg)
#' autoplot(model, summary = FALSE)
#'
#' # Change the defaults like a normal ggplot; the rest is still inferred
#' autoplot(model, aes(color = factor(cyl)), summary = FALSE) + facet_wrap(~drv)
#'
#' # Choose the x-axis and pass geom_slice() options through
#' autoplot(model,
#'          aes(x = cyl, color = factor(drv)),
#'          interval = "none", summary = FALSE) +
#'   labs(title = "The Same Model From a Different Angle")
#'
#' # Transformed response, back-transformed onto the raw mpg axis
#' autoplot(lm(log(mpg) ~ disp + hp, data = mtcars), summary = FALSE)
#'
#' # An interactive 3-D surface for a model with two numeric predictors
#' if (interactive()) {
#'   autoplot(lm(mpg ~ wt + I(wt^2) + hp, data = mtcars), type = "3d")
#'
#'   # One surface per level, each with its confidence interval
#'   autoplot(model, type = "3d", interval = "confidence", summary = FALSE)
#' }
#'
#' @export
autoplot.lm <- function(object, mapping = NULL, type = c("2d", "3d"),
                        summary = TRUE, interval = "confidence", ...) {
  type <- match.arg(type)
  check_slice_model(object)

  # Print the model summary up front (before the plot) so you can refit and
  # read the coefficients from the same autoplot() call. It goes to the console
  # first so the returned plot's output isn't buried underneath it.
  if (isTRUE(summary)) {
    print(summary(object))
  }

  if (!is.null(mapping) && !inherits(mapping, "uneval")) {
    slice_abort(
      what = "`mapping` must be created by aes().",
      hint = "For example, 'mapping = aes(color = cyl)'."
    )
  }

  # The 3-D surface is a wholly different view (a plotly object), and
  # scatter_3d() chooses its own axes and colour. The confidence ribbon is a 2-D
  # default: in 3-D it is two more surfaces, so it is only drawn when asked for.
  if (type == "3d") {
    if (missing(interval)) interval <- "none"
    dots <- list(...)
    names(dots) <- canonical_args(names(dots))
    # A formula in `...`, as scatter_3d()'s own hints suggest, beats the aes()
    variables <- aes_to_formulas(mapping)
    variables <- variables[setdiff(names(variables), names(dots))]
    if (!"interval" %in% names(dots)) dots$interval <- interval
    return(do.call(scatter_3d, c(list(object), variables, dots)))
  }

  # slice_model_frame() can sometimes recover data-argument-less models from
  # the formula environment, but not reliably (e.g. models fitted inside a
  # function whose local variables are gone) — require the data argument that
  # geom_slice()'s own checks and messages assume.
  if (is.null(object$call$data)) {
    slice_abort(
      what = "The model was fitted without a `data` argument, so autoplot() cannot recover its data.",
      hint = "Refit model with a data argument, such as 'lm(y ~ x, data = your_data)'."
    )
  }
  # geom_slice() still reads the model, not this frame, for its predictions.
  model_data <- slice_full_data(object)

  response_expr <- formula(object)[[2]]
  response_vars <- all.vars(response_expr)
  predictor_vars <- slice_predictors(object)

  if (length(response_vars) != 1) {
    slice_abort(
      what = paste0("The model's response `", expr_text(response_expr),
                    "` does not use exactly one variable, so autoplot() cannot choose a y-axis."),
      hint = "Build the plot yourself with ggplot() + geom_slice()."
    )
  }
  if (length(predictor_vars) == 0) {
    slice_abort(
      what = "The model has no predictors, so autoplot() cannot choose an x-axis.",
      hint = "Fit a model with at least one predictor, such as 'lm(y ~ x, data = your_data)'."
    )
  }

  # Bare symbols (not .data[[...]]) so geom_slice() can read which model
  # variables are on the axes from the plot's aesthetic mapping. The mapping's
  # own entries (x, color, shape, ...) are layered on top of the y default.
  plot_mapping <- aes(y = !!as.name(response_vars))

  # x-axis: taken from the mapping if it sets one (aes(x = ...)); otherwise the
  # first numeric predictor. geom_slice() needs a continuous x-axis, so
  # factor/character predictors are skipped (imputed or grouped instead).
  if (is.null(mapping) || !"x" %in% names(mapping)) {
    numeric_vars <- predictor_vars[vapply(predictor_vars,
                                          function(v) is.numeric(model_data[[v]]),
                                          logical(1))]
    if (length(numeric_vars) == 0) {
      slice_abort(
        what = "None of the model's predictors are numeric, but geom_slice() needs a continuous x-axis.",
        hint = "Fit a model with at least one numeric predictor, or set one with 'mapping = aes(x = ...)'."
      )
    }
    x_axis <- numeric_vars[1]
    if (!identical(x_axis, predictor_vars[1])) {
      slice_inform(
        what = paste0("The first predictor `", predictor_vars[1],
                      "` is not numeric - used `", x_axis, "` for the x-axis."),
        hint = paste0("To choose the x-axis, use 'mapping = aes(x = ", x_axis, ")'.")
      )
    }
    plot_mapping$x <- aes(x = !!as.name(x_axis))$x
  }

  if (!is.null(mapping)) {
    plot_mapping[names(mapping)] <- mapping
  }

  # A step above the imputation geom_slice() does on its own: a predictor that
  # groups into a few discrete lines, rather than varying continuously, is
  # worth *showing* instead of holding at one value. The first such predictor
  # not already on the plot becomes a colour aesthetic (geom_slice() then draws
  # one line per level); a second one facets the plot. Anything past that
  # geom_slice() still imputes.
  shown_vars <- unique(unlist(lapply(plot_mapping, function(q)
    all.vars(rlang::quo_get_expr(q)))))
  candidates <- setdiff(predictor_vars, shown_vars)
  candidates <- candidates[vapply(candidates, function(v) categorical_like(model_data[[v]]),
                                  logical(1))]

  facet_var <- NULL
  if (!"colour" %in% names(plot_mapping) && length(candidates) >= 1) {
    color_var <- candidates[1]
    color_expr <- discrete_colour_expr(color_var, model_data[[color_var]])
    plot_mapping$colour <- aes(colour = !!color_expr)$colour
    candidates <- candidates[-1]
    slice_inform(
      what = paste0("Coloured the plot by `", color_var, "` - one slice line per level."),
      hint = "To choose the colour, use 'mapping = aes(color = ...)'."
    )
  }
  if (length(candidates) >= 1) {
    facet_var <- candidates[1]
    slice_inform(
      what = paste0("Faceted the plot by `", facet_var, "` - one panel per level."),
      hint = paste0("For a single panel, drop `", facet_var, "` from the model.")
    )
  }

  # The default confidence ribbon is a default, not a demand: geom_slice()
  # refuses `band` and `interval` in one layer, so a caller who asked for a
  # band gets the band and no ribbon rather than an error.
  dots <- list(...)
  if (missing(interval) && !is.null(dots$band) && !isFALSE(dots$band)) {
    interval <- "none"
  }

  plot <- ggplot(model_data, plot_mapping) +
    geom_point() +
    geom_slice(object, interval = interval, ...)
  # The facet must come before the subtitle, which only skips facet variables
  # already on the plot when it is added
  if (!is.null(facet_var)) {
    plot <- plot + facet_wrap(vars(!!as.name(facet_var)))
  }
  plot + geom_slice_subtitle()
}
