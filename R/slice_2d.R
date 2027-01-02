# slice_2d() / add_slice_2d() — draw 2D slices of a fitted lm() in base R.
#
# Both functions share prepare_slice_data(), which resolves the slice (which
# predictor varies along x, which are pinned per group, which are held and at
# what values) and predicts along it. The resolving and predicting are
# geom_slice()'s own: impute_value(), coerce_like(), resolve_slice_band(),
# resolve_y_fn() and compute_slice_group() live in R/geom_slice.R, so the two
# engines draw the same lines. This file adds only what ggplot2 would
# otherwise supply: the plot, colors, line types, legend and caption.


#' 2D Slicer
#'
#' Take a linear model and display a 2D slice in base R. This function creates
#' a new plot comparing the response y variable with one predictor x variable
#' and displaying a linear model line with all other predictor variables
#' held at constant values. For unspecified variables, the x_axis is assumed
#' to be the first predictor in the model and all other variables are imputed
#' (mean for numeric, most common value for factor or character), as in
#' [geom_slice()].
#'
#' @param model A linear model
#' @param x_axis A non-required specification of the x-axis variable; default
#'   is the first x var in the lm. May also be an expression of the model's
#'   predictors, such as `x_axis = "x * x_pos"`, in which case predictions are
#'   made at the model's own data points and placed at the expression's value.
#' @param n Number of points along each line; default is 100
#' @param caption Boolean to include caption with values of predictor variables not shown in the chart, TRUE by default
#' @param back_transform How to map predictions onto the y-axis when the
#'   model's response is transformed. Default `TRUE` auto-detects from the
#'   model formula (and says so in a message); `FALSE` turns
#'   back-transformation off; a one-argument function (e.g. `exp`) or a name
#'   (`"log"`, `"log10"`, `"log2"`, `"sqrt"`, `"exp"`, `"inverse"`) applies
#'   that transformation.
#' @param interval Draw a shaded band around each line: `"none"` (default), or
#'   `"confidence"` / `"prediction"` for the corresponding [predict.lm()]
#'   interval. Cannot be combined with `band`.
#' @param ... Values to hold predictors at, such as `hp = 110`, and graphical
#'   parameters for the lines (`col`, `lty`, `lwd`, etc.). Giving a predictor
#'   several values draws one line per value, and several such predictors are
#'   crossed: `hp = c(100, 200), wt = c(2, 3)` draws 4 lines. Lines look
#'   alike unless you style them: give `col`, `lty` or `lwd` several values to
#'   style them one by one; with groups, `col` takes one color per group.
#'   Everything else goes to [plot()], such as `main`, `xlab`, `ylim`, `log`,
#'   `pch`, `cex` or `las`. (To color the points, draw them with [plot()] and
#'   use [add_slice_2d()].)
#' @param predict_vars A named list of values to hold predictors at, as in
#'   [geom_slice()]. The same as naming them in `...`, but also works for a
#'   predictor that shares its name with an argument, such as `n`.
#' @param color The name of one predictor to group by, or a color. A predictor,
#'   such as `color = "drv"`, draws one line per value of it, in its own color,
#'   each spanning its own group's data,
#'   and colors the points to match.
#'   It is the same as `aes(color = drv)` with [geom_slice()]. A color, such as
#'   `color = "red"`, sets the lines' color. The default is `"skyblue"`, as in
#'   [geom_slice()]. `col` works the same way.
#' @param band Draw a *projection band*, two edge lines with shading between
#'   them, instead of a single line. `band = "variable"` spans that predictor:
#'   between the values you hold it at (e.g. `hp = c(100, 200)`), or its range
#'   in the data when you give none. `band = TRUE` infers the variable: the
#'   one given several values, or the single predictor not otherwise shown.
#' @param full_range If `TRUE`, every line spans the plot's whole x range
#'   instead of stopping at its own group's data. Has no effect when `x_axis`
#'   is an expression.
#' @param y_axis What the y-axis shows: `NULL` (default) for the response
#'   variable itself, or an expression of it such as `"log(mpg)"`.
#' @param labels If `TRUE`, write the held values at the right end of each line
#'   when a predictor has several, as [geom_slice_text()] does. `"value"` leaves
#'   out the predictor's name: `75`, not `hp: 75`. The x-axis is
#'   widened to fit them.
#'   Default `TRUE`.
#' @param legend A legend for the groups, if there are any. `TRUE` puts it in
#'   the emptiest corner, a position such as `"topright"` puts it there, and
#'   `FALSE` leaves it out. Default `TRUE`.
#' @param xaxis Deprecated; use `x_axis` instead.
#'
#' @returns A 2D graph of a sliced model
#'
#' @seealso [add_slice_2d()] to add slices to a plot you already have, such as
#'   the panels of `par(mfrow = )`; [geom_slice()] for the ggplot2 version.
#'
#' @importFrom grDevices adjustcolor col2rgb hcl.colors
#' @importFrom graphics legend grconvertX grconvertY text
#'
#' @examples
#' model <- lm(log(mpg) ~ disp + hp, data = mtcars)
#' slice_2d(model)
#'
#' # Choose the x-axis, hold disp at a value, and style the line
#' slice_2d(model, x_axis = "hp", disp = 250, n = 150, col = "blue", lwd = 2)
#'
#' # With a 95% confidence band around the line
#' slice_2d(model, interval = "confidence")
#'
#' # Several values draw one line each, labeled with its value
#' slice_2d(model, x_axis = "disp", hp = c(75, 150, 300))
#' # ... or the same, spelled as in geom_slice()
#' slice_2d(model, x_axis = "disp", predict_vars = list(hp = c(75, 150, 300)))
#'
#' # A projection band shows the reach of a predictor
#' slice_2d(model, x_axis = "disp", band = "hp", hp = c(75, 300))
#'
#' # One line and color per group
#' iris_model <- lm(Sepal.Length ~ Petal.Length * Species, data = iris)
#' slice_2d(iris_model, x_axis = "Petal.Length", color = "Species")
#'
#' # On a log axis, or with the response itself logged
#' slice_2d(model, x_axis = "disp", log = "x")
#' slice_2d(model, x_axis = "disp", y_axis = "log(mpg)")
#'
#' @export
slice_2d <- function(model, x_axis = NULL, n = 100, caption = TRUE,
                     back_transform = TRUE, interval = "none", ...,
                     predict_vars = list(), color = NULL, band = FALSE,
                     full_range = FALSE, y_axis = NULL, labels = TRUE,
                     legend = TRUE, xaxis = NULL) {
  x_axis <- resolve_deprecated_xaxis(x_axis, xaxis, "slice_2d")
  model_expr <- substitute(model)
  model_name <- if (is.symbol(model_expr)) as.character(model_expr) else "model"
  check_slice_legend(legend)
  check_slice_labels(labels)

  dots <- list(...)
  log_axes <- if (is.character(dots$log)) dots$log else ""

  # Prepare data (dots are passed as a list so a held variable named `x`
  # cannot partially match the `x_axis` formal)
  prep <- prepare_slice_data(model = model, x_axis = x_axis, n = n,
                             back_transform = back_transform,
                             interval = interval, dots = dots,
                             model_name = model_name, fn = "slice_2d",
                             predict_vars = predict_vars, color = color,
                             band = band, full_range = full_range,
                             y_axis = y_axis, xlim = dots$xlim,
                             xlog = grepl("x", log_axes))
  prep$labels <- choose_slice_labels(prep$labels, labels)

  # `col`, `lty` and `lwd` style the lines; everything else is plot()'s
  new_plot <- check_slice_plot_args(prep$plot_args)
  prep$plot_args <- list()

  # The y range covers the lines and bands, not just the data
  y_values <- list(prep$y_obs, prep$line$fit, prep$line$lwr, prep$line$upr)
  if (grepl("y", log_axes)) {
    # On a log axis, a line or edge that crosses 0 would stretch the plot
    # without limit, so it runs off the bottom instead
    crosses <- vapply(y_values, function(v) any(v <= 0, na.rm = TRUE), logical(1))
    y_values <- c(y_values[!crosses], list(prep$y_obs[prep$y_obs > 0]))
  }
  y_values <- unlist(y_values)
  y_values <- y_values[is.finite(y_values)]

  point_col <- "black"
  if (!is.null(prep$color_by)) {
    point_col <- prep$styles$group_col[match(as.character(prep$orig_data[[prep$color_by]]),
                                             as.character(prep$groups))]
    # Points in no group still show
    point_col[is.na(point_col)] <- "gray60"
  }
  defaults <- list(pch = 19, xlab = prep$x_label, ylab = prep$y_label,
                   main = deparse(formula(model)), ylim = range(y_values))
  if (!is.null(prep$labels)) {
    defaults$xlim <- xlim_with_labels(prep, xlog = grepl("x", log_axes),
                                      xaxs = new_plot$xaxs %||% par("xaxs"))
  }
  do.call(plot, c(list(x = prep$x_obs, y = prep$y_obs, col = point_col),
                  new_plot, defaults[setdiff(names(defaults), names(new_plot))]))

  draw_slices(prep, caption, legend)
}


#' 2D Slice to R Plot
#'
#' Take a slice from a linear model and add the displayed graph to a preexisting R plot.
#' This function is similar to slice_2d() but adds a line to an existing plot rather
#' than creating a new one. Useful for overlaying multiple model slices or adding
#' model predictions to scatter plots.
#'
#' @param model A linear model
#' @param x_axis A non-required specification of the x-axis variable; default
#'   is the first x var in the lm. May also be an expression of the model's
#'   predictors, such as `x_axis = "x * x_pos"`, in which case predictions are
#'   made at the model's own data points and placed at the expression's value.
#' @param n Number of points along each line; default is 100
#' @param caption Boolean to include caption with values of predictor variables not shown in the chart, FALSE by default
#' @param back_transform How to map predictions onto the y-axis when the
#'   model's response is transformed. Default `TRUE` auto-detects from the
#'   model formula (and says so in a message); `FALSE` turns
#'   back-transformation off; a one-argument function (e.g. `exp`) or a name
#'   (`"log"`, `"log10"`, `"log2"`, `"sqrt"`, `"exp"`, `"inverse"`) applies
#'   that transformation.
#' @param interval Draw a shaded band around each line: `"none"` (default), or
#'   `"confidence"` / `"prediction"` for the corresponding [predict.lm()]
#'   interval. Cannot be combined with `band`.
#' @param ... Values to hold predictors at, such as `hp = 110`, and graphical
#'   parameters for the lines (`col`, `lty`, `lwd`, etc.). Giving a predictor
#'   several values draws one line per value, and several such predictors are
#'   crossed: `hp = c(100, 200), wt = c(2, 3)` draws 4 lines. Lines look
#'   alike unless you style them: give `col`, `lty` or `lwd` several values to
#'   style them one by one; with groups, `col` takes one color per group.
#' @param predict_vars A named list of values to hold predictors at, as in
#'   [geom_slice()]. The same as naming them in `...`, but also works for a
#'   predictor that shares its name with an argument, such as `n`.
#' @param color The name of one predictor to group by, or a color. A predictor,
#'   such as `color = "drv"`, draws one line per value of it, in its own color,
#'   each spanning its own group's data.
#'   It is the same as `aes(color = drv)` with [geom_slice()]. A color, such as
#'   `color = "red"`, sets the lines' color. The default is `"skyblue"`, as in
#'   [geom_slice()]. `col` works the same way.
#' @param band Draw a *projection band*, two edge lines with shading between
#'   them, instead of a single line. `band = "variable"` spans that predictor:
#'   between the values you hold it at (e.g. `hp = c(100, 200)`), or its range
#'   in the data when you give none. `band = TRUE` infers the variable: the
#'   one given several values, or the single predictor not otherwise shown.
#' @param full_range If `TRUE`, every line spans the plot's whole x range
#'   instead of stopping at its own group's data. Has no effect when `x_axis`
#'   is an expression.
#' @param y_axis What the y-axis shows: `NULL` (default) for the response
#'   variable itself, or an expression of it such as `"log(mpg)"`.
#' @param labels If `TRUE`, write the held values at the right end of each line
#'   when a predictor has several, as [geom_slice_text()] does. `"value"` leaves
#'   out the predictor's name: `75`, not `hp: 75`. The plot
#'   can't be widened to fit them, so long ones may be cut off.
#'   Default `FALSE`.
#' @param legend A legend for the groups, if there are any. `TRUE` puts it in
#'   the emptiest corner, a position such as `"topright"` puts it there, and
#'   `FALSE` leaves it out. Default `FALSE`.
#' @param xaxis Deprecated; use `x_axis` instead.
#'
#' @returns A line added to a preexisting R plot displaying a 2D graphable slice of an HD model
#'
#' @seealso [slice_2d()] to draw the plot as well.
#'
#' @examples
#' model <- lm(log(mpg) ~ disp + hp, data = mtcars)
#' plot(mpg ~ disp, data = mtcars)
#' add_slice_2d(model)
#'
#' # Multiple slices on one plot
#' plot(mpg ~ disp, data = mtcars)
#' add_slice_2d(model, x_axis = "disp", hp = range(mtcars$hp),
#'              col = c("blue", "red"), lty = 1:2)
#'
#' # On a plot of the logged response
#' plot(log(mpg) ~ disp, data = mtcars)
#' add_slice_2d(model, x_axis = "disp", y_axis = "log(mpg)")
#'
#' # One panel per group, like facets
#' iris_model <- lm(Sepal.Length ~ Petal.Length * Species, data = iris)
#' old <- par(mfrow = c(1, 3))
#' for (s in levels(iris$Species)) {
#'   plot(Sepal.Length ~ Petal.Length, data = iris[iris$Species == s, ], main = s)
#'   add_slice_2d(iris_model, x_axis = "Petal.Length", Species = s)
#' }
#' par(old)
#'
#' @export
add_slice_2d <- function(model, x_axis = NA, n = 100, caption = FALSE,
                         back_transform = TRUE, interval = "none", ...,
                         predict_vars = list(), color = NULL, band = FALSE,
                         full_range = FALSE, y_axis = NULL, labels = FALSE,
                         legend = FALSE, xaxis = NULL) {
  x_axis <- resolve_deprecated_xaxis(x_axis, xaxis, "add_slice_2d")
  model_expr <- substitute(model)
  model_name <- if (is.symbol(model_expr)) as.character(model_expr) else "model"
  check_slice_legend(legend)
  check_slice_labels(labels)

  # Only look at the plot when it matters here: par() opens a device if there
  # is none, and an invalid call should fail without one.
  on_plot <- grDevices::dev.cur() > 1L
  prep <- prepare_slice_data(model = model, x_axis = x_axis, n = n,
                             back_transform = back_transform,
                             interval = interval, dots = list(...),
                             model_name = model_name, fn = "add_slice_2d",
                             predict_vars = predict_vars, color = color,
                             band = band, full_range = full_range,
                             y_axis = y_axis,
                             xlim = if (on_plot) open_plot_xlim(),
                             xlog = on_plot && par("xlog"))
  prep$labels <- choose_slice_labels(prep$labels, labels)

  # Warn if the slice is outside the current plot window
  usr <- try(par("usr"), silent = TRUE)
  if (!inherits(usr, "try-error") && is.numeric(usr)) {
    # On a log axis, usr holds powers of 10
    xlim <- if (par("xlog")) 10^usr[1:2] else usr[1:2]
    ylim <- if (par("ylog")) 10^usr[3:4] else usr[3:4]
    xr <- range(prep$line$x, na.rm = TRUE)
    yr <- range(prep$line$fit, prep$line$lwr, prep$line$upr, na.rm = TRUE)
    if (xr[2] < xlim[1] || xr[1] > xlim[2] || yr[2] < ylim[1] || yr[1] > ylim[2]) {
      slice_warn(
        what = "Slice is outside the current plot range; the line may not be visible or aligned."
      )
    }
  }

  # This assumes a plot already exists - it will error if none is active.
  draw_slices(prep, caption, legend)
}


# ---------------------------------------------------------------------------
# Drawing
# ---------------------------------------------------------------------------

# Draw every prepared line onto the active plot, then the caption and legend.
draw_slices <- function(prep, caption, legend) {
  lines <- split(prep$line, prep$line$id)
  for (i in seq_along(lines)) {
    draw_slice_line(lines[[i]], c(prep$styles$lines[[i]], prep$plot_args))
  }

  # Add a caption with predictor values that aren't visible in the plot
  # While this is functional to some extent, it has a clear complex problem,
  # which is detailed at the bottom of the file.
  if (caption) {
    mtext(prep$caption_text, # text
          side = 3, # Top margin
          line = 0.5, # Just under the title (line 0.5)
          adj = 0, # Left-align
          # cex = 0.8, # Smaller text size
          col = "gray40")
  }
  if (!is.null(prep$labels)) {
    # On a reversed x-axis the line's high end is on the left
    side <- sign(diff(par("usr")[1:2]))
    x <- grconvertX(prep$labels$x, "user", "inches") + side * SLICE_LABEL_GAP / 72
    # xpd = NA: on a plot with no room for them, run into the margin
    text(grconvertX(x, "inches", "user"), prep$labels$y, prep$labels$text,
         col = prep$labels$col, adj = c((1 - side) / 2, 0.5),
         cex = SLICE_LABEL_CEX, xpd = NA)
  }
  if (!isFALSE(legend)) draw_slice_legend(prep, legend)
  invisible()
}


# Draw one line of a slice: the shading first (when it has lwr/upr columns),
# then the line on top, or for a projection band (no fit column) the two edges.
# The shading takes a translucent version of the line's color so
# custom-colored slices get matching bands.
draw_slice_line <- function(line, plot_args) {
  shading <- adjustcolor(plot_args$col %||% par("col"), alpha.f = 0.2)
  if (par("ylog")) {
    # A log axis has no place for 0 or below. Shading that reaches there runs
    # off the bottom of the plot; anything else is a gap.
    if (!is.null(line$lwr)) {
      below <- !is.na(line$lwr) & line$lwr <= 0
      line$lwr[below] <- ifelse(line$upr[below] > 0, 10^par("usr")[3], NA)
    }
    if (!is.null(line$fit)) line$fit[!is.na(line$fit) & line$fit <= 0] <- NA
  }
  if (!is.null(line$lwr)) {
    # One polygon per unbroken stretch: NAs would otherwise join up wrongly
    ok <- is.finite(line$x) & is.finite(line$lwr) & is.finite(line$upr)
    for (run in split(which(ok), cumsum(!ok)[ok])) {
      polygon(c(line$x[run], rev(line$x[run])), c(line$lwr[run], rev(line$upr[run])),
              col = shading, border = NA)
    }
  }
  # do.call used for lines function to allow a list "plot_args" in place of ...
  for (edge in if (is.null(line$fit)) c("lwr", "upr") else "fit") {
    do.call(lines, c(list(x = line$x, y = line[[edge]]), plot_args))
  }
}


# The color, line type and width of every line, in the order of line$id (held
# combinations within groups). Only groups get colors of their own; otherwise
# lines look alike, as in geom_slice(), and labels tell them apart. Lines are 2
# wide, close to geom_slice()'s, since skyblue is hard to see on a thin one.
# Styles given in `...` are recycled: `col` over the groups if there are any,
# and everything else over the held combinations if there are several.
slice_line_styles <- function(groups, n_combos, given) {
  n_groups <- max(length(groups), 1)
  grouped <- length(groups) > 0
  col <- given$col %||% if (grouped) hcl.colors(n_groups, "Dark 3") else "skyblue"
  lwd <- given$lwd %||% 2
  pick <- function(values, i) values[(i - 1) %% length(values) + 1]
  lines <- lapply(seq_len(n_groups * n_combos), function(id) {
    group <- (id - 1) %/% n_combos + 1
    combo <- (id - 1) %% n_combos + 1
    other <- if (n_combos > 1) combo else group
    style <- list(col = pick(col, if (grouped) group else combo),
                  lty = pick(given$lty, other), lwd = pick(lwd, other))
    style[lengths(style) > 0]
  })
  list(lines = lines, group_col = if (grouped) pick(col, seq_len(n_groups)))
}


# Line-end labels: their size, and in points, the gap from the line and the
# space kept clear between a label and the edge of the plot
SLICE_LABEL_CEX <- 0.85
SLICE_LABEL_GAP <- 5
SLICE_LABEL_EDGE <- 4

# Width of each label as drawn, in points. Measured off screen, because base R
# can't measure text until a plot has been started.
strwidth_pt <- function(labels) {
  size <- par("ps") * par("cex") * SLICE_LABEL_CEX / .pt
  # Other fonts can't be measured off screen, so they count as the default
  family <- if (par("family") %in% c("serif", "mono")) par("family") else ""
  vapply(labels, label_width_pt, numeric(1), size = size, family = family,
         USE.NAMES = FALSE)
}

# The x limits that fit the data and every label, and no more. Each label needs
# room only from the end of its own line, so a line that stops early costs
# nothing. R pads the limits by 4% on each side unless `xaxs = "i"`, so the plot
# is 1.08 times the range wide and ends 1.04 times the range from the left limit.
xlim_with_labels <- function(prep, xlog, xaxs) {
  pad <- if (xaxs == "i") 0 else 0.04
  to_axis <- if (xlog) log10 else identity
  from_axis <- if (xlog) function(v) 10^v else identity
  x <- to_axis(prep$x_obs[if (xlog) prep$x_obs > 0 else TRUE])
  left <- min(x, na.rm = TRUE)
  # 3% more, since screens draw text slightly wider than it measures. Labels
  # never take more than half the plot; past that they run off it.
  needed <- SLICE_LABEL_GAP + strwidth_pt(prep$labels$text) * 1.03 + SLICE_LABEL_EDGE
  share <- pmin(needed / (par("pin")[1] * 72), 0.5)
  range <- max(x - left, (to_axis(prep$labels$x) - left) / (1 + pad - (1 + 2 * pad) * share), na.rm = TRUE)
  from_axis(c(left, left + range))
}


check_slice_labels <- function(labels) {
  if (!isTRUE(labels) && !isFALSE(labels) && !identical(labels, "variable") &&
      !identical(labels, "value")) {
    slice_abort(
      what = "`labels` must be TRUE, FALSE, \"variable\" or \"value\".",
      hint = "TRUE or \"variable\" writes labels such as 'hp: 75', and \"value\" just '75'."
    )
  }
}

# The labels to draw, in the style asked for; NULL for none
choose_slice_labels <- function(prepared, labels) {
  if (isFALSE(labels)) return(NULL)
  if (identical(labels, "value")) prepared$text <- prepared$value
  prepared
}


# What slice_2d() passes on to plot(). Left to itself, plot() warns about an
# unknown argument six times and never says it might be a misspelled predictor.
check_slice_plot_args <- function(plot_args) {
  known <- setdiff(c(names(formals(graphics::plot.default)), names(par())), c("x", "y", "..."))
  unknown <- setdiff(names(plot_args), known)
  if (length(unknown) > 0) {
    slice_warn(
      what = paste0("Ignored ", paste0("`", unknown, "`", collapse = ", "),
                    ": not a predictor in the model or a graphical parameter."),
      hint = "Check the spelling."
    )
  }
  plot_args[names(plot_args) %in% known]
}


check_slice_legend <- function(legend) {
  corners <- c("bottomright", "bottom", "bottomleft", "left", "topleft", "top",
               "topright", "right", "center")
  if (length(legend) != 1 || is.na(legend) ||
      !(is.logical(legend) || legend %in% corners)) {
    slice_abort(
      what = "`legend` must be TRUE, FALSE, or a position in the plot.",
      hint = paste0("Use one of ", paste0('"', corners, '"', collapse = ", "), ".")
    )
  }
}


# One entry per group
draw_slice_legend <- function(prep, position) {
  if (length(prep$groups) == 0) return(invisible())
  styles <- prep$styles$lines[(seq_along(prep$groups) - 1) * prep$n_combos + 1]
  style <- function(name) unlist(lapply(styles, function(s) s[[name]] %||% par(name)))

  draw <- function(position, ...) {
    legend(position, legend = paste0(prep$color_by, ": ", slice_value_text(prep$groups)),
           col = style("col"), lty = style("lty"), lwd = style("lwd"),
           bg = "white", box.col = "gray80", cex = 0.9, ...)
  }
  if (isTRUE(position)) {
    size <- draw("topright", plot = FALSE)$rect
    usr <- par("usr")
    position <- emptiest_corner(prep, abs(size$w / diff(usr[1:2])), abs(size$h / diff(usr[3:4])))
  }
  draw(position)
}

# The corner where a box of this size (as shares of the plot) hides least: no
# labels if possible, then the fewest points and lines. Top right on a tie.
emptiest_corner <- function(prep, width, height) {
  npc <- function(x, y) list(x = grconvertX(x, "user", "npc"), y = grconvertY(y, "user", "npc"))
  points <- npc(prep$x_obs, prep$y_obs)
  edges <- intersect(c("fit", "lwr", "upr"), names(prep$line))
  lines <- lapply(edges, function(edge) npc(prep$line$x, prep$line[[edge]]))
  labels <- NULL
  if (!is.null(prep$labels)) {
    labels <- npc(prep$labels$x, prep$labels$y)
    labels$width <- (strwidth_pt(prep$labels$text) + SLICE_LABEL_GAP) / (par("pin")[1] * 72)
    # Labels run left from the line on a reversed x-axis
    if (diff(par("usr")[1:2]) < 0) labels$x <- labels$x - labels$width
    labels$half <- par("ps") * par("cex") * SLICE_LABEL_CEX / (par("pin")[2] * 72) / 2
  }
  hidden <- function(corner) {
    right <- grepl("right", corner)
    top <- grepl("top", corner)
    # `after` and `half` widen a point to the box its label fills
    inside <- function(at, after = 0, half = 0) {
      x <- if (right) at$x + after > 1 - width else at$x < width
      y <- if (top) at$y + half > 1 - height else at$y - half < height
      which(x & y)
    }
    c(labels = if (is.null(labels)) 0 else length(inside(labels, labels$width, labels$half)),
      marks = length(inside(points)) +
        length(unique(unlist(lapply(lines, function(at) prep$line$id[inside(at)])))))
  }
  corners <- c("topright", "topleft", "bottomright", "bottomleft")
  counts <- vapply(corners, hidden, numeric(2))
  corners[order(counts["labels", ], counts["marks", ])[1]]
}


# The x range of the plot that's open, without the 4% R adds on each side, so
# that full_range = TRUE gives the same line here as in slice_2d().
open_plot_xlim <- function() {
  usr <- par("usr")[1:2]
  if (par("xaxs") == "r") usr <- usr + c(1, -1) * diff(usr) * 0.04 / 1.08
  if (par("xlog")) 10^usr else usr
}


# Held values as the caption and legend show them
slice_value_text <- function(value) {
  if (!is.numeric(value)) return(as.character(value))
  vapply(value, function(v) format(if (abs(v) < 1000) signif(v, 4) else round(v, 1), digits = 15),
         character(1))
}


# Error if the data the model's call points to has changed since the model
# was fitted (e.g. the data frame was mutated after lm()). A slice through a
# stale model drawn over the new data is meaningless, but looks plausible.
# Only *positive* mismatches abort: when the fitted frame was not kept
# (lm(..., model = FALSE)), the model used a subset, or the frame cannot be
# rebuilt, later stages give more specific errors.
check_slice_fit_data <- function(model, orig_data, model_name = "model") {
  fitted_frame <- model$model
  if (is.null(fitted_frame) || !is.null(model$call$subset)) return(invisible())
  current <- tryCatch(model.frame(formula(model), data = orig_data),
                      error = function(e) NULL)
  if (is.null(current)) return(invisible())

  column_equal <- function(a, b) {
    if (is.numeric(a) && is.numeric(b)) {
      isTRUE(all.equal(as.vector(a), as.vector(b), check.attributes = FALSE))
    } else {
      identical(as.character(a), as.character(b))
    }
  }
  shared <- intersect(names(fitted_frame), names(current))
  same <- nrow(current) == nrow(fitted_frame) &&
    all(vapply(shared, function(v) column_equal(fitted_frame[[v]], current[[v]]),
               logical(1)))
  if (!same) {
    slice_abort(
      what = paste0("The data being plotted is not the data `", model_name,
                    "` was fitted to."),
      hint = paste0("The data changed after the model was fitted; refit it, ",
                    "such as '", model_name, " <- lm(y ~ x, data = your_data)'.")
    )
  }
  invisible()
}


# This data preparation is shared by both slice_2d and add_slice_2d.
# `dots` is list(...) from the caller: held-variable values plus any base
# plotting arguments for lines(). `xlim` is the x range full_range = TRUE fills
# (NULL for the data's own), and `xlog` whether the x-axis is logged.
#
# In the result, `line` stacks every line: `id` counts them, held combinations
# within groups. A projection band has lwr/upr but no fit.
prepare_slice_data <- function(model, x_axis, n, back_transform, interval,
                               dots, model_name = "model", fn = "slice_2d",
                               predict_vars = list(), color = NULL,
                               band = FALSE, full_range = FALSE, y_axis = NULL,
                               xlim = NULL, xlog = FALSE) {
  # Validate the model and the simple arguments (helpers shared with
  # geom_slice; back_transform becomes NULL (auto), FALSE, or a function)
  check_slice_model(model, fn = fn)
  interval <- check_slice_interval(interval)
  back_transform <- check_back_transform(back_transform)
  check_predict_vars(predict_vars, model)
  band <- check_slice_band(band, interval, fn = fn)
  if (!is.numeric(n) || length(n) != 1 || is.na(n) || n < 2) {
    slice_abort(
      what = "`n` must be a single number of at least 2.",
      hint = "For example, 'n = 100'."
    )
  }

  # Get original variable names
  response_vars <- all.vars(formula(model)[[2]])
  y_name <- response_vars[1]
  predictor_vars <- setdiff(all.vars(delete.response(terms(model))), response_vars)
  backticked <- function(vars) paste0("`", vars, "`", collapse = ", ")

  check_slice_full_range(full_range)

  # Determine x_axis if not specified
  if (is.null(x_axis) || (length(x_axis) == 1 && is.na(x_axis))) {
    x_axis <- predictor_vars[1]
    slice_inform(
      what = "X-axis not specified - Used first x variable as x-axis",
      hint = paste0("To specify, use 'x_axis = \"var_name\"' such as 'x_axis = \"",
                    x_axis, "\"'")
    )
  }
  if (!is.character(x_axis) || length(x_axis) != 1) {
    slice_abort(
      what = "`x_axis` must be the name of one model predictor, as a string.",
      hint = paste0("For example, 'x_axis = \"", predictor_vars[1], "\"'.")
    )
  }

  # The x-axis is either one predictor (simple mode) or an expression of
  # predictors such as "x * x_pos" (composite mode)
  x_expr <- tryCatch(str2lang(x_axis), error = function(e) NULL)
  x_vars <- if (is.null(x_expr)) character(0) else all.vars(x_expr)
  x_simple <- !is.null(x_expr) && is.name(x_expr)
  if (is.null(x_expr) || length(x_vars) == 0 || !all(x_vars %in% predictor_vars)) {
    slice_abort(
      what = paste0("`x_axis` variable \"", x_axis, "\" not found in the model."),
      hint = paste0("Specify one of the model's predictors (", backticked(predictor_vars),
                    "), such as 'x_axis = \"", predictor_vars[1],
                    "\"', or an expression of them.")
    )
  }

  # The y-axis is the response variable, or an expression of it
  y_expr <- if (is.null(y_axis)) as.name(y_name) else {
    tryCatch(str2lang(y_axis), error = function(e) NULL)
  }
  if (is.null(y_expr) || !identical(all.vars(y_expr), y_name)) {
    slice_abort(
      what = "`y_axis` must be an expression of the model's response, as a string.",
      hint = paste0("For example, 'y_axis = \"log(", y_name, ")\"'.")
    )
  }

  # `color` names a predictor to group by, or is a color for the lines. In a
  # model with a predictor called `color`, any other value is one to hold it at.
  # `col` is another spelling of it, unless it is styling the groups.
  if (is.null(color) && !"col" %in% predictor_vars) {
    color <- dots$col
    dots$col <- NULL
  }
  color_by <- NULL
  if (is.character(color) && length(color) == 1 && color %in% predictor_vars) {
    color_by <- color
  } else if (!is.null(color) && "color" %in% predictor_vars) {
    dots$color <- color
  } else if (!is.null(color)) {
    is_color <- tryCatch(is.matrix(col2rgb(color)), error = function(e) FALSE)
    if (!is_color) {
      slice_abort(
        what = paste0("`color` must be a predictor in the model or a color; received ",
                      paste(format_value(color), collapse = ", "), "."),
        hint = paste0("The model's predictors are ", backticked(predictor_vars),
                      ". For a color, use one such as 'color = \"red\"'.")
      )
    }
    dots$col <- color
  }
  if (any(color_by %in% x_vars)) {
    others <- setdiff(predictor_vars, x_vars)
    slice_abort(
      what = paste0("`color` variable `", color_by, "` is on the x-axis, so it cannot ",
                    "also group the lines."),
      hint = if (length(others) > 0) {
        paste0("Use another predictor, such as 'color = \"", others[1], "\"'.")
      }
    )
  }

  # Extract original data (raw variables, not the model's transformed terms)
  orig_data <- slice_model_frame(model)

  # Error if that data has changed since the model was fitted
  check_slice_fit_data(model, orig_data, model_name)

  # Validate x-axis values are numeric
  env <- environment(formula(model))
  x_quo <- rlang::new_quosure(x_expr, env)
  y_quo <- rlang::new_quosure(y_expr, env)
  x_obs <- rlang::eval_tidy(x_quo, data = orig_data)
  if (!is.numeric(x_obs)) {
    slice_abort(
      what = paste0("`x_axis` must be numeric; the class \"", class(x_obs)[1],
                    "\" is not supported."),
      hint = "Choose a numeric variable or expression for the x-axis."
    )
  }

  # Values given for predictors, in `...` or in predict_vars
  given <- dots[names(dots) %in% predictor_vars & lengths(dots) > 0]
  given[names(predict_vars)] <- predict_vars
  check_predict_vars(given, model)
  plot_args <- dots[!names(dots) %in% predictor_vars]
  on_axis <- intersect(names(given), x_vars)
  if (length(on_axis) > 0) {
    slice_warn(
      what = paste0("The value given for ", backticked(on_axis),
                    " is ignored because it is on the x-axis."),
      hint = "The x-axis variable varies along the line and cannot be held."
    )
  }

  # A given value beats the grouping, as in geom_slice()
  pinned_var <- setdiff(color_by, names(given))
  band <- resolve_slice_band(band, given, predictor_vars, x_vars, pinned_var,
                             orig_data, fn = fn)

  # Every other predictor is held, at the values given or an imputed one
  other_vars <- setdiff(predictor_vars, c(x_vars, pinned_var, band$var))
  other_vals <- lapply(setNames(nm = other_vars), function(var) {
    if (!is.null(given[[var]])) coerce_like(given[[var]], orig_data[[var]], var)
    else impute_value(orig_data[[var]], var, fn = fn)
  })

  spec <- list(
    model = model, raw_data = orig_data, x_quo = x_quo, x_simple = x_simple,
    group_aes = if (length(pinned_var) > 0) list(colour = color_by) else list(),
    facet_vars = character(0), facet_layout = data.frame(PANEL = 1),
    held = other_vals, band = band,
    y_fn = resolve_y_fn(model, y_quo, back_transform)
  )

  # compute_slice_group() reads the x-axis from a ggplot2 scale; this stands in
  to_axis <- if (xlog) log10 else identity
  from_axis <- if (xlog) function(v) 10^v else identity
  x_drawn <- if (xlog) x_obs[!is.na(x_obs) & x_obs > 0] else x_obs
  x_scale <- list(
    is_discrete = function() FALSE,
    get_transformation = function() list(transform = to_axis, inverse = from_axis),
    dimension = function() to_axis(range(xlim %||% x_drawn, na.rm = TRUE))
  )

  # One set of lines per group, in the order of the variable's levels
  groups <- if (!is.null(color_by)) sort(unique(orig_data[[color_by]][!is.na(x_obs)]))
  n_combos <- max(prod(lengths(other_vals)), 1)
  lines_for <- function(g, spec) {
    rows <- if (is.null(groups)) rep(TRUE, length(x_obs)) else {
      !is.na(orig_data[[color_by]]) & orig_data[[color_by]] == groups[g]
    }
    rows <- rows & !is.na(x_obs) & (!xlog | x_obs > 0)
    if (!any(rows)) return(NULL)
    group_data <- data.frame(x = to_axis(x_obs[rows]), y = NA_real_, PANEL = 1, group = g)
    if (!is.null(groups)) group_data$colour <- groups[g]
    compute_slice_group(group_data, list(x = x_scale, y = NULL), spec,
                        n, interval, full_range)
  }
  line <- do.call(rbind, lapply(seq_len(max(length(groups), 1)), function(g) {
    drawn <- lines_for(g, spec)
    if (is.null(drawn)) return(NULL)
    out <- data.frame(
      x = from_axis(drawn$x),
      id = (g - 1) * n_combos + match(drawn$group, unique(drawn$group))
    )
    if (is.null(band)) out$fit <- drawn$y
    out$lwr <- drawn$ymin
    out$upr <- drawn$ymax
    out
  }))
  # As a factor, so a group with nothing to draw still keeps its place
  line$id <- factor(line$id, levels = seq_len(max(length(groups), 1) * n_combos))

  styled <- names(plot_args) %in% c("col", "lty", "lwd")
  styles <- slice_line_styles(groups, n_combos, plot_args[styled])

  # Label each line's right end with the values that differ between lines. A
  # band is labeled as the two lines that make its edges.
  label_held <- c(other_vals, if (!is.null(band)) setNames(list(band$values), band$var))
  several <- label_held[lengths(label_held) > 1]
  labels <- NULL
  if (length(several) > 0) {
    combos <- expand.grid(lapply(several, slice_value_text), stringsAsFactors = FALSE)
    label_values <- do.call(paste, c(unname(as.list(combos)), sep = "; "))
    label_text <- do.call(paste, c(Map(function(var, values) paste0(var, ": ", values),
                                       names(combos), combos), sep = "; "))
    label_spec <- spec
    label_spec$held <- label_held
    label_spec["band"] <- list(NULL)
    labels <- do.call(rbind, lapply(seq_len(max(length(groups), 1)), function(g) {
      drawn <- lines_for(g, label_spec)
      if (is.null(drawn)) return(NULL)
      ends <- lapply(split(drawn, drawn$group), function(one) {
        one <- one[is.finite(one$y), ]
        if (nrow(one) > 0) one[which.max(one$x), ] else one[NA_integer_, ]
      })
      ends <- do.call(rbind, ends)
      combo <- (seq_along(label_text) - 1) %% n_combos + 1
      data.frame(x = from_axis(ends$x), y = ends$y, text = label_text, value = label_values,
                 col = vapply(styles$lines[(g - 1) * n_combos + combo],
                              function(style) as.character(style$col), character(1)))
    }))
  }

  # Caption the held values, in the model's order. Imputed values are rounded
  # to 1 decimal; values the user gave are shown as they gave them.
  caption_parts <- vapply(intersect(predictor_vars, c(other_vars, band$var)), function(var) {
    values <- if (identical(var, band$var)) {
      paste(slice_value_text(band$values), collapse = " to ")
    } else if (is.null(given[[var]]) && is.numeric(other_vals[[var]])) {
      round(other_vals[[var]], 1)
    } else {
      paste(slice_value_text(other_vals[[var]]), collapse = ", ")
    }
    paste0(var, ": ", values)
  }, character(1))

  list(
    orig_data = orig_data,
    x_obs = x_obs,
    y_obs = rlang::eval_tidy(y_quo, data = orig_data),
    line = line,
    x_axis = x_axis,
    x_label = x_axis,
    y_name = y_name,
    y_label = y_axis %||% y_name,
    plot_args = plot_args[!styled],
    styles = styles,
    caption_text = paste(caption_parts, collapse = "; "),
    color_by = color_by,
    groups = groups,
    n_combos = n_combos,
    labels = labels,
    other_vars = other_vars,
    other_vals = other_vals
  )
}



# On captioning
  # Because Base R uses a "painter" system, subsequent text appears on top of
  # the previous text caption. One solution is place future captions below the
  # previous, but the plot size can't be adjusted (it was already painted).
  # The next idea is to access the previous caption and update it. However,
  # it is simply drawn on the plot and not accessible as an object. So, it
  # could be made into an object and each caption an environment variable. This
  # has two more problems. It doesn't reset with a new plot, and therefore will
  # bleed into future plots. Additionally, a white rectangle needs to be
  # painted on top of the existing text to accommodate the new text.
  # Possible probably. Complicated definitely.
  #
  # By default it is on for slice_2d, but off for add_slice_2d, because slice_2d
  # creates a fresh plot with nothing to overwrite.
