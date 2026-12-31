# scatter_3d() — the 3D counterpart of a geom_slice() plot.
#
# Architecture (geom_slice() in R/geom_slice.R is the model for all of it):
#
#   surface_mapping()   which variables are on the axes and which one colours
#                       the plot, from the user's aes() or chosen for them.
#   surface_spec()      the plan: what every predictor off the axes does. It is
#                       pinned by a colour, held, spanned by a band, or moved by
#                       a slider.
#   surface_list()      one entry per surface: its fixed values, colour and grid.
#   surface_heights()   the only place the model is evaluated. It returns the
#                       heights of everything drawn from a surface (the surface,
#                       its interval, its slice lines), so a slider stop is just
#                       another call to it.
#   scatter_3d()        turns those into plotly traces.
#
# Everything about *values* (imputing, coercing, bands, back-transforms) is
# geom_slice()'s own code, so the two functions cannot drift apart.

# ---------------------------------------------------------------------------
# Choosing the axes and the colour
# ---------------------------------------------------------------------------

# Predictors the formula turns into levels, such as cyl in factor(cyl). They may
# be numeric in the data, but predict() only accepts the values it was fitted to.
factored_predictors <- function(model) {
  predictors <- slice_predictors(model)
  terms <- names(model$xlevels)
  inside <- lapply(setdiff(terms, predictors), function(term) all.vars(str2lang(term)))
  intersect(predictors, c(terms, unlist(inside)))
}

check_surface_mapping <- function(mapping) {
  if (is.null(mapping)) return(aes())
  if (!inherits(mapping, "uneval")) {
    slice_abort(
      what = "`mapping` must be created by aes().",
      hint = "For example, 'mapping = aes(x = wt, y = hp)'."
    )
  }
  unused <- setdiff(names(mapping), c("x", "y", "z", "colour"))
  if (length(unused) > 0) {
    slice_warn(
      what = paste0("scatter_3d() does not use the `", unused[1], "` aesthetic, so it is ignored."),
      hint = "Use `x`, `y`, `z` or `color`, such as 'aes(x = wt, y = hp, color = factor(cyl))'."
    )
  }
  mapping
}

# Fill in the aesthetics the user left out. `reserved` holds the predictors they
# gave another job (predict_vars, band, slider), which are not up for choosing.
surface_mapping <- function(model, mapping, data, back_transform, reserved) {
  response <- formula(model)[[2]]
  response_vars <- all.vars(response)
  if (length(response_vars) != 1) {
    slice_abort(
      what = paste0("scatter_3d() needs a single response variable, but `",
                    expr_text(response), "` uses ", length(response_vars), "."),
      hint = "Use a model whose left-hand side is one variable, such as 'lm(z ~ x + y, data = your_data)'."
    )
  }
  if (is.null(mapping$z)) {
    mapping$z <- aes(z = !!surface_response(response, back_transform))$z
  }

  predictors <- slice_predictors(model)
  factored <- factored_predictors(model)
  used <- unlist(lapply(mapping[intersect(c("x", "y"), names(mapping))],
                        function(quo) all.vars(rlang::quo_get_expr(quo))))
  numeric <- Filter(function(v) is.numeric(data[[v]]), setdiff(predictors, factored))
  # Continuous predictors first: a few-valued one makes a better colour
  few_valued <- vapply(numeric, function(v) categorical_like(data[[v]]), logical(1))
  choices <- setdiff(numeric[order(numeric %in% reserved, few_valued)], used)
  needed <- setdiff(c("x", "y"), names(mapping))
  if (length(choices) < length(needed)) {
    slice_abort(
      what = paste0("scatter_3d() needs two numeric predictors for its axes, but the model has ",
                    length(numeric), "."),
      hint = "Use a model such as 'lm(z ~ x + y, data = your_data)', or reach for geom_slice() to show it in 2D."
    )
  }
  # Keep the formula's order: lm(z ~ x + y) puts x on x
  chosen <- intersect(predictors, choices[seq_along(needed)])
  for (i in seq_along(needed)) {
    mapping[[needed[i]]] <- aes(x = !!as.name(chosen[i]))$x
  }

  if (is.null(mapping$colour)) {
    candidates <- setdiff(predictors, c(used, chosen, reserved))
    candidates <- Filter(function(v) v %in% factored || categorical_like(data[[v]]), candidates)
    if (length(candidates) > 0) {
      var <- candidates[1]
      mapping$colour <- aes(colour = !!discrete_colour_expr(var, data[[var]]))$colour
      slice_inform(
        what = paste0("Coloured the plot by `", var, "` - one surface per level."),
        hint = paste0("To hold it at one value instead, use 'predict_vars = list(", var, " = ",
                      format_value(as_plain(data[[var]])[1]), ")'.")
      )
    }
  }
  mapping
}

# What the z-axis shows by default: the raw response, or the response as the
# model has it (log(y)) when predictions stay on the model's own scale. Either
# way the points and the surface share a scale.
surface_response <- function(response, back_transform) {
  if (is.name(response) || is.function(back_transform)) return(as.name(all.vars(response)))
  if (isFALSE(back_transform)) return(response)
  if (is.null(suppressMessages(get_inverse_function(response)))) {
    slice_inform(
      what = paste0("Could not infer the inverse of the model's response, so the z-axis shows `",
                    expr_text(response), "`."),
      hint = "To show the raw response, supply the inverse, such as 'back_transform = exp'."
    )
    return(response)
  }
  as.name(all.vars(response))
}

# One horizontal axis: the predictor behind it and the expression it shows.
surface_axis <- function(quo, name, model, data) {
  expr <- rlang::quo_get_expr(quo)
  var <- all.vars(expr)
  predictors <- setdiff(slice_predictors(model), factored_predictors(model))
  if (length(var) != 1 || !var %in% predictors || !is.numeric(data[[var]])) {
    slice_abort(
      what = paste0("The ", name, "-axis `", expr_text(expr), "` must use one numeric predictor from the model."),
      hint = paste0("The model's predictors are ",
                    paste0("`", slice_predictors(model), "`", collapse = ", "),
                    ". The response goes on the z-axis.")
    )
  }
  list(var = var, title = expr_text(expr),
       show = function(v) rlang::eval_tidy(quo, data = setNames(list(v), var)))
}

# ---------------------------------------------------------------------------
# The plan
# ---------------------------------------------------------------------------

as_plain <- function(v) if (is.factor(v)) as.character(v) else v

observed_values <- function(column) {
  if (is.factor(column)) return(factor(levels(droplevels(column)), levels = levels(column)))
  sort(unique(column))
}

# geom_slice()'s default, except that a numeric predictor inside factor() is
# held at its most common value: its mean is not a level the model knows.
surface_impute <- function(column, var, factored) {
  if (!is.numeric(column) || !var %in% factored) return(impute_value(column, var))
  as.numeric(as.character(impute_value(as.character(column), var)))
}

impute_quietly <- function(column, var) suppressMessages(impute_value(column, var))

# Resolve `slider` to the predictor it moves and the values it stops at.
surface_slider <- function(slider, predict_vars, free, data, factored) {
  if (is.null(slider) || isFALSE(slider)) return(NULL)
  if (length(free) == 0) {
    slice_abort(
      what = "`slider` has no predictor to move: the plot already shows all of them.",
      hint = "A slider moves a predictor that isn't on an axis; add one to the model."
    )
  }
  if (isTRUE(slider)) {
    slider <- free[1]
  } else if (!is.character(slider) || length(slider) != 1 || !slider %in% free) {
    slice_abort(
      what = "`slider` must be TRUE or the name of one predictor that isn't on an axis.",
      hint = paste0("Use one of ", paste0("`", free, "`", collapse = ", "), ", such as 'slider = \"", free[1], "\"'.")
    )
  }
  column <- data[[slider]]
  given <- predict_vars[[slider]]
  values <- if (length(given) > 1) {
    coerce_like(given, column, slider)
  } else if (slider %in% factored || categorical_like(column)) {
    observed_values(column)
  } else {
    seq(min(column, na.rm = TRUE), max(column, na.rm = TRUE), length.out = 11)
  }
  # Open where geom_slice() would hold it: at the given value, or the middle
  start <- if (is.numeric(column)) {
    target <- if (length(given) == 1) coerce_like(given, column, slider) else mean(column, na.rm = TRUE)
    which.min(abs(values - target))
  } else {
    match(given[1] %||% as_plain(impute_quietly(column, slider)), as_plain(values), nomatch = 1L)
  }
  list(var = slider, values = values, start = start)
}

# `slice` as a list of (axis, value) pairs, one per line to draw.
surface_slices <- function(slice, axes, data) {
  if (length(slice) == 0) return(list())
  vars <- c(x = axes$x$var, y = axes$y$var)
  numeric <- is.list(slice) && all(vapply(slice, function(v) is.numeric(v) && length(v) > 0, logical(1)))
  if (!numeric || is.null(names(slice)) || !all(names(slice) %in% vars)) {
    slice_abort(
      what = "`slice` must be a named list of values for the predictors on the axes.",
      hint = paste0("The axes show `", vars[["x"]], "` and `", vars[["y"]],
                    "`, so for example 'slice = list(", vars[["y"]], " = ",
                    format_value(mean(data[[vars[["y"]]]], na.rm = TRUE)), ")'.")
    )
  }
  pairs <- lapply(names(slice), function(var) {
    lapply(slice[[var]], function(value) {
      list(axis = names(vars)[vars == var], var = var, value = value)
    })
  })
  unlist(pairs, recursive = FALSE)
}

# Which predictor a colour pins, and to what in each level. NULL when the colour
# isn't a predictor's, or when a level mixes several of its values.
surface_pin <- function(colour, predictors, data) {
  if (is.null(colour$level) || !isTRUE(colour$var %in% predictors)) return(NULL)
  by_level <- split(data[[colour$var]], colour$level, drop = TRUE)
  values <- lapply(by_level, function(v) unique(v[!is.na(v)]))
  if (any(lengths(values) != 1)) return(NULL)
  list(var = colour$var, values = values)
}

# The colour aesthetic, evaluated: `level` when discrete, `value` when continuous.
surface_colour <- function(quo, data) {
  if (is.null(quo)) return(NULL)
  expr <- rlang::quo_get_expr(quo)
  value <- rlang::eval_tidy(quo, data = data)
  vars <- all.vars(expr)
  out <- list(title = expr_text(expr), var = if (length(vars) == 1) vars)
  if (is.numeric(value)) {
    out$value <- value
  } else {
    out$level <- droplevels(as.factor(value))
  }
  out
}

surface_spec <- function(model, mapping, data, predict_vars, band, slider, slice,
                         back_transform) {
  predictors <- slice_predictors(model)
  factored <- factored_predictors(model)
  axes <- list(x = surface_axis(mapping$x, "x", model, data),
               y = surface_axis(mapping$y, "y", model, data))
  axis_vars <- c(axes$x$var, axes$y$var)
  if (axis_vars[1] == axis_vars[2]) {
    slice_abort(
      what = paste0("`", axis_vars[1], "` is on both the x-axis and the y-axis."),
      hint = "Map a different predictor to each, such as 'aes(x = wt, y = hp)'."
    )
  }
  on_axis <- intersect(names(predict_vars), axis_vars)
  if (length(on_axis) > 0) {
    slice_warn(
      what = paste0("`predict_vars` value for `", on_axis[1], "` is ignored because it is on an axis."),
      hint = paste0("To mark it on the surface, use 'slice = list(", on_axis[1], " = ",
                    format_value(predict_vars[[on_axis[1]]][1]), ")'.")
    )
    predict_vars[on_axis] <- NULL
  }

  # Highest priority first: slider, then predict_vars, then colour, as in
  # build_slice_spec()
  free <- setdiff(predictors, axis_vars)
  slider <- surface_slider(slider, predict_vars, free, data, factored)
  predict_vars[slider$var] <- NULL
  colour <- surface_colour(mapping$colour, data)
  pin <- surface_pin(colour, setdiff(free, c(slider$var, names(predict_vars))), data)
  band <- resolve_slice_band(band, predict_vars, predictors, axis_vars,
                             c(pin$var, slider$var), data)

  held <- list()
  for (var in setdiff(free, c(slider$var, pin$var))) {
    held[[var]] <- if (identical(var, band$var)) {
      band$values
    } else if (!is.null(predict_vars[[var]])) {
      coerce_like(predict_vars[[var]], data[[var]], var)
    } else {
      surface_impute(data[[var]], var, factored)
    }
  }

  z_fn <- resolve_y_fn(model, mapping$z, back_transform)
  list(
    model = model, data = data, axes = axes, colour = colour, pin = pin,
    held = held, band = band, slider = slider,
    slices = surface_slices(slice, axes, data),
    z_title = expr_text(rlang::quo_get_expr(mapping$z)),
    z = rlang::eval_tidy(mapping$z, data = data),
    z_fn = z_fn
  )
}

# ---------------------------------------------------------------------------
# Surfaces and their heights
# ---------------------------------------------------------------------------

# One entry per surface: a colour level crossed with every combination of held
# values, each over its own level's data range (or the whole plot's).
surface_list <- function(spec, n, full_range) {
  combos <- expand.grid(spec$held, KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
  if (length(spec$held) == 0) combos <- data.frame(row.names = 1)
  several <- names(spec$held)[lengths(spec$held) > 1]
  levels <- if (is.null(spec$pin)) NA else names(spec$pin$values)

  surfaces <- list()
  for (level in levels) {
    rows <- if (is.na(level) || full_range) spec$data else {
      spec$data[which(spec$colour$level == level), , drop = FALSE]
    }
    grid <- lapply(spec$axes, function(axis) {
      range <- range(rows[[axis$var]], na.rm = TRUE)
      seq(range[1], range[2], length.out = n)
    })
    # A slice outside this surface would float beside it
    slices <- Filter(function(slice) {
      slice$value >= min(grid[[slice$axis]]) && slice$value <= max(grid[[slice$axis]])
    }, spec$slices)
    for (i in seq_len(nrow(combos))) {
      fixed <- lapply(setNames(names(combos), names(combos)), function(v) combos[[v]][i])
      if (!is.na(level)) fixed[[spec$pin$var]] <- spec$pin$values[[level]]
      held <- vapply(several, function(v) {
        paste(v, "=", format_value(as_plain(fixed[[v]])))
      }, character(1))
      surfaces[[length(surfaces) + 1]] <- list(
        level = level, fixed = fixed, x = grid$x, y = grid$y, slices = slices,
        label = paste(c(if (!is.na(level)) level, held), collapse = ", ")
      )
    }
  }
  surfaces
}

# Predicted z at raw predictor values, in the z-axis's units: a data frame of
# fit, and lwr and upr when there's an interval.
surface_predict <- function(spec, newdata, fixed, interval = "none") {
  for (var in names(fixed)) newdata[[var]] <- fixed[[var]]
  p <- tryCatch(
    predict(spec$model, newdata = newdata, interval = interval),
    error = function(e) {
      slice_abort(
        what = paste0("scatter_3d() could not evaluate the model: ", conditionMessage(e)),
        hint = "Check that `predict_vars` values match the model's variable types."
      )
    }
  )
  if (!is.matrix(p)) return(data.frame(fit = spec$z_fn(unname(p))))
  lwr <- spec$z_fn(unname(p[, "lwr"]))
  upr <- spec$z_fn(unname(p[, "upr"]))
  # A decreasing back-transform such as 1/y swaps the edges
  data.frame(fit = spec$z_fn(unname(p[, "fit"])), lwr = pmin(lwr, upr), upr = pmax(lwr, upr))
}

# The heights of everything drawn from one surface, in trace order: the surface
# and its interval as [y, x] matrices, then a vector per slice line.
surface_heights <- function(spec, surface, interval, stop = NULL) {
  fixed <- surface$fixed
  if (!is.null(stop)) fixed[[spec$slider$var]] <- stop
  vars <- c(spec$axes$x$var, spec$axes$y$var)
  # expand.grid() varies x fastest, so predictions fill an [x, y] matrix column
  # by column; plotly wants [y, x]
  grid <- setNames(expand.grid(surface$x, surface$y, KEEP.OUT.ATTRS = FALSE), vars)
  sheets <- lapply(surface_predict(spec, grid, fixed, interval), function(z) {
    t(matrix(z, nrow = length(surface$x)))
  })
  lines <- lapply(surface$slices, function(slice) {
    surface_predict(spec, setNames(surface_slice_path(surface, slice), vars), fixed)$fit
  })
  c(unname(sheets), lines)
}

# The raw x and y along a slice line: one axis stays at the slice's value.
surface_slice_path <- function(surface, slice) {
  path <- if (slice$axis == "x") {
    list(x = slice$value, y = surface$y)
  } else {
    list(x = surface$x, y = slice$value)
  }
  data.frame(path)
}

# ---------------------------------------------------------------------------
# Colours and text
# ---------------------------------------------------------------------------

as_hex <- function(colors) {
  grDevices::rgb(t(grDevices::col2rgb(colors)), maxColorValue = 255)
}

# `k` distinct colours: ggplot2's default hues, so a 2D and a 3D plot of one
# model match, or the user's own. Two colours for three levels are blended.
discrete_colors <- function(k, colors = NULL) {
  if (is.null(colors)) {
    return(grDevices::hcl(h = seq(15, 375, length.out = k + 1)[seq_len(k)], c = 100, l = 65))
  }
  if (length(colors) >= k) return(as_hex(colors[seq_len(k)]))
  grDevices::colorRampPalette(as_hex(colors))(k)
}

# A plotly colorscale needs stops at both 0 and 1, so a single colour becomes a
# flat two-stop ramp.
as_colorscale <- function(colors) {
  ramp <- as_hex(colors)
  if (length(ramp) == 1) ramp <- rep(ramp, 2)
  Map(function(stop, color) list(stop, color), seq(0, 1, length.out = length(ramp)), ramp) |>
    unname()
}

# plotly text is HTML
escape_html <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  gsub(">", "&gt;", x, fixed = TRUE)
}

# The equation and held values, as geom_slice_subtitle() words them. Values the
# legend or the slider already shows are left out.
surface_subtitle <- function(spec) {
  lines <- lm_equation(spec$model)
  held <- lapply(spec$held[lengths(spec$held) == 1], as_plain)
  if (length(held) > 0) lines <- c(lines, slice_subtitle_held_line(held))
  if (!is.null(spec$band)) lines <- c(lines, slice_subtitle_band_line(spec$band))
  unlist(lapply(lines, strwrap, width = 90, exdent = 4))
}

# ---------------------------------------------------------------------------
# Drawing
# ---------------------------------------------------------------------------

# Colour means one thing per plot: the colour aesthetic's levels, or which
# surface is which, or a gradient on the points alone. A lone surface is
# skyblue, as geom_slice() draws its line.
color_surfaces <- function(surfaces, spec, colors) {
  palette <- if (!is.null(spec$pin)) {
    levels <- levels(spec$colour$level)
    discrete_colors(length(levels), colors)[match(vapply(surfaces, `[[`, "", "level"), levels)]
  } else if (surfaces_carry_color(spec, surfaces)) {
    discrete_colors(length(surfaces), colors)
  } else {
    rep(as_hex("skyblue"), length(surfaces))
  }
  Map(function(surface, color) c(surface, color = color), surfaces, palette)
}

# TRUE when nothing else on the plot uses colour, so it can tell surfaces apart.
surfaces_carry_color <- function(spec, surfaces) {
  length(surfaces) > 1 && is.null(spec$colour)
}

surface_hover <- function(spec, heading) {
  titles <- escape_html(c(spec$axes$x$title, spec$axes$y$title, spec$z_title))
  paste0(if (nzchar(heading)) paste0("<b>", heading, "</b><br>"),
         titles[1], ": %{x:.4~g}<br>", titles[2], ": %{y:.4~g}<br>",
         titles[3], ": %{z:.4~g}<extra></extra>")
}

# One plotly trace per element of surface_heights(), in the same order.
add_surfaces <- function(plot, spec, surfaces, interval, stop, opacity) {
  x_axis <- spec$axes$x
  y_axis <- spec$axes$y
  sheets <- c("", if (interval != "none") paste(c("lower", "upper"), interval, "limit"))
  for (i in seq_along(surfaces)) {
    surface <- surfaces[[i]]
    heights <- surface_heights(spec, surface, interval, stop)
    pinned <- !is.na(surface$level)
    group <- if (pinned) surface$level else paste("surface", i)
    label <- escape_html(surface$label)
    for (j in seq_along(sheets)) {
      heading <- c(label, sheets[j])
      plot <- add_trace(
        plot, type = "surface",
        x = x_axis$show(surface$x), y = y_axis$show(surface$y), z = heights[[j]],
        opacity = if (j == 1) opacity else opacity / 2.5,
        colorscale = as_colorscale(surface$color), showscale = FALSE,
        name = label, legendgroup = group,
        # Points stand for a colour level in the legend; other surfaces stand
        # for themselves
        showlegend = j == 1 && !pinned && length(surfaces) > 1,
        hovertemplate = surface_hover(spec, paste(heading[nzchar(heading)], collapse = ", "))
      )
    }
    for (k in seq_along(surface$slices)) {
      slice <- surface$slices[[k]]
      path <- surface_slice_path(surface, slice)
      darker <- grDevices::adjustcolor(surface$color, red.f = 0.55, green.f = 0.55, blue.f = 0.55)
      plot <- add_trace(
        plot, type = "scatter3d", mode = "lines",
        x = x_axis$show(path$x), y = y_axis$show(path$y), z = heights[[length(sheets) + k]],
        line = list(color = darker, width = 7),
        name = label, legendgroup = group, showlegend = FALSE,
        hovertemplate = surface_hover(
          spec, escape_html(paste("slice at", slice$var, "=", format_value(slice$value)))
        )
      )
    }
  }
  plot
}

# The data, one trace per colour level, and its residuals. Sharing the level's
# legend group means a click on the legend hides a level's points and surface
# together.
add_points <- function(plot, spec, surfaces, colors, residuals) {
  data <- spec$data
  points <- data.frame(x = spec$axes$x$show(data[[spec$axes$x$var]]),
                       y = spec$axes$y$show(data[[spec$axes$y$var]]),
                       z = spec$z, name = escape_html(rownames(data)))
  points$shade <- spec$colour$value %||% spec$z
  if (residuals) points$fit <- surface_predict(spec, data, fixed = list())$fit

  points$level <- spec$colour$level
  # A row missing a coordinate has no place on the plot; plotly would drop it
  # with a warning of its own
  points <- points[stats::complete.cases(points[c("x", "y", "z")]), ]

  levels <- levels(spec$colour$level)
  grouped <- length(levels) > 0
  dark <- "#444444"
  flat <- if (grouped) {
    discrete_colors(length(levels), colors)
  } else if (surfaces_carry_color(spec, surfaces)) {
    dark
  }
  by_level <- if (grouped) split(points, points$level) else list(points)
  for (i in seq_along(by_level)) {
    rows <- by_level[[i]]
    group <- if (grouped) levels[i] else "points"
    # Shading goes through marker$colorscale, not plot_ly()'s `color`/`colors`:
    # those build a plot-level scale that plotly then tries to apply to every
    # trace, and plotly_build() warns when it reaches a surface.
    marker <- if (!is.null(flat)) {
      list(size = 4, color = flat[i])
    } else {
      list(size = 4, color = ~shade, showscale = TRUE,
           colorscale = as_colorscale(colors %||% c("blue", "yellow")),
           colorbar = list(title = spec$colour$title %||% spec$z_title))
    }
    plot <- add_markers(
      plot, data = rows, x = ~x, y = ~y, z = ~z, text = ~name,
      type = "scatter3d", mode = "markers", marker = marker,
      name = escape_html(group), legendgroup = group, showlegend = grouped,
      hovertemplate = surface_hover(spec, "%{text}")
    )
    if (residuals) {
      gap <- rep(NA, nrow(rows)) # breaks the line between one point and the next
      plot <- add_trace(
        plot, type = "scatter3d", mode = "lines", inherit = FALSE,
        x = c(rbind(rows$x, rows$x, gap)), y = c(rbind(rows$y, rows$y, gap)),
        z = c(rbind(rows$z, rows$fit, gap)),
        line = list(color = if (grouped) flat[i] else dark, width = 2),
        name = "residuals", legendgroup = group, showlegend = FALSE, hoverinfo = "skip"
      )
    }
  }
  plot
}

# plotly's own slider. Each step swaps in the heights computed for that stop, so
# the widget needs no JavaScript of Applr's.
slider_control <- function(slider, stops) {
  traces <- as.list(seq_along(stops[[1]]) - 1L)
  list(
    active = slider$start - 1L,
    currentvalue = list(prefix = paste0(escape_html(slider$var), " = ")),
    pad = list(t = 10),
    steps = lapply(seq_along(stops), function(i) {
      value <- as_plain(slider$values[i])
      list(method = "restyle", args = list(list(z = stops[[i]]), traces),
           label = if (is.numeric(value)) format_value(value) else escape_html(value))
    })
  )
}

# ---------------------------------------------------------------------------
# User-facing function
# ---------------------------------------------------------------------------

#' Plot a linear model as an interactive 3D surface
#'
#' `scatter_3d()` draws a fitted [lm()] as a surface you can turn, over the data
#' it was fitted to. Two numeric predictors go on the horizontal axes and the
#' response goes up. It is the 3D counterpart of a [geom_slice()] plot, and
#' treats the predictors that aren't on an axis the same way:
#'
#' - Variables named in `predict_vars` are held at your chosen values.
#' - The predictor behind `aes(color = )` is pinned to each level's own value:
#'   one surface per level, over that level's own data range.
#' - The `slider` predictor moves when you drag its slider.
#' - Anything left over is *imputed* (mean for numeric, most common value for
#'   factor/character), with a console message naming the value used.
#'
#' If you don't choose them, the first two continuous predictors become the axes,
#' and the first predictor that groups into a few levels (non-numeric, or numeric
#' with at most five distinct values) becomes the colour.
#'
#' A transformed response, as in `lm(log(y) ~ x1 + x2)`, is back-transformed onto
#' the raw response, so the surface and the points share one scale.
#'
#' @param model A linear model fitted by [lm()] with at least two numeric
#'   predictors.
#' @param n Number of grid points along each horizontal axis (default 50).
#'   Larger values give a smoother surface and a larger plot.
#' @param colors Character vector of colors. When the plot is coloured by groups,
#'   one per group; otherwise a gradient for the points, from low to high.
#' @param mapping Aesthetics created with [ggplot2::aes()]: `x` and `y` choose the
#'   predictors on the axes, `color` groups or shades the points, and `z` is the
#'   response. Each axis may be an expression of one variable, such as
#'   `aes(x = log(disp))`.
#' @param predict_vars A named list of values at which to hold predictors that
#'   aren't on an axis, such as `predict_vars = list(hp = 110)`. Several values
#'   draw one surface per value, and several such variables are crossed.
#' @param interval Draw the edges of an interval as two fainter surfaces: `"none"`
#'   (default), `"confidence"` or `"prediction"`. Cannot be combined with `band`.
#' @param band Draw the reach of one predictor as two surfaces, one at each end of
#'   its range. Takes the same values as in [geom_slice()].
#' @param slider The name of a predictor to move with a slider, or `TRUE` to
#'   choose the first one that isn't on an axis. It stops at the values given in
#'   `predict_vars` if there are several, at each value of a predictor with only a
#'   few, and otherwise at 11 even steps across its range.
#' @param slice A named list of values for the predictors on the axes, such as
#'   `slice = list(hp = 110)`. Each value draws a line on the surface: the same
#'   line [geom_slice()] draws in 2D. A surface that doesn't reach the value gets
#'   no line.
#' @param residuals If `TRUE`, join each point to its own prediction. Needs every
#'   predictor to be on an axis or pinned by the colour, because otherwise the
#'   surface isn't the point's own prediction.
#' @param back_transform How to map predictions onto the z-axis when the model's
#'   response is transformed. Default `NULL` (and `TRUE`) detects it from the
#'   formula; a one-argument function (e.g. `exp`) or a name (as in
#'   [geom_slice()]) applies that transformation; `FALSE` shows both the points
#'   and the surface on the model's own scale.
#' @param full_range If `TRUE`, every surface spans the whole plot instead of
#'   stopping at its own group's data range.
#' @param opacity How solid the surfaces are, from 0 to 1 (default 0.6).
#' @param subtitle If `TRUE` (default), describe the model above the plot: its
#'   equation and any held values.
#'
#' @returns A plotly object (an interactive 3D plot). When printed — e.g. at
#'   the console or in RStudio — it renders in the Viewer pane.
#'
#' @seealso [geom_slice()] for the 2D view of the same model, and
#'   [autoplot.lm()], whose `type = "3d"` calls this function.
#'
#' @examples
#' if (interactive()) {
#'   # Transformed terms graph over their raw predictors
#'   model <- lm(mpg ~ wt + I(wt^2) + hp, data = mtcars)
#'   scatter_3d(model, residuals = TRUE)
#'
#'   # The line geom_slice() would draw at hp = 110, on the surface it cuts
#'   scatter_3d(model, slice = list(hp = 110))
#'
#'   # A categorical predictor becomes one surface per level
#'   scatter_3d(lm(Sepal.Length ~ Sepal.Width * Species + Petal.Length, iris))
#'
#'   # More predictors: hold them, or move one with a slider
#'   bigger <- lm(mpg ~ wt * qsec + hp, data = mtcars)
#'   scatter_3d(bigger, mapping = ggplot2::aes(x = wt, y = qsec),
#'              predict_vars = list(hp = 110))
#'   scatter_3d(bigger, mapping = ggplot2::aes(x = wt, y = qsec), slider = "hp")
#' }
#'
#' @importFrom plotly plot_ly add_markers add_trace layout
#'
#' @export
scatter_3d <- function(model, n = 50, colors = NULL, mapping = NULL,
                       predict_vars = list(), interval = "none", band = FALSE,
                       slider = NULL, slice = list(), residuals = FALSE,
                       back_transform = NULL, full_range = FALSE,
                       opacity = 0.6, subtitle = TRUE) {
  check_slice_model(model, "scatter_3d")
  mapping <- check_surface_mapping(mapping)
  check_predict_vars(predict_vars, model)
  if (!is.numeric(n) || length(n) != 1 || is.na(n) || n < 2) {
    slice_abort(what = "`n` must be a single number of at least 2.", hint = "For example, 'n = 50'.")
  }
  interval <- check_slice_interval(interval)
  band <- check_slice_band(band, interval, "scatter_3d() plot")
  back_transform <- check_back_transform(back_transform)

  data <- slice_full_data(model)
  reserved <- c(names(predict_vars), Filter(is.character, list(band, slider)))
  mapping <- surface_mapping(model, mapping, data, back_transform, unlist(reserved))
  spec <- surface_spec(model, mapping, data, predict_vars, band, slider, slice,
                       back_transform)
  surfaces <- surface_list(spec, n, full_range)
  for (slice in setdiff(spec$slices, unlist(lapply(surfaces, `[[`, "slices"), recursive = FALSE))) {
    slice_warn(
      what = paste0("No slice is drawn at `", slice$var, "` = ", format_value(slice$value),
                    ", because no surface reaches it."),
      hint = paste0("The data runs from ", format_value(min(data[[slice$var]], na.rm = TRUE)), " to ",
                    format_value(max(data[[slice$var]], na.rm = TRUE)), ".")
    )
  }

  if (residuals && (length(spec$held) > 0 || !is.null(spec$slider))) {
    slice_warn(
      what = paste0("Residuals are not drawn, because the surface holds `",
                    c(names(spec$held), spec$slider$var)[1],
                    "` at one value and so isn't each point's own prediction."),
      hint = "Use a model whose predictors are all on the axes or pinned by 'aes(color = ...)'."
    )
    residuals <- FALSE
  }

  surfaces <- color_surfaces(surfaces, spec, colors)
  start <- spec$slider$values[spec$slider$start]
  # The model's traces come first, so a slider can address them as 0, 1, 2, ...
  plot <- plot_ly() |>
    add_surfaces(spec, surfaces, interval, start, opacity) |>
    add_points(spec, surfaces, colors, residuals)

  z_axis <- list(title = spec$z_title)
  sliders <- NULL
  if (!is.null(spec$slider)) {
    stops <- lapply(seq_along(spec$slider$values), function(i) {
      unlist(lapply(surfaces, surface_heights, spec = spec, interval = interval,
                    stop = spec$slider$values[i]), recursive = FALSE)
    })
    # A fixed z-axis: otherwise it rescales at each stop and hides the movement
    z_range <- range(unlist(stops), spec$z, na.rm = TRUE, finite = TRUE)
    z_axis$range <- z_range + c(-0.04, 0.04) * diff(z_range)
    sliders <- list(slider_control(spec$slider, stops))
  }

  title <- if (subtitle) surface_subtitle(spec)
  layout(
    plot,
    title = list(text = paste(escape_html(title), collapse = "<br>"), x = 0.02,
                 xanchor = "left", y = 0.98, yanchor = "top", font = list(size = 13)),
    margin = list(t = 20 + 17 * length(title)),
    legend = list(title = list(text = escape_html(spec$colour$title %||% ""))),
    scene = list(
      xaxis = list(title = spec$axes$x$title),
      yaxis = list(title = spec$axes$y$title),
      zaxis = z_axis,
      aspectmode = "cube",
      # plotly's default view crops the nearest corner
      camera = list(eye = list(x = 1.5, y = 1.5, z = 1.1), center = list(x = 0, y = 0, z = -0.1))
    ),
    sliders = sliders
  )
}
