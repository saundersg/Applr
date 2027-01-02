# scatter_3d() — the 3D counterpart of a geom_slice() plot.
#
# Architecture (geom_slice() in R/geom_slice.R is the model for all of it):
#
#   surface_mapping()   which variables are on the axes and which one colours
#                       the plot, from the user's formulas or chosen for
#                       them.
#   surface_spec()      the plan: what every predictor off the axes does. It is
#                       pinned by a colour, held, or spanned by a band.
#   surface_list()      one entry per surface: its fixed values, colour and grid.
#   surface_heights()   the only place the model is evaluated. It returns the
#                       heights of everything drawn from a surface (the surface,
#                       its interval or band, its slices).
#   scatter_3d()        turns those into plotly traces.
#
# Everything about *values* (imputing, coercing, bands, back-transforms) is
# geom_slice()'s own code, so the two functions cannot drift apart.

# ---------------------------------------------------------------------------
# Arguments
# ---------------------------------------------------------------------------

# Other spellings of scatter_3d()'s arguments: British, singular and plural.
SURFACE_ARG_ALIASES <- c(
  colour = "color", colours = "colors", predict_var = "predict_vars",
  intervals = "interval", bands = "band", slices = "slice",
  slice_colors = "slice_color", slice_colour = "slice_color", slice_colours = "slice_color",
  surfaces = "surface", residual = "residuals", shadows = "shadow", labels = "label",
  fullrange = "full_range"
)

canonical_args <- function(names) {
  known <- names %in% names(SURFACE_ARG_ALIASES)
  names[known] <- SURFACE_ARG_ALIASES[names[known]]
  names
}

# Move what the user gave under another spelling into the argument itself. It
# stays unevaluated, like any argument, so surface_quosure() can still catch a
# missing `~`.
use_arg_aliases <- function(call, env) {
  given <- names(call$...) %||% rep("", length(call$...))
  arg <- canonical_args(given)
  for (i in seq_along(given)) {
    if (!given[i] %in% names(SURFACE_ARG_ALIASES)) {
      known <- setdiff(names(formals(scatter_3d)), "...")
      distance <- utils::adist(given[i], known)
      slice_abort(
        what = if (nzchar(given[i])) {
          paste0("scatter_3d() has no argument `", given[i], "`.")
        } else {
          "scatter_3d() was given more unnamed arguments than it takes."
        },
        hint = if (!nzchar(given[i])) {
          "Name them, such as 'slice = list(hp = 110)'."
        } else if (min(distance) <= 2) {
          paste0("Did you mean `", known[which.min(distance)], "`?")
        } else {
          "See '?scatter_3d' for the arguments it takes."
        }
      )
    }
    if (arg[i] %in% c(names(call), arg[-i])) {
      slice_abort(
        what = paste0("`", arg[i], "` was given twice, once as `", given[i], "`."),
        hint = "They are the same argument; use only one."
      )
    }
  }
  lapply(seq_along(given), function(i) {
    force(i)
    delayedAssign(arg[i], eval(call("...elt", i), env), assign.env = env)
  })
}

# `shadow` and `label` take TRUE (everything), FALSE, or the names of some parts.
check_surface_parts <- function(value, arg, parts) {
  if (isTRUE(value)) return(parts)
  if (isFALSE(value) || is.null(value)) return(character())
  aliases <- c(surfaces = "surface", slices = "slice", points = "point", bands = "band",
               predict_var = "predict_vars")
  value <- unlist(value)
  known <- value %in% names(aliases)
  value[known] <- aliases[value[known]]
  if (!is.character(value) || !all(value %in% parts)) {
    slice_abort(
      what = paste0("`", arg, "` must be TRUE, FALSE, or any of ", paste0('"', parts, '"', collapse = ", "), "."),
      hint = paste0("For example, '", arg, " = c(\"", parts[1], "\", \"", parts[2], "\")'.")
    )
  }
  unique(value)
}

# One colour per slice, or NULL to leave slices in their surface's colour.
surface_slice_colors <- function(slice_color, k) {
  if (isFALSE(slice_color) || is.null(slice_color) || k == 0) return(NULL)
  if (isTRUE(slice_color)) return(discrete_colors(k))
  tryCatch(
    {
      stopifnot(is.character(slice_color), !is.na(slice_color))
      discrete_colors(k, slice_color)
    },
    error = function(e) {
      slice_abort(
        what = "`slice_color` must be TRUE, FALSE, or a vector of colors.",
        hint = "For example, 'slice_color = TRUE' or 'slice_color = c(\"red\", \"orange\")'."
      )
    }
  )
}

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

# The variables are plotly-style formulas, `x = ~wt`. Inside, each is a quosure,
# as in an aes(), which is what geom_slice()'s helpers read.
surface_quosure <- function(formula, arg) {
  # Without its `~`, a column name is an object that doesn't exist
  formula <- tryCatch(formula, error = function(e) NA)
  if (is.null(formula)) return(NULL)
  if (!rlang::is_formula(formula, lhs = FALSE)) {
    example <- c(x = "~wt", y = "~hp", z = "~mpg", color = "~factor(cyl)")[[arg]]
    slice_abort(
      what = paste0("`", arg, "` must be a formula."),
      hint = paste0("Put a `~` before the variable, such as '", arg, " = ", example, "'.")
    )
  }
  rlang::new_quosure(formula[[2]], environment(formula))
}

# The other way round, for autoplot(): aes(x = wt) becomes list(x = ~wt).
aes_to_formulas <- function(mapping) {
  if (is.null(mapping)) return(list())
  names(mapping)[names(mapping) == "colour"] <- "color"
  unused <- setdiff(names(mapping), c("x", "y", "z", "color"))
  if (length(unused) > 0) {
    slice_warn(
      what = paste0("A 3D plot does not use the `", unused[1], "` aesthetic, so it is ignored."),
      hint = "Use `x`, `y`, `z` or `color`, such as 'aes(x = wt, y = hp, color = factor(cyl))'."
    )
  }
  lapply(unclass(mapping)[setdiff(names(mapping), unused)], function(quo) {
    # aes() leaves a constant as it is
    if (!rlang::is_quosure(quo)) quo <- rlang::new_quosure(quo, emptyenv())
    rlang::new_formula(NULL, rlang::quo_get_expr(quo), env = rlang::quo_get_env(quo))
  })
}

# Fill in the variables the user left out. `reserved` holds the predictors they
# gave another job (predict_vars, band), which are not up for choosing.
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
    mapping$z <- rlang::quo(!!surface_response(response, back_transform))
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
    mapping[[needed[i]]] <- rlang::quo(!!as.name(chosen[i]))
  }

  if (is.null(mapping$colour)) {
    candidates <- setdiff(predictors, c(used, chosen, reserved))
    candidates <- Filter(function(v) v %in% factored || categorical_like(data[[v]]), candidates)
    if (length(candidates) > 0) {
      var <- candidates[1]
      mapping$colour <- rlang::quo(!!discrete_colour_expr(var, data[[var]]))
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
  if (!is.numeric(column) || !var %in% factored) return(impute_value(column, var, fn = "scatter_3d"))
  as.numeric(as.character(impute_value(as.character(column), var)))
}

impute_quietly <- function(column, var) suppressMessages(impute_value(column, var, fn = "scatter_3d"))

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

# The colour variable, evaluated: `level` when discrete, `value` when continuous.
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

surface_spec <- function(model, mapping, data, predict_vars, band, slice,
                         back_transform) {
  predictors <- slice_predictors(model)
  factored <- factored_predictors(model)
  axes <- list(x = surface_axis(mapping$x, "x", model, data),
               y = surface_axis(mapping$y, "y", model, data))
  axis_vars <- c(axes$x$var, axes$y$var)
  if (axis_vars[1] == axis_vars[2]) {
    slice_abort(
      what = paste0("`", axis_vars[1], "` is on both the x-axis and the y-axis."),
      hint = "Map a different predictor to each, such as 'x = ~wt, y = ~hp'."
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

  # predict_vars beats colour, as in build_slice_spec()
  free <- setdiff(predictors, axis_vars)
  colour <- surface_colour(mapping$colour, data)
  pin <- surface_pin(colour, setdiff(free, names(predict_vars)), data)
  band <- resolve_slice_band(band, predict_vars, predictors, axis_vars, pin$var, data)

  held <- list()
  for (var in setdiff(free, c(pin$var, band$var))) {
    held[[var]] <- if (!is.null(predict_vars[[var]])) {
      coerce_like(predict_vars[[var]], data[[var]], var)
    } else {
      surface_impute(data[[var]], var, factored)
    }
  }

  z_fn <- resolve_y_fn(model, mapping$z, back_transform)
  list(
    model = model, data = data, axes = axes, colour = colour, pin = pin,
    held = held, band = band,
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
# values, each over its own level's data range (or the whole plot's). `chosen` holds
# the values that tell it from the others, and `first` marks one per level.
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
      surfaces[[length(surfaces) + 1]] <- list(
        level = level, fixed = fixed, chosen = fixed[several],
        x = grid$x, y = grid$y, slices = slices, first = i == 1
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

# The heights of everything drawn from one surface:
#   sheets  [y, x] matrices: the surface, then its interval's lower and upper
#           edges; or, for a band, one sheet at each end of its range.
#   cuts    what each slice cuts out of them: the `middle` line on the surface,
#           and the two `edges` of its interval or band. A band has no middle.
surface_heights <- function(spec, surface, interval) {
  vars <- c(spec$axes$x$var, spec$axes$y$var)
  # expand.grid() varies x fastest, so predictions fill an [x, y] matrix column
  # by column; plotly wants [y, x]
  grid <- setNames(expand.grid(surface$x, surface$y, KEEP.OUT.ATTRS = FALSE), vars)
  as_sheet <- function(z) t(matrix(z, nrow = length(surface$x)))

  ends <- if (is.null(spec$band)) list(NULL) else as.list(spec$band$values)
  # A list of columns: the fit and its interval, or the fit at each end
  columns <- function(newdata) {
    unname(unlist(lapply(ends, function(end) {
      fixed <- surface$fixed
      if (!is.null(end)) fixed[[spec$band$var]] <- end
      as.list(surface_predict(spec, newdata, fixed, interval))
    }), recursive = FALSE))
  }
  cuts <- lapply(surface$slices, function(slice) {
    path <- surface_slice_path(surface, slice)
    z <- columns(setNames(path, vars))
    list(slice = slice, path = path,
         middle = if (is.null(spec$band)) z[[1]],
         edges = if (length(z) > 1) utils::tail(z, 2))
  })
  list(sheets = lapply(columns(grid), as_sheet), cuts = cuts)
}

# The wall that closes the gap between two sheets, as a surface of its own: two
# rows, one along each sheet's rim.
surface_wall <- function(surface, from, to) {
  nx <- length(surface$x)
  ny <- length(surface$y)
  rim <- rbind(cbind(1, seq_len(nx)), cbind(seq_len(ny), nx),
               cbind(ny, rev(seq_len(nx))), cbind(rev(seq_len(ny)), 1))
  twice <- function(v) rbind(v, v, deparse.level = 0)
  list(x = twice(surface$x[rim[, 2]]), y = twice(surface$y[rim[, 1]]),
       z = rbind(from[rim], to[rim]))
}

# The raw x and y along a slice: one axis stays at the slice's value.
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

# The equation and held values, as geom_slice_subtitle() words them, and the
# slices. Values the legend or a label already shows are left out.
surface_subtitle <- function(spec, label) {
  lines <- lm_equation(spec$model)
  held <- spec$held
  if ("predict_vars" %in% label) held <- held[lengths(held) == 1]
  if (length(held) > 0) lines <- c(lines, slice_subtitle_held_line(lapply(held, as_plain)))
  if (!is.null(spec$band)) lines <- c(lines, slice_subtitle_band_line(spec$band))
  if (length(spec$slices) > 0 && !"slice" %in% label) lines <- c(lines, slice_heading(spec$slices))
  unlist(lapply(lines, strwrap, width = 90, exdent = 4))
}

# ---------------------------------------------------------------------------
# Drawing
# ---------------------------------------------------------------------------

# Colour means what it does in a geom_slice() plot: the colour variable's levels,
# and nothing else. Every other surface is skyblue, told apart by its label.
color_surfaces <- function(surfaces, spec, colors) {
  levels <- levels(spec$colour$level)
  palette <- discrete_colors(length(levels), colors)
  lapply(surfaces, function(surface) {
    surface$color <- if (is.na(surface$level)) as_hex("skyblue") else palette[match(surface$level, levels)]
    surface
  })
}

surface_hover <- function(spec, heading) {
  titles <- escape_html(c(spec$axes$x$title, spec$axes$y$title, spec$z_title))
  paste0(if (nzchar(heading)) paste0("<b>", heading, "</b><br>"),
         titles[1], ": %{x:.4~g}<br>", titles[2], ": %{y:.4~g}<br>",
         titles[3], ": %{z:.4~g}<extra></extra>")
}

# "slice at: hp = 110", or "slices at: hp = 110, 200; wt = 3"
slice_heading <- function(slices) {
  values <- split(vapply(slices, function(slice) format_value(slice$value), ""),
                  factor(vapply(slices, `[[`, "", "var"), unique(vapply(slices, `[[`, "", "var"))))
  paste0(if (length(slices) == 1) "slice at: " else "slices at: ",
         paste0(names(values), " = ", vapply(values, paste, "", collapse = ", "), collapse = "; "))
}

# The lines of a slice are a dark shade of what they lie on, so that they stand
# out from it and still belong to it.
dark_shade <- function(color) {
  grDevices::rgb(t(grDevices::col2rgb(color)) * 0.4, maxColorValue = 255)
}

# A slice through an interval or a band is a sheet, which needs to stand out
# from the shape around it
SLICE_SHEET_OPACITY <- 0.7
SLICE_LINE_WIDTH <- 4
SLICE_EDGE_WIDTH <- 2
# Shading would make upright sheets look darker than level ones
UNSHADED <- list(ambient = 1, diffuse = 0, specular = 0, fresnel = 0)

# The surfaces, with the heights surface_heights() gives each: an interval or a
# band is a closed shape, its two sheets joined by a wall. Hidden, they leave
# their slices and labels behind.
add_surfaces <- function(plot, spec, surfaces, interval, opacity, hidden, label, shadow) {
  x_axis <- spec$axes$x
  y_axis <- spec$axes$y
  band <- spec$band
  sheet_opacity <- if (!is.null(band)) {
    # You look through both sides of a band: together they are as solid as one
    # surface
    rep(1 - sqrt(1 - opacity), 2)
  } else {
    # An interval is fainter than the prediction inside it
    c(opacity, opacity / 2.5, opacity / 2.5)
  }
  limits <- if (interval != "none") paste(c("lower", "upper"), interval, "limit")
  # What tells sheet j of a surface from the plot's other surfaces
  chosen_at <- function(surface, j) {
    if (is.null(band)) return(surface$chosen)
    c(surface$chosen, setNames(list(band$values[j]), band$var))
  }
  label_of <- function(chosen) {
    if (length(chosen) > 0) label_text(names(chosen), chosen, "variable")
  }

  labels <- list()
  for (i in seq_along(surfaces)) {
    surface <- surfaces[[i]]
    sheets <- surface$sheets
    pinned <- !is.na(surface$level)
    group <- if (pinned) surface$level else paste("surface", i)
    name <- if (pinned) escape_html(surface$level) else ""
    add_sheet <- function(plot, x, y, z, opacity, ...) {
      if (hidden) {
        # Empty text at the extremes keeps the axes as long as the surface made
        # them. A see-through surface would also block hovering over the points.
        return(add_trace(
          plot, type = "scatter3d", mode = "text", x = range(x_axis$show(x)),
          y = range(y_axis$show(y)), z = range(z, na.rm = TRUE), text = "",
          name = name, legendgroup = group, showlegend = FALSE, hoverinfo = "skip"
        ))
      }
      add_trace(plot, type = "surface", x = x_axis$show(x), y = y_axis$show(y), z = z,
                opacity = opacity, colorscale = as_colorscale(surface$color),
                showscale = FALSE, name = name, legendgroup = group,
                # The legend lists colour levels, and their points stand for them
                showlegend = FALSE, ...)
    }
    for (j in seq_along(sheets)) {
      chosen <- chosen_at(surface, j)
      heading <- c(if (pinned) surface$level, label_of(chosen), if (j > 1) limits[j - 1])
      plot <- add_sheet(
        plot, surface$x, surface$y, sheets[[j]], sheet_opacity[j],
        hovertemplate = surface_hover(spec, escape_html(paste(heading, collapse = ", ")))
      )
      on_band <- names(chosen) %in% band$var
      text <- label_of(chosen[ifelse(on_band, "band", "predict_vars") %in% label])
      if (!is.null(text) && (j == 1 || (!is.null(band) && "band" %in% label))) {
        # The right-hand corner of the opening view
        at_x <- which.min(x_axis$show(surface$x))
        at_y <- which.max(y_axis$show(surface$y))
        labels[[length(labels) + 1]] <- data.frame(
          x = x_axis$show(surface$x)[at_x], y = y_axis$show(surface$y)[at_y],
          z = sheets[[j]][at_y, at_x], text = escape_html(text),
          color = surface$color, level = surface$level
        )
      }
    }
    if (length(sheets) > 1) {
      edges <- utils::tail(seq_along(sheets), 2)
      wall <- surface_wall(surface, sheets[[edges[1]]], sheets[[edges[2]]])
      plot <- add_sheet(plot, wall$x, wall$y, wall$z, sheet_opacity[edges[1]],
                        hoverinfo = "skip", lighting = UNSHADED)
    }
    # A surface you can't see casts no shadow
    if (casts_shadow(shadow, "surface") && !hidden && opacity > 0) {
      plot <- add_surface_shadow(plot, spec, surface, sheet_opacity, shadow, group)
    }
  }

  plot <- add_surface_labels(plot, do.call(rbind, labels))
  add_slices(plot, spec, surfaces, label, shadow)
}

# `x`, `y` and `z` are as plotly wants a surface's.
add_flat_sheet <- function(plot, x, y, z, color, opacity, ...) {
  add_trace(plot, type = "surface", x = x, y = y, z = z, opacity = opacity,
            colorscale = as_colorscale(color), showscale = FALSE, lighting = UNSHADED,
            showlegend = FALSE, hoverinfo = "skip", ...)
}

add_surface_shadow <- function(plot, spec, surface, sheet_opacity, shadow, group) {
  # The pairs of sheets with something between them: a surface is its own pair
  n <- length(surface$sheets)
  pairs <- if (!is.null(spec$band)) list(1:2) else c(list(c(1, 1)), if (n > 1) list(2:3))
  for (wall in shadow$walls) {
    # Every surface over the same data has the same shadow on the floor
    if (wall$flat == "z" && !surface$first) next
    for (pair in if (wall$flat == "z") pairs[1] else pairs) {
      cast <- surface_silhouette(
        spec$axes$x$show(surface$x), spec$axes$y$show(surface$y),
        surface$sheets[[pair[1]]], surface$sheets[[pair[2]]], wall
      )
      plot <- add_flat_sheet(plot, cast$x, cast$y, cast$z, surface$color,
                             sheet_opacity[pair[1]] * SHADOW_STRENGTH,
                             name = "shadow", legendgroup = group)
    }
  }
  plot
}

# Each slice, on each surface it cuts: a line, or a sheet through an interval or
# a band, which is what geom_slice() draws in 2D.
add_slices <- function(plot, spec, surfaces, label, shadow) {
  band <- spec$band
  labels <- list()
  for (i in seq_along(surfaces)) {
    surface <- surfaces[[i]]
    pinned <- !is.na(surface$level)
    group <- if (pinned) surface$level else paste("surface", i)
    name <- if (pinned) escape_html(surface$level) else ""
    for (cut in surface$cuts) {
      slice <- cut$slice
      path_x <- spec$axes$x$show(cut$path$x)
      path_y <- spec$axes$y$show(cut$path$y)
      on_sheet <- !is.null(cut$edges)
      fill <- slice$color %||% surface$color
      # A chosen colour is darkened only where its line would vanish into a sheet
      ink <- if (is.null(slice$color) || on_sheet) dark_shade(fill) else fill
      add_line <- function(plot, x, y, z, width, ..., color = ink) {
        add_trace(plot, type = "scatter3d", mode = "lines", x = x, y = y, z = z,
                  line = list(color = color, width = width), legendgroup = group,
                  showlegend = FALSE, ...)
      }
      # `strength` is less than 1 for a shadow
      draw <- function(plot, x, y, strength, name, hover) {
        if (on_sheet) {
          plot <- add_flat_sheet(
            plot, rbind(x, x, deparse.level = 0), rbind(y, y, deparse.level = 0),
            rbind(cut$edges[[1]], cut$edges[[2]]), fill,
            SLICE_SHEET_OPACITY * strength, name = name, legendgroup = group
          )
        }
        lines <- if (is.null(cut$middle)) cut$edges else list(cut$middle)
        width <- if (is.null(cut$middle)) SLICE_EDGE_WIDTH else SLICE_LINE_WIDTH
        for (j in seq_along(lines)) {
          plot <- add_line(plot, x, y, lines[[j]], width, opacity = strength, name = name,
                           hovertemplate = hover[j], hoverinfo = if (is.null(hover)) "skip")
        }
        plot
      }
      ends <- if (is.null(band)) "" else {
        vapply(band$values, function(v) paste0(", ", label_text(band$var, list(v), "variable")), "")
      }
      hover <- vapply(escape_html(paste0(slice_heading(list(slice)), ends)),
                      function(heading) surface_hover(spec, heading), "", USE.NAMES = FALSE)
      plot <- draw(plot, path_x, path_y, 1, name, hover)

      heights <- unlist(c(list(cut$middle), cut$edges))
      if (casts_shadow(shadow, "slice")) {
        for (wall in shadow$walls) {
          at <- wall$at()
          if (wall$flat == slice$axis) {
            # Face on: the geom_slice() plot
            flat <- list(x = path_x, y = path_y)
            flat[[wall$flat]][] <- at
            plot <- draw(plot, flat$x, flat$y, SHADOW_STRENGTH, "shadow", NULL)
          } else if (wall$flat != "z" || surface$first) {
            # Edge on, or from above: a straight line
            flat <- list(x = range(path_x), y = range(path_y), z = range(heights, na.rm = TRUE))
            flat[[wall$flat]] <- rep(at, 2)
            plot <- add_line(plot, flat$x, flat$y, flat$z, SLICE_LINE_WIDTH,
                             color = slice$color %||% ink, opacity = SHADOW_STRENGTH, name = "shadow", hoverinfo = "skip")
          }
        }
      }

      if ("slice" %in% label) {
        # The end on the right of the opening view
        end <- which.max(rank(path_y) - rank(path_x))
        # A label names the line, where there is one. A band has only its edges, so
        # its label goes above the top one.
        named <- if (is.null(cut$middle)) cut$edges else list(cut$middle)
        labels[[length(labels) + 1]] <- data.frame(
          x = path_x[end], y = path_y[end],
          z = max(vapply(named, function(z) z[end], 0)),
          text = escape_html(label_text(slice$var, list(slice$value), "variable")),
          color = slice$color %||% ink, level = NA,
          # Clear of the surface, whichever of its edges the slice ends on, and of
          # an interval's sheet, which goes on above the line
          place = if (slice$axis == "x" || (on_sheet && is.null(band))) "middle right" else "top center"
        )
      }
    }
  }
  add_slice_labels(plot, do.call(rbind, labels))
}

# The values behind each surface, worded as geom_slice_text() words them and
# written at its corner. Within a colour level the surfaces share that corner, so
# the top label sits above it and the bottom one below, to keep them apart.
add_surface_labels <- function(plot, labels) {
  if (is.null(labels)) return(plot)
  for (rows in split(labels, factor(labels$level, exclude = NULL))) {
    place <- rep("middle right", nrow(rows))
    place[which.min(rows$z)] <- "bottom right"
    place[which.max(rows$z)] <- "top right"
    plot <- add_labels(plot, rows, place)
  }
  plot
}

# Each slice, named at its end. It has the same value on every surface, so only
# the topmost is named.
add_slice_labels <- function(plot, labels) {
  if (is.null(labels)) return(plot)
  labels <- labels[order(-labels$z), ]
  labels <- labels[!duplicated(labels$text), ]
  add_labels(plot, labels, labels$place)
}

# A trace each: plotly.js misplaces a pair of labels given two positions.
add_labels <- function(plot, rows, place) {
  for (i in seq_len(nrow(rows))) {
    plot <- add_trace(
      plot, type = "scatter3d", mode = "text",
      x = rows$x[i], y = rows$y[i], z = rows$z[i], text = rows$text[i],
      textposition = place[i], textfont = list(color = rows$color[i], size = 13),
      name = "label", legendgroup = if (is.na(rows$level[i])) "labels" else rows$level[i],
      showlegend = FALSE, hoverinfo = "skip"
    )
  }
  plot
}

# The points' places on the plot, and what colours them.
surface_points <- function(spec, residuals) {
  data <- spec$data
  points <- data.frame(x = spec$axes$x$show(data[[spec$axes$x$var]]),
                       y = spec$axes$y$show(data[[spec$axes$y$var]]),
                       z = spec$z, name = escape_html(rownames(data)))
  points$shade <- spec$colour$value %||% spec$z
  if (residuals) points$fit <- surface_predict(spec, data, fixed = list())$fit
  points$level <- spec$colour$level
  # A row missing a coordinate has no place on the plot; plotly would drop it
  # with a warning of its own
  points[stats::complete.cases(points[c("x", "y", "z")]), ]
}

# The data, one trace per colour level, and its residuals. Sharing the level's
# legend group means a click on the legend hides a level's points and surface
# together.
add_points <- function(plot, spec, points, colors, residuals, shadow) {
  levels <- levels(spec$colour$level)
  grouped <- length(levels) > 0
  dark <- "#444444"
  flat <- if (grouped) {
    discrete_colors(length(levels), colors)
  } else if (is.null(spec$colour) && is.null(colors)) {
    dark
  }
  by_level <- if (grouped) split(points, points$level) else list(points)
  for (i in seq_along(by_level)) {
    rows <- by_level[[i]]
    group <- if (grouped) levels[i] else "points"
    # Shading goes through marker$colorscale, not plot_ly()'s `color`/`colors`:
    # those build a plot-level scale that plotly then tries to apply to every
    # trace, and plotly_build() warns when it reaches a surface.
    # The default gradient is ggplot2's.
    marker <- if (!is.null(flat)) {
      list(size = 4, color = flat[i])
    } else {
      list(size = 4, color = ~shade, showscale = TRUE,
           colorscale = as_colorscale(colors %||% c("#132B43", "#56B1F7")),
           colorbar = list(title = spec$colour$title %||% spec$z_title))
    }
    plot <- add_markers(
      plot, data = rows, x = ~x, y = ~y, z = ~z, text = ~name,
      type = "scatter3d", mode = "markers", marker = marker,
      name = escape_html(group), legendgroup = group, showlegend = grouped,
      hovertemplate = surface_hover(spec, "%{text}")
    )
    for (wall in if (casts_shadow(shadow, "point")) shadow$walls) {
      cast <- rows
      cast[[wall$flat]] <- wall$at()
      plot <- add_markers(
        plot, data = cast, x = ~x, y = ~y, z = ~z, type = "scatter3d", mode = "markers",
        marker = utils::modifyList(marker, list(showscale = FALSE)), opacity = SHADOW_STRENGTH,
        name = "shadow", legendgroup = group, showlegend = FALSE, hoverinfo = "skip"
      )
    }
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
#' - The predictor behind `color` is pinned to each level's own value:
#'   one surface per level, over that level's own data range.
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
#'   one per group; otherwise a gradient that shades the points from low to high,
#'   by the response unless `color` says otherwise. By default the points are only
#'   shaded when `color` is a continuous variable.
#' @param x,y The predictors on the horizontal axes, as formulas in the style of
#'   [plotly::plot_ly()]: `x = ~wt`. Each may be an expression of one variable,
#'   such as `x = ~log(disp)`.
#' @param z The response, as a formula. Rarely needed: the model already says.
#' @param color What groups or shades the points, as a formula, such as
#'   `color = ~factor(cyl)`.
#' @param predict_vars A named list of values at which to hold predictors that
#'   aren't on an axis, such as `predict_vars = list(hp = 110)`. Several values
#'   draw one surface per value, labelled with it, and several such variables are
#'   crossed.
#' @param interval Draw an interval as a fainter closed shape around the surface:
#'   `"none"` (default), `"confidence"` or `"prediction"`. Cannot be combined
#'   with `band`.
#' @param band Draw the reach of one predictor as a closed shape between the
#'   surfaces at each end of its range, each labelled with its value. Takes the
#'   same values as in [geom_slice()]. Raise `opacity` to 1 for a solid, which
#'   hides the points inside it.
#' @param slice A named list of values for the predictors on the axes, such as
#'   `slice = list(hp = 110)`. Each value draws what [geom_slice()] draws in 2D: a
#'   line on the surface, or an upright sheet through its interval or band. A
#'   surface that doesn't reach the value isn't sliced.
#' @param slice_color Colors for the slices: `FALSE` (default) for shades of the
#'   surface's own, `TRUE` for a different one each, or a vector of colors.
#' @param surface If `FALSE`, leave the surfaces out and keep everything else
#'   where it was. Useful with `slice` when an axis variable takes only a few
#'   values, because a surface also fills the gaps between them.
#' @param shadow What casts a shadow on the walls behind the plot: any of
#'   `"surface"`, `"slice"` and `"point"`, `TRUE` for all of them, or `FALSE`
#'   (default) for none. A slice's shadow is its [geom_slice()] plot. Shadows stay
#'   on their walls when you turn the plot.
#' @param shadow_on The walls that shadows fall on, each named by the two axes it
#'   shows, in either order. For a plot of `mpg` over `wt` and `hp`, `mpg ~ wt`
#'   and `mpg ~ hp` are walls and `hp ~ wt` is the floor. Give several as a
#'   `list()`. By default, the wall each slice faces and the floor.
#' @param label What to label on the plot with its value: any of `"slice"`,
#'   `"band"` and `"predict_vars"`, `TRUE` for all of them, or `FALSE` for none.
#'   By default slices aren't labelled, because you can read them off their axis.
#'   What isn't labelled is listed above the plot, and so is a predictor held at a
#'   single value.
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
#'   equation, and the values that aren't labelled on it.
#' @param ... Other spellings of the arguments above: British (`colour`) or
#'   plural (`slices`, `slice_colors`, `labels`). Anything else is an error.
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
#'   # What geom_slice() would draw at hp = 110, where it cuts the surface. Its
#'   # shadow on the wall is the 2D plot.
#'   scatter_3d(model, slice = list(hp = 110))
#'   scatter_3d(model, slice = list(hp = 110), interval = "confidence",
#'              shadow = c("slice", "point"))
#'
#'   # A categorical predictor becomes one surface per level
#'   scatter_3d(lm(Sepal.Length ~ Sepal.Width * Species + Petal.Length, iris))
#'
#'   # More predictors: hold them, or show the reach of one
#'   bigger <- lm(mpg ~ wt * qsec + hp, data = mtcars)
#'   scatter_3d(bigger, x = ~wt, y = ~qsec,
#'              predict_vars = list(hp = 110))
#'   scatter_3d(bigger, x = ~wt, y = ~qsec, band = "hp")
#' }
#'
#' @importFrom plotly plot_ly add_markers add_trace layout
#'
#' @export
scatter_3d <- function(model, n = 50, colors = NULL,
                       x = NULL, y = NULL, z = NULL, color = NULL,
                       predict_vars = list(), interval = "none", band = FALSE,
                       slice = list(), slice_color = FALSE, surface = TRUE,
                       shadow = FALSE, shadow_on = NULL, label = c("band", "predict_vars"),
                       residuals = FALSE, back_transform = NULL,
                       full_range = FALSE, opacity = 0.6, subtitle = TRUE, ...) {
  use_arg_aliases(match.call(expand.dots = FALSE), environment())
  check_slice_model(model, "scatter_3d")
  mapping <- list(x = surface_quosure(x, "x"), y = surface_quosure(y, "y"),
                  z = surface_quosure(z, "z"), colour = surface_quosure(color, "color"))
  mapping <- Filter(Negate(is.null), mapping)
  check_predict_vars(predict_vars, model)
  if (!is.numeric(n) || length(n) != 1 || is.na(n) || n < 2) {
    slice_abort(what = "`n` must be a single number of at least 2.", hint = "For example, 'n = 50'.")
  }
  interval <- check_slice_interval(interval)
  check_slice_full_range(full_range)
  band <- check_slice_band(band, interval, fn = "scatter_3d")
  back_transform <- check_back_transform(back_transform)
  label <- check_surface_parts(label, "label", c("slice", "band", "predict_vars"))
  shadow <- check_surface_parts(shadow, "shadow", c("surface", "slice", "point"))
  if (!is.null(shadow_on) && length(shadow) == 0) {
    slice_warn(
      what = "`shadow_on` is ignored, because nothing casts a shadow.",
      hint = "Add 'shadow = TRUE', or name what should cast one, such as 'shadow = \"slice\"'."
    )
  }

  data <- slice_full_data(model)
  reserved <- c(names(predict_vars), if (is.character(band)) band)
  mapping <- surface_mapping(model, mapping, data, back_transform, reserved)
  spec <- surface_spec(model, mapping, data, predict_vars, band, slice, back_transform)
  slice_colors <- surface_slice_colors(slice_color, length(spec$slices))
  for (i in seq_along(slice_colors)) spec$slices[[i]]$color <- slice_colors[i]
  surfaces <- surface_list(spec, n, full_range)
  drawn <- unique(unlist(lapply(surfaces, `[[`, "slices"), recursive = FALSE))
  for (slice in setdiff(spec$slices, drawn)) {
    slice_warn(
      what = paste0("No slice is drawn at `", slice$var, "` = ", format_value(slice$value),
                    ", because no surface reaches it."),
      hint = paste0("The data runs from ", format_value(min(data[[slice$var]], na.rm = TRUE)), " to ",
                    format_value(max(data[[slice$var]], na.rm = TRUE)), ".")
    )
  }

  spec$slices <- drawn

  if (residuals && length(c(spec$held, spec$band)) > 0) {
    slice_warn(
      what = paste0("Residuals are not drawn, because the surface doesn't use each point's own `",
                    c(names(spec$held), spec$band$var)[1], "` and so isn't its prediction."),
      hint = "Use a model whose predictors are all on the axes or pinned by 'color = ~...'."
    )
    residuals <- FALSE
  }

  surfaces <- lapply(surfaces, function(surface) c(surface, surface_heights(spec, surface, interval)))
  surfaces <- color_surfaces(surfaces, spec, colors)
  points <- surface_points(spec, residuals)
  reach <- list(
    x = range(points$x, spec$axes$x$show(unlist(lapply(surfaces, `[[`, "x")))),
    y = range(points$y, spec$axes$y$show(unlist(lapply(surfaces, `[[`, "y")))),
    z = range(points$z, unlist(lapply(surfaces, `[[`, "sheets")), na.rm = TRUE)
  )
  shadow <- surface_shadow(shadow, if (length(shadow) > 0) shadow_walls(shadow_on, spec), reach)
  plot <- plot_ly() |>
    add_surfaces(spec, surfaces, interval, opacity, hidden = !surface, label, shadow) |>
    add_points(spec, points, colors, residuals, shadow)

  title <- if (subtitle) surface_subtitle(spec, label)
  axis <- function(title, name) {
    c(list(title = title), if (length(shadow$casts) > 0) list(range = shadow_axis_range(reach[[name]])))
  }
  layout(
    plot,
    title = list(text = paste(escape_html(title), collapse = "<br>"), x = 0.02,
                 xanchor = "left", y = 0.98, yanchor = "top", font = list(size = 13)),
    margin = list(t = 20 + 17 * length(title)),
    legend = list(title = list(text = escape_html(if (is.null(spec$colour$level)) "" else spec$colour$title))),
    scene = list(
      xaxis = axis(spec$axes$x$title, "x"),
      yaxis = axis(spec$axes$y$title, "y"),
      zaxis = axis(spec$z_title, "z"),
      aspectmode = "cube",
      # plotly's default view crops the nearest corner
      camera = list(eye = list(x = 1.5, y = 1.5, z = 1.1), center = list(x = 0, y = 0, z = -0.1))
    )
  )
}
