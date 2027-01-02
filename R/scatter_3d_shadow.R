# scatter_3d()'s shadows: what is drawn, flattened onto the walls behind it.
#
# A wall is named by the two axes it shows, as the 2D plot that appears on it:
# `mpg ~ wt`. Here it is stored by the axis that is flattened away.

# How dark a shadow is, next to what casts it
SHADOW_STRENGTH <- 0.3

# `shadow_on` as the flattened axes, "x", "y" or "z". By default, the wall where
# each slice makes its geom_slice() plot, and the floor.
shadow_walls <- function(shadow_on, spec) {
  if (is.null(shadow_on)) {
    sliced <- unique(vapply(spec$slices, `[[`, "", "axis"))
    return(c(if (length(sliced) > 0) sliced else "y", "z"))
  }
  names <- list(x = c(spec$axes$x$title, spec$axes$x$var),
                y = c(spec$axes$y$title, spec$axes$y$var),
                z = c(spec$z_title, all.vars(formula(spec$model)[[2]])))
  walls <- if (rlang::is_formula(shadow_on)) list(shadow_on) else shadow_on
  flattened <- lapply(if (is.list(walls)) walls else list(walls), function(wall) {
    if (!rlang::is_formula(wall, lhs = TRUE)) return(character())
    sides <- c(expr_text(wall[[2]]), expr_text(wall[[3]]))
    shown <- Filter(function(axis) any(sides %in% names[[axis]]), names(names))
    both <- length(shown) == 2 && all(sides %in% unlist(names[shown]))
    if (both) setdiff(names(names), shown) else character()
  })
  if (length(flattened) == 0 || any(lengths(flattened) != 1)) {
    titles <- vapply(names, `[[`, "", 1)
    slice_abort(
      what = "`shadow_on` must name walls by the two axes they show, as formulas.",
      hint = paste0("Use '", titles[["z"]], " ~ ", titles[["x"]], "' or '", titles[["z"]], " ~ ",
                    titles[["y"]], "' for a wall, '", titles[["y"]], " ~ ", titles[["x"]],
                    "' for the floor, or a list() of several.")
    )
  }
  unique(unlist(flattened))
}

# What casts shadows, and onto which walls. Each wall's at() is a position on it.
# `reach` holds the range of everything drawn, by axis.
surface_shadow <- function(casts, walls, reach) {
  # What lies exactly on top of something else flickers, so each shadow is a hair
  # in front of the last
  layer <- 0
  list(casts = casts, walls = lapply(if (length(casts) > 0) walls, function(flat) {
    span <- shadow_axis_range(reach[[flat]])
    list(flat = flat, at = function() {
      layer <<- min(layer + 1, 15)
      # The axes start behind the opening view
      span[1] + diff(span) * 0.002 * layer
    })
  }))
}

# plotly's own padding. With shadows the range has to be fixed, or plotly would
# make room behind the wall they lie on.
shadow_axis_range <- function(reach) {
  pad <- if (diff(reach) > 0) diff(reach) / 32 else 1
  reach + c(-pad, pad)
}

casts_shadow <- function(shadow, what) what %in% shadow$casts

# One surface's shadow on a wall, between its lowest and highest point there. On
# the floor it is a rectangle.
surface_silhouette <- function(x, y, low, high, wall) {
  at <- wall$at()
  if (wall$flat == "z") {
    return(list(x = range(x), y = range(y), z = matrix(at, 2, 2)))
  }
  by <- if (wall$flat == "y") 2 else 1
  extreme <- function(sheet, f) {
    apply(sheet, by, function(z) if (all(is.na(z))) NA else f(z, na.rm = TRUE))
  }
  along <- if (wall$flat == "y") x else y
  twice <- rbind(along, along, deparse.level = 0)
  out <- list(x = twice, y = twice, z = rbind(extreme(low, min), extreme(high, max), deparse.level = 0))
  out[[wall$flat]] <- matrix(at, 2, length(along))
  out
}
