#' Spatial map of one variable
#'
#' @param data Data frame, one row per observation.
#' @param x,y Coordinate columns.
#' @param color Column (or expression) to colour by; numeric gives a
#'   continuous scale, anything else a discrete one.
#' @param ... Passed to the point geom.
#' @param point_size Point size; mm for [ggplot2::geom_point()], pixels when
#'   rasterised. `NULL` gives 0.5 and 2 respectively.
#' @param alpha Point alpha.
#' @param raster Draw with [scattermore::geom_scattermore()]; default when
#'   there are more than 1e5 rows.
#' @param pixels Raster size per panel (width, height).
#' @param palette `NULL` (house default), a vector of colours, or a ggplot2 scale.
#' @param title,legend_title Plot and legend titles.
#' @param legend_wrap Wrap `legend_title` at this many characters; `Inf` to disable.
#' @param flip_y Negate `y` (image coordinates).
#' @param order_by Column to sort by before drawing (last drawn on top).
#' @export
plot_spatial <- function(data, x, y, color, ..., point_size = NULL, alpha = 0.9,
                         palette = NULL, title = NULL, legend_title = waiver(),
                         legend_wrap = 12, flip_y = TRUE, order_by = NULL,
                         raster = nrow(data) > 1e5, pixels = c(800, 800)) {
  ord <- rlang::enquo(order_by)
  if (!rlang::quo_is_null(ord)) data <- data[order(rlang::eval_tidy(ord, data)), , drop = FALSE]
  yq <- rlang::enquo(y)
  if (flip_y) yq <- rlang::quo(-!!yq)
  col <- rlang::eval_tidy(rlang::enquo(color), data)

  points <- if (raster) {
    rlang::check_installed("scattermore")
    scattermore::geom_scattermore(pointsize = point_size %||% 2, pixels = pixels,
                                  alpha = alpha, ...)
  } else {
    geom_point(size = point_size %||% 0.5, alpha = alpha, ...)
  }

  ggplot(data, aes(x = {{ x }}, y = !!yq, colour = {{ color }})) +
    points +
    scale_x_continuous(expand = expansion(0.03)) +
    scale_y_continuous(expand = expansion(0.03)) +
    color_scale(col, palette) +
    labs(title = title, colour = wrap_title(legend_title, legend_wrap)) +
    theme_kay_spatial()
}

#' Scatter plot with house reference lines
#'
#' @inheritParams plot_spatial
#' @param color Optional column to colour by.
#' @param identity_line Draw y = x.
#' @param hline,vline Dashed threshold lines.
#' @export
plot_scatter <- function(data, x, y, color = NULL, ..., point_size = 1, alpha = 0.9,
                         palette = NULL, title = NULL, legend_title = waiver(),
                         legend_wrap = 12, identity_line = FALSE, hline = NULL, vline = NULL) {
  cq <- rlang::enquo(color)
  mapping <- aes(x = {{ x }}, y = {{ y }})
  if (!rlang::quo_is_null(cq)) mapping$colour <- cq
  ref <- list(
    if (identity_line) geom_abline(slope = 1, intercept = 0, colour = "red", linewidth = 0.5),
    if (!is.null(hline)) geom_hline(yintercept = hline, linetype = "dashed", colour = "grey35", linewidth = 0.4),
    if (!is.null(vline)) geom_vline(xintercept = vline, linetype = "dashed", colour = "grey35", linewidth = 0.4)
  )
  p <- ggplot(data, mapping) + ref +
    geom_point(size = point_size, alpha = alpha, ...) +
    labs(title = title, colour = wrap_title(legend_title, legend_wrap)) +
    theme_kay()
  if (!rlang::quo_is_null(cq)) p <- p + color_scale(rlang::eval_tidy(cq, data), palette)
  p
}

#' Add hexagonal Visium coordinates `x` and `y`
#'
#' @param data Data frame.
#' @param row,col Array row and column.
#' @export
add_visium_coords <- function(data, row = array_row, col = array_col) {
  data$x <- rlang::eval_tidy(rlang::enquo(col), data)
  data$y <- rlang::eval_tidy(rlang::enquo(row), data) * sqrt(3) / 2
  data
}

wrap_title <- function(x, width) {
  if (!is.character(x) || !is.finite(width)) return(x)
  paste(strwrap(x, width), collapse = "\n")
}

color_scale <- function(values, palette) {
  if (inherits(palette, "Scale")) return(palette)
  if (is.numeric(values)) {
    if (is.null(palette)) return(scico::scale_colour_scico(palette = "devon", direction = -1, end = 0.95))
    return(scale_colour_gradientn(colours = palette))
  }
  list(
    scale_colour_manual(values = palette %||% pal_tab20(skip_grey = TRUE)),
    guides(colour = guide_legend(override.aes = list(size = 3, alpha = 1)))
  )
}

utils::globalVariables(c("array_row", "array_col"))
