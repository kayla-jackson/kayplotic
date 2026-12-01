#' Preset figure sizes (inches)
#'
#' @export
kay_sizes <- list(
  panel = c(3.5, 3.5), panel_wide = c(4.5, 3.5), double = c(7, 3.5),
  full = c(7, 7), slide = c(10, 5.6)
)

#' Save a plot with text at a fixed apparent size
#'
#' Text is set to `text_size * scale` pt, so it appears at `text_size` pt
#' when the image is shown at `width` x `height`.
#'
#' @param plot ggplot or patchwork.
#' @param filename Output path; `.png` uses [ragg::agg_png()].
#' @param width,height Display size in `units`.
#' @param units `"in"`, `"cm"`, `"mm"` or `"px"`.
#' @param scale Canvas multiplier; enlarges points/lines relative to text.
#' @param text_size Apparent base text size (pt); `NULL` keeps the plot's sizes.
#' @param size Name of a [kay_sizes] preset; overrides `width`/`height`.
#' @param panel_size Panel width and height (inches). Fixes every panel at this
#'   size and fits the canvas to the layout; overrides `width`/`height`/`size`.
#' @param dpi Resolution.
#' @param bg Background colour.
#' @param legend `"keep"`; `"extra"` also saves the legend to
#'   `<name>-legend.<ext>`; `"split"` does the same and drops it from the plot.
#' @param ... Passed to [ggplot2::ggsave()].
#' @export
save_plot <- function(plot, filename, width = 3.5, height = width,
                      units = c("in", "cm", "mm", "px"), scale = 1,
                      text_size = getOption("kayplotic.text_size", 12),
                      size = NULL, panel_size = NULL, dpi = 300, bg = "transparent",
                      legend = c("keep", "extra", "split"), ...) {
  units <- match.arg(units)
  legend <- match.arg(legend)
  if (legend != "keep") {
    save_legend(plot, legend_filename(filename), text_size = text_size,
                scale = scale, dpi = dpi, bg = bg)
  }
  if (legend == "split") plot <- add_theme(plot, theme(legend.position = "none"))
  if (!is.null(size)) {
    wh <- kay_sizes[[rlang::arg_match(size, names(kay_sizes))]]
    width <- wh[1]
    height <- wh[2]
  }
  plot <- set_text_size(plot, text_size, scale)
  if (!is.null(panel_size)) {
    fit <- fit_panels(plot, panel_size, scale)
    plot <- fit$plot
    width <- fit$size[1]
    height <- fit$size[2]
    units <- "in"
  }
  device <- if (tolower(tools::file_ext(filename)) == "png") ragg::agg_png else NULL
  ggsave(filename, plot, device = device, width = width, height = height,
         units = units, scale = scale, dpi = dpi, bg = bg, create.dir = TRUE, ...)
  invisible(filename)
}

#' Open a plot rendered exactly as [save_plot()] would save it
#'
#' @inheritParams save_plot
#' @param ... Passed to [save_plot()].
#' @export
preview_plot <- function(plot, ...) {
  f <- tempfile(fileext = ".png")
  save_plot(plot, f, ...)
  utils::browseURL(f)
  invisible(f)
}

#' Save only a plot's legend, at its natural size
#'
#' @inheritParams save_plot
#' @export
save_legend <- function(plot, filename, text_size = getOption("kayplotic.text_size", 12),
                        scale = 1, dpi = 300, bg = "transparent") {
  plot <- set_text_size(plot, text_size, scale)
  g <- if (inherits(plot, "patchwork")) patchwork::patchworkGrob(plot) else ggplotGrob(plot)
  boxes <- g$grobs[grep("guide-box", g$layout$name)]
  boxes <- Filter(function(b) !inherits(b, "zeroGrob"), boxes)
  if (!length(boxes)) rlang::abort("Plot has no legend.")
  leg <- boxes[[1]]
  w <- grid::convertWidth(sum(leg$widths), "in", valueOnly = TRUE)
  h <- grid::convertHeight(sum(leg$heights), "in", valueOnly = TRUE)
  device <- if (tolower(tools::file_ext(filename)) == "png") ragg::agg_png else NULL
  ggsave(filename, leg, device = device, width = w, height = h, units = "in",
         dpi = dpi, bg = bg, create.dir = TRUE)
  invisible(filename)
}

fit_panels <- function(plot, panel_size, scale) {
  rlang::check_installed("patchwork")
  if (!inherits(plot, "patchwork")) plot <- patchwork::wrap_plots(plot)
  plot <- plot + patchwork::plot_layout(
    widths = grid::unit(panel_size[1] * scale, "in"),
    heights = grid::unit(panel_size[2] * scale, "in")
  )
  g <- patchwork::patchworkGrob(plot)
  size <- c(grid::convertWidth(sum(g$widths), "in", valueOnly = TRUE),
            grid::convertHeight(sum(g$heights), "in", valueOnly = TRUE))
  list(plot = plot, size = size / scale)
}

legend_filename <- function(filename) {
  sub("(\\.[^./]+)$", "-legend\\1", filename)
}

add_theme <- function(plot, th) {
  if (inherits(plot, "patchwork")) plot & th else plot + th
}

set_text_size <- function(plot, text_size, scale) {
  if (inherits(plot, "patchwork")) {
    plot <- plot + patchwork::plot_annotation(theme = theme_transparent())
  }
  if (is.null(text_size)) return(plot)
  ts <- text_size * scale
  th <- theme(text = element_text(size = ts),
              legend.key.size = unit(1.2 * ts, "pt"),
              legend.key.spacing = unit(ts / 2, "pt"))
  if (!inherits(plot, "patchwork")) return(plot + th)
  plot <- plot + patchwork::plot_annotation(theme = th)
  plot & th
}
