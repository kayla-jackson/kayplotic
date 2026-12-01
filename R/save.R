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
#' @param dpi Resolution.
#' @param bg Background colour.
#' @param ... Passed to [ggplot2::ggsave()].
#' @export
save_plot <- function(plot, filename, width = 3.5, height = width,
                      units = c("in", "cm", "mm", "px"), scale = 1,
                      text_size = getOption("kayplotic.text_size", 12),
                      size = NULL, dpi = 300, bg = "transparent", ...) {
  units <- match.arg(units)
  if (!is.null(size)) {
    wh <- kay_sizes[[rlang::arg_match(size, names(kay_sizes))]]
    width <- wh[1]
    height <- wh[2]
  }
  plot <- set_text_size(plot, text_size, scale)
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
