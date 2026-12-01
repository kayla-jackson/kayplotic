#' House theme
#'
#' @param text_size Base text size (pt).
#' @param base_family Font family.
#' @param grid Grid lines: `"none"`, `"major"` or `"both"`.
#' @param aspect_ratio Panel aspect ratio; `NULL` for free.
#' @param legend_position Legend position.
#' @export
theme_kay <- function(text_size = getOption("kayplotic.text_size", 12),
                      base_family = getOption("kayplotic.base_family", "Helvetica"),
                      grid = c("none", "major", "both"),
                      aspect_ratio = NULL,
                      legend_position = "right") {
  grid <- match.arg(grid)
  lw <- text_size / 24
  th <- theme_minimal(base_size = text_size, base_family = base_family) +
    theme(
      text = element_text(colour = "black"),
      rect = element_rect(fill = NA, colour = NA),
      plot.title = element_text(size = rel(1.15), hjust = 0.5, face = "plain",
                                margin = margin(b = text_size / 2)),
      axis.title = element_text(size = rel(1), face = "plain"),
      axis.text = element_text(size = rel(0.85), colour = "black"),
      axis.line = element_line(colour = "black", linewidth = lw),
      axis.ticks = element_line(colour = "black", linewidth = lw),
      strip.text = element_text(size = rel(1)),
      legend.title = element_text(size = rel(0.9)),
      legend.text = element_text(size = rel(0.85)),
      legend.position = legend_position,
      legend.key.size = unit(1.2 * text_size, "pt"),
      legend.key.spacing = unit(text_size / 2, "pt"),
      legend.frame = element_rect(colour = "black", linewidth = lw),
      legend.ticks = element_line(colour = "black", linewidth = lw),
      legend.ticks.length = unit(c(-0.15, 0), "cm"),
      plot.background = element_blank(),
      panel.background = element_blank(),
      panel.grid.major = if (grid == "none") element_blank() else element_line(colour = "grey85", linewidth = lw),
      panel.grid.minor = if (grid == "both") element_line(colour = "grey92", linewidth = lw / 2) else element_blank(),
      aspect.ratio = aspect_ratio
    )
  th
}

#' House theme for spatial maps (no axes)
#'
#' @inheritParams theme_kay
#' @export
theme_kay_spatial <- function(text_size = getOption("kayplotic.text_size", 12),
                              base_family = getOption("kayplotic.base_family", "Helvetica"),
                              legend_position = "right") {
  theme_kay(text_size, base_family, grid = "none", aspect_ratio = NULL,
            legend_position = legend_position) +
    theme(axis.line = element_blank(), axis.ticks = element_blank(),
          axis.text = element_blank(), axis.title = element_blank())
}

#' Transparent, zero-margin background (e.g. for `patchwork::plot_annotation()`)
#'
#' @export
theme_transparent <- function() {
  theme(plot.background = element_rect(fill = "transparent", colour = NA),
        plot.margin = margin())
}

#' Keep the title's space but hide its text
#'
#' @export
hide_title <- function() {
  theme(plot.title = element_text(colour = "transparent"))
}

#' Set the house theme as the session default
#'
#' @inheritParams theme_kay
#' @export
set_kay_theme <- function(text_size = 12, base_family = "Helvetica") {
  options(kayplotic.text_size = text_size, kayplotic.base_family = base_family)
  invisible(theme_set(theme_kay(text_size, base_family)))
}
