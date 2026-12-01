#' Tab20-style discrete palette
#'
#' @param n Number of colours; `NULL` for all.
#' @param skip_grey Drop `"#7f7f7f"`.
#' @export
pal_tab20 <- function(n = NULL, skip_grey = FALSE) {
  cols <- c("#1f77b4", "#ff7f0e", "#2ca02c", "#d62728", "#9467bd", "#8c564b",
            "#e377c2", "#7f7f7f", "#bcbd22", "#17becf", "#f1e5d1", "#f4d1c1",
            "#d0f4d5", "#c3c3f3", "#f7b7c7", "#ffcb87", "#bbf4bb", "#e0e0e0",
            "#f9e3ff", "#9bdbd0")
  if (skip_grey) cols <- setdiff(cols, "#7f7f7f")
  if (is.null(n)) return(cols)
  if (n > length(cols)) rlang::abort(sprintf("`n` must be <= %d.", length(cols)))
  cols[seq_len(n)]
}

#' Gene class colours
#'
#' @export
pal_classes <- function() {
  c("Null Gene" = "#D4D7D9", "DVG + Field aligned" = "#264653", "DVG" = "#D7C4B7",
    "SVG" = "#F4A261", "Field aligned" = "#90A4AE", "Not SVG" = "#90A4AE")
}

#' Tab20 colour and fill scales
#'
#' @param ... Passed to [ggplot2::scale_colour_manual()].
#' @param skip_grey Drop `"#7f7f7f"`.
#' @export
scale_color_tab20 <- function(..., skip_grey = FALSE) {
  scale_colour_manual(..., values = pal_tab20(skip_grey = skip_grey))
}

#' @rdname scale_color_tab20
#' @export
scale_fill_tab20 <- function(..., skip_grey = FALSE) {
  scale_fill_manual(..., values = pal_tab20(skip_grey = skip_grey))
}
