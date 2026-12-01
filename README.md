# kayplotic

Personal ggplot2 defaults: house themes, palettes, spatial/scatter helpers, and
`save_plot()`, which keeps text at a fixed apparent size.

```r
remotes::install_github("kayla-jackson/kayplotic")
```

## Usage

```r
library(kayplotic)
set_kay_theme()                      # optional: house theme for all plots

df <- add_visium_coords(spots)       # x = array_col, y = array_row * sqrt(3)/2
p  <- plot_spatial(df, x, y, layer)  # discrete -> tab20, numeric -> scico devon
plot_spatial(df, x, y, factor(cluster), order_by = total_counts)
plot_scatter(res, moran_1, moran_2, color = class, identity_line = TRUE, hline = 0.2) +
  scale_color_manual(values = pal_classes())

save_plot(p, "figs/layer.png")                    # 3.5 x 3.5 in, text appears 12 pt
save_plot(p, "figs/layer.png", scale = 1.5)       # bigger points/lines, same text size
save_plot(p1 + p2, "figs/both.png", size = "double")
preview_plot(p, width = 4)                        # open exactly what will be saved
```

## Text size

`save_plot()` sets the base text to `text_size * scale` pt (default 12), so text
appears at `text_size` when the image is shown at `width` x `height`. `scale`
only changes points, lines and panels relative to the text. Size theme
overrides with `rel()` (e.g. `theme(axis.text = element_text(size = rel(0.9)))`)
so they follow the base size; change it globally with
`options(kayplotic.text_size = 10)`.

Other helpers: `theme_kay()`, `theme_kay_spatial()`, `theme_transparent()`,
`hide_title()`, `pal_tab20()`, `scale_color_tab20()`, `breaks_limits()`,
`label_methods()`, `kay_sizes`. For end-only colourbar labels use
`scale_color_scico(breaks = range, labels = c("Low", "High"))`.
