df <- data.frame(a = c(1, 2, 3, 4), b = c(2, 1, 4, 3), g = c("x", "y", "x", "y"))

test_that("plot_spatial picks discrete or continuous scale", {
  d <- ggplot2::ggplot_build(plot_spatial(df, a, b, g))
  expect_s3_class(d$plot$scales$get_scales("colour"), "ScaleDiscrete")
  c <- ggplot2::ggplot_build(plot_spatial(df, a, b, a))
  expect_s3_class(c$plot$scales$get_scales("colour"), "ScaleContinuous")
  expect_equal(d$data[[1]]$y, -df$b)
  skip_if_not_installed("scattermore")
  r <- plot_spatial(df, a, b, g, raster = TRUE)
  expect_s3_class(r$layers[[1]]$geom, "GeomScattermore")
  expect_no_error(ggplot2::ggplot_build(r))
})

test_that("plot_scatter builds without colour", {
  expect_no_error(ggplot2::ggplot_build(plot_scatter(df, a, b, identity_line = TRUE)))
})

test_that("save_plot compensates text for scale and sets pixel size", {
  p <- plot_scatter(df, a, b)
  expect_equal(set_text_size(p, 12, 1.5)$theme$text$size, 18)
  f <- withr::local_tempfile(fileext = ".png")
  save_plot(p, f, width = 1, scale = 1.5, dpi = 100)
  expect_equal(dim(png::readPNG(f))[1:2], c(150, 150))
})

test_that("save_plot writes a separate legend image", {
  d <- withr::local_tempdir()
  save_plot(plot_spatial(df, a, b, g), file.path(d, "p.png"), width = 2, dpi = 100, legend = "split")
  expect_true(file.exists(file.path(d, "p-legend.png")))
  expect_lt(dim(png::readPNG(file.path(d, "p-legend.png")))[2], 200)
})
