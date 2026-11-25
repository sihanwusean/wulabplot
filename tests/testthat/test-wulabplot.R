library(ggplot2)

test_that("theme_wulab preserves complete root text inheritance and accepts optional args", {
  th <- theme_wulab()
  expect_s3_class(th, "theme")
  expect_equal(th$text$family, "Arial")
  expect_equal(th$text$size, 6)
  expect_equal(th$text$colour, "black")
  expect_equal(th$text$face, "plain")

  th_custom <- theme_wulab(base_size = 8, base_family = "sans", base_linewidth_pt = 1)
  expect_equal(th_custom$text$size, 8)
  expect_equal(th_custom$text$family, "sans")
})

test_that("scale_*_wulab handles discrete, continuous, Date, partial matching, and reuse", {
  # Partial match "div" uses gradient2 with midpoint = 0
  df_div <- data.frame(x = 1:4, y = c(-1, 0, 2, 5))
  p_div <- ggplot(df_div, aes(x, y, fill = y)) +
    geom_col() +
    scale_fill_wulab(type = "div")
  b_div <- ggplot_build(p_div)
  sc_div <- b_div$plot$scales$get_scales("fill")
  expect_false(sc_div$is_discrete())
  # y = 0 maps to pure white
  expect_equal(tolower(b_div$data[[1]]$fill[2]), "#ffffff")

  # Date aesthetic is auto-detected as continuous
  df_date <- data.frame(
    x = 1:4,
    y = 1:4,
    d = seq(as.Date("2026-01-01"), by = "10 days", length.out = 4)
  )
  p_date <- ggplot(df_date, aes(x, y, color = d)) +
    geom_point() +
    scale_color_wulab(type = "sequential-magenta", name = "Sample Date")
  b_date <- ggplot_build(p_date)
  sc_date <- b_date$plot$scales$get_scales("colour")
  expect_false(sc_date$is_discrete())
  expect_equal(sc_date$name, "Sample Date")

  # Discrete factor works on both ggplot2 3.4.x and 3.5+
  p_disc <- ggplot(mtcars, aes(factor(cyl), mpg, fill = factor(cyl))) +
    geom_boxplot() +
    scale_fill_wulab(type = "qualitative-light")
  b_disc <- ggplot_build(p_disc)
  expect_true(b_disc$plot$scales$get_scales("fill")$is_discrete())

  # Reusing a plot with %+% resets scale range cleanly
  df_a <- data.frame(x = 1:3, y = 1:3, v = c(1, 5, 10))
  df_b <- data.frame(x = 1:3, y = 1:3, v = c(10, 50, 100))
  p_base <- ggplot(df_a, aes(x, y, color = v)) +
    geom_point() +
    scale_color_wulab(type = "sequential", name = "Expr")
  invisible(ggplot_build(p_base))
  b_reused <- ggplot_build(p_base %+% df_b)
  expect_equal(b_reused$plot$scales$get_scales("colour")$get_limits(), c(10, 100))

  # Invalid palette type fails immediately
  expect_error(scale_color_wulab(type = "nonexistent_palette"))
})

test_that("save_wulab exports PDF/PNG cleanly without stray Rplots.pdf and handles colorbars", {
  skip_if_not(isTRUE(capabilities("cairo")))

  out_pdf <- tempfile(fileext = ".pdf")
  out_png <- tempfile(fileext = ".png")
  on.exit(unlink(c(out_pdf, out_png)), add = TRUE)

  df_hm <- expand.grid(S = paste0("S", 1:4), G = paste0("G", 1:4))
  df_hm$Expr <- seq_len(nrow(df_hm))

  # Vertical colorbar
  p_v <- ggplot(df_hm, aes(S, G, fill = Expr)) +
    geom_tile() +
    scale_fill_wulab(type = "sequential-hc", limits = c(0, 16)) +
    labs(title = "Long Plot Title That Extends Past Panel Boundary") +
    theme_wulab()
  expect_message(save_wulab(out_pdf, p_v, type = "2x2"), "Successfully saved plot")
  expect_true(file.exists(out_pdf))
  expect_gt(file.info(out_pdf)$size, 0)

  # Horizontal colorbar on right
  p_h <- p_v + theme(legend.position = "right", legend.direction = "horizontal")
  expect_message(save_wulab(out_png, p_h, type = "2x2"), "Successfully saved plot")
  expect_true(file.exists(out_png))
  expect_gt(file.info(out_png)$size, 0)

  # Invalid custom dimensions error cleanly
  expect_error(save_wulab(out_pdf, p_v, custom_width = -1, custom_height = 2))
})

test_that("palette visualizers validate inputs", {
  expect_error(show_color_sequential(type = "invalid_family"))
  expect_error(show_color_sequential(n = 0))
  expect_error(show_color_diverging(n = -2))
})
