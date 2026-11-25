#' Save Plot with Forced Panel Size
#'
#' @description
#' Saves ggplot objects with absolute panel dimensions across various formats.
#' Automatically handles faceting to ensure each individual panel is the
#' requested size (e.g., exactly 2x2 cm).
#' This function ensures every figure panel is exactly the
#' requested size in centimeters, facilitating perfect alignment in Illustrator.
#'
#' @param filename Character or ggplot object. Output filename with extension (.pdf, .png, .tiff, .tif).
#' Can be passed as the first positional argument (matching \code{ggsave}), or omitted to default to \code{"plot.pdf"}.
#' @param plot A ggplot object or character filename. Defaults to \code{last_plot()}.
#' @param type (Optional) Character. Choice of standard dimensions: "2x2", "2.58x2", "4.9x2", "2x4.9", "4.9x4.9". If omitted and no custom dimensions are specified, defaults to "2x2" with a warning reminder.
#' @param custom_width (Optional) Numeric. Manual width for the panel in cm.
#' @param custom_height (Optional) Numeric. Manual height for the panel in cm.
#' @param dpi (Optional) Numeric. Resolution for raster formats (PNG/TIFF). Default is 300.
#' @param match_colorbar (Optional) Logical. If \code{TRUE} (default), automatically scales continuous colorbar legends to match the exact panel dimension (height for vertical colorbars, width for horizontal colorbars) with symmetrical alignment.
#' @param preserve_overflow (Optional) Logical. If \code{TRUE} (default), detects elements exceeding the canvas boundary (such as wide titles or top/bottom legends) and pads outer margins so all elements remain within the artboard for downstream vector editing, while preserving exact data panel dimensions.
#' @param p Deprecated/Legacy parameter for specifying the plot object. Maintained for backwards compatibility.
#'
#' @details
#' The function is facet-aware; it identifies every panel in the plot
#' (including those created by \code{facet_wrap} or \code{facet_grid})
#' and applies the specified dimensions to each. The final figure size is
#' calculated automatically to accommodate these panels plus all
#' surrounding labels and margins.
#'
#' Supports multiple output formats including PDF, PNG, and TIFF. Vector formats
#' (PDF) are exported via \code{grDevices::cairo_pdf}, while raster formats
#' (PNG, TIFF) utilize Cairo-based devices to ensure consistent font rendering,
#' transparency, and high-resolution output suitable for both digital presentations
#' and high-impact publications.
#'
#' @section Standard Presets (cm):
#' \itemize{
#'   \item \bold{2x2}: Standard square panel.
#'   \item \bold{2.58x2}: Wide format for multi-group plots.
#'   \item \bold{4.9x2/2x4.9}: Specialized rectangular panels for
#'   kinetic data or vertical profiling.
#'   \item \bold{4.9x4.9}: Big square panel for larger data set.
#' }
#'
#' @examples
#' \donttest{
#' library(ggplot2)
#' p <- ggplot(mtcars, aes(wt, mpg)) +
#'   geom_point() +
#'   theme_wulab()
#'
#' # Save using filename as first positional argument (matching ggsave)
#' save_wulab(tempfile(fileext = ".pdf"), p, type = "2x2")
#'
#' # Save last_plot() with automatic .pdf extension
#' save_wulab(tempfile(), type = "2x2")
#' }
#'
#' @export
save_wulab <- function(filename = NULL,
                       plot = NULL,
                       type = NULL,
                       custom_width = NULL,
                       custom_height = NULL,
                       dpi = 300,
                       match_colorbar = TRUE,
                       preserve_overflow = TRUE,
                       p = NULL) {

  # 1. Flexible Argument Resolution (Supports filename as 1st arg or plot as 1st arg)
  target_p <- NULL
  target_filename <- NULL

  # Check 'p' (legacy parameter)
  if (!is.null(p)) {
    if (inherits(p, "ggplot") || inherits(p, "gtable") || inherits(p, "grob")) {
      target_p <- p
    } else if (is.character(p)) {
      target_filename <- p
    }
  }

  # Check 'plot' argument
  if (!is.null(plot)) {
    if (inherits(plot, "ggplot") || inherits(plot, "gtable") || inherits(plot, "grob")) {
      target_p <- plot
    } else if (is.character(plot)) {
      target_filename <- plot
    }
  }

  # Check 'filename' argument (which can be a string or a ggplot object if passed positionally)
  if (!is.null(filename)) {
    if (inherits(filename, "ggplot") || inherits(filename, "gtable") || inherits(filename, "grob")) {
      target_p <- filename
    } else if (is.character(filename)) {
      target_filename <- filename
    }
  }

  # Assign defaults if still unresolved
  if (is.null(target_p)) {
    target_p <- ggplot2::last_plot()
  }
  if (is.null(target_filename)) {
    target_filename <- "plot.pdf"
  }

  if (is.null(target_p)) {
    stop("Wu Lab Error: No plot found to save.")
  }

  # 2. Check Extension and Smart Default (.pdf)
  ext <- tolower(tools::file_ext(target_filename))
  if (ext == "") {
    ext <- "pdf"
    target_filename <- paste0(target_filename, ".pdf")
  }

  supported_exts <- c("pdf", "png", "tiff", "tif")
  if (!ext %in% supported_exts) {
    stop("Wu Lab Error: Unsupported format. Use: ", paste(supported_exts, collapse = ", "))
  }

  # 3. Create Parent Directory Automatically if missing
  dir_path <- dirname(target_filename)
  if (dir_path != "." && !dir.exists(dir_path)) {
    dir.create(dir_path, recursive = TRUE, showWarnings = FALSE)
  }

  # 4. Validate Dimensions & Check Missing 'type' Warning
  is_raw_grob <- inherits(target_p, "gtable") || inherits(target_p, "grob")

  dims <- list(
    "2x2"     = c(2, 2),
    "2.58x2"  = c(2.58, 2),
    "4.9x2"   = c(4.9, 2),
    "2x4.9"   = c(2, 4.9),
    "4.9x4.9" = c(4.9, 4.9)
  )

  # Check custom input symmetry
  if (is.null(custom_width) != is.null(custom_height)) {
    stop("Wu Lab Error: Provide both custom_width and custom_height for custom sizing.")
  }

  pw <- NULL
  ph <- NULL
  if (!is.null(custom_width)) {
    if (!is.numeric(custom_width) || !is.numeric(custom_height) ||
        length(custom_width) != 1 || length(custom_height) != 1 ||
        custom_width <= 0 || custom_height <= 0) {
      stop("Wu Lab Error: custom_width and custom_height must be positive numeric values.")
    }
    pw <- custom_width
    ph <- custom_height
  } else if (!is_raw_grob) {
    if (is.null(type)) {
      warning("Wu Lab Warning: 'type' parameter was omitted; defaulting to '2x2' cm. Please specify 'type' explicitly (e.g., type = \"2x2\", \"2.58x2\", \"2x4.9\", \"4.9x2\", \"4.9x4.9\") or provide custom dimensions (custom_width and custom_height).", call. = FALSE)
      type <- "2x2"
    }
    if (is.null(dims[[type]])) {
      stop(
        "Wu Lab Error: Unknown type '", type, "'. Please choose one of the standard types: ",
        paste(names(dims), collapse = ", "),
        ", or specify 'custom_width' and 'custom_height' (in cm) if standard dimensions are not suitable."
      )
    }
    pw <- dims[[type]][1]
    ph <- dims[[type]][2]
  }

  # 5. Process Grob Logic inside a scratch null device (no Cairo DLL needed, no stray Rplots.pdf)
  grDevices::pdf(NULL)
  scratch_dev <- grDevices::dev.cur()

  tryCatch({
    suppressWarnings({
      if (is_raw_grob) {
        gt <- target_p
        if (!is.null(custom_width) && !is.null(custom_height)) {
          fw <- custom_width
          fh <- custom_height
        } else {
          fw <- grid::convertWidth(sum(gt$widths), "cm", valueOnly = TRUE)
          fh <- grid::convertHeight(sum(gt$heights), "cm", valueOnly = TRUE)
        }
      } else {
        # Apply native colorbar length before ggplotGrob() so bar, ticks, and labels stay 100% aligned
        if (isTRUE(match_colorbar)) {
          target_p <- .apply_colorbar_dimensions(target_p, pw, ph)
        }

        gt <- ggplot2::ggplotGrob(target_p)
        panel_indices <- grep("^panel", gt$layout$name)

        if (length(panel_indices) == 0) {
          stop("The provided object does not contain any ggplot panels.")
        }

        panel_cols <- unique(gt$layout$l[panel_indices])
        panel_rows <- unique(gt$layout$t[panel_indices])

        gt$widths[panel_cols]  <- grid::unit(pw, "cm")
        gt$heights[panel_rows] <- grid::unit(ph, "cm")

        # Align colorbar flush with panel axes and center horizontal colorbar side titles
        if (isTRUE(match_colorbar)) {
          gt <- .scale_colorbar_gtable(gt, pw, ph)
        }

        # Preserve overflow elements (legends, wide titles) so they remain editable in Illustrator
        if (isTRUE(preserve_overflow)) {
          gt <- .pad_overflow_gtable(gt)
        }

        fw <- grid::convertWidth(sum(gt$widths), "cm", valueOnly = TRUE)
        fh <- grid::convertHeight(sum(gt$heights), "cm", valueOnly = TRUE)
      }
    })
  }, finally = {
    if (scratch_dev %in% grDevices::dev.list()) {
      grDevices::dev.off(scratch_dev)
    }
  })

  # 6. Open Graphics Device (prefer Cairo; fall back cleanly to Quartz on macOS or default device)
  fw_in <- fw / 2.54
  fh_in <- fh / 2.54
  is_macos <- identical(Sys.info()[["sysname"]], "Darwin")
  prev_dev <- grDevices::dev.cur()

  open_cairo <- function() {
    if (ext == "pdf") {
      grDevices::cairo_pdf(filename = target_filename, width = fw_in, height = fh_in,
                           family = "Arial", bg = "transparent")
    } else if (ext == "png") {
      grDevices::png(filename = target_filename, width = fw_in, height = fh_in,
                     units = "in", res = dpi, bg = "transparent", type = "cairo")
    } else if (ext %in% c("tiff", "tif")) {
      grDevices::tiff(filename = target_filename, width = fw_in, height = fh_in,
                      units = "in", res = dpi, compression = "lzw", type = "cairo")
    }
  }

  cairo_ok <- FALSE
  if (isTRUE(capabilities("cairo"))) {
    tryCatch({
      open_cairo()
      cairo_ok <- (grDevices::dev.cur() != prev_dev)
    }, warning = function(w) {
      if (grepl("cairo", conditionMessage(w), ignore.case = TRUE)) {
        if (grDevices::dev.cur() != prev_dev) grDevices::dev.off()
      }
    }, error = function(e) {
      if (grDevices::dev.cur() != prev_dev) grDevices::dev.off()
    })
  }

  if (!cairo_ok) {
    if (is_macos) {
      warning("Wu Lab Note: Cairo DLL unavailable (XQuartz may need reinstall). Falling back to native macOS Quartz device.", call. = FALSE)
      if (ext == "pdf") {
        grDevices::quartz(type = "pdf", file = target_filename, width = fw_in, height = fh_in,
                          family = "Arial", bg = "transparent")
      } else if (ext == "png") {
        grDevices::png(filename = target_filename, width = fw_in, height = fh_in,
                       units = "in", res = dpi, bg = "transparent", type = "quartz")
      } else if (ext %in% c("tiff", "tif")) {
        grDevices::tiff(filename = target_filename, width = fw_in, height = fh_in,
                        units = "in", res = dpi, compression = "lzw", type = "quartz")
      }
    } else {
      warning("Wu Lab Note: Cairo graphics unavailable; falling back to default R graphics device.", call. = FALSE)
      if (ext == "pdf") {
        grDevices::pdf(file = target_filename, width = fw_in, height = fh_in, bg = "transparent")
      } else if (ext == "png") {
        grDevices::png(filename = target_filename, width = fw_in, height = fh_in,
                       units = "in", res = dpi, bg = "transparent")
      } else if (ext %in% c("tiff", "tif")) {
        grDevices::tiff(filename = target_filename, width = fw_in, height = fh_in,
                        units = "in", res = dpi, compression = "lzw")
      }
    }
  }

  if (grDevices::dev.cur() == prev_dev) {
    stop("Wu Lab Error: Failed to open graphics device for '", target_filename, "'.")
  }

  # Ensure the exact opened device closes even if drawing fails
  dev_id <- grDevices::dev.cur()
  on.exit(if (dev_id %in% grDevices::dev.list()) grDevices::dev.off(dev_id), add = TRUE)

  grid::grid.draw(gt)

  # 7. Success Messaging
  message(sprintf("Successfully saved plot: %s", target_filename))
  if (!is_raw_grob) {
    message(sprintf("  - Individual panel size: %s x %s cm", pw, ph))
  }
  message(sprintf("  - Total figure size: %.2f x %.2f cm (Format: %s)", fw, fh, toupper(ext)))
}

# --- INTERNAL COLORBAR SCALING HELPERS ---

.sum_abs_units <- function(u) {
  keep <- !grepl("null|npc", grid::unitType(u))
  if (any(keep)) sum(u[keep]) else grid::unit(0, "cm")
}

.apply_colorbar_dimensions <- function(p, pw, ph) {
  if (!inherits(p, "ggplot")) return(p)

  # Determine effective legend direction from plot theme
  th <- ggplot2::theme_get() + p$theme
  leg_pos <- th$legend.position
  if (is.character(leg_pos) && length(leg_pos) == 1 && leg_pos == "none") return(p)

  leg_dir <- th$legend.direction
  if (is.null(leg_dir) || identical(leg_dir, "auto")) {
    is_horiz <- is.character(leg_pos) && leg_pos[1] %in% c("top", "bottom")
  } else {
    is_horiz <- identical(leg_dir, "horizontal")
  }

  # Inspect built scales to find which colour/fill aesthetics are continuous colorbars
  built <- ggplot2::ggplot_build(p)
  target_aesthetics <- character(0)
  for (sc in built$plot$scales$scales) {
    aes_match <- intersect(sc$aesthetics, c("colour", "fill"))
    if (length(aes_match) == 0) next
    if (isTRUE(sc$is_discrete())) next
    g_spec <- if (!is.null(p$guides[[aes_match[1]]])) p$guides[[aes_match[1]]] else sc$guide
    if (identical(g_spec, "none") || identical(g_spec, FALSE)) next
    target_aesthetics <- unique(c(target_aesthetics, aes_match[1]))
  }

  if (length(target_aesthetics) == 0) return(p)

  new_guides <- list()
  for (aes_name in target_aesthetics) {
    existing <- p$guides[[aes_name]]
    g_dir <- if (inherits(existing, "guide") && !is.null(existing$direction)) existing$direction else NULL
    use_horiz <- if (!is.null(g_dir)) identical(g_dir, "horizontal") else is_horiz

    if (inherits(existing, "guide")) {
      g_mod <- existing
      if (use_horiz) {
        g_mod$barwidth <- grid::unit(pw, "cm")
      } else {
        g_mod$barheight <- grid::unit(ph, "cm")
      }
      new_guides[[aes_name]] <- g_mod
    } else if (inherits(existing, "Guide")) {
      # ggplot2 >= 3.5.0 Guide ggproto object
      g_mod <- ggplot2::ggproto(NULL, existing)
      g_params <- g_mod$params
      if (use_horiz) {
        g_params$theme <- (if (!is.null(g_params$theme)) g_params$theme else ggplot2::theme()) +
          ggplot2::theme(legend.key.width = grid::unit(pw, "cm"))
      } else {
        g_params$theme <- (if (!is.null(g_params$theme)) g_params$theme else ggplot2::theme()) +
          ggplot2::theme(legend.key.height = grid::unit(ph, "cm"))
      }
      g_mod$params <- g_params
      new_guides[[aes_name]] <- g_mod
    } else {
      if (use_horiz) {
        new_guides[[aes_name]] <- ggplot2::guide_colorbar(barwidth = grid::unit(pw, "cm"))
      } else {
        new_guides[[aes_name]] <- ggplot2::guide_colorbar(barheight = grid::unit(ph, "cm"))
      }
    }
  }

  p + do.call(ggplot2::guides, new_guides)
}

.scale_colorbar_gtable <- function(gt, pw, ph) {
  gbox_indices <- grep("^guide-box", gt$layout$name)
  if (length(gbox_indices) == 0) return(gt)

  panel_idx <- grep("^panel", gt$layout$name)
  panel_cols <- unique(gt$layout$l[panel_idx])
  panel_rows <- unique(gt$layout$t[panel_idx])

  for (idx in gbox_indices) {
    gbox <- gt$grobs[[idx]]
    if (!inherits(gbox, "gtable")) next

    is_beside_panel <- !(gt$layout$l[idx] %in% panel_cols)
    is_above_below  <- !(gt$layout$t[idx] %in% panel_rows)

    for (i in seq_along(gbox$grobs)) {
      sub_gt <- gbox$grobs[[i]]
      if (!inherits(sub_gt, "gtable")) next
      sub_gt <- .align_colorbar_sub_gt(
        sub_gt,
        is_beside_panel = is_beside_panel,
        is_above_below  = is_above_below
      )
      gbox$grobs[[i]] <- sub_gt
      gbox$widths[gbox$layout$l[i]]  <- .sum_abs_units(sub_gt$widths)
      gbox$heights[gbox$layout$t[i]] <- .sum_abs_units(sub_gt$heights)
    }

    gt$grobs[[idx]] <- gbox

    # If a vertical colorbar's legend title extends above panel_row, check whether
    # a wide plot title horizontally overlaps the guide-box; if so, lift the title.
    if (is_beside_panel) {
      gbox_h <- grid::convertHeight(.sum_abs_units(gbox$heights), "cm", valueOnly = TRUE)
      panel_h <- grid::convertHeight(sum(gt$heights[panel_rows]), "cm", valueOnly = TRUE)
      overhang_top <- max(0, (gbox_h - panel_h) / 2)
      title_idx <- which(gt$layout$name == "title")
      if (overhang_top > 0.05 && length(title_idx) > 0) {
        tg <- gt$grobs[[title_idx[1]]]
        if (!is.null(tg) && !inherits(tg, "zeroGrob") && inherits(tg, "titleGrob") && length(tg$children) > 0) {
          col_w <- vapply(seq_along(gt$widths), function(j) grid::convertWidth(gt$widths[j], "cm", valueOnly = TRUE), numeric(1))
          col_l <- c(0, cumsum(col_w)[-length(col_w)])
          col_r <- cumsum(col_w)
          tw <- grid::convertWidth(grid::grobWidth(tg$children[[1]]), "cm", valueOnly = TRUE)
          hj <- if (!is.null(tg$children[[1]]$hjust)) as.numeric(tg$children[[1]]$hjust) else 0.5
          tl_cell <- col_l[gt$layout$l[title_idx[1]]]
          tr_cell <- col_r[gt$layout$r[title_idx[1]]]
          anchor_x <- tl_cell + hj * (tr_cell - tl_cell)
          title_l <- anchor_x - hj * tw
          title_r <- anchor_x + (1 - hj) * tw
          guide_l <- col_l[gt$layout$l[idx]]
          guide_r <- col_r[gt$layout$r[idx]]
          if ((title_r + 0.08) > guide_l && (title_l - 0.08) < guide_r) {
            t_row <- gt$layout$t[title_idx[1]]
            gt <- gtable::gtable_add_rows(gt, heights = grid::unit(overhang_top, "cm"), pos = t_row)
          }
        }
      }
    }
  }
  return(gt)
}

.align_colorbar_sub_gt <- function(gtbl, is_beside_panel = TRUE, is_above_below = FALSE) {
  bar_idx <- which(gtbl$layout$name == "bar")
  if (length(bar_idx) > 0) {
    bar_idx <- bar_idx[1]
    bar_row <- gtbl$layout$t[bar_idx]
    bar_col <- gtbl$layout$l[bar_idx]
    bar_w <- grid::convertWidth(gtbl$widths[bar_col], "cm", valueOnly = TRUE)
    bar_h <- grid::convertHeight(gtbl$heights[bar_row], "cm", valueOnly = TRUE)

    if (bar_h >= bar_w) {
      # Vertical colorbar beside panel: match bottom padding to top space so
      # bar bottom aligns flush with x-axis and bar top aligns flush with panel top
      if (is_beside_panel) {
        top_space <- if (bar_row > 1) sum(gtbl$heights[seq_len(bar_row - 1)]) else grid::unit(0, "cm")
        if (bar_row < length(gtbl$heights)) {
          gtbl$heights[length(gtbl$heights)] <- top_space
        } else {
          gtbl <- gtable::gtable_add_rows(gtbl, heights = top_space, pos = -1)
        }
      }
    } else {
      # Horizontal colorbar: center side title vertically on the bar itself
      title_idx <- which(gtbl$layout$name == "title")
      if (length(title_idx) > 0 && gtbl$layout$l[title_idx[1]] != bar_col) {
        gtbl$layout$t[title_idx[1]] <- bar_row
        gtbl$layout$b[title_idx[1]] <- bar_row
      }
      # If horizontal colorbar sits above/below panel, balance left/right padding
      if (is_above_below) {
        left_space <- if (bar_col > 1) sum(gtbl$widths[seq_len(bar_col - 1)]) else grid::unit(0, "cm")
        if (bar_col < length(gtbl$widths)) {
          gtbl$widths[length(gtbl$widths)] <- left_space
        } else {
          gtbl <- gtable::gtable_add_cols(gtbl, widths = left_space, pos = -1)
        }
      }
    }
  } else {
    for (j in seq_along(gtbl$grobs)) {
      if (inherits(gtbl$grobs[[j]], "gtable")) {
        gtbl$grobs[[j]] <- .align_colorbar_sub_gt(
          gtbl$grobs[[j]],
          is_beside_panel = is_beside_panel,
          is_above_below  = is_above_below
        )
      }
    }
  }
  return(gtbl)
}

# --- INTERNAL OVERFLOW PADDING HELPER ---

.pad_overflow_gtable <- function(gt) {
  col_widths_cm <- vapply(seq_along(gt$widths), function(j) {
    grid::convertWidth(gt$widths[j], "cm", valueOnly = TRUE)
  }, FUN.VALUE = numeric(1))
  row_heights_cm <- vapply(seq_along(gt$heights), function(j) {
    grid::convertHeight(gt$heights[j], "cm", valueOnly = TRUE)
  }, FUN.VALUE = numeric(1))

  col_lefts <- c(0, cumsum(col_widths_cm)[-length(col_widths_cm)])
  col_rights <- cumsum(col_widths_cm)
  total_w <- sum(col_widths_cm)

  row_tops <- c(0, cumsum(row_heights_cm)[-length(row_heights_cm)])
  row_bottoms <- cumsum(row_heights_cm)
  total_h <- sum(row_heights_cm)

  max_overflow_l <- 0
  max_overflow_r <- 0
  max_overflow_t <- 0
  max_overflow_b <- 0

  # Check all grobs except panel, axis, and background
  check_indices <- grep("^panel|^axis|^background", gt$layout$name, invert = TRUE)

  for (i in check_indices) {
    g <- gt$grobs[[i]]
    if (is.null(g) || inherits(g, "zeroGrob")) next

    # Measure width
    gw <- 0
    if (inherits(g, "gtable")) {
      if (!is.null(g$vp$width) && inherits(g$vp$width, "unit")) {
        gw <- grid::convertWidth(g$vp$width, "cm", valueOnly = TRUE)
      } else {
        valid_w <- !grepl("null|npc", grid::unitType(g$widths))
        if (any(valid_w)) gw <- grid::convertWidth(sum(g$widths[valid_w]), "cm", valueOnly = TRUE)
      }
    } else if (inherits(g, "titleGrob") && length(g$children) > 0) {
      gw <- grid::convertWidth(grid::grobWidth(g$children[[1]]), "cm", valueOnly = TRUE)
    } else {
      gw <- tryCatch(grid::convertWidth(grid::grobWidth(g), "cm", valueOnly = TRUE), error = function(e) 0)
    }

    # Measure height
    gh <- 0
    if (inherits(g, "gtable")) {
      if (!is.null(g$vp$height) && inherits(g$vp$height, "unit")) {
        gh <- grid::convertHeight(g$vp$height, "cm", valueOnly = TRUE)
      } else {
        valid_h <- !grepl("null|npc", grid::unitType(g$heights))
        if (any(valid_h)) gh <- grid::convertHeight(sum(g$heights[valid_h]), "cm", valueOnly = TRUE)
      }
    } else if (inherits(g, "titleGrob") && length(g$children) > 0) {
      gh <- grid::convertHeight(grid::grobHeight(g$children[[1]]), "cm", valueOnly = TRUE)
    } else {
      gh <- tryCatch(grid::convertHeight(grid::grobHeight(g), "cm", valueOnly = TRUE), error = function(e) 0)
    }

    l_col <- gt$layout$l[i]
    r_col <- gt$layout$r[i]
    cell_l <- col_lefts[l_col]
    cell_r <- col_rights[r_col]

    # Check horizontal bounds using true hjust anchor
    if (gw > (cell_r - cell_l)) {
      hjust <- 0.5
      if (inherits(g, "titleGrob") && length(g$children) > 0 && !is.null(g$children[[1]]$hjust)) {
        hjust <- as.numeric(g$children[[1]]$hjust)
      }
      anchor_x <- cell_l + hjust * (cell_r - cell_l)
      grob_l <- anchor_x - hjust * gw
      grob_r <- anchor_x + (1 - hjust) * gw
      if (grob_l < 0) max_overflow_l <- max(max_overflow_l, -grob_l)
      if (grob_r > total_w) max_overflow_r <- max(max_overflow_r, grob_r - total_w)
    }

    t_row <- gt$layout$t[i]
    b_row <- gt$layout$b[i]
    cell_t <- row_tops[t_row]
    cell_b <- row_bottoms[b_row]

    # Check vertical bounds using true vjust anchor
    if (gh > (cell_b - cell_t)) {
      vjust <- 0.5
      if (inherits(g, "titleGrob") && length(g$children) > 0 && !is.null(g$children[[1]]$vjust)) {
        vjust <- as.numeric(g$children[[1]]$vjust)
      }
      anchor_y <- cell_b - vjust * (cell_b - cell_t)
      grob_t <- anchor_y - (1 - vjust) * gh
      grob_b <- anchor_y + vjust * gh
      if (grob_t < 0) max_overflow_t <- max(max_overflow_t, -grob_t)
      if (grob_b > total_h) max_overflow_b <- max(max_overflow_b, grob_b - total_h)
    }
  }

  # Safety margin of 0.05 cm if overflow occurs
  buffer <- 0.05
  if (max_overflow_l > 0.01) {
    gt <- gtable::gtable_add_cols(gt, widths = grid::unit(max_overflow_l + buffer, "cm"), pos = 0)
  }
  if (max_overflow_r > 0.01) {
    gt <- gtable::gtable_add_cols(gt, widths = grid::unit(max_overflow_r + buffer, "cm"), pos = -1)
  }
  if (max_overflow_t > 0.01) {
    gt <- gtable::gtable_add_rows(gt, heights = grid::unit(max_overflow_t + buffer, "cm"), pos = 0)
  }
  if (max_overflow_b > 0.01) {
    gt <- gtable::gtable_add_rows(gt, heights = grid::unit(max_overflow_b + buffer, "cm"), pos = -1)
  }

  return(gt)
}

