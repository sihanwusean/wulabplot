#' wulabplot: Standardized Scientific Plotting for Journal Publications
#'
#' @description
#' The wulabplot package provides specialized themes and saving functions
#' to ensure figures meet the requirements of high-impact journals.
#' It enforces minimal 6 pt Arial fonts, 0.5 pt line weights, and consistent
#' panel sizing across all lab publications.
#'
#' @section Main Functions:
#' \itemize{
#'   \item \code{\link{theme_wulab}}: Apply the lab-standard visual theme.
#'   \item \code{\link{save_wulab}}: Export figures with forced panel dimensions.
#'   \item \code{\link{scale_color_wulab}}, \code{\link{scale_fill_wulab}}: Auto-detecting ggplot2 color and fill scales for all lab palettes.
#'   \item \code{\link{show_wulab_colors}}: View the complete Letter-size publication reference guide for all lab palettes with HEX codes, dual continuous/discrete styles, and optional PDF/PNG export.
#'   \item \code{\link{show_color_qualitative}}: View the 18-color 3-tier qualitative palette (Deep, Mid, Light) and 3 background greys.
#'   \item \code{\link{show_color_sequential}}: View sequential palettes (Teal: #d9ed92 to #184e77; Magenta: #fee08b to #4a0e2e).
#'   \item \code{\link{show_color_sequential_hc}}: View high-contrast sequential palettes with a pure white (#ffffff) baseline.
#'   \item \code{\link{show_color_diverging}}: View symmetrical diverging colors, from Burnt-orange (#b03300) to Deep-blue (#026294) via White (#ffffff).
#'   \item \code{\link{show_color_umap}}: View Sasha Trubetskoy's 20-color palette for UMAP cluster visualization.
#' }
#'
#' @docType package
#' @name wulabplot
#' @import ggplot2
#' @import grid
#' @import gtable
#' @import grDevices
"_PACKAGE"
