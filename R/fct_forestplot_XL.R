#' Export a forest plot table to Excel
#'
#' @description Writes the content of [fct_forestplot()] to an XLSX file: one row per
#'              category with the (optional) arithmetic mean and its U%, the median of
#'              the simulations, its U% and confidence interval as numbers with the
#'              table format (spanners, headers, number formats), and the forest plot
#'              of each row as an image in the last column, with a shared x axis below.
#'
#' @inheritParams fct_forestplot_gg
#' @param .path_out Path of the XLSX file to write.
#' @param .sheet character, name of the tab.
#'
#' @return The path of the XLSX file, invisibly.
#'
#' @importFrom rlang .data
#'
#' @examples
#' res <- data.frame(
#'   period_type = c("REF", "E-MON", "ER-MON"),
#'   E_ari = c(5e6, 2.4e6, 2.6e6), E_U_ari = c(25, 45, 56),
#'   E = c(4.9e6, 2.3e6, 2.5e6), E_U = c(24, 47, 58),
#'   E_cilower = c(3.7e6, 1.2e6, 1.1e6), E_ciupper = c(6.1e6, 3.5e6, 4e6)
#' )
#'
#' fct_forestplot_XL(
#'   .data = res, .id = period_type, .value_ari = E_ari, .uperc_ari = E_U_ari,
#'   .value = E, .uperc = E_U, .cilower = E_cilower, .ciupper = E_ciupper,
#'   .id_colname = "Time periods", .conflevel = "90%",
#'   .path_out = tempfile(fileext = ".xlsx")
#' )
#'
#' @export
fct_forestplot_XL <- function(
    .data,
    .id,
    .value_ari = NULL,
    .uperc_ari = NULL,
    .value,
    .uperc,
    .cilower,
    .ciupper,
    .id_colname,
    .conflevel,
    .title = NULL,
    .path_out,
    .sheet = "ER table"
){

  ## !!! FOR TESTING ONLY
  # .data <- rv$mcs$res_ER3 ; .id_colname <- "Time periods" ; .conflevel <- "90%"
  # .title <- "Emission reductions" ; .path_out <- "test.xlsx" ; .sheet <- "ER table"
  ## !!!

  ##
  ## 1. Table content ##########################################################
  ##

  has_ari  <- !rlang::quo_is_null(rlang::enquo(.value_ari))
  has_uari <- has_ari && !rlang::quo_is_null(rlang::enquo(.uperc_ari))

  ## U% are in percent in the inputs, written as fractions with a % format
  tbl <- .data |>
    dplyr::transmute(
      id    = as.character({{ .id }}),
      value = {{ .value }},
      u     = {{ .uperc }} / 100,
      lower = {{ .cilower }},
      upper = {{ .ciupper }}
    )
  ## Pull before mutate(): inside mutate(), .data is the pronoun, not the input
  if (has_ari) {
    ari <- dplyr::pull(.data, {{ .value_ari }})
    tbl <- dplyr::mutate(tbl, ari = ari, .after = "id")
  }
  if (has_uari) {
    uari <- dplyr::pull(.data, {{ .uperc_ari }}) / 100
    tbl  <- dplyr::mutate(tbl, uari = uari, .after = "ari")
  }
  tbl$plot <- NA_character_

  headers <- c(
    id = .id_colname, ari = "tCO2/year", uari = "U (%)", value = "E (tCO2/y)", u = "U (%)",
    lower = paste0("CI lower (", .conflevel, ")"), upper = paste0("CI upper (", .conflevel, ")"), plot = ""
  )[names(tbl)]
  num_fmt <- c(ari = "#,##0", uari = "0.0%", value = "#,##0", u = "0%", lower = "#,##0", upper = "#,##0")

  n      <- nrow(tbl)
  n_col  <- ncol(tbl)
  let    <- stats::setNames(openxlsx2::int2col(seq_len(n_col)), names(tbl))
  r_span <- 3
  r_head <- 4
  rows   <- r_head + seq_len(n)

  ##
  ## 2. Workbook ###############################################################
  ##

  wb <- openxlsx2::wb_workbook()
  wb$add_worksheet(.sheet, grid_lines = FALSE)

  ## + Title, spanners and headers ----
  if (!is.null(.title)) {
    wb$add_data(sheet = .sheet, x = .title, dims = "A1")
    wb$add_font(sheet = .sheet, dims = "A1", bold = TRUE, size = 14)
  }

  spans <- list(
    if (has_ari) list(label = "Arithmetic mean", from = "ari", to = if (has_uari) "uari" else "ari"),
    list(label = "MCS results", from = "value", to = "plot")
  )
  for (s in Filter(Negate(is.null), spans)) {
    dims <- paste0(let[[s$from]], r_span, ":", let[[s$to]], r_span)
    wb$add_data(sheet = .sheet, x = s$label, dims = paste0(let[[s$from]], r_span))
    wb$merge_cells(sheet = .sheet, dims = dims)
    wb$add_font(sheet = .sheet, dims = dims, bold = TRUE)
    wb$add_cell_style(sheet = .sheet, dims = dims, horizontal = "center")
    wb$add_border(sheet = .sheet, dims = dims, top_border = NULL, left_border = NULL, right_border = NULL,
                  bottom_border = "thin", bottom_color = openxlsx2::wb_color("FF808080"))
  }

  head_dims <- paste0("A", r_head, ":", let[[n_col]], r_head)
  wb$add_data(sheet = .sheet, x = t(unname(headers)), dims = paste0("A", r_head), col_names = FALSE)
  wb$add_font(sheet = .sheet, dims = head_dims, bold = TRUE)
  wb$add_border(sheet = .sheet, dims = head_dims, top_border = NULL, left_border = NULL, right_border = NULL,
                inner_vgrid = NULL, bottom_border = "medium")

  ## + Values ----
  body_dims <- paste0("A", min(rows), ":", let[[n_col]], max(rows))
  wb$add_data(sheet = .sheet, x = tbl, dims = paste0("A", min(rows)), col_names = FALSE, na.strings = NULL)
  for (col in intersect(names(num_fmt), names(tbl))) {
    wb$add_numfmt(sheet = .sheet, dims = paste0(let[[col]], min(rows), ":", let[[col]], max(rows)), numfmt = num_fmt[[col]])
  }
  wb$add_cell_style(sheet = .sheet, dims = paste0(let[[2]], r_head, ":", let[[n_col]], max(rows)),
                    horizontal = "center", vertical = "center")
  wb$add_cell_style(sheet = .sheet, dims = paste0("A", r_head, ":A", max(rows)), vertical = "center")
  wb$add_border(sheet = .sheet, dims = body_dims, top_border = NULL, left_border = NULL, right_border = NULL,
                inner_vgrid = NULL, inner_hgrid = "thin", inner_hcolor = openxlsx2::wb_color("FFD9D9D9"),
                bottom_border = "thin", bottom_color = openxlsx2::wb_color("FFD9D9D9"))

  ## + Column widths and row heights ----
  wb$set_col_widths(sheet = .sheet, cols = seq_len(n_col), widths = c(24, rep(16, n_col - 2), 32))
  wb$set_row_heights(sheet = .sheet, rows = c(rows, max(rows) + 1), heights = 24)

  ##
  ## 3. Forest plot images #####################################################
  ##

  ## Same range as fct_forestplot(): include 0, extend by 5%
  e_min  <- min(0, tbl$lower, na.rm = TRUE)
  e_max  <- max(0, tbl$upper, na.rm = TRUE)
  p_min  <- e_min - (e_max - e_min) * 0.05
  p_max  <- e_max + (e_max - e_min) * 0.05
  img_w  <- 6.6  ## cm, about the plot column width
  img_h  <- 0.8  ## cm, about the row height
  img_mg <- ggplot2::margin(0, 12, 0, 12)  ## same side margins for rows and axis, to align them

  tmp_dir <- tempfile("forestplot_")
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  for (i in seq_len(n)) {
    gg_row <- ggplot2::ggplot(tbl[i, ]) +
      ggplot2::geom_vline(xintercept = 0, linetype = "dotted", colour = "gray30") +
      ggplot2::geom_segment(ggplot2::aes(x = .data$lower, xend = .data$upper, y = 0, yend = 0), linewidth = 1) +
      ggplot2::geom_point(ggplot2::aes(x = .data$value, y = 0), size = 2.2) +
      ggplot2::coord_cartesian(xlim = c(p_min, p_max), ylim = c(-1, 1), expand = FALSE) +
      ggplot2::theme_void() +
      ggplot2::theme(plot.margin = img_mg)
    f <- file.path(tmp_dir, paste0("row", i, ".png"))
    ggplot2::ggsave(f, gg_row, width = img_w, height = img_h, units = "cm", dpi = 300, bg = "white")
    wb$add_image(sheet = .sheet, dims = paste0(let[["plot"]], rows[i]), file = f,
                 width = img_w, height = img_h, units = "cm")
  }

  ## + Shared x axis, under the last row ----
  gg_axis <- ggplot2::ggplot() +
    ggplot2::geom_blank(ggplot2::aes(x = c(p_min, p_max), y = 0)) +
    ggplot2::scale_x_continuous(labels = function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)) +
    ggplot2::coord_cartesian(xlim = c(p_min, p_max), expand = FALSE) +
    ggplot2::theme_void() +
    ggplot2::theme(
      axis.line.x  = ggplot2::element_line(colour = "gray30"),
      axis.ticks.x = ggplot2::element_line(colour = "gray30"),
      axis.ticks.length.x = ggplot2::unit(2, "pt"),
      axis.text.x  = ggplot2::element_text(size = 6, margin = ggplot2::margin(t = 2)),
      plot.margin  = img_mg
    )
  f_axis <- file.path(tmp_dir, "axis.png")
  ggplot2::ggsave(f_axis, gg_axis, width = img_w, height = img_h, units = "cm", dpi = 300, bg = "white")
  wb$add_image(sheet = .sheet, dims = paste0(let[["plot"]], max(rows) + 1), file = f_axis,
               width = img_w, height = img_h, units = "cm")

  wb$save(file = .path_out, overwrite = TRUE)

  invisible(.path_out)

}
