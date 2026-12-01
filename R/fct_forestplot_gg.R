#' Make a forest plot table as one image (ggplot)
#'
#' @description Same content as [fct_forestplot()]: one row per category with the
#'              (optional) arithmetic mean and its U%, the median of the simulations,
#'              its U% and confidence interval, and a forest plot. The table is drawn
#'              as a single ggplot, so it can be saved as an image (e.g. PNG with
#'              [ggplot2::ggsave()]) without a web browser. The forest plot has an
#'              x axis, shared by all rows.
#'
#' @param .data a data frame containing the simulation aggregated results, for
#'              example \code{rv$mcs$res_ER3} in the app.
#' @param .id the name of the ID column of the data frame.
#' @param .value_ari NULL (default) or the column with the arithmetic mean.
#' @param .uperc_ari NULL (default) or the column with the U% of the arithmetic mean,
#'                   in percent. Only used with \code{.value_ari}.
#' @param .value the column with the median of the simulations.
#' @param .uperc the column with the U% of the simulations, in percent.
#' @param .cilower the column with the lower end of the confidence interval.
#' @param .ciupper the column with the upper end of the confidence interval.
#' @param .id_colname character, header of the ID column.
#' @param .conflevel character, the confidence level, ex. "90%".
#' @param .title character, title of the image. NULL for no title.
#'
#' @return A ggplot object. To save it, a height of \code{1.2 + 0.4 * nrow(.data)}
#'         inches and a width of 12 inches fit the table.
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
#' gg <- fct_forestplot_gg(
#'   .data = res, .id = period_type, .value_ari = E_ari, .uperc_ari = E_U_ari,
#'   .value = E, .uperc = E_U, .cilower = E_cilower, .ciupper = E_ciupper,
#'   .id_colname = "Time periods", .conflevel = "90%"
#' )
#' gg
#'
#' @export
fct_forestplot_gg <- function(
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
    .title = NULL
){

  ## !!! FOR TESTING ONLY
  # .data <- rv$mcs$res_ER3 ; .id_colname <- "Time periods" ; .conflevel <- "90%" ; .title <- NULL
  ## !!!

  ##
  ## 1. Table content ##########################################################
  ##

  has_ari  <- !rlang::quo_is_null(rlang::enquo(.value_ari))
  has_uari <- has_ari && !rlang::quo_is_null(rlang::enquo(.uperc_ari))

  fmt_n <- function(x) ifelse(is.na(x), "-", format(round(x), big.mark = ",", scientific = FALSE, trim = TRUE))
  fmt_u <- function(x, d) ifelse(is.na(x), "-", paste0(format(round(x, d), nsmall = d, trim = TRUE), "%"))

  tbl <- .data |>
    dplyr::transmute(
      id    = as.character({{ .id }}),
      value = {{ .value }},
      lower = {{ .cilower }},
      upper = {{ .ciupper }},
      t_val = fmt_n(.data$value),
      t_u   = fmt_u({{ .uperc }}, 0),
      t_ci  = paste0("(", fmt_n(.data$lower), " - ", fmt_n(.data$upper), ")")
    )
  if (has_ari)  tbl$t_ari  <- fmt_n(dplyr::pull(.data, {{ .value_ari }}))
  if (has_uari) tbl$t_uari <- fmt_u(dplyr::pull(.data, {{ .uperc_ari }}), 1)

  n <- nrow(tbl)
  tbl$y <- rev(seq_len(n))

  ## + Columns: name in tbl, header, width (plot units) and spanner ----
  cols <- dplyr::tibble(
    col     = c("id", if (has_ari) "t_ari", if (has_uari) "t_uari", "t_val", "t_u", "t_ci"),
    header  = c(.id_colname, if (has_ari) "tCO2/year", if (has_uari) "U (%)", "E (tCO2/y)", "U (%)", paste0("CI (", .conflevel, ")")),
    width   = c(2.4, if (has_ari) 1.4, if (has_uari) 0.9, 1.4, 0.8, 2.4),
    spanner = c("", if (has_ari) "Arithmetic mean", if (has_uari) "Arithmetic mean", rep("MCS results", 3))
  ) |>
    dplyr::mutate(
      x_end   = cumsum(.data$width),
      x_start = .data$x_end - .data$width,
      x       = dplyr::if_else(.data$col == "id", .data$x_start + 0.1, .data$x_start + .data$width / 2),
      hjust   = dplyr::if_else(.data$col == "id", 0, 0.5)
    )

  cells <- purrr::pmap(cols, function(col, x, hjust, ...) {
    dplyr::tibble(x = x, y = tbl$y, label = tbl[[col]], hjust = hjust)
  }) |>
    dplyr::bind_rows()

  ##
  ## 2. Forest plot area, after the text columns ###############################
  ##

  ## Same range as fct_forestplot(): include 0, extend by 5%
  f_start <- max(cols$x_end) + 0.2
  f_width <- 4
  e_min   <- min(0, tbl$lower, na.rm = TRUE)
  e_max   <- max(0, tbl$upper, na.rm = TRUE)
  p_min   <- e_min - (e_max - e_min) * 0.05
  p_max   <- e_max + (e_max - e_min) * 0.05
  fx      <- function(v) f_start + (v - p_min) / (p_max - p_min) * f_width

  ticks <- pretty(c(e_min, e_max), n = 4)
  ticks <- ticks[ticks >= p_min & ticks <= p_max]

  spans <- cols |>
    dplyr::filter(.data$spanner != "") |>
    dplyr::summarise(x_start = min(.data$x_start), x_end = max(.data$x_end), .by = "spanner") |>
    dplyr::mutate(x_end = dplyr::if_else(.data$spanner == "MCS results", f_start + f_width, .data$x_end))

  ##
  ## 3. Plot ###################################################################
  ##

  gg <- ggplot2::ggplot() +
    ## Row separators and header line
    ggplot2::geom_hline(yintercept = seq_len(n + 1) - 0.5, colour = "gray85", linewidth = 0.3) +
    ggplot2::geom_segment(
      ggplot2::aes(x = 0, xend = f_start + f_width, y = n + 0.5, yend = n + 0.5),
      colour = "gray30", linewidth = 0.6
    ) +
    ## Spanners and headers
    ggplot2::geom_text(
      data = spans,
      ggplot2::aes(x = (.data$x_start + .data$x_end) / 2, y = n + 1.6, label = .data$spanner),
      fontface = "bold", size = 3.6
    ) +
    ggplot2::geom_segment(
      data = spans,
      ggplot2::aes(x = .data$x_start + 0.1, xend = .data$x_end - 0.1, y = n + 1.3, yend = n + 1.3),
      colour = "gray40", linewidth = 0.4
    ) +
    ggplot2::geom_text(
      data = cols,
      ggplot2::aes(x = .data$x, y = n + 0.95, label = .data$header, hjust = .data$hjust),
      fontface = "bold", size = 3.4
    ) +
    ## Cells
    ggplot2::geom_text(
      data = cells,
      ggplot2::aes(x = .data$x, y = .data$y, label = .data$label, hjust = .data$hjust),
      size = 3.4
    ) +
    ## Forest plot: zero line, CI and median
    ggplot2::geom_segment(
      ggplot2::aes(x = fx(0), xend = fx(0), y = 0.5, yend = n + 0.5),
      linetype = "dotted", colour = "gray30"
    ) +
    ggplot2::geom_segment(
      data = tbl,
      ggplot2::aes(x = fx(.data$lower), xend = fx(.data$upper), y = .data$y, yend = .data$y),
      linewidth = 1.2
    ) +
    ggplot2::geom_point(data = tbl, ggplot2::aes(x = fx(.data$value), y = .data$y), size = 3) +
    ## Forest plot x axis
    ggplot2::geom_segment(
      ggplot2::aes(x = f_start, xend = f_start + f_width, y = 0.4, yend = 0.4),
      colour = "gray30"
    ) +
    ggplot2::geom_segment(
      data = dplyr::tibble(t = ticks),
      ggplot2::aes(x = fx(.data$t), xend = fx(.data$t), y = 0.4, yend = 0.3),
      colour = "gray30"
    ) +
    ggplot2::geom_text(
      data = dplyr::tibble(t = ticks),
      ggplot2::aes(x = fx(.data$t), y = 0.15, label = format(.data$t, big.mark = ",", scientific = FALSE, trim = TRUE)),
      size = 2.8, vjust = 1
    ) +
    ggplot2::scale_x_continuous(limits = c(0, f_start + f_width + 0.1), expand = c(0, 0)) +
    ggplot2::scale_y_continuous(limits = c(-0.4, n + 1.9), expand = c(0, 0)) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::theme_void() +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = "white", colour = NA),
      plot.margin     = ggplot2::margin(10, 15, 10, 10),
      plot.title      = ggplot2::element_text(face = "bold", size = 13, margin = ggplot2::margin(b = 8))
    ) +
    ggplot2::labs(title = .title)

  gg

}
