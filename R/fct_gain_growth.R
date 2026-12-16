#' Growth schedule of the areas of gain, per year
#'
#' @description
#' Areas of gain (optional \code{area-gain} and \code{area-partial} tabs of the
#' template) keep growing for several years after the gain. For each year of the
#' time periods, this function finds the areas still growing and sums them per land
#' use transition (same initial and gained land use).
#'
#' Rules:
#' \enumerate{
#'   \item An area of \code{area-gain} gained in year \eqn{y} grows from \eqn{y} to
#'         \eqn{y + growth\_period - 1} (\code{setup$growth_period}, default 20
#'         years).
#'   \item An area of \code{area-partial} (gained in year \eqn{y}, then lost) grows
#'         from \eqn{y} to \eqn{y + partial\_years\_growth - 1}, capped at
#'         \code{growth_period} years. It is lost in year
#'         \eqn{y + partial\_years\_growth}: the emissions of the loss are calculated
#'         with the emissions (\code{fct_arithmetic_mean2()},
#'         \code{fct_combine_mcs_E()}).
#'   \item Gains of years outside REF and MON (empty \code{period_type}) keep
#'         growing in REF and MON years, unless \code{setup$legacy_growth} is
#'         \code{FALSE}: then they are not used.
#'   \item Each year, areas of the same land use transition are summed and their
#'         standard errors combined as independent estimates:
#'         \eqn{SE = \sqrt{\sum SE_i^2}}.
#' }
#'
#' Removals are only calculated for annual time periods (\code{year_start ==
#' year_end}), as checked by \code{fct_checkinput()}: each time period is one year.
#'
#' @param .checked_data The list returned by \code{fct_checkinput()}. Gains are read
#'             from \code{.checked_data$data$gain} and
#'             \code{.checked_data$data$partial} (\code{NULL} when the tab is absent
#'             or time periods are not annual).
#' @param .aggregate If \code{TRUE} (default), one row per year and land use
#'             transition. If \code{FALSE}, one row per area of gain and year of
#'             growth (used by \code{fct_combine_mcs_R()}).
#'
#' @return \code{NULL} if there are no gains, else a tibble with the time period
#'         (\code{time_period}, \code{year}, \code{period_type}), the land use
#'         transition (\code{gain_pair}, \code{lu_initial_id}, \code{lu_final_id}:
#'         the gained land use) and, when aggregated, the area growing that year
#'         (\code{A}, ha), its standard error (\code{A_se}) and the number of areas
#'         of gain summed (\code{n_gain}). When not aggregated, each area of gain
#'         keeps its ID (\code{gain_id}), \code{source} (\code{"gain"} or
#'         \code{"partial"}), \code{activity} label, area and standard error.
#'
#' @importFrom rlang .data
#'
#' @examples
#' path <- system.file("extdata/mocaredd-templatev2-simple.xlsx", package = "mocaredd")
#' checked <- fct_checkinput(.path = path)
#'
#' ## No 'area-gain' tab in this template: NULL
#' fct_gain_growth(.checked_data = checked)
#'
#' @export
fct_gain_growth <- function(.checked_data, .aggregate = TRUE){

  ## !!! FOR TESTING ONLY
  # .checked_data <- fct_checkinput(.path = path) ; .aggregate <- TRUE
  ## !!!

  setup   <- .checked_data$data$setup
  time    <- .checked_data$data$time
  gain    <- .checked_data$data$gain
  partial <- .checked_data$data$partial

  has_gain    <- !is.null(gain) && nrow(gain) > 0
  has_partial <- !is.null(partial) && nrow(partial) > 0

  if (!has_gain && !has_partial) return(NULL)

  ##
  ## 1. Years of the time periods ##############################################
  ##

  ## Annual periods: one period = one year
  years <- time |>
    dplyr::select(time_period = "period_no", year = "year_start", "period_type") |>
    dplyr::arrange(.data$year)


  ##
  ## 2. Years of growth of each area of gain ##################################
  ##

  ## + Gains not converted again: growth_period years from the year of gain ----
  rows_gain <- if (has_gain) {
    gain |>
      dplyr::mutate(
        source    = "gain",
        activity  = if ("redd_activity" %in% names(gain)) .data$redd_activity else "Gain",
        gain_year = years$year[match(.data$gain_period, years$time_period)],
        n_growth  = setup$growth_period
      ) |>
      dplyr::select(
        "gain_id", "source", "activity", "gain_period", "lu_initial_id", "lu_final_id",
        "trans_area", "trans_se", "gain_year", "n_growth"
      )
  }

  ## + Partial gains: growth towards the gained land use, until the loss ----
  ## n_growth is capped at growth_period by fct_checkinput()
  rows_partial <- if (has_partial) {
    partial |>
      dplyr::mutate(source = "partial", activity = "Partial gain") |>
      dplyr::select(
        gain_id = "partial_id", "source", "activity", gain_period = "partial_period",
        "lu_initial_id", lu_final_id = "lu_gain_id",
        trans_area = "partial_area", trans_se = "partial_se", "gain_year", "n_growth"
      )
  }

  gain_rows <- dplyr::bind_rows(rows_gain, rows_partial) |>
    dplyr::mutate(
      growth_end = .data$gain_year + .data$n_growth - 1,
      gain_pair  = paste(.data$lu_initial_id, .data$lu_final_id, sep = "*")
    )

  ## legacy_growth FALSE: gains of years outside REF and MON (empty period_type)
  ## are not used, even though they keep growing in REF and MON years
  if (isFALSE(setup$legacy_growth)) {
    gain_rows <- gain_rows |>
      dplyr::filter(!is.na(years$period_type[match(.data$gain_period, years$time_period)]))
  }

  ## One row per area of gain and year of growth, within the time periods
  growth_rows <- gain_rows |>
    dplyr::cross_join(years) |>
    dplyr::filter(.data$year >= .data$gain_year, .data$year <= .data$growth_end) |>
    dplyr::arrange(.data$year, .data$gain_pair, .data$gain_id)

  if (!.aggregate) return(growth_rows)


  ##
  ## 3. Areas growing per year and land use transition ########################
  ##

  growth_rows |>
    dplyr::summarise(
      A      = sum(.data$trans_area),
      A_se   = sqrt(sum(.data$trans_se^2)),
      n_gain = dplyr::n(),
      .by = c("time_period", "year", "period_type", "gain_pair", "lu_initial_id", "lu_final_id")
    ) |>
    dplyr::arrange(.data$year, .data$gain_pair)

}
