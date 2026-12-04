#' Growth schedule of the areas of gain, per year
#'
#' @description
#' Areas of gain (optional \code{area-gain} tab of the template) keep growing for
#' several years after the gain. For each year of the time periods, this function
#' finds the areas still growing and sums them per land use transition (same
#' initial and final land use).
#'
#' Rules:
#' \enumerate{
#'   \item An area gained in year \eqn{y} grows from \eqn{y} to
#'         \eqn{y + growth\_period - 1} (\code{setup$growth_period}, default 20
#'         years).
#'   \item If \code{years_partial_growth} is filled and not 0 (the area was converted again
#'         after the gain), growth stops after that number of years: the area grows
#'         from \eqn{y} to \eqn{y + years\_partial\_growth - 1}, capped at
#'         \code{growth_period} years. Empty or 0 means full growth.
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
#'             from \code{.checked_data$data$gain} (\code{NULL} when there are no
#'             gains or time periods are not annual).
#' @param .aggregate If \code{TRUE} (default), one row per year and land use
#'             transition. If \code{FALSE}, one row per area of gain and year of
#'             growth (used by \code{fct_combine_mcs_R()}).
#'
#' @return \code{NULL} if there are no gains, else a tibble with the time period
#'         (\code{time_period}, \code{year}, \code{period_type}), the land use
#'         transition (\code{gain_pair}, \code{lu_initial_id}, \code{lu_final_id})
#'         and, when aggregated, the area growing that year (\code{A}, ha), its
#'         standard error (\code{A_se}) and the number of areas of gain summed
#'         (\code{n_gain}).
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

  setup <- .checked_data$data$setup
  time  <- .checked_data$data$time
  gain  <- .checked_data$data$gain

  if (is.null(gain) || nrow(gain) == 0) return(NULL)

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

  ## Full growth: growth_period years from the year of gain. Partial growth (the
  ## area was converted again): years_partial_growth years, capped at growth_period.
  ## Empty or 0 is full growth: Excel often shows empty cells as 0, and a gain
  ## converted again within its own year can't be seen as a gain.
  gain_rows <- gain |>
    dplyr::mutate(
      gain_year  = years$year[match(.data$gain_period, years$time_period)],
      n_growth   = dplyr::if_else(
        is.na(.data$years_partial_growth) | .data$years_partial_growth == 0,
        setup$growth_period,
        pmin(.data$years_partial_growth, setup$growth_period)
      ),
      growth_end = .data$gain_year + .data$n_growth - 1,
      gain_pair  = paste(.data$lu_initial_id, .data$lu_final_id, sep = "*")
    ) |>
    dplyr::select(
      "gain_id", "gain_no", "gain_period", "gain_pair", "lu_initial_id", "lu_final_id",
      "trans_area", "trans_se", "gain_year", "n_growth", "growth_end"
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
