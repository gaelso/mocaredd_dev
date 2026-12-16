#' Generate and propagate Monte Carlo Simulations of removals from gains
#'
#' @description
#' Simulates the area of each gain of the optional \code{area-gain} tab, adds the
#' simulated areas of partial gain (\code{area-partial} tab), then, for
#' each simulation, follows the growth rules of \code{fct_gain_growth()}: each year,
#' the simulated areas still growing are summed per land use transition and
#' multiplied by the removal factor of the transition:
#' \deqn{RF = (C_{final} - C_{initial}) / growth\_period \times 44/12}
#' (\code{gain_method = "deltaC"}, the only method so far).
#'
#' Carbon stocks are not simulated again: they come from the emission simulations
#' (attribute \code{"sims_C"} of the output of \code{fct_combine_mcs_E()}), so a
#' land use has the same simulated carbon stock in emissions and removals and the
#' correlation between emission reductions and removals is kept. A simulated area
#' of gain is the same in all its years of growth. Areas of partial gain are not
#' simulated again either (attribute \code{"sims_AP"}): an area has the same
#' simulated value in its years of growth and in its year of loss.
#'
#' Time periods are annual (checked by \code{fct_checkinput()}).
#'
#' @param .checked_data The list returned by \code{fct_checkinput()}, with gains in
#'             \code{.checked_data$data$gain} and partial gains in
#'             \code{.checked_data$data$partial}.
#' @param .sims_C Carbon stock simulations per land use: \code{attr(sim_trans,
#'             "sims_C")} where \code{sim_trans} is the output of
#'             \code{fct_combine_mcs_E()}. Columns \code{lu_id}, \code{sim_no},
#'             \code{c_stock}.
#' @param .sims_AP Simulated areas of partial gain: \code{attr(sim_trans,
#'             "sims_AP")}. Columns \code{partial_id}, \code{sim_no}, \code{AD}.
#'             Needed when the input has partial gains.
#'
#' @return \code{NULL} if there are no gains, else a tibble with one row per
#'         simulation, year and land use transition: \code{time_period},
#'         \code{year}, \code{period_length} (1), \code{period_type},
#'         \code{gain_pair}, \code{lu_initial_id}, \code{lu_final_id},
#'         \code{sim_no}, removals \code{R_year} (tCO2/yr, positive), area growing
#'         \code{A} (ha), removal factor \code{RF} (tCO2/ha/yr) and carbon stocks
#'         \code{c_stock_i} and \code{c_stock_f} (tC/ha).
#'
#' @importFrom rlang .data
#'
#' @examples
#' path <- system.file("extdata/mocaredd-templatev2-simple.xlsx", package = "mocaredd")
#' checked <- fct_checkinput(.path = path)
#' sim_trans <- fct_combine_mcs_E(.checked_data = checked)
#'
#' ## No 'area-gain' tab in this template: NULL
#' fct_combine_mcs_R(
#'   .checked_data = checked,
#'   .sims_C = attr(sim_trans, "sims_C"), .sims_AP = attr(sim_trans, "sims_AP")
#' )
#'
#' @export
fct_combine_mcs_R <- function(.checked_data, .sims_C, .sims_AP = NULL){

  ## !!! FOR TESTING ONLY
  # .checked_data <- fct_checkinput(.path = path)
  # sim_trans <- fct_combine_mcs_E(.checked_data)
  # .sims_C <- attr(sim_trans, "sims_C") ; .sims_AP <- attr(sim_trans, "sims_AP")
  ## !!!

  setup   <- .checked_data$data$setup
  gain    <- .checked_data$data$gain
  partial <- .checked_data$data$partial

  has_gain    <- !is.null(gain) && nrow(gain) > 0
  has_partial <- !is.null(partial) && nrow(partial) > 0

  if (!has_gain && !has_partial) return(NULL)
  if (is.null(.sims_C)) stop("No carbon stock simulations: use attr(fct_combine_mcs_E(...), \"sims_C\").")
  if (has_partial && is.null(.sims_AP)) {
    stop("No simulated areas of partial gain: use attr(fct_combine_mcs_E(...), \"sims_AP\").")
  }

  n_iter <- setup$n_iter

  ##
  ## 1. Years of growth of each area of gain ####################################
  ##

  growth_rows <- fct_gain_growth(.checked_data, .aggregate = FALSE)

  ## Years x transitions with at least one area growing
  keys <- growth_rows |>
    dplyr::distinct(
      .data$time_period, .data$year, .data$period_type,
      .data$gain_pair, .data$lu_initial_id, .data$lu_final_id
    ) |>
    dplyr::mutate(key_no = dplyr::row_number())


  ##
  ## 2. Simulate the area of each gain ##########################################
  ##

  ## Matrix of simulated areas: one row per simulation, one column per gain
  mat_gain <- NULL
  if (has_gain) {
    sims_A <- gain |>
      dplyr::rowwise() |>
      dplyr::mutate(
        SIMS = list(fct_make_mcs(
          .n_iter = n_iter,
          .pdf    = .data$trans_pdf,
          .mean   = round(.data$trans_area, setup$digits),
          .se     = round(.data$trans_se, setup$digits),
          .params = round(c(.data$trans_pdf_a, .data$trans_pdf_b, .data$trans_pdf_c), setup$digits),
          .trunc  = setup$trunc_pdf,
          .digits = setup$digits
        ))
      ) |>
      dplyr::ungroup()
    mat_gain <- do.call(cbind, sims_A$SIMS)
    colnames(mat_gain) <- sims_A$gain_id
  }

  ## Partial gains: areas simulated with the emissions, not simulated again
  mat_partial <- NULL
  if (has_partial) {
    mat_partial <- .sims_AP |>
      dplyr::arrange(.data$sim_no) |>
      tidyr::pivot_wider(names_from = "partial_id", values_from = "AD") |>
      dplyr::select(-"sim_no") |>
      as.matrix()
  }

  mat_A <- cbind(mat_gain, mat_partial)


  ##
  ## 3. Sum the simulated areas growing each year, per transition ###############
  ##

  ## Matrix product instead of joins: (simulations x gains) %*% (gains x keys),
  ## where the second matrix is 1 when a gain grows in the year x transition of
  ## the key. One row per gain and year of growth would be too large to join
  ## (n_iter x gains x years).
  mat_W <- matrix(0, nrow = ncol(mat_A), ncol = nrow(keys))
  mat_W[cbind(
    match(growth_rows$gain_id, colnames(mat_A)),
    keys$key_no[match(
      paste(growth_rows$time_period, growth_rows$gain_pair),
      paste(keys$time_period, keys$gain_pair)
    )]
  )] <- 1
  mat_A_key <- mat_A %*% mat_W

  ## Long table: matrix columns are keys, rows are simulations
  sims_A_long <- keys[rep(keys$key_no, each = n_iter), ] |>
    dplyr::mutate(
      sim_no = rep(seq_len(n_iter), times = nrow(keys)),
      A      = as.vector(mat_A_key)
    ) |>
    dplyr::select(-"key_no")


  ##
  ## 4. Removal factors and removals ############################################
  ##

  sims_C_i <- .sims_C |> dplyr::select(lu_initial_id = "lu_id", "sim_no", c_stock_i = "c_stock")
  sims_C_f <- .sims_C |> dplyr::select(lu_final_id   = "lu_id", "sim_no", c_stock_f = "c_stock")

  sims_A_long |>
    dplyr::left_join(sims_C_i, by = c("lu_initial_id", "sim_no")) |>
    dplyr::left_join(sims_C_f, by = c("lu_final_id", "sim_no")) |>
    dplyr::mutate(
      period_length = 1,
      RF     = .round_xl((.data$c_stock_f - .data$c_stock_i) * 44 / 12 / setup$growth_period, setup$digits),
      R_year = .round_xl(.data$A * .data$RF, setup$digits)
    ) |>
    dplyr::select(
      "time_period", "year", "period_length", "period_type", "gain_pair", "lu_initial_id", "lu_final_id",
      "sim_no", "R_year", "A", "RF", "c_stock_i", "c_stock_f"
    )

}


#' Combine MCS of removals into removal levels, increase in removals and total
#'
#' @description
#' From the simulated removals per year (\code{fct_combine_mcs_R()}), calculates for
#' each simulation:
#' \itemize{
#'   \item the removal level of the reference period and of each monitoring period:
#'         mean of the annual removals of their years (\code{RM}),
#'   \item the increase in removals of each monitoring period:
#'         \eqn{REMV = RM_{MON} - RM_{REF}},
#'   \item the net emissions of the reference period and of each monitoring period:
#'         \eqn{NET = E - RM},
#'   \item the total emission reductions and removals: \eqn{ERR = ER + REMV}, with
#'         the emission reductions of the same simulation (\code{fct_combine_mcs_ER()}).
#' }
#'
#' @param .sim_gain Simulated removals, output of \code{fct_combine_mcs_R()}.
#' @param .sim_ER Simulated emission reductions, output of \code{fct_combine_mcs_ER()}.
#' @param .time The time table of the checked data (\code{.checked_data$data$time}),
#'             annual periods.
#'
#' @return A list with \code{sim_RM} (columns \code{sim_no}, \code{period_type},
#'         \code{RM}: removal levels of the REF and MON periods), \code{sim_REMV}
#'         (columns \code{sim_no}, \code{period_type} (MON periods), \code{RM_R},
#'         \code{RM}, \code{REMV_sim}, \code{ER_sim}, \code{ERR_sim}) and
#'         \code{sim_NET} (columns \code{sim_no}, \code{period_type}, \code{E},
#'         \code{RM}, \code{NET}: net emissions of the REF and MON periods).
#'
#' @importFrom rlang .data
#'
#' @examples
#' ## See tests/running-removals.R for a workbook with gains.
#'
#' @export
fct_combine_mcs_REMV <- function(.sim_gain, .sim_ER, .time){

  ## !!! FOR TESTING ONLY
  # .sim_gain <- sim_gain ; .sim_ER <- sim_ER ; .time <- checked$data$time
  ## !!!

  ##
  ## 1. Removals per year and simulation #######################################
  ##

  ## Same columns as emissions (E_year), so fct_combine_mcs_P() makes the levels.
  ## Years with no area growing have no simulation: 0 removals, so that a level
  ## is the mean of all the years of its period.
  sim_sum <- .sim_gain |>
    dplyr::summarise(E_year = sum(.data$R_year), .by = c("sim_no", "time_period"))

  sim_year <- .time |>
    dplyr::transmute(time_period = .data$period_no, .data$period_type, period_length = 1) |>
    dplyr::cross_join(dplyr::tibble(sim_no = sort(unique(.sim_ER$sim_no)))) |>
    dplyr::left_join(sim_sum, by = c("sim_no", "time_period")) |>
    dplyr::mutate(E_year = dplyr::coalesce(.data$E_year, 0))


  ##
  ## 2. Removal levels ##########################################################
  ##

  sim_RM_REF <- fct_combine_mcs_P(sim_year, .period_type = "REF") |> dplyr::rename(RM = "E")
  sim_RM_MON <- fct_combine_mcs_P(sim_year, .period_type = "MON") |> dplyr::rename(RM = "E")


  ##
  ## 3. Increase in removals and total with emission reductions ################
  ##

  sim_REMV <- sim_RM_MON |>
    dplyr::inner_join(dplyr::select(sim_RM_REF, "sim_no", RM_R = "RM"), by = "sim_no") |>
    dplyr::mutate(REMV_sim = .data$RM - .data$RM_R) |>
    dplyr::left_join(dplyr::select(.sim_ER, "sim_no", "period_type", "ER_sim"), by = c("sim_no", "period_type")) |>
    dplyr::mutate(ERR_sim = .data$ER_sim + .data$REMV_sim) |>
    dplyr::select("sim_no", "period_type", "RM_R", "RM", "REMV_sim", "ER_sim", "ERR_sim")

  ##
  ## 4. Net emissions: emissions - removals ####################################
  ##

  ## Emission levels of the same simulations: REF (E_R) and MON (E) of .sim_ER
  sim_NET <- dplyr::bind_rows(
    sim_RM_REF |>
      dplyr::inner_join(dplyr::distinct(.sim_ER, .data$sim_no, E_lvl = .data$E_R), by = "sim_no"),
    sim_RM_MON |>
      dplyr::inner_join(dplyr::select(.sim_ER, "sim_no", "period_type", E_lvl = "E"), by = c("sim_no", "period_type"))
  ) |>
    dplyr::transmute(.data$sim_no, .data$period_type, E = .data$E_lvl, .data$RM, NET = .data$E_lvl - .data$RM)

  list(
    sim_RM   = dplyr::bind_rows(sim_RM_REF, sim_RM_MON),
    sim_REMV = sim_REMV,
    sim_NET  = sim_NET
  )

}
