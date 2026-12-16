#' Calculate emissions and IPCC Approach 1 uncertainty from arithmetic means
#'
#' @description
#' Analytical counterpart of the Monte Carlo simulations: activity data and
#' emission factors are aggregated at their means and their uncertainty is
#' propagated with the IPCC Approach 1 rules (first-order error propagation).
#'
#' Means are rounded at \code{setup$digits} after each operation (half away from
#' zero), as a spreadsheet with \code{ROUND(..., digits)} in every formula, so
#' that R and a spreadsheet give the same numbers.
#'
#' The result reports, for each reference / monitoring emission level and for each
#' emission reduction, the mean, its standard error, and the half-width uncertainty
#' \eqn{U\% = z \cdot se / |mean| \cdot 100}, where \eqn{z} is the two-sided normal
#' quantile for \code{setup$conf_level}.
#'
#' @section Uncertainty:
#' Two ways of applying Approach 1 are available with \code{.input_once}:
#' \describe{
#'   \item{\code{FALSE} (default): row by row, as in a spreadsheet}{The IPCC
#'     equations are applied to each operation, with U\% rounded at each step:
#'     product, \eqn{U = \sqrt{\sum U_i^2}}; sum or difference,
#'     \eqn{U = \sqrt{\sum (x_i U_i)^2} / |\sum x_i|}; constant, U unchanged. The
#'     order is: each input; carbon stock per land use (e.g. BGB = AGB * RS, then
#'     AGB + BGB, then * CF); stock change, emission factor and emissions of each
#'     row; sums per year; levels; differences of levels. The terms of an
#'     operation are taken as independent, so a value used in several rows (the
#'     carbon stock of a land use, the carbon fraction) counts each time it is
#'     used. Exception: in a removal level, an area of gain counts once for all
#'     its years of growth. Simple to follow and to reproduce in a spreadsheet,
#'     but it differs from the simulations.}
#'   \item{\code{TRUE}: every input counted once}{The propagation is done
#'     numerically over the independent inputs (carbon elements, carbon fraction,
#'     degradation ratios and areas), so an input shared between rows or years is
#'     counted once. Close to the simulations.}
#' }
#'
#' @section Removals:
#' When the input has an \code{area-gain} or \code{area-partial} tab and annual
#' time periods, removals are added (see \code{fct_gain_growth()}): removal factor
#' \eqn{RF = (C_{gain} - C_{initial}) / growth\_period \times 44/12}, removals per
#' year \eqn{R = \sum A \times RF}, removal levels (mean of the years of a REF or
#' MON period, rows \code{RM-<period type>}), increase in removals
#' \eqn{REMV = RM_{MON} - RM_{REF}} (rows \code{REMV-<MON>}), net emissions
#' \eqn{NET = E - RM} (rows \code{NET-<period type>}) and total
#' \eqn{ER + REMV} (rows \code{ERR-<MON>}). Removals are positive values. The
#' areas of gain are inputs of the error propagation like the areas of loss, so
#' removals, net emissions and totals have an Approach 1 uncertainty. Row by
#' row, the removals of a year are the removals of the previous year plus the
#' gains of the year. In a level (mean of its years), an area of gain has the
#' same area every year, so it counts once, weighted by its number of years of
#' growth in the level: \eqn{U = \sqrt{\sum (n_i R_i U_i)^2} / |\sum n_i R_i|},
#' over the gains of each year and each area of partial gain. REMV, net
#' emissions and the total are differences of levels.
#'
#' An area of partial gain (\code{area-partial}) grows until it is lost. In its
#' year of loss, its emissions are the carbon accumulated during the years of
#' growth minus the carbon stock of the land use after the loss:
#' \eqn{E = A \times (n\_growth \times RF - C_{final} \times 44/12)}. They are
#' added to the emissions of that year, with REDD+ activity \code{"PL"}.
#'
#' @param .checked_data The list returned by \code{fct_checkinput()}. Its
#'             \code{template_version} element drives version-specific behaviour and its
#'             \code{data} element supplies the \code{setup}, \code{time}, \code{area}
#'             and \code{carbon} tables.
#' @param .input_once \code{FALSE} (default): uncertainty combined row by row, as
#'             in a spreadsheet. \code{TRUE}: every input counted once. See
#'             Uncertainty.
#'
#' @return A list with elements \code{ER} (reference / monitoring levels and emission
#'         reductions with mean, se, U\% and confidence bounds), \code{emissions}
#'         (per time period, with uncertainty), \code{emissions_trans} (mean
#'         emissions per land use transition, \code{E} as the activity data and
#'         \code{E_year} per year), \code{removals} and \code{removals_trans}
#'         (\code{NULL} without gains: removals \code{R} per year and per year and
#'         land use transition, see Removals), \code{contributions} (\code{NULL}
#'         without gains: emissions and removals per year and source),
#'         \code{gg_emissions} (figure with
#'         emissions as lines with confidence interval areas, and emission
#'         reductions as points with error bars), \code{gg_contributions}
#'         (\code{NULL} without gains: stacked bars of emissions and removals per
#'         year and source, with the net emissions as a line) and
#'         \code{emissions_table} (a tidy tibble ready to
#'         be turned into a gt table by the app).
#'
#' @importFrom rlang .data
#'
#' @examples
#' path <- system.file("extdata/mocaredd-templatev2-simple.xlsx", package = "mocaredd")
#'
#' checked <- fct_checkinput(.path = path)
#'
#' res <- fct_arithmetic_mean2(.checked_data = checked)
#' res$ER
#'
#' ## Every input counted once
#' fct_arithmetic_mean2(.checked_data = checked, .input_once = TRUE)$ER
#'
#' @export
fct_arithmetic_mean2 <- function(.checked_data, .input_once = FALSE){

  ## !!! FOR TESTING ONLY
  # .checked_data <- fct_checkinput(.path = path) ; .input_once <- FALSE
  ## !!!

  setup     <- .checked_data$data$setup
  time      <- .checked_data$data$time
  area      <- .checked_data$data$area
  carbon    <- .checked_data$data$carbon
  is_v2     <- isTRUE(.checked_data$template_version == 2)
  is_annual <- isTRUE(setup$ad_annual)

  ## z value for the requested confidence level (two-sided)
  z_score <- .checked_data$data$setup$z_score

  ##
  ## 1. Carbon formula and degradation handling (mirror fct_combine_mcs_E) ######
  ##
  carbon_pools <- if (is_v2) dplyr::filter(carbon, .data$c_element != "CF") else carbon

  to_intact <- function(lu_id) {
    ## No degraded LU or no extension (C stock difference method): nothing to strip
    if (length(lu_id) == 0L || is.na(setup$dg_ext)) return(lu_id)
    out <- stringr::str_remove(lu_id, setup$dg_ext)
    if (is_v2) out <- stringr::str_replace(out, "[^A-Za-z]$", "")
    out
  }

  if (is_v2) {
    c_formula <- carbon_pools |>
      dplyr::summarise(c_el = list(c(.data$c_element)), c_un = list(c(.data$c_unit)),
                       .by = c("c_period", "c_lu_id")) |>
      dplyr::rowwise() |>
      dplyr::mutate(c_form = fct_make_formula2(.c_el = .data$c_el, .c_unit = .data$c_un, .version = 2)) |>
      dplyr::ungroup()
  } else {
    c_formula <- carbon_pools |>
      dplyr::summarise(c_el = list(c(.data$c_element)), .by = c("c_period", "c_lu_id")) |>
      dplyr::rowwise() |>
      dplyr::mutate(c_form = fct_make_formula2(.c_el = .data$c_el, .c_unit = setup$c_unit, .version = 1)) |>
      dplyr::ungroup()
  }
  form_of <- stats::setNames(c_formula$c_form, c_formula$c_lu_id)

  degrat_lu <- carbon_pools |> dplyr::filter(.data$c_element == "DG_ratio") |> dplyr::pull("c_lu_id")

  ## Pools affected by degradation. "ALL" degrades the whole stock; otherwise the
  ## excluded pools stay at their intact level (as in fct_combine_mcs_E).
  dg_pool_vec <- stringr::str_trim(stringr::str_split(stringr::str_trim(setup$dg_pool), ",")[[1]])
  dg_is_all   <- length(dg_pool_vec) == 1 && dg_pool_vec == "ALL"

  ## Carbon fraction (global). v2: dedicated 'carbon' row; v1: from setup.
  if (is_v2) {
    cf_row <- carbon |> dplyr::filter(.data$c_element == "CF")
    has_cf <- nrow(cf_row) > 0
    cf_mean <- if (has_cf) cf_row$c_value[1] else NA_real_
    cf_se   <- if (has_cf) cf_row$c_se[1]    else NA_real_
  } else {
    has_cf <- is.numeric(setup[["c_fraction"]]) && isTRUE(setup[["c_unit"]] == "DM")
    cf_mean <- if (has_cf) setup$c_fraction    else NA_real_
    cf_se   <- if (has_cf) setup$c_fraction_se else NA_real_
  }

  ##
  ## 2. Independent input variables (means and standard errors) #################
  ##
  ## Carbon pools, namespaced by land use so each is an independent input.
  pool_key  <- paste0(carbon_pools$c_lu_id, "..", carbon_pools$c_element)
  prim_mean <- stats::setNames(carbon_pools$c_value, pool_key)
  prim_se   <- stats::setNames(carbon_pools$c_se,    pool_key)
  ## Activity data, namespaced by transition.
  ad_key    <- paste0("AD..", area$trans_id)
  prim_mean <- c(prim_mean, stats::setNames(area$trans_area, ad_key))
  prim_se   <- c(prim_se,   stats::setNames(area$trans_se,   ad_key))
  ## Global carbon fraction.
  if (has_cf) { prim_mean["CF"] <- cf_mean; prim_se["CF"] <- cf_se }

  prim_keys <- names(prim_mean)

  ##
  ## 2.0 Rounding ==============================================================
  ##
  ## Means are rounded at setup$digits after each operation, half away from zero,
  ## as a spreadsheet with ROUND(..., digits) in every formula: R and Excel then
  ## give the same numbers. The functions below take the rounding function 'rd':
  ## rd_digits for the means, identity for the derivatives of the error
  ## propagation (rounding would hide the small changes they measure).
  rd_digits <- function(x) .round_xl(x, setup$digits)

  ## Arithmetic operators that round their result, to evaluate the carbon stock
  ## formulas one operation at a time
  ops_rounded <- function(rd) {
    list(
      `+` = function(a, b) rd(a + b), `-` = function(a, b) rd(a - b),
      `*` = function(a, b) rd(a * b), `/` = function(a, b) rd(a / b)
    )
  }

  ## Carbon stock of a land use, from a (possibly perturbed) input vector.
  ## Operations in order, e.g. for AGB, RS and CF: BGB = AGB * RS, then
  ## AGB + BGB, then * CF.
  C_of <- function(lu, pm, rd = identity) {
    if (lu %in% degrat_lu) {
      dg     <- pm[[paste0(lu, "..DG_ratio")]]
      intact <- to_intact(lu)
      if (intact == lu) stop("dg_ext '", setup$dg_ext, "' not found in degraded land use '", lu, "'")
      c_int  <- C_of(intact, pm, rd)
      if (dg_is_all) return(rd(dg * c_int))
      ## Pools not affected by degradation keep their intact value.
      int_els <- carbon_pools$c_element[carbon_pools$c_lu_id == intact]
      excl    <- setdiff(int_els, dg_pool_vec)
      c_noDG  <- if (length(excl) > 0) rd(sum(pm[paste0(intact, "..", excl)])) else 0
      return(rd(rd(dg * c_int) + rd(rd(1 - dg) * c_noDG)))
    }
    els <- carbon_pools$c_element[carbon_pools$c_lu_id == lu]
    env <- as.list(stats::setNames(pm[paste0(lu, "..", els)], els))
    if (has_cf) env$CF <- pm[["CF"]]
    ## AGB * (1 + RS) as AGB + AGB * RS: the root biomass is an operation
    form <- stringr::str_replace(form_of[[lu]], stringr::fixed("AGB * (1 + RS)"), "(AGB + AGB * RS)")
    eval(parse(text = form), c(env, ops_rounded(rd)))
  }

  ## Lookups used by the aggregation
  nb_years   <- stats::setNames(time$nb_years, time$period_no)
  ptype      <- stats::setNames(time$period_type, time$period_no)
  ref_types  <- unique(stats::na.omit(time$period_type[stringr::str_detect(time$period_type, "REF")]))
  mon_types  <- unique(stats::na.omit(time$period_type[stringr::str_detect(time$period_type, "MON")]))
  a_period   <- area$trans_period
  a_activity <- area$redd_activity
  a_li       <- area$lu_initial_id
  a_lf       <- area$lu_final_id
  a_id       <- area$trans_id

  ##
  ## 2.1 Gains and partial gains (annual time periods only) ===================
  ##
  ## Areas of gain grow for growth_period years, areas of partial gain until
  ## they are lost, see fct_gain_growth(). Removals are positive.
  ## - Removal factor: RF = (C gained - C initial) / growth_period * 44/12.
  ## - Loss of a partial gain, in its year of loss: carbon accumulated during
  ##   its years of growth minus the carbon stock of the land use after the loss,
  ##   E = A * (n_growth * RF - C final * 44/12). It is added to the emissions.
  gain    <- .checked_data$data$gain
  partial <- .checked_data$data$partial
  has_gain    <- !is.null(gain) && nrow(gain) > 0
  has_partial <- !is.null(partial) && nrow(partial) > 0
  has_rem     <- has_gain || has_partial
  gp          <- if (has_rem) setup$growth_period

  ## + Areas of gain as inputs, namespaced by gain ----
  if (has_rem) {
    ag_input <- dplyr::bind_rows(
      if (has_gain)    dplyr::select(gain,    id = "gain_id",    A = "trans_area",   A_se = "trans_se"),
      if (has_partial) dplyr::select(partial, id = "partial_id", A = "partial_area", A_se = "partial_se")
    )
    prim_mean <- c(prim_mean, stats::setNames(ag_input$A,    paste0("AG..", ag_input$id)))
    prim_se   <- c(prim_se,   stats::setNames(ag_input$A_se, paste0("AG..", ag_input$id)))
    prim_keys <- names(prim_mean)
  }

  ## + One row per area of gain and year of growth ----
  growth_rows <- if (has_rem) fct_gain_growth(.checked_data, .aggregate = FALSE)
  ## str_c(): no key when there is no row (paste0() would return "AG..")
  gr_key    <- stringr::str_c("AG..", growth_rows$gain_id)
  gr_period <- growth_rows$time_period
  gr_li     <- growth_rows$lu_initial_id
  gr_lf     <- growth_rows$lu_final_id

  ## + Losses of partial gains, within the time periods ----
  pl <- if (has_partial) dplyr::filter(partial, !is.na(.data$loss_period))
  pl_key <- if (has_partial) stringr::str_c("AG..", pl$partial_id) else character(0)

  ## Periods and activities of all emissions: losses, then losses of partial gains ("PL")
  e_period   <- c(a_period, pl$loss_period)
  e_activity <- c(a_activity, rep("PL", length(pl_key)))

  ## Carbon stock of all the land uses, from a (possibly perturbed) input vector
  lu_used <- unique(c(a_li, a_lf, gr_li, gr_lf, pl$lu_initial_id, pl$lu_gain_id, pl$lu_final_id))
  C_all   <- function(pm, rd = identity) stats::setNames(purrr::map_dbl(lu_used, C_of, pm = pm, rd = rd), lu_used)

  ##
  ## 3. All scalar outputs as a function of the inputs #########################
  ##
  ## PN.<period>        annual emissions of a time period (all activities)
  ## PA.<period>.<act>  annual emissions of a time period for one REDD+ activity
  ## PT.<ptype>         annual emissions of a reference / monitoring period type
  ## ER.<montype>       emission reductions = REF - MON
  ## With gains:
  ## RN.<period>        removals of a time period (year)
  ## RT.<ptype>         removal level of a reference / monitoring period type
  ## NT.<ptype>         net emissions = emissions - removals
  ## REMV.<montype>     increase in removals = MON - REF
  ## ERR.<montype>      total = ER + REMV

  ## Emissions of each transition (as AD: annual or total over the period):
  ## stock change, then emission factor, then emissions
  trans_E <- function(pm, Cs, rd = identity) {
    dC <- rd(Cs[a_li] - Cs[a_lf])
    EF <- rd(dC * 44 / 12)
    unname(rd(pm[ad_key] * EF))
  }
  ## Removals of an area of gain in one year of growth: stock change, then
  ## growth rate per year, then removals
  gain_R <- function(pm, Cs, key, lu_i, lu_f, rd = identity) {
    dC <- rd(Cs[lu_f] - Cs[lu_i])
    RF <- rd(dC * 44 / 12 / gp)
    unname(rd(pm[key] * RF))
  }
  ## Removals of each area of gain and year of growth
  growth_R <- function(pm, Cs, rd = identity) {
    gain_R(pm, Cs, gr_key, gr_li, gr_lf, rd)
  }
  ## Emissions of the loss of each partial gain: removals of its years of
  ## growth minus the stock of the land use after the loss
  partial_E <- function(pm, Cs, rd = identity) {
    if (length(pl_key) == 0) return(numeric(0))
    R_year  <- gain_R(pm, Cs, pl_key, pl$lu_initial_id, pl$lu_gain_id, rd)
    E_final <- rd(pm[pl_key] * rd(Cs[pl$lu_final_id] * 44 / 12))
    unname(rd(pl$n_growth * R_year - E_final))
  }

  metrics <- function(pm, rd = identity) {
    Cs <- C_all(pm, rd)
    Et <- c(trans_E(pm, Cs, rd), partial_E(pm, Cs, rd))
    Ey <- if (is_annual) Et else rd(Et / nb_years[e_period])

    out <- c()
    ## All periods: a period with no loss has 0 emissions
    for (p in names(nb_years)) {
      sel <- e_period == p
      out[paste0("PN.", p)] <- rd(sum(Ey[sel]))
      for (act in unique(e_activity[sel])) {
        out[paste0("PA.", p, ".", act)] <- rd(sum(Ey[sel & e_activity == act]))
      }
    }
    for (pt in c(ref_types, mon_types)) {
      per <- names(ptype)[ptype %in% pt & !is.na(ptype)]
      Ty  <- sum(nb_years[per])
      sel <- e_period %in% per
      out[paste0("PT.", pt)] <- if (is_annual) rd(sum(Et[sel] * nb_years[e_period[sel]]) / Ty) else rd(sum(Et[sel]) / Ty)
    }
    if (length(ref_types) >= 1) {
      refv <- out[[paste0("PT.", ref_types[1])]]
      for (m in mon_types) out[paste0("ER.", m)] <- rd(refv - out[[paste0("PT.", m)]])
    }

    ## Removals: periods are annual, a level is the mean of the years of its type
    if (has_rem) {
      Rg <- growth_R(pm, Cs, rd)
      for (p in names(nb_years)) out[paste0("RN.", p)] <- rd(sum(Rg[gr_period == p]))
      for (pt in c(ref_types, mon_types)) {
        per <- names(ptype)[ptype %in% pt & !is.na(ptype)]
        out[paste0("RT.", pt)] <- rd(sum(out[paste0("RN.", per)]) / length(per))
        out[paste0("NT.", pt)] <- rd(out[[paste0("PT.", pt)]] - out[[paste0("RT.", pt)]])
      }
      if (length(ref_types) >= 1) {
        for (m in mon_types) {
          out[paste0("REMV.", m)] <- rd(out[[paste0("RT.", m)]] - out[[paste0("RT.", ref_types[1])]])
          out[paste0("ERR.", m)]  <- rd(out[[paste0("ER.", m)]] + out[[paste0("REMV.", m)]])
        }
      }
    }
    out
  }

  ##
  ## 4. Means and their uncertainty (IPCC Approach 1) ##########################
  ##
  ## Means: rounded at each operation.
  m0  <- metrics(prim_mean, rd = rd_digits)
  keys_out <- names(m0)

  ## Carbon stocks and emissions per transition at the means
  C0  <- C_all(prim_mean, rd_digits)
  Et0 <- trans_E(prim_mean, C0, rd_digits)

  if (.input_once) {

    ##
    ## 4.1 Every input counted once: derivatives over the inputs ================
    ##
    ## First-order propagation over the independent inputs (areas, carbon
    ## elements, carbon fraction). An input used in several rows or years is
    ## counted once. Derivatives are not rounded.
    var <- stats::setNames(rep(0, length(m0)), keys_out)

    for (k in prim_keys) {
      sk <- prim_se[[k]]
      if (is.na(sk) || sk == 0) next
      h  <- max(abs(prim_mean[[k]]) * 1e-4, 1e-6)
      pp <- prim_mean; pp[k] <- prim_mean[[k]] + h
      pm <- prim_mean; pm[k] <- prim_mean[[k]] - h
      d  <- (metrics(pp)[keys_out] - metrics(pm)[keys_out]) / (2 * h)
      var <- var + (d * sk)^2
    }
    se_out <- rd_digits(sqrt(var))
    u_out  <- rd_digits(z_score * se_out / abs(m0) * 100)

  } else {

    ##
    ## 4.2 Row by row, as in a spreadsheet (default) ============================
    ##
    ## The IPCC equations are applied to each operation, with U% rounded at each
    ## step: U% of a product = sqrt(sum of U%^2), U% of a sum or difference =
    ## sqrt(sum of (value * U%)^2) / |total|, U% unchanged by a constant. The
    ## terms of an operation are taken as independent, so a value used in
    ## several rows (a carbon stock, the carbon fraction) counts each time it
    ## is used. Exception: in a removal level, an area of gain counts once.
    u_prod <- function(...) rd_digits(sqrt(sum(c(...)^2)))
    u_sum  <- function(.values, .us, .total = sum(.values)) {
      if (is.na(.total) || .total == 0) return(0)
      rd_digits(sqrt(sum((.values * .us)^2)) / abs(.total))
    }

    ## + U% of each input ----
    u_in <- dplyr::if_else(
      is.na(prim_se) | prim_se == 0 | prim_mean == 0, 0,
      rd_digits(prim_se * z_score / abs(prim_mean) * 100)
    ) |>
      stats::setNames(prim_keys)

    ## + U% of the carbon stock of each land use ----
    ## The carbon stock formula is evaluated one operation at a time on
    ## (value, U%) pairs, e.g. BGB = AGB * RS, then AGB + BGB, then * CF.
    as_vu  <- function(x) if (length(x) == 1) c(x, 0) else x
    op_vu  <- function(.fun, .is_sum) {
      function(a, b) {
        a <- as_vu(a); b <- as_vu(b)
        v <- rd_digits(.fun(a[1], b[1]))
        c(v, if (.is_sum) u_sum(c(a[1], b[1]), c(a[2], b[2]), v) else u_prod(a[2], b[2]))
      }
    }
    ops_vu <- list(`+` = op_vu(`+`, TRUE), `-` = op_vu(`-`, TRUE), `*` = op_vu(`*`, FALSE), `/` = op_vu(`/`, FALSE))
    in_vu  <- function(key) c(prim_mean[[key]], u_in[[key]])

    ## Pools of an intact land use that are not affected by degradation
    noDG_vu <- function(intact) {
      excl <- setdiff(carbon_pools$c_element[carbon_pools$c_lu_id == intact], dg_pool_vec)
      purrr::reduce(purrr::map(paste0(intact, "..", excl), in_vu), ops_vu$`+`, .init = c(0, 0))
    }

    C_vu <- function(lu) {
      if (lu %in% degrat_lu) {
        dg    <- in_vu(paste0(lu, "..DG_ratio"))
        c_int <- C_vu(to_intact(lu))
        if (dg_is_all) return(ops_vu$`*`(dg, c_int))
        ## Pools not affected by degradation keep their intact value.
        return(ops_vu$`+`(ops_vu$`*`(dg, c_int), ops_vu$`*`(ops_vu$`-`(1, dg), noDG_vu(to_intact(lu)))))
      }
      els <- carbon_pools$c_element[carbon_pools$c_lu_id == lu]
      env <- stats::setNames(purrr::map(paste0(lu, "..", els), in_vu), els)
      if (has_cf) env$CF <- in_vu("CF")
      form <- stringr::str_replace(form_of[[lu]], stringr::fixed("AGB * (1 + RS)"), "(AGB + AGB * RS)")
      as_vu(eval(parse(text = form), c(env, ops_vu)))
    }
    U_C <- stats::setNames(purrr::map_dbl(lu_used, \(lu) C_vu(lu)[2]), lu_used)

    ## + U% of area x stock change rows: stock change, then product with the area ----
    ## Degradation with a ratio, between a land use and its degraded land use:
    ## the degraded stock is the ratio times the intact stock, so the stock
    ## change is one product, (1 - ratio) * intact stock of the pools affected,
    ## not a difference of two stocks that both hold the intact stock.
    u_dC_ratio <- function(lu_dg) {
      intact <- to_intact(lu_dg)
      c_aff  <- if (dg_is_all) C_vu(intact) else ops_vu$`-`(C_vu(intact), noDG_vu(intact))
      ops_vu$`*`(ops_vu$`-`(1, in_vu(paste0(lu_dg, "..DG_ratio"))), c_aff)[2]
    }
    u_dC <- function(lu_a, lu_b) {
      dC <- rd_digits(C0[lu_a] - C0[lu_b])
      u  <- unname(dplyr::if_else(
        dC == 0, 0, rd_digits(sqrt((C0[lu_a] * U_C[lu_a])^2 + (C0[lu_b] * U_C[lu_b])^2) / abs(dC))
      ))
      lu_dg <- dplyr::case_when(
        lu_b %in% degrat_lu & to_intact(lu_b) == lu_a ~ lu_b,
        lu_a %in% degrat_lu & to_intact(lu_a) == lu_b ~ lu_a
      )
      u[!is.na(lu_dg)] <- purrr::map_dbl(lu_dg[!is.na(lu_dg)], u_dC_ratio)
      u
    }
    u_row <- function(key, lu_a, lu_b) unname(rd_digits(sqrt(u_in[key]^2 + u_dC(lu_a, lu_b)^2)))

    u_out <- stats::setNames(rep(NA_real_, length(m0)), keys_out)

    ## + Emissions: rows of loss, then losses of partial gains ----
    ## Loss of a partial gain = removals of its years of growth - final stock:
    ## each year of growth and the final stock are terms of the difference.
    U_e <- u_row(ad_key, a_li, a_lf)
    if (length(pl_key) > 0) {
      pl_R     <- gain_R(prim_mean, C0, pl_key, pl$lu_initial_id, pl$lu_gain_id, rd_digits)
      pl_R_u   <- u_row(pl_key, pl$lu_initial_id, pl$lu_gain_id)
      pl_fin   <- unname(rd_digits(prim_mean[pl_key] * rd_digits(C0[pl$lu_final_id] * 44 / 12)))
      pl_fin_u <- unname(rd_digits(sqrt(U_C[pl$lu_final_id]^2 + u_in[pl_key]^2)))
      pl_E     <- partial_E(prim_mean, C0, rd_digits)
      U_e <- c(U_e, dplyr::if_else(
        pl_E == 0, 0, rd_digits(sqrt(pl$n_growth * (pl_R * pl_R_u)^2 + (pl_fin * pl_fin_u)^2) / abs(pl_E))
      ))
    }
    Et_all <- c(Et0, partial_E(prim_mean, C0, rd_digits))
    Ey_all <- if (is_annual) Et_all else rd_digits(Et_all / nb_years[e_period])
    e_src  <- c(rep("loss", length(Et0)), rep("partial", length(pl_key)))

    for (p in names(nb_years)) {
      sel <- e_period == p
      u_out[paste0("PN.", p)] <- u_sum(Ey_all[sel], U_e[sel], m0[[paste0("PN.", p)]])
      for (act in unique(e_activity[sel])) {
        sel_a <- sel & e_activity == act
        u_out[paste0("PA.", p, ".", act)] <- u_sum(Ey_all[sel_a], U_e[sel_a], m0[[paste0("PA.", p, ".", act)]])
      }
    }
    ## Levels: rows of loss, rows of partial loss, then their sum
    for (pt in c(ref_types, mon_types)) {
      per <- names(ptype)[ptype %in% pt & !is.na(ptype)]
      Ty  <- sum(nb_years[per])
      src <- purrr::map(c("loss", "partial"), function(x) {
        sel <- e_period %in% per & e_src == x
        v   <- (if (is_annual) Et_all[sel] * nb_years[e_period[sel]] else Et_all[sel]) / Ty
        c(sum(v), u_sum(v, U_e[sel]))
      })
      u_out[paste0("PT.", pt)] <- u_sum(purrr::map_dbl(src, 1), purrr::map_dbl(src, 2), m0[[paste0("PT.", pt)]])
    }
    ## Difference of two levels
    u_diff <- function(key, key_a, key_b) u_sum(m0[c(key_a, key_b)], u_out[c(key_a, key_b)], m0[[key]])
    if (length(ref_types) >= 1) {
      for (m in mon_types) {
        u_out[paste0("ER.", m)] <- u_diff(paste0("ER.", m), paste0("PT.", ref_types[1]), paste0("PT.", m))
      }
    }

    ## + Removals ----
    if (has_rem) {

      ## Removals of one year of growth of each area of gain, and U%
      g_area <- growth_rows |>
        dplyr::distinct(.data$gain_id, .data$source, .data$gain_period, .data$lu_initial_id, .data$lu_final_id) |>
        dplyr::mutate(
          R = gain_R(prim_mean, C0, paste0("AG..", .data$gain_id), .data$lu_initial_id, .data$lu_final_id, rd_digits),
          U = u_row(paste0("AG..", .data$gain_id), .data$lu_initial_id, .data$lu_final_id)
        )
      ## Gains of the same year: one sum
      g_year <- g_area |>
        dplyr::filter(.data$source == "gain") |>
        dplyr::summarise(U = u_sum(.data$R, .data$U), R = sum(.data$R), .by = "gain_period")

      ## Removals of each year: the removals of the previous year plus the gains
      ## of the year (cumulative sum), or the sum of the gains still growing
      ## when some gains stopped growing. Partial gains: sum of the plots growing.
      periods <- names(nb_years)[order(time$year_start)]
      rem_y   <- purrr::map(c("gain", "partial"), \(x) list(R = numeric(0), U = numeric(0))) |>
        stats::setNames(c("gain", "partial"))
      prev <- list(set = character(0), R = 0, U = 0)
      for (p in periods) {
        grow <- growth_rows$time_period == p
        ## Gains
        set  <- unique(growth_rows$gain_period[grow & growth_rows$source == "gain"])
        gy   <- g_year[g_year$gain_period %in% set, ]
        R_p  <- sum(gy$R)
        U_p  <- if (length(prev$set) > 0 && all(prev$set %in% set)) {
          new <- g_year[g_year$gain_period %in% setdiff(set, prev$set), ]
          u_sum(c(prev$R, new$R), c(prev$U, new$U), R_p)
        } else {
          u_sum(gy$R, gy$U, R_p)
        }
        prev <- list(set = set, R = R_p, U = U_p)
        rem_y$gain$R[p] <- R_p; rem_y$gain$U[p] <- U_p
        ## Partial gains
        gp_p <- g_area[g_area$gain_id %in% growth_rows$gain_id[grow & growth_rows$source == "partial"], ]
        rem_y$partial$R[p] <- sum(gp_p$R); rem_y$partial$U[p] <- u_sum(gp_p$R, gp_p$U)

        u_out[paste0("RN.", p)] <- u_sum(
          c(rem_y$gain$R[p], rem_y$partial$R[p]), c(rem_y$gain$U[p], rem_y$partial$U[p]), m0[[paste0("RN.", p)]]
        )
      }

      ## Levels: mean of the removals of the years. An area of gain grows for
      ## several years of a level with the same area: it counts once, weighted
      ## by its number of years of growth in the level (not once per year).
      ## Units: gains of the same year (one sum), each area of partial gain.
      g_units <- dplyr::bind_rows(
        g_year |> dplyr::transmute(source = "gain", unit = as.character(.data$gain_period), .data$R, .data$U),
        g_area |>
          dplyr::filter(.data$source == "partial") |>
          dplyr::transmute(source = "partial", unit = as.character(.data$gain_id), .data$R, .data$U)
      )
      grow_units <- growth_rows |>
        dplyr::mutate(unit = dplyr::if_else(
          .data$source == "gain", as.character(.data$gain_period), as.character(.data$gain_id)
        )) |>
        dplyr::distinct(.data$source, .data$unit, .data$time_period)

      ## Gains, partial gains, then their sum. Net emissions and totals:
      ## differences of levels.
      for (pt in c(ref_types, mon_types)) {
        per <- names(ptype)[ptype %in% pt & !is.na(ptype)]
        src <- purrr::map(c("gain", "partial"), function(x) {
          n_y <- grow_units |>
            dplyr::filter(.data$source == x, .data$time_period %in% per) |>
            dplyr::count(.data$unit, name = "n_years")
          v <- g_units |>
            dplyr::filter(.data$source == x) |>
            dplyr::inner_join(n_y, by = "unit")
          c(sum(v$R * v$n_years) / length(per), u_sum(v$R * v$n_years, v$U))
        })
        u_out[paste0("RT.", pt)] <- u_sum(purrr::map_dbl(src, 1), purrr::map_dbl(src, 2), m0[[paste0("RT.", pt)]])
        u_out[paste0("NT.", pt)] <- u_diff(paste0("NT.", pt), paste0("PT.", pt), paste0("RT.", pt))
      }
      if (length(ref_types) >= 1) {
        for (m in mon_types) {
          u_out[paste0("REMV.", m)] <- u_diff(paste0("REMV.", m), paste0("RT.", m), paste0("RT.", ref_types[1]))
          u_out[paste0("ERR.", m)]  <- u_diff(paste0("ERR.", m), paste0("NT.", ref_types[1]), paste0("NT.", m))
        }
      }
    }

    se_out <- rd_digits(u_out * abs(m0) / (100 * z_score))
  }

  ## helper to fetch (mean, se, U%) for one output key
  stat_of <- function(key) {
    m <- unname(m0[key]); s <- unname(se_out[key])
    u <- if (is.na(m) || m == 0) NA_real_ else unname(u_out[key])
    list(mean = m, se = s, U = u, lower = rd_digits(m - z_score * s), upper = rd_digits(m + z_score * s))
  }

  ## Emissions per transition at the means, for the land use change matrix.
  ## A loss of partial gain goes from the gained land use to the final land use.
  emissions_trans <- area |>
    dplyr::select("trans_id", "trans_period", "lu_initial_id", "lu_final_id", "redd_activity") |>
    dplyr::mutate(E = Et0, E_year = if (is_annual) Et0 else rd_digits(Et0 / unname(nb_years[a_period])))

  if (length(pl_key) > 0) {
    emissions_trans <- emissions_trans |>
      dplyr::bind_rows(
        pl |>
          dplyr::transmute(
            trans_id = .data$partial_id, trans_period = .data$loss_period,
            lu_initial_id = .data$lu_gain_id, .data$lu_final_id, redd_activity = "PL",
            E = partial_E(prim_mean, C0, rd_digits), E_year = .data$E
          )
      )
  }

  ##
  ## 5. Reference / monitoring levels and emission reductions ##################
  ##
  ## With gains: removal levels (RM), increase in removals (REMV), net emissions
  ## (NET = emissions - removals) and total (ERR = ER + REMV = NET REF - NET MON)
  combi_rows <- c(
    stats::setNames(paste0("PT.", ref_types), ref_types),
    stats::setNames(paste0("PT.", mon_types), paste0("E-", mon_types)),
    stats::setNames(paste0("ER.", mon_types), paste0("ER-", mon_types)),
    if (has_rem) c(
      stats::setNames(paste0("RT.", c(ref_types, mon_types)), paste0("RM-", c(ref_types, mon_types))),
      stats::setNames(paste0("REMV.", mon_types), paste0("REMV-", mon_types)),
      stats::setNames(paste0("NT.", c(ref_types, mon_types)), paste0("NET-", c(ref_types, mon_types))),
      stats::setNames(paste0("ERR.", mon_types), paste0("ERR-", mon_types))
    )
  )
  ari_combi <- purrr::imap_dfr(combi_rows, function(key, label){
    s <- stat_of(key)
    dplyr::tibble(period_type = label, E = s$mean, E_se = s$se, E_U = s$U,
                  E_lower = s$lower, E_upper = s$upper)
  })

  ##
  ## 6. Per time period emissions (with uncertainty) ##########################
  ##
  period_meta <- time |>
    dplyr::select("period_no", "year_start", "year_end", "period_type") |>
    dplyr::arrange(.data$year_start)

  ##
  ## 6.1 Removals per year and contributions of each source ====================
  ##
  removals_year <- NULL
  removals_pair <- NULL
  contributions <- NULL

  if (has_rem) {

    ## + Removals per area of gain and year of growth, at the means ----
    growth_R0 <- growth_rows |>
      dplyr::mutate(
        C_i = unname(C0[.data$lu_initial_id]),
        C_f = unname(C0[.data$lu_final_id]),
        RF  = rd_digits(rd_digits(.data$C_f - .data$C_i) * 44 / 12 / gp),
        R   = growth_R(prim_mean, C0, rd_digits)
      )

    ## + Removals per year and land use transition ----
    removals_pair <- growth_R0 |>
      dplyr::summarise(
        A = sum(.data$trans_area), A_se = sqrt(sum(.data$trans_se^2)), n_gain = dplyr::n(), R = sum(.data$R),
        .by = c("time_period", "year", "period_type", "gain_pair", "lu_initial_id", "lu_final_id", "C_i", "C_f", "RF")
      ) |>
      dplyr::arrange(.data$year, .data$gain_pair)

    ## + Removals per year, with uncertainty (0 when no area is growing) ----
    removals_year <- period_meta |>
      dplyr::mutate(
        s    = purrr::map(.data$period_no, \(p) stat_of(paste0("RN.", p))),
        R    = purrr::map_dbl(.data$s, "mean"),
        R_se = purrr::map_dbl(.data$s, "se"),
        R_U  = purrr::map_dbl(.data$s, "U"),
        R_lower = purrr::map_dbl(.data$s, "lower"),
        R_upper = purrr::map_dbl(.data$s, "upper")
      ) |>
      dplyr::select(-"s") |>
      dplyr::left_join(
        dplyr::summarise(growth_R0, A = sum(.data$trans_area), .by = "time_period"),
        by = c("period_no" = "time_period")
      ) |>
      dplyr::mutate(A = dplyr::coalesce(.data$A, 0))

    ## + Contributions per year: emissions and removals of each source ----
    ## Emissions per REDD+ activity ("PL": losses of partial gains), removals
    ## per activity label of the gains. Removals are positive here too.
    contributions <- dplyr::bind_rows(
      emissions_trans |>
        dplyr::summarise(value = sum(.data$E_year), .by = c("trans_period", "redd_activity")) |>
        dplyr::transmute(
          period_no = .data$trans_period, flow = "Emissions",
          source = dplyr::if_else(.data$redd_activity == "PL", "Partial loss", .data$redd_activity),
          .data$value
        ),
      growth_R0 |>
        dplyr::summarise(value = sum(.data$R), .by = c("time_period", "activity")) |>
        dplyr::transmute(period_no = .data$time_period, flow = "Removals", source = .data$activity, .data$value)
    ) |>
      dplyr::left_join(dplyr::select(period_meta, "period_no", year = "year_start", "period_type"), by = "period_no") |>
      dplyr::arrange(.data$flow, .data$source, .data$year) |>
      dplyr::select("period_no", "year", "period_type", "flow", "source", "value")

    ## Removal level of the reference period, for the figure
    rm_ref <- stat_of(paste0("RT.", ref_types[1]))$mean
  }

  out_combi <- period_meta |>
    dplyr::rowwise() |>
    dplyr::mutate(
      E    = stat_of(paste0("PN.", .data$period_no))$mean,
      E_se = stat_of(paste0("PN.", .data$period_no))$se,
      E_U  = stat_of(paste0("PN.", .data$period_no))$U,
      years = ifelse(.data$year_start == .data$year_end, as.character(.data$year_start),
                     paste0(.data$year_start, "-", .data$year_end))
    ) |>
    dplyr::ungroup()

  ##
  ## 7. Figure: emissions (top) and emission reductions (bottom) ###############
  ##
  ## Top panel: each period as its mean emissions (line) and confidence interval
  ## (area), with the reference level (FREL) extended over the whole time line.
  ## Bottom panel: emission reductions per monitoring type as a point with its
  ## confidence interval (error bar), repeated for each year of the monitoring
  ## periods, on their own axis.
  FREL <- stat_of(paste0("PT.", ref_types[1]))$mean / 1e6

  ## With gains, a middle panel shows removals and the bottom panel adds ER + REMV
  panel_lab <- if (has_rem) {
    c("Emissions\n(MtCO2e/y)", "Removals\n(MtCO2e/y)", "Reductions\n(MtCO2e/y)")
  } else {
    c("Emissions\n(MtCO2e/y)", "Reductions\n(MtCO2e/y)")
  }
  panel_er <- panel_lab[length(panel_lab)]

  out_mark <- period_meta |>
    dplyr::mutate(
      s       = purrr::map(.data$period_no, \(p) stat_of(paste0("PN.", p))),
      E       = purrr::map_dbl(.data$s, "mean")  / 1e6,
      E_lower = purrr::map_dbl(.data$s, "lower") / 1e6,
      E_upper = purrr::map_dbl(.data$s, "upper") / 1e6,
      xmin    = .data$year_start - 0.5,
      xmax    = .data$year_end + 0.5,
      panel   = factor(panel_lab[1], levels = panel_lab),
      ## Periods outside REF and MON (e.g. a gap year) are drawn in grey
      period_type = dplyr::coalesce(.data$period_type, "Not used")
    ) |>
    dplyr::select(-"s")

  ## ER per monitoring type, centred on the span of its periods
  out_er <- ari_combi |>
    dplyr::filter(stringr::str_detect(.data$period_type, "^ER-")) |>
    dplyr::mutate(period_type = stringr::str_remove(.data$period_type, "^ER-")) |>
    dplyr::inner_join(
      dplyr::summarise(period_meta, x = (min(.data$year_start) + max(.data$year_end)) / 2, .by = "period_type"),
      by = "period_type"
    ) |>
    dplyr::mutate(
      ER       = .data$E / 1e6,
      ER_lower = .data$E_lower / 1e6,
      ER_upper = .data$E_upper / 1e6,
      label    = paste0(round(.data$ER, 2), "\n\u00b1", round(.data$E_U), "%"),
      panel    = factor(panel_er, levels = panel_lab)
    )

  ## + Point and error bar repeated for each year of the monitoring periods ----
  ## The label stays once, centred on the span. With gains, ER is shifted left to
  ## leave room for ER + REMV on the right.
  er_years <- period_meta |>
    dplyr::filter(.data$period_type %in% out_er$period_type) |>
    dplyr::mutate(year = purrr::map2(.data$year_start, .data$year_end, seq)) |>
    tidyr::unnest("year") |>
    dplyr::distinct(.data$period_type, .data$year)

  out_er_year <- out_er |>
    dplyr::select("period_type", "ER", "ER_lower", "ER_upper", "panel") |>
    dplyr::inner_join(er_years, by = "period_type", relationship = "one-to-many") |>
    dplyr::mutate(x = if (has_rem) .data$year - 0.2 else .data$year)

  ## + Removals per year, REF removal level, and ER + REMV ----
  if (has_rem) {
    rem_mark <- removals_year |>
      dplyr::mutate(
        R       = .data$R / 1e6,
        R_lower = .data$R_lower / 1e6,
        R_upper = .data$R_upper / 1e6,
        xmin  = .data$year_start - 0.5,
        xmax  = .data$year_end + 0.5,
        panel = factor(panel_lab[2], levels = panel_lab),
        period_type = dplyr::coalesce(.data$period_type, "Not used")
      )
    rem_ref <- dplyr::tibble(
      y = rm_ref / 1e6, x = min(rem_mark$xmin), xend = max(rem_mark$xmax),
      panel = factor(panel_lab[2], levels = panel_lab)
    )
    ## ER + REMV label, above the ER label
    out_err <- ari_combi |>
      dplyr::filter(stringr::str_detect(.data$period_type, "^ERR-")) |>
      dplyr::transmute(
        period_type = stringr::str_remove(.data$period_type, "^ERR-"),
        ERR       = .data$E / 1e6,
        ERR_lower = .data$E_lower / 1e6,
        ERR_upper = .data$E_upper / 1e6,
        label     = paste0("ER+REMV\n", round(.data$ERR, 2), " \u00b1", round(.data$E_U), "%")
      ) |>
      dplyr::inner_join(dplyr::select(out_er, "period_type", "x", "ER_lower", "ER_upper", "panel"), by = "period_type") |>
      dplyr::mutate(y = pmax(.data$ER_upper, .data$ERR_upper))
    out_err_year <- out_er_year |>
      dplyr::select("period_type", "year", "panel") |>
      dplyr::inner_join(dplyr::select(out_err, "period_type", "ERR", "ERR_lower", "ERR_upper"), by = "period_type") |>
      dplyr::mutate(x = .data$year + 0.2)
    ## Both labels start above the highest of the two error bars
    out_er <- out_er |>
      dplyr::mutate(y_label = out_err$y[match(.data$period_type, out_err$period_type)])
  } else {
    out_er <- dplyr::mutate(out_er, y_label = .data$ER_upper)
  }

  ## Zero in both panels, zero line in the ER panel
  zero <- dplyr::tibble(panel = factor(panel_lab, levels = panel_lab), y = 0)
  zero_er <- zero |> dplyr::filter(.data$panel == panel_er)

  ## Nearest xterm-256 colours (xterm id); green is kept for ER
  col_ref <- "#005FAF"                                                    # 25
  col_mon <- c("#D7AF00", "#D75F00", "#D787AF", "#5FAFD7", "#FFD75F")     # 178, 166, 175, 74, 221
  col_er  <- "#00875F"                                                    # 29
  col_err <- "#5F5FAF"                                                    # 61

  pal <- c(
    stats::setNames(rep(col_ref, length(ref_types)), ref_types),
    stats::setNames(rep_len(col_mon, length(mon_types)), mon_types),
    "Not used" = "gray60"
  )

  ## x axis: one break per year up to 15 years, then every 2, 3... years, so
  ## long time series stay readable
  yr_min  <- min(period_meta$year_start)
  yr_max  <- max(period_meta$year_end)
  yr_step <- ceiling((yr_max - yr_min + 1) / 15)

  out_gg <- ggplot2::ggplot() +
    ggplot2::geom_blank(data = zero, ggplot2::aes(x = min(out_mark$xmin), y = .data$y)) +
    ggplot2::geom_hline(data = zero_er, ggplot2::aes(yintercept = .data$y), colour = "gray50", linetype = "dashed") +
    ## Emissions: confidence interval as area, mean as line
    ggplot2::geom_rect(
      data = out_mark,
      ggplot2::aes(xmin = .data$xmin, xmax = .data$xmax, ymin = .data$E_lower, ymax = .data$E_upper,
                   fill = .data$period_type),
      alpha = 0.2
    ) +
    ggplot2::geom_segment(
      data = dplyr::mutate(out_mark, FREL = FREL),
      ggplot2::aes(x = min(out_mark$xmin), xend = max(out_mark$xmax), y = .data$FREL, yend = .data$FREL),
      colour = col_ref, linewidth = 0.8, linetype = "dashed"
    ) +
    ggplot2::geom_segment(
      data = out_mark,
      ggplot2::aes(x = .data$xmin, xend = .data$xmax, y = .data$E, yend = .data$E, colour = .data$period_type),
      linewidth = 1.2
    ) +
    ## Emission reductions: point and confidence interval
    ggplot2::geom_errorbar(
      data = out_er_year,
      ggplot2::aes(x = .data$x, ymin = .data$ER_lower, ymax = .data$ER_upper),
      colour = col_er, width = 0.2, linewidth = 0.8
    ) +
    ggplot2::geom_point(data = out_er_year, ggplot2::aes(x = .data$x, y = .data$ER), colour = col_er, size = 4) +
    ggplot2::geom_text(
      data = out_er,
      ggplot2::aes(x = .data$x, y = .data$y_label, label = .data$label),
      colour = col_er, fontface = "bold", size = 4, vjust = -0.3, lineheight = 0.9
    ) +
    ## Removals (only with gains): annual removals as lines with their confidence
    ## interval, REF level dashed, ER + REMV as a point next to ER
    (if (has_rem) list(
      ggplot2::geom_rect(
        data = rem_mark,
        ggplot2::aes(xmin = .data$xmin, xmax = .data$xmax, ymin = .data$R_lower, ymax = .data$R_upper,
                     fill = .data$period_type),
        alpha = 0.2
      ),
      ggplot2::geom_segment(
        data = rem_ref,
        ggplot2::aes(x = .data$x, xend = .data$xend, y = .data$y, yend = .data$y),
        colour = col_ref, linewidth = 0.8, linetype = "dashed"
      ),
      ggplot2::geom_segment(
        data = rem_mark,
        ggplot2::aes(x = .data$xmin, xend = .data$xmax, y = .data$R, yend = .data$R, colour = .data$period_type),
        linewidth = 1.2
      ),
      ## Headroom for the two stacked labels, in the reductions panel only
      ggplot2::geom_blank(
        data = dplyr::mutate(out_err, y_top = .data$y + (.data$y - pmin(0, .data$ER_lower, .data$ERR_lower)) * 0.35),
        ggplot2::aes(x = .data$x, y = .data$y_top)
      ),
      ggplot2::geom_errorbar(
        data = out_err_year,
        ggplot2::aes(x = .data$x, ymin = .data$ERR_lower, ymax = .data$ERR_upper),
        colour = col_err, width = 0.2, linewidth = 0.8
      ),
      ggplot2::geom_point(data = out_err_year, ggplot2::aes(x = .data$x, y = .data$ERR), colour = col_err, size = 4, shape = 18),
      ggplot2::geom_text(
        data = out_err,
        ## Above the ER label
        ggplot2::aes(x = .data$x, y = .data$y, label = .data$label),
        colour = col_err, fontface = "bold", size = 4, vjust = -1.5, lineheight = 0.9
      )
    )) +
    ggplot2::facet_grid(rows = ggplot2::vars(.data$panel), scales = "free_y", switch = "y") +
    ggplot2::scale_colour_manual(values = pal, na.value = "gray50", aesthetics = c("colour", "fill")) +
    ggplot2::scale_x_continuous(breaks = seq(yr_min, yr_max, by = yr_step), minor_breaks = NULL) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0.05, 0.45))) +
    ggplot2::theme_bw(base_size = 16) +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1),
                   legend.position = "bottom",
                   strip.placement = "outside",
                   strip.background = ggplot2::element_blank(),
                   strip.text.y.left = ggplot2::element_text(angle = 90)) +
    ggplot2::labs(x = "Years", y = NULL, colour = "", fill = "")



  ##
  ## 7.1 Figure: contributions per year (only with gains) ======================
  ##
  ## Stacked bars per year: emissions of each source above zero, removals of
  ## each source below zero, and the net emissions (emissions - removals) as a
  ## line. Sources keep a fixed colour and stack order: DF, DG, losses of
  ## partial gains, then gains per activity label and partial gains.
  out_gg_contrib <- NULL

  if (has_rem) {

    ## At most 4 activity labels of gains, the others are grouped
    gain_labels <- setdiff(unique(contributions$source[contributions$flow == "Removals"]), "Partial gain")
    if (length(gain_labels) > 4) gain_labels <- c(gain_labels[1:3], "Other gains")
    src_levels <- c("DF", "DG", "Partial loss", gain_labels, "Partial gain")

    ## Categorical palette in fixed order (checked for colour vision deficiencies
    ## on adjacent segments): blue, orange, aqua, yellow, magenta, green, violet, red
    pal_src <- stats::setNames(
      c("#257de0", "#f47230", "#00b894", "#f2a600", "#ee7fac", "#008a17", "#6a4ce2", "#ec4647")[seq_along(src_levels)],
      src_levels
    )

    contrib_bar <- contributions |>
      dplyr::mutate(
        source = dplyr::if_else(.data$source %in% src_levels, .data$source, "Other gains"),
        y      = dplyr::if_else(.data$flow == "Removals", -.data$value, .data$value) / 1e6
      ) |>
      dplyr::summarise(y = sum(.data$y), .by = c("year", "flow", "source")) |>
      dplyr::mutate(source = factor(.data$source, levels = src_levels))

    contrib_net <- contrib_bar |>
      dplyr::summarise(y = sum(.data$y), .by = "year") |>
      dplyr::mutate(net = "Net (emissions - removals)")

    out_gg_contrib <- ggplot2::ggplot() +
      ## White outline: gap between stacked segments
      ggplot2::geom_col(
        data = contrib_bar,
        ggplot2::aes(x = .data$year, y = .data$y, fill = .data$source),
        width = 0.7, colour = "white", linewidth = 0.6,
        ## First source at the zero line
        position = ggplot2::position_stack(reverse = TRUE)
      ) +
      ggplot2::geom_hline(yintercept = 0, colour = "gray30", linewidth = 0.4) +
      ggplot2::geom_line(
        data = contrib_net, ggplot2::aes(x = .data$year, y = .data$y, linetype = .data$net),
        colour = "gray10", linewidth = 0.8
      ) +
      ggplot2::geom_point(
        data = contrib_net, ggplot2::aes(x = .data$year, y = .data$y),
        colour = "gray10", fill = "white", shape = 21, size = 3, stroke = 1
      ) +
      ggplot2::scale_fill_manual(values = pal_src, drop = FALSE) +
      ggplot2::scale_linetype_manual(values = "solid") +
      ggplot2::scale_x_continuous(breaks = seq(yr_min, yr_max, by = yr_step), minor_breaks = NULL) +
      ggplot2::theme_bw(base_size = 16) +
      ggplot2::theme(
        axis.text.x = ggplot2::element_text(angle = 45, hjust = 1),
        legend.position = "bottom",
        panel.grid.major.x = ggplot2::element_blank()
      ) +
      ggplot2::guides(fill = ggplot2::guide_legend(order = 1), linetype = ggplot2::guide_legend(order = 2)) +
      ggplot2::labs(x = "Years", y = "Emissions (+) and removals (-)\n(MtCO2e/y)", fill = "", linetype = "")
  }


  ##
  ## 8. Result table (tidy data; gt is built in the server) ####################
  ##
  ## Emissions of an activity in a period (0 when the activity is not in the period)
  pa_of <- function(p, act) {
    k <- paste0("PA.", p, ".", act)
    if (k %in% keys_out) unname(m0[k]) else 0
  }

  ## Column PL (losses of partial gains) only with partial gains
  tbl_period <- period_meta |>
    dplyr::rowwise() |>
    dplyr::transmute(
      grp   = "Emissions by time period",
      item  = dplyr::coalesce(.data$period_type, "No period"),
      years = ifelse(.data$year_start == .data$year_end, as.character(.data$year_start),
                     paste0(.data$year_start, "-", .data$year_end)),
      DF    = pa_of(.data$period_no, "DF"),
      DG    = pa_of(.data$period_no, "DG"),
      PL    = pa_of(.data$period_no, "PL"),
      total = stat_of(paste0("PN.", .data$period_no))$mean,
      U_pct = stat_of(paste0("PN.", .data$period_no))$U
    ) |>
    dplyr::ungroup()

  ## Levels, reductions, and with gains: removals, net emissions and total
  item_of <- function(pt) {
    type <- stringr::str_remove(pt, "^[A-Z]+-")
    dplyr::case_when(
      stringr::str_detect(pt, "^ERR-")  ~ paste0("Total (ER + REMV) ", type),
      stringr::str_detect(pt, "^REMV-") ~ paste0("Removal increase (REMV) ", type),
      stringr::str_detect(pt, "^RM-")   ~ paste0("Removals ", type),
      stringr::str_detect(pt, "^NET-")  ~ paste0("Net emissions ", type),
      stringr::str_detect(pt, "^ER-")   ~ paste0("Reduction ", type),
      stringr::str_detect(pt, "^E-")    ~ paste0("Emissions ", type),
      TRUE                              ~ paste0("Reference level (", pt, ")")
    )
  }

  tbl_summary <- ari_combi |>
    dplyr::transmute(
      grp   = dplyr::case_when(
        stringr::str_detect(.data$period_type, "^(ER|REMV|ERR)-") ~ "Emission reductions and removals",
        stringr::str_detect(.data$period_type, "^RM-")            ~ "Reference and monitoring removals",
        stringr::str_detect(.data$period_type, "^NET-")           ~ "Reference and monitoring net emissions",
        TRUE                                                      ~ "Reference and monitoring emissions"
      ),
      item  = item_of(.data$period_type),
      years = NA_character_, DF = NA_real_, DG = NA_real_, PL = NA_real_,
      total = .data$E, U_pct = .data$E_U
    )

  ## + Removals per year (positive values, in the 'total' column) ----
  tbl_rem_period <- if (has_rem) {
    removals_year |>
      dplyr::transmute(
        grp   = "Removals by time period",
        item  = dplyr::coalesce(.data$period_type, "No period"),
        years = ifelse(.data$year_start == .data$year_end, as.character(.data$year_start),
                       paste0(.data$year_start, "-", .data$year_end)),
        DF = NA_real_, DG = NA_real_, PL = NA_real_, total = .data$R, U_pct = .data$R_U
      )
  }

  ## Groups are shown in this order
  grp_order <- c(
    "Emissions by time period", "Removals by time period", "Reference and monitoring emissions",
    "Reference and monitoring removals", "Reference and monitoring net emissions",
    "Emission reductions and removals"
  )
  emissions_table <- dplyr::bind_rows(tbl_period, tbl_rem_period, tbl_summary) |>
    dplyr::arrange(match(.data$grp, grp_order))
  if (!has_partial) emissions_table <- dplyr::select(emissions_table, -"PL")

  list(
    ER = ari_combi,
    emissions = out_combi,
    emissions_trans = emissions_trans,
    removals = removals_year,
    removals_trans = removals_pair,
    contributions = contributions,
    gg_emissions = out_gg,
    gg_contributions = out_gg_contrib,
    emissions_table = emissions_table
  )
}
