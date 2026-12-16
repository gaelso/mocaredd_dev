## Synthetic annual workbook from the simple v2 template: 2016-2020 REF,
## 2021-2022 MON1, losses in 'area-loss', gains of cropland to evergreen forest
## in 'area-gain' and one partial gain (gained in 2018, lost after
## .partial_years years of growth) in 'area-partial'. Cropland has a carbon
## stock of 5 tC/ha so that the stock after the loss counts.
c_crop <- 5

make_gain_xlsx <- function(.annual = TRUE, .partial_years = 2, .unused_2016 = FALSE) {
  src    <- system.file("extdata/mocaredd-templatev2-simple.xlsx", package = "mocaredd")
  setup  <- readxl::read_xlsx(src, sheet = "setup", na = "NA")
  area   <- readxl::read_xlsx(src, sheet = "area", na = "NA")
  carbon <- readxl::read_xlsx(src, sheet = "carbon", na = "NA")

  carbon$c_value[carbon$c_lu == "Cropland"] <- c_crop
  carbon$c_se[carbon$c_lu == "Cropland"]    <- 1

  if (.annual) {
    time <- data.frame(
      period_no = 2016:2022, year_start = 2016:2022, year_end = 2016:2022,
      period_type = c(rep("REF", 5), rep("MON1", 2))
    )
    ## Annual losses: T1 areas over 5 years, T2 areas over 2 years
    area <- purrr::map(2016:2022, function(y) {
      p <- if (y <= 2020) "T1" else "T2"
      n <- if (y <= 2020) 5 else 2
      area |>
        dplyr::filter(.data$trans_period == p) |>
        dplyr::mutate(trans_period = y, trans_area = .data$trans_area / n, trans_se = .data$trans_se / n)
    }) |>
      purrr::list_rbind() |>
      dplyr::mutate(trans_no = dplyr::row_number())
    setup$ad_annual <- TRUE

    ## 2016 not used in REF, without any loss
    if (.unused_2016) {
      time$period_type[time$period_no == 2016] <- NA
      area <- dplyr::filter(area, .data$trans_period != 2016)
    }
  } else {
    time <- readxl::read_xlsx(src, sheet = "time", na = "NA")
  }
  setup$n_iter        <- 3000
  setup$growth_period <- 20

  gain <- data.frame(
    gain_no     = c("G1", "G3"),
    gain_period = if (.annual) c(2016, 2021) else c("T1", "T2"),
    lu_initial  = "Cropland",
    lu_final    = "Evergreen Forest",
    trans_area  = c(1000, 400),
    trans_se    = c(100, 40),
    trans_pdf   = "normal",
    redd_activity = c("E-NFF", "E-NFF")
  )

  partial <- data.frame(
    partial_no     = "P1",
    partial_period = if (.annual) 2018 else "T1",
    lu_initial     = "Cropland",
    lu_gain        = "Evergreen Forest",
    lu_final       = "Cropland",
    partial_years_growth = .partial_years,
    partial_area   = 500,
    partial_se     = 50,
    partial_pdf    = "normal"
  )

  ## New workbook (removing tabs of the template fails on its defined names)
  wb   <- openxlsx2::wb_workbook()
  tabs <- list(
    setup = setup, time = time, `area-loss` = area, `area-gain` = gain,
    `area-partial` = partial, carbon = carbon
  )
  for (s in names(tabs)) {
    wb <- wb |>
      openxlsx2::wb_add_worksheet(s) |>
      openxlsx2::wb_add_data(sheet = s, x = as.data.frame(tabs[[s]]), na.strings = NULL)
  }
  path <- tempfile(fileext = ".xlsx")
  openxlsx2::wb_save(wb, path)
  path
}

## Run the checks and keep the messages
check_with_msgs <- function(.path) {
  msgs <- character()
  checked <- withCallingHandlers(
    fct_checkinput(.path = .path),
    message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") }
  )
  list(checked = checked, msgs = msgs)
}

test_that("gains and partial gains are read and follow the growth rules", {
  checked <- suppressMessages(fct_checkinput(.path = make_gain_xlsx()))
  expect_true(checked$all_ok)
  expect_identical(checked$sheets$area, "area-loss")
  expect_identical(checked$sheets$gain, "area-gain")
  expect_identical(checked$sheets$partial, "area-partial")

  ## Partial gain: 2 years of growth from 2018, lost in 2020
  expect_equal(checked$data$partial$n_growth, 2)
  expect_equal(checked$data$partial$loss_year, 2020)
  expect_identical(checked$data$partial$loss_period, "2020")

  ## Areas growing: G1 from 2016 (20 years), P1 2018-2019 (partial gain), G3 from 2021
  growth <- fct_gain_growth(checked)
  expect_equal(growth$A, c(1000, 1000, 1500, 1500, 1000, 1400, 1400))
  expect_equal(growth$A_se[3], sqrt(100^2 + 50^2))

  rows <- fct_gain_growth(checked, .aggregate = FALSE)
  expect_setequal(rows$source, c("gain", "partial"))
  expect_equal(rows$year[rows$source == "partial"], c(2018, 2019))

  ## legacy_growth FALSE: gains of years outside REF and MON are dropped. Here
  ## 2016 is set outside REF: G1 (gained in 2016) is not used.
  checked_lg <- checked
  checked_lg$data$time$period_type[checked_lg$data$time$period_no == "2016"] <- NA
  checked_lg$data$setup$legacy_growth <- FALSE
  expect_equal(fct_gain_growth(checked_lg)$A, c(500, 500, 400, 400))
  checked_lg$data$setup$legacy_growth <- TRUE
  expect_equal(fct_gain_growth(checked_lg)$A, c(1000, 1000, 1500, 1500, 1000, 1400, 1400))

  ## Growth stops after growth_period years
  checked3 <- checked
  checked3$data$setup$growth_period <- 3
  expect_equal(fct_gain_growth(checked3)$year, c(2016, 2017, 2018, 2019, 2021, 2022))
})

test_that("removals, partial loss, net emissions and totals are calculated", {
  checked <- suppressMessages(fct_checkinput(.path = make_gain_xlsx()))
  ari <- fct_arithmetic_mean2(checked)
  er  <- stats::setNames(ari$ER$E, ari$ER$period_type)

  ## Hand calculation, rounded at 3 digits (setup$digits) after each operation,
  ## as in a spreadsheet with ROUND(..., digits) in every formula:
  ## - Evergreen forest: BGB = 274.959 * 0.333 = 91.561, AGB + BGB = 366.520,
  ##   C = 366.520 * 0.47 = 172.264. Stock change with cropland (5): 167.264
  ## - Emission factor: 167.264 * 44 / 12 = 613.301 tCO2/ha
  ## - Growth rate: 167.264 * 44 / 12 / 20 = 30.665 tCO2/ha/yr
  expect_equal(checked$data$setup$digits, 3)
  ef  <- 613.301
  rf  <- 30.665
  et  <- ari$emissions_trans |> dplyr::filter(.data$lu_initial_id == "evergreen", .data$lu_final_id == "cropland")
  ad  <- checked$data$area$trans_area[match(et$trans_id[1], checked$data$area$trans_id)]
  expect_equal(et$E[1], ad * ef)

  expect_equal(unname(er["RM-REF"]),    1200 * rf)
  expect_equal(unname(er["RM-MON1"]),   1400 * rf)
  expect_equal(unname(er["REMV-MON1"]),  200 * rf)

  ## Partial loss in 2020: removals of the 2 years of growth (2 * 500 * 30.665)
  ## minus the cropland stock (500 * 18.333, with 5 * 44 / 12 = 18.333)
  pl   <- ari$emissions_trans |> dplyr::filter(.data$redd_activity == "PL")
  e_pl <- 2 * 500 * rf - 500 * 18.333
  expect_equal(nrow(pl), 1)
  expect_identical(pl$trans_period, "2020")
  expect_equal(pl$E, e_pl)

  ## It is part of the emissions: REF level without the partial gain is lower
  checked0 <- checked
  checked0$data$partial <- NULL
  er0 <- fct_arithmetic_mean2(checked0)$ER
  expect_equal(unname(er["REF"]) - er0$E[er0$period_type == "REF"], e_pl / 5)

  ## Net emissions and total
  expect_equal(unname(er["NET-REF"]),  unname(er["REF"] - er["RM-REF"]))
  expect_equal(unname(er["NET-MON1"]), unname(er["E-MON1"] - er["RM-MON1"]))
  expect_equal(unname(er["ERR-MON1"]), unname(er["ER-MON1"] + er["REMV-MON1"]))
  expect_equal(unname(er["ERR-MON1"]), unname(er["NET-REF"] - er["NET-MON1"]))

  ## Approach 1 uncertainty for removals and totals
  expect_false(anyNA(ari$ER$E_se))

  ## Table and contributions per year and source
  expect_true(all(c(
    "Removals by time period", "Reference and monitoring removals", "Reference and monitoring net emissions"
  ) %in% ari$emissions_table$grp))
  expect_true("PL" %in% names(ari$emissions_table))
  contrib <- ari$contributions
  expect_setequal(contrib$source, c("DF", "DG", "Partial loss", "E-NFF", "Partial gain"))
  expect_equal(contrib$value[contrib$source == "Partial gain"], rep(500 * rf, 2))
  expect_equal(contrib$value[contrib$source == "Partial loss"], e_pl)
  expect_s3_class(ari$gg_contributions, "ggplot")

  ## Monte Carlo means and spread agree with Approach 1 when every input is
  ## counted once (same means as row by row)
  ari_once <- fct_arithmetic_mean2(checked, .input_once = TRUE)
  expect_equal(ari_once$ER$E, ari$ER$E)
  set.seed(1)
  sim_trans <- fct_combine_mcs_E(checked)
  sim_ER    <- fct_combine_mcs_ER(fct_combine_mcs_P(sim_trans, "REF"), fct_combine_mcs_P(sim_trans, "MON"), TRUE)
  sim_gain  <- fct_combine_mcs_R(checked, attr(sim_trans, "sims_C"), attr(sim_trans, "sims_AP"))
  sim_rem   <- fct_combine_mcs_REMV(sim_gain, sim_ER, checked$data$time)

  sim_pl <- sim_trans$E[sim_trans$redd_activity == "PL"]
  expect_equal(mean(sim_pl), e_pl, tolerance = 0.05)

  rm_ref <- sim_rem$sim_RM$RM[sim_rem$sim_RM$period_type == "REF"]
  expect_equal(mean(rm_ref), unname(er["RM-REF"]), tolerance = 0.03)
  expect_equal(stats::sd(rm_ref), ari_once$ER$E_se[ari_once$ER$period_type == "RM-REF"], tolerance = 0.1)
  expect_equal(mean(sim_rem$sim_REMV$REMV_sim), unname(er["REMV-MON1"]), tolerance = 0.05)
  expect_equal(stats::sd(sim_rem$sim_REMV$ERR_sim), ari_once$ER$E_se[ari_once$ER$period_type == "ERR-MON1"], tolerance = 0.1)
  expect_equal(sim_rem$sim_REMV$ERR_sim, sim_rem$sim_REMV$ER_sim + sim_rem$sim_REMV$REMV_sim)
  expect_equal(sim_rem$sim_NET$NET, sim_rem$sim_NET$E - sim_rem$sim_NET$RM)

  ## Same simulated area in the years of growth and in the year of loss
  expect_error(fct_combine_mcs_R(checked, attr(sim_trans, "sims_C")), "sims_AP")
})

test_that("a loss after the last year only counts the growth", {
  res <- check_with_msgs(make_gain_xlsx(.partial_years = 10))
  expect_true(res$checked$all_ok)
  expect_true(is.na(res$checked$data$partial$loss_period))
  expect_true(any(grepl("after the last year", res$msgs)))

  ari <- fct_arithmetic_mean2(res$checked)
  expect_false("PL" %in% ari$emissions_trans$redd_activity)
  ## P1 grows from 2018 to 2022
  expect_equal(fct_gain_growth(res$checked)$A, c(1000, 1000, 1500, 1500, 1500, 1900, 1900))
})

test_that("gains are ignored when time periods are not annual", {
  res <- check_with_msgs(make_gain_xlsx(.annual = FALSE))
  expect_true(res$checked$all_ok)
  expect_null(res$checked$data$gain)
  expect_null(res$checked$data$partial)
  expect_equal(sum(grepl("not annual", res$msgs)), 2)
  ari <- fct_arithmetic_mean2(res$checked)
  expect_null(ari$removals)
  expect_null(ari$gg_contributions)
})

test_that("a year not used in REF or MON can have no loss", {
  res <- check_with_msgs(make_gain_xlsx(.unused_2016 = TRUE))
  expect_true(res$checked$all_ok)
  expect_true(any(grepl("No loss in period.*2016", res$msgs)))

  ari <- fct_arithmetic_mean2(res$checked)
  expect_equal(ari$emissions$E[ari$emissions$period_no == "2016"], 0)
  expect_s3_class(ari$gg_emissions, "ggplot")
  expect_false(anyNA(fct_combine_mcs_E(res$checked)$E))
})

test_that("problems in the gain tabs are located", {
  ## Empty gain area
  path <- make_gain_xlsx()
  wb <- openxlsx2::wb_load(path) |>
    openxlsx2::wb_add_data(sheet = "area-gain", x = data.frame(v = NA_real_), start_col = 5, start_row = 3,
                           col_names = FALSE, na.strings = NULL)
  openxlsx2::wb_save(wb, path)
  res <- check_with_msgs(path)
  expect_false(res$checked$all_ok)
  expect_true(any(grepl("area-gain.*col: trans_area, row: 3", res$msgs)))

  ## Partial gain without a year of growth
  res <- check_with_msgs(make_gain_xlsx(.partial_years = 0))
  expect_false(res$checked$all_ok)
  expect_true(any(grepl("area-partial.*col: partial_years_growth, row: 2", res$msgs)))
})

test_that("rounding is half away from zero, as ROUND() in Excel", {
  expect_equal(.round_xl(c(2.5, -2.5, 0.0025, -0.0025, 1.005), c(0, 0, 3, 3, 2)), c(3, -3, 0.003, -0.003, 1.01))
  expect_equal(.round_xl(c(1234.5674, 1234.5675, 0), 3), c(1234.567, 1234.568, 0))
})

test_that("row by row uncertainty follows the IPCC equations step by step", {
  checked <- suppressMessages(fct_checkinput(.path = make_gain_xlsx()))
  ari <- fct_arithmetic_mean2(checked)
  rd  <- function(x) .round_xl(x, 3)
  z   <- checked$data$setup$z_score
  expect_equal(z, 1.645)

  ## Hand calculation for the removals of 2016 (only G1 is growing), U% rounded
  ## at each step:
  ## - inputs: AGB 274.959 +/- 71.765, RS 0.333 +/- 0.0308, CF 0.47 +/- 0.013
  ## - BGB = AGB * RS (product), AGB + BGB (sum), * CF (product)
  ## - stock change with cropland (difference), * area (product)
  u_agb  <- rd(71.765 * z / 274.959 * 100)
  u_rs   <- rd(0.0308 * z / 0.333 * 100)
  u_cf   <- rd(0.013 * z / 0.47 * 100)
  bgb    <- rd(274.959 * 0.333)
  u_bgb  <- rd(sqrt(u_agb^2 + u_rs^2))
  dm     <- rd(274.959 + bgb)
  u_dm   <- rd(sqrt((274.959 * u_agb)^2 + (bgb * u_bgb)^2) / dm)
  c_ever <- rd(dm * 0.47)
  u_ever <- rd(sqrt(u_dm^2 + u_cf^2))
  u_crop <- rd(1 * z / c_crop * 100)
  dC     <- rd(c_ever - c_crop)
  u_dC   <- rd(sqrt((c_ever * u_ever)^2 + (c_crop * u_crop)^2) / dC)
  u_g1   <- rd(sqrt(rd(100 * z / 1000 * 100)^2 + u_dC^2))
  expect_equal(c_ever, 172.264)
  rem <- ari$removals
  expect_equal(rem$R_U[rem$period_no == "2016"], u_g1)
  ## No new gain in 2017: same removals, same U%
  expect_equal(rem$R_U[rem$period_no == "2017"], u_g1)

  ## A level is the mean of its years. An area of gain has the same area every
  ## year, so it counts once: the two MON years have the same areas growing,
  ## and the level has the U% of one year (not divided by sqrt(2))
  expect_equal(rem$R_U[rem$period_no == "2021"], rem$R_U[rem$period_no == "2022"])
  expect_equal(ari$ER$E_U[ari$ER$period_type == "RM-MON1"], rem$R_U[rem$period_no == "2021"])

  ## REF (2016-2020): G1 grows 5 years, P1 (500 +/- 50 ha) grows 2 years. Each
  ## is weighted by its years of growth, then gains and partial gains are summed
  rf    <- rd(dC * 44 / 12 / 20)
  r_g1  <- rd(1000 * rf)
  r_p1  <- rd(500 * rf)
  u_p1  <- rd(sqrt(rd(50 * z / 500 * 100)^2 + u_dC^2))
  rm_ref <- ari$ER$E[ari$ER$period_type == "RM-REF"]
  expect_equal(rm_ref, rd((5 * r_g1 + 2 * r_p1) / 5))
  expect_equal(
    ari$ER$E_U[ari$ER$period_type == "RM-REF"],
    rd(sqrt((5 * r_g1 / 5 * u_g1)^2 + (2 * r_p1 / 5 * u_p1)^2) / rm_ref)
  )

  ## Difference of two levels
  er <- ari$ER
  v  <- function(pt, col) er[[col]][er$period_type == pt]
  expect_equal(
    v("ER-MON1", "E_U"),
    rd(sqrt((v("REF", "E") * v("REF", "E_U"))^2 + (v("E-MON1", "E") * v("E-MON1", "E_U"))^2) / abs(v("ER-MON1", "E")))
  )
})

test_that("row by row and input once agree when no input is shared", {
  ## Losses only and no uncertainty on carbon: areas are the only uncertain
  ## inputs and each area is used in one row
  checked <- suppressMessages(fct_checkinput(.path = make_gain_xlsx()))
  checked$data$gain <- NULL
  checked$data$partial <- NULL
  checked$data$carbon$c_se <- 0
  rows <- fct_arithmetic_mean2(checked)$ER
  once <- fct_arithmetic_mean2(checked, .input_once = TRUE)$ER
  expect_equal(rows$E, once$E)
  expect_equal(rows$E_U, once$E_U, tolerance = 1e-3)
})

test_that("row by row matches fct_arithmetic_mean3() on carbon pools without root-to-shoot ratio", {
  ## Both apply the IPCC equations row by row. They differ for AGB * (1 + RS):
  ## fct_arithmetic_mean2() takes BGB = AGB * RS as a term of AGB + BGB.
  checked <- suppressMessages(fct_checkinput(.path = system.file("extdata/mocaredd-templatev2-4pools.xlsx", package = "mocaredd")))
  r2 <- fct_arithmetic_mean2(checked)$ER
  r3 <- fct_arithmetic_mean3(checked)$ER
  expect_equal(r2$E_U, r3$E_U[match(r2$period_type, r3$period_type)], tolerance = 1e-4)
})
