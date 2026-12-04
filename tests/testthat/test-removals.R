## Synthetic annual workbook from the simple v2 template: 2016-2020 REF,
## 2021-2022 MON1, losses in 'area-loss' and gains of cropland to evergreen
## forest in 'area-gain'
make_gain_xlsx <- function(.annual = TRUE) {
  src    <- system.file("extdata/mocaredd-templatev2-simple.xlsx", package = "mocaredd")
  setup  <- readxl::read_xlsx(src, sheet = "setup", na = "NA")
  area   <- readxl::read_xlsx(src, sheet = "area", na = "NA")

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
  } else {
    time <- readxl::read_xlsx(src, sheet = "time", na = "NA")
  }
  setup$n_iter        <- 3000
  setup$growth_period <- 20

  gain <- data.frame(
    gain_no     = c("G1", "G2", "G3"),
    gain_period = if (.annual) c(2016, 2018, 2021) else c("T1", "T1", "T2"),
    lu_initial  = "Cropland",
    lu_final    = "Evergreen Forest",
    years_partial_growth = c(0, 2, NA),   # 0 and empty: full growth
    trans_area  = c(1000, 500, 400),
    trans_se    = c(100, 50, 40),
    trans_pdf   = "normal",
    trans_pdf_a = NA, trans_pdf_b = NA, trans_pdf_c = NA
  )

  ## New workbook (removing tabs of the template fails on its defined names)
  carbon <- readxl::read_xlsx(src, sheet = "carbon", na = "NA")
  wb   <- openxlsx2::wb_workbook()
  tabs <- list(setup = setup, time = time, `area-loss` = area, `area-gain` = gain, carbon = carbon)
  for (s in names(tabs)) {
    wb <- wb |>
      openxlsx2::wb_add_worksheet(s) |>
      openxlsx2::wb_add_data(sheet = s, x = as.data.frame(tabs[[s]]), na.strings = NULL)
  }
  path <- tempfile(fileext = ".xlsx")
  openxlsx2::wb_save(wb, path)
  path
}

test_that("area-loss and area-gain are read, removals follow the growth rules", {
  path    <- make_gain_xlsx()
  checked <- suppressMessages(fct_checkinput(.path = path))
  expect_true(checked$all_ok)
  expect_identical(checked$sheets$area, "area-loss")
  expect_identical(checked$sheets$gain, "area-gain")

  ## Areas growing: G1 from 2016 (20 years), G2 2018-2019 (partial growth), G3 from 2021
  growth <- fct_gain_growth(checked)
  expect_equal(growth$A, c(1000, 1000, 1500, 1500, 1000, 1400, 1400))
  expect_equal(growth$A_se[3], sqrt(100^2 + 50^2))

  ## legacy_growth FALSE: gains of years outside REF and MON are dropped. Here
  ## 2016 is set outside REF: G1 (gained in 2016) is not used.
  checked_lg <- checked
  checked_lg$data$time$period_type[checked_lg$data$time$period_no == "2016"] <- NA
  checked_lg$data$setup$legacy_growth <- FALSE
  expect_equal(fct_gain_growth(checked_lg)$A, c(500, 500, 400, 400))
  checked_lg$data$setup$legacy_growth <- TRUE
  expect_equal(fct_gain_growth(checked_lg)$A, c(1000, 1000, 1500, 1500, 1000, 1400, 1400))

  ## years_partial_growth is capped at growth_period
  checked3 <- checked
  checked3$data$setup$growth_period <- 3
  expect_equal(fct_gain_growth(checked3)$year, c(2016, 2017, 2018, 2019, 2021, 2022))

  ## Removal factor = stock difference / growth period * 44/12. The stock
  ## difference comes from the emissions of the opposite loss: E / AD.
  ari <- fct_arithmetic_mean2(checked)
  et  <- ari$emissions_trans |> dplyr::filter(.data$lu_initial_id == "evergreen", .data$lu_final_id == "cropland")
  ad  <- checked$data$area$trans_area[match(et$trans_id[1], checked$data$area$trans_id)]
  rf  <- et$E[1] / ad / 20

  er  <- stats::setNames(ari$ER$E, ari$ER$period_type)
  expect_equal(unname(er["RM-REF"]),    1200 * rf)
  expect_equal(unname(er["RM-MON1"]),   1400 * rf)
  expect_equal(unname(er["REMV-MON1"]),  200 * rf)
  expect_equal(unname(er["ERR-MON1"]),  unname(er["ER-MON1"] + 200 * rf))
  expect_true(all(c("Removals by time period", "Reference and monitoring removals") %in% ari$emissions_table$grp))

  ## Monte Carlo means agree with Approach 1
  set.seed(1)
  sim_trans <- fct_combine_mcs_E(checked)
  sim_ER    <- fct_combine_mcs_ER(fct_combine_mcs_P(sim_trans, "REF"), fct_combine_mcs_P(sim_trans, "MON"), TRUE)
  sim_gain  <- fct_combine_mcs_R(checked, attr(sim_trans, "sims_C"))
  sim_rem   <- fct_combine_mcs_REMV(sim_gain, sim_ER, checked$data$time)

  rm_ref <- mean(sim_rem$sim_RM$RM[sim_rem$sim_RM$period_type == "REF"])
  expect_equal(rm_ref, unname(er["RM-REF"]), tolerance = 0.03)
  expect_equal(mean(sim_rem$sim_REMV$REMV_sim), unname(er["REMV-MON1"]), tolerance = 0.05)
  expect_equal(sim_rem$sim_REMV$ERR_sim, sim_rem$sim_REMV$ER_sim + sim_rem$sim_REMV$REMV_sim)
})

test_that("area-gain is ignored when time periods are not annual", {
  path <- make_gain_xlsx(.annual = FALSE)
  msgs <- character()
  checked <- withCallingHandlers(
    fct_checkinput(.path = path),
    message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") }
  )
  expect_true(checked$all_ok)
  expect_null(checked$data$gain)
  expect_true(any(grepl("not annual", msgs)))
  expect_null(fct_arithmetic_mean2(checked)$removals)
})

test_that("empty gain areas are located", {
  path <- make_gain_xlsx()
  wb <- openxlsx2::wb_load(path) |>
    openxlsx2::wb_add_data(sheet = "area-gain", x = data.frame(v = NA_real_), start_col = 6, start_row = 3,
                           col_names = FALSE, na.strings = NULL)
  openxlsx2::wb_save(wb, path)
  msgs <- character()
  checked <- withCallingHandlers(
    fct_checkinput(.path = path),
    message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") }
  )
  expect_false(checked$all_ok)
  expect_true(any(grepl("area-gain.*col: trans_area, row: 3", msgs)))
})
