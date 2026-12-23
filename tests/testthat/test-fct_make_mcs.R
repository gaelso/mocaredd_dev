## Copy of the simple v2 template with other PDFs for areas and carbon values.
## Carbon rows with PDF parameters (beta degradation ratios) keep their PDF.
## .area_row1: area of the first transition (0 to test the check).
make_pdf_xlsx <- function(.area_pdf = "lognormal", .carbon_pdf = "gamma", .area_row1 = NULL) {
  src    <- system.file("extdata/mocaredd-templatev2-simple.xlsx", package = "mocaredd")
  area   <- readxl::read_xlsx(src, sheet = "area", na = "NA")
  carbon <- readxl::read_xlsx(src, sheet = "carbon", na = "NA")

  wb <- openxlsx2::wb_load(src) |>
    openxlsx2::wb_add_data(sheet = "area", x = data.frame(v = rep(.area_pdf, nrow(area))),
                           start_col = match("trans_pdf", names(area)), start_row = 2, col_names = FALSE) |>
    openxlsx2::wb_add_data(sheet = "carbon", x = data.frame(v = dplyr::if_else(is.na(carbon$c_pdf_a), .carbon_pdf, carbon$c_pdf)),
                           start_col = match("c_pdf", names(carbon)), start_row = 2, col_names = FALSE)
  if (!is.null(.area_row1)) {
    wb <- wb |>
      openxlsx2::wb_add_data(sheet = "area", x = data.frame(v = .area_row1),
                             start_col = match("trans_area", names(area)), start_row = 2, col_names = FALSE)
  }
  path <- tempfile(fileext = ".xlsx")
  openxlsx2::wb_save(wb, path)
  path
}

test_that("lognormal, gamma and beta keep the mean and the standard error", {
  set.seed(1)
  for (pdf in c("lognormal", "gamma")) {
    sims <- fct_make_mcs(.n_iter = 2e5, .pdf = pdf, .mean = 100, .se = 80)
    expect_equal(mean(sims), 100, tolerance = 0.01)
    expect_equal(stats::sd(sims), 80, tolerance = 0.02)
    expect_true(all(sims >= 0))
  }
  sims <- fct_make_mcs(.n_iter = 2e5, .pdf = "beta", .mean = 0.2, .se = 0.15)
  expect_equal(mean(sims), 0.2, tolerance = 0.01)
  expect_equal(stats::sd(sims), 0.15, tolerance = 0.02)
  expect_true(all(sims >= 0 & sims <= 1))

  ## A normal with the same inputs has values below 0
  expect_true(any(fct_make_mcs(.n_iter = 1e4, .pdf = "normal", .mean = 100, .se = 80) < 0))
})

test_that("the parameters of a PDF are used when they are given", {
  set.seed(1)
  ## Gamma: shape 4, scale 25 -> mean 100, sd 50
  sims <- fct_make_mcs(.n_iter = 2e5, .pdf = "Gamma", .params = c(4, 25, NA))
  expect_equal(mean(sims), 100, tolerance = 0.01)
  expect_equal(stats::sd(sims), 50, tolerance = 0.02)
  ## Lognormal: median = exp(meanlog)
  sims <- fct_make_mcs(.n_iter = 2e5, .pdf = "lognormal", .params = c(log(100), 0.5))
  expect_equal(stats::median(sims), 100, tolerance = 0.01)
  ## Beta: mean = shape1 / (shape1 + shape2), mean and se not needed
  sims <- fct_make_mcs(.n_iter = 2e5, .pdf = "beta", .params = c(2, 5))
  expect_equal(mean(sims), 2 / 7, tolerance = 0.01)
  ## One parameter missing: mean and standard error are used
  sims <- fct_make_mcs(.n_iter = 2e5, .pdf = "gamma", .mean = 10, .se = 2, .params = c(4, NA, NA))
  expect_equal(mean(sims), 10, tolerance = 0.01)
})

test_that("values without uncertainty or that do not fit the PDF are handled", {
  expect_equal(unique(fct_make_mcs(.n_iter = 10, .pdf = "gamma", .mean = 5, .se = 0)), 5)
  expect_equal(unique(fct_make_mcs(.n_iter = 10, .pdf = "lognormal", .mean = 0, .se = 0)), 0)
  expect_error(fct_make_mcs(.pdf = "gamma", .mean = 0, .se = 1), "mean above 0")
  expect_error(fct_make_mcs(.pdf = "lognormal", .mean = -2, .se = 1), "mean above 0")
  expect_error(fct_make_mcs(.pdf = "beta", .mean = 0.5, .se = 0.6), "between 0 and 1")
  expect_error(fct_make_mcs(.pdf = "beta", .mean = 1.2, .se = 0.1), "between 0 and 1")
  expect_error(fct_make_mcs(.pdf = "gamma"), "mean and a standard error")
  expect_error(fct_make_mcs(.pdf = "uniform", .mean = 1, .se = 1), "not supported")
})

test_that("a workbook with lognormal areas and gamma carbon values runs", {
  checked <- suppressMessages(fct_checkinput(.path = make_pdf_xlsx()))
  expect_true(checked$all_ok)
  expect_true(all(checked$data$area$trans_pdf == "lognormal"))
  expect_setequal(checked$data$carbon$c_pdf, c("gamma", "beta"))

  ## Simulations keep the means: the reference level agrees with Approach 1
  set.seed(1)
  sim_trans <- suppressMessages(fct_combine_mcs_E(.checked_data = checked))
  expect_true(all(sim_trans$AD >= 0))
  sim_REF <- fct_combine_mcs_P(.data = sim_trans, .period_type = "REF")
  ari     <- fct_arithmetic_mean2(checked)$ER
  expect_equal(mean(sim_REF$E), ari$E[ari$period_type == "REF"], tolerance = 0.03)
})

test_that("a PDF that cannot be built from the value is located", {
  msgs <- character()
  checked <- withCallingHandlers(
    fct_checkinput(.path = make_pdf_xlsx(.area_row1 = 0)),
    message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") }
  )
  expect_false(checked$all_ok)
  expect_true(any(grepl("col: trans_pdf, row: 2, value: 'lognormal'", msgs)))

  ## Unknown PDF
  msgs <- character()
  checked <- withCallingHandlers(
    fct_checkinput(.path = make_pdf_xlsx(.carbon_pdf = "uniform")),
    message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") }
  )
  expect_false(checked$all_ok)
  expect_true(any(grepl("col: c_pdf, row: 2, value: 'uniform'", msgs)))
})
