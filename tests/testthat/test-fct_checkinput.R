## Copy of the simple v2 template with years (numbers) as period IDs
make_years_xlsx <- function(.trans_period_row2 = NULL) {
  src <- system.file("extdata/mocaredd-templatev2-simple.xlsx", package = "mocaredd")
  yr  <- c(T1 = 2016, T2 = 2021)

  time <- readxl::read_xlsx(src, sheet = "time", na = "NA")
  area <- readxl::read_xlsx(src, sheet = "area", na = "NA")

  trans_year <- unname(yr[area$trans_period])
  if (!is.null(.trans_period_row2)) trans_year[1] <- .trans_period_row2

  wb <- openxlsx2::wb_load(src) |>
    openxlsx2::wb_add_data(sheet = "time", x = data.frame(v = unname(yr[time$period_no])),
                           start_col = match("period_no", names(time)), start_row = 2, col_names = FALSE) |>
    openxlsx2::wb_add_data(sheet = "area", x = data.frame(v = trans_year),
                           start_col = match("trans_period", names(area)), start_row = 2, col_names = FALSE)

  path <- tempfile(fileext = ".xlsx")
  openxlsx2::wb_save(wb, path)
  path
}

test_that("years entered as numbers are accepted as period IDs", {
  path <- make_years_xlsx()
  expect_type(readxl::read_xlsx(path, sheet = "time")$period_no, "double")

  checked <- suppressMessages(fct_checkinput(.path = path))
  expect_true(checked$all_ok)
  expect_identical(checked$data$time$period_no, c("2016", "2021"))
  expect_type(checked$data$area$trans_period, "character")

  ## Same results as the template with text period IDs
  ref <- suppressMessages(fct_checkinput(
    .path = system.file("extdata/mocaredd-templatev2-simple.xlsx", package = "mocaredd")
  ))
  expect_equal(fct_arithmetic_mean2(checked)$ER, fct_arithmetic_mean2(ref)$ER)
})

test_that("non-whole numbers are rejected as period IDs", {
  path <- make_years_xlsx(.trans_period_row2 = 2016.5)
  msgs <- character()
  checked <- withCallingHandlers(
    fct_checkinput(.path = path),
    message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") }
  )
  expect_false(checked$all_ok)
  expect_true(any(grepl("col: trans_period, row: 2.*whole number", msgs)))
})
