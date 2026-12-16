# Check and load the mocaredd input XLSX file

Loads an XLSX input file (e.g. from a Shiny `fileInput` widget),
verifies that all required sheets are present, reads the four data
tables, and runs six conformity checks:

1.  Column names

2.  Table sizes

3.  Column data types

4.  Category variable values

5.  Unique IDs

6.  Cross-table matching and logical consistency

Period IDs (`period_no`, `trans_period`, `c_period`) can be text (e.g.
`"T1"`) or whole numbers (e.g. years, for annual reporting). Numbers are
converted to text, so period IDs are always text in the returned tables.

The optional `landuse` tab lists the land uses in column `lu_name`, in
the order used for the land use change matrices. When the tab is
present, the checks also verify that it has the `lu_name` column, that
land uses are unique and that every land use of `area` (`lu_initial`,
`lu_final`) and `carbon` (`c_lu`) is in the list.

In template v2, losses can be in tab `area` or `area-loss`. The optional
tab `area-gain` lists areas of gain (one row per gain, e.g. per sample
plot), with columns `gain_period`, `lu_initial`, `lu_final`,
`trans_area`, `trans_se`, `trans_pdf` and the optional `gain_no` (ID),
`redd_activity` (a label, e.g. `E-FF`) and `trans_pdf_a/b/c`. These
gains are not converted again within the time periods. The optional tab
`area-partial` lists areas of partial gain: areas gained then lost
before reaching the carbon stock of the gained land use, with columns
`partial_period` (year of gain), `lu_initial`, `lu_gain` (land use the
gain is growing towards), `lu_final` (land use after the loss),
`partial_years_growth` (years of growth before the loss),
`partial_area`, `partial_se`, `partial_pdf` and the optional
`partial_no` (ID) and `partial_pdf_a/b/c`. The loss happens in year
`partial_period + partial_years_growth`. The optional `setup` columns
`gain_method` (default `"deltaC"`), `growth_period` (default 20 years)
and `legacy_growth` (default `TRUE`: gains of years outside REF and MON
keep growing in REF and MON; `FALSE`: they are not used) set how
removals are calculated. Gains and partial gains are only used when all
time periods are annual (`year_start == year_end`): otherwise the tabs
are ignored, with a message. With annual periods, a year with an empty
`period_type` may have no loss.

Each check emits a [`message()`](https://rdrr.io/r/base/message.html),
so results can be captured outside the function with
`withCallingHandlers(message = ...)` and displayed in a console-style UI
element. A `shinyWidgets` progress bar is advanced after each of the
`n_steps` steps (1 load + 6 checks).

## Usage

``` r
fct_checkinput(
  .path,
  .pb_session = NULL,
  .pb_id = NULL,
  .pb_max = 100,
  .minislow = NA
)
```

## Arguments

- .path:

  Character. Path to the XLSX file (e.g. `input$load_xlsx$datapath`).

- .pb_session:

  Shiny session object used to update the progress bar. Pass `NULL`
  (default) to skip progress bar updates (e.g. when calling outside
  Shiny).

- .pb_id:

  Character. The `id` of the
  [`shinyWidgets::progressBar()`](https://dreamrs.github.io/shinyWidgets/reference/progress-bar.html)
  to update. Ignored when `.pb_session` is `NULL`.

- .pb_max:

  Value between 0 and 100, default to 100. What should progress bar max
  be after all checks are passed.

- .minislow:

  NA or numeric. If numeric, add that value in seconds to system sleep
  to make checks more visible in the console.

## Value

A list with four elements:

- `all_ok`:

  Logical. `TRUE` only if every check passed.

- `template_version`:

  Integer, 1 or 2, the detected template version. Downstream calculation
  functions take this whole list as `.checked_data` and read
  `.checked_data$template_version` to know where to find the carbon unit
  and carbon fraction.

- `data`:

  Named list with elements `setup`, `time`, `area`, `carbon` (the four
  loaded tables as tibbles) and `landuse` (`NULL` if the optional tab is
  absent, else a tibble with `lu_name`, `lu_id` and `lu_order`) and
  `gain` (`NULL` if there is no `area-gain` tab or time periods are not
  annual, else the gains with `lu_initial_id`, `lu_final_id` and
  `gain_id`) and `partial` (`NULL` if there is no `area-partial` tab or
  time periods are not annual, else the partial gains with
  `lu_initial_id`, `lu_gain_id`, `lu_final_id`, `partial_id`,
  `gain_year`, `n_growth` (years of growth, capped at `growth_period`),
  `loss_year` and `loss_period` (`NA` when the loss is after the last
  year)).

- `sheets`:

  List with the tab names used: `area` (e.g. `"area-loss"`), `gain` and
  `partial` (`NA` if not used).

The function throws an error (via
[`stop()`](https://rdrr.io/r/base/stop.html)) only for unrecoverable
failures (unreadable file, missing sheets). All check outcomes are
reported via [`message()`](https://rdrr.io/r/base/message.html).

## Server-side usage


    log_lines <- character()
    result <- withCallingHandlers(
      tryCatch(
        fct_checkinput(.path = path, .pb_session = session, .pb_id = "prog_allchecks"),
        error = function(e) {
          log_lines <<- c(log_lines, paste0("\u2717 ERROR: ", conditionMessage(e)))
          NULL
        }
      ),
      message = function(m) {
        log_lines <<- c(log_lines, trimws(conditionMessage(m)))
        invokeRestart("muffleMessage")
      }
    )
    rv$check_log <- log_lines
    if (!is.null(result)) {
      rv$inputs$setup  <- result$data$setup
      rv$inputs$time   <- result$data$time
      rv$inputs$area   <- result$data$area
      rv$inputs$carbon <- result$data$carbon
      rv$checks$all_ok <- result$all_ok
    }

## Examples

``` r
path <- system.file("extdata/example1-4pools.xlsx", package = "mocaredd")

log_lines <- character()
result <- withCallingHandlers(
  fct_checkinput(.path = path),
  message = function(m) {
    log_lines <<- c(log_lines, trimws(conditionMessage(m)))
    invokeRestart("muffleMessage")
  }
)
cat(log_lines, sep = "\n")
#> Loading data... - progress: 0%.
#> ✓ Tables loaded successfully from template v1
#> Checking column names... - progress: 14%.
#> ✓ Column names: all required columns present
#> Checking table dimensions... - progress: 29%.
#> ✓ Table sizes: all tables have sufficient rows
#> Checking column data types... - progress: 43%.
#> ✓ Data types: all columns have correct data types
#> Checking category values... - progress: 57%.
#> ✓ Category values: all categories are valid
#> Checking unique IDs... - progress: 71%.
#> ✓ Unique IDs: no duplicates or missing IDs found
#> Checking cross-table and intra_table consistency... - progress: 86%.
#> ✓ Cross-table consistency: all references match
#> -- All checks passed.
```
