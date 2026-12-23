#' Check and load the mocaredd input XLSX file
#'
#' @description
#' Loads an XLSX input file (e.g. from a Shiny \code{fileInput} widget), verifies
#' that all required sheets are present, reads the four data tables, and runs six
#' conformity checks:
#' \enumerate{
#'   \item Column names
#'   \item Table sizes
#'   \item Column data types
#'   \item Category variable values
#'   \item Unique IDs
#'   \item Cross-table matching and logical consistency
#' }
#'
#' Period IDs (\code{period_no}, \code{trans_period}, \code{c_period}) can be text
#' (e.g. \code{"T1"}) or whole numbers (e.g. years, for annual reporting). Numbers
#' are converted to text, so period IDs are always text in the returned tables.
#'
#' The optional \code{landuse} tab lists the land uses in column \code{lu_name}, in
#' the order used for the land use change matrices. When the tab is present, the
#' checks also verify that it has the \code{lu_name} column, that land uses are unique
#' and that every land use of \code{area} (\code{lu_initial}, \code{lu_final}) and
#' \code{carbon} (\code{c_lu}) is in the list.
#'
#' In template v2, losses can be in tab \code{area} or \code{area-loss}. The optional
#' tab \code{area-gain} lists areas of gain (one row per gain, e.g. per sample plot),
#' with columns \code{gain_period}, \code{lu_initial}, \code{lu_final},
#' \code{trans_area}, \code{trans_se}, \code{trans_pdf} and the optional
#' \code{gain_no} (ID), \code{redd_activity} (a label, e.g. \code{E-FF}) and
#' \code{trans_pdf_a/b/c}. These gains are not converted again within the time
#' periods. The optional tab \code{area-partial} lists areas of partial gain: areas
#' gained then lost before reaching the carbon stock of the gained land use, with
#' columns \code{partial_period} (year of gain), \code{lu_initial}, \code{lu_gain}
#' (land use the gain is growing towards), \code{lu_final} (land use after the
#' loss), \code{partial_years_growth} (years of growth before the loss),
#' \code{partial_area}, \code{partial_se}, \code{partial_pdf} and the optional
#' \code{partial_no} (ID) and \code{partial_pdf_a/b/c}. The loss happens in year
#' \code{partial_period + partial_years_growth}.
#' The optional \code{setup} columns \code{gain_method} (default \code{"deltaC"}),
#' \code{growth_period} (default 20 years) and \code{legacy_growth} (default
#' \code{TRUE}: gains of years outside REF and MON keep growing in REF and MON;
#' \code{FALSE}: they are not used) set how removals are calculated.
#' Gains and partial gains are only used when all time periods are annual
#' (\code{year_start == year_end}): otherwise the tabs are ignored, with a message.
#' With annual periods, a year with an empty \code{period_type} may have no loss.
#'
#' Each check emits a \code{message()}, so results can be captured outside the function with
#' \code{withCallingHandlers(message = ...)} and displayed in a console-style UI
#' element. A \code{shinyWidgets} progress bar is advanced after each of the
#' \code{n_steps} steps (1 load + 6 checks).
#'
#' @section Server-side usage:
#' \preformatted{
#' log_lines <- character()
#' result <- withCallingHandlers(
#'   tryCatch(
#'     fct_checkinput(.path = path, .pb_session = session, .pb_id = "prog_allchecks"),
#'     error = function(e) {
#'       log_lines <<- c(log_lines, paste0("\u2717 ERROR: ", conditionMessage(e)))
#'       NULL
#'     }
#'   ),
#'   message = function(m) {
#'     log_lines <<- c(log_lines, trimws(conditionMessage(m)))
#'     invokeRestart("muffleMessage")
#'   }
#' )
#' rv$check_log <- log_lines
#' if (!is.null(result)) {
#'   rv$inputs$setup  <- result$data$setup
#'   rv$inputs$time   <- result$data$time
#'   rv$inputs$area   <- result$data$area
#'   rv$inputs$carbon <- result$data$carbon
#'   rv$checks$all_ok <- result$all_ok
#' }
#' }
#'
#' @param .path       Character. Path to the XLSX file (e.g. \code{input$load_xlsx$datapath}).
#' @param .pb_session Shiny session object used to update the progress bar. Pass \code{NULL}
#'                    (default) to skip progress bar updates (e.g. when calling outside Shiny).
#' @param .pb_id      Character. The \code{id} of the \code{shinyWidgets::progressBar()} to
#'                    update. Ignored when \code{.pb_session} is \code{NULL}.
#' @param .pb_max     Value between 0 and 100, default to 100. What should progress bar max be
#'                    after all checks are passed.
#' @param .minislow   NA or numeric. If numeric, add that value in seconds to system sleep to
#'                    make checks more visible in the console.
#'
#' @return A list with four elements:
#' \describe{
#'   \item{\code{all_ok}}{Logical. \code{TRUE} only if every check passed.}
#'   \item{\code{template_version}}{Integer, 1 or 2, the detected template version.
#'         Downstream calculation functions take this whole list as \code{.checked_data}
#'         and read \code{.checked_data$template_version} to know where to find the carbon
#'         unit and carbon fraction.}
#'   \item{\code{data}}{Named list with elements \code{setup}, \code{time}, \code{area},
#'         \code{carbon} (the four loaded tables as tibbles) and \code{landuse}
#'         (\code{NULL} if the optional tab is absent, else a tibble with
#'         \code{lu_name}, \code{lu_id} and \code{lu_order}) and \code{gain}
#'         (\code{NULL} if there is no \code{area-gain} tab or time periods are
#'         not annual, else the gains with \code{lu_initial_id},
#'         \code{lu_final_id} and \code{gain_id}) and \code{partial}
#'         (\code{NULL} if there is no \code{area-partial} tab or time periods are
#'         not annual, else the partial gains with \code{lu_initial_id},
#'         \code{lu_gain_id}, \code{lu_final_id}, \code{partial_id},
#'         \code{gain_year}, \code{n_growth} (years of growth, capped at
#'         \code{growth_period}), \code{loss_year} and \code{loss_period}
#'         (\code{NA} when the loss is after the last year)).}
#'   \item{\code{sheets}}{List with the tab names used: \code{area} (e.g.
#'         \code{"area-loss"}), \code{gain} and \code{partial} (\code{NA} if not
#'         used).}
#' }
#' The function throws an error (via \code{stop()}) only for unrecoverable failures
#' (unreadable file, missing sheets). All check outcomes are reported via \code{message()}.
#'
#' @importFrom rlang .data
#'
#' @examples
#' path <- system.file("extdata/example1-4pools.xlsx", package = "mocaredd")
#'
#' log_lines <- character()
#' result <- withCallingHandlers(
#'   fct_checkinput(.path = path),
#'   message = function(m) {
#'     log_lines <<- c(log_lines, trimws(conditionMessage(m)))
#'     invokeRestart("muffleMessage")
#'   }
#' )
#' cat(log_lines, sep = "\n")
#'
#' @export
fct_checkinput <- function(.path, .pb_session = NULL, .pb_id = NULL, .pb_max = 100, .minislow = NA) {


  ## !!! FOR TESTING ONLY
  # .path = system.file("extdata/example1-4pools.xlsx", package = "mocaredd")
  # .path = system.file("extdata/mocaredd-templatev2-4pools.xlsx", package = "mocaredd")
  # .path = system.file("extdata/mocaredd-templatev2-simple.xlsx", package = "mocaredd")
  # .path = system.file("extdata/test-simple-noCF.xlsx", package = "mocaredd")
  # .pb_id = NULL ; .pb_session = NULL ; .pb_max = 80 ; .minislow = NA
  ## !!!

  ##
  ## Constants #################################################################
  ##

  checklist <- list(
    tabs   = c("user_inputs", "time_periods", "AD_lu_transitions", "c_stocks"),
    tabsv2 = c("setup", "time", "area", "carbon"),
    cats   = list(
      c_unit = c("DM", "C", "ratio"),
      c_pool = c("AGB", "BGB", "DW", "LI", "SOC", "ALL"),
      r_acti = c("DF", "DG", "EN", "EN_AF", "EN_RE"),
      p_type = c("REF", "REF[0-9]", "MON", "MON[0-9]"),
      pdf    = c("normal", "lognormal", "gamma", "beta"),
      c_var  = c("CF", "RS", "DG_ratio")
    ),
    cols = list(
      setup  = c("n_iter", "c_unit", "dg_ext", "dg_pool", "ad_annual",
                 "conf_level", "digits", "ran_seed", "trunc_pdf"),
      setupv2  = c("n_iter", "dg_ext", "dg_pool", "ad_annual",
                 "conf_level", "digits", "ran_seed", "trunc_pdf"),
      time   = c("period_no", "year_start", "year_end", "period_type"),
      area   = c("trans_no", "trans_id", "trans_period", "lu_initial_id", "lu_final_id",
                 "trans_area", "trans_se", "trans_pdf", "trans_pdf_a",
                 "trans_pdf_b", "trans_pdf_c", "redd_activity"),
      carbon = c("c_no", "c_id", "c_period", "c_element", "c_lu_id", "c_value",
                 "c_se", "c_pdf", "c_pdf_a", "c_pdf_b", "c_pdf_c"),
      areav2 = c("trans_no", "trans_period", "lu_initial", "lu_final",
                 "trans_area", "trans_se", "trans_pdf", "trans_pdf_a",
                 "trans_pdf_b", "trans_pdf_c", "redd_activity"),
      carbonv2 = c("c_no", "c_period", "c_element", "c_unit", "c_lu", "c_value",
                   "c_se", "c_pdf", "c_pdf_a", "c_pdf_b", "c_pdf_c"),
      gain   = c("gain_period", "lu_initial", "lu_final", "trans_area", "trans_se", "trans_pdf"),
      partial = c("partial_period", "lu_initial", "lu_gain", "lu_final", "partial_years_growth",
                  "partial_area", "partial_se", "partial_pdf")
    ),
    gain_method = c("deltaC")
  )


  ##
  ## Helpers ###################################################################
  ##

  ## Advance the progress bar by one step
  show_progress <- function(.title, .value) {
    if (!is.null(.pb_session) && !is.null(.pb_id)) {
      shinyWidgets::updateProgressBar(
        session = .pb_session,
        id      = .pb_id,
        value   = round(.value),
        title   = .title,
        status  = "primary"
      )
    } else {
      message(paste0(.title, " - progress: ", round(.value), "%."))
    }
  }

  ## Emit a pass or fail message; mark all_ok FALSE on failure
   show_msg <- function(check, pass_label, fail_label, problems = NULL, stop_on_fail = TRUE) {
    if (check) {
      message("\u2713 ", pass_label)
    } else {
      detail <- if (length(problems) > 0L) {
        paste0(" [", paste(problems, collapse = "; "), "]")
      } else {
        ""
      }
      message("\u2717 ", fail_label, detail)
      if (stop_on_fail) {
        if (!is.null(.pb_session) && !is.null(.pb_id)) {
          shinyWidgets::updateProgressBar(
            session = .pb_session,
            id      = .pb_id,
            value   = 100,
            title   = "Checks halted \u2014 fix the issue above and re-run.",
            status  = "danger"
            )
          }
        message("-- Subsequent checks skipped: fix the issue above first.")
        return(list(all_ok = FALSE, data = NULL))
        #stop(fail_label, detail, call. = FALSE)
        }
    }
  }

  ## + Problem reporting ------
  ## Each table check returns NULL when it passes, or a short text locating the
  ## first problem, e.g. "first problem: col: c_lu, row: 5, value: empty".
  ## Rows are Excel row numbers: row 1 is the header, data row i is row i + 1.

  table_labels <- c(
    setup  = "setup/user_inputs",
    time   = "time/time_periods",
    area   = "area/AD_lu_transitions",
    carbon = "carbon/c_stocks",
    landuse = "landuse (optional)",
    gain   = "area-gain (optional)",
    partial = "area-partial (optional)"
  )

  ## Return "<table label> (<first problem>)" for each failed table. Problems
  ## are passed as named arguments (setup = , time = , area = , carbon = ,
  ## landuse = , gain = , partial = ) so
  ## each one is matched to its table label by name, never by position.
  failed_tables <- function(...) {
    probs <- list(...)
    stopifnot(
      !is.null(names(probs)),
      all(names(probs) %in% names(table_labels))
    )
    probs <- Filter(Negate(is.null), probs)
    vapply(
      names(probs),
      function(tbl) paste0(table_labels[[tbl]], " (", probs[[tbl]], ")"),
      character(1),
      USE.NAMES = FALSE
    )
  }

  ## Prefix a problem text with its table label, for cross-table checks
  in_table <- function(.tbl, .txt) {
    if (is.null(.txt)) NULL else paste0(table_labels[[.tbl]], ", ", .txt)
  }

  ## Return the first non-NULL argument
  first_non_null <- function(...) {
    for (p in list(...)) if (!is.null(p)) return(p)
    NULL
  }

  ## Format a cell value for messages
  fmt_value <- function(x) {
    if (length(x) == 0L || is.na(x)) "empty" else paste0("'", x, "'")
  }

  ## Locate the first problem cell. '.bad' is a named list with one logical
  ## vector per column (TRUE = problem in that row). The lowest row wins, ties
  ## go to the first column listed. '.notes' optionally adds a text per column.
  first_cell <- function(.df, .bad, .notes = NULL) {
    rows <- vapply(.bad, function(b) {
      i <- which(b)[1]
      if (is.na(i)) NA_integer_ else as.integer(i)
    }, integer(1))
    if (length(rows) == 0L || all(is.na(rows))) return(NULL)
    col  <- names(rows)[which.min(rows)]
    i    <- rows[[col]]
    val  <- if (col %in% names(.df)) paste0(", value: ", fmt_value(.df[[col]][i])) else ""
    note <- if (!is.null(.notes) && col %in% names(.notes)) paste0(", ", .notes[[col]]) else ""
    paste0("first problem: col: ", col, ", row: ", i + 1L, val, note)
  }

  ## Make ID from labels
  label2id <- function(label) {
    label |>
      stringr::str_to_lower() |>
      stringr::str_replace_all(" ", "_") |>
      stringr::str_replace("non.forest", "NF") |>
      stringr::str_remove("_forest") |>
      stringr::str_remove("forest")
  }

  ## system sleep to make checkks more visible in console
  minislow <- function(.num) {

    if (is.null(.num) || length(.num) != 1) return(invisible(NULL))

    num <- suppressWarnings(as.numeric(.num))

    if (!is.na(num) && is.finite(num) && num >= 0) {
      Sys.sleep(num)
    }

    invisible(NULL)

  }

  ##
  ## State #####################################################################
  ##

  ## 1 load step + 6 checks - update this if steps are added or removed
  n_steps <- 7L
  pb_factor <- .pb_max / n_steps

  ## Initiate
  step   <- 0L

  ## If check fails return out_fail
  out_fail <- list(all_ok = FALSE, data = NULL)

  ##
  ## Step 1: Load data #########################################################
  ##

  show_progress("Loading data...", step * pb_factor)

  sheets_found <- tryCatch(
    readxl::excel_sheets(.path),
    error = function(e) NULL
  )
  if (is.null(sheets_found)) {
    message("-- Cannot read the file. Is it a valid .xlsx file?")
    return(out_fail)
  }

  ## v2 losses: tab 'area', or 'area-loss' when gains are reported in 'area-gain'
  area_sheet_v2  <- intersect(c("area", "area-loss", "area_loss"), sheets_found)[1]
  missing_tabsv1 <- setdiff(checklist$tabs, sheets_found)
  missing_tabsv2 <- setdiff(checklist$tabsv2, c(sheets_found, if (!is.na(area_sheet_v2)) "area")) |>
    stringr::str_replace("^area$", "area (or area-loss)")

  if (length(missing_tabsv1) == 0L) {
    check_version <- 1

    setup  <- readxl::read_xlsx(.path, sheet = "user_inputs",       na = "NA")
    ## Older v1 templates name 'digits' 'round_digits'
    if (!"digits" %in% names(setup) && "round_digits" %in% names(setup)) {
      setup <- dplyr::rename(setup, digits = "round_digits")
    }
    time   <- readxl::read_xlsx(.path, sheet = "time_periods",      na = "NA")
    area_sheet <- "AD_lu_transitions"
    area   <- readxl::read_xlsx(.path, sheet = area_sheet, na = "NA")
    carbon <- readxl::read_xlsx(.path, sheet = "c_stocks",          na = "NA")

    show_msg(check = T, pass_label = paste0("Tables loaded successfully from template v", check_version))

  } else if (length(missing_tabsv2) == 0L) {
    check_version <- 2

    setup  <- readxl::read_xlsx(.path, sheet = "setup" , na = "NA")
    time   <- readxl::read_xlsx(.path, sheet = "time"  , na = "NA")
    area_sheet <- area_sheet_v2
    area   <- readxl::read_xlsx(.path, sheet = area_sheet, na = "NA")
    carbon <- readxl::read_xlsx(.path, sheet = "carbon", na = "NA")

    show_msg(check = T, pass_label = paste0("Tables loaded successfully from template v", check_version))

  } else {
    show_msg(check = F, fail_label = paste0("Missing required sheet(s): ", paste(missing_tabsv2, collapse = ", ")))
    return(out_fail)
  }

  ## + Optional land use list ------
  ## Same tab name in v1 and v2. NULL when absent: no landuse check.
  has_landuse <- "landuse" %in% sheets_found
  landuse <- if (has_landuse) readxl::read_xlsx(.path, sheet = "landuse", na = "NA") else NULL
  if (has_landuse) message("-- Optional tab 'landuse' found: land uses are checked against it.")

  ## + Optional gains ------
  ## v2 only. 'area-gain' has one row per area of gain (e.g. per sample plot).
  ## Removals are calculated per year: the tab is ignored if time periods are
  ## not annual (year_start different from year_end).
  gain_sheet <- if (check_version == 2) intersect(c("area-gain", "area_gain"), sheets_found)[1] else NA_character_
  time_is_annual <- isTRUE(all(time$year_start == time$year_end))
  has_gain <- !is.na(gain_sheet) && time_is_annual
  gain <- if (has_gain) readxl::read_xlsx(.path, sheet = gain_sheet, na = "NA") else NULL
  if (has_gain) {
    message("-- Optional tab '", gain_sheet, "' found: removals from gains are calculated.")
  } else if (!is.na(gain_sheet)) {
    message("-- Optional tab '", gain_sheet, "' found but time periods are not annual: removals are not calculated.")
  }

  ## + Optional partial gains ------
  ## v2 only, annual periods only, as gains. 'area-partial' has one row per area
  ## gained then lost before it reached the carbon stock of the gained land use.
  partial_sheet <- if (check_version == 2) intersect(c("area-partial", "area_partial"), sheets_found)[1] else NA_character_
  has_partial <- !is.na(partial_sheet) && time_is_annual
  partial <- if (has_partial) readxl::read_xlsx(.path, sheet = partial_sheet, na = "NA") else NULL
  if (has_partial) {
    message("-- Optional tab '", partial_sheet, "' found: removals and emissions from partial gains are calculated.")
  } else if (!is.na(partial_sheet)) {
    message("-- Optional tab '", partial_sheet, "' found but time periods are not annual: partial gains are not calculated.")
  }

  ## Removals are calculated when gains or partial gains are used
  has_rem <- has_gain || has_partial

  minislow(.minislow)

  step <- step + 1L

  ##
  ## Step 2: Column names #####################################################
  ##

  show_progress("Checking column names...", step * pb_factor)

  ## First required column not found in the header row
  missing_col <- function(.df, .cols) {
    m <- setdiff(.cols, names(.df))
    if (length(m) == 0L) return(NULL)
    paste0(
      "first problem: col: ", m[1], ", row: 1, column not found",
      if (length(m) > 1L) paste0(" (", length(m) - 1L, " more missing)") else ""
    )
  }

  cols_req <- if (check_version == 1) {
    checklist$cols[c("setup", "time", "area", "carbon")]
  } else {
    checklist$cols[c("setupv2", "time", "areav2", "carbonv2")]
  }

  prob_cols <- failed_tables(
    setup  = missing_col(setup,  cols_req[[1]]),
    time   = missing_col(time,   cols_req[[2]]),
    area   = missing_col(area,   cols_req[[3]]),
    carbon = missing_col(carbon, cols_req[[4]]),
    landuse = if (has_landuse) missing_col(landuse, "lu_name"),
    gain   = if (has_gain) missing_col(gain, checklist$cols$gain),
    partial = if (has_partial) missing_col(partial, checklist$cols$partial)
  )

  check_cols_all <- length(prob_cols) == 0L

  show_msg(
    check      = check_cols_all,
    pass_label = "Column names: all required columns present",
    fail_label = "Column names: missing columns in",
    problems   = prob_cols
  )

  if (!check_cols_all) return(out_fail)

  minislow(.minislow)

  step <- step + 1L

  ##
  ## Step 3: Table sizes ######################################################
  ##

  show_progress("Checking table dimensions...", step * pb_factor)

  ## Row count outside [.min, .max]
  size_problem <- function(.df, .min, .max = Inf) {
    n <- nrow(.df)
    if (n < .min) {
      return(paste0("first problem: ", n, " data row(s) found, at least ", .min, " expected"))
    }
    if (n > .max) {
      return(paste0("first problem: row: ", .max + 2L, ", only ", .max, " data row(s) expected"))
    }
    NULL
  }

  ## Period type present at least once (at least one REF + one MON period)
  ptype_problem <- function(.ptype) {
    if (any(stringr::str_detect(time$period_type, .ptype), na.rm = TRUE)) return(NULL)
    paste0("first problem: col: period_type, no ", .ptype, " period found")
  }

  prob_size <- failed_tables(
    setup  = size_problem(setup, 1L, 1L),  # exactly one settings row
    time   = first_non_null(size_problem(time, 2L), ptype_problem("REF"), ptype_problem("MON")),
    area   = size_problem(area, 2L),       # at least two land use transitions
    carbon = size_problem(carbon, 2L),     # at least one initial + one final C stock
    landuse = if (has_landuse) size_problem(landuse, 2L),
    gain   = if (has_gain) size_problem(gain, 1L),
    partial = if (has_partial) size_problem(partial, 1L)
  )

  check_size_all <- length(prob_size) == 0L

  show_msg(
    check      = check_size_all,
    pass_label = "Table sizes: all tables have sufficient rows",
    fail_label = "Table sizes: unexpected row count in",
    problems   = prob_size
  )

  if (!check_size_all) return(out_fail)

  minislow(.minislow)

  step <- step + 1L

  ##
  ## Step 4: Data types #######################################################
  ##

  show_progress("Checking column data types...", step * pb_factor)

  ## Expected types: num, chr, lgl, or num_lgl / chr_lgl (also accept an
  ## empty column, which readxl reads as logical), or chr_int (text or whole
  ## numbers, e.g. years as period IDs for annual reporting)
  type_notes <- c(
    num     = "expected a number",
    chr     = "expected text",
    chr_int = "expected text or a whole number (e.g. a year)",
    lgl     = "expected TRUE or FALSE",
    num_lgl = "expected a number or empty",
    chr_lgl = "expected text or empty"
  )

  type_ok <- function(x, type) {
    switch(
      type,
      num     = is.numeric(x),
      chr     = is.character(x),
      chr_int = is.character(x) || (is.numeric(x) && all(is.na(x) | x == round(x))),
      lgl     = is.logical(x),
      num_lgl = is.numeric(x) || is.logical(x),
      chr_lgl = is.character(x) || is.logical(x)
    )
  }

  ## Rows that make a column fail its type: text in a numeric column, non
  ## TRUE/FALSE values in a logical column, else empty cells (a column with no
  ## valid value), else the first row.
  type_bad_rows <- function(x, type) {
    bad <- switch(
      sub("_lgl$", "", type),
      num = !is.na(x) & is.na(suppressWarnings(as.numeric(x))),
      chr_int = !is.na(x) & x != round(x),
      lgl = !is.na(x) & !toupper(as.character(x)) %in% c("TRUE", "FALSE"),
      chr = rep(FALSE, length(x))
    )
    ## Numbers stored as text: point at the first text cell, not an empty one
    if (!any(bad) && is.character(x) && !type %in% c("chr", "chr_lgl", "chr_int")) bad <- !is.na(x)
    if (!any(bad)) bad <- is.na(x)
    if (!any(bad)) bad <- seq_along(x) == 1L
    bad
  }

  type_problem <- function(.df, .spec) {
    is_ok <- vapply(names(.spec), function(col) type_ok(.df[[col]], .spec[[col]]), logical(1))
    .spec <- .spec[!is_ok]
    if (length(.spec) == 0L) return(NULL)
    bad   <- purrr::imap(.spec, function(type, col) type_bad_rows(.df[[col]], type))
    notes <- stats::setNames(unname(type_notes[.spec]), names(.spec))
    first_non_null(
      first_cell(.df, bad, .notes = notes),
      paste0("first problem: col: ", names(.spec)[1], ", ", notes[[1]])
    )
  }

  v1 <- check_version == 1

  spec_setup <- c(
    n_iter = "num", if (v1) c(c_unit = "chr"), dg_pool = "chr_lgl", ad_annual = "lgl",
    conf_level = "num", digits = "num", ran_seed = "num_lgl", trunc_pdf = "lgl"
  )

  ## Gain settings are optional: only checked when present and gains are used.
  ## legacy_growth typed as text ("TRUE" / "FALSE") is converted to logical.
  if (has_rem) {
    if (is.character(setup[["legacy_growth"]]) &&
        all(is.na(setup$legacy_growth) | toupper(setup$legacy_growth) %in% c("TRUE", "FALSE"))) {
      setup$legacy_growth <- as.logical(toupper(setup$legacy_growth))
    }
    gain_set <- c(gain_method = "chr_lgl", growth_period = "num_lgl", legacy_growth = "lgl")
    spec_setup <- c(spec_setup, gain_set[intersect(names(gain_set), names(setup))])
  }

  spec_time <- c(period_no = "chr_int", year_start = "num", year_end = "num", period_type = "chr")

  spec_area <- c(
    trans_no = "num", if (v1) c(trans_id = "chr"), trans_period = "chr_int",
    if (v1) c(lu_initial_id = "chr", lu_final_id = "chr") else c(lu_initial = "chr", lu_final = "chr"),
    trans_area = "num", trans_se = "num", trans_pdf = "chr",
    trans_pdf_a = "num_lgl", trans_pdf_b = "num_lgl", trans_pdf_c = "num_lgl",
    redd_activity = "chr"
  )

  spec_carbon <- c(
    c_no = "num", if (v1) c(c_id = "chr"), c_period = "chr_int", c_element = "chr",
    if (v1) c(c_lu_id = "chr") else c(c_unit = "chr", c_lu = "chr"),
    c_value = "num", c_se = "num", c_pdf = "chr",
    c_pdf_a = "num_lgl", c_pdf_b = "num_lgl", c_pdf_c = "num_lgl"
  )

  prob_dt <- failed_tables(
    setup  = type_problem(setup,  spec_setup),
    time   = type_problem(time,   spec_time),
    area   = type_problem(area,   spec_area),
    carbon = type_problem(carbon, spec_carbon),
    landuse = if (has_landuse) type_problem(landuse, c(lu_name = "chr")),
    gain   = if (has_gain) type_problem(gain, c(
      gain_period = "chr_int", lu_initial = "chr", lu_final = "chr",
      trans_area = "num", trans_se = "num", trans_pdf = "chr",
      ## Optional columns, checked when present
      c(gain_no = "chr_int", redd_activity = "chr_lgl",
        trans_pdf_a = "num_lgl", trans_pdf_b = "num_lgl", trans_pdf_c = "num_lgl"
      )[intersect(c("gain_no", "redd_activity", "trans_pdf_a", "trans_pdf_b", "trans_pdf_c"), names(gain))]
    )),
    partial = if (has_partial) type_problem(partial, c(
      partial_period = "chr_int", lu_initial = "chr", lu_gain = "chr", lu_final = "chr",
      partial_years_growth = "num", partial_area = "num", partial_se = "num", partial_pdf = "chr",
      ## Optional columns, checked when present
      c(partial_no = "chr_int",
        partial_pdf_a = "num_lgl", partial_pdf_b = "num_lgl", partial_pdf_c = "num_lgl"
      )[intersect(c("partial_no", "partial_pdf_a", "partial_pdf_b", "partial_pdf_c"), names(partial))]
    ))
  )

  check_dt_all <- length(prob_dt) == 0L

  show_msg(
    check      = check_dt_all,
    pass_label = "Data types: all columns have correct data types",
    fail_label = "Data types: unexpected column types in",
    problems   = prob_dt
  )

  if (!check_dt_all) return(out_fail)

  ## + Period IDs as text ------
  ## Periods can be entered as whole numbers (e.g. years for annual reporting).
  ## Convert them to text so that they are used as IDs, never as positions.
  ## as.integer() avoids scientific notation (e.g. 1e+05).
  period_to_chr <- function(x) if (is.numeric(x)) as.character(as.integer(x)) else x

  time   <- dplyr::mutate(time,   period_no    = period_to_chr(.data$period_no))
  area   <- dplyr::mutate(area,   trans_period = period_to_chr(.data$trans_period))
  carbon <- dplyr::mutate(carbon, c_period     = period_to_chr(.data$c_period))

  ## Gain IDs (e.g. sample plot IDs) can be long numbers: format() keeps all
  ## digits, as.integer() fails above 2^31
  id_to_chr <- function(x) {
    if (is.numeric(x)) dplyr::if_else(is.na(x), NA_character_, format(x, scientific = FALSE, trim = TRUE)) else x
  }

  if (has_gain) {
    gain <- dplyr::mutate(gain, gain_period = period_to_chr(.data$gain_period))
    if ("gain_no" %in% names(gain)) gain <- dplyr::mutate(gain, gain_no = id_to_chr(.data$gain_no))

    ## Optional columns: activity label (only used to split results) and PDF parameters
    if (!"redd_activity" %in% names(gain)) gain$redd_activity <- NA_character_
    gain <- dplyr::mutate(gain, redd_activity = dplyr::coalesce(as.character(.data$redd_activity), "Gain"))
    for (col in c("trans_pdf_a", "trans_pdf_b", "trans_pdf_c")) {
      if (!col %in% names(gain)) gain[[col]] <- NA_real_
    }

    ## Gains converted again are now in 'area-partial'
    if (any(dplyr::coalesce(suppressWarnings(as.numeric(gain[["years_partial_growth"]])) > 0, FALSE))) {
      message("-- Column 'years_partial_growth' of '", gain_sheet, "' is not used: move gains converted again to tab 'area-partial'.")
    }
  }

  if (has_partial) {
    partial <- dplyr::mutate(partial, partial_period = period_to_chr(.data$partial_period))
    if ("partial_no" %in% names(partial)) partial <- dplyr::mutate(partial, partial_no = id_to_chr(.data$partial_no))
    for (col in c("partial_pdf_a", "partial_pdf_b", "partial_pdf_c")) {
      if (!col %in% names(partial)) partial[[col]] <- NA_real_
    }
  }

  if (has_rem) {
    ## Optional settings: defaults (deltaC method, 20 years of growth, legacy growth)
    if (!"gain_method" %in% names(setup))   setup$gain_method <- NA_character_
    if (!"growth_period" %in% names(setup)) setup$growth_period <- NA_real_
    if (!"legacy_growth" %in% names(setup)) setup$legacy_growth <- NA
    setup <- setup |>
      dplyr::mutate(
        gain_method   = dplyr::coalesce(as.character(.data$gain_method), "deltaC"),
        growth_period = dplyr::coalesce(as.numeric(.data$growth_period), 20),
        legacy_growth = dplyr::coalesce(as.logical(.data$legacy_growth), TRUE)
      )
  }

  minislow(.minislow)

  step <- step + 1L


  ##
  ## Step 5: Category variables ###############################################
  ##

  show_progress("Checking category values...", step * pb_factor)

  cats    <- checklist$cats
  allowed <- function(x) paste0("allowed: ", paste(x, collapse = ", "))

  ## PDF not supported, or which cannot be built from the value and its
  ## standard error (see fct_make_mcs()): lognormal and gamma need a value
  ## above 0, beta a value between 0 and 1 with se^2 below value * (1 - value).
  ## Rows with the two parameters (pdf_a, pdf_b) or with se = 0 always pass.
  bad_pdf <- function(.pdf, .value, .se, .a, .b) {
    pdf        <- stringr::str_to_lower(.pdf)
    from_value <- (is.na(.a) | is.na(.b)) & !dplyr::coalesce(.se == 0, FALSE)
    ok_above_0 <- dplyr::coalesce(.value > 0, FALSE)
    ok_beta    <- dplyr::coalesce(.value > 0 & .value < 1 & .se^2 < .value * (1 - .value), FALSE)
    !pdf %in% cats$pdf |
      (from_value & pdf %in% c("lognormal", "gamma") & !ok_above_0) |
      (from_value & pdf == "beta" & !ok_beta)
  }
  note_pdf <- paste0(
    allowed(cats$pdf),
    ". Without pdf_a and pdf_b: lognormal and gamma need a value above 0,",
    " beta a value between 0 and 1 with se^2 below value * (1 - value)"
  )

  ## dg_pool can be a comma-separated string e.g. "AGB, BGB"
  bad_dg_pool <- !purrr::map_lgl(
    stringr::str_split(setup$dg_pool, pattern = ","),
    function(x) all(stringr::str_trim(x) %in% cats$c_pool)
  )

  ptype_pattern <- paste0(cats$p_type, collapse = "|")

  ## v2: c_unit must be a known unit, and DM or C for carbon pools
  bad_c_unit <- if (!v1) {
    (!is.na(carbon$c_unit) & !carbon$c_unit %in% cats$c_unit) |
      (carbon$c_element %in% cats$c_pool & !carbon$c_unit %in% c("DM", "C"))
  }

  prob_cats <- failed_tables(
    setup = first_cell(
      setup,
      c(if (v1) list(c_unit = !setup$c_unit %in% cats$c_unit), list(dg_pool = bad_dg_pool)),
      .notes = c(c_unit = allowed(cats$c_unit), dg_pool = allowed(cats$c_pool))
    ),
    time = first_cell(
      time,
      list(period_type = !is.na(time$period_type) & !stringr::str_detect(time$period_type, ptype_pattern)),
      .notes = c(period_type = "allowed: REF, MON, or with a number e.g. REF1, MON2")
    ),
    area = first_cell(
      area,
      list(
        trans_pdf     = bad_pdf(area$trans_pdf, area$trans_area, area$trans_se, area$trans_pdf_a, area$trans_pdf_b),
        redd_activity = !area$redd_activity %in% cats$r_acti
      ),
      .notes = c(trans_pdf = note_pdf, redd_activity = allowed(cats$r_acti))
    ),
    carbon = first_cell(
      carbon,
      c(
        list(c_element = !carbon$c_element %in% c(cats$c_pool, cats$c_var)),
        if (!v1) list(c_unit = bad_c_unit),
        list(c_pdf = bad_pdf(carbon$c_pdf, carbon$c_value, carbon$c_se, carbon$c_pdf_a, carbon$c_pdf_b))
      ),
      .notes = c(
        c_element = allowed(c(cats$c_pool, cats$c_var)),
        c_unit    = paste0(allowed(cats$c_unit), " (DM or C for carbon pools)"),
        c_pdf     = note_pdf
      )
    ),
    gain = if (has_gain) first_cell(
      gain,
      list(trans_pdf = bad_pdf(gain$trans_pdf, gain$trans_area, gain$trans_se, gain$trans_pdf_a, gain$trans_pdf_b)),
      .notes = c(trans_pdf = note_pdf)
    ),
    partial = if (has_partial) first_cell(
      partial,
      list(partial_pdf = bad_pdf(
        partial$partial_pdf, partial$partial_area, partial$partial_se, partial$partial_pdf_a, partial$partial_pdf_b
      )),
      .notes = c(partial_pdf = note_pdf)
    )
  )

  ## Gain method is a setup value, checked only when gains are used
  if (has_rem && !setup$gain_method %in% checklist$gain_method) {
    prob_cats <- c(prob_cats, failed_tables(setup = first_cell(
      setup, list(gain_method = TRUE), .notes = c(gain_method = allowed(checklist$gain_method))
    )))
  }

  check_cats_all <- length(prob_cats) == 0L

  show_msg(
    check      = check_cats_all,
    pass_label = "Category values: all categories are valid",
    fail_label = "Category values: invalid categories in",
    problems   = prob_cats
  )

  if (!check_cats_all) return(out_fail)

  minislow(.minislow)

  step <- step + 1L


  ##
  ## Step 6: Unique IDs #######################################################
  ##

  show_progress("Checking unique IDs...", step * pb_factor)

  ## Create unique IDs for 'area' and 'carbon'
  if (check_version == 2) {
    area <- area |>
      dplyr::mutate(
        lu_initial_id = label2id(.data$lu_initial),
        lu_final_id = label2id(.data$lu_final),
        #trans_id = paste(trans_period, lu_initial_id, "2", lu_final_id, sep = "*")
        trans_id = paste(.data$trans_period, .data$lu_initial_id, .data$lu_final_id, sep = "*")
      )

    unique_c_period <- identical(unique(carbon$c_period), "ALL")

    carbon <- carbon |>
      dplyr::mutate(
        c_lu_id = label2id(.data$c_lu),
        c_plu_id = if (unique_c_period) .data$c_lu_id else paste(.data$c_period, .data$c_lu_id, sep = "*"),
        c_id = if (unique_c_period) paste(.data$c_lu_id, .data$c_element, sep = "*") else paste(.data$c_period, .data$c_lu_id, .data$c_element, sep = "*")
      )
  } else {
    ## v1: IDs are in the template, only the period x LU ID is added (RS / AGB match)
    carbon <- carbon |>
      dplyr::mutate(c_plu_id = paste(.data$c_period, .data$c_lu_id, sep = "*"))
  }


  ## Gains: several rows can share a period and land uses (e.g. one row per
  ## sample plot), gain_no makes them unique (row number if no gain_no column)
  if (has_gain) {
    has_gain_no <- "gain_no" %in% names(gain)
    gain <- gain |>
      dplyr::mutate(
        lu_initial_id = label2id(.data$lu_initial),
        lu_final_id   = label2id(.data$lu_final),
        gain_no       = if (has_gain_no) .data$gain_no else as.character(dplyr::row_number()),
        gain_id       = paste(.data$gain_period, .data$lu_initial_id, .data$lu_final_id, .data$gain_no, sep = "*")
      )
  }

  ## Partial gains: same, with partial_no
  if (has_partial) {
    has_partial_no <- "partial_no" %in% names(partial)
    partial <- partial |>
      dplyr::mutate(
        lu_initial_id = label2id(.data$lu_initial),
        lu_gain_id    = label2id(.data$lu_gain),
        lu_final_id   = label2id(.data$lu_final),
        partial_no    = if (has_partial_no) .data$partial_no else as.character(dplyr::row_number()),
        partial_id    = paste(.data$partial_period, .data$lu_initial_id, .data$lu_gain_id, .data$lu_final_id, .data$partial_no, sep = "*")
      )
  }

  ## Land use list: v2 IDs from labels as in 'area' and 'carbon', v1 IDs as is
  if (has_landuse) {
    landuse <- landuse |>
      dplyr::mutate(
        lu_id    = if (v1) .data$lu_name else label2id(.data$lu_name),
        lu_order = dplyr::row_number()
      )
  }

  ## Get dg_ext to IDs
  setup$dg_ext <- label2id(setup$dg_ext) |> stringr::str_remove_all("\"")

  ## First missing or duplicated ID. '.parts' are the template columns the ID
  ## is made of (one column in v1, several in v2 where IDs are built above).
  id_problem <- function(.df, .id, .parts) {
    miss <- Reduce(`|`, lapply(.parts, function(p) is.na(.df[[p]])))
    dup  <- duplicated(.id)
    i    <- which(miss | dup)[1]
    if (is.na(i)) return(NULL)
    if (miss[i]) {
      col <- .parts[is.na(unlist(.df[i, .parts]))][1]
      paste0("first problem: col: ", col, ", row: ", i + 1L, ", value: empty")
    } else {
      paste0(
        "first problem: col: ", paste(.parts, collapse = " + "), ", row: ", i + 1L,
        ", duplicate of row ", match(.id[i], .id) + 1L
      )
    }
  }

  id_parts_area   <- if (v1) "trans_id" else c("trans_period", "lu_initial", "lu_final")
  id_parts_carbon <- if (v1) "c_id" else if (unique_c_period) c("c_lu", "c_element") else c("c_period", "c_lu", "c_element")

  prob_ids <- failed_tables(
    time   = id_problem(time,   time$period_no, "period_no"),
    area   = id_problem(area,   area$trans_id,  id_parts_area),
    carbon = id_problem(carbon, carbon$c_id,    id_parts_carbon),
    landuse = if (has_landuse) id_problem(landuse, landuse$lu_id, "lu_name"),
    gain   = if (has_gain) id_problem(
      gain, gain$gain_id, c("gain_period", "lu_initial", "lu_final", if (has_gain_no) "gain_no")
    ),
    partial = if (has_partial) id_problem(
      partial, partial$partial_id,
      c("partial_period", "lu_initial", "lu_gain", "lu_final", if (has_partial_no) "partial_no")
    )
  )

  check_ids_all <- length(prob_ids) == 0L

  show_msg(
    check      = check_ids_all,
    pass_label = "Unique IDs: no duplicates or missing IDs found",
    fail_label = "Unique IDs: duplicate or missing IDs found in",
    problems   = prob_ids
  )

  if (!check_ids_all) return(out_fail)

  minislow(.minislow)

  step <- step + 1L


  ##
  ## Step 7: Cross- and intra-table matching and logical consistency ##########
  ##

  show_progress("Checking cross-table and intra_table consistency...", step * pb_factor)

  ## + Match periods ------
  ## Periods match between AD and time tables. With annual periods, a year not
  ## used in REF or MON (empty period_type) can have no loss.
  period_no_loss  <- !time$period_no %in% area$trans_period
  period_loss_opt <- time_is_annual & is.na(time$period_type)
  check_match_period_area <- all(area$trans_period %in% time$period_no) && !any(period_no_loss & !period_loss_opt)
  if (check_match_period_area && any(period_no_loss)) {
    message("-- No loss in period(s) not used in REF or MON: ", paste(time$period_no[period_no_loss], collapse = ", "), ".")
  }

  ## Periods match between CS and time tables (skip when all rows use "ALL")
  carbon_with_period <- carbon |> dplyr::filter(.data$c_period != "ALL")
  check_match_period_carbon <- if (nrow(carbon_with_period) > 0L) {
    setequal(carbon$c_period, time$period_no)
  } else {
    TRUE
  }

  ## + Match land uses ------
  ## All land uses in 'area' must be present in 'carbon'
  # lu_in_area <- sort(unique(c(area$lu_initial, area$lu_final)))
  # lu_in_carbon <- sort(unique(carbon$c_lu))
  # check_match_lu <- all(lu_in_area %in% lu_in_carbon)

  lu_in_area <- sort(unique(c(area$lu_initial_id, area$lu_final_id)))
  lu_in_carbon <- sort(unique(carbon$c_lu_id))
  check_match_lu_id <- all(lu_in_area %in% lu_in_carbon)

  ## + Match land uses with the optional landuse tab ------
  ## 'ALL' in carbon is the global carbon fraction row, not a land use
  c_lu_used <- !is.na(carbon$c_lu_id) & !stringr::str_to_upper(carbon$c_lu_id) %in% "ALL"
  check_match_landuse <- if (has_landuse) {
    all(lu_in_area %in% landuse$lu_id) && all(carbon$c_lu_id[c_lu_used] %in% landuse$lu_id)
  } else {
    TRUE
  }

  ## + Carbon fraction x dry matter ------
  ## Carbon fraction must be provided when unit is dry matter
  check_match_dm <- if (check_version == 1) {
    if (setup$c_unit == "DM") {
      all(setup$c_fraction > 0, setup$c_fraction_se >= 0)
    } else if (setup$c_unit == "C") {
      TRUE
    } else {
      FALSE
    }
  } else if (check_version == 2) {
    if ("DM" %in% unique(carbon$c_unit)) {
      all("CF" %in% carbon$c_element, carbon$c_value[carbon$c_element == "CF"] > 0, carbon$c_se[carbon$c_element == "CF"] >= 0)
    } else if ("C" %in% unique(carbon$c_unit)) {
      TRUE
    } else {
      FALSE
    }
  } else {
    FALSE
  }

  ## + Match RS with AGB ------
  ## if RS is use, there should be AGB for the same LU
  check_match_rsagb1 <- if ("RS" %in% unique(carbon$c_element)) {
    lu_rs <- carbon |> dplyr::filter(.data$c_element == "RS") |> dplyr::pull("c_plu_id") |> sort()
    lu_agb <- carbon |> dplyr::filter(.data$c_element == "AGB") |> dplyr::pull("c_plu_id") |> sort()
    length(setdiff(lu_rs, lu_agb)) == 0
  } else {
    TRUE
  }

  # ## C unit for AGB and RS should be same -- NOT USED now RS dimensionless ratio
  # check_match_rsagb2 <- if ("RS" %in% unique(carbon$c_element) & check_match_rsagb1) {
  #   lu_rsagb <- carbon |>
  #     dplyr::filter(c_element %in% c("AGB", "RS")) |>
  #     tidyr::pivot_wider(id_cols = c(c_plu_id), values_from = c_unit, names_from = c_element)
  #   all(lu_rsagb$AGB == lu_rsagb$RS)
  # } else if (!check_match_rsagb1) {
  #   FALSE
  # } else {
  #   TRUE
  # }

  # check_match_rsagb <- all(check_match_rsagb1, check_match_rsagb2)
  check_match_rsagb <- all(check_match_rsagb1)

  ## + Match degraded and intact LU ------
  ## If DG_ratio is used, dg_ext must strip degraded LU names back to intact LUs
  dg_lu_bad <- character(0)
  if (!is.na(setup$dg_ext) && "DG_ratio" %in% unique(carbon$c_element)) {
    dg_lu <- carbon |>
      dplyr::filter(.data$c_element == "DG_ratio") |>
      dplyr::pull("c_lu_id") |>
      unique()
    dg_lu_intact <- dg_lu |>
      stringr::str_remove(pattern = setup$dg_ext) |>
      stringr::str_replace("[^A-Za-z]$", "") ## Remove trailing special character if any

    ## The intact LU must exist and not be degraded itself. If dg_ext is not found in
    ## a degraded LU ID, the 'intact' LU is the degraded LU and the C stock calculation
    ## would never end.
    dg_ok     <- dg_lu_intact %in% unique(carbon$c_lu_id) & !dg_lu_intact %in% dg_lu
    dg_lu_bad <- dg_lu[!dg_ok]
    check_match_dg <- all(dg_ok)
  } else if (is.na(setup$dg_ext) && "DG_ratio" %in% unique(carbon$c_element)) {
    check_match_dg <- FALSE   # DG_ratio used but no extension provided
  } else {
    check_match_dg <- TRUE
  }




  ## + Gains and partial gains (optional) ------
  ## Periods and land uses must exist, areas and SEs must be numbers >= 0,
  ## partial_years_growth a whole number >= 1 and growth_period > 0. The first
  ## problem is located directly.
  lu_in_carbon_all <- unique(carbon$c_lu_id)
  not_in_lu <- function(x) {
    !x %in% lu_in_carbon_all | (if (has_landuse) !x %in% landuse$lu_id else FALSE)
  }
  note_lu <- paste0("no carbon stock", if (has_landuse) " or not in landuse/lu_name")

  loc_growth <- if (has_rem) in_table("setup", first_cell(
    setup, list(growth_period = !isTRUE(setup$growth_period > 0)),
    .notes = c(growth_period = "expected a number > 0 (years to reach the carbon stock of the gained land use)")
  ))

  loc_gain <- if (has_gain) first_non_null(
    loc_growth,
    in_table("gain", first_cell(
      gain,
      list(
        gain_period = !gain$gain_period %in% time$period_no,
        lu_initial  = not_in_lu(gain$lu_initial_id),
        lu_final    = not_in_lu(gain$lu_final_id),
        trans_area  = !dplyr::coalesce(gain$trans_area >= 0, FALSE),
        trans_se    = !dplyr::coalesce(gain$trans_se >= 0, FALSE)
      ),
      .notes = c(
        gain_period = "not in time/period_no",
        lu_initial  = note_lu,
        lu_final    = note_lu,
        trans_area  = "expected a number >= 0",
        trans_se    = "expected a number >= 0"
      )
    ))
  )
  check_match_gain <- is.null(loc_gain)

  loc_partial <- if (has_partial) first_non_null(
    loc_growth,
    in_table("partial", first_cell(
      partial,
      list(
        partial_period = !partial$partial_period %in% time$period_no,
        lu_initial     = not_in_lu(partial$lu_initial_id),
        lu_gain        = not_in_lu(partial$lu_gain_id),
        lu_final       = not_in_lu(partial$lu_final_id),
        partial_years_growth = !dplyr::coalesce(
          partial$partial_years_growth >= 1 & partial$partial_years_growth == round(partial$partial_years_growth), FALSE
        ),
        partial_area   = !dplyr::coalesce(partial$partial_area >= 0, FALSE),
        partial_se     = !dplyr::coalesce(partial$partial_se >= 0, FALSE)
      ),
      .notes = c(
        partial_period = "not in time/period_no",
        lu_initial     = note_lu,
        lu_gain        = note_lu,
        lu_final       = note_lu,
        partial_years_growth = "expected a whole number >= 1 (years of growth before the loss)",
        partial_area   = "expected a number >= 0",
        partial_se     = "expected a number >= 0"
      )
    ))
  )
  check_match_partial <- is.null(loc_partial)

  ## + Locate first problems ------
  ## Only computed for failed checks
  lu_cols <- if (v1) c("lu_initial_id", "lu_final_id") else c("lu_initial", "lu_final")
  c_lu_col <- if (v1) "c_lu_id" else "c_lu"

  loc_period_area <- if (!check_match_period_area) first_non_null(
    in_table("area", first_cell(area, list(trans_period = !area$trans_period %in% time$period_no))),
    in_table("time", first_cell(
      time, list(period_no = period_no_loss & !period_loss_opt),
      .notes = c(period_no = "no transitions for this period"))
    )
  )

  loc_period_carbon <- if (!check_match_period_carbon) first_non_null(
    in_table("carbon", first_cell(carbon, list(c_period = !carbon$c_period %in% time$period_no))),
    in_table("time", first_cell(
      time, list(period_no = !time$period_no %in% carbon$c_period),
      .notes = c(period_no = "no carbon stocks for this period"))
    )
  )

  loc_lu_id <- if (!check_match_lu_id) in_table("area", first_cell(
    area,
    stats::setNames(list(!area$lu_initial_id %in% lu_in_carbon, !area$lu_final_id %in% lu_in_carbon), lu_cols)
  ))

  loc_landuse <- if (!check_match_landuse) first_non_null(
    in_table("area", first_cell(
      area,
      stats::setNames(list(!area$lu_initial_id %in% landuse$lu_id, !area$lu_final_id %in% landuse$lu_id), lu_cols),
      .notes = stats::setNames(rep("not in landuse/lu_name", 2), lu_cols)
    )),
    in_table("carbon", first_cell(
      carbon,
      stats::setNames(list(c_lu_used & !carbon$c_lu_id %in% landuse$lu_id), c_lu_col),
      .notes = stats::setNames("not in landuse/lu_name", c_lu_col)
    ))
  )

  loc_dm <- if (!check_match_dm) {
    if (v1) {
      in_table("setup", first_cell(setup, list(
        c_unit        = !setup$c_unit %in% c("DM", "C"),
        c_fraction    = !isTRUE(setup$c_fraction > 0),
        c_fraction_se = !isTRUE(setup$c_fraction_se >= 0)
      )))
    } else if (!any(carbon$c_unit %in% c("DM", "C"))) {
      in_table("carbon", "first problem: col: c_unit, no row with unit DM or C")
    } else if (!"CF" %in% carbon$c_element) {
      in_table("carbon", "first problem: col: c_element, no CF row found")
    } else {
      is_cf <- carbon$c_element %in% "CF"
      in_table("carbon", first_cell(carbon, list(
        c_value = is_cf & !dplyr::coalesce(carbon$c_value > 0, FALSE),
        c_se    = is_cf & !dplyr::coalesce(carbon$c_se >= 0, FALSE)
      )))
    }
  }

  loc_rsagb <- if (!check_match_rsagb) in_table("carbon", first_cell(
    carbon,
    stats::setNames(list(
      carbon$c_element %in% "RS" & !carbon$c_plu_id %in% carbon$c_plu_id[carbon$c_element %in% "AGB"]
    ), c_lu_col),
    .notes = stats::setNames("no AGB for this land use", c_lu_col)
  ))

  loc_dg <- if (!check_match_dg) {
    if (is.na(setup$dg_ext)) {
      in_table("setup", "first problem: col: dg_ext, row: 2, value: empty, needed when DG_ratio is used")
    } else {
      in_table("carbon", first_cell(
        carbon,
        stats::setNames(list(carbon$c_element %in% "DG_ratio" & carbon$c_lu_id %in% dg_lu_bad), c_lu_col)
      ))
    }
  }

  ## + Recap ------
  with_loc <- function(.label, .loc) if (is.null(.loc)) .label else paste0(.label, " (", .loc, ")")

  match_flags  <- c(check_match_period_area, check_match_period_carbon, check_match_lu_id,
                    check_match_landuse, check_match_dm, check_match_rsagb, check_match_dg,
                    check_match_gain, check_match_partial)
  match_labels <- c(
    with_loc("trans_period does not match period_no", loc_period_area),
    with_loc("c_period does not match period_no", loc_period_carbon),
    with_loc("land use IDs present in AD/area but missing from c_stocks/carbon", loc_lu_id),
    with_loc("land uses of area or carbon missing from the optional landuse tab", loc_landuse),
    with_loc("c_unit is 'DM' but CF is missing in usr(v1)/carbon(v2)", loc_dm),
    with_loc("RS defined for land uses with no AGB values or mismatch C unit", loc_rsagb),
    with_loc(
      paste0(
        "DG_ratio used but dg_ext does not resolve to existing LU IDs",
        if (length(dg_lu_bad) > 0) paste0(" (dg_ext: '", setup$dg_ext, "', LUs: ", paste(dg_lu_bad, collapse = ", "), ")")
      ),
      loc_dg
    ),
    with_loc("area-gain does not match time, carbon or setup", loc_gain),
    with_loc("area-partial does not match time, carbon or setup", loc_partial)
  )

  check_match_all <- all(match_flags)

  show_msg(
    check      = check_match_all ,
    pass_label = "Cross-table consistency: all references match",
    fail_label = "Cross-table consistency: mismatches found",
    problems   = match_labels[!match_flags]
  )

  if (!check_match_all) return(out_fail)

  minislow(.minislow)


  ##
  ## Final progress bar update #################################################
  ##

  all_ok <- all(
    check_cols_all, check_size_all, check_dt_all, check_cats_all, check_ids_all,
    check_match_all
    )

  if (!is.null(.pb_session) && !is.null(.pb_id)) {
    shinyWidgets::updateProgressBar(
      session = .pb_session,
      id      = .pb_id,
      value   = 100,
      title   = if (all_ok) "All checks passed!" else "Some checks failed - see details.",
      status  = if (all_ok) "success" else "danger"
    )
  }

  if (all_ok) {
    message("-- All checks passed.")
  } else {
    message("-- One or more checks failed. Fix the issues above before running simulations.")
  }

  ## ADD calculated elements to data
  time$nb_years  <- time$year_end - time$year_start + 1
  #setup$ci_alpha <- 1 - setup$conf_level
  ## Rounded as the other calculations, so that it can be typed in a spreadsheet
  setup$z_score        <- .round_xl(stats::qnorm(1 - (1 - setup$conf_level) / 2), setup$digits)
  setup$conf_level_txt <- paste0(setup$conf_level * 100, "%")


  ## Partial gains: years of growth (capped at growth_period), year and period
  ## of the loss. Periods are annual. A loss after the last year is not counted.
  if (has_partial) {
    partial <- partial |>
      dplyr::mutate(
        gain_year   = time$year_start[match(.data$partial_period, time$period_no)],
        n_growth    = pmin(.data$partial_years_growth, setup$growth_period),
        loss_year   = .data$gain_year + .data$partial_years_growth,
        loss_period = time$period_no[match(.data$loss_year, time$year_start)]
      )
    if (any(is.na(partial$loss_period))) {
      message(
        "-- '", partial_sheet, "': ", sum(is.na(partial$loss_period)),
        " loss(es) after the last year of the time periods: only their growth is counted."
      )
    }
  }

  ##
  ## Return ####################################################################
  ##

  list(
    all_ok           = all_ok,
    template_version = check_version,
    ## Tab names in the input file (area: 'area' or 'area-loss'; gain, partial: NA if not used)
    sheets           = list(
      area    = area_sheet,
      gain    = if (has_gain) gain_sheet else NA_character_,
      partial = if (has_partial) partial_sheet else NA_character_
    ),
    data             = list(
      setup = setup, time = time, area = area, carbon = carbon,
      landuse = if (has_landuse) dplyr::select(landuse, "lu_name", "lu_id", "lu_order"),
      gain    = gain,
      partial = partial
      )
  )

}
