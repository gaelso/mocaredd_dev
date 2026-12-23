#' Tool module server function (v2)
#'
#' Changes from v1:
#' - btn_run_checks now calls fct_checkinput() with withCallingHandlers() so
#'   every message() emitted by the function is appended line-by-line to the
#'   console div in the Check panel (shinyjs::html, add = TRUE).
#' - Data is read inside fct_checkinput(); the server stores the returned
#'   tables into rv$inputs (same names as v1 for downstream compatibility).
#' - The "Show check results" button (btn_show_checks) is enabled after checks
#'   complete regardless of outcome, so the user can always inspect the log.
#'   Results panel (value boxes + arithmetic mean) is only shown when all_ok.
#' - rv$checks$all_ok replaces rv$checks$check_data$all_ok throughout.
#' - Removed: old observe(rv$checks$all_done), check_msg gt render (replaced
#'   by the console), and all redundant req()+if() guard pairs in vb outputs.
#'
#' Text built here goes through i18n$t(.tr$key): inside render functions it
#' follows the language selector; in observers it uses the language at run time.
#'
#' @importFrom rlang .data
#'
#' @noRd
mod_tool_server2 <- function(id, rv, i18n, .tr) {

  moduleServer(id, function(input, output, session) {

    ns <- session$ns

    ## !!! FOR TESTING ONLY
    ## To run test on core elements, see tests/running-core-functions
    ## !!!

    ## Step status bar: set one step's state class (todo, running, done, error).
    ## shinyjs messages are sent right away, so "running" shows during a process.
    set_step <- function(step, state) {
      shinyjs::removeClass(paste0("step_", step), "step-todo step-running step-done step-error")
      shinyjs::addClass(paste0("step_", step), paste0("step-", state))
    }

    ##
    ## 1. SIDEBAR - LOAD & CHECK ###############################################
    ##

    ## 1.1 Upload file =========================================================
    observeEvent(input$load_xlsx, {

      rv$inputs$xlsx_path    <- input$load_xlsx$datapath
      ## v2 losses can be in 'area' or 'area-loss' (when gains are in 'area-gain')
      tabs_found <- readxl::excel_sheets(input$load_xlsx$datapath)
      if (any(c("area-loss", "area_loss") %in% tabs_found)) tabs_found <- c(tabs_found, "area")
      rv$inputs$xlsx_tabs_ok <- all(
        c("user_inputs", "time_periods", "AD_lu_transitions", "c_stocks") %in% tabs_found |
        c("setup", "time", "area", "carbon") %in% tabs_found
      )

      shinyjs::hide("msg_no_data")
      shinyjs::toggle("msg_data_tabs_ok",    condition =  rv$inputs$xlsx_tabs_ok)
      shinyjs::toggle("msg_data_tabs_wrong", condition = !rv$inputs$xlsx_tabs_ok)
      shinyjs::toggleState("btn_run_checks", condition =  rv$inputs$xlsx_tabs_ok)
      shinyjs::enable("btn_reset")

      ## New data: reset checks, simulations and sensitivity, and their panels
      rv$checks$all_ok  <- NULL
      rv$checks$ari_res <- NULL
      rv$mcs            <- NULL
      rv$sens           <- NULL

      shinyjs::show("check_init_msg")
      shinyjs::hide("check_progress")
      shinyjs::hide("check_panel")
      shinyjs::show("res_init")
      shinyjs::hide("res_progress")
      shinyjs::hide("res_show")
      shinyjs::hide("res_cards")
      shinyjs::show("sens_init")
      shinyjs::hide("sens_cards")

      shinyjs::show("msg_no_check")
      shinyjs::hide("msg_checks_ok")
      shinyjs::hide("msg_checks_wrong")
      shinyjs::disable("btn_run_mcs")
      shinyjs::show("msg_sens_no_check")
      shinyjs::hide("msg_sens_ready")
      shinyjs::disable("btn_run_sens")

      set_step("data", if (rv$inputs$xlsx_tabs_ok) "done" else "error")
      purrr::walk(c("check", "mcs", "sens"), set_step, state = "todo")

    })

    ## 1.1.1 Approach 1 method =================================================
    ## Row by row (default) or every input counted once. After the checks, the
    ## arithmetic means are calculated again, and the comparison with the
    ## simulations is updated.
    observeEvent(input$ari_input_once, ignoreInit = TRUE, {
      req(rv$checks$all_ok, rv$checked)

      rv$checks$ari_res <- fct_arithmetic_mean2(
        .checked_data = rv$checked, .input_once = isTRUE(input$ari_input_once)
      )

      if (!is.null(rv$mcs$res_ER3)) {
        ## No-binding hack for R CMD check
        period_type <- E <- E_ari <- E_U_ari <- E_U <- E_cilower <- E_ciupper <- NULL

        rv$mcs$res_ER3 <- rv$mcs$res_ER3 |>
          dplyr::select(-dplyr::any_of(c("E_ari", "E_U_ari", "E_se", "E_lower", "E_upper"))) |>
          dplyr::left_join(rv$checks$ari_res$ER, by = "period_type", suffix = c("", "_ari")) |>
          dplyr::select("period_type", "E_ari", dplyr::everything())

        rv$mcs$fp_ER <- fct_forestplot(
          .data       = rv$mcs$res_ER3,
          .id         = period_type,
          .value      = E,
          .value_ari  = E_ari,
          .uperc_ari  = E_U_ari,
          .uperc      = E_U,
          .cilower    = E_cilower,
          .ciupper    = E_ciupper,
          .id_colname = i18n$t(.tr$res_fp_time),
          .conflevel  = rv$inputs$setup$conf_level_txt
        )
      }
    })

    ## 1.2 Run checks ==========================================================
    observeEvent(input$btn_run_checks, {

      ## Navigate to check tab
      session$sendCustomMessage("activate-tab", list(id = ns("tool_tabs"), value = "check_tab"))

      ## 1.2.1 Reset UI ------
      ## Reset UI: show progress div, hide everything else in check panel
      shinyjs::hide("check_init_msg")
      shinyjs::show("check_progress")
      shinyjs::hide("check_panel")

      ## Clear the console and reset the progress bar
      shinyjs::html("check_console", "")
      shinyjs::disable("btn_show_checks")
      shinyWidgets::updateProgressBar(
        session = session,
        id      = "prog_allchecks",
        value   = 0,
        title   = i18n$t(.tr$check_progress_start),
        status  = "primary"
      )

      ## Reset the check results only: simulations and sensitivity are reset on
      ## new data (1.1), not when checks are run again on the same file
      rv$checks$all_ok  <- NULL
      rv$checks$ari_res <- NULL
      set_step("check", "running")

      ## 1.2.2 Check and read tables ------
      ## Run fct_checkinput(): each message() call is appended to the console
      ## div as it fires; errors are appended with an ERROR prefix.
      check_result <- withCallingHandlers(
        fct_checkinput(
          .path       = rv$inputs$xlsx_path,
          .pb_session = session,
          .pb_id      = ns("prog_allchecks"),
          .pb_max     = 80,
          .minislow   = 0.2
        ),
        message = function(m) {
          shinyjs::html(
            id   = "check_console",
            html = paste0(conditionMessage(m), "<br>"),
            add  = TRUE
          )
          invokeRestart("muffleMessage")
        }
      )

      rv$checks$all_ok <- isTRUE(check_result$all_ok)
      rv$checked <- check_result       # full fct_checkinput() output (incl. template_version)
      ## Tables, for value boxes and period/ER aggregation; keep the uploaded file
      ## info so checks can run again on the same file
      rv$inputs  <- c(
        check_result$data,
        list(xlsx_path = rv$inputs$xlsx_path, xlsx_tabs_ok = rv$inputs$xlsx_tabs_ok)
      )

      set_step("check", if (rv$checks$all_ok) "done" else "error")

      ## 1.2.3 Make calc chain and calc arithmetic mean ------
      if (rv$checks$all_ok) {

        ## Enable show check only if all checks passed
        shinyjs::enable("btn_show_checks")

        ## Add period length from input time
        rv$inputs$time <- rv$inputs$time |>
          dplyr::mutate(nb_years = .data$year_end - .data$year_start + 1)

        ## Derived settings used by MCS functions
        rv$inputs$setup$ci_alpha       <- 1 - rv$inputs$setup$conf_level
        rv$inputs$setup$conf_level_txt <- paste0(rv$inputs$setup$conf_level * 100, "%")

        ## 1.2.3.1 Build calculation chain -----
        ## Compute arithmetic mean emission reductions
        rv$checks$ari_res <- fct_arithmetic_mean2(
          .checked_data = rv$checked, .input_once = isTRUE(input$ari_input_once)
        )

        ## Update sidebar MCS accordion
        shinyjs::hide("msg_no_check")
        shinyjs::show("msg_checks_ok")
        shinyjs::hide("msg_checks_wrong")
        shinyjs::enable("btn_run_mcs")

        ## Update sidebar sensitivity accordion
        shinyjs::hide("msg_sens_no_check")
        shinyjs::show("msg_sens_ready")
        shinyjs::enable("btn_run_sens")

      } else {

        shinyjs::hide("msg_no_check")
        shinyjs::hide("msg_checks_ok")
        shinyjs::show("msg_checks_wrong")
        shinyjs::disable("btn_run_mcs")

        shinyjs::show("msg_sens_no_check")
        shinyjs::hide("msg_sens_ready")
        shinyjs::disable("btn_run_sens")

      }

    }) ## END observeEvent btn_run_checks


    ## 1.3 Show check results ==================================================
    ## Hide progress div; reveal value boxes + arithmetic mean only when all_ok.
    observeEvent(input$btn_show_checks, {
      shinyjs::hide("check_progress")

      if (isTRUE(rv$checks$all_ok)) {
        shinyjs::show("check_panel")
      }
    })

    ## 1.4 Reset the app =======================================================
    ## Button enabled on upload (1.1). Asks for confirmation, then brings the
    ## tool back to its launch state.

    ## 1.4.1 Confirmation popup ------
    observeEvent(input$btn_reset, {
      showModal(modalDialog(
        title     = i18n$t(.tr$reset_title),
        p(i18n$t(.tr$reset_body)),
        easyClose = TRUE,
        footer    = tagList(
          modalButton(i18n$t(.tr$reset_cancel)),
          actionButton(inputId = ns("btn_reset_confirm"), label = i18n$t(.tr$reset_confirm), class = "btn-warning")
        )
      ))
    })

    ## 1.4.2 Reset on confirmation ------
    observeEvent(input$btn_reset_confirm, {

      removeModal()

      ## + Server state: empty every rv item, except the light/dark mode ----
      ## Nested reactiveValues (checks, inputs...) are emptied key by key, other
      ## items (mcs, sens...) are removed, as before any upload.
      purrr::walk(setdiff(names(rv), "ui"), function(nm) {
        item <- rv[[nm]]
        if (is.reactivevalues(item)) {
          purrr::walk(names(item), function(key) item[[key]] <- NULL)
        } else {
          rv[[nm]] <- NULL
        }
      })

      ## + Inputs: file name in the browse box, matrix and sensitivity options ----
      ## shinyjs::reset() clears the browse box; input$load_xlsx keeps the old
      ## value on the server, but a new upload still triggers 1.1.
      purrr::walk(c("load_xlsx", "check_lum_full", "sens_top_n"), shinyjs::reset)
      updateSelectInput(session, "sens_select_output", choices = character(0))

      ## + Sidebar: messages and buttons ----
      shinyjs::show("msg_no_data")
      purrr::walk(c("msg_data_tabs_ok", "msg_data_tabs_wrong"), shinyjs::hide)
      purrr::walk(c("btn_run_checks", "btn_reset"), shinyjs::disable)

      shinyjs::show("msg_no_check")
      shinyjs::hide("msg_checks_ok")
      shinyjs::hide("msg_checks_wrong")
      shinyjs::disable("btn_run_mcs")
      shinyjs::show("msg_sens_no_check")
      shinyjs::hide("msg_sens_ready")
      shinyjs::disable("btn_run_sens")

      ## + Panels: back to their start messages, console emptied ----
      purrr::walk(c("check_init_msg", "res_init", "sens_init"), shinyjs::show)
      purrr::walk(
        c("check_progress", "check_panel", "res_progress", "res_show", "res_cards", "sens_cards"),
        shinyjs::hide
      )
      shinyjs::html("check_console", "")
      shinyjs::disable("btn_show_checks")

      ## + Step bar and first tab ----
      purrr::walk(c("data", "check", "mcs", "sens"), set_step, state = "todo")
      session$sendCustomMessage("activate-tab", list(id = ns("tool_tabs"), value = "check_tab"))

    })


    ##
    ## 2. CHECK PANEL OUTPUTS ##################################################
    ##

    ## 2.1 Value boxes =========================================================

    ## + Time periods ----------------------------------------------------------
    output$vb_nb_time <- renderUI({
      req(rv$checks$all_ok)
      HTML(paste0(nrow(rv$inputs$time), "&nbsp;", i18n$t(.tr$vb_time_value)))
    })

    output$vb_nb_ref <- renderText({
      req(rv$checks$all_ok)
      time_sub <- rv$inputs$time |>
        dplyr::filter(stringr::str_detect(.data$period_type, "REF"))
      paste0(nrow(time_sub), " ", i18n$t(.tr$vb_time_ref))
    })

    output$vb_nb_mon <- renderText({
      req(rv$checks$all_ok)
      time_sub <- rv$inputs$time |>
        dplyr::filter(stringr::str_detect(.data$period_type, "M"))
      paste0(nrow(time_sub), " ", i18n$t(.tr$vb_time_mon))
    })

    ## + Activity data ---------------------------------------------------------
    output$vb_nb_trans <- renderUI({
      req(rv$checks$all_ok)
      HTML(paste0(nrow(rv$inputs$area), "&nbsp;", i18n$t(.tr$vb_ad_value)))
    })

    output$vb_nb_lu <- renderText({
      req(rv$checks$all_ok)
      nb_lu <- length(unique(c(rv$inputs$area$lu_initial_id, rv$inputs$area$lu_final_id)))
      paste0(nb_lu, " ", i18n$t(.tr$vb_ad_lu))
    })

    output$vb_nb_redd <- renderText({
      req(rv$checks$all_ok)
      nb_redd <- unique(rv$inputs$area$redd_activity)
      paste0(length(nb_redd), " ", i18n$t(.tr$vb_ad_redd), " ", paste(nb_redd, collapse = ", "))
    })

    ## Areas of gain and of partial gain (empty without these tabs)
    output$vb_nb_gain <- renderText({
      req(rv$checks$all_ok)
      n_gain    <- nrow(rv$checked$data$gain)
      n_partial <- nrow(rv$checked$data$partial)
      paste(c(
        if (!is.null(n_gain))    paste0(n_gain, " ", i18n$t(.tr$vb_ad_gain)),
        if (!is.null(n_partial)) paste0(n_partial, " ", i18n$t(.tr$vb_ad_partial))
      ), collapse = ", ")
    })

    ## + Carbon stock ----------------------------------------------------------
    output$vb_nb_pools <- renderUI({
      req(rv$checks$all_ok)
      pools      <- unique(rv$inputs$carbon$c_element)
      real_pools <- pools[pools %in% c("AGB", "BGB", "DW", "LI", "SOC")]
      n_pools    <- length(real_pools)
      if ("RS"  %in% pools) n_pools <- n_pools + 1
      if (length(pools) == 1 && pools == "ALL") n_pools <- 1
      HTML(paste0(n_pools, "&nbsp;", i18n$t(.tr$vb_cs_value)))
    })

    output$vb_c_pools <- renderText({
      req(rv$checks$all_ok)
      pools      <- unique(rv$inputs$carbon$c_element)
      real_pools <- pools[pools %in% c("AGB", "BGB", "DW", "LI", "SOC")]
      if ("RS" %in% pools) real_pools <- c(real_pools, "BGB via R:S")
      if (length(pools) == 1 && pools == "ALL") real_pools <- "Ctotal"
      paste(real_pools, collapse = ", ")
    })

    output$vb_dg_method <- renderText({
      req(rv$checks$all_ok)
      if ("DG_ratio" %in% unique(rv$inputs$carbon$c_element)) {
        paste0(i18n$t(.tr$vb_cs_dg_ratio), " ", rv$inputs$setup$dg_pool)
      } else {
        i18n$t(.tr$vb_cs_dg_diff)
      }
    })


    ## 2.2 Arithmetic mean result table ========================================
    output$check_result_table <- gt::render_gt({
      req(rv$checks$all_ok, rv$checks$ari_res)

      ## Group and row labels of fct_arithmetic_mean2() are the en values of the
      ## keys. Row labels start with a key followed by a period type, e.g.
      ## "Reduction MON1": the key part is translated. Keys with brackets come
      ## first ("Removal increase (REMV)" before "Removals"...).
      grp_keys  <- c("check_tbl_grp_period", "check_tbl_grp_rem", "check_tbl_grp_levels",
                     "check_tbl_grp_rlevels", "check_tbl_grp_net", "check_tbl_grp_err")
      item_keys <- c("check_tbl_ref", "check_tbl_remv", "check_tbl_errtot", "check_tbl_rem",
                     "check_tbl_net", "check_tbl_emi", "check_tbl_red")
      tr_item <- function(x) {
        for (k in item_keys) {
          en <- .tr[[k]]
          is_k <- startsWith(x, paste0(en, " ")) | x == en
          x[is_k] <- paste0(i18n$t(en), substring(x[is_k], nchar(en) + 1))
        }
        x[x == .tr$check_tbl_noperiod] <- i18n$t(.tr$check_tbl_noperiod)
        x
      }
      has_rem <- !is.null(rv$checks$ari_res$removals)
      ## Column PL (losses of partial gains) only with partial gains
      e_cols  <- intersect(c("DF", "DG", "PL", "total"), names(rv$checks$ari_res$emissions_table))

      rv$checks$ari_res$emissions_table |>
        dplyr::mutate(
          grp  = purrr::map_chr(.data$grp, function(g) {
            k <- grp_keys[purrr::map_lgl(grp_keys, \(k) identical(.tr[[k]], g))]
            if (length(k) == 1) i18n$t(.tr[[k]]) else g
          }),
          item = tr_item(.data$item)
        ) |>
        gt::gt(rowname_col = "item", groupname_col = "grp") |>
        gt::tab_spanner(label = i18n$t(.tr$check_tbl_spanner), columns = dplyr::all_of(e_cols)) |>
        gt::cols_label(
          years = i18n$t(.tr$check_tbl_years), DF = i18n$t(.tr$check_tbl_df), DG = i18n$t(.tr$check_tbl_dg),
          total = i18n$t(.tr$check_tbl_total), U_pct = "U (%)"
        ) |>
        (\(tb) if ("PL" %in% e_cols) gt::cols_label(tb, PL = i18n$t(.tr$check_tbl_pl)) else tb)() |>
        gt::fmt_number(columns = dplyr::all_of(e_cols), decimals = 0, use_seps = TRUE) |>
        gt::fmt_number(columns = "U_pct", decimals = 1, pattern = "{x}%") |>
        gt::sub_missing(columns = gt::everything(), missing_text = "") |>
        gt::cols_align(align = "right", columns = dplyr::all_of(c(e_cols, "U_pct"))) |>
        (\(tb) if (has_rem) gt::tab_source_note(tb, i18n$t(.tr$check_tbl_rem_note)) else tb)()
    })

    ## 2.2 Arithmetic mean plot ================================================
    output$check_arithmetic_gg <- renderPlot({
      req(rv$checks$all_ok, rv$checks$ari_res)
      rv$checks$ari_res$gg_emissions
    })

    ## 2.2.1 Contributions per year and source (only with gains) ===============
    ## Emissions of losses and of losses of partial gains, removals of gains
    ## and of partial gains. The card is hidden without gains.
    observe({
      shinyjs::toggle("check_contrib_card", condition = !is.null(rv$checks$ari_res$contributions))
    })

    output$check_contrib_gg <- renderPlot({
      req(rv$checks$all_ok, rv$checks$ari_res$gg_contributions)
      rv$checks$ari_res$gg_contributions
    })

    output$check_contrib_table <- gt::render_gt({
      req(rv$checks$all_ok, rv$checks$ari_res$contributions)

      ## Sources are REDD+ activities and labels of the input, except these
      src_keys <- c("Partial loss" = "check_tbl_pl", "Partial gain" = "check_tbl_pg", "Gain" = "check_tbl_gain")
      tr_src <- function(x) {
        purrr::map_chr(x, \(v) if (v %in% names(src_keys)) i18n$t(.tr[[src_keys[[v]]]]) else v)
      }
      contrib <- rv$checks$ari_res$contributions
      net_row <- contrib |>
        dplyr::summarise(
          value = sum(dplyr::if_else(.data$flow == "Removals", -.data$value, .data$value)),
          .by = "year"
        ) |>
        dplyr::mutate(flow = i18n$t(.tr$check_tbl_net), source = i18n$t(.tr$check_tbl_total))

      contrib |>
        dplyr::mutate(
          flow   = dplyr::if_else(.data$flow == "Removals", i18n$t(.tr$check_tbl_rem), i18n$t(.tr$check_tbl_emi)),
          source = tr_src(.data$source)
        ) |>
        dplyr::select("year", "flow", "source", "value") |>
        dplyr::bind_rows(net_row) |>
        dplyr::arrange(.data$year) |>
        tidyr::pivot_wider(names_from = "year", values_from = "value", values_fill = 0) |>
        gt::gt(rowname_col = "source", groupname_col = "flow") |>
        gt::fmt_number(columns = gt::everything(), decimals = 0, use_seps = TRUE) |>
        gt::cols_align(align = "right", columns = gt::everything())
    })


    ## 2.3 LU change matrix ====================================================
    output$check_select_period_UI <- renderUI({
      req(rv$inputs$time)
      selectInput(
        inputId  = ns("check_select_period"),
        label    = i18n$t(.tr$check_select_period),
        choices  = rv$inputs$time$period_no,
        selected = if (isTRUE(isolate(input$check_select_period) %in% rv$inputs$time$period_no)) isolate(input$check_select_period)
      )
    })

    output$check_show_period_type <- renderText({
      req(input$check_select_period, rv$inputs$time)
      rv$inputs$time |>
        dplyr::filter(.data$period_no == input$check_select_period) |>
        dplyr::pull("period_type")
    })

    ## + Land uses and their order ----
    ## Order of the optional 'landuse' tab, else alphabetical. Labels: lu_name of
    ## the landuse tab, else the labels of 'area' (IDs if there are no labels).
    lum_lu <- reactive({
      req(rv$checks$all_ok, rv$inputs$area)
      area <- rv$inputs$area

      if (!is.null(rv$inputs$landuse)) {
        rv$inputs$landuse |>
          dplyr::transmute(lu_id = .data$lu_id, lu_label = .data$lu_name)
      } else {
        lab_i <- if ("lu_initial" %in% names(area)) area$lu_initial else area$lu_initial_id
        lab_f <- if ("lu_final"   %in% names(area)) area$lu_final   else area$lu_final_id
        dplyr::tibble(
          lu_id    = c(area$lu_initial_id, area$lu_final_id),
          lu_label = c(lab_i, lab_f)
        ) |>
          dplyr::filter(!duplicated(.data$lu_id)) |>
          ## v1 labels can be shared by several land use IDs: show IDs then
          dplyr::mutate(lu_label = if (anyDuplicated(.data$lu_label) > 0) .data$lu_id else .data$lu_label) |>
          dplyr::arrange(.data$lu_label)
      }
    })

    ## + Area (ha) and emission (tCO2e/yr) matrices ----
    ## Same matrix for both values. Full matrix: all land uses, empty cells where
    ## there is no change; else only the land uses of the period, 0 when no change.
    lum_spec <- list(
      list(output = "check_lumatrix",     value = "trans_area", stub = .tr$check_lum_area),
      list(output = "check_lumatrix_emi", value = "E_year",     stub = .tr$check_tbl_spanner)
    )

    purrr::walk(lum_spec, function(spec) {
      output[[spec$output]] <- gt::render_gt({
        req(rv$checks$all_ok, rv$checks$ari_res, input$check_select_period, lum_lu())

        lu_tbl  <- lum_lu()
        is_full <- isTRUE(input$check_lum_full)
        sel_per <- rv$inputs$time |> dplyr::filter(.data$period_no == input$check_select_period)

        lum <- rv$inputs$area |>
          dplyr::filter(.data$trans_period == input$check_select_period) |>
          dplyr::select("trans_id", "lu_initial_id", "lu_final_id", "trans_area") |>
          dplyr::left_join(
            dplyr::select(rv$checks$ari_res$emissions_trans, "trans_id", "E_year"),
            by = "trans_id"
          ) |>
          dplyr::mutate(
            value      = round(.data[[spec$value]], 0),
            lu_initial = factor(lu_tbl$lu_label[match(.data$lu_initial_id, lu_tbl$lu_id)], levels = lu_tbl$lu_label),
            lu_final   = factor(lu_tbl$lu_label[match(.data$lu_final_id,   lu_tbl$lu_id)], levels = lu_tbl$lu_label)
          )

        ## Full matrix: all land use pairs (factor levels), else only the land uses present
        lum <- if (is_full) {
          tidyr::expand_grid(
            lu_initial = factor(lu_tbl$lu_label, levels = lu_tbl$lu_label),
            lu_final   = factor(lu_tbl$lu_label, levels = lu_tbl$lu_label)
          ) |>
            dplyr::left_join(dplyr::select(lum, "lu_initial", "lu_final", "value"), by = c("lu_initial", "lu_final"))
        } else {
          droplevels(lum)
        }

        lum |>
          tidyr::pivot_wider(
            id_cols     = "lu_initial",
            names_from  = "lu_final",
            values_from = "value",
            values_fill = if (is_full) NULL else 0,
            names_sort  = TRUE
          ) |>
          dplyr::arrange(.data$lu_initial) |>
          dplyr::mutate(lu_initial = as.character(.data$lu_initial)) |>
          gt::gt(rowname_col = "lu_initial") |>
          gt::tab_stubhead(label = i18n$t(spec$stub)) |>
          gt::tab_row_group(
            label = gt::md(paste0("**", i18n$t(.tr$check_lum_initial), " ", sel_per$year_start, "**")),
            rows  = gt::everything()
          ) |>
          gt::tab_spanner(
            label   = gt::md(paste0("**", i18n$t(.tr$check_lum_final), " ", sel_per$year_end, "**")),
            columns = gt::everything()
          ) |>
          gt::fmt_number(columns = gt::everything(), decimals = 0, use_seps = TRUE) |>
          gt::sub_missing(columns = gt::everything(), missing_text = "") |>
          ## Small font: matrices can have many land uses
          gt::tab_options(table.font.size = gt::px(10))
      })
    })


    ##
    ## 3. SIDEBAR - RUN MCS ####################################################
    ##

    observeEvent(input$btn_run_mcs, {

      session$sendCustomMessage("plausible", list(event = "run_mcs"))
      session$sendCustomMessage("activate-tab", list(id = ns("tool_tabs"), value = "res_tab"))

      shinyjs::hide("res_init")
      shinyjs::show("res_progress")
      shinyjs::hide("res_show")
      shinyjs::hide("res_cards")

      rv$mcs$all_done <- NULL
      set_step("mcs", "running")

      ## Set seed ---------------------------------------------------------------
      shinyWidgets::updateProgressBar(
        session = session, id = "prog_res", value = 0,
        title = i18n$t(.tr$res_prog_seed), status = "primary"
      )

      if (!is.na(rv$inputs$setup$ran_seed)) {
        set.seed(rv$inputs$setup$ran_seed)
      } else {
        rv$inputs$setup$app_ran_seed <- sample(1:100, 1)
        set.seed(rv$inputs$setup$app_ran_seed)
      }

      Sys.sleep(0.1)

      ## LU transition level simulations ----------------------------------------
      shinyWidgets::updateProgressBar(
        session = session, id = "prog_res", value = 10,
        title = i18n$t(.tr$res_prog_trans), status = "primary"
      )

      rv$mcs$sim_trans <- fct_combine_mcs_E(.checked_data = rv$checked)

      Sys.sleep(0.1)

      ## Aggregate simulations --------------------------------------------------
      shinyWidgets::updateProgressBar(
        session = session, id = "prog_res", value = 40,
        title = i18n$t(.tr$res_prog_er), status = "primary"
      )

      rv$mcs$sim_redd <- rv$mcs$sim_trans |>
        dplyr::group_by(.data$sim_no, .data$time_period, .data$redd_activity) |>
        dplyr::summarise(E_year = sum(.data$E_year), E = sum(.data$E), .groups = "drop") |>
        dplyr::mutate(redd_id = paste0(.data$time_period, " - ", .data$redd_activity))

      rv$mcs$sim_REF <- rv$mcs$sim_trans |>
        fct_combine_mcs_P(.period_type = "REF")

      rv$mcs$sim_MON <- rv$mcs$sim_trans |>
        fct_combine_mcs_P(.period_type = "MON")

      rv$mcs$sim_ER <- fct_combine_mcs_ER(
        .sim_ref   = rv$mcs$sim_REF,
        .sim_mon   = rv$mcs$sim_MON,
        .ad_annual = rv$inputs$setup$ad_annual
      )

      ## Removals from gains (optional, annual time periods only) ---------------
      ## Same carbon stock simulations as the emissions
      rv$mcs$sim_gain <- NULL
      rv$mcs$sim_RM   <- NULL
      rv$mcs$sim_REMV <- NULL
      rv$mcs$sim_NET  <- NULL
      if (!is.null(rv$checked$data$gain) || !is.null(rv$checked$data$partial)) {
        shinyWidgets::updateProgressBar(
          session = session, id = "prog_res", value = 50,
          title = i18n$t(.tr$res_prog_rem), status = "primary"
        )
        rv$mcs$sim_gain <- fct_combine_mcs_R(
          .checked_data = rv$checked,
          .sims_C       = attr(rv$mcs$sim_trans, "sims_C"),
          .sims_AP      = attr(rv$mcs$sim_trans, "sims_AP")
        )
        sim_rem <- fct_combine_mcs_REMV(
          .sim_gain = rv$mcs$sim_gain,
          .sim_ER   = rv$mcs$sim_ER,
          .time     = rv$checked$data$time
        )
        rv$mcs$sim_RM   <- sim_rem$sim_RM
        rv$mcs$sim_REMV <- sim_rem$sim_REMV
        rv$mcs$sim_NET  <- sim_rem$sim_NET
      }

      Sys.sleep(0.1)

      ## Stats from simulations -------------------------------------------------
      shinyWidgets::updateProgressBar(
        session = session, id = "prog_res", value = 60,
        title = i18n$t(.tr$res_prog_stats), status = "primary"
      )

      rv$mcs$res_trans <- fct_calc_res(
        .data     = rv$mcs$sim_trans,
        .id       = .data$trans_id,
        .sim      = .data$E_year,
        .ci_alpha = rv$inputs$setup$ci_alpha
      )

      rv$mcs$res_redd <- fct_calc_res(
        .data     = rv$mcs$sim_redd,
        .id       = .data$redd_id,
        .sim      = .data$E_year,
        .ci_alpha = rv$inputs$setup$ci_alpha
      )

      rv$mcs$res_REF <- fct_calc_res(
        .data     = rv$mcs$sim_REF,
        .id       = .data$period_type,
        .sim      = .data$E,
        .ci_alpha = rv$inputs$setup$ci_alpha
      )

      rv$mcs$res_MON <- fct_calc_res(
        .data     = rv$mcs$sim_MON,
        .id       = .data$period_type,
        .sim      = .data$E,
        .ci_alpha = rv$inputs$setup$ci_alpha
      )

      rv$mcs$res_MON2 <- rv$mcs$res_MON |>
        dplyr::mutate(period_type = paste0("E-", .data$period_type))

      rv$mcs$res_ER <- fct_calc_res(
        .data     = rv$mcs$sim_ER,
        .id       = .data$period_type,
        .sim      = .data$ER_sim,
        .ci_alpha = rv$inputs$setup$ci_alpha
      )

      rv$mcs$res_ER2 <- rv$mcs$res_ER |>
        dplyr::mutate(period_type = paste0("ER-", .data$period_type))

      ## Removals: levels (RM-), increase in removals (REMV-), net emissions
      ## (NET-) and total (ERR-)
      if (!is.null(rv$mcs$sim_REMV)) {
        ## REF first, then MON periods (fct_calc_res() sorts them)
        rv$mcs$res_RM <- fct_calc_res(
          .data = rv$mcs$sim_RM, .id = .data$period_type, .sim = .data$RM,
          .ci_alpha = rv$inputs$setup$ci_alpha
        ) |>
          dplyr::arrange(match(.data$period_type, unique(rv$mcs$sim_RM$period_type)))
        rv$mcs$res_REMV <- fct_calc_res(
          .data = rv$mcs$sim_REMV, .id = .data$period_type, .sim = .data$REMV_sim,
          .ci_alpha = rv$inputs$setup$ci_alpha
        )
        rv$mcs$res_ERR <- fct_calc_res(
          .data = rv$mcs$sim_REMV, .id = .data$period_type, .sim = .data$ERR_sim,
          .ci_alpha = rv$inputs$setup$ci_alpha
        )
        rv$mcs$res_NET <- fct_calc_res(
          .data = rv$mcs$sim_NET, .id = .data$period_type, .sim = .data$NET,
          .ci_alpha = rv$inputs$setup$ci_alpha
        ) |>
          dplyr::arrange(match(.data$period_type, unique(rv$mcs$sim_NET$period_type)))
        res_rem <- dplyr::bind_rows(
          dplyr::mutate(rv$mcs$res_RM,   period_type = paste0("RM-",   .data$period_type)),
          dplyr::mutate(rv$mcs$res_REMV, period_type = paste0("REMV-", .data$period_type)),
          dplyr::mutate(rv$mcs$res_NET,  period_type = paste0("NET-",  .data$period_type)),
          dplyr::mutate(rv$mcs$res_ERR,  period_type = paste0("ERR-",  .data$period_type))
        )
      } else {
        rv$mcs$res_RM <- rv$mcs$res_REMV <- rv$mcs$res_NET <- rv$mcs$res_ERR <- NULL
        res_rem <- NULL
      }

      rv$mcs$res_ER3 <- rv$mcs$res_REF |>
        dplyr::bind_rows(rv$mcs$res_MON2) |>
        dplyr::bind_rows(rv$mcs$res_ER2) |>
        dplyr::bind_rows(res_rem) |>
        dplyr::left_join(rv$checks$ari_res$ER, by = "period_type", suffix = c("", "_ari")) |>
        dplyr::select("period_type", "E_ari", dplyr::everything())

      Sys.sleep(0.1)

      ## Forest plots -----------------------------------------------------------
      shinyWidgets::updateProgressBar(
        session = session, id = "prog_res", value = 80,
        title = i18n$t(.tr$res_prog_out), status = "primary"
      )

      ## No-binding hack for R CMD check
      trans_id <- redd_id <- period_type <- NULL
      E <- E_ari <- E_U_ari <- E_U <- E_cilower <- E_ciupper <- NULL
      E_year <- ER_sim <- RM <- REMV_sim <- ERR_sim <- NET <- NULL

      rv$mcs$fp_trans <- fct_forestplot(
        .data      = rv$mcs$res_trans,
        .id        = trans_id,
        .value     = E,
        .uperc     = E_U,
        .cilower   = E_cilower,
        .ciupper   = E_ciupper,
        .id_colname = i18n$t(.tr$res_fp_trans),
        .conflevel = rv$inputs$setup$conf_level_txt
      )

      rv$mcs$fp_redd <- fct_forestplot(
        .data      = rv$mcs$res_redd,
        .id        = redd_id,
        .value     = E,
        .uperc     = E_U,
        .cilower   = E_cilower,
        .ciupper   = E_ciupper,
        .id_colname = i18n$t(.tr$res_fp_redd),
        .conflevel = rv$inputs$setup$conf_level_txt
      )

      rv$mcs$fp_ER <- fct_forestplot(
        .data       = rv$mcs$res_ER3,
        .id         = period_type,
        .value      = E,
        .value_ari  = E_ari,
        .uperc_ari  = E_U_ari,
        .uperc      = E_U,
        .cilower    = E_cilower,
        .ciupper    = E_ciupper,
        .id_colname = i18n$t(.tr$res_fp_time),
        .conflevel  = rv$inputs$setup$conf_level_txt
      )

      ## Finalise ---------------------------------------------------------------
      shinyWidgets::updateProgressBar(
        session = session, id = "prog_res", value = 100,
        title = i18n$t(.tr$res_prog_done), status = "success"
      )

      rv$mcs$all_done <- TRUE
      set_step("mcs", "done")

    }) ## END observeEvent btn_run_mcs


    ##
    ## 4. RESULTS PANEL OUTPUTS ################################################
    ##

    ## 4.1 Show results after MCS completes ====================================
    observe({
      req(rv$mcs$all_done)
      shinyjs::show("res_show")
    })

    observeEvent(input$btn_show_res, {
      shinyjs::hide("res_progress")
      shinyjs::hide("res_show")
      shinyjs::show("res_cards")
    })


    ## 4.2 Downloads ===========================================================
    ## All downloads are in the dropdown after the step bar (UI).

    ## + Lock items until their data is ready ----
    observe({
      a1_ready  <- isTRUE(rv$checks$all_ok) && !is.null(rv$checks$ari_res)
      mcs_ready <- a1_ready && isTRUE(rv$mcs$all_done)
      purrr::walk(
        c("dl_xl_a1", "dl_gg"),
        function(id) shinyjs::toggleClass(id, "dl-locked", condition = !a1_ready)
      )
      purrr::walk(
        c("dl_xl_mcs", "dl_xl_sims", "dl_er_xl", "dl_er_png", "dl_csv_er", "dl_csv_trans"),
        function(id) shinyjs::toggleClass(id, "dl-locked", condition = !mcs_ready)
      )
    })

    ## + Excel workbooks with live formulas ----
    ## openxlsx2 needs a .xlsx path: write to a temp file, then copy. Approach 1
    ## only, with Calc MCS (simulation statistics as values) or with the Sims tab.
    xl_spec <- list(
      list(output = "dl_xl_a1",   file = "mocaredd - Approach 1 calculations.xlsx",           with_mcs = FALSE, sims = FALSE),
      list(output = "dl_xl_mcs",  file = "mocaredd - Approach 1 and MCS results.xlsx",         with_mcs = TRUE,  sims = FALSE),
      list(output = "dl_xl_sims", file = "mocaredd - Approach 1, MCS results and simulations.xlsx", with_mcs = TRUE, sims = TRUE)
    )

    purrr::walk(xl_spec, function(spec) {
      output[[spec$output]] <- downloadHandler(
        filename = function() { spec$file },
        content  = function(file) {
          req(rv$checks$all_ok, rv$checked)
          if (spec$with_mcs) req(rv$mcs$all_done)

          notif <- showNotification(i18n$t(.tr$dl_wait), duration = NULL, type = "message")
          on.exit(removeNotification(notif), add = TRUE)

          tmp <- tempfile(fileext = ".xlsx")
          on.exit(unlink(tmp), add = TRUE)
          fct_make_XL(
            .checked_data = rv$checked,
            .mcs          = if (spec$with_mcs) rv$mcs,
            .path_in      = rv$inputs$xlsx_path,
            .path_out     = tmp,
            .sims_sheet   = spec$sims,
            .withMCS      = spec$with_mcs
          )
          file.copy(tmp, file, overwrite = TRUE)
        }
      )
    })

    ## + Approach 1 graph ----
    output$dl_gg <- downloadHandler(
      filename = function() { "mocaredd - Approach 1 - emissions and emission reductions.png" },
      content  = function(file) {
        req(rv$checks$ari_res)
        ggplot2::ggsave(file, rv$checks$ari_res$gg_emissions, device = "png", width = 11, height = 7, dpi = 200, bg = "white")
      }
    )

    ## + Emission reductions table ----
    ## Exported texts are in English (the translation is done in the browser)
    output$dl_er_xl <- downloadHandler(
      filename = function() { "mocaredd - emission reductions table.xlsx" },
      content  = function(file) {
        req(rv$mcs$res_ER3)

        ## No-binding hack for R CMD check
        period_type <- E <- E_ari <- E_U_ari <- E_U <- E_cilower <- E_ciupper <- NULL

        tmp <- tempfile(fileext = ".xlsx")
        on.exit(unlink(tmp), add = TRUE)
        fct_forestplot_XL(
          .data       = rv$mcs$res_ER3,
          .id         = period_type,
          .value_ari  = E_ari,
          .uperc_ari  = E_U_ari,
          .value      = E,
          .uperc      = E_U,
          .cilower    = E_cilower,
          .ciupper    = E_ciupper,
          .id_colname = .tr$res_fp_time,
          .conflevel  = rv$inputs$setup$conf_level_txt,
          .title      = .tr$res_card_er_fp,
          .path_out   = tmp
        )
        file.copy(tmp, file, overwrite = TRUE)
      }
    )

    output$dl_er_png <- downloadHandler(
      filename = function() { "mocaredd - emission reductions table.png" },
      content  = function(file) {
        req(rv$mcs$res_ER3)

        ## No-binding hack for R CMD check
        period_type <- E <- E_ari <- E_U_ari <- E_U <- E_cilower <- E_ciupper <- NULL

        gg <- fct_forestplot_gg(
          .data       = rv$mcs$res_ER3,
          .id         = period_type,
          .value_ari  = E_ari,
          .uperc_ari  = E_U_ari,
          .value      = E,
          .uperc      = E_U,
          .cilower    = E_cilower,
          .ciupper    = E_ciupper,
          .id_colname = .tr$res_fp_time,
          .conflevel  = rv$inputs$setup$conf_level_txt,
          .title      = .tr$res_card_er_fp
        )
        ggplot2::ggsave(
          file, gg, device = "png", width = 12, height = 1.2 + 0.4 * nrow(rv$mcs$res_ER3),
          dpi = 200, bg = "white"
        )
      }
    )

    ## + Simulations as CSV ----
    output$dl_csv_er <- downloadHandler(
      filename = function() { "mocaredd - simulations at ER level.csv" },
      content  = function(file) {
        req(rv$mcs$sim_ER)
        utils::write.csv(rv$mcs$sim_ER, file, row.names = FALSE)
      }
    )

    output$dl_csv_trans <- downloadHandler(
      filename = function() { "mocaredd - BIGFILE - simulations at land use transition level.csv" },
      content  = function(file) {
        req(rv$mcs$sim_trans)
        utils::write.csv(rv$mcs$sim_trans, file, row.names = FALSE)
      }
    )


    ## 4.3 Forest plots ========================================================
    output$res_redd_fp <- gt::render_gt({
      req(rv$mcs$fp_redd)
      rv$mcs$fp_redd
    })

    output$res_ER_fp <- gt::render_gt({
      req(rv$mcs$fp_ER)
      rv$mcs$fp_ER
    })


    ## 4.4 Histograms ==========================================================

    output$res_select_ER_hist_UI <- renderUI({
      req(rv$mcs$res_ER3)
      selectInput(
        inputId  = ns("res_select_ER_hist"),
        label    = i18n$t(.tr$res_select_period),
        choices  = rv$mcs$res_ER3$period_type,
        selected = if (isTRUE(isolate(input$res_select_ER_hist) %in% rv$mcs$res_ER3$period_type)) isolate(input$res_select_ER_hist)
      )
    })

    output$res_ER_hist <- renderPlot({
      req(input$res_select_ER_hist, rv$mcs$res_ER3)

      if (input$res_select_ER_hist == "REF") {
        sims       <- rv$mcs$sim_REF
        res        <- rv$mcs$res_REF
        value      <- rlang::quo(E)
        value_type <- "E"
      } else if (stringr::str_detect(input$res_select_ER_hist, "E-")) {
        input_short <- stringr::str_remove(input$res_select_ER_hist, "E-")
        sims        <- rv$mcs$sim_MON |> dplyr::filter(.data$period_type == input_short)
        res         <- rv$mcs$res_MON |> dplyr::filter(.data$period_type == input_short)
        value       <- rlang::quo(E)
        value_type  <- "E"
      } else if (stringr::str_detect(input$res_select_ER_hist, "^ER-")) {
        input_short <- stringr::str_remove(input$res_select_ER_hist, "^ER-")
        sims        <- rv$mcs$sim_ER |> dplyr::filter(.data$period_type == input_short)
        res         <- rv$mcs$res_ER |> dplyr::filter(.data$period_type == input_short)
        value       <- rlang::quo(ER_sim)
        value_type  <- "ER"
      } else if (stringr::str_detect(input$res_select_ER_hist, "^RM-")) {
        input_short <- stringr::str_remove(input$res_select_ER_hist, "^RM-")
        sims        <- rv$mcs$sim_RM |> dplyr::filter(.data$period_type == input_short)
        res         <- rv$mcs$res_RM |> dplyr::filter(.data$period_type == input_short)
        value       <- rlang::quo(RM)
        value_type  <- "R"
      } else if (stringr::str_detect(input$res_select_ER_hist, "^REMV-")) {
        input_short <- stringr::str_remove(input$res_select_ER_hist, "^REMV-")
        sims        <- rv$mcs$sim_REMV |> dplyr::filter(.data$period_type == input_short)
        res         <- rv$mcs$res_REMV |> dplyr::filter(.data$period_type == input_short)
        value       <- rlang::quo(REMV_sim)
        value_type  <- "REMV"
      } else if (stringr::str_detect(input$res_select_ER_hist, "^NET-")) {
        input_short <- stringr::str_remove(input$res_select_ER_hist, "^NET-")
        sims        <- rv$mcs$sim_NET |> dplyr::filter(.data$period_type == input_short)
        res         <- rv$mcs$res_NET |> dplyr::filter(.data$period_type == input_short)
        value       <- rlang::quo(NET)
        value_type  <- "NET"
      } else if (stringr::str_detect(input$res_select_ER_hist, "^ERR-")) {
        input_short <- stringr::str_remove(input$res_select_ER_hist, "^ERR-")
        sims        <- rv$mcs$sim_REMV |> dplyr::filter(.data$period_type == input_short)
        res         <- rv$mcs$res_ERR |> dplyr::filter(.data$period_type == input_short)
        value       <- rlang::quo(ERR_sim)
        value_type  <- "ERR"
      }

      fct_histogram(
        .data       = sims,
        .res        = res,
        .id         = period_type,
        .value      = !!value,
        .value_type = value_type
      )
    })

    output$res_select_redd_hist_UI <- renderUI({
      req(rv$mcs$sim_redd)
      selectInput(
        inputId  = ns("res_select_redd_hist"),
        label    = i18n$t(.tr$res_select_redd),
        choices  = unique(rv$mcs$sim_redd$redd_activity),
        selected = if (isTRUE(isolate(input$res_select_redd_hist) %in% rv$mcs$sim_redd$redd_activity)) isolate(input$res_select_redd_hist)
      )
    })

    output$res_select_period_hist_UI <- renderUI({
      req(rv$mcs$sim_redd)
      selectInput(
        inputId  = ns("res_select_period_hist"),
        label    = i18n$t(.tr$res_select_time),
        choices  = sort(unique(rv$mcs$sim_redd$time_period)),
        selected = if (isTRUE(isolate(input$res_select_period_hist) %in% rv$mcs$sim_redd$time_period)) isolate(input$res_select_period_hist)
      )
    })

    output$res_redd_hist <- renderPlot({
      req(input$res_select_redd_hist, input$res_select_period_hist, rv$mcs$res_redd)

      sel_redd_id <- paste0(input$res_select_period_hist, " - ", input$res_select_redd_hist)
      sims        <- rv$mcs$sim_redd |> dplyr::filter(.data$redd_id == sel_redd_id)
      res         <- rv$mcs$res_redd |> dplyr::filter(.data$redd_id == sel_redd_id)

      fct_histogram(
        .data       = sims,
        .res        = res,
        .id         = redd_id,
        .value      = !!rlang::quo(E_year),
        .value_type = "E"
      )
    })


    ##
    ## 5. SENSITIVITY ##########################################################
    ##

    ## 5.1 Run delta method ====================================================
    observeEvent(input$btn_run_sens, {

      session$sendCustomMessage("activate-tab", list(id = ns("tool_tabs"), value = "sensi_tab"))
      set_step("sens", "running")

      rv$sens <- tryCatch(
        fct_sensitivity2(.checked_data = rv$checked),
        error = function(e) {
          showNotification(paste(i18n$t(.tr$sens_error), conditionMessage(e)), type = "error", duration = NULL)
          NULL
        }
      )
      if (is.null(rv$sens)) {
        shinyjs::show("sens_init")
        shinyjs::hide("sens_cards")
        set_step("sens", "error")
      }
      req(rv$sens)

      ## Default result: first emission reduction, else first output
      outs <- rv$sens$outputs$output
      sel  <- c(grep("^ER-", outs, value = TRUE), outs)[1]
      updateSelectInput(session, "sens_select_output", choices = outs, selected = sel)

      shinyjs::hide("sens_init")
      shinyjs::show("sens_cards")
      set_step("sens", "done")

    })

    ## 5.2 Variance shares =====================================================
    output$sens_var_gg <- renderPlot({
      req(rv$sens)
      rv$sens$gg_variance
    })

    ## 5.3 AD tornado ==========================================================
    ## Height follows the number of bars shown
    sens_tornado_height <- function() {
      if (is.null(rv$sens) || !isTruthy(input$sens_select_output)) return(400)
      n_out <- sum(rv$sens$ad_tornado$output == input$sens_select_output)
      n     <- min(dplyr::coalesce(input$sens_top_n, 20), n_out)
      150 + 28 * n
    }

    output$sens_tornado_gg <- renderPlot({
      req(rv$sens, input$sens_select_output, input$sens_top_n)
      fct_tornado(
        .ad_tornado = rv$sens$ad_tornado,
        .output     = input$sens_select_output,
        .top_n      = input$sens_top_n
      )
    }, height = sens_tornado_height)

    ## 5.4 Downloads ===========================================================
    output$dl_sens_var <- downloadHandler(
      filename = function() { "mocaredd - sensitivity - variance shares.csv" },
      content  = function(file) { utils::write.csv(rv$sens$variance, file, row.names = FALSE) }
    )

    output$dl_sens_ad <- downloadHandler(
      filename = function() { "mocaredd - sensitivity - activity data sources.csv" },
      content  = function(file) { utils::write.csv(rv$sens$ad_tornado, file, row.names = FALSE) }
    )

    ## 5.5 Transition details (from the simulations) ===========================
    observe({
      shinyjs::toggle("sens_trans_init", condition = is.null(rv$mcs$fp_trans))
    })

    output$sens_trans_fp <- gt::render_gt({
      req(rv$mcs$fp_trans)
      rv$mcs$fp_trans
    })

    ## 5.6 Simulations of one land use transition ==============================
    ## Selectors in cascade: time period, then the initial land uses of the
    ## period, then the final land uses of the period and initial land use.
    ## They are emptied when the simulations are reset.
    sens_trans_ids <- reactive({
      if (is.null(rv$mcs$sim_trans)) return(NULL)
      rv$mcs$sim_trans |>
        dplyr::distinct(.data$time_period, .data$lu_initial_id, .data$lu_final_id) |>
        dplyr::mutate(time_period = as.character(.data$time_period))
    })

    observe({
      ids <- sens_trans_ids()
      shinyjs::toggle("sens_trans_hist_init", condition = is.null(ids))
      choices <- if (is.null(ids)) character(0) else unique(ids$time_period)
      current <- isolate(input$sens_trans_period)
      updateSelectInput(
        session, "sens_trans_period", choices = choices,
        selected = if (isTRUE(current %in% choices)) current
      )
    })

    observe({
      ids <- sens_trans_ids()
      choices <- if (is.null(ids) || !isTruthy(input$sens_trans_period)) {
        character(0)
      } else {
        ids |>
          dplyr::filter(.data$time_period == input$sens_trans_period) |>
          dplyr::pull("lu_initial_id") |>
          unique()
      }
      current <- isolate(input$sens_trans_lu_i)
      updateSelectInput(
        session, "sens_trans_lu_i", choices = choices,
        selected = if (isTRUE(current %in% choices)) current
      )
    })

    observe({
      ids <- sens_trans_ids()
      choices <- if (is.null(ids) || !isTruthy(input$sens_trans_period) || !isTruthy(input$sens_trans_lu_i)) {
        character(0)
      } else {
        ids |>
          dplyr::filter(
            .data$time_period == input$sens_trans_period,
            .data$lu_initial_id == input$sens_trans_lu_i
          ) |>
          dplyr::pull("lu_final_id") |>
          unique()
      }
      current <- isolate(input$sens_trans_lu_f)
      updateSelectInput(
        session, "sens_trans_lu_f", choices = choices,
        selected = if (isTRUE(current %in% choices)) current
      )
    })

    ## Histogram of the transition selected. Rows with the same time period
    ## and land uses (e.g. a loss and losses of partial gains) are summed per
    ## simulation, so the figure is the emissions of the whole transition.
    output$sens_trans_hist <- renderPlot({
      req(rv$mcs$sim_trans, input$sens_trans_period, input$sens_trans_lu_i, input$sens_trans_lu_f)

      sims <- rv$mcs$sim_trans |>
        dplyr::filter(
          as.character(.data$time_period) == input$sens_trans_period,
          .data$lu_initial_id == input$sens_trans_lu_i,
          .data$lu_final_id == input$sens_trans_lu_f
        ) |>
        dplyr::summarise(E_year = sum(.data$E_year), .by = "sim_no") |>
        dplyr::mutate(
          trans_id = paste(input$sens_trans_period, input$sens_trans_lu_i, input$sens_trans_lu_f, sep = "*")
        )
      req(nrow(sims) > 0)

      res <- fct_calc_res(
        .data     = sims,
        .id       = .data$trans_id,
        .sim      = .data$E_year,
        .ci_alpha = rv$inputs$setup$ci_alpha
      )

      ## The selectors and the card title name the transition and the unit
      fct_histogram(
        .data       = sims,
        .res        = res,
        .id         = trans_id,
        .value      = !!rlang::quo(E_year),
        .value_type = "E"
      )[[1]] +
        ggplot2::labs(subtitle = NULL)
    })

  }) ## END moduleServer

}
