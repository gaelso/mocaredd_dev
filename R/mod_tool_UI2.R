#' Tool module UI function (v2)
#'
#' Changes from v1:
#' - div_check_progress now includes a scrollable console div and a
#'   "Show check results" button, mirroring the arenalytics data-upload pattern.
#' - div_btn_show_check removed (button absorbed into div_check_progress).
#' - card_check_msg removed from the check panel: check outcomes are now
#'   displayed in the console div rather than a separate gt table.
#'
#' @noRd
mod_tool_UI2 <- function(id, i18n, .tr){

  ns <- NS(id)


  ##
  ## UI Elements ###############################################################
  ##

  ## + Sidebar =================================================================

  ## ++ Accordion 1: load data -------------------------------------------------
  ac_load <- accordion_panel(
    title = i18n$t(.tr$ac1_title),
    icon  = bsicons::bs_icon("1-circle"),
    value = ns("ac_load"),

    ## Templates and demo datasets are in the About section
    p(i18n$t(.tr$ac1_p1)),

    div(
      p(i18n$t(.tr$ac1_p2)),
      fileInput(
        inputId = ns("load_xlsx"),
        accept  = ".xlsx",
        label   = NULL
      ) |>
        ## FAO primary button for "Browse..." (fileInput() has no button class argument)
        htmltools::tagQuery() |>
        (\(x) x$find(".btn-file")$removeClass("btn-default")$addClass("btn-primary")$allTags())()
    ),

    ## Status messages
    div(
      id    = ns("msg_no_data"),
      i18n$t(.tr$ac1_msg_nodata),
      class = "text-warning",
      style = "font-style: italic;"
    ),
    shinyjs::hidden(div(
      id    = ns("msg_data_tabs_ok"),
      i18n$t(.tr$ac1_msg_ok),
      class = "text-success",
      style = "font-style: italic;"
    )),
    shinyjs::hidden(div(
      id    = ns("msg_data_tabs_wrong"),
      i18n$t(.tr$ac1_msg_err),
      class = "text-danger",
      style = "font-style: italic;"
    )),

    ## Approach 1 uncertainty: row by row as in a spreadsheet (default), or
    ## every input counted once
    div(
      style = "margin-top: 1rem;",
      checkboxInput(inputId = ns("ari_input_once"), label = i18n$t(.tr$ac1_input_once), value = FALSE),
      div(i18n$t(.tr$ac1_input_once_help), class = "text-muted", style = "font-size: 0.8em; margin-top: -0.5rem;")
    ),

    ## Reset is enabled on upload; it asks for confirmation (server, 1.3)
    div(
      class = "d-flex flex-wrap gap-2",
      style = "margin-top: 1rem;",
      shinyjs::disabled(
        actionButton(inputId = ns("btn_run_checks"), label = i18n$t(.tr$ac1_btn), class = "btn-primary")
      ),
      shinyjs::disabled(
        actionButton(
          inputId = ns("btn_reset"),
          label   = i18n$t(.tr$ac1_btn_reset),
          icon    = icon("rotate-left"),
          class   = "btn-outline-warning"
        )
      )
    )
  )


  ## ++ Accordion 2: Run MCS ---------------------------------------------------
  ac_mcs <- accordion_panel(
    title = i18n$t(.tr$ac2_title),
    icon  = bsicons::bs_icon("2-circle"),
    value = ns("ac_mcs"),

    div(
      id    = ns("msg_no_check"),
      i18n$t(.tr$ac2_msg_nocheck),
      class = "text-warning",
      style = "font-style: italic;"
    ),
    shinyjs::hidden(div(
      id    = ns("msg_checks_ok"),
      i18n$t(.tr$ac2_msg_ok),
      class = "text-success",
      style = "font-style: italic;"
    )),
    shinyjs::hidden(div(
      id    = ns("msg_checks_wrong"),
      i18n$t(.tr$ac2_msg_err),
      class = "text-danger",
      style = "font-style: italic;"
    )),

    div(
      shinyjs::disabled(
        actionButton(inputId = ns("btn_run_mcs"), label = i18n$t(.tr$ac2_btn), class = "btn-primary")
      ),
      style = "margin-top: 1rem;"
    )
  )


  ## ++ Accordion 3: Sensitivity -----------------------------------------------
  ac_sens <- accordion_panel(
    title = i18n$t(.tr$ac3_title),
    icon  = bsicons::bs_icon("3-circle"),
    value = ns("ac_sens"),

    div(
      id    = ns("msg_sens_no_check"),
      i18n$t(.tr$ac3_msg_nocheck),
      class = "text-warning",
      style = "font-style: italic;"
    ),
    shinyjs::hidden(div(
      id    = ns("msg_sens_ready"),
      i18n$t(.tr$ac3_msg_ready),
      class = "text-success",
      style = "font-style: italic;"
    )),

    div(
      shinyjs::disabled(
        actionButton(inputId = ns("btn_run_sens"), label = i18n$t(.tr$ac3_btn), class = "btn-primary")
      ),
      style = "margin-top: 1rem;"
    )
  )


  ## + Step status bar =========================================================
  ## One box per step. The server sets its state class (step-todo, step-running,
  ## step-done, step-error) and style.css shows the matching icon and status.
  step_box <- function(step, num, label) {
    div(
      id    = ns(paste0("step_", step)),
      class = "step-box step-todo",
      span(
        class = "step-icon", `aria-hidden` = "true",
        span(class = "step-num", num),
        bsicons::bs_icon("check-lg", class = "step-tick"),
        bsicons::bs_icon("exclamation-lg", class = "step-cross"),
        span(class = "step-spin")
      ),
      div(
        class = "step-text",
        span(class = "step-label", label),
        span(class = "step-status st-todo",    i18n$t(.tr$step_todo)),
        span(class = "step-status st-running", i18n$t(.tr$step_running)),
        span(class = "step-status st-done",    i18n$t(.tr$step_done)),
        span(class = "step-status st-error",   i18n$t(.tr$step_error))
      )
    )
  }

  ## + Downloads dropdown, after the steps ====================================
  ## Items stay locked (class dl-locked, see style.css) until their data is
  ## ready: Approach 1 files after the checks, simulation files after the MCS.
  ## Not Bootstrap's 'disabled' class: Shiny removes it when the handler is bound.
  dl_item <- function(id, label) {
    tags$li(downloadLink(outputId = ns(id), label = label, class = "dropdown-item dl-locked"))
  }

  div_dl <- div(
    class = "dropdown step-dl",
    tags$button(
      type  = "button",
      class = "btn btn-primary dropdown-toggle",
      `data-bs-toggle` = "dropdown",
      `aria-expanded`  = "false",
      bsicons::bs_icon("download"), i18n$t(.tr$dl_btn)
    ),
    tags$ul(
      class = "dropdown-menu dropdown-menu-end",
      tags$li(tags$h6(class = "dropdown-header", i18n$t(.tr$dl_hdr_a1))),
      dl_item("dl_xl_a1",     i18n$t(.tr$dl_xl_a1)),
      dl_item("dl_gg",        i18n$t(.tr$dl_gg)),
      tags$li(tags$hr(class = "dropdown-divider")),
      tags$li(tags$h6(class = "dropdown-header", i18n$t(.tr$dl_hdr_mcs))),
      dl_item("dl_xl_mcs",    i18n$t(.tr$dl_xl_mcs)),
      dl_item("dl_xl_sims",   i18n$t(.tr$dl_xl_sims)),
      dl_item("dl_er_xl",     i18n$t(.tr$dl_er_xl)),
      dl_item("dl_er_png",    i18n$t(.tr$dl_er_png)),
      dl_item("dl_csv_er",    i18n$t(.tr$dl_csv_er)),
      dl_item("dl_csv_trans", i18n$t(.tr$dl_csv_trans))
    )
  )

  div_steps <- div(
    class = "step-bar", `aria-live` = "polite",
    step_box("data",  1, i18n$t(.tr$step_data)),
    step_box("check", 2, i18n$t(.tr$step_check)),
    step_box("mcs",   3, i18n$t(.tr$step_mcs)),
    step_box("sens",  4, i18n$t(.tr$tab_sens)),
    div_dl
  )


  ## + Check panel =============================================================

  ## ++ Initial message --------------------------------------------------------
  div_check_init <- div(
    id    = ns("check_init_msg"),
    bsicons::bs_icon("arrow-left"), i18n$t(.tr$check_msg_init),
    class = "text-warning",
    style = "font-style: italic;"
  )

  ## ++ Progress bar + console -------------------------------------------------
  ## Hidden on load; revealed when btn_run_checks is clicked.
  ## The console div receives one <br>-terminated line per message() emitted
  ## by fct_checkinput() via shinyjs::html(..., add = TRUE).
  ## The "Show check results" button is enabled by the server once all checks
  ## have completed; clicking it hides this div and reveals the results below.
  div_check_progress <- shinyjs::hidden(div(
    id = ns("check_progress"),

    h4(i18n$t(.tr$check_progress_title)),

    shinyWidgets::progressBar(
      id          = ns("prog_allchecks"),
      value       = 0,
      title       = i18n$t(.tr$check_progress_start),
      display_pct = TRUE
    ),

    br(),

    ## Scrollable console output
    div(id = ns("check_console"), class = "app-console"),

    br(),

    shinyjs::disabled(
      actionButton(inputId = ns("btn_show_checks"), label = i18n$t(.tr$check_btn_show), class = "btn-primary")
    )
  ))


  ## ++ Check panel ------------------------------------------------------------

  ## Value boxes
  vb_time <- value_box(
    title    = i18n$t(.tr$vb_time_title),
    value    = htmlOutput(ns("vb_nb_time")),
    showcase = bsicons::bs_icon("calendar3", size = "40px"),
    theme    = "primary",
    textOutput(ns("vb_nb_ref")),
    textOutput(ns("vb_nb_mon"))
  )

  vb_ad <- value_box(
    title    = i18n$t(.tr$vb_ad_title),
    value    = htmlOutput(ns("vb_nb_trans")),
    showcase = bsicons::bs_icon("pin-map", size = "40px"),
    theme    = "secondary",
    textOutput(ns("vb_nb_lu")),
    textOutput(ns("vb_nb_redd")),
    textOutput(ns("vb_nb_gain"))
  )

  vb_cs <- value_box(
    title    = i18n$t(.tr$vb_cs_title),
    value    = htmlOutput(ns("vb_nb_pools")),
    showcase = bsicons::bs_icon("arrow-repeat", size = "48px"),
    theme    = "warning",
    textOutput(ns("vb_c_pools")),
    textOutput(ns("vb_dg_method"))
  )

  ## Check cards
  ## Table and graph capped at 800px: with many periods, the table scrolls
  card_result_table <- card(
    full_screen = TRUE,
    max_height  = "800px",
    card_header(i18n$t(.tr$check_card_table)),
    gt::gt_output(ns("check_result_table"))
  )

  card_arithmetic_gg <- card(
    full_screen = TRUE,
    max_height  = "800px",
    card_header(i18n$t(.tr$check_card_gg)),
    plotOutput(ns("check_arithmetic_gg"), height = "500px")
  )

  ## Contributions per year and source: shown only with gains (toggled in the server)
  card_contrib <- shinyjs::hidden(div(
    id = ns("check_contrib_card"),
    card(
      full_screen = TRUE,
      card_header(i18n$t(.tr$check_card_contrib)),
      plotOutput(ns("check_contrib_gg"), height = "450px"),
      gt::gt_output(ns("check_contrib_table"))
    ),
    br()
  ))

  card_lumatrix <- card(
    full_screen = TRUE,
    card_header(i18n$t(.tr$check_card_lumatrix)),
    layout_column_wrap(
      width = "200px", fixed_width = TRUE,
      uiOutput(outputId = ns("check_select_period_UI")),
      div(
        verbatimTextOutput(outputId = ns("check_show_period_type")),
        style = "margin-top: 29px;"
      ),
      div(
        checkboxInput(inputId = ns("check_lum_full"), label = i18n$t(.tr$check_lum_full), value = FALSE),
        style = "margin-top: 29px;"
      )
    ),
    ## Area and emission matrices side by side when they fit, else stacked (style.css)
    div(
      class = "lum-pair",
      div(class = "lum-item", gt::gt_output(ns("check_lumatrix"))),
      div(class = "lum-item", gt::gt_output(ns("check_lumatrix_emi")))
    )
  )

  ## Check panel layout: 4 rows
  ##  1. value boxes
  ##  2. result table and arithmetic figure (50% width each)
  ##  3. contributions per year and source (only with gains)
  ##  4. land use change matrix
  div_check_panel <- shinyjs::hidden(div(
    id = ns("check_panel"),
    layout_column_wrap(
      fill = FALSE,
      vb_time, vb_ad, vb_cs
    ),
    br(),
    layout_column_wrap(
      width = 1/2, fill = FALSE,
      card_result_table,
      card_arithmetic_gg
    ),
    br(),
    card_contrib,
    card_lumatrix
  ))


  ## + Results panel ===========================================================

  div_res_init <- div(
    id    = ns("res_init"),
    bsicons::bs_icon("gear"), i18n$t(.tr$res_msg_init),
    class = "text-warning",
    style = "font-style: italic;"
  )

  div_res_progress <- shinyjs::hidden(div(
    id = ns("res_progress"),
    shinyWidgets::progressBar(
      id          = ns("prog_res"),
      value       = 0,
      title       = i18n$t(.tr$res_progress_title),
      display_pct = TRUE
    )
  ))

  div_res_show <- shinyjs::hidden(div(
    id = ns("res_show"),
    actionButton(inputId = ns("btn_show_res"), label = i18n$t(.tr$res_btn_show), class = "btn-primary")
  ))

  ## ++ Res cards --------------------------------------------------------------
  ## Downloads are in the dropdown after the step bar. Cards are capped at
  ## 800px: long tables scroll inside the card instead of stretching the row.
  card_res_fp <- card(
    full_screen = TRUE,
    max_height  = "800px",
    card_header(i18n$t(.tr$res_card_er_fp)),
    gt::gt_output(ns("res_ER_fp"))
  )

  card_res_gg <- card(
    full_screen = TRUE,
    max_height  = "800px",
    card_header(i18n$t(.tr$res_card_er_hist)),
    uiOutput(outputId = ns("res_select_ER_hist_UI")),
    plotOutput(ns("res_ER_hist"))
  )

  card_redd_fp <- card(
    full_screen = TRUE,
    max_height  = "800px",
    card_header(i18n$t(.tr$res_card_redd_fp)),
    gt::gt_output(ns("res_redd_fp"))
  )

  card_redd_hist <- card(
    full_screen = TRUE,
    max_height  = "800px",
    card_header(i18n$t(.tr$res_card_redd_hist)),
    uiOutput(outputId = ns("res_select_redd_hist_UI")),
    uiOutput(outputId = ns("res_select_period_hist_UI")),
    plotOutput(ns("res_redd_hist"))
  )

  div_res_cards <- shinyjs::hidden(div(
    id = ns("res_cards"),
    layout_columns(col_widths = c(8, 4), card_res_fp, card_res_gg),
    layout_columns(col_widths = c(8, 4), card_redd_fp, card_redd_hist)
  ))


  ## + Sensitivity panel =======================================================
  div_sens_init <- div(
    id    = ns("sens_init"),
    bsicons::bs_icon("gear"), i18n$t(.tr$sens_msg_init),
    class = "text-warning",
    style = "font-style: italic;"
  )

  ## ++ Sens cards -------------------------------------------------------------
  card_sens_var <- card(
    full_screen = TRUE,
    card_header(i18n$t(.tr$sens_card_var)),
    p(
      i18n$t(.tr$sens_card_var_txt),
      class = "text-muted small"
    ),
    plotOutput(ns("sens_var_gg"))
  )

  card_sens_tornado <- card(
    full_screen = TRUE,
    card_header(i18n$t(.tr$sens_card_ad)),
    p(
      i18n$t(.tr$sens_card_ad_txt),
      class = "text-muted small"
    ),
    layout_column_wrap(
      width = "200px", fixed_width = TRUE,
      selectInput(inputId = ns("sens_select_output"), label = i18n$t(.tr$sens_select_output), choices = NULL),
      numericInput(inputId = ns("sens_top_n"), label = i18n$t(.tr$sens_top_n), value = 20, min = 5, max = 200, step = 5)
    ),
    plotOutput(ns("sens_tornado_gg"), height = "auto")
  )

  card_sens_dl <- card(
    card_header(i18n$t(.tr$sens_card_dl)),
    card_body(
      fillable = FALSE,
      downloadButton(
        outputId = ns("dl_sens_var"),
        label    = i18n$t(.tr$sens_dl_var),
        class    = "btn-primary btn-sm form-group"
      ),
      downloadButton(
        outputId = ns("dl_sens_ad"),
        label    = i18n$t(.tr$sens_dl_ad),
        class    = "btn-primary btn-sm form-group"
      )
    )
  )

  ## ++ Transition details (from the simulations) ------------------------------
  ## Capped at 800px: one row per transition, the table scrolls inside the card
  card_sens_trans <- card(
    full_screen = TRUE,
    max_height  = "800px",
    card_header(i18n$t(.tr$sens_card_trans)),
    div(
      id    = ns("sens_trans_init"),
      i18n$t(.tr$sens_trans_init),
      class = "text-warning",
      style = "font-style: italic;"
    ),
    gt::gt_output(ns("sens_trans_fp"))
  )

  ## ++ Simulations of one transition: time period, initial and final land use --
  card_sens_trans_hist <- card(
    full_screen = TRUE,
    card_header(i18n$t(.tr$sens_card_trans_hist)),
    div(
      id    = ns("sens_trans_hist_init"),
      i18n$t(.tr$sens_trans_init),
      class = "text-warning",
      style = "font-style: italic;"
    ),
    layout_column_wrap(
      width = "180px", fill = FALSE,
      selectInput(inputId = ns("sens_trans_period"), label = i18n$t(.tr$res_select_time), choices = NULL),
      selectInput(inputId = ns("sens_trans_lu_i"), label = i18n$t(.tr$check_lum_initial), choices = NULL),
      selectInput(inputId = ns("sens_trans_lu_f"), label = i18n$t(.tr$check_lum_final), choices = NULL)
    ),
    plotOutput(ns("sens_trans_hist"))
  )

  div_sens_cards <- shinyjs::hidden(div(
    id = ns("sens_cards"),
    card_sens_dl,
    layout_columns(col_widths = c(5, 7), card_sens_var, card_sens_tornado),
    layout_columns(col_widths = c(8, 4), card_sens_trans, card_sens_trans_hist)
  ))


  ##
  ## Layout ####################################################################
  ##

  tagList(

    div_steps,

    navset_card_tab(
      id = ns("tool_tabs"),

      sidebar = sidebar(
        width = "300px",
        accordion(
          open     = TRUE,
          multiple = TRUE,
          ac_load, ac_mcs, ac_sens
        )
      ),

      nav_spacer(),

      ## + Check panel =========================================================
      nav_panel(
        title = i18n$t(.tr$tab_check),
        value = "check_tab",
        icon  = icon("circle-check"),
        div_check_init,
        div_check_progress, ## progress bar + console + show-results button
        div_check_panel
      ),

      ## + Results panel =======================================================
      nav_panel(
        title = i18n$t(.tr$tab_res),
        value = "res_tab",
        icon  = icon("chart-simple"),
        div_res_init,
        div_res_progress,
        div_res_show,
        div_res_cards
      ),

      ## + Sensitivity panel ===================================================
      nav_panel(
        title = i18n$t(.tr$tab_sens),
        value = "sensi_tab",
        icon  = icon("magnifying-glass"),
        div_sens_init,
        div_sens_cards
      )

    ) ## END navset_card_tab()

  ) ## END tagList

} ## END module UI function
