## Removals from gains and partial gains: run the whole calculation chain outside
## Shiny, the same way mod_tool_server2.R does, and save numbers, tables and figures.
##
## Run from the project root:
##   Rscript tests/running-removals.R [path/to/workbook.xlsx]
##
## Outputs go to tests/workbooks/removals/ (gitignored: may hold country data).
##
## If the 'area-gain' tab has no areas yet (empty trans_area / trans_se), a
## temporary copy is made with PLACEHOLDER areas (2000 ha, SE 2000 ha per gain)
## so that the chain can run. These numbers are NOT results.

pkgload::load_all(".", quiet = TRUE)

##
## 0. Input and output ########################################################
##

args <- commandArgs(trailingOnly = TRUE)
path <- if (length(args) > 0) args[1] else "data-raw/KEN_frl2026_14Dec_mc2.xlsx"
dir_out <- "tests/workbooks/removals"
dir.create(dir_out, recursive = TRUE, showWarnings = FALSE)

## + Placeholder gain areas if empty ----
gain_tab <- intersect(c("area-gain", "area_gain"), readxl::excel_sheets(path))[1]
is_placeholder <- FALSE
if (!is.na(gain_tab)) {
  g <- readxl::read_xlsx(path, sheet = gain_tab, na = "NA")
  if (all(is.na(g$trans_area))) {
    is_placeholder <- TRUE
    message("!! '", gain_tab, "' has no areas: PLACEHOLDER areas (2000 ha, SE 2000) in a temp copy.")
    wb <- suppressWarnings(openxlsx2::wb_load(path)) |>
      openxlsx2::wb_add_data(
        sheet = gain_tab, x = data.frame(a = rep(2000, nrow(g)), s = rep(2000, nrow(g))),
        start_col = match("trans_area", names(g)), start_row = 2, col_names = FALSE
      )
    path <- tempfile(fileext = ".xlsx")
    openxlsx2::wb_save(wb, path)
  }
}


##
## 1. Checks and Approach 1 ####################################################
##

checked <- fct_checkinput(.path = path)
stopifnot(checked$all_ok)
setup <- checked$data$setup
setup$ci_alpha <- 1 - setup$conf_level

## Default: uncertainty row by row, as in a spreadsheet
ari_res <- fct_arithmetic_mean2(.checked_data = checked)

message("\n== Approach 1: levels, ER, removals")
print(ari_res$ER, n = Inf)

## Option: every input counted once (closer to the simulations)
ari_once <- fct_arithmetic_mean2(.checked_data = checked, .input_once = TRUE)
u_methods <- data.frame(
  period_type = ari_res$ER$period_type, value = ari_res$ER$E,
  U_row_by_row = ari_res$ER$E_U, U_input_once = ari_once$ER$E_U
)
message("\n== Approach 1 U%: row by row (default) and every input counted once")
print(u_methods, row.names = FALSE)
utils::write.csv(u_methods, file.path(dir_out, "1-A1-uncertainty-methods.csv"), row.names = FALSE)

growth <- fct_gain_growth(checked)
utils::write.csv(growth, file.path(dir_out, "1-gain-growth-per-year-transition.csv"), row.names = FALSE)
utils::write.csv(ari_res$removals, file.path(dir_out, "1-A1-removals-per-year.csv"), row.names = FALSE)
utils::write.csv(ari_res$removals_trans, file.path(dir_out, "1-A1-removals-per-year-transition.csv"), row.names = FALSE)
utils::write.csv(ari_res$emissions_table, file.path(dir_out, "1-A1-insight-table.csv"), row.names = FALSE)
utils::write.csv(ari_res$contributions, file.path(dir_out, "1-A1-contributions-per-year-source.csv"), row.names = FALSE)

## Insight table as in the app (English labels)
gt_a1 <- ari_res$emissions_table |>
  gt::gt(rowname_col = "item", groupname_col = "grp") |>
  gt::fmt_number(columns = dplyr::any_of(c("DF", "DG", "PL", "total")), decimals = 0, use_seps = TRUE) |>
  gt::fmt_number(columns = "U_pct", decimals = 1, pattern = "{x}%") |>
  gt::sub_missing(columns = gt::everything(), missing_text = "")
gt::gtsave(gt_a1, file.path(dir_out, "1-A1-insight-table.html"))

ggplot2::ggsave(
  file.path(dir_out, "1-A1-figure.png"), ari_res$gg_emissions,
  width = 11, height = if (is.null(ari_res$removals)) 7 else 9, dpi = 120, bg = "white"
)

## Emissions and removals per year and source (only with gains)
if (!is.null(ari_res$gg_contributions)) {
  ggplot2::ggsave(
    file.path(dir_out, "1-A1-figure-contributions.png"), ari_res$gg_contributions,
    width = 11, height = 6, dpi = 120, bg = "white"
  )
}


##
## 2. Simulations (as btn_run_mcs) #############################################
##

if (!is.na(setup$ran_seed)) set.seed(setup$ran_seed) else set.seed(1)

t0 <- Sys.time()
mcs <- list()
mcs$sim_trans <- fct_combine_mcs_E(.checked_data = checked)
mcs$sim_REF   <- fct_combine_mcs_P(mcs$sim_trans, .period_type = "REF")
mcs$sim_MON   <- fct_combine_mcs_P(mcs$sim_trans, .period_type = "MON")
mcs$sim_ER    <- fct_combine_mcs_ER(mcs$sim_REF, mcs$sim_MON, setup$ad_annual)

if (!is.null(checked$data$gain) || !is.null(checked$data$partial)) {
  mcs$sim_gain <- fct_combine_mcs_R(
    .checked_data = checked,
    .sims_C = attr(mcs$sim_trans, "sims_C"), .sims_AP = attr(mcs$sim_trans, "sims_AP")
  )
  sim_rem      <- fct_combine_mcs_REMV(.sim_gain = mcs$sim_gain, .sim_ER = mcs$sim_ER, .time = checked$data$time)
  mcs$sim_RM   <- sim_rem$sim_RM
  mcs$sim_REMV <- sim_rem$sim_REMV
  mcs$sim_NET  <- sim_rem$sim_NET
}
message("\nSimulations: ", round(difftime(Sys.time(), t0, units = "secs"), 1), " s")

## + Results: median, CI, U% ----
res_REF <- fct_calc_res(mcs$sim_REF, period_type, E, setup$ci_alpha)
res_MON <- fct_calc_res(mcs$sim_MON, period_type, E, setup$ci_alpha)
res_ER  <- fct_calc_res(mcs$sim_ER,  period_type, ER_sim, setup$ci_alpha)

res_rem <- NULL
if (!is.null(mcs$sim_REMV)) {
  ## REF first, then MON periods (fct_calc_res() sorts them)
  res_RM   <- fct_calc_res(mcs$sim_RM,   period_type, RM,       setup$ci_alpha) |>
    dplyr::arrange(match(.data$period_type, unique(mcs$sim_RM$period_type)))
  res_REMV <- fct_calc_res(mcs$sim_REMV, period_type, REMV_sim, setup$ci_alpha)
  res_ERR  <- fct_calc_res(mcs$sim_REMV, period_type, ERR_sim,  setup$ci_alpha)
  res_NET  <- fct_calc_res(mcs$sim_NET,  period_type, NET,      setup$ci_alpha) |>
    dplyr::arrange(match(.data$period_type, unique(mcs$sim_NET$period_type)))
  res_rem  <- dplyr::bind_rows(
    dplyr::mutate(res_RM,   period_type = paste0("RM-",   .data$period_type)),
    dplyr::mutate(res_REMV, period_type = paste0("REMV-", .data$period_type)),
    dplyr::mutate(res_NET,  period_type = paste0("NET-",  .data$period_type)),
    dplyr::mutate(res_ERR,  period_type = paste0("ERR-",  .data$period_type))
  )
}

res_ER3 <- res_REF |>
  dplyr::bind_rows(dplyr::mutate(res_MON, period_type = paste0("E-", .data$period_type))) |>
  dplyr::bind_rows(dplyr::mutate(res_ER,  period_type = paste0("ER-", .data$period_type))) |>
  dplyr::bind_rows(res_rem) |>
  dplyr::left_join(ari_res$ER, by = "period_type", suffix = c("", "_ari")) |>
  dplyr::select("period_type", "E_ari", dplyr::everything())

message("\n== Simulations vs Approach 1 (E_ari)")
print(as.data.frame(res_ER3[, c("period_type", "E_ari", "E", "E_U", "E_cilower", "E_ciupper", "E_U_ari")]))
utils::write.csv(res_ER3, file.path(dir_out, "2-MCS-results.csv"), row.names = FALSE)

## + Check: simulation means close to Approach 1 means ----
mc_mean <- c(
  stats::setNames(mean(mcs$sim_REF$E), "REF"),
  if (!is.null(mcs$sim_RM)) {
    with(dplyr::summarise(mcs$sim_RM, m = mean(.data$RM), .by = "period_type"), stats::setNames(m, paste0("RM-", period_type)))
  },
  if (!is.null(mcs$sim_REMV)) {
    with(dplyr::summarise(mcs$sim_REMV, m = mean(.data$REMV_sim), .by = "period_type"), stats::setNames(m, paste0("REMV-", period_type)))
  },
  if (!is.null(mcs$sim_NET)) {
    with(dplyr::summarise(mcs$sim_NET, m = mean(.data$NET), .by = "period_type"), stats::setNames(m, paste0("NET-", period_type)))
  },
  if (!is.null(mcs$sim_REMV)) {
    with(dplyr::summarise(mcs$sim_REMV, m = mean(.data$ERR_sim), .by = "period_type"), stats::setNames(m, paste0("ERR-", period_type)))
  }
)
gap <- round((mc_mean / ari_res$ER$E[match(names(mc_mean), ari_res$ER$period_type)] - 1) * 100, 2)
message("\n== MC mean vs Approach 1 mean (% difference)")
print(gap)


##
## 3. Simulation tables and figures ############################################
##

## + Forest plot (gt in the app, ggplot for the PNG download) ----
fp <- fct_forestplot(
  .data = res_ER3, .id = period_type, .value = E, .value_ari = E_ari, .uperc_ari = E_U_ari,
  .uperc = E_U, .cilower = E_cilower, .ciupper = E_ciupper,
  .id_colname = "Time periods", .conflevel = setup$conf_level_txt
)
gt::gtsave(fp, file.path(dir_out, "3-MCS-forestplot.html"))

fp_gg <- fct_forestplot_gg(
  .data = res_ER3, .id = period_type, .value_ari = E_ari, .uperc_ari = E_U_ari,
  .value = E, .uperc = E_U, .cilower = E_cilower, .ciupper = E_ciupper,
  .id_colname = "Time periods", .conflevel = setup$conf_level_txt, .title = "Emission reductions"
)
ggplot2::ggsave(file.path(dir_out, "3-MCS-forestplot.png"), fp_gg, width = 12,
                height = 1.2 + 0.4 * nrow(res_ER3), dpi = 120, bg = "white")

## + Excel table of the forest plot ----
fct_forestplot_XL(
  .data = res_ER3, .id = period_type, .value_ari = E_ari, .uperc_ari = E_U_ari,
  .value = E, .uperc = E_U, .cilower = E_cilower, .ciupper = E_ciupper,
  .id_colname = "Time periods", .conflevel = setup$conf_level_txt, .title = "Emission reductions",
  .path_out = file.path(dir_out, "3-MCS-forestplot.xlsx")
)

## + Histograms of removals, REMV, net emissions and ER + REMV ----
if (!is.null(mcs$sim_REMV)) {
  hist_spec <- list(
    list(sims = mcs$sim_RM,   res = res_RM,   value = rlang::quo(RM),       type = "R",    file = "RM"),
    list(sims = mcs$sim_REMV, res = res_REMV, value = rlang::quo(REMV_sim), type = "REMV", file = "REMV"),
    list(sims = mcs$sim_NET,  res = res_NET,  value = rlang::quo(NET),      type = "NET",  file = "NET"),
    list(sims = mcs$sim_REMV, res = res_ERR,  value = rlang::quo(ERR_sim),  type = "ERR",  file = "ERR")
  )
  for (h in hist_spec) {
    ggs <- fct_histogram(.data = h$sims, .res = h$res, .id = period_type, .value = !!h$value, .value_type = h$type)
    for (nm in names(ggs)) {
      ggplot2::ggsave(file.path(dir_out, paste0("3-MCS-hist-", h$file, "-", nm, ".png")), ggs[[nm]],
                      width = 10, height = 6, dpi = 100, bg = "white")
    }
  }
}


##
## 4. Excel export still runs (removals not exported yet) #####################
##

fct_make_XL(
  .checked_data = checked, .mcs = mcs, .path_in = path,
  .path_out = file.path(dir_out, "4-mocaredd-results.xlsx"), .sims_sheet = FALSE
)

message("\nOutputs in ", dir_out, if (is_placeholder) " (PLACEHOLDER gain areas: not results)")
