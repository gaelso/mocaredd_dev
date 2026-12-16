# Generate and propagate Monte Carlo Simulations of removals from gains

Simulates the area of each gain of the optional `area-gain` tab, adds
the simulated areas of partial gain (`area-partial` tab), then, for each
simulation, follows the growth rules of
[`fct_gain_growth()`](https://openforis.github.io/mocaredd/reference/fct_gain_growth.md):
each year, the simulated areas still growing are summed per land use
transition and multiplied by the removal factor of the transition:
\$\$RF = (C\_{final} - C\_{initial}) / growth\\period \times 44/12\$\$
(`gain_method = "deltaC"`, the only method so far).

Carbon stocks are not simulated again: they come from the emission
simulations (attribute `"sims_C"` of the output of
[`fct_combine_mcs_E()`](https://openforis.github.io/mocaredd/reference/fct_combine_mcs_E.md)),
so a land use has the same simulated carbon stock in emissions and
removals and the correlation between emission reductions and removals is
kept. A simulated area of gain is the same in all its years of growth.
Areas of partial gain are not simulated again either (attribute
`"sims_AP"`): an area has the same simulated value in its years of
growth and in its year of loss.

Time periods are annual (checked by
[`fct_checkinput()`](https://openforis.github.io/mocaredd/reference/fct_checkinput.md)).

## Usage

``` r
fct_combine_mcs_R(.checked_data, .sims_C, .sims_AP = NULL)
```

## Arguments

- .checked_data:

  The list returned by
  [`fct_checkinput()`](https://openforis.github.io/mocaredd/reference/fct_checkinput.md),
  with gains in `.checked_data$data$gain` and partial gains in
  `.checked_data$data$partial`.

- .sims_C:

  Carbon stock simulations per land use: `attr(sim_trans, "sims_C")`
  where `sim_trans` is the output of
  [`fct_combine_mcs_E()`](https://openforis.github.io/mocaredd/reference/fct_combine_mcs_E.md).
  Columns `lu_id`, `sim_no`, `c_stock`.

- .sims_AP:

  Simulated areas of partial gain: `attr(sim_trans, "sims_AP")`. Columns
  `partial_id`, `sim_no`, `AD`. Needed when the input has partial gains.

## Value

`NULL` if there are no gains, else a tibble with one row per simulation,
year and land use transition: `time_period`, `year`, `period_length`
(1), `period_type`, `gain_pair`, `lu_initial_id`, `lu_final_id`,
`sim_no`, removals `R_year` (tCO2/yr, positive), area growing `A` (ha),
removal factor `RF` (tCO2/ha/yr) and carbon stocks `c_stock_i` and
`c_stock_f` (tC/ha).

## Examples

``` r
path <- system.file("extdata/mocaredd-templatev2-simple.xlsx", package = "mocaredd")
checked <- fct_checkinput(.path = path)
#> Loading data... - progress: 0%.
#> ✓ Tables loaded successfully from template v2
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
sim_trans <- fct_combine_mcs_E(.checked_data = checked)

## No 'area-gain' tab in this template: NULL
fct_combine_mcs_R(
  .checked_data = checked,
  .sims_C = attr(sim_trans, "sims_C"), .sims_AP = attr(sim_trans, "sims_AP")
)
#> NULL
```
