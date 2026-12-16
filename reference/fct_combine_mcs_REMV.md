# Combine MCS of removals into removal levels, increase in removals and total

From the simulated removals per year
([`fct_combine_mcs_R()`](https://openforis.github.io/mocaredd/reference/fct_combine_mcs_R.md)),
calculates for each simulation:

- the removal level of the reference period and of each monitoring
  period: mean of the annual removals of their years (`RM`),

- the increase in removals of each monitoring period: \\REMV =
  RM\_{MON} - RM\_{REF}\\,

- the net emissions of the reference period and of each monitoring
  period: \\NET = E - RM\\,

- the total emission reductions and removals: \\ERR = ER + REMV\\, with
  the emission reductions of the same simulation
  ([`fct_combine_mcs_ER()`](https://openforis.github.io/mocaredd/reference/fct_combine_mcs_ER.md)).

## Usage

``` r
fct_combine_mcs_REMV(.sim_gain, .sim_ER, .time)
```

## Arguments

- .sim_gain:

  Simulated removals, output of
  [`fct_combine_mcs_R()`](https://openforis.github.io/mocaredd/reference/fct_combine_mcs_R.md).

- .sim_ER:

  Simulated emission reductions, output of
  [`fct_combine_mcs_ER()`](https://openforis.github.io/mocaredd/reference/fct_combine_mcs_ER.md).

- .time:

  The time table of the checked data (`.checked_data$data$time`), annual
  periods.

## Value

A list with `sim_RM` (columns `sim_no`, `period_type`, `RM`: removal
levels of the REF and MON periods), `sim_REMV` (columns `sim_no`,
`period_type` (MON periods), `RM_R`, `RM`, `REMV_sim`, `ER_sim`,
`ERR_sim`) and `sim_NET` (columns `sim_no`, `period_type`, `E`, `RM`,
`NET`: net emissions of the REF and MON periods).

## Examples

``` r
## See tests/running-removals.R for a workbook with gains.
```
