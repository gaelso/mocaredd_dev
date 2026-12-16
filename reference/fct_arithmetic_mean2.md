# Calculate emissions and IPCC Approach 1 uncertainty from arithmetic means

Analytical counterpart of the Monte Carlo simulations: activity data and
emission factors are aggregated at their means and their uncertainty is
propagated with the IPCC Approach 1 rules (first-order error
propagation).

Means are rounded at `setup$digits` after each operation (half away from
zero), as a spreadsheet with `ROUND(..., digits)` in every formula, so
that R and a spreadsheet give the same numbers.

The result reports, for each reference / monitoring emission level and
for each emission reduction, the mean, its standard error, and the
half-width uncertainty \\U\\ = z \cdot se / \|mean\| \cdot 100\\, where
\\z\\ is the two-sided normal quantile for `setup$conf_level`.

## Usage

``` r
fct_arithmetic_mean2(.checked_data, .input_once = FALSE)
```

## Arguments

- .checked_data:

  The list returned by
  [`fct_checkinput()`](https://openforis.github.io/mocaredd/reference/fct_checkinput.md).
  Its `template_version` element drives version-specific behaviour and
  its `data` element supplies the `setup`, `time`, `area` and `carbon`
  tables.

- .input_once:

  `FALSE` (default): uncertainty combined row by row, as in a
  spreadsheet. `TRUE`: every input counted once. See Uncertainty.

## Value

A list with elements `ER` (reference / monitoring levels and emission
reductions with mean, se, U\\ (per time period, with uncertainty),
`emissions_trans` (mean emissions per land use transition, `E` as the
activity data and `E_year` per year), `removals` and `removals_trans`
(`NULL` without gains: removals `R` per year and per year and land use
transition, see Removals), `contributions` (`NULL` without gains:
emissions and removals per year and source), `gg_emissions` (figure with
emissions as lines with confidence interval areas, and emission
reductions as points with error bars), `gg_contributions` (`NULL`
without gains: stacked bars of emissions and removals per year and
source, with the net emissions as a line) and `emissions_table` (a tidy
tibble ready to be turned into a gt table by the app).

## Uncertainty

Two ways of applying Approach 1 are available with `.input_once`:

- `FALSE` (default): row by row, as in a spreadsheet:

  The IPCC equations are applied to each operation, with U\\ product,
  \\U = \sqrt{\sum U_i^2}\\; sum or difference, \\U = \sqrt{\sum (x_i
  U_i)^2} / \|\sum x_i\|\\; constant, U unchanged. The order is: each
  input; carbon stock per land use (e.g. BGB = AGB \* RS, then AGB +
  BGB, then \* CF); stock change, emission factor and emissions of each
  row; sums per year; levels; differences of levels. The terms of an
  operation are taken as independent, so a value used in several rows
  (the carbon stock of a land use, the carbon fraction) counts each time
  it is used. Exception: in a removal level, an area of gain counts once
  for all its years of growth. Simple to follow and to reproduce in a
  spreadsheet, but it differs from the simulations.

- `TRUE`: every input counted once:

  The propagation is done numerically over the independent inputs
  (carbon elements, carbon fraction, degradation ratios and areas), so
  an input shared between rows or years is counted once. Close to the
  simulations.

## Removals

When the input has an `area-gain` or `area-partial` tab and annual time
periods, removals are added (see
[`fct_gain_growth()`](https://openforis.github.io/mocaredd/reference/fct_gain_growth.md)):
removal factor \\RF = (C\_{gain} - C\_{initial}) / growth\\period \times
44/12\\, removals per year \\R = \sum A \times RF\\, removal levels
(mean of the years of a REF or MON period, rows `RM-<period type>`),
increase in removals \\REMV = RM\_{MON} - RM\_{REF}\\ (rows
`REMV-<MON>`), net emissions \\NET = E - RM\\ (rows `NET-<period type>`)
and total \\ER + REMV\\ (rows `ERR-<MON>`). Removals are positive
values. The areas of gain are inputs of the error propagation like the
areas of loss, so removals, net emissions and totals have an Approach 1
uncertainty. Row by row, the removals of a year are the removals of the
previous year plus the gains of the year. In a level (mean of its
years), an area of gain has the same area every year, so it counts once,
weighted by its number of years of growth in the level: \\U = \sqrt{\sum
(n_i R_i U_i)^2} / \|\sum n_i R_i\|\\, over the gains of each year and
each area of partial gain. REMV, net emissions and the total are
differences of levels.

An area of partial gain (`area-partial`) grows until it is lost. In its
year of loss, its emissions are the carbon accumulated during the years
of growth minus the carbon stock of the land use after the loss: \\E = A
\times (n\\growth \times RF - C\_{final} \times 44/12)\\. They are added
to the emissions of that year, with REDD+ activity `"PL"`.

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

res <- fct_arithmetic_mean2(.checked_data = checked)
res$ER
#> # A tibble: 3 × 6
#>   period_type         E     E_se   E_U  E_lower   E_upper
#>   <chr>           <dbl>    <dbl> <dbl>    <dbl>     <dbl>
#> 1 REF         21874114. 7407546.  55.7 9688701. 34059527.
#> 2 E-MON1       7925052. 2596286.  53.9 3654162. 12195942.
#> 3 ER-MON1     13949062. 7849379.  92.6 1036834. 26861291.

## Every input counted once
fct_arithmetic_mean2(.checked_data = checked, .input_once = TRUE)$ER
#> # A tibble: 3 × 6
#>   period_type         E     E_se   E_U  E_lower   E_upper
#>   <chr>           <dbl>    <dbl> <dbl>    <dbl>     <dbl>
#> 1 REF         21874114. 7658975.  57.6 9275100. 34473129.
#> 2 E-MON1       7925052. 2654361.  55.1 3558628. 12291476.
#> 3 ER-MON1     13949062. 5271751.  62.2 5277032. 22621093.
```
