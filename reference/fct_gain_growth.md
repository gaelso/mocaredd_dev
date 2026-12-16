# Growth schedule of the areas of gain, per year

Areas of gain (optional `area-gain` and `area-partial` tabs of the
template) keep growing for several years after the gain. For each year
of the time periods, this function finds the areas still growing and
sums them per land use transition (same initial and gained land use).

Rules:

1.  An area of `area-gain` gained in year \\y\\ grows from \\y\\ to
    \\y + growth\\period - 1\\ (`setup$growth_period`, default 20
    years).

2.  An area of `area-partial` (gained in year \\y\\, then lost) grows
    from \\y\\ to \\y + partial\\years\\growth - 1\\, capped at
    `growth_period` years. It is lost in year \\y +
    partial\\years\\growth\\: the emissions of the loss are calculated
    with the emissions
    ([`fct_arithmetic_mean2()`](https://openforis.github.io/mocaredd/reference/fct_arithmetic_mean2.md),
    [`fct_combine_mcs_E()`](https://openforis.github.io/mocaredd/reference/fct_combine_mcs_E.md)).

3.  Gains of years outside REF and MON (empty `period_type`) keep
    growing in REF and MON years, unless `setup$legacy_growth` is
    `FALSE`: then they are not used.

4.  Each year, areas of the same land use transition are summed and
    their standard errors combined as independent estimates: \\SE =
    \sqrt{\sum SE_i^2}\\.

Removals are only calculated for annual time periods
(`year_start == year_end`), as checked by
[`fct_checkinput()`](https://openforis.github.io/mocaredd/reference/fct_checkinput.md):
each time period is one year.

## Usage

``` r
fct_gain_growth(.checked_data, .aggregate = TRUE)
```

## Arguments

- .checked_data:

  The list returned by
  [`fct_checkinput()`](https://openforis.github.io/mocaredd/reference/fct_checkinput.md).
  Gains are read from `.checked_data$data$gain` and
  `.checked_data$data$partial` (`NULL` when the tab is absent or time
  periods are not annual).

- .aggregate:

  If `TRUE` (default), one row per year and land use transition. If
  `FALSE`, one row per area of gain and year of growth (used by
  [`fct_combine_mcs_R()`](https://openforis.github.io/mocaredd/reference/fct_combine_mcs_R.md)).

## Value

`NULL` if there are no gains, else a tibble with the time period
(`time_period`, `year`, `period_type`), the land use transition
(`gain_pair`, `lu_initial_id`, `lu_final_id`: the gained land use) and,
when aggregated, the area growing that year (`A`, ha), its standard
error (`A_se`) and the number of areas of gain summed (`n_gain`). When
not aggregated, each area of gain keeps its ID (`gain_id`), `source`
(`"gain"` or `"partial"`), `activity` label, area and standard error.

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

## No 'area-gain' tab in this template: NULL
fct_gain_growth(.checked_data = checked)
#> NULL
```
