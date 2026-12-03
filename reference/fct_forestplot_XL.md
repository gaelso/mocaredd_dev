# Export a forest plot table to Excel

Writes the content of
[`fct_forestplot()`](https://openforis.github.io/mocaredd/reference/fct_forestplot.md)
to an XLSX file: one row per category with the (optional) arithmetic
mean and its U%, the median of the simulations, its U% and confidence
interval as numbers with the table format (spanners, headers, number
formats), and the forest plot of each row as an image in the last
column, with a shared x axis below.

## Usage

``` r
fct_forestplot_XL(
  .data,
  .id,
  .value_ari = NULL,
  .uperc_ari = NULL,
  .value,
  .uperc,
  .cilower,
  .ciupper,
  .id_colname,
  .conflevel,
  .title = NULL,
  .path_out,
  .sheet = "ER table"
)
```

## Arguments

- .data:

  a data frame containing the simulation aggregated results, for example
  `rv$mcs$res_ER3` in the app.

- .id:

  the name of the ID column of the data frame.

- .value_ari:

  NULL (default) or the column with the arithmetic mean.

- .uperc_ari:

  NULL (default) or the column with the U% of the arithmetic mean, in
  percent. Only used with `.value_ari`.

- .value:

  the column with the median of the simulations.

- .uperc:

  the column with the U% of the simulations, in percent.

- .cilower:

  the column with the lower end of the confidence interval.

- .ciupper:

  the column with the upper end of the confidence interval.

- .id_colname:

  character, header of the ID column.

- .conflevel:

  character, the confidence level, ex. "90%".

- .title:

  character, title of the image. NULL for no title.

- .path_out:

  Path of the XLSX file to write.

- .sheet:

  character, name of the tab.

## Value

The path of the XLSX file, invisibly.

## Examples

``` r
res <- data.frame(
  period_type = c("REF", "E-MON", "ER-MON"),
  E_ari = c(5e6, 2.4e6, 2.6e6), E_U_ari = c(25, 45, 56),
  E = c(4.9e6, 2.3e6, 2.5e6), E_U = c(24, 47, 58),
  E_cilower = c(3.7e6, 1.2e6, 1.1e6), E_ciupper = c(6.1e6, 3.5e6, 4e6)
)

fct_forestplot_XL(
  .data = res, .id = period_type, .value_ari = E_ari, .uperc_ari = E_U_ari,
  .value = E, .uperc = E_U, .cilower = E_cilower, .ciupper = E_ciupper,
  .id_colname = "Time periods", .conflevel = "90%",
  .path_out = tempfile(fileext = ".xlsx")
)
```
