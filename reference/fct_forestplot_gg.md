# Make a forest plot table as one image (ggplot)

Same content as
[`fct_forestplot()`](https://openforis.github.io/mocaredd/reference/fct_forestplot.md):
one row per category with the (optional) arithmetic mean and its U%, the
median of the simulations, its U% and confidence interval, and a forest
plot. The table is drawn as a single ggplot, so it can be saved as an
image (e.g. PNG with
[`ggplot2::ggsave()`](https://ggplot2.tidyverse.org/reference/ggsave.html))
without a web browser. The forest plot has an x axis, shared by all
rows.

## Usage

``` r
fct_forestplot_gg(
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
  .title = NULL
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

## Value

A ggplot object. To save it, a height of `1.2 + 0.4 * nrow(.data)`
inches and a width of 12 inches fit the table.

## Examples

``` r
res <- data.frame(
  period_type = c("REF", "E-MON", "ER-MON"),
  E_ari = c(5e6, 2.4e6, 2.6e6), E_U_ari = c(25, 45, 56),
  E = c(4.9e6, 2.3e6, 2.5e6), E_U = c(24, 47, 58),
  E_cilower = c(3.7e6, 1.2e6, 1.1e6), E_ciupper = c(6.1e6, 3.5e6, 4e6)
)

gg <- fct_forestplot_gg(
  .data = res, .id = period_type, .value_ari = E_ari, .uperc_ari = E_U_ari,
  .value = E, .uperc = E_U, .cilower = E_cilower, .ciupper = E_ciupper,
  .id_colname = "Time periods", .conflevel = "90%"
)
gg

```
