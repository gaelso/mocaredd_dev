# Generate Monte Carlo Simulations for a given PDF

Draw simulated values of one input (an area, a carbon element or a
ratio) from its probability distribution function (PDF).

## Usage

``` r
fct_make_mcs(
  .n_iter = 10000,
  .pdf,
  .mean = NA,
  .se = NA,
  .params = NULL,
  .trunc = FALSE,
  .digits = 3
)
```

## Arguments

- .n_iter:

  Number of iterations of the Monte Carlo simulations

- .pdf:

  Probability Distribution Function name: "normal", "lognormal", "gamma"
  or "beta" (not case sensitive).

- .mean:

  Mean value (the estimate)

- .se:

  Standard error of the mean value

- .params:

  Vector of parameters of the lognormal, gamma or beta distributions
  (see Details), instead of `.mean` and `.se`. Only the first two are
  used.

- .trunc:

  TRUE or FALSE, should simulations be truncated to allow only values
  above 0 where negative values are impossible (normal only)

- .digits:

  Number of decimals of the simulated values (`setup$digits` of the
  template), default 3.

## Value

a vector of N simulation with N, the number of iterations (.n_iter)

## Details

Supported distributions and their inputs:

- `"normal"`:

  `.mean` and `.se`. Values below 0 are possible, unless `.trunc = TRUE`
  (they are then set to 0, which raises the mean).

- `"lognormal"`:

  For values above 0. From `.mean` and `.se`: \\sdlog = \sqrt{\ln(1 +
  (se / mean)^2)}\\ and \\meanlog = \ln(mean) - sdlog^2 / 2\\. Or
  `.params = c(meanlog, sdlog)`, the mean and standard deviation of the
  logarithm of the values.

- `"gamma"`:

  For values above 0. From `.mean` and `.se`: \\shape = (mean / se)^2\\
  and \\scale = se^2 / mean\\. Or `.params = c(shape, scale)`.

- `"beta"`:

  For values between 0 and 1. From `.mean` and `.se`, with \\se^2 \<
  mean (1 - mean)\\: \\\nu = mean (1 - mean) / se^2 - 1\\, \\shape1 =
  mean \times \nu\\ and \\shape2 = (1 - mean) \times \nu\\. Or
  `.params = c(shape1, shape2)`.

For lognormal, gamma and beta, the two parameters of `.params` are used
when both are given, otherwise they are calculated from `.mean` and
`.se` so that the simulations keep this mean and this standard error.
With `.se = 0`, all the simulations are equal to `.mean`.

The parameters are those of the spreadsheet functions
`LOGNORM.INV(RAND(), meanlog, sdlog)`, `GAMMA.INV(RAND(), shape, scale)`
and `BETA.INV(RAND(), shape1, shape2)`.

## Examples

``` r
tt <- fct_make_mcs(.pdf = "normal", .mean = 0, .se = 1)
hist(tt)


## Same mean and standard error, values above 0 only
tt <- fct_make_mcs(.pdf = "lognormal", .mean = 100, .se = 80)
c(mean(tt), sd(tt), min(tt))
#> [1] 100.87651  81.27273   3.09500
tt <- fct_make_mcs(.pdf = "gamma", .mean = 100, .se = 80)
c(mean(tt), sd(tt), min(tt))
#> [1] 99.86723 80.22679  0.06700

## A ratio between 0 and 1
tt <- fct_make_mcs(.pdf = "beta", .mean = 0.47, .se = 0.02)
c(mean(tt), sd(tt))
#> [1] 0.47041040 0.01982126
```
