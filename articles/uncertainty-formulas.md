# Uncertainty formulas

This article collects the formulas behind an uncertainty analysis of
REDD+ emissions and emission reductions: basic statistics, confidence
intervals, IPCC Approach 1 (error propagation) and IPCC Approach 2
(Monte Carlo simulations). For each one, it says where {mocaredd} uses
it.

Notation:

- $`x_1, \dots, x_n`$: a sample of $`n`$ observations.
- $`\bar{x}`$: the sample mean, $`\mu`$: the true mean.
- $`SE`$: standard error of an estimate. In the {mocaredd} template it
  is the `_se` column (`trans_se`, `c_se`).
- $`\alpha`$: 1 minus the confidence level (`conf_level` in the `setup`
  sheet). For a 90% confidence level, $`\alpha = 0.1`$.

## 1. Basic statistics

### 1.1 Mean

``` math
\bar{x} = \frac{1}{n}\sum_{i = 1}^{n}{x_i}
```

### 1.2 Median

With $`x_{(1)} \le x_{(2)} \le \dots \le x_{(n)}`$ the sorted sample:

``` math
\mathrm{MDN} =
\begin{cases}
  x_{\left(\frac{n+1}{2}\right)} & \text{if } n \text{ is odd} \\[1ex]
  \dfrac{x_{\left(\frac{n}{2}\right)} + x_{\left(\frac{n}{2} + 1\right)}}{2} & \text{if } n \text{ is even}
\end{cases}
```

{mocaredd} reports the median of the Monte Carlo simulations as the
central estimate (section 4.3).

### 1.3 Variance

Sample variance of a continuous variable:

``` math
Var(x) = s^2 = \frac{\sum_{i=1}^{n}{\left(x_i-\bar{x}\right)^2}}{n-1}
```

Variance of a binary (0/1) variable, for example “this sample plot
changed from forest to cropland”, with $`p`$ the proportion of 1s:

``` math
Var(x) = p \cdot (1-p)
```

### 1.4 Standard deviation and standard error

The standard deviation measures the spread of the observations:

``` math
SD = s = \sqrt{Var(x)}
```

The standard error measures the spread of an **estimate**, for example
the mean, from one sample to another:

``` math
SE(\bar{x}) = \frac{s}{\sqrt{n}}
```

The coefficient of variation compares the standard error to the
estimate:

``` math
CV = \frac{SE}{|\bar{x}|}
```

### 1.5 Proportions and areas (activity data)

Activity data often come from a sample of points or plots that are
classified as a land use transition. The estimated proportion of
transition $`k`$ and its standard error, for a simple random sample of
$`n`$ units:

``` math
\hat{p}_k = \frac{n_k}{n}
\qquad
SE(\hat{p}_k) = \sqrt{\frac{\hat{p}_k \cdot (1-\hat{p}_k)}{n-1}}
```

For a stratified sample (strata $`h`$, with area weight $`W_h`$ and
$`n_h`$ sample units), as in Olofsson et al. (2014):

``` math
\hat{p}_k = \sum_{h} W_h \, \hat{p}_{hk}
\qquad
SE(\hat{p}_k) = \sqrt{\sum_{h} W_h^2 \, \frac{\hat{p}_{hk} \cdot (1-\hat{p}_{hk})}{n_h - 1}}
```

The area of transition $`k`$ is the proportion times the total area
$`A`$. This gives `trans_area` and `trans_se` in the template:

``` math
\hat{A}_k = A \cdot \hat{p}_k
\qquad
SE(\hat{A}_k) = A \cdot SE(\hat{p}_k)
```

## 2. Confidence interval and uncertainty

### 2.1 Confidence interval with a normal distribution

``` math
CI = \bar{x} \pm z_{1-\alpha/2} \cdot SE
```

$`z_{1-\alpha/2}`$ is the quantile of the standard normal distribution:

``` r

conf_level <- c(0.90, 0.95)
stats::qnorm(1 - (1 - conf_level) / 2)
#> [1] 1.644854 1.959964
```

### 2.2 Margin of error and percentage uncertainty

The margin of error is the half-width of the confidence interval:

``` math
ME = z_{1-\alpha/2} \cdot SE
```

The percentage uncertainty $`U`$ is the margin of error relative to the
estimate:

``` math
U = \frac{ME}{|\bar{x}|} \cdot 100 = \frac{z_{1-\alpha/2} \cdot SE}{|\bar{x}|} \cdot 100
```

{mocaredd} reports $`U`$ (`E_U`, `C_U`) for every result, at the
confidence level set in the template.

## 3. IPCC Approach 1: error propagation

Approach 1 combines the uncertainty of the inputs with simple equations
(IPCC 2006, Vol. 1, Chapter 3). It assumes that:

- the inputs are **independent** (no correlation),
- the uncertainties are **relatively small** (IPCC recommends a
  coefficient of variation below about 0.3),
- the distributions are close to **normal** and symmetric.

When these assumptions don’t hold, use Monte Carlo simulations (section
4).

### 3.1 Sum and difference

For $`Y = x_1 + x_2 + \dots + x_n`$ (or a difference, the signs don’t
matter):

``` math
SE(Y) = \sqrt{SE(x_1)^2 + SE(x_2)^2 + \dots + SE(x_n)^2}
```

In percentage uncertainty (IPCC 2006, Equation 3.2):

``` math
U_Y = \frac{\sqrt{(U_1 \cdot x_1)^2 + (U_2 \cdot x_2)^2 + \dots + (U_n \cdot x_n)^2}}{|x_1 + x_2 + \dots + x_n|}
```

In {mocaredd}, sums and differences give:

- the carbon stock of a land use from its pools,
  e.g. $`AGB + BGB + DW`$,
- the **emission factor**: $`EF = C_{initial} - C_{final}`$,
- the emissions of a period, summed over the land use transitions,
- the **emission reductions**: $`ER = E_{REF} - E_{MON}`$.

A difference of two close values has a small denominator in $`U_Y`$.
This is why the percentage uncertainty of an emission factor or of the
emission reductions can be much larger than that of its inputs.

### 3.2 Product and quotient

For $`Y = x_1 \cdot x_2 \cdot \dots \cdot x_n`$ (or a quotient),
percentage uncertainties add in quadrature (IPCC 2006, Equation 3.1):

``` math
U_Y = \sqrt{U_1^2 + U_2^2 + \dots + U_n^2}
```

The same rule with standard errors:

``` math
SE(Y) = |Y| \cdot \sqrt{\left(\frac{SE(x_1)}{x_1}\right)^2 + \left(\frac{SE(x_2)}{x_2}\right)^2 + \dots + \left(\frac{SE(x_n)}{x_n}\right)^2}
```

In {mocaredd}, products give:

- the carbon stock from biomass, e.g. $`AGB \cdot (1 + RS) \cdot CF`$,
- the emissions of a transition: $`E = AD \cdot EF`$.

### 3.3 Multiplication by a constant

For a constant $`a`$ with no uncertainty:

``` math
SE(a \cdot x) = |a| \cdot SE(x)
\qquad
U_{a \cdot x} = U_x
```

Examples: the conversion from carbon to CO₂ ($`\times 44/12`$), and
annual emissions from emissions over a period ($`\div`$ number of
years).

### 3.4 General case: first-order Taylor expansion (delta method)

The sum and product rules are special cases of the delta method. For any
function $`Y = f(x_1, \dots, x_n)`$ of independent inputs:

``` math
Var(Y) \approx \sum_{i=1}^{n} \left(\frac{\partial f}{\partial x_i}\right)^2 \cdot SE(x_i)^2
```

When inputs are correlated, a covariance term is added. For a sum of two
terms:

``` math
Var(x_1 + x_2) = Var(x_1) + Var(x_2) + 2 \, Cov(x_1, x_2)
```

{mocaredd} uses the delta method in
[`fct_arithmetic_mean2()`](https://openforis.github.io/mocaredd/reference/fct_arithmetic_mean2.md).
It writes every result (emissions per period, reference level, emission
reductions) as a function of the **primary inputs** (each area and each
carbon element of the template), and computes the partial derivatives
numerically. A carbon element used by several transitions (for example
the AGB of a forest that is converted to cropland and to grassland) is
therefore counted once, and its correlation across transitions is taken
into account.

### 3.5 Example: carbon stock of a land use

[`fct_make_formula2()`](https://openforis.github.io/mocaredd/reference/fct_make_formula2.md)
writes the carbon stock formula of a land use, and
[`fct_make_formula_U()`](https://openforis.github.io/mocaredd/reference/fct_make_formula_U.md)
its Approach 1 standard error:

``` r

library(mocaredd)

form   <- fct_make_formula2(.c_el = c("AGB", "RS"), .c_unit = "DM")
form_U <- fct_make_formula_U(.c_el = c("AGB", "RS"), .c_unit = "DM")

form
#> [1] "AGB * (1 + RS) * CF"
form_U
#> [1] "AGB * (1 + RS) * CF * sqrt((AGB_se / AGB)^2 + (RS_se / (1 + RS))^2 + (CF_se / CF)^2)"
```

With values for each element:

``` r

inputs <- list(AGB = 250, AGB_se = 25, RS = 0.24, RS_se = 0.05, CF = 0.47, CF_se = 0.02)

c_mean <- eval(parse(text = form), inputs)
c_se   <- eval(parse(text = form_U), inputs)
c_U    <- stats::qnorm(0.95) * c_se / c_mean * 100

round(c(C = c_mean, C_se = c_se, C_U = c_U), 2)
#>      C   C_se    C_U 
#> 145.70  16.89  19.07
```

## 4. IPCC Approach 2: Monte Carlo simulations

Monte Carlo simulations make no assumption about the size of the
uncertainties or the shape of the result’s distribution. They repeat the
calculation many times, each time with input values drawn at random from
their probability distributions (IPCC 2006, Vol. 1, Section 3.2.3.2).

### 4.1 Simulating the inputs

Each input $`X`$ with mean $`\mu`$ and standard error $`SE`$ is drawn
$`N`$ times (`n_iter` in the template), with
[`fct_make_mcs()`](https://openforis.github.io/mocaredd/reference/fct_make_mcs.md).

**Normal distribution**:

``` math
X \sim \mathcal{N}(\mu, \, SE^2)
```

With `trunc_pdf = TRUE`, simulated values below 0 are set to 0, so that
an area or a carbon stock is never negative.

**Beta distribution**, for inputs bounded between 0 and 1 (e.g. a
ratio), with shape parameters $`a`$ and $`b`$:

``` math
X \sim \mathrm{Beta}(a, b)
\qquad
\mu = \frac{a}{a + b}
\qquad
Var(X) = \frac{a \cdot b}{(a + b)^2 \cdot (a + b + 1)}
```

To get the shape parameters from a mean and a standard error (method of
moments, valid if $`SE^2 < \mu \cdot (1 - \mu)`$):

``` math
k = \frac{\mu \cdot (1 - \mu)}{SE^2} - 1
\qquad
a = \mu \cdot k
\qquad
b = (1 - \mu) \cdot k
```

### 4.2 Propagating the simulations

For each simulation $`j = 1, \dots, N`$, the result is calculated with
the simulated inputs of that simulation:

``` math
Y_j = f\left(x_{1,j}, \, x_{2,j}, \, \dots, \, x_{n,j}\right)
```

An input shared by several calculations (e.g. the carbon stock of a land
use used in several transitions) keeps the **same simulated value** in
all of them within one simulation. This keeps the correlation between
results.

### 4.3 Summarising the simulations

From the $`N`$ simulated results,
[`fct_calc_res()`](https://openforis.github.io/mocaredd/reference/fct_calc_res.md)
computes:

``` math
\hat{Y} = \mathrm{MDN}(Y_1, \dots, Y_N)
```

``` math
CI = \left[\, Q_{\alpha/2}(Y) \, ; \; Q_{1-\alpha/2}(Y) \,\right]
```

``` math
ME = \frac{Q_{1-\alpha/2}(Y) - Q_{\alpha/2}(Y)}{2}
\qquad
U = \frac{ME}{\hat{Y}} \cdot 100
```

where $`Q_q(Y)`$ is the $`q`$ quantile of the simulations (e.g. the
5^(th) and 95^(th) percentiles for a 90% confidence level). The interval
doesn’t have to be symmetric around the median.

### 4.4 Number of simulations

The Monte Carlo estimate of the mean has its own standard error, which
decreases with the number of simulations:

``` math
SE_{MC} = \frac{SD(Y)}{\sqrt{N}}
```

Use enough simulations that the results don’t change in a meaningful way
when the random seed (`ran_seed`) changes.

### 4.5 Example: Approach 1 and Approach 2 side by side

Same carbon stock as in section 3.5, with 10,000 simulations:

``` r

set.seed(1)
n_iter <- 10000

sims <- list(
  AGB = fct_make_mcs(.n_iter = n_iter, .pdf = "normal", .mean = 250, .se = 25),
  RS  = fct_make_mcs(.n_iter = n_iter, .pdf = "normal", .mean = 0.24, .se = 0.05),
  CF  = fct_make_mcs(.n_iter = n_iter, .pdf = "normal", .mean = 0.47, .se = 0.02)
)

c_sims <- eval(parse(text = form), sims)

c_mdn  <- stats::median(c_sims)
c_ci   <- stats::quantile(c_sims, c(0.05, 0.95))
c_U_mc <- (c_ci[[2]] - c_ci[[1]]) / 2 / c_mdn * 100

round(c(C = c_mdn, C_se = stats::sd(c_sims), C_U = c_U_mc), 2)
#>      C   C_se    C_U 
#> 145.17  17.10  19.29
```

With small, independent uncertainties, the two approaches agree. A large
gap between the Approach 1 mean and the Monte Carlo median of a
{mocaredd} result points to large or skewed uncertainties, or to a
problem in the inputs.

## 5. Sensitivity analysis

The delta method (section 3.4) also says how much each input contributes
to the uncertainty of a result. The share of variance of input $`i`$ is:

``` math
S_i = \frac{\left(\frac{\partial f}{\partial x_i}\right)^2 \cdot SE(x_i)^2}{Var(Y)}
\qquad
\sum_i S_i = 1
```

[`fct_sensitivity2()`](https://openforis.github.io/mocaredd/reference/fct_sensitivity2.md)
computes these shares for the reference level, the monitoring emissions
and the emission reductions. It sums them by input type (activity data
vs. emission factors) and by input group. The activity data tornado
chart shows the change in a result when one area moves from
$`\mu - z_{1-\alpha/2} \cdot SE`$ to $`\mu + z_{1-\alpha/2} \cdot SE`$,
all other inputs at their mean.

## References

- IPCC (2006). *2006 IPCC Guidelines for National Greenhouse Gas
  Inventories*, Volume 1, Chapter 3: Uncertainties. Updated in the 2019
  Refinement.
- Olofsson, P., Foody, G. M., Herold, M., Stehman, S. V., Woodcock, C.
  E., & Wulder, M. A. (2014). Good practices for estimating area and
  assessing accuracy of land change. *Remote Sensing of Environment*,
  148, 42–57.
