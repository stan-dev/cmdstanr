# Compute a summary table of estimates and diagnostics

The `$summary()` method runs
[`summarise_draws()`](https://mc-stan.org/posterior/reference/draws_summary.html)
from the posterior package and returns the output. For MCMC, only
post-warmup draws are included in the summary.

There is also a `$print()` method that prints the same summary stats but
removes the extra formatting used for printing tibbles and returns the
fitted model object itself. The `$print()` method may also be faster
than `$summary()` because it is designed to only compute the summary
statistics for the variables that will actually fit in the printed
output whereas `$summary()` will compute them for all of the specified
variables in order to be able to return them to the user. The `$print()`
method accepts the same `variables` and `...` arguments as `$summary()`.
It also has a `digits` argument for the number of digits to display
after the decimal point (default `2`) and a `max_rows` argument for the
maximum number of rows to print (default
`getOption("cmdstanr_max_rows", 10)`). See **Examples**.

## Usage

``` r
summary(variables = NULL, ...)
```

## Arguments

- variables:

  (character vector) The variables to include.

- ...:

  Optional arguments to pass to
  [`posterior::summarise_draws()`](https://mc-stan.org/posterior/reference/draws_summary.html).

## Value

The `$summary()` method returns the tibble data frame created by
[`posterior::summarise_draws()`](https://mc-stan.org/posterior/reference/draws_summary.html).

The `$print()` method returns the fitted model object itself
(invisibly), which is the standard behavior for print methods in R.

## References

- Vehtari, A., Gelman, A., Simpson, D., Carpenter, B., and Buerkner,
  P.-C. (2021). Rank-normalization, folding, and localization: An
  improved R-hat for assessing convergence of MCMC (with discussion).
  *Bayesian Analysis*, 16(2), 667-718. doi:10.1214/20-BA1221.

- Vehtari, A. (2021). Comparison of MCMC effective sample size
  estimators. https://avehtari.github.io/rhat_ess/ess_comparison.html
  (for ESS diagnostics such as `ess_bulk` and `ess_tail`).

## Examples

``` r
# \dontrun{
fit <- cmdstanr_example("logistic")
fit$summary()
#> # A tibble: 105 × 10
#>    variable      mean  median     sd    mad       q5      q95  rhat ess_bulk
#>    <chr>        <dbl>   <dbl>  <dbl>  <dbl>    <dbl>    <dbl> <dbl>    <dbl>
#>  1 lp__       -66.0   -65.6   1.43   1.23   -68.8    -64.3    1.000    2098.
#>  2 alpha        0.375   0.373 0.215  0.215    0.0198   0.728  1.00     3722.
#>  3 beta[1]     -0.661  -0.655 0.249  0.251   -1.08    -0.263  1.00     4411.
#>  4 beta[2]     -0.270  -0.270 0.223  0.227   -0.636    0.0970 1.00     3989.
#>  5 beta[3]      0.671   0.668 0.271  0.271    0.222    1.13   1.00     3720.
#>  6 log_lik[1]  -0.517  -0.511 0.0991 0.0953  -0.692   -0.367  1.00     3715.
#>  7 log_lik[2]  -0.406  -0.385 0.149  0.141   -0.671   -0.202  1.00     4377.
#>  8 log_lik[3]  -0.499  -0.470 0.217  0.210   -0.906   -0.208  1.00     4038.
#>  9 log_lik[4]  -0.452  -0.436 0.152  0.145   -0.733   -0.240  1.00     3533.
#> 10 log_lik[5]  -1.18   -1.16  0.285  0.279   -1.68    -0.746  1.000    3955.
#> # ℹ 95 more rows
#> # ℹ 1 more variable: ess_tail <dbl>
fit$print()
#>    variable   mean median   sd  mad     q5    q95 rhat ess_bulk ess_tail
#>  lp__       -65.96 -65.65 1.43 1.23 -68.79 -64.29 1.00     2097     2756
#>  alpha        0.38   0.37 0.21 0.21   0.02   0.73 1.00     3722     2486
#>  beta[1]     -0.66  -0.66 0.25 0.25  -1.08  -0.26 1.00     4410     2979
#>  beta[2]     -0.27  -0.27 0.22 0.23  -0.64   0.10 1.00     3988     2991
#>  beta[3]      0.67   0.67 0.27 0.27   0.22   1.13 1.00     3719     2844
#>  log_lik[1]  -0.52  -0.51 0.10 0.10  -0.69  -0.37 1.00     3714     2673
#>  log_lik[2]  -0.41  -0.38 0.15 0.14  -0.67  -0.20 1.00     4376     3321
#>  log_lik[3]  -0.50  -0.47 0.22 0.21  -0.91  -0.21 1.00     4038     3318
#>  log_lik[4]  -0.45  -0.44 0.15 0.14  -0.73  -0.24 1.00     3533     2745
#>  log_lik[5]  -1.18  -1.16 0.28 0.28  -1.68  -0.75 1.00     3954     2913
#> 
#>  # showing 10 of 105 rows (change via `max_rows` argument or `cmdstanr_max_rows` option)
fit$print(max_rows = 2) # same as print(fit, max_rows = 2)
#>  variable   mean median   sd  mad     q5    q95 rhat ess_bulk ess_tail
#>     lp__  -65.96 -65.65 1.43 1.23 -68.79 -64.29 1.00     2097     2756
#>     alpha   0.38   0.37 0.21 0.21   0.02   0.73 1.00     3722     2486
#> 
#>  # showing 2 of 105 rows (change via `max_rows` argument or `cmdstanr_max_rows` option)

# include only certain variables
fit$summary("beta")
#> # A tibble: 3 × 10
#>   variable   mean median    sd   mad     q5     q95  rhat ess_bulk ess_tail
#>   <chr>     <dbl>  <dbl> <dbl> <dbl>  <dbl>   <dbl> <dbl>    <dbl>    <dbl>
#> 1 beta[1]  -0.661 -0.655 0.249 0.251 -1.08  -0.263   1.00    4411.    2979.
#> 2 beta[2]  -0.270 -0.270 0.223 0.227 -0.636  0.0970  1.00    3989.    2992.
#> 3 beta[3]   0.671  0.668 0.271 0.271  0.222  1.13    1.00    3720.    2845.
fit$print(c("alpha", "beta[2]"))
#>  variable  mean median   sd  mad    q5  q95 rhat ess_bulk ess_tail
#>   alpha    0.38   0.37 0.21 0.21  0.02 0.73 1.00     3722     2486
#>   beta[2] -0.27  -0.27 0.22 0.23 -0.64 0.10 1.00     3988     2991

# include all variables but only certain summaries
fit$summary(NULL, c("mean", "sd"))
#> # A tibble: 105 × 3
#>    variable      mean     sd
#>    <chr>        <dbl>  <dbl>
#>  1 lp__       -66.0   1.43  
#>  2 alpha        0.375 0.215 
#>  3 beta[1]     -0.661 0.249 
#>  4 beta[2]     -0.270 0.223 
#>  5 beta[3]      0.671 0.271 
#>  6 log_lik[1]  -0.517 0.0991
#>  7 log_lik[2]  -0.406 0.149 
#>  8 log_lik[3]  -0.499 0.217 
#>  9 log_lik[4]  -0.452 0.152 
#> 10 log_lik[5]  -1.18  0.285 
#> # ℹ 95 more rows

# can use functions created from formulas
# for example, calculate Pr(beta > 0)
fit$summary("beta", prob_gt_0 = ~ mean(. > 0))
#> # A tibble: 3 × 2
#>   variable prob_gt_0
#>   <chr>        <dbl>
#> 1 beta[1]      0.002
#> 2 beta[2]      0.118
#> 3 beta[3]      0.994

# can combine user-specified functions with
# the default summary functions
fit$summary(variables = c("alpha", "beta"),
  posterior::default_summary_measures()[1:4],
  quantiles = ~ quantile2(., probs = c(0.025, 0.975)),
  posterior::default_convergence_measures()
  )
#> # A tibble: 4 × 10
#>   variable   mean median    sd   mad    q2.5  q97.5  rhat ess_bulk ess_tail
#>   <chr>     <dbl>  <dbl> <dbl> <dbl>   <dbl>  <dbl> <dbl>    <dbl>    <dbl>
#> 1 alpha     0.375  0.373 0.215 0.215 -0.0399  0.801  1.00    3722.    2487.
#> 2 beta[1]  -0.661 -0.655 0.249 0.251 -1.16   -0.186  1.00    4411.    2979.
#> 3 beta[2]  -0.270 -0.270 0.223 0.227 -0.703   0.163  1.00    3989.    2992.
#> 4 beta[3]   0.671  0.668 0.271 0.271  0.143   1.21   1.00    3720.    2845.

# the functions need to calculate the appropriate
# value for a matrix input
fit$summary(variables = "alpha", dim)
#> # A tibble: 1 × 3
#>   variable dim.1 dim.2
#>   <chr>    <int> <int>
#> 1 alpha     1000     4

# the usual [stats::var()] is therefore not directly suitable as it
# will produce a covariance matrix unless the data is converted to a vector
fit$print(c("alpha", "beta"), var2 = ~var(as.vector(.x)))
#>  variable var2
#>   alpha   0.05
#>   beta[1] 0.06
#>   beta[2] 0.05
#>   beta[3] 0.07

# }
```
