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
#>    variable      mean  median    sd   mad       q5      q95  rhat ess_bulk
#>    <chr>        <dbl>   <dbl> <dbl> <dbl>    <dbl>    <dbl> <dbl>    <dbl>
#>  1 lp__       -66.0   -65.6   1.49  1.28  -68.9    -64.3    1.00     2006.
#>  2 alpha        0.384   0.385 0.221 0.215   0.0305   0.755  1.00     4659.
#>  3 beta[1]     -0.670  -0.668 0.251 0.254  -1.08    -0.262  1.00     4238.
#>  4 beta[2]     -0.273  -0.264 0.231 0.224  -0.652    0.0966 1.000    3780.
#>  5 beta[3]      0.693   0.685 0.265 0.262   0.267    1.14   1.00     3543.
#>  6 log_lik[1]  -0.514  -0.509 0.101 0.100  -0.691   -0.359  1.00     4523.
#>  7 log_lik[2]  -0.397  -0.380 0.141 0.136  -0.653   -0.199  1.00     4695.
#>  8 log_lik[3]  -0.494  -0.461 0.222 0.206  -0.901   -0.204  1.00     4190.
#>  9 log_lik[4]  -0.449  -0.431 0.154 0.148  -0.728   -0.230  1.00     3304.
#> 10 log_lik[5]  -1.20   -1.18  0.280 0.270  -1.68    -0.765  1.00     4394.
#> # ℹ 95 more rows
#> # ℹ 1 more variable: ess_tail <dbl>
fit$print()
#>    variable   mean median   sd  mad     q5    q95 rhat ess_bulk ess_tail
#>  lp__       -65.98 -65.63 1.49 1.28 -68.91 -64.26 1.00     2006     2684
#>  alpha        0.38   0.39 0.22 0.21   0.03   0.75 1.00     4659     2805
#>  beta[1]     -0.67  -0.67 0.25 0.25  -1.08  -0.26 1.00     4238     2806
#>  beta[2]     -0.27  -0.26 0.23 0.22  -0.65   0.10 1.00     3780     2929
#>  beta[3]      0.69   0.69 0.27 0.26   0.27   1.14 1.00     3542     2884
#>  log_lik[1]  -0.51  -0.51 0.10 0.10  -0.69  -0.36 1.00     4522     2955
#>  log_lik[2]  -0.40  -0.38 0.14 0.14  -0.65  -0.20 1.00     4694     3119
#>  log_lik[3]  -0.49  -0.46 0.22 0.21  -0.90  -0.20 1.00     4189     2836
#>  log_lik[4]  -0.45  -0.43 0.15 0.15  -0.73  -0.23 1.00     3303     2996
#>  log_lik[5]  -1.20  -1.18 0.28 0.27  -1.68  -0.77 1.00     4393     2965
#> 
#>  # showing 10 of 105 rows (change via 'max_rows' argument or 'cmdstanr_max_rows' option)
fit$print(max_rows = 2) # same as print(fit, max_rows = 2)
#>  variable   mean median   sd  mad     q5    q95 rhat ess_bulk ess_tail
#>     lp__  -65.98 -65.63 1.49 1.28 -68.91 -64.26 1.00     2006     2684
#>     alpha   0.38   0.39 0.22 0.21   0.03   0.75 1.00     4659     2805
#> 
#>  # showing 2 of 105 rows (change via 'max_rows' argument or 'cmdstanr_max_rows' option)

# include only certain variables
fit$summary("beta")
#> # A tibble: 3 × 10
#>   variable   mean median    sd   mad     q5     q95  rhat ess_bulk ess_tail
#>   <chr>     <dbl>  <dbl> <dbl> <dbl>  <dbl>   <dbl> <dbl>    <dbl>    <dbl>
#> 1 beta[1]  -0.670 -0.668 0.251 0.254 -1.08  -0.262  1.00     4238.    2806.
#> 2 beta[2]  -0.273 -0.264 0.231 0.224 -0.652  0.0966 1.000    3780.    2930.
#> 3 beta[3]   0.693  0.685 0.265 0.262  0.267  1.14   1.00     3543.    2884.
fit$print(c("alpha", "beta[2]"))
#>  variable  mean median   sd  mad    q5  q95 rhat ess_bulk ess_tail
#>   alpha    0.38   0.39 0.22 0.21  0.03 0.75 1.00     4659     2805
#>   beta[2] -0.27  -0.26 0.23 0.22 -0.65 0.10 1.00     3780     2929

# include all variables but only certain summaries
fit$summary(NULL, c("mean", "sd"))
#> # A tibble: 105 × 3
#>    variable      mean    sd
#>    <chr>        <dbl> <dbl>
#>  1 lp__       -66.0   1.49 
#>  2 alpha        0.384 0.221
#>  3 beta[1]     -0.670 0.251
#>  4 beta[2]     -0.273 0.231
#>  5 beta[3]      0.693 0.265
#>  6 log_lik[1]  -0.514 0.101
#>  7 log_lik[2]  -0.397 0.141
#>  8 log_lik[3]  -0.494 0.222
#>  9 log_lik[4]  -0.449 0.154
#> 10 log_lik[5]  -1.20  0.280
#> # ℹ 95 more rows

# can use functions created from formulas
# for example, calculate Pr(beta > 0)
fit$summary("beta", prob_gt_0 = ~ mean(. > 0))
#> # A tibble: 3 × 2
#>   variable prob_gt_0
#>   <chr>        <dbl>
#> 1 beta[1]    0.00325
#> 2 beta[2]    0.116  
#> 3 beta[3]    0.998  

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
#> 1 alpha     0.384  0.385 0.221 0.215 -0.0482  0.823 1.00     4659.    2806.
#> 2 beta[1]  -0.670 -0.668 0.251 0.254 -1.18   -0.187 1.00     4238.    2806.
#> 3 beta[2]  -0.273 -0.264 0.231 0.224 -0.737   0.182 1.000    3780.    2930.
#> 4 beta[3]   0.693  0.685 0.265 0.262  0.183   1.25  1.00     3543.    2884.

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
