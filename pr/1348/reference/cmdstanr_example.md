# Fit models for use in examples

Fit models for use in examples

## Usage

``` r
cmdstanr_example(
  example = c("logistic", "schools", "schools_ncp"),
  method = c("sample", "optimize", "laplace", "variational", "pathfinder", "diagnose"),
  ...,
  quiet = TRUE,
  force_recompile = NULL
)

print_example_program(example = c("logistic", "schools", "schools_ncp"))
```

## Arguments

- example:

  (string) The name of the example. The currently available examples are

  - `"logistic"`: logistic regression with intercept and 3 predictors.

  - `"schools"`: the so-called "eight schools" model, a hierarchical
    meta-analysis. Fitting this model will result in warnings about
    divergences.

  - `"schools_ncp"`: non-centered parameterization of the "eight
    schools" model that fixes the problem with divergences.

  To print the Stan code for a given `example` use
  `print_example_program(example)`.

- method:

  (string) The fitting method to use. One of `"sample"`, `"optimize"`,
  `"laplace"`, `"variational"`, `"pathfinder"`, or `"diagnose"`. The
  default is `"sample"` (MCMC).

- ...:

  Arguments passed to the chosen `method`. See the help pages for the
  individual methods for details.

- quiet:

  (logical) If `TRUE` (the default) then fitting the model is wrapped in
  [`utils::capture.output()`](https://rdrr.io/r/utils/capture.output.html).

- force_recompile:

  Passed to
  [`cmdstan_model()`](https://mc-stan.org/cmdstanr/pr/1348/reference/cmdstan_model.md).

## Value

`cmdstanr_example()` returns the fitted model object from the selected
`method`. `print_example_program()` invisibly returns `NULL` after
printing the Stan code.

## See also

[`cmdstan_model()`](https://mc-stan.org/cmdstanr/pr/1348/reference/cmdstan_model.md)
for fitting your own Stan programs and
[`print_stan_file()`](https://mc-stan.org/cmdstanr/pr/1348/reference/print_stan_file.md)
for displaying Stan source files

## Examples

``` r
# \dontrun{
print_example_program("logistic")
#> data {
#>   int<lower=0> N;
#>   int<lower=0> K;
#>   array[N] int<lower=0, upper=1> y;
#>   matrix[N, K] X;
#> }
#> parameters {
#>   real alpha;
#>   vector[K] beta;
#> }
#> model {
#>   target += normal_lpdf(alpha | 0, 1);
#>   target += normal_lpdf(beta | 0, 1);
#>   target += bernoulli_logit_glm_lpmf(y | X, alpha, beta);
#> }
#> generated quantities {
#>   vector[N] log_lik;
#>   for (n in 1 : N) {
#>     log_lik[n] = bernoulli_logit_lpmf(y[n] | alpha + X[n] * beta);
#>   }
#> }
fit_logistic_mcmc <- cmdstanr_example("logistic", chains = 2)
fit_logistic_mcmc$summary()
#> # A tibble: 105 × 10
#>    variable      mean  median     sd    mad       q5     q95  rhat ess_bulk
#>    <chr>        <dbl>   <dbl>  <dbl>  <dbl>    <dbl>   <dbl> <dbl>    <dbl>
#>  1 lp__       -65.9   -65.6   1.43   1.19   -68.8    -64.3   1.00      979.
#>  2 alpha        0.381   0.380 0.213  0.211    0.0313   0.732 1.01     2117.
#>  3 beta[1]     -0.666  -0.654 0.246  0.247   -1.08    -0.273 1.00     2140.
#>  4 beta[2]     -0.273  -0.274 0.225  0.212   -0.650    0.104 1.00     2060.
#>  5 beta[3]      0.685   0.680 0.275  0.275    0.240    1.13  1.000    1871.
#>  6 log_lik[1]  -0.515  -0.509 0.0957 0.0954  -0.682   -0.372 1.01     2178.
#>  7 log_lik[2]  -0.402  -0.380 0.150  0.145   -0.674   -0.191 1.000    2223.
#>  8 log_lik[3]  -0.495  -0.458 0.213  0.187   -0.918   -0.208 1.00     2215.
#>  9 log_lik[4]  -0.449  -0.434 0.148  0.146   -0.720   -0.237 1.00     1876.
#> 10 log_lik[5]  -1.19   -1.16  0.285  0.281   -1.70    -0.762 1.00     2289.
#> # ℹ 95 more rows
#> # ℹ 1 more variable: ess_tail <dbl>

fit_logistic_optim <- cmdstanr_example("logistic", method = "optimize")
fit_logistic_optim$summary()
#> # A tibble: 105 × 2
#>    variable   estimate
#>    <chr>         <dbl>
#>  1 lp__        -63.9  
#>  2 alpha         0.364
#>  3 beta[1]      -0.632
#>  4 beta[2]      -0.259
#>  5 beta[3]       0.648
#>  6 log_lik[1]   -0.515
#>  7 log_lik[2]   -0.394
#>  8 log_lik[3]   -0.469
#>  9 log_lik[4]   -0.442
#> 10 log_lik[5]   -1.14 
#> # ℹ 95 more rows

fit_logistic_vb <- cmdstanr_example("logistic", method = "variational")
fit_logistic_vb$summary()
#> # A tibble: 106 × 7
#>    variable       mean  median    sd   mad       q5     q95
#>    <chr>         <dbl>   <dbl> <dbl> <dbl>    <dbl>   <dbl>
#>  1 lp__        -66.5   -66.0   1.84  1.62  -70.0    -64.3  
#>  2 lp_approx__  -2.09   -1.73  1.50  1.36   -4.88    -0.337
#>  3 alpha         0.375   0.369 0.266 0.247  -0.0664   0.818
#>  4 beta[1]      -0.643  -0.636 0.245 0.251  -1.03    -0.252
#>  5 beta[2]      -0.274  -0.271 0.255 0.261  -0.679    0.137
#>  6 beta[3]       0.699   0.684 0.285 0.294   0.253    1.18 
#>  7 log_lik[1]   -0.524  -0.516 0.117 0.112  -0.718   -0.348
#>  8 log_lik[2]   -0.404  -0.385 0.169 0.161  -0.709   -0.172
#>  9 log_lik[3]   -0.512  -0.468 0.251 0.226  -0.974   -0.189
#> 10 log_lik[4]   -0.448  -0.426 0.164 0.166  -0.747   -0.221
#> # ℹ 96 more rows

print_example_program("schools")
#> data {
#>   int<lower=1> J;
#>   vector<lower=0>[J] sigma;
#>   vector[J] y;
#> }
#> parameters {
#>   real mu;
#>   real<lower=0> tau;
#>   vector[J] theta;
#> }
#> model {
#>   target += normal_lpdf(tau | 0, 10);
#>   target += normal_lpdf(mu | 0, 10);
#>   target += normal_lpdf(theta | mu, tau);
#>   target += normal_lpdf(y | theta, sigma);
#> }
fit_schools_mcmc <- cmdstanr_example("schools")
#> Warning: 141 of 4000 (3.5%) transitions ended with a divergence.
#> See https://mc-stan.org/misc/warnings for details.
#> Warning: 1 of 4 chains had an E-BFMI less than 0.3.
#> See https://mc-stan.org/misc/warnings for details.
fit_schools_mcmc$summary()
#> # A tibble: 11 × 10
#>    variable   mean median    sd   mad     q5   q95  rhat ess_bulk ess_tail
#>    <chr>     <dbl>  <dbl> <dbl> <dbl>  <dbl> <dbl> <dbl>    <dbl>    <dbl>
#>  1 lp__     -58.4  -58.9   5.36  5.45 -66.4  -49.5  1.06     78.5    150. 
#>  2 mu         6.37   6.51  4.31  4.27  -1.18  13.2  1.04    143.     111. 
#>  3 tau        5.50   4.82  3.60  3.54   1.07  12.1  1.07     64.2     56.8
#>  4 theta[1]   9.36   8.64  7.41  6.26  -1.71  22.9  1.04     89.2     63.1
#>  5 theta[2]   6.80   6.78  5.81  5.50  -3.02  16.3  1.03    167.     210. 
#>  6 theta[3]   5.29   5.77  6.94  6.43  -6.31  16.3  1.01    420.    1962. 
#>  7 theta[4]   6.50   6.66  6.02  5.66  -3.33  16.2  1.02    250.     199. 
#>  8 theta[5]   4.30   4.63  5.91  5.73  -5.59  13.3  1.01    663.    1963. 
#>  9 theta[6]   5.16   5.50  6.12  5.87  -4.76  14.5  1.01    376.    2346. 
#> 10 theta[7]   9.11   8.75  6.37  5.72  -1.19  20.4  1.04     93.4    145. 
#> 11 theta[8]   6.98   6.86  7.00  6.33  -3.55  18.6  1.01    397.    2113. 

print_example_program("schools_ncp")
#> data {
#>   int<lower=1> J;
#>   vector<lower=0>[J] sigma;
#>   vector[J] y;
#> }
#> parameters {
#>   real mu;
#>   real<lower=0> tau;
#>   vector[J] theta_raw;
#> }
#> transformed parameters {
#>   vector[J] theta = mu + tau * theta_raw;
#> }
#> model {
#>   target += normal_lpdf(tau | 0, 10);
#>   target += normal_lpdf(mu | 0, 10);
#>   target += normal_lpdf(theta_raw | 0, 1);
#>   target += normal_lpdf(y | theta, sigma);
#> }
fit_schools_ncp_mcmc <- cmdstanr_example("schools_ncp")
#> Warning: 1 of 4000 (0.0%) transitions ended with a divergence.
#> See https://mc-stan.org/misc/warnings for details.
fit_schools_ncp_mcmc$summary()
#> # A tibble: 19 × 10
#>    variable          mean   median    sd   mad       q5    q95  rhat ess_bulk
#>    <chr>            <dbl>    <dbl> <dbl> <dbl>    <dbl>  <dbl> <dbl>    <dbl>
#>  1 lp__         -46.8     -46.5    2.45  2.32  -51.5    -43.3  1.00     1553.
#>  2 mu             6.47      6.53   4.10  4.14   -0.343   13.3  1.00     2781.
#>  3 tau            4.82      4.10   3.63  3.51    0.373   11.8  1.00     1893.
#>  4 theta_raw[1]   0.390     0.403  0.974 0.967  -1.21     2.01 1.00     3412.
#>  5 theta_raw[2]   0.0222    0.0428 0.919 0.885  -1.50     1.48 1.00     3948.
#>  6 theta_raw[3]  -0.140    -0.141  0.952 0.909  -1.69     1.45 1.00     3616.
#>  7 theta_raw[4]  -0.00447   0.0166 0.900 0.873  -1.49     1.45 1.00     3730.
#>  8 theta_raw[5]  -0.297    -0.286  0.899 0.849  -1.77     1.17 1.000    3503.
#>  9 theta_raw[6]  -0.144    -0.146  0.897 0.884  -1.62     1.32 1.000    3659.
#> 10 theta_raw[7]   0.375     0.387  0.925 0.920  -1.20     1.89 1.00     3440.
#> 11 theta_raw[8]   0.0615    0.0485 0.953 0.960  -1.46     1.60 1.00     3745.
#> 12 theta[1]       9.17      8.30   6.87  6.02   -0.373   21.9  1.00     3336.
#> 13 theta[2]       6.70      6.67   5.56  5.37   -2.44    15.7  1.00     4187.
#> 14 theta[3]       5.38      5.85   6.59  5.57   -6.53    14.9  1.00     3199.
#> 15 theta[4]       6.51      6.60   5.59  5.22   -2.56    15.5  1.000    3944.
#> 16 theta[5]       4.77      5.10   5.57  5.17   -5.00    13.3  1.00     3926.
#> 17 theta[6]       5.54      5.84   5.65  5.27   -4.13    14.1  1.000    3740.
#> 18 theta[7]       8.90      8.33   6.05  5.66   -0.0152  19.4  1.00     3525.
#> 19 theta[8]       6.80      6.73   6.49  5.61   -3.69    17.5  1.00     3413.
#> # ℹ 1 more variable: ess_tail <dbl>

# optimization fails for hierarchical model
cmdstanr_example("schools", "optimize", quiet = FALSE)
#> Initial log joint probability = -56.7189 
#>     Iter      log prob        ||dx||      ||grad||       alpha      alpha0  # evals  Notes  
#>       99       131.373     0.0961608   8.99455e+09      0.2878      0.2878      179    
#>     Iter      log prob        ||dx||      ||grad||       alpha      alpha0  # evals  Notes  
#>      178        249.35     0.0630119   3.81936e+16       1e-12       0.001      371  LS failed, Hessian reset  
#> Chain 1 Optimization terminated with error: 
#> Chain 1   Line search failed to achieve a sufficient decrease, no more progress can be made
#> Warning: Fitting finished unexpectedly! Use the $output() method for more information.
#> Finished in  0.1 seconds.
#> Error: Optimization failed. There is no output to read.
# }
```
