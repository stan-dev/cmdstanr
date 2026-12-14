# Fit models for use in examples

Fit models for use in examples

## Usage

``` r
cmdstanr_example(
  example = c("logistic", "schools", "schools_ncp"),
  method = c("sample", "optimize", "laplace", "variational", "pathfinder", "diagnose"),
  ...,
  quiet = TRUE,
  force_recompile = getOption("cmdstanr_force_recompile", default = FALSE)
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

  Passed to the
  [\$compile()](https://mc-stan.org/cmdstanr/pr/1348/reference/model-method-compile.md)
  method.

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
#>    variable      mean  median     sd   mad       q5      q95  rhat ess_bulk
#>    <chr>        <dbl>   <dbl>  <dbl> <dbl>    <dbl>    <dbl> <dbl>    <dbl>
#>  1 lp__       -66.0   -65.7   1.41   1.25  -68.8    -64.3    1.00     1127.
#>  2 alpha        0.379   0.371 0.221  0.227   0.0253   0.743  1.000    2113.
#>  3 beta[1]     -0.670  -0.672 0.247  0.249  -1.08    -0.256  1.00     2292.
#>  4 beta[2]     -0.275  -0.275 0.224  0.223  -0.658    0.0757 1.000    1864.
#>  5 beta[3]      0.677   0.669 0.268  0.263   0.254    1.13   1.000    1815.
#>  6 log_lik[1]  -0.516  -0.511 0.0997 0.101  -0.688   -0.364  0.999    2157.
#>  7 log_lik[2]  -0.403  -0.390 0.146  0.145  -0.672   -0.203  1.00     2133.
#>  8 log_lik[3]  -0.499  -0.465 0.219  0.204  -0.905   -0.205  1.00     2133.
#>  9 log_lik[4]  -0.449  -0.430 0.149  0.147  -0.717   -0.241  1.00     1848.
#> 10 log_lik[5]  -1.18   -1.15  0.286  0.289  -1.69    -0.750  1.00     2161.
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
#>  5 beta[3]       0.649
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
#>  1 lp__        -66.4   -66.1   1.77  1.59  -69.7    -64.3  
#>  2 lp_approx__  -2.08   -1.78  1.44  1.29   -4.75    -0.363
#>  3 alpha         0.427   0.427 0.241 0.249   0.0180   0.811
#>  4 beta[1]      -0.678  -0.680 0.213 0.223  -1.02    -0.330
#>  5 beta[2]      -0.324  -0.326 0.295 0.300  -0.804    0.170
#>  6 beta[3]       0.670   0.658 0.276 0.268   0.214    1.12 
#>  7 log_lik[1]   -0.501  -0.492 0.107 0.105  -0.696   -0.343
#>  8 log_lik[2]   -0.436  -0.408 0.175 0.156  -0.760   -0.201
#>  9 log_lik[3]   -0.539  -0.489 0.288 0.272  -1.08    -0.173
#> 10 log_lik[4]   -0.453  -0.418 0.173 0.167  -0.777   -0.222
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
#> Warning: 86 of 4000 (2.0%) transitions ended with a divergence.
#> See https://mc-stan.org/misc/warnings for details.
#> Warning: 2 of 4 chains had an E-BFMI less than 0.3.
#> See https://mc-stan.org/misc/warnings for details.
fit_schools_mcmc$summary()
#> # A tibble: 11 × 10
#>    variable   mean median    sd   mad      q5   q95  rhat ess_bulk ess_tail
#>    <chr>     <dbl>  <dbl> <dbl> <dbl>   <dbl> <dbl> <dbl>    <dbl>    <dbl>
#>  1 lp__     -58.3  -58.8   5.53  5.32 -66.9   -47.6  1.03     129.     54.9
#>  2 mu         6.36   6.43  4.30  4.13  -0.806  13.3  1.01     981.   1647. 
#>  3 tau        5.53   4.70  3.75  3.42   1.03   12.8  1.03     136.     52.5
#>  4 theta[1]   9.43   8.49  7.12  6.21  -0.535  22.4  1.01    1145.   1668. 
#>  5 theta[2]   6.86   6.78  5.59  5.13  -2.53   16.2  1.01    1561.   2012. 
#>  6 theta[3]   5.25   5.64  7.13  5.98  -7.16   15.7  1.01    1576.   2392. 
#>  7 theta[4]   6.56   6.63  6.02  5.45  -3.47   16.3  1.01    1564.   1942. 
#>  8 theta[5]   4.36   4.93  5.84  5.30  -5.95   13.0  1.00    1266.   1816. 
#>  9 theta[6]   5.23   5.57  6.05  5.22  -5.29   14.6  1.00    1480.   2195. 
#> 10 theta[7]   9.01   8.37  6.22  5.53  -0.116  20.4  1.01     921.   1648. 
#> 11 theta[8]   6.92   6.60  7.03  5.94  -4.84   19.0  1.01    1797.   2105. 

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
fit_schools_ncp_mcmc$summary()
#> # A tibble: 19 × 10
#>    variable          mean   median    sd   mad        q5    q95  rhat ess_bulk
#>    <chr>            <dbl>    <dbl> <dbl> <dbl>     <dbl>  <dbl> <dbl>    <dbl>
#>  1 lp__         -46.8     -46.5    2.43  2.33  -51.3     -43.4  1.00     1494.
#>  2 mu             6.44      6.47   4.13  4.00   -0.563    13.2  1.00     2857.
#>  3 tau            4.80      3.97   3.74  3.54    0.408    11.9  1.00     1978.
#>  4 theta_raw[1]   0.382     0.413  0.962 0.936  -1.24      1.93 1.000    3866.
#>  5 theta_raw[2]   0.0590    0.0745 0.902 0.869  -1.43      1.52 1.00     4806.
#>  6 theta_raw[3]  -0.146    -0.139  0.946 0.928  -1.71      1.40 1.00     3499.
#>  7 theta_raw[4]   0.00587   0.0128 0.894 0.889  -1.46      1.44 1.00     3853.
#>  8 theta_raw[5]  -0.281    -0.285  0.894 0.891  -1.72      1.20 1.00     3821.
#>  9 theta_raw[6]  -0.159    -0.143  0.918 0.901  -1.66      1.35 1.00     4295.
#> 10 theta_raw[7]   0.354     0.387  0.944 0.913  -1.18      1.87 1.00     3724.
#> 11 theta_raw[8]   0.0737    0.0826 0.951 0.950  -1.49      1.65 1.00     3815.
#> 12 theta[1]       8.98      8.31   6.73  5.85   -0.627    21.1  1.00     3493.
#> 13 theta[2]       6.73      6.61   5.57  5.16   -2.25     15.8  1.00     4377.
#> 14 theta[3]       5.46      5.75   6.42  5.67   -5.60     15.3  1.00     3726.
#> 15 theta[4]       6.54      6.54   5.55  5.03   -2.37     15.6  1.00     4349.
#> 16 theta[5]       4.80      5.20   5.57  5.19   -5.31     13.2  1.000    3805.
#> 17 theta[6]       5.51      5.85   5.85  5.32   -4.43     14.6  1.00     4086.
#> 18 theta[7]       8.76      8.28   5.94  5.23    0.00215  19.2  1.00     3711.
#> 19 theta[8]       6.95      6.73   6.47  5.42   -3.25     17.5  1.00     3301.
#> # ℹ 1 more variable: ess_tail <dbl>

# optimization fails for hierarchical model
cmdstanr_example("schools", "optimize", quiet = FALSE)
#> Initial log joint probability = -60.3846 
#>     Iter      log prob        ||dx||      ||grad||       alpha      alpha0  # evals  Notes  
#>       99       111.533      0.204472   1.62779e+09      0.9799      0.9799      169    
#>     Iter      log prob        ||dx||      ||grad||       alpha      alpha0  # evals  Notes  
#>      181       242.889      0.131171   1.31911e+16       1e-12       0.001      368  LS failed, Hessian reset  
#> Chain 1 Optimization terminated with error: 
#> Chain 1   Line search failed to achieve a sufficient decrease, no more progress can be made
#> Warning: Fitting finished unexpectedly! Use the $output() method for more information.
#> Finished in  0.1 seconds.
#> Error: Fitting failed. Unable to print.
# }
```
