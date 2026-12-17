# Working with posteriors

``` r

library(cmdstanr)
library(posterior)
library(ggplot2)
theme_set(bayesplot::theme_default())
```

## Summary statistics

We can easily customize the summary statistics reported by `$summary()`
and `$print()`.

``` r

fit <- cmdstanr_example("schools_ncp", method = "sample")
fit$summary()
```

    # A tibble: 19 × 10
       variable     mean   median    sd   mad      q5    q95  rhat ess_bulk ess_tail
       <chr>       <dbl>    <dbl> <dbl> <dbl>   <dbl>  <dbl> <dbl>    <dbl>    <dbl>
     1 lp__     -46.9    -46.6    2.40  2.37  -51.2   -43.4  1.00     1509.    2654.
     2 mu         6.46     6.46   4.17  4.12   -0.259  13.1  1.00     3478.    2378.
     3 tau        4.75     3.95   3.73  3.41    0.370  11.9  1.00     1867.    1670.
     4 theta_r…   0.371    0.382  0.970 0.950  -1.23    1.93 1.00     4493.    2855.
     5 theta_r…   0.0551   0.0573 0.924 0.930  -1.46    1.59 1.00     4633.    2844.
     6 theta_r…  -0.145   -0.146  0.918 0.873  -1.67    1.38 1.00     4740.    3026.
     7 theta_r…   0.0360   0.0411 0.901 0.878  -1.48    1.54 1.000    4068.    2554.
     8 theta_r…  -0.291   -0.291  0.906 0.867  -1.80    1.22 1.00     4203.    2937.
     9 theta_r…  -0.0983  -0.118  0.925 0.920  -1.58    1.44 1.00     4550.    2706.
    10 theta_r…   0.369    0.389  0.934 0.905  -1.23    1.87 1.000    4373.    3083.
    11 theta_r…   0.0566   0.0467 0.961 0.937  -1.57    1.62 1.00     4866.    2921.
    12 theta[1]   8.95     8.30   6.73  5.88   -0.374  21.1  1.00     3944.    2763.
    13 theta[2]   6.84     6.71   5.50  5.20   -1.59   15.9  1.000    4937.    3297.
    14 theta[3]   5.48     5.78   6.19  5.37   -5.01   14.8  1.00     4652.    3059.
    15 theta[4]   6.66     6.54   5.59  5.15   -2.15   16.0  1.00     4866.    3418.
    16 theta[5]   4.82     5.09   5.51  4.99   -4.81   13.2  1.00     4784.    3514.
    17 theta[6]   5.83     5.90   5.62  5.22   -3.33   14.7  1.00     4742.    3416.
    18 theta[7]   8.79     8.21   6.01  5.34   -0.104  19.4  1.00     5103.    3469.
    19 theta[8]   6.89     6.74   6.58  5.71   -3.45   17.8  1.000    4325.    2946.

By default, all variables are summarized with the following functions:

``` r

posterior::default_summary_measures()
```

    [1] "mean"      "median"    "sd"        "mad"       "quantile2"

To change the variables summarized, use the `variables` argument:

``` r

fit$summary(variables = c("mu", "tau", "theta"))
```

    # A tibble: 10 × 10
       variable  mean median    sd   mad     q5   q95  rhat ess_bulk ess_tail
       <chr>    <dbl>  <dbl> <dbl> <dbl>  <dbl> <dbl> <dbl>    <dbl>    <dbl>
     1 mu        6.46   6.46  4.17  4.12 -0.259  13.1 1.00     3478.    2378.
     2 tau       4.75   3.95  3.73  3.41  0.370  11.9 1.00     1867.    1670.
     3 theta[1]  8.95   8.30  6.73  5.88 -0.374  21.1 1.00     3944.    2763.
     4 theta[2]  6.84   6.71  5.50  5.20 -1.59   15.9 1.000    4937.    3297.
     5 theta[3]  5.48   5.78  6.19  5.37 -5.01   14.8 1.00     4652.    3059.
     6 theta[4]  6.66   6.54  5.59  5.15 -2.15   16.0 1.00     4866.    3418.
     7 theta[5]  4.82   5.09  5.51  4.99 -4.81   13.2 1.00     4784.    3514.
     8 theta[6]  5.83   5.90  5.62  5.22 -3.33   14.7 1.00     4742.    3416.
     9 theta[7]  8.79   8.21  6.01  5.34 -0.104  19.4 1.00     5103.    3469.
    10 theta[8]  6.89   6.74  6.58  5.71 -3.45   17.8 1.000    4325.    2946.

We can also change which functions are used:

``` r

fit$summary(variables = c("mu", "tau"), mean, sd)
```

    # A tibble: 2 × 3
      variable  mean    sd
      <chr>    <dbl> <dbl>
    1 mu        6.46  4.17
    2 tau       4.75  3.73

To summarize all variables with non-default functions, it is necessary
to explicitly set the `variables` argument, either to `NULL` or the full
vector of variable names.

``` r

fit$summary(variables = NULL, "mean", "median")
```

    # A tibble: 19 × 3
       variable         mean   median
       <chr>           <dbl>    <dbl>
     1 lp__         -46.9    -46.6   
     2 mu             6.46     6.46  
     3 tau            4.75     3.95  
     4 theta_raw[1]   0.371    0.382 
     5 theta_raw[2]   0.0551   0.0573
     6 theta_raw[3]  -0.145   -0.146 
     7 theta_raw[4]   0.0360   0.0411
     8 theta_raw[5]  -0.291   -0.291 
     9 theta_raw[6]  -0.0983  -0.118 
    10 theta_raw[7]   0.369    0.389 
    11 theta_raw[8]   0.0566   0.0467
    12 theta[1]       8.95     8.30  
    13 theta[2]       6.84     6.71  
    14 theta[3]       5.48     5.78  
    15 theta[4]       6.66     6.54  
    16 theta[5]       4.82     5.09  
    17 theta[6]       5.83     5.90  
    18 theta[7]       8.79     8.21  
    19 theta[8]       6.89     6.74  

Summary functions can be specified by character string, function, or
using a formula (or anything else supported by
[`rlang::as_function()`](https://rlang.r-lib.org/reference/as_function.html)).
If these arguments are named, those names will be used in the tibble
output. If the summary results are named they will take precedence.

``` r

my_sd <- function(x) c(My_SD = sd(x))
fit$summary(
  c("mu", "tau"), 
  MEAN = mean, 
  "median",
  my_sd,
  ~quantile(.x, probs = c(0.1, 0.9)),
  Minimum = function(x) min(x)
)        
```

    # A tibble: 2 × 7
      variable  MEAN median My_SD `10%` `90%`  Minimum
      <chr>    <dbl>  <dbl> <dbl> <dbl> <dbl>    <dbl>
    1 mu        6.46   6.46  4.17 1.29   11.7 -10.3   
    2 tau       4.75   3.95  3.73 0.792  10.0   0.0146

Arguments to all summary functions can also be specified with `.args`.

``` r

fit$summary(c("mu", "tau"), quantile, .args = list(probs = c(0.025, 0.05, 0.95, 0.975)))
```

    # A tibble: 2 × 5
      variable `2.5%`   `5%` `95%` `97.5%`
      <chr>     <dbl>  <dbl> <dbl>   <dbl>
    1 mu       -1.89  -0.259  13.1    14.5
    2 tau       0.195  0.370  11.9    14.1

Each summary function is applied separately to each variable and
receives a matrix whose rows are saved iterations and whose columns are
chains.

``` r

fit$summary(variables = "theta", dim, colMeans)
```

    # A tibble: 8 × 7
      variable dim.1 dim.2   `1`   `2`   `3`   `4`
      <chr>    <dbl> <dbl> <dbl> <dbl> <dbl> <dbl>
    1 theta[1]  1000     4  9.34  8.79  8.96  8.70
    2 theta[2]  1000     4  6.88  6.83  6.94  6.71
    3 theta[3]  1000     4  5.53  5.41  5.24  5.74
    4 theta[4]  1000     4  6.83  6.71  6.58  6.51
    5 theta[5]  1000     4  4.89  4.79  4.72  4.91
    6 theta[6]  1000     4  5.85  5.75  5.98  5.73
    7 theta[7]  1000     4  8.78  8.80  8.74  8.85
    8 theta[8]  1000     4  7.16  6.80  6.78  6.82

For this reason users may have unexpected results if they use
[`stats::var()`](https://rdrr.io/r/stats/cor.html) directly, as it will
return a covariance matrix. An alternative is the
[`distributional::variance()`](https://pkg.mitchelloharawild.com/distributional/reference/variance.html)
function, which can also be accessed via
[`posterior::variance()`](https://pkg.mitchelloharawild.com/distributional/reference/variance.html).

``` r

fit$summary(c("mu", "tau"), posterior::variance, ~var(as.vector(.x)))
```

    # A tibble: 2 × 3
      variable `posterior::variance` `~var(as.vector(.x))`
      <chr>                    <dbl>                 <dbl>
    1 mu                        17.4                  17.4
    2 tau                       13.9                  13.9

Summary functions need not return numeric values when used with
`$summary()`. The `$print()` method requires numeric summary columns
because it rounds them to the requested number of digits.

``` r

strict_pos <- function(x) if (all(x > 0)) "yes" else "no"
fit$summary(variables = c("mu", "tau", "theta"), "Strictly Positive" = strict_pos)
```

    # A tibble: 10 × 2
       variable `Strictly Positive`
       <chr>    <chr>              
     1 mu       no                 
     2 tau      yes                
     3 theta[1] no                 
     4 theta[2] no                 
     5 theta[3] no                 
     6 theta[4] no                 
     7 theta[5] no                 
     8 theta[6] no                 
     9 theta[7] no                 
    10 theta[8] no                 

``` r

# fit$print(variables = NULL, "Strictly Positive" = strict_pos)
```

For more information, see
[`posterior::summarise_draws()`](https://mc-stan.org/posterior/reference/draws_summary.html),
which is called internally by `$summary()`.

## Extracting posterior draws/samples

The
[`$draws()`](https://mc-stan.org/cmdstanr/reference/fit-method-draws.html)
method extracts draws in formats provided by the
[**posterior**](https://mc-stan.org/posterior/) package. The [*Getting
started with
CmdStanR*](https://mc-stan.org/cmdstanr/articles/cmdstanr.html#extracting-draws)
vignette introduces the most commonly used formats and how to convert
between them.

``` r

fit$draws("mu")
```

    # A draws_array: 1000 iterations, 4 chains, and 1 variables
    , , variable = mu

             chain
    iteration   1    2    3    4
            1 3.9  5.3 10.9 11.0
            2 2.8  2.5 -9.0  5.9
            3 9.8  4.0 -6.3 13.2
            4 2.4 10.1  7.3  2.0
            5 6.4 12.7  8.1  2.1

    # ... with 995 more iterations

``` r

fit$draws("theta")
```

    # A draws_array: 1000 iterations, 4 chains, and 8 variables
    , , variable = theta[1]

             chain
    iteration    1    2    3    4
            1  3.6  5.4 14.4  7.8
            2  6.4  1.9  8.1  5.9
            3 10.0 22.8 16.8 13.4
            4  4.0  2.6 13.7  2.0
            5  8.4 18.0  6.9  1.4

    , , variable = theta[2]

             chain
    iteration    1    2    3    4
            1 12.1  2.9 16.6 -3.6
            2  6.9  3.1 -5.8  6.1
            3  1.1  7.7  8.4 13.0
            4 10.1  6.7  7.4  2.0
            5  5.0 15.6 -2.4  3.1

    , , variable = theta[3]

             chain
    iteration    1   2   3     4
            1  2.3 5.6  23  2.28
            2  0.6 2.0 -13  6.52
            3 11.8 6.7 -11 12.85
            4  1.8 7.1   9  2.67
            5  7.5 5.6   9  0.98

    , , variable = theta[4]

             chain
    iteration   1   2     3    4
            1 5.9 8.7  9.46  4.6
            2 2.8 2.5  0.72  6.8
            3 9.1 7.1  9.35 13.2
            4 5.5 8.1 10.16  2.1
            5 5.6 8.6  5.59  2.0

    # ... with 995 more iterations, and 4 more variables

``` r

fit$draws(c("mu", "theta[1]"), format = "df")
```

    # A draws_df: 1000 iterations, 4 chains, and 2 variables
         mu theta[1]
    1   3.9      3.6
    2   2.8      6.4
    3   9.8     10.0
    4   2.4      4.0
    5   6.4      8.4
    6   2.7      3.8
    7   8.0      9.5
    8  12.9     12.4
    9  11.8     11.8
    10  1.2      1.7
    # ... with 3990 more draws
    # ... hidden reserved variables {'.chain', '.iteration', '.draw'}

For MCMC fits, `inc_warmup = TRUE` includes warmup draws, but only if
`save_warmup = TRUE` was specified when fitting the model.

For more ways to manipulate draws, see the **posterior** package
[vignettes](https://mc-stan.org/posterior/articles/index.html) and
[documentation](https://mc-stan.org/posterior/reference/index.html).

### Structured draws similar to `rstan::extract()`

The **posterior** package provides two useful ways to work with
variables while preserving their original dimensions.

[`posterior::extract_list_of_variable_arrays()`](https://mc-stan.org/posterior/reference/extract_list_of_variable_arrays.html)
returns a named list containing one array per variable. Setting
`with_chains = FALSE` combines the chains, giving the same general
structure as the list returned by `rstan::extract()`:

``` r

draw_arrays <- extract_list_of_variable_arrays(
  fit$draws(),
  variables = c("mu", "theta"),
  with_chains = FALSE
)
str(draw_arrays)
```

    List of 2
     $ mu   : num [1:4000, 1] 3.88 2.83 9.77 2.43 6.37 ...
      ..- attr(*, "dimnames")=List of 2
      .. ..$ : chr [1:4000] "1" "2" "3" "4" ...
      .. ..$ : NULL
     $ theta: num [1:4000, 1:8] 3.57 6.45 9.96 3.98 8.43 ...
      ..- attr(*, "dimnames")=List of 2
      .. ..$ : chr [1:4000] "1" "2" "3" "4" ...
      .. ..$ : NULL

``` r

dim(draw_arrays$theta)
```

    [1] 4000    8

The first dimension of each array indexes draws, and any remaining
dimensions match the dimensions of the corresponding Stan variable.

Alternatively, the **posterior** package’s `rvar` format represents each
variable as a multidimensional random variable, with its posterior draws
handled behind the scenes:

``` r

draws_rvars <- as_draws_rvars(
  fit$draws(c("mu", "theta"))
)
theta_rvar <- draws_rvars$theta

# Compute the difference for every draw using natural vector indexing
# The posterior draws are handled automatically
theta_difference <- theta_rvar[1] - theta_rvar[2]
theta_difference
```

    rvar<1000,4>[1] mean ± sd:
    [1] 2.1 ± 7.2 

``` r

hist(
  draws_of(theta_difference),
  main = "Difference between theta[1] and theta[2]",
  xlab = "theta[1] - theta[2]"
)
```

![](posterior_files/figure-html/structured-draws-1.png)

``` r

# Direct access to the underlying draws is also available with posterior::draws_of
theta_array <- draws_of(theta_rvar)
dim(theta_array)
```

    [1] 4000    8

The object `theta_rvar` behaves like the vector declared in the Stan
program. `theta_array` provides direct access to its underlying draws,
with the first dimension indexing draws. See the [`rvar`
vignette](https://mc-stan.org/posterior/articles/rvar.html) for details.

### Plotting the draws of a vector

Because `theta_array` has draws in the first dimension and the vector
index (the eight schools) in the second, we can reshape it into a long
data frame and overlay the individual draws.

``` r

theta_plot <- draw_arrays$theta

theta_df <- data.frame(
  .draw = rep(seq_len(nrow(theta_plot)), times = ncol(theta_plot)),
  school = rep(seq_len(ncol(theta_plot)), each = nrow(theta_plot)),
  theta = c(theta_plot)
)

ggplot(theta_df, aes(school, theta, group = .draw)) +
  geom_line(alpha = 0.01)
```

![](posterior_files/figure-html/vector-draws-plot-1.png)

The reshaping above uses only base R. Tidyverse users can produce the
same plot directly from the draws data frame (`format = "df"`) with
[`tidyr::pivot_longer()`](https://tidyr.tidyverse.org/reference/pivot_longer.html),
extracting the vector index from variable names like `theta[1]`:

``` r

fit$draws("theta", format = "df") |>
  tidyr::pivot_longer(
    cols = dplyr::starts_with("theta"),
    names_to = "school",
    names_transform = readr::parse_number,
    values_to = "theta"
  ) |>
  ggplot(aes(school, theta, group = .draw)) +
  geom_line(alpha = 0.01)
```

Here `school` is simply the index into the `theta` vector. In many
models the vector index corresponds to a meaningful covariate, for
example the time points of a time series. In that case you can replace
`school` with the associated covariate values to plot each draw as a
function of that covariate.
