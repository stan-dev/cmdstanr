# Extract posterior draws

Extract draws or point estimates from fitted model objects using formats
provided by the posterior package. Depending on the fitting method,
these are posterior draws from MCMC, approximate posterior draws from
variational inference, Laplace approximation, or Pathfinder, standalone
generated quantities, or a point estimate from optimization.

The variables include the parameters, transformed parameters, and
generated quantities from the Stan program as well as `lp__`, the target
log density evaluated by Stan, up to an additive constant. See
[`$lp()`](https://mc-stan.org/cmdstanr/pr/1348/reference/fit-method-lp.md)
for details.

## Usage

``` r
draws(
  variables = NULL,
  inc_warmup = FALSE,
  format = getOption("cmdstanr_draws_format")
)
```

## Arguments

- variables:

  (character vector) Optionally, the names of the variables (parameters,
  transformed parameters, and generated quantities) to read in.

  - If `NULL` (the default) then all variables are included.

  - If an empty string (`variables=""`) then none are included.

  - For non-scalar variables all elements or specific elements can be
    selected:

    - `variables = "theta"` selects all elements of `theta`;

    - `variables = c("theta[1]", "theta[3]")` selects only the 1st and
      3rd elements.

- inc_warmup:

  (logical) Should warmup draws be included? Defaults to `FALSE`.
  Ignored except when used with
  [CmdStanMCMC](https://mc-stan.org/cmdstanr/pr/1348/reference/CmdStanMCMC.md)
  objects.

- format:

  (string) The format of the returned draws or point estimates. Must be
  a valid format from the posterior package. The defaults are the
  following.

  - For sampling and generated quantities the default is
    [`"draws_array"`](https://mc-stan.org/posterior/reference/draws_array.html).
    This format keeps the chains separate. To combine the chains use any
    of the other formats (e.g. `"draws_matrix"`).

  - For point estimates from optimization and approximate draws from
    variational inference, Laplace approximation, and Pathfinder the
    default is
    [`"draws_matrix"`](https://mc-stan.org/posterior/reference/draws_matrix.html).

  To use a different format it can be specified as the full name of the
  format from the posterior package (e.g. `format = "draws_df"`) or
  omitting the `"draws_"` prefix (e.g. `format = "df"`).

  **Changing the default format**: To change the default format for an
  entire R session use `options(cmdstanr_draws_format = format)`, where
  `format` is the name (in quotes) of a valid format from the posterior
  package. For example `options(cmdstanr_draws_format = "draws_df")`
  will change the default to a data frame.

  **Note about efficiency**: for sampling and generated quantities,
  `"draws_array"` is the format the draws are read into, so it is the
  cheapest in time and memory. The other formats are converted from it
  and need at least one more copy of the draws, `"draws_list"` and
  `"draws_df"` the most. To save memory read only the variables you need
  with the `variables` argument.

## Value

Depends on the value of `format`. The defaults are:

- For
  [MCMC](https://mc-stan.org/cmdstanr/pr/1348/reference/model-method-sample.md),
  a 3-D
  [`draws_array`](https://mc-stan.org/posterior/reference/draws_array.html)
  object (iteration x chain x variable).

- For standalone [generated
  quantities](https://mc-stan.org/cmdstanr/pr/1348/reference/model-method-generate-quantities.md),
  a 3-D
  [`draws_array`](https://mc-stan.org/posterior/reference/draws_array.html)
  object (iteration x chain x variable).

- For [variational
  inference](https://mc-stan.org/cmdstanr/pr/1348/reference/model-method-variational.md)
  and [Laplace
  approximation](https://mc-stan.org/cmdstanr/pr/1348/reference/model-method-laplace.md),
  a 2-D
  [`draws_matrix`](https://mc-stan.org/posterior/reference/draws_matrix.html)
  object (draw x variable). An additional variable `lp_approx__`
  containing the log density of the corresponding approximation is also
  included.

- For
  [Pathfinder](https://mc-stan.org/cmdstanr/pr/1348/reference/model-method-pathfinder.md),
  a 2-D
  [`draws_matrix`](https://mc-stan.org/posterior/reference/draws_matrix.html)
  object (draw x variable). Additional variables `lp_approx__` and
  `path__` are also included, with `path__` identifying the path
  associated with each draw.

- For
  [optimization](https://mc-stan.org/cmdstanr/pr/1348/reference/model-method-optimize.md),
  a 1-row
  [`draws_matrix`](https://mc-stan.org/posterior/reference/draws_matrix.html)
  with one column per variable. These are *not* actually draws, just
  point estimates stored in the `draws_matrix` format. See
  [`$mle()`](https://mc-stan.org/cmdstanr/pr/1348/reference/fit-method-mle.md)
  to extract them as a numeric vector.

## Examples

``` r
# \dontrun{
# logistic regression with intercept alpha and coefficients beta
fit <- cmdstanr_example("logistic", method = "sample")

# returned as 3-D array (see ?posterior::draws_array)
draws <- fit$draws()
dim(draws)
#> [1] 1000    4  105
str(draws)
#>  'draws_array' num [1:1000, 1:4, 1:105] -64.8 -64.4 -64.7 -66.1 -66.5 ...
#>  - attr(*, "dimnames")=List of 3
#>   ..$ iteration: chr [1:1000] "1" "2" "3" "4" ...
#>   ..$ chain    : chr [1:4] "1" "2" "3" "4"
#>   ..$ variable : chr [1:105] "lp__" "alpha" "beta[1]" "beta[2]" ...

# can easily convert to other formats (data frame, matrix, list)
# using the posterior package
head(posterior::as_draws_matrix(draws))
#> # A draws_matrix: 6 iterations, 1 chains, and 105 variables
#>     variable
#> draw lp__ alpha beta[1] beta[2] beta[3] log_lik[1] log_lik[2] log_lik[3]
#>    1  -65 0.537   -0.67  -0.085    0.80      -0.44      -0.34      -0.28
#>    2  -64 0.177   -0.57  -0.306    0.69      -0.61      -0.34      -0.60
#>    3  -65 0.610   -0.71  -0.182    0.68      -0.41      -0.43      -0.32
#>    4  -66 0.726   -0.46  -0.404    0.91      -0.43      -0.46      -0.45
#>    5  -67 0.013   -0.61  -0.124    0.26      -0.63      -0.44      -0.57
#>    6  -65 0.271   -0.62  -0.391    0.44      -0.56      -0.50      -0.67
#> # ... with 97 more variables

# or can specify 'format' argument to avoid manual conversion
# matrix format combines all chains
draws <- fit$draws(format = "matrix")
head(draws)
#> # A draws_matrix: 6 iterations, 1 chains, and 105 variables
#>     variable
#> draw lp__ alpha beta[1] beta[2] beta[3] log_lik[1] log_lik[2] log_lik[3]
#>    1  -65 0.537   -0.67  -0.085    0.80      -0.44      -0.34      -0.28
#>    2  -64 0.177   -0.57  -0.306    0.69      -0.61      -0.34      -0.60
#>    3  -65 0.610   -0.71  -0.182    0.68      -0.41      -0.43      -0.32
#>    4  -66 0.726   -0.46  -0.404    0.91      -0.43      -0.46      -0.45
#>    5  -67 0.013   -0.61  -0.124    0.26      -0.63      -0.44      -0.57
#>    6  -65 0.271   -0.62  -0.391    0.44      -0.56      -0.50      -0.67
#> # ... with 97 more variables

# can select specific parameters
fit$draws("alpha")
#> # A draws_array: 1000 iterations, 4 chains, and 1 variables
#> , , variable = alpha
#> 
#>          chain
#> iteration     1    2    3      4
#>         1 0.537 0.10 0.34 -0.085
#>         2 0.177 0.41 0.59  0.102
#>         3 0.610 0.33 0.19  0.656
#>         4 0.726 0.40 0.52 -0.188
#>         5 0.013 0.16 0.22  0.833
#> 
#> # ... with 995 more iterations
fit$draws("beta")  # selects entire vector beta
#> # A draws_array: 1000 iterations, 4 chains, and 3 variables
#> , , variable = beta[1]
#> 
#>          chain
#> iteration     1     2      3     4
#>         1 -0.67 -0.86 -0.329 -0.60
#>         2 -0.57 -0.70 -0.920 -0.52
#>         3 -0.71 -0.54 -0.082 -0.83
#>         4 -0.46 -0.94 -0.848 -0.77
#>         5 -0.61 -0.89 -0.517 -0.46
#> 
#> , , variable = beta[2]
#> 
#>          chain
#> iteration      1     2      3     4
#>         1 -0.085 -0.32 -0.208 -0.18
#>         2 -0.306 -0.50 -0.179 -0.14
#>         3 -0.182 -0.53 -0.366 -0.42
#>         4 -0.404 -0.17 -0.026 -0.34
#>         5 -0.124 -0.51 -0.539 -0.31
#> 
#> , , variable = beta[3]
#> 
#>          chain
#> iteration    1    2    3    4
#>         1 0.80 0.46 0.50 0.65
#>         2 0.69 0.91 1.09 0.75
#>         3 0.68 0.81 0.25 0.64
#>         4 0.91 0.67 0.65 0.69
#>         5 0.26 0.58 0.55 1.03
#> 
#> # ... with 995 more iterations
fit$draws(c("alpha", "beta[2]"))
#> # A draws_array: 1000 iterations, 4 chains, and 2 variables
#> , , variable = alpha
#> 
#>          chain
#> iteration     1    2    3      4
#>         1 0.537 0.10 0.34 -0.085
#>         2 0.177 0.41 0.59  0.102
#>         3 0.610 0.33 0.19  0.656
#>         4 0.726 0.40 0.52 -0.188
#>         5 0.013 0.16 0.22  0.833
#> 
#> , , variable = beta[2]
#> 
#>          chain
#> iteration      1     2      3     4
#>         1 -0.085 -0.32 -0.208 -0.18
#>         2 -0.306 -0.50 -0.179 -0.14
#>         3 -0.182 -0.53 -0.366 -0.42
#>         4 -0.404 -0.17 -0.026 -0.34
#>         5 -0.124 -0.51 -0.539 -0.31
#> 
#> # ... with 995 more iterations

# can be passed directly to bayesplot plotting functions
bayesplot::color_scheme_set("brightblue")
bayesplot::mcmc_dens(fit$draws(c("alpha", "beta")))

bayesplot::mcmc_scatter(fit$draws(c("beta[1]", "beta[2]")), alpha = 0.3)



# example using variational inference
fit <- cmdstanr_example("logistic", method = "variational")
head(fit$draws("beta")) # a matrix by default
#> # A draws_matrix: 6 iterations, 1 chains, and 3 variables
#>     variable
#> draw beta[1] beta[2] beta[3]
#>    1   -0.43  -0.509    0.34
#>    2   -0.58   0.087    0.36
#>    3   -0.34  -0.209    0.46
#>    4   -0.91  -0.689    1.26
#>    5   -0.47  -0.349    0.66
#>    6   -0.35  -0.314    0.93
head(fit$draws("beta", format = "df"))
#> # A draws_df: 6 iterations, 1 chains, and 3 variables
#>   beta[1] beta[2] beta[3]
#> 1   -0.43  -0.509    0.34
#> 2   -0.58   0.087    0.36
#> 3   -0.34  -0.209    0.46
#> 4   -0.91  -0.689    1.26
#> 5   -0.47  -0.349    0.66
#> 6   -0.35  -0.314    0.93
#> # ... hidden reserved variables {'.chain', '.iteration', '.draw'}
# }
```
