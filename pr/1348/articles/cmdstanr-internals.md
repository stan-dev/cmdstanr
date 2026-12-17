# How does CmdStanR work?

## Introduction

This vignette is intended to be read after the [*Getting started with
CmdStanR*](https://mc-stan.org/cmdstanr/articles/cmdstanr.html)
vignette. Please read that first for important background. In this
document we provide additional details about compiling models, passing
in data, and how CmdStan output is saved and read back into R. We will
only use the `$sample()` method in examples, but all model fitting
methods work in a similar way under the hood.

If you are developing a package that uses CmdStanR, see the
recommendations in the **Developing using CmdStanR** section.

``` r

library(cmdstanr)
check_cmdstan_toolchain(quiet = TRUE)
```

## Compilation

### Compiling a Stan program

The
[`cmdstan_model()`](https://mc-stan.org/cmdstanr/pr/1348/reference/cmdstan_model.md)
function creates a new `CmdStanModel` object, which stores the path to a
Stan program as well as the path to a compiled executable.

``` r

# Copy the example to the temporary directory so the vignette doesn't modify
# the CmdStan installation
example_stan_file <- file.path(
  cmdstan_path(), "examples", "bernoulli", "bernoulli.stan"
)
stan_file <- file.path(tempdir(), "bernoulli.stan")
invisible(file.copy(example_stan_file, stan_file))

# Compile the model
mod <- cmdstan_model(stan_file)
mod$print()
```

    data {
      int<lower=0> N;
      array[N] int<lower=0, upper=1> y;
    }
    parameters {
      real<lower=0, upper=1> theta;
    }
    model {
      theta ~ beta(1, 1); // uniform prior on interval 0,1
      y ~ bernoulli(theta);
    }

``` r

mod$stan_file()
```

    [1] "/tmp/RtmpWfqL7J/bernoulli.stan"

``` r

mod$exe_file()
```

    [1] "/tmp/RtmpWfqL7J/bernoulli"

Subsequently, if you create a `CmdStanModel` object from the same Stan
file then compilation will be skipped (assuming the file hasn’t
changed).

``` r

mod <- cmdstan_model(stan_file)
```

[`cmdstan_model()`](https://mc-stan.org/cmdstanr/pr/1348/reference/cmdstan_model.md)
builds the executable before it returns, or reuses one that is already
up to date. The arguments that configure the build are passed to
[`cmdstan_model()`](https://mc-stan.org/cmdstanr/pr/1348/reference/cmdstan_model.md)
directly, including `include_paths`, `cpp_options`, and various other
arguments. See
[`?cmdstan_model`](https://mc-stan.org/cmdstanr/pr/1348/reference/cmdstan_model.md)
for details.

``` r

mod <- cmdstan_model(
  stan_file,
  include_paths = "paths/to/directories/with/included/files",
  user_header = "path/to/header/file.hpp",
  cpp_options = list(stan_threads = TRUE)
)
```

### Compiling without a model object

[`compile_stan_file()`](https://mc-stan.org/cmdstanr/pr/1348/reference/cmdstan_model.md)
runs the same build as
[`cmdstan_model()`](https://mc-stan.org/cmdstanr/pr/1348/reference/cmdstan_model.md)
but returns the path to the executable instead of a `CmdStanModel`
object. The path can be given to `cmdstan_model(exe_file = )` later,
which uses the executable as it is. One use case for this is an R
package that compiles its Stan programs when it is installed and loads
them when it runs.

``` r

unlink(mod$exe_file())
exe_file <- compile_stan_file(stan_file)
exe_file
```

    [1] "/tmp/RtmpWfqL7J/bernoulli"

``` r

mod_from_exe <- cmdstan_model(exe_file = exe_file)
```

The [`unlink()`](https://rdrr.io/r/base/unlink.html) call above deleted
the executable that `mod` was created with, and
[`compile_stan_file()`](https://mc-stan.org/cmdstanr/pr/1348/reference/cmdstan_model.md)
built a new one in its place. A `CmdStanModel` object only runs the
executable it was created with, so `mod` would now refuse to run and,
since the rest of this vignette uses `mod`, we recreate it here. Since
the executable is up to date, it does not compile again.

``` r

mod <- cmdstan_model(stan_file)
```

### Pedantic check

CmdStanR will always check that your Stan program does not contain any
invalid syntax but with `pedantic` mode enabled the check will also warn
you about other potential issues in your model, for example:

- Distribution usage issues: distribution arguments do not match the
  distribution specification, or some specific distribution is used in
  an inadvisable way.
- Unused parameter: a parameter is defined but does not contribute to
  target.
- Large or small constant in a distribution: very large or very small
  constants are used as distribution arguments.
- Control flow depends on a parameter: branching control flow (like
  if/else) depends on a parameter value.
- Parameter has multiple tildes: a parameter is on the left-hand side of
  multiple tildes (i.e., multiple `~` symbols).
- Parameter has zero or multiple priors: a parameter has zero or more
  than one prior distribution.
- Variable is used before assignment: a variable is used before being
  assigned a value.
- Strict or nonsensical parameter bounds: a parameter is given
  questionable bounds.
- Nonlinear transformations: a nonlinear transformation on the left-hand
  side of a sampling statement may require a Jacobian adjustment.

For the latest information on the checks performed in pedantic mode see
the [Pedantic mode
section](https://mc-stan.org/docs/stan-users-guide/using-stanc.html#pedantic-mode)
in the Stan User’s Guide.

Pedantic mode is available when compiling the model or when using the
separate `$check_syntax()` method of a `CmdStanModel` object. Internally
this corresponds to setting the stanc (Stan transpiler) option
`warn-pedantic`. Here we demonstrate pedantic mode with a Stan program
that is syntactically correct but is missing a lower bound and a prior
for a parameter.

``` r

stan_file_pedantic <- write_stan_file("
data {
  int N;
  array[N] int y;
}
parameters {
  // should have <lower=0> but omitting to demonstrate pedantic mode
  real lambda;
}
model {
  y ~ poisson(lambda);
}
")
```

To turn on pedantic mode, set `pedantic = TRUE` in the call to
[`cmdstan_model()`](https://mc-stan.org/cmdstanr/pr/1348/reference/cmdstan_model.md).

``` r
mod_pedantic <- cmdstan_model(stan_file_pedantic, pedantic = TRUE)
Warning in '/tmp/RtmpWfqL7J/model_287cd4f50e093cb87805d29fd774bdf8.stan', line 8, column 2 to column 14:
    The parameter lambda has no priors. This means either no prior is
    provided, or the prior(s) depend on data variables. In the later case,
    this may be a false positive.
Warning in '/tmp/RtmpWfqL7J/model_287cd4f50e093cb87805d29fd774bdf8.stan', line 11, column 14 to column 20:
    A poisson distribution is given parameter lambda as a rate parameter
    (argument 1), but lambda was not constrained to be strictly positive.
```

To turn on pedantic mode separately from compilation use the `pedantic`
argument to the `$check_syntax()` method.

``` r
mod_pedantic$check_syntax(pedantic = TRUE)
Warning in '/tmp/RtmpWfqL7J/model_287cd4f50e093cb87805d29fd774bdf8.stan', line 8, column 2 to column 14:
    The parameter lambda has no priors. This means either no prior is
    provided, or the prior(s) depend on data variables. In the later case,
    this may be a false positive.
Warning in '/tmp/RtmpWfqL7J/model_287cd4f50e093cb87805d29fd774bdf8.stan', line 11, column 14 to column 20:
    A poisson distribution is given parameter lambda as a rate parameter
    (argument 1), but lambda was not constrained to be strictly positive.
Stan program is syntactically correct
```

To check a program without compiling it, which is much faster, use
[`check_syntax_stan_file()`](https://mc-stan.org/cmdstanr/pr/1348/reference/model-method-check_syntax.md)
on the file itself.

``` r
check_syntax_stan_file(stan_file_pedantic, pedantic = TRUE)
Warning in '/tmp/RtmpWfqL7J/model_287cd4f50e093cb87805d29fd774bdf8.stan', line 8, column 2 to column 14:
    The parameter lambda has no priors. This means either no prior is
    provided, or the prior(s) depend on data variables. In the later case,
    this may be a false positive.
Warning in '/tmp/RtmpWfqL7J/model_287cd4f50e093cb87805d29fd774bdf8.stan', line 11, column 14 to column 20:
    A poisson distribution is given parameter lambda as a rate parameter
    (argument 1), but lambda was not constrained to be strictly positive.
Stan program is syntactically correct
```

### Stan model variables

You can obtain the names, types and dimensions of the data, parameters,
transformed parameters and generated quantities variables of a Stan
model using the `$variables()` method of the `CmdStanModel` object, or
with
[`variables_stan_file()`](https://mc-stan.org/cmdstanr/pr/1348/reference/model-method-variables.md)
on the file itself when there is no need to compile the program, as in
the case below.

``` r

stan_file_variables <- write_stan_file("
data {
  int<lower=1> J;
  vector<lower=0>[J] sigma;
  vector[J] y;
}
parameters {
  real mu;
  real<lower=0> tau;
  vector[J] theta_raw;
}
transformed parameters {
  vector[J] theta = mu + tau * theta_raw;
}
model {
  target += normal_lpdf(tau | 0, 10);
  target += normal_lpdf(mu | 0, 10);
  target += normal_lpdf(theta_raw | 0, 1);
  target += normal_lpdf(y | theta, sigma);
}
")
variables <- variables_stan_file(stan_file_variables)
```

The result is a list with `data`, `parameters`, `transformed_parameters`
and `generated_quantities` elements, each corresponding to variables in
their respective block of the program. Transformed data variables are
not listed as they are not used in the model’s input or output.

``` r

names(variables)
```

    [1] "parameters"             "included_files"         "data"                  
    [4] "transformed_parameters" "generated_quantities"  

``` r

names(variables$data)
```

    [1] "J"     "sigma" "y"    

``` r

names(variables$parameters)
```

    [1] "mu"        "tau"       "theta_raw"

``` r

names(variables$transformed_parameters)
```

    [1] "theta"

``` r

names(variables$generated_quantities)
```

    character(0)

Each variable is represented as a list containing the type information
(`real`, `int` or `complex`, or for a tuple a list of its elements’
entries) and the number of dimensions. Here “number of dimensions” means
the number of indexing dimensions in the declared Stan variable (scalar
= 0, vector = 1, matrix = 2, etc.). See
[`?variables`](https://mc-stan.org/cmdstanr/pr/1348/reference/model-method-variables.md)
for more details.

``` r

variables$data$J
```

    $type
    [1] "int"

    $dimensions
    [1] 0

``` r

variables$data$sigma
```

    $type
    [1] "real"

    $dimensions
    [1] 1

``` r

variables$parameters$tau
```

    $type
    [1] "real"

    $dimensions
    [1] 0

``` r

variables$transformed_parameters$theta
```

    $type
    [1] "real"

    $dimensions
    [1] 1

### Executable location

By default, the executable is created in the same directory as the file
containing the Stan program. You can also specify a different location
with the `dir` argument.

``` r

mod <- cmdstan_model(stan_file, dir = "path/to/directory/for/executable")
```

### The build record

Starting with v1.0, CmdStanR writes a hidden JSON file next to the
executable so it can tell whether a rebuild is needed. The file records
how the executable was built: the Stan file and the files it includes,
the options passed to stanc and make, the CmdStan installation, and a
hash of the executable itself. The file is named after the executable,
so `bernoulli` is described by `.bernoulli.cmdstanr.json`.

``` r

list.files(
  dirname(mod$exe_file()), pattern = "bernoulli.*cmdstanr.json", all.files = TRUE
)
```

    [1] ".bernoulli.cmdstanr.json"

The `$build_info()` method reads the record back. The standalone
[`stan_build_info()`](https://mc-stan.org/cmdstanr/pr/1348/reference/stan_build_info.md)
function does the same for a path to an executable when you don’t have a
model object. When there is no usable record it says why and reports
only what the executable says about itself.

``` r

mod$build_info()
```

    Build record: available
    Reported features:
      stan_threads: FALSE
      stan_mpi: FALSE
      stan_opencl: FALSE
      stan_no_range_checks: FALSE
      stan_version: 2.40.0
    Configuration:
      cpp_options: none
      stanc_options: none
      stanc_options_from_make: none
      include_paths: none
    Dependencies:
      stan_file: /tmp/RtmpWfqL7J/bernoulli.stan
      make_local: /home/runner/.cmdstan/cmdstan-2.40.0/make/local
    CmdStan 2.40.0 at /home/runner/.cmdstan/cmdstan-2.40.0

``` r

# demonstrating stan_build_info even though we can use mod$build_info()
# since we have the model object available
stan_build_info(mod$exe_file())
```

    Build record: available
    Reported features:
      stan_threads: FALSE
      stan_mpi: FALSE
      stan_opencl: FALSE
      stan_no_range_checks: FALSE
      stan_version: 2.40.0
    Configuration:
      cpp_options: none
      stanc_options: none
      stanc_options_from_make: none
      include_paths: none
    Dependencies:
      stan_file: /tmp/RtmpWfqL7J/bernoulli.stan
      make_local: /home/runner/.cmdstan/cmdstan-2.40.0/make/local
    CmdStan 2.40.0 at /home/runner/.cmdstan/cmdstan-2.40.0

If the directory is under version control, we recommend adding the
record file beside whatever already excludes the executable in
`.gitignore` (the leading dot doesn’t hide the file from git). You can
ignore all record files using `.*.cmdstanr.json` or ignore them
individually by name.

If the directory is inside an R package, we recommend adding a matching
regular expression to `.Rbuildignore`, such as `\..*\.cmdstanr\.json$`.

If you move the executable, move the build record with it. If a build
step copies the executable somewhere else, such as a CI artifact, a
container image or a shared build directory, copy the record with it.

### What the build record does not track

[`cmdstan_model()`](https://mc-stan.org/cmdstanr/pr/1348/reference/cmdstan_model.md)
rebuilds when the record no longer matches the Stan program, the files
it includes, the user header, the build options, `make/local` or the
CmdStan installation. Some things that change a build are not in the
record, so changing them does not automatically trigger a rebuild and
you should manually force recompilation:

- the C++ toolchain
- environment variables the compiler or make reads
- CmdStan or the Stan Math library modified in place
- a makefile that `make/local` includes
- headers that a `user_header` includes

For the last two, the build prints a one-line note when it sees the
`include` line, since it can tell that there is something it does not
track. The note only covers what the scan can see. A header of your own
that the user header includes with angle brackets, as in
`#include <helpers.hpp>` with its directory added through `cpp_options`,
is not noticed, because the scan cannot tell one of your headers from a
standard one like `<vector>` without searching the include path. No note
means nothing was detected, not that every dependency is tracked.

When one of these has changed, pass `force_recompile = TRUE` to
[`cmdstan_model()`](https://mc-stan.org/cmdstanr/pr/1348/reference/cmdstan_model.md)
or set `options(cmdstanr_force_recompile = TRUE)` for the session.

## Processing data

There are three data formats that CmdStanR allows when fitting a model:

- Named list of R objects
- JSON file
- R dump file

### Named list of R objects

Like the RStan interface, CmdStanR accepts a named list of R objects
where the names correspond to variables declared in the data block of
the Stan program. In the Bernoulli model the data is `N`, the number of
data points, and `y` an integer array of observations.

``` r

mod$print()
```

    data {
      int<lower=0> N;
      array[N] int<lower=0, upper=1> y;
    }
    parameters {
      real<lower=0, upper=1> theta;
    }
    model {
      theta ~ beta(1, 1); // uniform prior on interval 0,1
      y ~ bernoulli(theta);
    }

``` r

# data block has 'N' and 'y'
data_list <- list(N = 10, y = c(0,1,0,0,0,0,0,0,0,1))
fit <- mod$sample(data = data_list)
```

Because CmdStan doesn’t accept lists of R objects, CmdStanR will first
write the data to a temporary JSON file using
[`write_stan_json()`](https://mc-stan.org/cmdstanr/pr/1348/reference/write_stan_json.md).
This happens internally, but it is also possible to call
[`write_stan_json()`](https://mc-stan.org/cmdstanr/pr/1348/reference/write_stan_json.md)
directly.

``` r

data_list <- list(N = 10, y = c(0,1,0,0,0,0,0,0,0,1))
json_file <- tempfile(fileext = ".json")
write_stan_json(data_list, json_file)
cat(readLines(json_file), sep = "\n")
```

    {
      "N": 10,
      "y": [0, 1, 0, 0, 0, 0, 0, 0, 0, 1]
    }

### JSON file

If you already have your data in a JSON file you can just pass that file
directly to CmdStanR instead of using a list of R objects. For example,
we could pass in the JSON file we created above using
[`write_stan_json()`](https://mc-stan.org/cmdstanr/pr/1348/reference/write_stan_json.md):

``` r

fit <- mod$sample(data = json_file)
```

### R dump file

CmdStanR also accepts data in the R dump format because CmdStan supports
it. However, JSON is faster for CmdStan to process and is the
recommended file format.

## Writing CmdStan output to CSV

### Default temporary files

``` r

data_list <- list(N = 10, y = c(0,1,0,0,0,0,0,0,0,1))
fit <- mod$sample(data = data_list)
```

When fitting a model, the default behavior is to write the output from
CmdStan to CSV files in a temporary directory.

``` r

fit$output_files()
```

    [1] "/tmp/RtmpWfqL7J/bernoulli-202612172004-01-5bdef0.csv"
    [2] "/tmp/RtmpWfqL7J/bernoulli-202612172004-02-5bdef0.csv"
    [3] "/tmp/RtmpWfqL7J/bernoulli-202612172004-03-5bdef0.csv"
    [4] "/tmp/RtmpWfqL7J/bernoulli-202612172004-04-5bdef0.csv"

These files will be lost if you end your R session or if you remove the
`fit` object and force (or wait for) garbage collection.

``` r

files <- fit$output_files()
file.exists(files)
```

    [1] TRUE TRUE TRUE TRUE

``` r

rm(fit)
gc()
```

              used (Mb) gc trigger  (Mb) max used (Mb)
    Ncells 1297093 69.3    2687927 143.6  1675542 89.5
    Vcells 2229695 17.1    8388608  64.0  5352136 40.9

``` r

file.exists(files)
```

    [1] FALSE FALSE FALSE FALSE

### Non-temporary files

To save these files to a non-temporary location there are two options.
You can either specify the `output_dir` argument to `mod$sample()` or
use `fit$save_output_files()` after fitting the model.

``` r

# see ?save_output_files for info on optional arguments
fit$save_output_files(dir = "path/to/directory")
```

``` r

fit <- mod$sample(
  data = data_list,
  output_dir = "path/to/directory"
)
```

### Compressed files

Set `compress = "gzip"` or `compress = "bzip2"` to have CmdStanR
compress the CSV files after CmdStan finishes writing them, which uses
less disk space. CmdStanR still reads them, but each read first
decompresses a temporary copy, so it is slower than reading plain files.
`fit$save_output_files()` keeps the current compression unless you set
`compress`. The `cmdstanr_compress` option can be used to set the
compression for an entire R session.

``` r

fit <- mod$sample(data = data_list, compress = "gzip")
fit$output_files()
```

## Reading CmdStan output into R

### Lazy CSV reading

With the exception of some diagnostic information, the CSV files are not
read into R until their contents are requested by calling a method that
requires them (e.g., `fit$draws()`, `fit$summary()`, etc.). If we
examine the structure of the `fit` object, notice how the `Private` slot
`draws_` is `NULL`, indicating that the CSV files haven’t yet been read
into R.

``` r

str(fit)
```

    Classes 'CmdStanMCMC', 'CmdStanFit', 'R6' <CmdStanMCMC>
      Inherits from: <CmdStanFit>
      Public:
        clone: function (deep = FALSE) 
        cmdstan_diagnose: function () 
        cmdstan_summary: function (flags = NULL) 
        code: function () 
        command: function () 
        config_files: function (include_failed = FALSE) 
        constrain_variables: function (unconstrained_variables, transformed_parameters = TRUE, 
        data_file: function () 
        diagnostic_summary: function (diagnostics = c("divergences", "treedepth", "ebfmi"), 
        draws: function (variables = NULL, inc_warmup = FALSE, format = getOption("cmdstanr_draws_format", 
        expose_functions: function (global = FALSE, verbose = FALSE, quiet = FALSE) 
        functions: environment
        grad_log_prob: function (unconstrained_variables, jacobian = TRUE) 
        hessian: function (unconstrained_variables, jacobian = TRUE) 
        init: function () 
        init_model_methods: function (data = NULL, seed = 1, verbose = FALSE, quiet = FALSE) 
        initialize: function (runset) 
        inv_metric: function (matrix = TRUE) 
        latent_dynamics_files: function (include_failed = FALSE) 
        log_prob: function (unconstrained_variables, jacobian = TRUE) 
        loo: function (variables = "log_lik", r_eff = FALSE, moment_match = FALSE, 
        lp: function () 
        materialize: function () 
        metadata: function () 
        metric_files: function (include_failed = FALSE) 
        num_chains: function () 
        num_procs: function () 
        output: function (id = NULL) 
        output_files: function (include_failed = FALSE) 
        print: function (variables = NULL, ..., digits = 2, max_rows = getOption("cmdstanr_max_rows", 
        profile_files: function (include_failed = FALSE) 
        profiles: function () 
        return_codes: function () 
        runset: CmdStanRun, R6
        sampler_diagnostics: function (inc_warmup = FALSE, format = getOption("cmdstanr_draws_format", 
        save_config_files: function (dir = ".", basename = NULL, timestamp = TRUE, random = TRUE) 
        save_data_file: function (dir = ".", basename = NULL, timestamp = TRUE, random = TRUE) 
        save_latent_dynamics_files: function (dir = ".", basename = NULL, timestamp = TRUE, random = TRUE, 
        save_metric_files: function (dir = ".", basename = NULL, timestamp = TRUE, random = TRUE) 
        save_object: function (file, format = c("rds", "qs2"), ...) 
        save_output_files: function (dir = ".", basename = NULL, timestamp = TRUE, random = TRUE, 
        save_profile_files: function (dir = ".", basename = NULL, timestamp = TRUE, random = TRUE) 
        summary: function (variables = NULL, ...) 
        time: function () 
        unconstrain_draws: function (files = NULL, draws = NULL, format = getOption("cmdstanr_draws_format", 
        unconstrain_variables: function (variables) 
      Private:
        csv_files_: function () 
        draws_: NULL
        init_: NULL
        inv_metric_: list
        metadata_: list
        model_methods_env_: environment
        profiles_: NULL
        read_csv_: function (variables = NULL, sampler_diagnostics = NULL, format = getOption("cmdstanr_draws_format", 
        return_codes_: 0 0 0 0
        sampler_diagnostics_: 0.69117379 1 0.96416462 0.98726475 0.99236889 0.83382772 ...
        warmup_draws_: NULL
        warmup_sampler_diagnostics_: NULL 

After we call a method that requires the draws then if we reexamine the
structure of the object we will see that the `draws_` slot in `Private`
is no longer empty.

``` r

draws <- fit$draws() # force CSVs to be read into R
str(fit)
```

    Classes 'CmdStanMCMC', 'CmdStanFit', 'R6' <CmdStanMCMC>
      Inherits from: <CmdStanFit>
      Public:
        clone: function (deep = FALSE) 
        cmdstan_diagnose: function () 
        cmdstan_summary: function (flags = NULL) 
        code: function () 
        command: function () 
        config_files: function (include_failed = FALSE) 
        constrain_variables: function (unconstrained_variables, transformed_parameters = TRUE, 
        data_file: function () 
        diagnostic_summary: function (diagnostics = c("divergences", "treedepth", "ebfmi"), 
        draws: function (variables = NULL, inc_warmup = FALSE, format = getOption("cmdstanr_draws_format", 
        expose_functions: function (global = FALSE, verbose = FALSE, quiet = FALSE) 
        functions: environment
        grad_log_prob: function (unconstrained_variables, jacobian = TRUE) 
        hessian: function (unconstrained_variables, jacobian = TRUE) 
        init: function () 
        init_model_methods: function (data = NULL, seed = 1, verbose = FALSE, quiet = FALSE) 
        initialize: function (runset) 
        inv_metric: function (matrix = TRUE) 
        latent_dynamics_files: function (include_failed = FALSE) 
        log_prob: function (unconstrained_variables, jacobian = TRUE) 
        loo: function (variables = "log_lik", r_eff = FALSE, moment_match = FALSE, 
        lp: function () 
        materialize: function () 
        metadata: function () 
        metric_files: function (include_failed = FALSE) 
        num_chains: function () 
        num_procs: function () 
        output: function (id = NULL) 
        output_files: function (include_failed = FALSE) 
        print: function (variables = NULL, ..., digits = 2, max_rows = getOption("cmdstanr_max_rows", 
        profile_files: function (include_failed = FALSE) 
        profiles: function () 
        return_codes: function () 
        runset: CmdStanRun, R6
        sampler_diagnostics: function (inc_warmup = FALSE, format = getOption("cmdstanr_draws_format", 
        save_config_files: function (dir = ".", basename = NULL, timestamp = TRUE, random = TRUE) 
        save_data_file: function (dir = ".", basename = NULL, timestamp = TRUE, random = TRUE) 
        save_latent_dynamics_files: function (dir = ".", basename = NULL, timestamp = TRUE, random = TRUE, 
        save_metric_files: function (dir = ".", basename = NULL, timestamp = TRUE, random = TRUE) 
        save_object: function (file, format = c("rds", "qs2"), ...) 
        save_output_files: function (dir = ".", basename = NULL, timestamp = TRUE, random = TRUE, 
        save_profile_files: function (dir = ".", basename = NULL, timestamp = TRUE, random = TRUE) 
        summary: function (variables = NULL, ...) 
        time: function () 
        unconstrain_draws: function (files = NULL, draws = NULL, format = getOption("cmdstanr_draws_format", 
        unconstrain_variables: function (variables) 
      Private:
        csv_files_: function () 
        draws_: -8.3185164 -6.7572693 -6.9317365 -6.7620212 -6.826149 -6 ...
        init_: NULL
        inv_metric_: list
        metadata_: list
        model_methods_env_: environment
        profiles_: NULL
        read_csv_: function (variables = NULL, sampler_diagnostics = NULL, format = getOption("cmdstanr_draws_format", 
        return_codes_: 0 0 0 0
        sampler_diagnostics_: 0.69117379 1 0.96416462 0.98726475 0.99236889 0.83382772 ...
        warmup_draws_: NULL
        warmup_sampler_diagnostics_: NULL 

For models with many parameters, transformed parameters, or generated
quantities, if only some are requested (e.g., by specifying the
`variables` argument to `fit$draws()`) then CmdStanR will only read in
the requested variables (unless they have already been read in).

### read_cmdstan_csv()

Internally, the
[`read_cmdstan_csv()`](https://mc-stan.org/cmdstanr/pr/1348/reference/read_cmdstan_csv.md)
function is used to read the CmdStan CSV files into R. This function is
exposed to users, so you can also call it directly.

``` r

# see ?read_cmdstan_csv for info on optional arguments controlling
# what information is read in
csv_contents <- read_cmdstan_csv(fit$output_files())
str(csv_contents)
```

    List of 8
     $ metadata                       :List of 42
      ..$ stan_version_major  : num 2
      ..$ stan_version_minor  : num 40
      ..$ stan_version_patch  : num 0
      ..$ start_datetime      : chr "2026-12-17 20:04:31 UTC"
      ..$ method              : chr "sample"
      ..$ save_warmup         : int 0
      ..$ thin                : num 1
      ..$ gamma               : num 0.05
      ..$ kappa               : num 0.75
      ..$ t0                  : num 10
      ..$ init_buffer         : num 75
      ..$ term_buffer         : num 50
      ..$ window              : num 25
      ..$ save_metric         : int 0
      ..$ algorithm           : chr "hmc"
      ..$ engine              : chr "nuts"
      ..$ metric              : chr "diag_e"
      ..$ stepsize_jitter     : num 0
      ..$ num_chains          : int 4
      ..$ id                  : num [1:4] 1 2 3 4
      ..$ init                : num [1:4] 2 2 2 2
      ..$ seed                : num 31749990
      ..$ refresh             : num 100
      ..$ sig_figs            : num 8
      ..$ profile_file        : chr "/tmp/RtmpWfqL7J/bernoulli-profile-202612172004-01-2c6ac0.csv"
      ..$ save_cmdstan_config : int 0
      ..$ stanc_version       : chr "stanc3 v2.40.0"
      ..$ sampler_diagnostics : chr [1:6] "accept_stat__" "stepsize__" "treedepth__" "n_leapfrog__" ...
      ..$ variables           : chr [1:2] "lp__" "theta"
      ..$ step_size_adaptation: num [1:4] 0.906 0.89 0.942 1.225
      ..$ model_name          : chr "bernoulli_model"
      ..$ adapt_engaged       : int 1
      ..$ adapt_delta         : num 0.8
      ..$ max_treedepth       : num 10
      ..$ step_size           : num [1:4] 1 1 1 1
      ..$ iter_warmup         : num 1000
      ..$ iter_sampling       : num 1000
      ..$ threads_per_chain   : num 1
      ..$ time                :'data.frame':    4 obs. of  4 variables:
      .. ..$ chain_id: num [1:4] 1 2 3 4
      .. ..$ warmup  : num [1:4] 0.001 0.001 0.001 0.001
      .. ..$ sampling: num [1:4] 0.002 0.003 0.002 0.002
      .. ..$ total   : num [1:4] 0.003 0.004 0.003 0.003
      ..$ stan_variable_sizes :List of 2
      .. ..$ lp__ : num 1
      .. ..$ theta: num 1
      ..$ stan_variables      : chr [1:2] "lp__" "theta"
      ..$ model_params        : chr [1:2] "lp__" "theta"
     $ time                           :List of 2
      ..$ total : int NA
      ..$ chains:'data.frame':  4 obs. of  4 variables:
      .. ..$ chain_id: num [1:4] 1 2 3 4
      .. ..$ warmup  : num [1:4] 0.001 0.001 0.001 0.001
      .. ..$ sampling: num [1:4] 0.002 0.003 0.002 0.002
      .. ..$ total   : num [1:4] 0.003 0.004 0.003 0.003
     $ inv_metric                     :List of 4
      ..$ 1: num 0.544
      ..$ 2: num 0.559
      ..$ 3: num 0.577
      ..$ 4: num 0.473
     $ step_size                      :List of 4
      ..$ 1: num 0.906
      ..$ 2: num 0.89
      ..$ 3: num 0.942
      ..$ 4: num 1.22
     $ warmup_draws                   : NULL
     $ post_warmup_draws              : 'draws_array' num [1:1000, 1:4, 1:2] -8.32 -6.76 -6.93 -6.76 -6.83 ...
      ..- attr(*, "dimnames")=List of 3
      .. ..$ iteration: chr [1:1000] "1" "2" "3" "4" ...
      .. ..$ chain    : chr [1:4] "1" "2" "3" "4"
      .. ..$ variable : chr [1:2] "lp__" "theta"
     $ warmup_sampler_diagnostics     : NULL
     $ post_warmup_sampler_diagnostics: 'draws_array' num [1:1000, 1:4, 1:6] 0.691 1 0.964 0.987 0.992 ...
      ..- attr(*, "dimnames")=List of 3
      .. ..$ iteration: chr [1:1000] "1" "2" "3" "4" ...
      .. ..$ chain    : chr [1:4] "1" "2" "3" "4"
      .. ..$ variable : chr [1:6] "accept_stat__" "stepsize__" "treedepth__" "n_leapfrog__" ...

### as_cmdstan_fit()

If you need to manually create fitted model objects from CmdStan CSV
files use
[`as_cmdstan_fit()`](https://mc-stan.org/cmdstanr/pr/1348/reference/read_cmdstan_csv.md).

``` r

fit2 <- as_cmdstan_fit(fit$output_files())
```

This is pointless in our case since we have the original `fit` object,
but this function can be used to create fitted model objects
(`CmdStanMCMC`, `CmdStanMLE`, etc.) from CmdStan CSV files.

### Saving and accessing advanced algorithm info (latent dynamics)

If `save_latent_dynamics` is set to `TRUE` when running the `$sample()`
method then additional CSV files are created (one per chain) that
provide access to quantities used under the hood by Stan’s
implementation of dynamic Hamiltonian Monte Carlo.

CmdStanR does not yet provide a special method for processing these
files but they can be read into R using R’s standard CSV reading
functions.

``` r

fit <- mod$sample(data = data_list, save_latent_dynamics = TRUE)
```

``` r

fit$latent_dynamics_files()
```

    [1] "/tmp/RtmpWfqL7J/bernoulli-diagnostic-202612172004-01-056d45.csv"
    [2] "/tmp/RtmpWfqL7J/bernoulli-diagnostic-202612172004-02-056d45.csv"
    [3] "/tmp/RtmpWfqL7J/bernoulli-diagnostic-202612172004-03-056d45.csv"
    [4] "/tmp/RtmpWfqL7J/bernoulli-diagnostic-202612172004-04-056d45.csv"

``` r

# read one of the files in
x <- utils::read.csv(fit$latent_dynamics_files()[1], comment.char = "#")
head(x)
```

           lp__ accept_stat__ stepsize__ treedepth__ n_leapfrog__ divergent__
    1 -7.008987     0.9351203   1.069221           1            3           0
    2 -7.298994     0.8867716   1.069221           1            1           0
    3 -6.828919     1.0000000   1.069221           1            1           0
    4 -6.820246     1.0000000   1.069221           1            1           0
    5 -6.753112     0.9935042   1.069221           2            3           0
    6 -6.897207     0.9607716   1.069221           1            3           0
      energy__      theta    p_theta    g_theta
    1 7.059335 -0.6338942  0.4400416  1.1595367
    2 7.380107 -0.4323240 -0.5585345  1.7228583
    3 7.122194 -0.8360220 -1.0620416  0.6284791
    4 6.850724 -0.8502266  0.3423699  0.5926239
    5 6.854343 -1.1662631  0.6239653 -0.1496267
    6 6.920069 -0.7444520  0.2965216  0.8643766

The column `lp__` is also provided via `fit$draws()`, and the columns
`accept_stat__`, `stepsize__`, `treedepth__`, `n_leapfrog__`,
`divergent__`, and `energy__` are also provided by
`fit$sampler_diagnostics()`, but there are several columns unique to the
latent dynamics file.

``` r

head(x[, c("theta", "p_theta", "g_theta")])
```

           theta    p_theta    g_theta
    1 -0.6338942  0.4400416  1.1595367
    2 -0.4323240 -0.5585345  1.7228583
    3 -0.8360220 -1.0620416  0.6284791
    4 -0.8502266  0.3423699  0.5926239
    5 -1.1662631  0.6239653 -0.1496267
    6 -0.7444520  0.2965216  0.8643766

Our model has a single parameter `theta` and the three columns above
correspond to `theta` in the *unconstrained* space (`theta` on the
constrained space is accessed via `fit$draws()`), the auxiliary momentum
`p_theta`, and the gradient `g_theta`. In general, these three
quantities are recorded for every parameter in the model. Container
parameters are organized into columns for each scalar element in the
unconstrained parameterization. CmdStan uses period-separated indices
for these elements, for example `theta.1`, `p_theta.1`, and `g_theta.1`.
See the [diagnostic CSV output
documentation](https://mc-stan.org/docs/cmdstan-guide/stan_csv_apdx.html#diagnostic-csv-output-file)
for more details.

## Developing using CmdStanR

CmdStanR can of course be used for developing other packages that
require compiling and running Stan models as well as using new or custom
Stan features available through CmdStan. Even though CmdStanR is not
itself on CRAN, it can still be used by packages that are on CRAN.

### Compiling Stan models during package installation

Stan models used by an R package can be compiled at runtime or during
installation from source. Installation-time compilation builds
executables on the installing system so they can be reused without
recompilation at runtime. This is different from including compiled
executables in the source package: compiled artifacts are generally not
portable across platforms, and [CRAN source packages may not contain
binary executable
code](https://cran.r-project.org/web/packages/policies.html).

The [`instantiate`](https://wlandau.github.io/instantiate/) package
provides a current workflow for installation-time compilation. See the
`instantiate` documentation for requirements, limitations, and advice on
preparing for CRAN submission.

### Troubleshooting and debugging

When developing or testing new features it might be useful to have more
information on how CmdStan is called internally and to see more
information printed when compiling or running models. This can be
enabled for an entire R session by setting the option
`"cmdstanr_verbose"` to `TRUE`.

``` r

options(cmdstanr_verbose = TRUE)

mod <- cmdstan_model(stan_file, force_recompile = TRUE)
```

    Recompiling:
      - `force_recompile = TRUE` was supplied

    Running make /tmp/RtmpWfqL7J/model-33b87a1b925b \
      'STANCFLAGS +=  --name=bernoulli_model --filename-in-msg=/tmp/RtmpWfqL7J/bernoulli.stan'

    --- Translating Stan model to C++ code ---
    bin/stanc --name=bernoulli_model --filename-in-msg=/tmp/RtmpWfqL7J/bernoulli.stan --o=/tmp/RtmpWfqL7J/model-33b87a1b925b.hpp /tmp/RtmpWfqL7J/model-33b87a1b925b.stan

    --- Compiling C++ code ---
    g++ -Wno-deprecated-declarations -std=c++17 -pthread -D_REENTRANT -Wno-sign-compare -Wno-ignored-attributes -Wno-class-memaccess      -isystem stan/lib/stan_math/lib/tbb_2020.3/include    -O3 -I src -I stan/src -I stan/lib/rapidjson_1.1.0/ -I lib/CLI11-1.9.1/ -I stan/lib/stan_math/ -isystem stan/lib/stan_math/lib/eigen_5.0.1 -isystem stan/lib/stan_math/lib/boost_1.87.0 -isystem stan/lib/stan_math/lib/sundials_6.1.1/include -isystem stan/lib/stan_math/lib/sundials_6.1.1/src/sundials    -DBOOST_DISABLE_ASSERTS          -c -Wno-ignored-attributes   -x c++ -o /tmp/RtmpWfqL7J/model-33b87a1b925b.o /tmp/RtmpWfqL7J/model-33b87a1b925b.hpp

    --- Linking model ---
    g++ -Wno-deprecated-declarations -std=c++17 -pthread -D_REENTRANT -Wno-sign-compare -Wno-ignored-attributes -Wno-class-memaccess      -isystem stan/lib/stan_math/lib/tbb_2020.3/include    -O3 -I src -I stan/src -I stan/lib/rapidjson_1.1.0/ -I lib/CLI11-1.9.1/ -I stan/lib/stan_math/ -isystem stan/lib/stan_math/lib/eigen_5.0.1 -isystem stan/lib/stan_math/lib/boost_1.87.0 -isystem stan/lib/stan_math/lib/sundials_6.1.1/include -isystem stan/lib/stan_math/lib/sundials_6.1.1/src/sundials    -DBOOST_DISABLE_ASSERTS               -Wl,-L,"/home/runner/.cmdstan/cmdstan-2.40.0/stan/lib/stan_math/lib/tbb"   -Wl,-rpath,"/home/runner/.cmdstan/cmdstan-2.40.0/stan/lib/stan_math/lib/tbb"      /tmp/RtmpWfqL7J/model-33b87a1b925b.o src/cmdstan/main.o       -ltbb   stan/lib/stan_math/lib/sundials_6.1.1/lib/libsundials_nvecserial.a stan/lib/stan_math/lib/sundials_6.1.1/lib/libsundials_cvodes.a stan/lib/stan_math/lib/sundials_6.1.1/lib/libsundials_idas.a stan/lib/stan_math/lib/sundials_6.1.1/lib/libsundials_kinsol.a  stan/lib/stan_math/lib/tbb/libtbb.so.2 -o /tmp/RtmpWfqL7J/model-33b87a1b925b
    rm /tmp/RtmpWfqL7J/model-33b87a1b925b.hpp /tmp/RtmpWfqL7J/model-33b87a1b925b.o
    stan_version_major = 2
    stan_version_minor = 40
    stan_version_patch = 0
    STAN_THREADS=false
    STAN_MPI=false
    STAN_OPENCL=false
    STAN_NO_RANGE_CHECKS=false

``` r

fit <- mod$sample(
  data = data_list,
  chains = 1,
  iter_warmup = 100,
  iter_sampling = 100
)
```

    Running MCMC with 1 chain...

    Running ./bernoulli 'id=1' random 'seed=1376020223' data \
      'file=/tmp/RtmpWfqL7J/standata-33b84edb44d3.json' output \
      'file=/tmp/RtmpWfqL7J/bernoulli-202612172004-01-1e0f12.csv' \
      'profile_file=/tmp/RtmpWfqL7J/bernoulli-profile-202612172004-01-3dc6ed.csv' \
      'save_cmdstan_config=0' 'method=sample' 'num_samples=100' 'num_warmup=100' \
      'save_warmup=0' 'algorithm=hmc' 'engine=nuts' adapt 'engaged=1' \
      'save_metric=0'
    Chain 1 method = sample (Default) 
    Chain 1   sample 
    Chain 1     num_samples = 100 
    Chain 1     num_warmup = 100 
    Chain 1     save_warmup = false (Default) 
    Chain 1     thin = 1 (Default) 
    Chain 1     adapt 
    Chain 1       engaged = true (Default) 
    Chain 1       gamma = 0.05 (Default) 
    Chain 1       delta = 0.8 (Default) 
    Chain 1       kappa = 0.75 (Default) 
    Chain 1       t0 = 10 (Default) 
    Chain 1       init_buffer = 75 (Default) 
    Chain 1       term_buffer = 50 (Default) 
    Chain 1       window = 25 (Default) 
    Chain 1       save_metric = false (Default) 
    Chain 1     algorithm = hmc (Default) 
    Chain 1       hmc 
    Chain 1         engine = nuts (Default) 
    Chain 1           nuts 
    Chain 1             max_depth = 10 (Default) 
    Chain 1         metric = diag_e (Default) 
    Chain 1         metric_file =  (Default) 
    Chain 1         stepsize = 1 (Default) 
    Chain 1         stepsize_jitter = 0 (Default) 
    Chain 1     num_chains = 1 (Default) 
    Chain 1 id = 1 (Default) 
    Chain 1 data 
    Chain 1   file = /tmp/RtmpWfqL7J/standata-33b84edb44d3.json 
    Chain 1 init = 2 (Default) 
    Chain 1 random 
    Chain 1   seed = 1376020223 
    Chain 1 output 
    Chain 1   file = /tmp/RtmpWfqL7J/bernoulli-202612172004-01-1e0f12.csv 
    Chain 1   diagnostic_file =  (Default) 
    Chain 1   refresh = 100 (Default) 
    Chain 1   sig_figs = 8 (Default) 
    Chain 1   profile_file = /tmp/RtmpWfqL7J/bernoulli-profile-202612172004-01-3dc6ed.csv 
    Chain 1   save_cmdstan_config = false (Default) 
    Chain 1 num_threads = 1 (Default) 
    Chain 1 Gradient evaluation took 3e-06 seconds 
    Chain 1 1000 transitions using 10 leapfrog steps per transition would take 0.03 seconds. 
    Chain 1 Adjust your expectations accordingly! 
    Chain 1 WARNING: There aren't enough warmup iterations to fit the 
    Chain 1          three stages of adaptation as currently configured. 
    Chain 1          Reducing each adaptation stage to 15%/75%/10% of 
    Chain 1          the given number of warmup iterations: 
    Chain 1            init_buffer = 15 
    Chain 1            adapt_window = 75 
    Chain 1            term_buffer = 10 
    Chain 1 Iteration:   1 / 200 [  0%]  (Warmup) 
    Chain 1 Iteration: 100 / 200 [ 50%]  (Warmup) 
    Chain 1 Iteration: 101 / 200 [ 50%]  (Sampling) 
    Chain 1 Iteration: 200 / 200 [100%]  (Sampling) 
    Chain 1  Elapsed Time: 0 seconds (Warm-up) 
    Chain 1                0 seconds (Sampling) 
    Chain 1                0 seconds (Total) 
    Chain 1 finished in 0.0 seconds.
