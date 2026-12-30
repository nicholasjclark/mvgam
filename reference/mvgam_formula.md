# Pair an observation formula with a trend formula

Holds the two formulas of a model before it is fitted.
[`get_prior.mvgam_formula()`](https://nicholasjclark.github.io/mvgam/reference/get_prior.mvgam_formula.md),
[`stancode()`](https://paulbuerkner.com/brms/reference/stancode.html)
and
[`standata()`](https://paulbuerkner.com/brms/reference/standata.html)
take the pair, with the data and family, to show the priors, the Stan
program and the data a fit would use. Nothing is compiled or sampled.

## Usage

``` r
# S3 method for class 'mvgam_formula'
print(x, ...)

mvgam_formula(formula, trend_formula = NULL)
```

## Arguments

- x:

  An `mvgam_formula` object.

- ...:

  Unused.

- formula:

  A `formula`, `brmsformula` or `mvbrmsformula` for the observation
  model.

- trend_formula:

  A one-sided formula for the latent trend, such as `~ AR(p = 1)`.
  `NULL`, the default, gives a model without a trend, the model brms
  itself would fit.

## Value

An object of class `mvgam_formula` holding `formula` and
`trend_formula`. [`print()`](https://rdrr.io/r/base/print.html) shows
the two formulas.

## Details

The observation formula takes the brms syntax, with distributional and
non-linear sub-formulas through
[`bf()`](https://paulbuerkner.com/brms/reference/brmsformula.html). It
refuses:

- a trend constructor such as
  [`AR()`](https://nicholasjclark.github.io/mvgam/reference/trend_constructors.md).
  It belongs in `trend_formula`.

- `.`, which would enter the time and series columns as predictors

- [`subset()`](https://rdrr.io/r/base/subset.html) and `index()`. A
  response leaves rows out by holding `NA` there.

- the brms autocorrelation terms
  [`ar()`](https://rdrr.io/r/stats/ar.html), `ma()`, `arma()`, `cosy()`,
  `unstr()`, `car()`, `sar()`, `fcor()` and `autocor()`. Predictions,
  forecasts and [`loo()`](https://mc-stan.org/loo/reference/loo.html)
  leave them out. The trend constructor models dependence over time.

A trend formula holds one trend constructor
([trend_constructors](https://nicholasjclark.github.io/mvgam/reference/trend_constructors.md)),
added as a term of its own, as in `~ x + AR()` or `~ x + mvgam::AR()`.
It also holds covariates of the latent state: smooths such as `s()` and
`t2()`, random effects such as `(1 | group)` and Gaussian processes
through `gp()`.
[`lv_axis()`](https://nicholasjclark.github.io/mvgam/reference/lv_axis.md)
in a term varies its effect by latent factor, or by series in a model
without factors. It refuses:

- a response, a second trend constructor and
  [`bf()`](https://paulbuerkner.com/brms/reference/brmsformula.html)
  sub-formulas

- a constructor inside another term, as in `x:AR()` or
  `s(x, by = AR())`, or subtracted, as in `- AR()`

- the series column.
  [`lv_axis()`](https://nicholasjclark.github.io/mvgam/reference/lv_axis.md)
  takes its place.

- a response of the observation formula as a covariate

- [`offset()`](https://rdrr.io/r/stats/offset.html) and addition terms
  such as [`weights()`](https://rdrr.io/r/stats/weights.html), `cens()`,
  [`trunc()`](https://rdrr.io/r/base/Round.html), `trials()` and
  `thres()`. They describe how the response was observed.

- `mi()`, which brms imputes as a response

- `cs()`, which shifts an ordinal response's thresholds

- the brms autocorrelation terms

Both formulas refuse a smooth with shape constraints, such as
`s(x, bs = "mpi")` from scam or `s(x, bs = "sc", xt = "m+")` from mgcv.
brms fits the basis without its constraint. `mo()` gives a monotonic
effect of an integer or an ordered factor in either formula.

## Multivariate models

A multivariate model, written with `mvbind()` or `bf() + bf()`, takes
one trend constructor for all of its responses. Each response can take
its own family and its own observation terms, as in
`bf(count ~ x, family = poisson()) + bf(biomass ~ x, family = Gamma(link = "log"))`.
The `gr` argument of the trend constructor pools the trends of groups.
Responses that need different trend types need separate models.

## See also

[`get_prior.mvgam_formula()`](https://nicholasjclark.github.io/mvgam/reference/get_prior.mvgam_formula.md)
lists the priors of the pair.
[`stancode()`](https://paulbuerkner.com/brms/reference/stancode.html)
and
[`standata()`](https://paulbuerkner.com/brms/reference/standata.html)
return its Stan program and data.
[`mvgam()`](https://nicholasjclark.github.io/mvgam/reference/mvgam.md)
fits it.

Other model fitting:
[`bin_distances()`](https://nicholasjclark.github.io/mvgam/reference/bin_distances.md),
[`check_newdata()`](https://nicholasjclark.github.io/mvgam/reference/check_newdata.md),
[`jsdgam()`](https://nicholasjclark.github.io/mvgam/reference/jsdgam.md),
[`mvgam()`](https://nicholasjclark.github.io/mvgam/reference/mvgam.md),
[`mvgam_data()`](https://nicholasjclark.github.io/mvgam/reference/mvgam_data.md),
[`mvgam_multiple()`](https://nicholasjclark.github.io/mvgam/reference/mvgam_multiple.md),
[`pivot_detection_array()`](https://nicholasjclark.github.io/mvgam/reference/pivot_detection_array.md),
[`pivot_species_matrix()`](https://nicholasjclark.github.io/mvgam/reference/pivot_species_matrix.md),
[`series_to_mvgam()`](https://nicholasjclark.github.io/mvgam/reference/series_to_mvgam.md),
[`stancode.mvgam_formula()`](https://nicholasjclark.github.io/mvgam/reference/stancode.mvgam_formula.md),
[`update.mvgam()`](https://nicholasjclark.github.io/mvgam/reference/update.mvgam.md)

## Examples

``` r
f <- mvgam_formula(y ~ 1, trend_formula = ~ s(x) + AR(p = 1))
f
#> mvgam_formula object
#> Observation formula: y ~ 1
#> Trend formula: ~s(x) + AR(p = 1)

# Observation weights belong in the observation formula
mvgam_formula(y ~ weights(w), trend_formula = ~ x + AR(p = 1))
#> mvgam_formula object
#> Observation formula: y ~ weights(w)
#> Trend formula: ~x + AR(p = 1)
try(mvgam_formula(y ~ 1, trend_formula = ~ x + AR() + weights(w)))
#> Error : brms addition terms are not supported in 'trend_formula'.
#>   Found: 'weights(w)'.
#>   Addition terms change the observation model.
#>   Write them in the observation 'formula'.

# \dontrun{
simdat <- sim_mvgam(family = poisson(), n_series = 1L,
                    trend_model = AR())
# The priors and the Stan program a fit would use
get_prior(f, data = simdat$data_train, family = poisson())
#>                   prior       class coef group resp dpar nlpar lb ub tag
#>  student_t(3, 1.6, 2.5)   Intercept                                     
#>      inv_gamma(3, 1.07) sigma_trend                             0       
#>          normal(0, 0.5)   ar1_trend                            -1  1    
#>                  (flat)     b_trend                                     
#>                  (flat)     b_trend sx_1                                
#>    student_t(3, 0, 2.5)   sds_trend                             0       
#>    student_t(3, 0, 2.5)   sds_trend s(x)                        0       
#>        source
#>       default
#>       default
#>       default
#>       default
#>  (vectorized)
#>       default
#>  (vectorized)
stancode(f, data = simdat$data_train, family = poisson())
#> // Generated with mvgam 2.0.0.9001 using brms 2.24.3
#> functions {
#>   
#> }
#> data {
#>   int<lower=1> N; // total number of observations
#>   array[N] int Y; // response variable
#>   int prior_only; // should the likelihood be ignored?
#>   int<lower=1> N_trend; // total number of observations
#>   int<lower=1> N_series_trend;
#>   int<lower=1> N_lv_trend;
#>   int<lower=1> N_time_trend;
#>   array[N_time_trend, N_series_trend] int times_trend;
#>   int Ks_trend; // number of linear effects
#>   matrix[N_trend, Ks_trend] Xs_trend; // design matrix for the linear effects
#>   int nb_1_trend; // number of bases
#>   array[nb_1_trend] int knots_1_trend; // number of knots
#>   matrix[N_trend, knots_1_trend[1]] Zs_1_1_trend;
#>   array[N] int<lower=1, upper=N_time_trend> obs_trend_time;
#>   array[N] int<lower=1, upper=N_series_trend> obs_trend_series;
#> }
#> transformed data {
#>   matrix[N_series_trend, N_lv_trend] Z = diag_matrix(
#>                                                      rep_vector(1.0,
#>                                                                 N_lv_trend));
#>   array[N] int obs_trend_idx;
#>   for (n in 1 : N) {
#>     obs_trend_idx[n] = (obs_trend_series[n] - 1) * N_time_trend
#>                        + obs_trend_time[n];
#>   }
#> }
#> parameters {
#>   real Intercept; // temporary intercept for centered predictors
#>   vector[Ks_trend] bs_trend; // unpenalized spline coefficients
#>   vector[knots_1_trend[1]] zs_1_1_trend;
#>   vector<lower=0>[nb_1_trend] sds_1_trend; // SDs of penalized spline coefficients
#>   vector<lower=0>[N_lv_trend] sigma_trend;
#>   matrix[N_time_trend, N_lv_trend] innovations_trend;
#>   vector<lower=-1, upper=1>[N_lv_trend] ar1_trend;
#> }
#> transformed parameters {
#>   // prior contributions to the log posterior
#>   real lprior = 0;
#>   lprior += student_t_lpdf(sds_1_trend | 3, 0, 2.5)
#>             - 1 * student_t_lccdf(0 | 3, 0, 2.5);
#>   lprior += student_t_lpdf(Intercept | 3, 1.6, 2.5);
#>   vector[N_trend] mu_trend = rep_vector(0.0, N_trend);
#>   vector[knots_1_trend[1]] s_1_1_trend;
#>   s_1_1_trend = sds_1_trend[1] * zs_1_1_trend;
#>   mu_trend += Xs_trend * bs_trend + Zs_1_1_trend * s_1_1_trend;
#>   
#>   matrix[N_time_trend, N_lv_trend] scaled_innovations_trend;
#>   scaled_innovations_trend = diag_post_multiply(innovations_trend,
#>                                sigma_trend);
#>   matrix[N_time_trend, N_lv_trend] lv_trend;
#>   
#>   // Stationary start: the t = 1 innovation scaled to the
#>   // marginal SD sigma / sqrt(1 - ar1^2)
#>   lv_trend[1] = scaled_innovations_trend[1] ./ sqrt(1 - square(ar1_trend))';
#>   
#>   // AR dynamics
#>   for (i in 2 : N_time_trend) {
#>     for (j in 1 : N_lv_trend) {
#>       lv_trend[i, j] = ar1_trend[j] * lv_trend[i - 1, j]
#>                        + scaled_innovations_trend[i, j];
#>     }
#>   }
#>   
#>   // Each series' trend is the series' state, plus the trend_formula predictor
#>   matrix[N_time_trend, N_series_trend] trend = lv_trend;
#>   for (s in 1 : N_series_trend) {
#>     trend[ : , s] += mu_trend[times_trend[ : , s]];
#>   }
#> }
#> model {
#>   // likelihood including constants
#>   if (!prior_only) {
#>     // initialize linear predictor term
#>     vector[N] mu = rep_vector(0.0, N);
#>     mu += Intercept;
#>     mu += to_vector(trend)[obs_trend_idx];
#>     target += poisson_log_lpmf(Y | mu);
#>   }
#>   
#>   // priors including constants
#>   target += lprior;
#>   target += std_normal_lpdf(zs_1_1_trend);
#>   target += inv_gamma_lpdf(sigma_trend | 3, 1.07);
#>   // Shared innovation priors
#>   target += std_normal_lpdf(to_vector(innovations_trend));
#>   target += normal_lpdf(ar1_trend | 0, 0.5);
#> }
#> generated quantities {
#>   // actual population-level intercept
#>   real b_Intercept = Intercept;
#> }
#> 
# }
```
