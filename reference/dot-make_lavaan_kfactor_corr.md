# Build a K-Factor Correlated Latent Variable Model for lavaan

Construct a lavaan model string for simulating data from K latent
factors, each with a specified number of items and target reliability
(Cronbach's alpha). Works for K = 1 (no latent correlations) and K \>=
2.

## Usage

``` r
.make_lavaan_kfactor_corr(
  n_items,
  alpha = 0.7,
  lv_var = 1,
  x_var = 1,
  factors = NULL,
  prefixes = NULL,
  corr_latent = 0.3,
  round_loading = 3,
  signif_resid = 6,
  signif_cov = 6
)
```

## Arguments

- n_items:

  Integer vector giving the number of items per factor (length K).

- alpha:

  Numeric scalar or length-K vector of target alphas.

- lv_var:

  Numeric scalar or length-K latent variances (default 1).

- x_var:

  Numeric scalar or length-K item variances (default 1).

- factors:

  Optional character vector (length K) of latent names (default F1, F2,
  ...).

- prefixes:

  Optional character vector (length K) of item name prefixes (default
  X1_item, ...).

- corr_latent:

  Either a single correlation in (-1,1) (applied to all pairs), or a K x
  K correlation matrix. May be `NULL` when K = 1.

- round_loading:

  Digits to round loadings in output.

- signif_resid:

  Significant digits for residual variances.

- signif_cov:

  Significant digits for latent covariances.

## Value

A character string of lavaan syntax.
