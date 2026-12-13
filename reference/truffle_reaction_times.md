# Simulate reaction times (ms) via a shifted lognormal

Generates plausible, right-skewed reaction times using a lognormal
distribution plus a constant nondecision-time shift.

## Usage

``` r
truffle_reaction_times(n, shift = 200, meanlog = 7, sdlog = 0.3, seed = NULL)
```

## Arguments

- n:

  Integer; number of RTs.

- shift:

  Nondecision-time shift in ms (default 200).

- meanlog:

  Mean of the lognormal on the log scale (default 7).

- sdlog:

  SD of the lognormal on the log scale (default 0.30).

- seed:

  Optional integer seed for reproducibility, passed to
  [`set.seed()`](https://rdrr.io/r/base/Random.html). Like
  [`set.seed()`](https://rdrr.io/r/base/Random.html), it changes the
  global random state; the default `NULL` leaves the random state alone.
  See
  [truffle-package](https://ianhussey.github.io/truffle/reference/truffle-package.md)
  for the argument conventions.

## Value

Numeric vector of reaction times (ms).

## Examples

``` r
rts <- truffle_reaction_times(10, seed = 42)
rts
#>  [1] 1855 1126 1423 1526 1438 1262 1926 1266 2209 1276
summary(rts)
#>    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
#>    1126    1268    1430    1531    1773    2209 
```
