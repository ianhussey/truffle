# Scale Presets Modeled on Common Questionnaires

Returns the structure of a few widely used questionnaires, for use with
`truffle_likert(scales = ...)`, so generated data look like real
instruments: the same number of items and response options, a typical
Cronbach's alpha, and the same positions of reverse-keyed items. Only
the structure is used; no item wording is included, and response options
are always numbered from 1 (e.g., 1 to 4 rather than 0 to 3).

## Usage

``` r
truffle_scale_presets()
```

## Value

A data frame with columns `scale` (the name used in `scales` and as the
column prefix), `description`, `n_items`, `n_levels`, `alpha`, and
`reversed` (a list column of reverse-keyed item numbers).

## Examples

``` r
truffle_scale_presets()[, 1:5]
#>   scale                       description n_items n_levels alpha
#> 1  PHQ9            Depression, PHQ-9-like       9        4  0.89
#> 2  GAD7   Generalised anxiety, GAD-7-like       7        4  0.92
#> 3  BDI2           Depression, BDI-II-like      21        4  0.91
#> 4  RSES       Self-esteem, Rosenberg-like      10        4  0.88
#> 5 PSS10     Perceived stress, PSS-10-like      10        5  0.85
#> 6  SWLS Satisfaction with life, SWLS-like       5        7  0.87
#> 7  BFIE            Extraversion, BFI-like       8        5  0.86

dat <- truffle_likert(scales = c("PHQ9", "GAD7"), n_per_condition = 50,
                      seed = 1)
names(dat)
#>  [1] "id"         "condition"  "PHQ9_item1" "PHQ9_item2" "PHQ9_item3"
#>  [6] "PHQ9_item4" "PHQ9_item5" "PHQ9_item6" "PHQ9_item7" "PHQ9_item8"
#> [11] "PHQ9_item9" "GAD7_item1" "GAD7_item2" "GAD7_item3" "GAD7_item4"
#> [16] "GAD7_item5" "GAD7_item6" "GAD7_item7"
```
