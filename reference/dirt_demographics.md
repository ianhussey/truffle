# Add Messy Demographics Columns

Makes the `age` and `gender` columns of a data frame messy, for teaching
data cleaning. If `.data` already has `age` and `gender` columns (e.g.,
from
[`truffle_demographics()`](https://ianhussey.github.io/truffle/reference/truffle_demographics.md)),
those values are dirtied in place, so the clean values are known and the
cleaned result can be checked against them. If either column is missing,
it is first generated (ages 18 to 45, genders drawn from `gender_probs`)
and then dirtied.

## Usage

``` r
dirt_demographics(
  .data,
  p_messy_age = 0.05,
  gender_probs = c(male = 0.29, female = 0.68, nonbinary = 0.03),
  p_age_in_gender = 0.05,
  p_fmt_misspell = 0.1,
  p_age_typo = 0.02,
  p_birth_year = 0.02,
  year = 2025L,
  gender_coding = c("words", "letters", "numbers", "german", "random"),
  typos = c("fixed", "generated"),
  seed = NULL
)
```

## Arguments

- .data:

  A data frame.

- p_messy_age:

  Numeric in \\\[0,1\]\\. Probability that an `age` entry is spelled out
  in words or replaced with a gender label. Default 0.05.

- gender_probs:

  A named numeric vector of probabilities for the gender categories,
  used only when `.data` has no `gender` column. Default
  `c(male = .29, female = .68, nonbinary = .03)`.

- p_age_in_gender:

  Numeric in \\\[0,1\]\\. Probability that a `gender` entry is replaced
  by a numeric age. Default 0.05.

- p_fmt_misspell:

  Numeric in \\\[0,1\]\\. Probability that an otherwise correct gender
  gets a case change, misspelling or synonym. Default 0.10.

- p_age_typo:

  Numeric in \\\[0,1\]\\. Probability that an age has a digit dropped,
  repeated or swapped. Default 0.02.

- p_birth_year:

  Numeric in \\\[0,1\]\\. Probability that an age is replaced by the
  matching birth year. Default 0.02.

- year:

  Integer. The year of data collection, used to compute birth years.
  Default 2025.

- gender_coding:

  How genders are written: `"words"` (default: `male`, `female`,
  `nonbinary`), `"letters"` (`M`, `F`, `X`), `"numbers"` (`1`, `2`,
  `3`), `"german"` (`männlich`, `weiblich`, `divers`), or `"random"` to
  pick one of these per dataset, so a recode written for one dataset
  does not fit the next.

- typos:

  How misspellings are made: `"fixed"` (default) samples from a short
  fixed list per gender, which is the same in every dataset;
  `"generated"` creates new ones by random letter swaps, drops,
  doublings, replacements, case and spacing changes, so each dataset has
  different variants. Codings other than `"words"` always use
  `"generated"`.

- seed:

  Optional integer seed for reproducibility, passed to
  [`set.seed()`](https://rdrr.io/r/base/Random.html). Like
  [`set.seed()`](https://rdrr.io/r/base/Random.html), it changes the
  global random state; the default `NULL` leaves the random state alone.
  See
  [truffle-package](https://ianhussey.github.io/truffle/reference/truffle-package.md)
  for the argument conventions.

## Value

`.data` with character columns `age` and `gender`. The attribute
`"demographics"` records the gender coding used. If `.data` has an `id`
column, the columns are ordered `id`, `age`, `gender`, then the rest;
otherwise `age` and `gender` come first.

## Details

Messy entries include:

- ages spelled out as words (`"twenty one"`) or replaced by a gender
  label (`p_messy_age`);

- plausible data-entry errors in age: a dropped or repeated digit
  (`"2"`, `"222"`) or digits typed in the wrong order (`"42"` for 24)
  (`p_age_typo`);

- a birth year typed instead of an age (`p_birth_year`);

- an age typed into the gender column (`p_age_in_gender`);

- case variants, misspellings and synonyms of genders
  (`p_fmt_misspell`).

## Examples

``` r
# Dirty existing, known demographics
clean <- truffle_demographics(data.frame(id = 1:20))
messy <- dirt_demographics(clean, p_age_typo = 0.2, p_birth_year = 0.2, seed = 1)
cbind(clean[c("age", "gender")], messy[c("age", "gender")])
#>    age    gender  age    gender
#> 1   19    female   19    female
#> 2   30    female   30    female
#> 3   35    female   35    female
#> 4   39    female  399    female
#> 5   31    female 1993    female
#> 6   23    female 2001    female
#> 7   18      male   81      male
#> 8   36      male   36      male
#> 9   36      male   36      male
#> 10  25    female   25    female
#> 11  23    female   23    female
#> 12  40      male   40      male
#> 13  29    female   29    female
#> 14  23    female  233    female
#> 15  25    female   25    female
#> 16  24    female   24    female
#> 17  28 nonbinary   28 nonbinary
#> 18  34    female    4    female
#> 19  21    female 2004    female
#> 20  30    female   30    female

# Generate and dirty in one step
dirt_demographics(data.frame(id = 1:5), seed = 123)
#>   id age  gender
#> 1  1  32  female
#> 2  2  36    male
#> 3  3  31  female
#> 4  4  20 fem ale
#> 5  5  27    male
```
