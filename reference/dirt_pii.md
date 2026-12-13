# Add Personal Information

Adds columns with (fictional) personal information, such as names, email
addresses and IP addresses, which must be removed before data can be
shared. Names are drawn from a small pool of common first and last
names, email addresses use the reserved domain `example.com`, and IP
addresses come from the ranges reserved for documentation (RFC 5737),
and phone numbers use the 555-0100 to 555-0199 range reserved for
fiction, so no real person or device is identified.

## Usage

``` r
dirt_pii(.data, fields = c("name", "email", "ip"), seed = NULL)
```

## Arguments

- .data:

  A data frame.

- fields:

  Which columns to add, from `"name"`, `"email"`, `"ip"` and `"phone"`.
  Default all but `"phone"`.

- seed:

  Optional integer seed for reproducibility, passed to
  [`set.seed()`](https://rdrr.io/r/base/Random.html). Like
  [`set.seed()`](https://rdrr.io/r/base/Random.html), it changes the
  global random state; the default `NULL` leaves the random state alone.
  See
  [truffle-package](https://ianhussey.github.io/truffle/reference/truffle-package.md)
  for the argument conventions.

## Value

`.data` with the new columns placed after `id` (or first), as survey
exports usually do.

## Examples

``` r
dirt_pii(data.frame(id = 1:5, x = 1:5), seed = 1)
#>   id         name                   email     ip_address x
#> 1  1 Jonas Moreau     jmoreau@example.com  198.51.100.33 1
#> 2  2   Emma Silva      esilva@example.com  198.51.100.84 2
#> 3  3   Alex Bauer      abauer@example.com 198.51.100.163 3
#> 4  4    Sam Smith       sam98@example.com     192.0.2.70 4
#> 5  5  Anna Martin anna.martin@example.com   203.0.113.74 5
```
