# Write Data to a Messy File

Writes a data frame to a delimited text file with the kinds of problems
that only exist in files, so students have to set the right options when
importing it:

- lines of notes above the header (`headers`) and below the data
  (`footers`, e.g. a totals line or an export notice);

- a semicolon or tab delimiter, with a comma as decimal mark (`delim`,
  `decimal_mark`), as in many European exports;

- a non-UTF-8 encoding such as Latin-1 (`encoding`), or a UTF-8 byte
  order mark (`bom`);

- Windows line endings (`eol`);

- a custom code for missing values (`na`).

The output of
[`dirt_header_rows()`](https://ianhussey.github.io/truffle/reference/dirt_header_rows.md)
(a character vector of lines) can also be passed as `x`, in which case
its lines are written as they are, with `footers`, encoding, BOM and
line endings applied.

## Usage

``` r
write_dirty(
  x,
  file,
  headers = character(0),
  footers = character(0),
  delim = ",",
  decimal_mark = ".",
  na = "",
  encoding = "UTF-8",
  bom = FALSE,
  eol = "\n",
  quote = TRUE
)
```

## Arguments

- x:

  A data frame, or a character vector of lines (e.g., from
  [`dirt_header_rows()`](https://ianhussey.github.io/truffle/reference/dirt_header_rows.md)).

- file:

  Path of the file to write.

- headers:

  Character vector of lines written above the column names. Default
  none.

- footers:

  Character vector of lines written after the data. Default none.

- delim:

  Field delimiter. Default `","`.

- decimal_mark:

  Decimal mark for numeric columns. Default `"."`. Must differ from
  `delim`.

- na:

  String written for missing values. Default `""`.

- encoding:

  Encoding of the file, e.g. `"UTF-8"` (default) or `"latin1"`.
  Characters that cannot be represented are replaced by `"?"`.

- bom:

  Logical. Start a UTF-8 file with a byte order mark? Default `FALSE`.

- eol:

  Line ending, `"\n"` (default) or `"\r\n"` (Windows).

- quote:

  Logical. Quote character fields? Default `TRUE`.

## Value

The path `file`, invisibly.

## Examples

``` r
dat <- data.frame(id = 1:3, name = c("Zo\u00eb", "Jos\u00e9", "Ann"),
                  rt = c(512.5, 1234.25, 980))
path <- tempfile(fileext = ".csv")

# European export: semicolons, decimal commas, Latin-1, notes above and below
write_dirty(dat, path, delim = ";", decimal_mark = ",", encoding = "latin1",
            headers = "Export from lab PC 3", footers = "End of export")
readLines(path, encoding = "latin1")
#> [1] "Export from lab PC 3"   "\"id\";\"name\";\"rt\"" "1;\"Zoë\";512,5"       
#> [4] "2;\"José\";1234,25"     "3;\"Ann\";980"          "End of export"         

# Correct import
read.csv2(path, skip = 1, nrows = 3, fileEncoding = "latin1")
#>   id name      rt
#> 1  1  Zoë  512.50
#> 2  2 José 1234.25
#> 3  3  Ann  980.00

# Lines from dirt_header_rows(), with a byte order mark and Windows endings
write_dirty(dirt_header_rows(dat), path, bom = TRUE, eol = "\r\n")
unlink(path)
```
