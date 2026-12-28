# Recode variables (using SPSS-syntax) in .omv-files for the statistical spreadsheet 'jamovi' (<https://www.jamovi.org>)

Recode variables (using SPSS-syntax) in .omv-files for the statistical
spreadsheet 'jamovi' (<https://www.jamovi.org>)

## Usage

``` r
recode_omv(
  dtaInp = NULL,
  fleOut = "",
  crrSyn = NULL,
  crrCnd = NULL,
  frcXfm = FALSE,
  psvAnl = FALSE,
  usePkg = c("foreign", "haven"),
  selSet = "",
  ...
)
```

## Arguments

- dtaInp:

  Either a data frame or the name of a data file to be read (including
  the path, if required; "FILENAME.ext"; default: NULL); files can be of
  any supported file type, see Details below.

- fleOut:

  Name of the data set / file to be written (including the path, if
  required; "FILE_OUT.omv"; default: ""); if empty, the resulting data
  frame is returned instead.

- crrSyn:

  Character (vector) with one or more RECODE-commands (see Details)

- crrCnd:

  Condition (default: NULL) that restricts the recoding to certain cases
  / rows (see Details). Either a logical vector (with one entry per row)
  or a character with a logical expression (e.g., `"Image > 5"`)

- frcXfm:

  Whether recoding into a new variable (`INTO`) is stored as a jamovi
  "Transformed variable" even if the specification is long (TRUE /
  FALSE; default: FALSE; see Details)

- psvAnl:

  Whether analyses that are contained in the input file shall be
  transferred to the output file (TRUE / FALSE; default: FALSE)

- usePkg:

  Name of the package: "foreign" or "haven" that shall be used to read
  SPSS, Stata, and SAS files; "foreign" is the default (it is included
  in base R), but "haven" is newer and more comprehensive; you may have
  to install using `install.packages("haven", dep = TRUE)`.

- selSet:

  Name of the object / data set that is to be selected from the
  workspace (only relevant when reading .RData-files which can contain
  several objects / data sets)

- ...:

  Additional arguments passed on to methods; see Details below

## Value

a data frame (only returned if `fleOut` is empty) that contains the
recoded variable(s)

## Details

- `crrSyn` contains commands in the syntax of the SPSS-command `RECODE`:
  `RECODE varlist (value list = new value) (value list = new value) ... [INTO varlist] [/ varlist ...].`
  (the keyword `RECODE` and the closing period are optional). A value
  list can contain single numbers or strings (strings are enclosed in
  quotation marks, several values are separated by a space or a comma),
  ranges (`1 THRU 5`, `LO THRU 5`, `5 THRU HI`; `LOWEST` and `HIGHEST`
  are synonyms for `LO` and `HI`), and the keywords `SYSMIS` and
  `MISSING` (both stand for missing values) and `ELSE` (all other
  values, including missing values). The new value can be a number, a
  string, `SYSMIS` (a missing value) or `COPY` (retain the old value).
  The pairs of old and new values are checked in the order in which they
  are given, and the first one that matches is used. Several variables
  can be recoded using the same specifications (variables can be
  abbreviated using `TO`), and several variable lists (each with its own
  specifications and `INTO`) can be separated by `/`.

- Without `INTO`, the variables are recoded in place and values that are
  not covered by a specification remain unchanged. With `INTO`, the
  recoded values are stored in other variables (that are created, if
  they do not exist). Values that are not covered by a specification are
  then missing in new variables, and remain unchanged in variables that
  already existed. Numeric variables can only be recoded in place into
  numbers, and string variables only into strings; in order to change
  the type, use `INTO`.

- Factors (e.g., nominal variables in jamovi) are treated as numeric if
  all their levels are numbers, otherwise as strings. Attributes (e.g.,
  labels) of recoded variables are not retained.

- `crrCnd` restricts the recoding to the rows for which the condition is
  `TRUE` (equivalent to the use of `RECODE` inside `DO IF`...`END IF` in
  SPSS). Rows for which the condition cannot be evaluated (i.e., `NA`)
  are treated as if the condition was `FALSE`. See
  [`calculate_vars_omv()`](https://sjentsch.github.io/jmvReadWrite/reference/calculate_vars_omv.md)
  (that also accepts several commands of different types in one call)
  for complete `DO IF`...`END IF`-structures.

- If a variable is recoded into a new variable (`INTO`), and the
  specification can be expressed as jamovi-formula (conditions on the
  original variable, optionally combined with `crrCnd`), the new
  variable is stored as a jamovi "Transformed variable" (column type
  "Recoded"; the specification is added to the transforms of the data
  set, see the jamovi menu "Transform"). The values are in any case
  calculated here and written to the column; before the variable is
  stored as "Transformed", it is checked that jamovi's calculation gives
  the same values. Recoding in place, `SYSMIS` / `MISSING` as old value,
  and a `crrCnd` that is not given as character are not possible with
  Transformed variables (the values are still recoded). As jamovi
  recalculates all Transformed variables whenever data are changed, long
  specifications slow jamovi down. If the specification has more than 50
  conditions (one for each value / range), a warning is issued and the
  variable is stored as Data variable; `frcXfm = TRUE` enforces storing
  it as Transformed variable.

- The ellipsis-parameter (`...`) can be used to submit arguments /
  parameters to the functions that are used for reading the data. By
  clicking on the respective function under "See also", you can get a
  more detailed overview over which parameters each of those functions
  take.

## See also

`recode_omv` internally uses the following functions for reading and
writing data files in different formats:
[`read_omv()`](https://sjentsch.github.io/jmvReadWrite/reference/read_omv.md)
and
[`write_omv()`](https://sjentsch.github.io/jmvReadWrite/reference/write_omv.md)
for jamovi-files,
[`utils::read.table()`](https://rdrr.io/r/utils/read.table.html) for CSV
/ TSV files, [`load()`](https://rdrr.io/r/base/load.html) for reading
.RData-files, [`readRDS()`](https://rdrr.io/r/base/readRDS.html) for
.rds-files,
[`haven::read_sav()`](https://haven.tidyverse.org/reference/read_spss.html)
or
[`foreign::read.spss()`](https://rdrr.io/pkg/foreign/man/read.spss.html)
for SPSS-files,
[`haven::read_dta()`](https://haven.tidyverse.org/reference/read_dta.html)
or
[`foreign::read.dta()`](https://rdrr.io/pkg/foreign/man/read.dta.html)
for Stata-files,
[`haven::read_sas()`](https://haven.tidyverse.org/reference/read_sas.html)
for SAS-data-files, and
[`haven::read_xpt()`](https://haven.tidyverse.org/reference/read_xpt.html)
or
[`foreign::read.xport()`](https://rdrr.io/pkg/foreign/man/read.xport.html)
for SAS-transport-files.

## Examples

``` r
# recode the variable "Image" into a new variable with three categories
crrRcd <- "RECODE Image (LO THRU 4 = 1) (5 THRU 7 = 2) (ELSE = 3) INTO ImgCat."
dtaFrm <- jmvReadWrite::recode_omv(dtaInp = jmvReadWrite::AlbumSales, crrSyn = crrRcd)
table(dtaFrm$ImgCat)
#> 
#>   1   2   3 
#>   9 134  57 
# recode only those rows where a condition is fulfilled
dtaFrm <- jmvReadWrite::recode_omv(dtaInp = jmvReadWrite::AlbumSales,
                                   crrSyn = "RECODE Image (10 = 9)",
                                   crrCnd = "Sales > 100")
table(dtaFrm$Image)
#> 
#>  1  2  3  4  5  6  7  8  9 
#>  3  1  1  4 17 44 73 44 13 
```
