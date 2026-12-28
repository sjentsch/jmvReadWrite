# Calculate and recode variables using SPSS-syntax (COMPUTE, RECODE, IF, DO IF ... END IF) in .omv-files for the statistical spreadsheet 'jamovi' (<https://www.jamovi.org>)

Calculate and recode variables using SPSS-syntax (COMPUTE, RECODE, IF,
DO IF ... END IF) in .omv-files for the statistical spreadsheet 'jamovi'
(<https://www.jamovi.org>)

## Usage

``` r
calculate_vars_omv(
  dtaInp = NULL,
  fleOut = "",
  crrSyn = NULL,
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

  Character (vector) with SPSS-syntax (see Details)

- frcXfm:

  Whether `RECODE` into a new variable is stored as a jamovi
  "Transformed variable" even if the specification is long (TRUE /
  FALSE; default: FALSE; see
  [`recode_omv()`](https://sjentsch.github.io/jmvReadWrite/reference/recode_omv.md))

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
calculated and recoded variable(s)

## Details

- `calculate_vars_omv` is the general function for calculating and
  recoding variables.
  [`compute_omv()`](https://sjentsch.github.io/jmvReadWrite/reference/compute_omv.md)
  and
  [`recode_omv()`](https://sjentsch.github.io/jmvReadWrite/reference/recode_omv.md)
  are shortcuts for the case that only one kind of command is needed
  (and `compute_omv` additionally accepts jamovi-formulas).

- `crrSyn` is either SPSS-syntax or jamovi-syntax (one formula per
  element, e.g., `"x = a + b"`; see
  [`compute_omv()`](https://sjentsch.github.io/jmvReadWrite/reference/compute_omv.md)),
  but not a mixture of both. The syntax is checked before any command is
  executed (see below), i.e., either all commands are executed or an
  error is thrown.

- SPSS-syntax can contain the SPSS-commands `COMPUTE` (see
  [`compute_omv()`](https://sjentsch.github.io/jmvReadWrite/reference/compute_omv.md)),
  `RECODE` (see
  [`recode_omv()`](https://sjentsch.github.io/jmvReadWrite/reference/recode_omv.md)),
  and `IF` (i.e., `IF (condition) target = expression.`), and the
  conditional structures `DO IF (condition).`, `ELSE IF (condition).`,
  `ELSE.`, and `END IF.` that restrict the commands inside to those rows
  for which the condition is fulfilled. Commands are terminated with a
  period (as in SPSS; it can be omitted if the next element of `crrSyn`
  begins with a new command), and can be spread over several lines.
  `DO IF` structures can be nested. Lines that begin with `*` (comments)
  and the commands `EXECUTE` and `COMMENT` are ignored; any other
  command throws an error.

- Only the first branch of a structure whose condition is fulfilled is
  executed (i.e., the branches are mutually exclusive). As in SPSS, if
  the condition of `DO IF` or `ELSE IF` cannot be evaluated (i.e., it is
  missing for a row), the row is skipped for the remainder of the
  structure (including `ELSE`).

- Only the functions that are implemented in `compute_omv` (jamovi- and
  SPSS-functions) can be used in expressions, and all variables have to
  exist in the data or to be created by an earlier command (`COMPUTE`,
  or `INTO` in `RECODE`).

- The commands are executed in the order in which they are given.

- `RECODE` into a new variable (`INTO`) is stored as jamovi "Transformed
  variable" if possible (see
  [`recode_omv()`](https://sjentsch.github.io/jmvReadWrite/reference/recode_omv.md)).
  If several `RECODE`-commands inside a `DO IF` ... `END IF` structure
  recode the same variable into the same new variable, their
  specifications are combined (each condition is extended by the
  condition of the branch, e.g., `<= 45 and Gender == 1 and Age >= 16`).
  Long specifications are not stored as Transformed variable (a warning
  is issued) unless `frcXfm = TRUE`.

- The ellipsis-parameter (`...`) can be used to submit arguments /
  parameters to the functions that are used for reading the data. By
  clicking on the respective function under "See also", you can get a
  more detailed overview over which parameters each of those functions
  take.

## See also

`calculate_vars_omv` internally uses the following functions for reading
and writing data files in different formats:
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
crrSyn <- c("DO IF (Adverts < 100).",
            "  COMPUTE SalesGrp = 1.",
            "  RECODE Image (LO THRU 5 = 0) (ELSE = 1) INTO ImgGrp.",
            "ELSE IF (Adverts < 500).",
            "  COMPUTE SalesGrp = 2.",
            "ELSE.",
            "  COMPUTE SalesGrp = 3.",
            "END IF.")
dtaFrm <- jmvReadWrite::calculate_vars_omv(dtaInp = jmvReadWrite::AlbumSales, crrSyn = crrSyn)
table(dtaFrm$SalesGrp)
#> 
#>   1   2   3 
#>  26  65 109 
```
