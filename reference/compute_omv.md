# Compute a variable (using jamovi- or SPSS-syntax) in .omv-files for the statistical spreadsheet 'jamovi' (<https://www.jamovi.org>)

Compute a variable (using jamovi- or SPSS-syntax) in .omv-files for the
statistical spreadsheet 'jamovi' (<https://www.jamovi.org>)

## Usage

``` r
compute_omv(
  dtaInp = NULL,
  fleOut = "",
  crrSyn = NULL,
  crrCnd = NULL,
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

  Character (vector) with one or more commands that calculate variables
  (see Details)

- crrCnd:

  Condition (default: NULL) that restricts the calculation to certain
  cases / rows (see Details). Either a logical vector (with one entry
  per row) or a character with a logical expression (e.g.,
  `"Sales > 100"`)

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
calculated variable(s)

## Details

- `crrSyn` can contain commands in the syntax of the SPSS-command
  `COMPUTE` (e.g., `"COMPUTE ratio = Sales / Adverts."`) or in the
  syntax of the jamovi formulas (e.g., `"ratio = Sales / Adverts"`). If
  the command begins with `COMPUTE`, SPSS-syntax is assumed, i.e., `=`
  within the expression is a comparison (and not an assignment), the
  logical operators `AND`, `OR`, `NOT`, `~`, `EQ`, `NE`, `LT`, `LE`,
  `GT`, `GE`, `<>` are available, variable lists can be abbreviated
  using `TO`, the SPSS-functions are available (e.g., `SD`, `RND`,
  `LG10`, `CONCAT`, `RV.NORMAL`, or `CDF.NORMAL`) and functions for
  missing values (e.g., `MEAN`, `SUM`) ignore missing values
  (`MEAN.3(...)` requires at least three valid values). If several
  commands are given, they are executed in the order in which they are
  given.

- If all functions that are used in a command are available in jamovi,
  the variable is created as a "Computed variable" and the formula is
  stored (using the jamovi-syntax) in the output file. Otherwise, the
  values are calculated (and stored) but the variable is a normal data
  variable.

- The formula is written in the syntax of jamovi (`and`, `or`, `not`,
  `%` for modulo, `//` for integer division, `b ^ 2`), which is also
  accepted in the input. SPSS-functions are replaced by jamovi-functions
  (if the result is the same): `RANGE(x, 5, 6)` by
  `IF(x >= 5 and x <= 6, 1, 0)`, `ANY(x, 1, 2)` by
  `IF(x == 1 or x == 2, 1, 0)`, `MISSING(x)` / `SYSMIS(x)` by
  `IFMISS(x, 1, 0)`, `NVALID` by `COUNT`, `NMISS` by the number of
  variables minus `COUNT`, `MOD` by `%`, `TRUNC` by `INT`, `RND` by
  `INT` and `IF`, `CONCAT` by `+`, `MEDIAN` by `MED`, `CFVAR` by
  `STDEV / MEAN`, `MEAN.n` / `SUM.n` by `MEAN` / `SUM` with
  `min_valid = n`, `LG10` by `LOG10`, `SD` by `STDEV`, `VARIANCE` by
  `VAR`, `LAG` by `OFFSET`, `NUMBER` / `STRING` (without format) by
  `VALUE` / `TEXT`, and the random number functions (e.g., `RV.NORMAL`)
  by `NORM`, `UNIF`, `GAMMA`, and `BETA`. Functions without an
  equivalent in jamovi (e.g., `SD.n`, `MIN.n`, `LOWER`, `SUBSTR`,
  `CDF.NORMAL`) are calculated, but the variable is a normal data
  variable. A new variable that is calculated for certain rows
  (`crrCnd`, or `IF`) is stored as formula `IF(condition, expression)`.

- Factors (e.g., in jamovi-files) are converted to numbers (using
  [`jmvcore::toNumeric`](https://rdrr.io/pkg/jmvcore/man/toNumeric.html),
  if the package is installed), except for those that are used as text:
  as arguments of functions for text (e.g., `CONTAINS`, `SPLIT`,
  `VALUE`, `DATEVALUE`, `TEXT`, `CONCAT`), that are concatenated
  (`x + "_" + y`), or that are compared with text (`x == "a"`). For
  those, the labels of the factor are used (this is decided for each
  variable separately).

- Only functions from a fixed list (the jamovi- and SPSS-functions that
  are implemented) and the usual arithmetic, relational and logical
  operators are executed; arbitrary R code is not evaluated.
  SPSS-functions that are not implemented (e.g., SPSS date and time
  functions, or some distributions) throw an error. The jamovi-functions
  (including `DATE`, `DATEVALUE`, `COUNT`, `MED`, `VMAD`, and `VMADR`)
  are implemented to give the same results as in jamovi; `VBOXCOXLAMBDA`
  (and `BOXCOX` without lambda) is only numerically close to jamovi's
  (Python) result.

- `crrCnd` restricts the calculation to the rows for which the condition
  is `TRUE` (equivalent to `DO IF` or `IF` in SPSS). In the other rows,
  the existing values of the variable are retained (or it is missing, if
  the variable is new). Rows for which the condition cannot be evaluated
  (i.e., `NA`) are treated as if the condition was `FALSE`. See
  [`calculate_vars_omv()`](https://sjentsch.github.io/jmvReadWrite/reference/calculate_vars_omv.md)
  (that also accepts several commands of different types in one call)
  for complete `DO IF`...`END IF`-structures.

- The ellipsis-parameter (`...`) can be used to submit arguments /
  parameters to the functions that are used for reading the data. By
  clicking on the respective function under "See also", you can get a
  more detailed overview over which parameters each of those functions
  take.

## See also

`compute_omv` internally uses the following functions for reading and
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
dtaFrm <- jmvReadWrite::compute_omv(dtaInp = jmvReadWrite::AlbumSales,
                                    crrSyn = c("COMPUTE logAdv = LG10(Adverts + 1).",
                                               "COMPUTE hiImg = Image >= 8."))
head(dtaFrm[, c("Adverts", "logAdv", "Image", "hiImg")])
#>    Adverts   logAdv Image hiImg
#> 1   10.256 1.051384    10     1
#> 2  985.685 2.994179     7     0
#> 3 1445.563 3.160337     7     0
#> 4 1188.193 3.075252     7     0
#> 5  574.513 2.760055     5     0
#> 6  568.954 2.755840     5     0
# jamovi-syntax can be used as well (note that "==" tests for equality)
dtaFrm <- jmvReadWrite::compute_omv(dtaInp = jmvReadWrite::AlbumSales,
                                    crrSyn = "bigSale = IF(Sales > 100, 1, 0)")
table(dtaFrm[, "bigSale"])
#> 
#>   0   1 
#>  32 168 
# calculate a variable only for those rows where a condition is fulfilled
dtaFrm <- jmvReadWrite::compute_omv(dtaInp = jmvReadWrite::AlbumSales,
                                    crrSyn = "COMPUTE ratio = Sales / Adverts.",
                                    crrCnd = "Adverts > 0")
summary(dtaFrm[, "ratio"])
#>     Min.  1st Qu.   Median     Mean  3rd Qu.     Max. 
#>  0.05908  0.22312  0.32259  1.03189  0.69533 32.17629 
```
