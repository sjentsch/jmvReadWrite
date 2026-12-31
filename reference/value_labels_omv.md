# Add value labels (using SPSS-syntax) in .omv-files for the statistical spreadsheet 'jamovi' (<https://www.jamovi.org>)

Add value labels (using SPSS-syntax) in .omv-files for the statistical
spreadsheet 'jamovi' (<https://www.jamovi.org>)

## Usage

``` r
value_labels_omv(
  dtaInp = NULL,
  fleOut = "",
  crrSyn = NULL,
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

  Character (vector) with one or more VALUE LABELS- or ADD VALUE
  LABELS-commands (see Details)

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

a data frame (only returned if `fleOut` is empty) where the labelled
variable(s) are factors

## Details

- `crrSyn` contains commands in the syntax of the SPSS-commands
  `VALUE LABELS` and `ADD VALUE LABELS`:
  `VALUE LABELS varlist value 'label' value 'label' ... [/ varlist value 'label' ...].`
  (the closing period is optional). Several variables can be labelled
  using the same values and labels (variables can be abbreviated using
  `TO`), and several variable lists (each with its own values and
  labels) can be separated by `/`. Labels are enclosed in quotation
  marks (a quotation mark within a label is doubled). Variable names are
  not case-sensitive.

- `VALUE LABELS` replaces the existing labels of the variable,
  `ADD VALUE LABELS` retains them and adds the new labels (or replaces
  the labels of the values that are given).

- The labelled variable becomes a factor: its levels are the labels, and
  its values (the codes) are stored in the attribute `values` (as for
  integer variables with labels that are read from jamovi-files, i.e.,
  it is the data type "Integer" in jamovi and the codes are written to
  the file). Values without a label obtain the value as label. Levels
  are sorted by the values. As jamovi only labels integers, the values
  must be integers. Labelled values that do not occur in the data are
  retained; the attribute `jmv-retain-unused` (jamovi: "Retain unused
  levels in analyses") is then set. Values in the data that are not
  given in the command keep their value as label.

- Text (string) variables become factors whose levels are the labels
  (data type "Text" in jamovi; no attribute `values`). If a factor
  already has labels (e.g., it was read from a SPSS-file) but its codes
  are not known (no attribute `values`, and the levels are not numbers),
  the values in the command are compared with the levels (text), and the
  levels are renamed.

- If a command can't be applied to a variable (e.g., the values are not
  integers, or the type of the variable is not supported), a warning is
  issued and the variable remains unchanged. Commands that can't be
  parsed, or that contain variables that are not contained in the data,
  lead to an error (before anything is changed).

- The ellipsis-parameter (`...`) can be used to submit arguments /
  parameters to the functions that are used for reading the data. By
  clicking on the respective function under "See also", you can get a
  more detailed overview over which parameters each of those functions
  take.

## See also

`value_labels_omv` internally uses the following functions for reading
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
# label the lowest and the highest rating of the variable "Image"; the other values obtain their value as label
dtaFrm <- jmvReadWrite::value_labels_omv(dtaInp = jmvReadWrite::AlbumSales,
                                         crrSyn = "VALUE LABELS Image 1 'unattractive' 10 'attractive'.")
levels(dtaFrm$Image)
#>  [1] "unattractive" "2"            "3"            "4"            "5"           
#>  [6] "6"            "7"            "8"            "9"            "attractive"  
attr(dtaFrm$Image, "values")
#>  [1]  1  2  3  4  5  6  7  8  9 10
# add a label to a variable that already has labels
dtaFrm <- jmvReadWrite::value_labels_omv(dtaInp = dtaFrm, crrSyn = "ADD VALUE LABELS Image 5 'average'.")
levels(dtaFrm$Image)
#>  [1] "unattractive" "2"            "3"            "4"            "average"     
#>  [6] "6"            "7"            "8"            "9"            "attractive"  
```
