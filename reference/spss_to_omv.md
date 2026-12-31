# Convert SPSS with existing analyses into .omv-files for the statistical spreadsheet 'jamovi' (<https://www.jamovi.org>), containing the same analyses (the conversion happens via jamovi's jmv:: syntax)

Convert SPSS with existing analyses into .omv-files for the statistical
spreadsheet 'jamovi' (<https://www.jamovi.org>), containing the same
analyses (the conversion happens via jamovi's jmv:: syntax)

## Usage

``` r
spss_to_omv(
  fleSPV = "",
  fleSPS = "",
  crrSPS = NULL,
  fleOut = "",
  usePkg = c("foreign", "haven"),
  frcXfm = FALSE,
  runMsV = FALSE,
  rmvInv = FALSE,
  ...
)
```

## Arguments

- fleSPV:

  SPSS-output file (*.spv) to extract analyses (and data file names)
  from, which are then converted into jamovi-syntax (jmv::...) and
  stored as jamovi files (*.omv) containing the converted analyses

- fleSPS:

  SPSS-syntax file (*.sps) that are converted into jamovi-syntax and
  stored as jamovi files (*.omv) containing the converted analyses

- crrSPS:

  SPSS-syntax given directly as character vector (one command or one
  line per element); the location of the SPSS data file can be given as
  attribute "datafile" (alternatively, it has to be contained in the
  syntax, i.e., in a `GET FILE` or `GET DATA` command)

- fleOut:

  Name of the data set / file to be written (including the path, if
  required; "FILE_OUT.omv"; default: ""); if empty, the resulting data
  frame is returned instead.

- usePkg:

  Name of the package: "foreign" or "haven" that shall be used to read
  SPSS, Stata, and SAS files; "foreign" is the default (it is included
  in base R), but "haven" is newer and more comprehensive; you may have
  to install using `install.packages("haven", dep = TRUE)`.

- frcXfm:

  Whether `RECODE` into a new variable is stored as a jamovi
  "Transformed variable" even if the specification is long (TRUE /
  FALSE; default: FALSE; see
  [`recode_omv()`](https://sjentsch.github.io/jmvReadWrite/reference/recode_omv.md))

- runMsV:

  Whether analyses that contain variables that are not in the data set
  are run with the missing variables excluded (TRUE) or commented out
  (FALSE; default)

- rmvInv:

  Whether lines in the output of SPSS (fleSPV) that can't be interpreted
  (e.g., unknown warnings or errors) are removed (TRUE) or cause an
  error (FALSE; default)

- ...:

  Additional arguments passed on to methods; see Details below

## Value

a named list (the names are the names of the SPSS data files, in case of
several data files, the analyses are distributed between them). Each
element is a character vector with the converted jamovi-syntax
(jmv::...) and contains the data set after the modifications that were
done in the syntax (e.g., COMPUTE, RECODE) in the attribute "dataset"

## Details

- `spss_to_omv` employs several steps for converting the existing SPSS
  analyses. These analyses are either extracted from SPSS-output-files
  (\*.spv) and from there converted into SPSS-syntax or given directly
  (either as file via fleSPS or as code via crrSPS). The SPSS-syntax is
  then converted into jamovi-syntax (jmv::..) and finally stored as
  analyses (using
  [`create_analyses_omv()`](https://sjentsch.github.io/jmvReadWrite/reference/create_analyses_omv.md);
  since this function is not yet available, the converted syntax is
  currently returned and `fleOut` is not yet used).

- Exactly one of fleSPV, fleSPS, and crrSPS has to be given.

- The commands `COMPUTE`, `RECODE`, `IF`, and `DO IF` ... `END IF` are
  executed on the data set using
  [`calculate_vars_omv()`](https://sjentsch.github.io/jmvReadWrite/reference/calculate_vars_omv.md);
  if that fails, an error is thrown (the following analyses would be
  based on a wrong data set). `FILTER`, `USE ALL`, `DELETE VARIABLES`,
  and `SORT CASES` are applied as well. SPSS-commands that are not (yet)
  converted lead to a warning and are included as comment in the
  converted syntax.

- SPSS-files and the syntax contained in them can involve several data
  files. In such case, the extracted analyses are distributed between
  the same data files, and a warning is issued.

- The SPSS data files need to be either in the place referred to in the
  SPSS files (full path), the directory where the file used as input
  (fleSPV or fleSPS) is located, or the current working directory. If
  they are not found in any of these places, an error is thrown.

## See also

`spss_to_omv` internally uses the following functions for reading and
writing data files in different formats:
[`write_omv()`](https://sjentsch.github.io/jmvReadWrite/reference/write_omv.md)
for writing jamovi-files,
[`haven::read_sav()`](https://haven.tidyverse.org/reference/read_spss.html)
or
[`foreign::read.spss()`](https://rdrr.io/pkg/foreign/man/read.spss.html)
for reading SPSS-files,
[`utils::read.table()`](https://rdrr.io/r/utils/read.table.html) for CSV
/ TSV files, [`load()`](https://rdrr.io/r/base/load.html) for reading
.RData-files, [`readRDS()`](https://rdrr.io/r/base/readRDS.html) for
.rds-files,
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
