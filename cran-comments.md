# CRAN Notes - jmvReadWrite

## Current version
0.5.0

* `compute_omv`: calculate variables using the syntax of the SPSS-command `COMPUTE` or jamovi functions (SPSS-functions
  are replaced by jamovi functions where this gives the same result, otherwise a Data variable is created and the result
  is calculated); the expression(s) are parsed and evaluated column-wise
* `recode_omv`: recode variables using the syntax of the SPSS-command `RECODE` (value lists, `THRU`, `LO` / `HI`,
  `ELSE`, `SYSMIS`, `MISSING`, `COPY`, `INTO`, several variables / variable lists); recoding into a new variable
  (`INTO`) is stored as jamovi "Transformed variable" (column type "Recoded" and an entry in the transforms of the data
  set) if possible; long specifications are not stored in this way (jamovi would slow down substantially when these
  transformation need to be re-calculated with every change of the data; a warning is issued, however with
  `frcXfm = TRUE` storing as Transformed variable can be enforced)
* `value_labels_omv`: add value labels using the syntax of the SPSS-commands `VALUE LABELS` and `ADD VALUE LABELS`;
  the labelled variable becomes a factor whose levels are the labels, the codes are stored in the attribute `values`
  (labelled values that don't occur in the data are retained: `jmv-retain-unused`)
* `calculate_vars_omv`: general function that executes a block of SPSS-syntax (`COMPUTE`, `RECODE`, `IF`, and `DO IF`
  ... `ELSE IF` ... `ELSE` ... `END IF` structures, also nested); `compute_omv` and `recode_omv` are shortcuts
  for single commands

## Test environments
* `devtools::check()`
  - local (Ubuntu 24.04, R 4.6 x86_64-pc-linux-gnu): 0 errors, 0 warnings, 0 notes
* `rhub::rc_submit(platforms=c("linux", "windows", "macos-arm64", "mkl", "nold"))`
  - linux (r-devel), windows (r-devel), macos-arm64 (r-devel), mkl, nold: Status: OK for these OSes / containers
* `devtools::check_win_devel()`
  - Status: OK
