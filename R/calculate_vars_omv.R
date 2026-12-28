#' Calculate and recode variables using SPSS-syntax (COMPUTE, RECODE, IF, DO IF ... END IF) in .omv-files for the
#' statistical spreadsheet 'jamovi' (<https://www.jamovi.org>)
#'
#' @inheritParams aggregate_omv dtaInp fleOut usePkg selSet
#' @param crrSyn Character (vector) with SPSS-syntax (see Details)
#' @param frcXfm Whether `RECODE` into a new variable is stored as a jamovi "Transformed variable" even if the
#'                specification is long (TRUE / FALSE; default: FALSE; see [jmvReadWrite::recode_omv()])
#' @param psvAnl Whether analyses that are contained in the input file shall be transferred to the output file (TRUE /
#'               FALSE; default: FALSE)
#' @param ...    Additional arguments passed on to methods; see Details below
#'
#' @return a data frame (only returned if `fleOut` is empty) that contains the calculated and recoded variable(s)
#'
#' @details
#' * `calculate_vars_omv` is the general function for calculating and recoding variables. [jmvReadWrite::compute_omv()]
#'   and [jmvReadWrite::recode_omv()] are shortcuts for the case that only one kind of command is needed (and
#'   `compute_omv` additionally accepts jamovi-formulas).
#' * `crrSyn` is either SPSS-syntax or jamovi-syntax (one formula per element, e.g., `"x = a + b"`; see
#'   [jmvReadWrite::compute_omv()]), but not a mixture of both. The syntax is checked before any command is executed
#'   (see below), i.e., either all commands are executed or an error is thrown.
#' * SPSS-syntax can contain the SPSS-commands `COMPUTE` (see [jmvReadWrite::compute_omv()]), `RECODE` (see
#'   [jmvReadWrite::recode_omv()]), and `IF` (i.e., `IF (condition) target = expression.`), and the conditional
#'   structures `DO IF (condition).`, `ELSE IF (condition).`, `ELSE.`, and `END IF.` that restrict the commands inside
#'   to those rows for which the condition is fulfilled. Commands are terminated with a period (as in SPSS; it
#'   can be omitted if the next element of `crrSyn` begins with a new command), and can be spread over several lines.
#'   `DO IF` structures can be nested. Lines that begin with `*` (comments) and the commands `EXECUTE` and `COMMENT`
#'   are ignored; any other command throws an error.
#' * Only the first branch of a structure whose condition is fulfilled is executed (i.e., the branches are mutually
#'   exclusive). As in SPSS, if the condition of `DO IF` or `ELSE IF` cannot be evaluated (i.e., it is missing for a
#'   row), the row is skipped for the remainder of the structure (including `ELSE`).
#' * Only the functions that are implemented in `compute_omv` (jamovi- and SPSS-functions) can be used in expressions,
#'   and all variables have to exist in the data or to be created by an earlier command (`COMPUTE`, or `INTO` in
#'   `RECODE`).
#' * The commands are executed in the order in which they are given.
#' * `RECODE` into a new variable (`INTO`) is stored as jamovi "Transformed variable" if possible (see
#'   [jmvReadWrite::recode_omv()]). If several `RECODE`-commands inside a `DO IF` ... `END IF` structure recode the same
#'   variable into the same new variable, their specifications are combined (each condition is extended by the condition
#'   of the branch, e.g., `<= 45 and Gender == 1 and Age >= 16`). Long specifications are not stored as Transformed
#'   variable (a warning is issued) unless `frcXfm = TRUE`.
#' * The ellipsis-parameter (`...`) can be used to submit arguments / parameters to the functions that are used for
#'   reading the data. By clicking on the respective function under "See also", you can get a more detailed overview
#'   over which parameters each of those functions take.
#'
#' @seealso
#' `calculate_vars_omv` internally uses the following functions for reading and writing data files in different formats:
#' [jmvReadWrite::read_omv()] and [jmvReadWrite::write_omv()] for jamovi-files, [utils::read.table()] for CSV / TSV
#' files, [load()] for reading .RData-files, [readRDS()] for .rds-files, [haven::read_sav()] or [foreign::read.spss()]
#' for SPSS-files, [haven::read_dta()] or [foreign::read.dta()] for Stata-files, [haven::read_sas()] for
#' SAS-data-files, and [haven::read_xpt()] or [foreign::read.xport()] for SAS-transport-files.
#'
#' @examples
#' crrSyn <- c("DO IF (Adverts < 100).",
#'             "  COMPUTE SalesGrp = 1.",
#'             "  RECODE Image (LO THRU 5 = 0) (ELSE = 1) INTO ImgGrp.",
#'             "ELSE IF (Adverts < 500).",
#'             "  COMPUTE SalesGrp = 2.",
#'             "ELSE.",
#'             "  COMPUTE SalesGrp = 3.",
#'             "END IF.")
#' dtaFrm <- jmvReadWrite::calculate_vars_omv(dtaInp = jmvReadWrite::AlbumSales, crrSyn = crrSyn)
#' table(dtaFrm$SalesGrp)
#'
#' @export calculate_vars_omv
#'
calculate_vars_omv <- function(dtaInp = NULL, fleOut = "", crrSyn = NULL, frcXfm = FALSE, psvAnl = FALSE,
                               usePkg = c("foreign", "haven"), selSet = "", ...) {

    if (!is.character(crrSyn) || length(crrSyn) == 0 || !any(nzchar(trimws(crrSyn)))) {
        stop("Calling calculate_vars_omv requires giving SPSS-syntax (as character; crrSyn).")
    }

    # check and import input data set (either as data frame or from a file)
    if (!is.null(list(...)[["fleInp"]])) stop("Please use the argument dtaInp instead of fleInp.")
    dtaFrm <- inp2DF(dtaInp = dtaInp, usePkg = usePkg, selSet = selSet, ...)

    # execute the commands one after the other: for each (nested) DO IF-structure, a list is stored on a stack (crrStk):
    # par - rows selected by the surrounding structure, cur - rows for which the current branch is executed,
    # hit - rows for which the condition of an earlier branch was fulfilled,
    # skp - rows for which the condition could not be evaluated (these are skipped until END IF)
    dtaRwN <- nrow(dtaFrm)
    crrStk <- list()
    # registry for storing RECODE ... INTO as Transformed variable (xfmNew, xfmFin in recode_omv.R)
    xfmReg <- xfmNew()
    # prsSyn (in globals.R) checks the syntax (type of syntax, commands, structure of DO IF, functions, variables)
    # before any command is executed
    for (crrStm in prsSyn(crrSyn, names(dtaFrm))$stm) {
        crrSel <- if (length(crrStk) > 0) crrStk[[length(crrStk)]]$cur else rep(TRUE, dtaRwN)

        if (crrStm$knd == "DO IF") {
            crrCnd <- cndEvl(dtaFrm, sub("^DO\\s+IF\\s*", "", crrStm$cmd, ignore.case = TRUE))
            crrStk[[length(crrStk) + 1]] <- list(par = crrSel, cur = crrSel & (crrCnd %in% TRUE),
                                                 hit = (crrCnd %in% TRUE), skp = is.na(crrCnd),
                                                 txt = cndStr(crrStm$cmd, "DO\\s+IF"))
        } else if (crrStm$knd == "ELSE IF") {
            crrCmd <- crrStk[[length(crrStk)]]
            crrCnd <- cndEvl(dtaFrm, sub("^ELSE\\s+IF\\s*", "", crrStm$cmd, ignore.case = TRUE))
            crrCmd$cur <- crrCmd$par & !crrCmd$hit & !crrCmd$skp & (crrCnd %in% TRUE)
            crrCmd$txt <- cndStr(crrStm$cmd, "ELSE\\s+IF")
            crrCmd$skp <- crrCmd$skp | (!crrCmd$hit & is.na(crrCnd))
            crrCmd$hit <- crrCmd$hit | (crrCnd %in% TRUE)
            crrStk[[length(crrStk)]] <- crrCmd
        } else if (crrStm$knd == "ELSE") {
            crrCmd <- crrStk[[length(crrStk)]]
            crrCmd$cur <- crrCmd$par & !crrCmd$hit & !crrCmd$skp
            crrCmd$txt <- NULL
            crrStk[[length(crrStk)]] <- crrCmd
        } else if (crrStm$knd == "END IF") {
            crrStk <- crrStk[-length(crrStk)]
        } else if (crrStm$knd %in% c("COMPUTE", "jamovi")) {
            xfmReg$bad <- c(xfmReg$bad, cmpSpl(crrStm$cmd)$tgt)
            dtaFrm <- cmpOne(dtaFrm, crrStm$cmd, crrSel)
        } else if (crrStm$knd == "RECODE") {
            # the conditions of all surrounding branches (SPSS-syntax) for storing the recoding as Transformed variable
            cndTxt <- cndAll(crrStk)
            dtaFrm <- rcdOne(dtaFrm, crrStm$cmd, crrSel, cndTxt, xfmReg)
        } else if (crrStm$knd == "IF") {
            # IF (condition) target = expression: this is a COMPUTE restricted to the rows fulfilling the condition
            # (outside of DO IF, a new variable is stored as the formula IF(condition, expression))
            ifStm  <- ifSpl(crrStm$cmd)
            xfmReg$bad <- c(xfmReg$bad, cmpSpl(ifStm$cmd)$tgt)
            cndFor <- if (length(crrStk) == 0) cndFml(dtaFrm, sub("^\\((.*)\\)$", "\\1", trimws(ifStm$cnd))) else NULL
            dtaFrm <- cmpOne(dtaFrm, ifStm$cmd, crrSel & cndSel(dtaFrm, ifStm$cnd), cndFor)
        }
        # knd == "IGNORE" (EXECUTE, COMMENT): nothing to do
    }


    # store the RECODEs into new variables as Transformed variables (xfmFin in recode_omv.R)
    dtaFrm <- xfmFin(dtaFrm, xfmReg, frcXfm)

    # rtnDta in globals.R (unified function to either write the data frame or return it)
    rtnDta(dtaFrm = dtaFrm, fleOut = fleOut, psvAnl = psvAnl, dtaInp = dtaInp, ...)
}

# condition of a DO IF / ELSE IF-command without the keyword (and without the surrounding parentheses)
cndStr <- function(crrCmd = "", kwdPtn = "DO\\s+IF") {
    cndTxt <- trimws(sub(paste0("^", kwdPtn, "\\s*"), "", crrCmd, ignore.case = TRUE))
    cndTxt <- trimws(sub("\\.$", "", cndTxt))
    while (startsWith(cndTxt, "(") && grpEnd(cndTxt, 1, crrCmd) == nchar(cndTxt)) {
        cndTxt <- trimws(substr(cndTxt, 2, nchar(cndTxt) - 1))
    }

    cndTxt
}

# the combined condition of all structures on the stack (NULL if there are no conditions, e.g. only ELSE)
cndAll <- function(crrStk = list()) {
    txtLst <- unlist(lapply(crrStk, function(x) x$txt))
    if (length(txtLst) == 0) return(NULL)
    if (length(txtLst) == 1) return(txtLst)

    paste(paste0("(", txtLst, ")"), collapse = " AND ")
}
