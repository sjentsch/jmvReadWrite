#' Recode variables (using SPSS-syntax) in .omv-files for the statistical spreadsheet 'jamovi'
#' (<https://www.jamovi.org>)
#'
#' @inheritParams aggregate_omv dtaInp fleOut usePkg selSet
#' @param crrSyn Character (vector) with one or more RECODE-commands (see Details)
#' @param crrCnd Condition (default: NULL) that restricts the recoding to certain cases / rows (see Details). Either a
#'               logical vector (with one entry per row) or a character with a logical expression (e.g., `"Image >
#'               5"`)
#' @param psvAnl Whether analyses that are contained in the input file shall be transferred to the output file (TRUE /
#'               FALSE; default: FALSE)
#' @param ...    Additional arguments passed on to methods; see Details below
#'
#' @return a data frame (only returned if `fleOut` is empty) that contains the recoded variable(s)
#'
#' @details
#' * `crrSyn` contains commands in the syntax of the SPSS-command `RECODE`:
#'   `RECODE varlist (value list = new value) (value list = new value) ... [INTO varlist] [/ varlist ...].` (the
#'   keyword `RECODE` and the closing period are optional). A value list can contain single numbers or strings
#'   (strings are enclosed in quotation marks, several values are separated by a space or a comma), ranges
#'   (`1 THRU 5`, `LO THRU 5`, `5 THRU HI`; `LOWEST` and `HIGHEST` are synonyms for `LO` and `HI`), and the
#'   keywords `SYSMIS` and `MISSING` (both stand for missing values) and `ELSE` (all other values, including missing
#'   values). The new value can be a number, a string, `SYSMIS` (a missing value) or `COPY` (retain the old value).
#'   The pairs of old and new values are checked in the order in which they are given, and the first one that
#'   matches is used. Several variables can be recoded using the same specifications (variables can be abbreviated
#'   using `TO`), and several variable lists (each with its own specifications and `INTO`) can be separated by `/`.
#' * Without `INTO`, the variables are recoded in place and values that are not covered by a specification remain
#'   unchanged. With `INTO`, the recoded values are stored in other variables (that are created, if they do not
#'   exist). Values that are not covered by a specification are then missing in new variables, and remain unchanged
#'   in variables that already existed. Numeric variables can only be recoded in place into numbers, and string
#'   variables only into strings; in order to change the type, use `INTO`.
#' * Factors (e.g., nominal variables in jamovi) are treated as numeric if all their levels are numbers, otherwise as
#'   strings. Attributes (e.g., labels) of recoded variables are not retained.
#' * `crrCnd` restricts the recoding to the rows for which the condition is `TRUE` (equivalent to the use of
#'   `RECODE` inside `DO IF`...`END IF` in SPSS). Rows for which the condition cannot be evaluated (i.e., `NA`) are
#'   treated as if the condition was `FALSE`. See [jmvReadWrite::calculate_vars_omv()] (that also accepts several commands of different types in one call) for complete `DO IF`...`END IF`-structures.
#' * The ellipsis-parameter (`...`) can be used to submit arguments / parameters to the functions that are used for
#'   reading the data. By clicking on the respective function under "See also", you can get a more detailed overview
#'   over which parameters each of those functions take.
#'
#' @seealso
#' `recode_omv` internally uses the following functions for reading and writing data files in different formats:
#' [jmvReadWrite::read_omv()] and [jmvReadWrite::write_omv()] for jamovi-files, [utils::read.table()] for CSV / TSV
#' files, [load()] for reading .RData-files, [readRDS()] for .rds-files, [haven::read_sav()] or [foreign::read.spss()]
#' for SPSS-files, [haven::read_dta()] or [foreign::read.dta()] for Stata-files, [haven::read_sas()] for
#' SAS-data-files, and [haven::read_xpt()] or [foreign::read.xport()] for SAS-transport-files.
#'
#' @examples
#' # recode the variable "Image" into a new variable with three categories
#' crrRcd <- "RECODE Image (LO THRU 4 = 1) (5 THRU 7 = 2) (ELSE = 3) INTO ImgCat."
#' dtaFrm <- jmvReadWrite::recode_omv(dtaInp = jmvReadWrite::AlbumSales, crrSyn = crrRcd)
#' table(dtaFrm$ImgCat)
#' # recode only those rows where a condition is fulfilled
#' dtaFrm <- jmvReadWrite::recode_omv(dtaInp = jmvReadWrite::AlbumSales,
#'                                    crrSyn = "RECODE Image (10 = 9)",
#'                                    crrCnd = "Sales > 100")
#' table(dtaFrm$Image)
#'
#' @export recode_omv
#'
recode_omv <- function(dtaInp = NULL, fleOut = "", crrSyn = NULL, crrCnd = NULL, psvAnl = FALSE,
                       usePkg = c("foreign", "haven"), selSet = "", ...) {

    if (!is.character(crrSyn) || length(crrSyn) == 0 || !all(nzchar(trimws(crrSyn)))) {
        stop("Calling recode_omv requires giving at least one RECODE-command (as character; crrSyn).")
    }

    # check and import input data set (either as data frame or from a file)
    if (!is.null(list(...)[["fleInp"]])) stop("Please use the argument dtaInp instead of fleInp.")
    dtaFrm <- inp2DF(dtaInp = dtaInp, usePkg = usePkg, selSet = selSet, ...)

    # check the syntax (RECODE-commands, existing variables, correct specifications) before anything is recoded
    prsSyn(crrSyn, names(dtaFrm), synTyp = "SPSS", vldKnd = "RECODE")

    # run the recoding, the condition is evaluated once (before the first command is executed)
    selRow <- cndSel(dtaFrm, crrCnd)
    for (crrRcd in crrSyn) dtaFrm <- rcdOne(dtaFrm, crrRcd, selRow)

    # rtnDta in globals.R (unified function to either write the data frame or return it)
    rtnDta(dtaFrm = dtaFrm, fleOut = fleOut, psvAnl = psvAnl, dtaInp = dtaInp, ...)
}

# =================================================================================================
# rcdOne: one RECODE-command (that may consist of several variable lists separated by "/");
# rcdPrt: one variable list with the specifications; rcdVar: one variable

rcdOne <- function(dtaFrm = NULL, crrRcd = "", selRow = NULL) {
    if (is.null(selRow)) selRow <- rep(TRUE, nrow(dtaFrm))
    # get rid of the RECODE-keyword and the closing period
    rcdStr <- trimws(sub("\\.$", "", trimws(sub("^RECODE\\s+", "", trimws(crrRcd), ignore.case = TRUE))))
    for (crrVar in scnTop(rcdStr, "/")) dtaFrm <- rcdPrt(dtaFrm, crrVar, selRow, crrRcd)

    dtaFrm
}

rcdPrt <- function(dtaFrm = NULL, crrVar = "", selRow = NULL, crrRcd = "") {
    allVar <- names(dtaFrm)
    resScn <- rcdScn(crrVar, crrRcd)
    if (length(resScn$grp) == 0) {
        stop(sprintf("RECODE requires at least one pair of old and new values in parentheses:\n \"%s\"\n\n", crrRcd))
    }
    srcNme <- vrsLst(resScn$head, allVar, crrRcd)

    # target variables (INTO): if INTO is missing, the original variable is recoded
    if (grepl("^INTO\\b", resScn$tail, ignore.case = TRUE)) {
        tgtNme <- strsplit(trimws(sub("^INTO", "", resScn$tail, ignore.case = TRUE)), "[[:space:],]+")[[1]]
        tgtNme <- tgtNme[nzchar(tgtNme)]
        # SPSS variable names are not case-sensitive: use the spelling of an already existing variable
        tgtNme <- vapply(tgtNme, function(x) if (any(tolower(allVar) == tolower(x))) allVar[tolower(allVar) == tolower(x)][1] else x,
                         character(1), USE.NAMES = FALSE)
    } else if (!nzchar(resScn$tail)) {
        tgtNme <- srcNme
    } else {
        stop(sprintf("Unexpected text after the recode specifications (expected: INTO):\n \"%s\"\n\n", crrRcd))
    }
    if (length(srcNme) != length(tgtNme)) {
        stop(sprintf("The number of original and target variables have to match up:\n \"%s\"\n\n", crrRcd))
    }

    spcLst <- lapply(resScn$grp, rcdSpc, crrRcd = crrRcd)
    for (k in seq_along(srcNme)) dtaFrm <- rcdVar(dtaFrm, srcNme[k], tgtNme[k], spcLst, selRow, crrRcd)

    dtaFrm
}

# check a RECODE-command (variables, specifications) without executing it; returns the names of the target variables
# (INTO) so that they can be used as variables in the following commands
vldRcd <- function(rcdStm = "", allVar = NULL) {
    rcdStr <- trimws(sub("\\.$", "", trimws(sub("^RECODE\\s+", "", trimws(rcdStm), ignore.case = TRUE))))
    tgtNme <- character(0)
    for (crrVar in scnTop(rcdStr, "/")) {
        resScn <- rcdScn(crrVar, rcdStm)
        if (length(resScn$grp) == 0) {
            stop(sprintf("RECODE requires at least one pair of old and new values in parentheses:\n \"%s\"\n\n", rcdStm))
        }
        # the following to lines [1] check if a variable in the RECODE command isn't in the data (or wasn't created by
        # an earlier command); and [2] parses every (old values = new value) specification and stops on malformed ones
        invisible(vrsLst(resScn$head, allVar, rcdStm))
        invisible(lapply(resScn$grp, rcdSpc, crrRcd = rcdStm))
        if (grepl("^INTO\\b", resScn$tail, ignore.case = TRUE)) {
            crrTgt <- strsplit(trimws(sub("^INTO", "", resScn$tail, ignore.case = TRUE)), "[[:space:],]+")[[1]]
            tgtNme <- c(tgtNme, crrTgt[nzchar(crrTgt)])
        }
    }

    tgtNme
}

rcdVar <- function(dtaFrm = NULL, srcNme = "", tgtNme = "", spcLst = list(), selRow = NULL, crrRcd = "") {
    nRow   <- nrow(dtaFrm)
    srcVal <- cnvInp(dtaFrm[[srcNme]])
    srcChr <- is.character(srcVal)

    # the type of the target variable is determined by the new values (strings or numbers)
    newKnd <- vapply(spcLst, function(x) x$new$knd, character(1))
    hasChr <- any(newKnd == "str")
    hasNum <- any(newKnd == "num")
    if (hasChr && hasNum) {
        stop(sprintf("The new values of a RECODE command must either all be numbers or all be strings:\n \"%s\"\n\n", crrRcd))
    }
    tgtChr <- if (hasChr) TRUE else if (hasNum) FALSE else srcChr
    if (identical(srcNme, tgtNme) && tgtChr != srcChr) {
        stop(sprintf(paste0("Variable \"%s\" is %s, but the new values are %s. In order to change the type, recode into another ",
                            "variable (INTO):\n \"%s\"\n\n"), srcNme, ifelse(srcChr, "a string", "numeric"),
                     ifelse(tgtChr, "strings", "numbers"), crrRcd))
    }

    # the start values are the original values (recoding in place), the values of the target variable (if it
    # exists), or missing values (new variable)
    if (identical(srcNme, tgtNme)) {
        outVal <- srcVal
    } else if (tgtNme %in% names(dtaFrm)) {
        outVal <- cnvInp(dtaFrm[[tgtNme]])
        } else {
        outVal <- rep(NA, nRow)
        }
    outVal <- if (tgtChr) as.character(outVal) else suppressWarnings(as.numeric(outVal))

    # the first matching specification is used
    fndVal <- rep(FALSE, nRow)
    for (crrSpc in spcLst) {
        crrSel <- rep(FALSE, nRow)
        for (crrItm in crrSpc$itm) crrSel <- crrSel | rcdMtc(srcVal, crrItm, srcChr, srcNme, crrRcd)
        crrSel <- selRow & !fndVal & crrSel
        if (crrSpc$new$knd == "cpy") {
            outVal[crrSel] <- if (tgtChr) as.character(srcVal[crrSel]) else suppressWarnings(as.numeric(srcVal[crrSel]))
        } else if (crrSpc$new$knd %in% c("sys", "mis")) {
            outVal[crrSel] <- NA
        } else {
            outVal[crrSel] <- crrSpc$new$val
    }
        fndVal <- fndVal | crrSel
    }
    dtaFrm[[tgtNme]] <- outVal

    dtaFrm
    }

# which values match an old-value specification (returns a logical vector without missing values)
rcdMtc <- function(x = NULL, crrItm = NULL, isChr = FALSE, varNme = "", crrRcd = "") {
    chkTyp <- function(wntChr, rtnVal) {
        if (wntChr == isChr) {
            rtnVal
        } else {
            stop(sprintf("Variable \"%s\" is %s, but the old values used for it are %s:\n \"%s\"\n\n",
                         varNme, ifelse(isChr, "a string", "numeric"), ifelse(wntChr, "strings", "numbers or ranges"), crrRcd))
        }
    }
    switch(crrItm$typ,
           els = rep(TRUE, length(x)),
           sys = is.na(x),
           mis = is.na(x),
           num = chkTyp(FALSE, !is.na(x) & x == crrItm$val),
           str = chkTyp(TRUE,  !is.na(x) & trimws(x, "right") == trimws(crrItm$val, "right")),
           rng = chkTyp(FALSE, !is.na(x) & x >= crrItm$lo & x <= crrItm$hi),
           stop(sprintf("Unknown type of specification: %s", crrItm$typ)))
}

# =================================================================================================
# parsing the RECODE-specifications

# split a string at a character (e.g., "/" or "=") that is not within quotes or parentheses
scnTop <- function(inpStr = "", sepChr = "/") {
    chrVec <- strsplit(inpStr, "")[[1]]
    outPrt <- character(0)
    staPos <- 1
    qteChr <- ""
    dpt    <- 0
    for (i in seq_along(chrVec)) {
        if (nzchar(qteChr)) {
            if (chrVec[i] == qteChr) qteChr <- ""
        } else if (chrVec[i] == "'" || chrVec[i] == "\"") {
            qteChr <- chrVec[i]
        } else if (chrVec[i] == "(") {
            dpt <- dpt + 1
        } else if (chrVec[i] == ")") {
            dpt <- dpt - 1
        } else if (chrVec[i] == sepChr && dpt == 0) {
            outPrt <- c(outPrt, substr(inpStr, staPos, i - 1))
            staPos <- i + 1
    }
}

    trimws(c(outPrt, substr(inpStr, staPos, nchar(inpStr))))
}

# split a variable list with specifications into the part before the first parenthesis (head; the variables),
# the content of the top-level parentheses (grp; the specifications), and the part after the last one (tail; INTO...)
rcdScn <- function(inpStr = "", crrRcd = "") {
    chrVec <- strsplit(inpStr, "")[[1]]
    qteChr <- ""
    dpt    <- 0
    staPos <- 0
    endPos <- 0
    hdStr  <- NULL
    grpVec <- character(0)
    for (i in seq_along(chrVec)) {
        if (nzchar(qteChr)) {
            if (chrVec[i] == qteChr) qteChr <- ""
        } else if (chrVec[i] == "'" || chrVec[i] == "\"") {
            qteChr <- chrVec[i]
        } else if (chrVec[i] == "(") {
            if (dpt == 0) {
                staPos <- i
                if (is.null(hdStr)) hdStr <- substr(inpStr, 1, i - 1)
            }
            dpt <- dpt + 1
        } else if (chrVec[i] == ")") {
            dpt <- dpt - 1
            if (dpt == 0) {
                grpVec <- c(grpVec, substr(inpStr, staPos + 1, i - 1))
                endPos <- i
            }
        }
        if (dpt < 0) break
    }
    if (dpt != 0 || nzchar(qteChr)) {
        stop(sprintf("Unbalanced parentheses or quotation marks in the RECODE command:\n \"%s\"\n\n", crrRcd))
    }

    list(head = trimws(if (is.null(hdStr)) inpStr else hdStr), grp = grpVec,
         tail = trimws(substr(inpStr, endPos + 1, nchar(inpStr))))
}

# list of variables (variable names separated by spaces or commas, abbreviated lists "a TO c" are expanded)
vrsLst <- function(vrsTxt = "", allVar = NULL, crrRcd = "") {
    vrsVec <- strsplit(trimws(expTO(vrsTxt, allVar)), "[[:space:],]+")[[1]]
    vrsVec <- vrsVec[nzchar(vrsVec)]
    if (length(vrsVec) == 0) {
        stop(sprintf("The RECODE command doesn't contain a variable to recode:\n \"%s\"\n\n", crrRcd))
    }
    vrsPos <- match(tolower(vrsVec), tolower(allVar))
    if (anyNA(vrsPos)) {
        stop(sprintf("Variable(s) \"%s\" not contained in the data, recoding is not possible:\n \"%s\"\n\n",
                     paste(vrsVec[is.na(vrsPos)], collapse = "\", \""), crrRcd))
    }

    allVar[vrsPos]
}

# one value or keyword (knd: num, str, lo, hi, mis, sys, els, cpy)
rcdVal <- function(crrTok = "", crrCmd = "") {
    # the keywords (case-insensitive) and the kind of value that they stand for
    kwdKnd <- c(LO = "lo", LOWEST = "lo", HI = "hi", HIGHEST = "hi", MISSING = "mis", SYSMIS = "sys", ELSE = "els", COPY = "cpy")
    tokUpp <- toupper(crrTok)
    if (tokUpp %in% names(kwdKnd)) {
        outKnd <- kwdKnd[[tokUpp]]
        outVal <- switch(outKnd, lo = -Inf, hi = Inf, NA)
    } else if (grepl("^\".*\"$|^'.*'$", crrTok)) {
        outKnd <- "str"
        outVal <- substr(crrTok, 2, nchar(crrTok) - 1)
    } else {
        outKnd <- "num"
        outVal <- suppressWarnings(as.numeric(crrTok))
        if (is.na(outVal)) stop(sprintf("Unrecognized value \"%s\" in the RECODE command:\n \"%s\"\n\n", crrTok, crrCmd))
    }

    list(knd = outKnd, val = outVal)
}

# one specification, i.e., the content of one pair of parentheses: "old values = new value"
rcdSpc <- function(spcTxt = "", crrRcd = "") {
    spcPrt <- scnTop(spcTxt, "=")
    if (length(spcPrt) != 2 || !nzchar(spcPrt[1]) || !nzchar(spcPrt[2])) {
        stop(sprintf("Each specification must have the form (old values = new value), but \"(%s)\" has not:\n \"%s\"\n\n", spcTxt, crrRcd))
    }
    ptnTok <- "\"[^\"]*\"|'[^']*'|[^[:space:],]+"
    oldTok <- regmatches(spcPrt[1], gregexpr(ptnTok, spcPrt[1]))[[1]]
    newTok <- regmatches(spcPrt[2], gregexpr(ptnTok, spcPrt[2]))[[1]]
    if (length(newTok) != 1) stop(sprintf("Only one new value is permitted in (%s):\n \"%s\"\n\n", spcTxt, crrRcd))
    newVal <- rcdVal(newTok, crrRcd)
    if (!newVal$knd %in% c("num", "str", "cpy", "sys", "mis")) {
        stop(sprintf("A number, a string, SYSMIS, or COPY are permitted as new value, but not \"%s\":\n \"%s\"\n\n", newTok, crrRcd))
    }

    itmLst <- list()
    i <- 1
    while (i <= length(oldTok)) {
        if (i + 2 <= length(oldTok) && toupper(oldTok[i + 1]) == "THRU") {
            loVal <- rcdVal(oldTok[i], crrRcd)
            hiVal <- rcdVal(oldTok[i + 2], crrRcd)
            if (!loVal$knd %in% c("num", "lo") || !hiVal$knd %in% c("num", "hi")) {
                stop(sprintf("Ranges (THRU) are only possible between numbers, LO and HI (not \"%s THRU %s\"):\n \"%s\"\n\n",
                             oldTok[i], oldTok[i + 2], crrRcd))
            }
            itmLst[[length(itmLst) + 1]] <- list(typ = "rng", lo = loVal$val, hi = hiVal$val)
            i <- i + 3
    } else {
            oldVal <- rcdVal(oldTok[i], crrRcd)
            if (oldVal$knd %in% c("lo", "hi", "cpy")) {
                stop(sprintf("\"%s\" can't be used as old value (except for ranges: LO THRU ..., ... THRU HI):\n \"%s\"\n\n", oldTok[i], crrRcd))
            }
            itmLst[[length(itmLst) + 1]] <- list(typ = oldVal$knd, val = oldVal$val)
            i <- i + 1
        }
    }
    if (length(itmLst) == 0) stop(sprintf("No old value in (%s):\n \"%s\"\n\n", spcTxt, crrRcd))

    list(itm = itmLst, new = newVal)
}
