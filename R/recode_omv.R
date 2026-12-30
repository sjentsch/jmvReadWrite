#' Recode variables (using SPSS-syntax) in .omv-files for the statistical spreadsheet 'jamovi'
#' (<https://www.jamovi.org>)
#'
#' @inheritParams aggregate_omv dtaInp fleOut usePkg selSet
#' @param crrSyn Character (vector) with one or more RECODE-commands (see Details)
#' @param crrCnd Condition (default: NULL) that restricts the recoding to certain cases / rows (see Details). Either a
#'               logical vector (with one entry per row) or a character with a logical expression (e.g., `"Image >
#'               5"`)
#' @param frcXfm Whether recoding into a new variable (`INTO`) is stored as a jamovi "Transformed variable" even if the
#'                specification is long (TRUE / FALSE; default: FALSE; see Details)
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
#'   treated as if the condition was `FALSE`. See [jmvReadWrite::calculate_vars_omv()] (that also accepts several
#'   commands of different types in one call) for complete `DO IF`...`END IF`-structures.
#' * If a variable is recoded into a new variable (`INTO`), and the specification can be expressed as jamovi-formula
#'   (conditions on the original variable, optionally combined with `crrCnd`), the new variable is stored as a jamovi
#'   "Transformed variable" (column type "Recoded"; the specification is added to the transforms of the data set, see
#'   the jamovi menu "Transform"). The values are in any case calculated here and written to the column; before the
#'   variable is stored as "Transformed", it is checked that jamovi's calculation gives the same values. Recoding in
#'   place, `SYSMIS` / `MISSING` as old value, and a `crrCnd` that is not given as character are not possible with
#'   Transformed variables (the values are still recoded). As jamovi recalculates all Transformed variables whenever
#'   data are changed, long specifications slow jamovi down. If the specification has more than 50 conditions
#'   (one for each value / range), a warning is issued and the variable is stored as Data variable; `frcXfm = TRUE`
#'   enforces storing it as Transformed variable.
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
recode_omv <- function(dtaInp = NULL, fleOut = "", crrSyn = NULL, crrCnd = NULL, frcXfm = FALSE, psvAnl = FALSE,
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
    # (cndTxt: the condition as character if available for storing the recoding as Transformed variable; NA if it
    # is not available as character, i.e., can't be used in the formula of a Transformed variable)
    selRow <- cndSel(dtaFrm, crrCnd)
    cndTxt <- if (is.null(crrCnd)) NULL else if (is.character(crrCnd)) crrCnd else NA_character_
    xfmReg <- xfmNew()
    for (crrRcd in crrSyn) dtaFrm <- rcdOne(dtaFrm, crrRcd, selRow, cndTxt, xfmReg)
    # store variables recoded into new variables as Transformed variables (xfmFin; see below)
    dtaFrm <- xfmFin(dtaFrm, xfmReg, frcXfm)

    # rtnDta in globals.R (unified function to either write the data frame or return it)
    rtnDta(dtaFrm = dtaFrm, fleOut = fleOut, psvAnl = psvAnl, dtaInp = dtaInp, ...)
}

# =================================================================================================
# rcdOne: one RECODE-command (that may consist of several variable lists separated by "/");
# rcdPrt: one variable list with the specifications; rcdVar: one variable

# (cndTxt, xfmReg: the condition (SPSS-syntax) and a registry for collecting the information that is needed for
# storing the recoding as Transformed variable, see xfmNew / xfmFin below; both are optional)
rcdOne <- function(dtaFrm = NULL, crrRcd = "", selRow = NULL, cndTxt = NULL, xfmReg = NULL) {
    if (is.null(selRow)) selRow <- rep(TRUE, nrow(dtaFrm))
    # get rid of the RECODE-keyword and the closing period
    rcdStr <- trimws(sub("\\.$", "", trimws(sub("^RECODE\\s+", "", trimws(crrRcd), ignore.case = TRUE))))
    for (crrVar in scnTop(rcdStr, "/")) dtaFrm <- rcdPrt(dtaFrm, crrVar, selRow, crrRcd, cndTxt, xfmReg)

    dtaFrm
}

rcdPrt <- function(dtaFrm = NULL, crrVar = "", selRow = NULL, crrRcd = "", cndTxt = NULL, xfmReg = NULL) {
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
    rcdSrs(spcLst, crrRcd)
    for (k in seq_along(srcNme)) {
        dtaFrm <- rcdVar(dtaFrm, srcNme[k], tgtNme[k], spcLst, selRow, crrRcd)
        if (!is.null(xfmReg)) {
            xfmReg$ent[[length(xfmReg$ent) + 1]] <- list(src = srcNme[k], tgt = tgtNme[k], spc = spcLst, cnd = cndTxt)
        }
    }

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
        rcdSrs(lapply(resScn$grp, rcdSpc, crrRcd = rcdStm), rcdStm)
        if (grepl("^INTO\\b", resScn$tail, ignore.case = TRUE)) {
            crrTgt <- strsplit(trimws(sub("^INTO", "", resScn$tail, ignore.case = TRUE)), "[[:space:],]+")[[1]]
            tgtNme <- c(tgtNme, crrTgt[nzchar(crrTgt)])
        }
    }

    tgtNme
}

# sanity check: if the old values (single values and ranges) of a RECODE-command mostly follow one another without gaps (at
# least minStp steps, e.g., 136 = 65, 137 THRU 139 = 66, 142 THRU 143 = 68, ...), a value or range that is out of the
# order (e.g., 140141 instead of 140 THRU 141 or 140, 141) is most likely a typo and stops the command with an error;
# gaps that are in the order (e.g., 6 followed by 20) are not an error, and only integers are checked
rcdSrs <- function(spcLst = list(), crrRcd = "", minStp = 5) {
    itmLst <- Filter(function(x) x$typ %in% c("num", "rng"), unlist(lapply(spcLst, function(x) x$itm), recursive = FALSE))
    nItm   <- length(itmLst)
    if (nItm < minStp + 2) return(invisible(NULL))
    loVal <- vapply(itmLst, function(x) if (x$typ == "num") x$val else x$lo, numeric(1))
    hiVal <- vapply(itmLst, function(x) if (x$typ == "num") x$val else x$hi, numeric(1))
    fnt   <- c(loVal, hiVal)[is.finite(c(loVal, hiVal))]
    if (any(fnt != round(fnt))) return(invisible(NULL))
    # contiguous[j]: item j + 1 starts directly after the end of item j
    cntVal <- is.finite(loVal[-1]) & is.finite(hiVal[-nItm]) & loVal[-1] == hiVal[-nItm] + 1
    if (sum(cntVal) < minStp) return(invisible(NULL))
    for (k in seq(2, nItm - 1)) {
        # the neighbors are in the order, the item isn't between them, and one of the neighbors is part of a series
        if (hiVal[k - 1] < loVal[k + 1] && !(loVal[k] > hiVal[k - 1] && hiVal[k] < loVal[k + 1]) &&
            ((k >= 3 && cntVal[k - 2]) || (k + 1 < nItm && cntVal[k + 1]))) {
            crrTxt <- if (loVal[k] == hiVal[k]) fmtNum(loVal[k]) else paste(fmtNum(loVal[k]), "THRU", fmtNum(hiVal[k]))
            stop(sprintf(paste0("The old value \"%s\" breaks the succession of the old values before (up to %s) and after it (from %s) ",
                                "in the RECODE command. Is there a typo (e.g., a missing THRU or a missing separator)?\n \"%s\"\n\n"),
                         crrTxt, fmtNum(hiVal[k - 1]), fmtNum(loVal[k + 1]), crrRcd), call. = FALSE)
        }
    }

    invisible(NULL)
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
        stop(sprintf(paste0("Variable \"%s\" is %s, but the new values are %s. In order to change the type, recode into ",
                            "another variable (INTO):\n \"%s\"\n\n"), srcNme, ifelse(srcChr, "a string", "numeric"),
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
                stop(sprintf("\"%s\" can't be used as old value (except for ranges: LO THRU ..., ... THRU HI):\n \"%s\"\n\n",
                             oldTok[i], crrRcd))
            }
            itmLst[[length(itmLst) + 1]] <- list(typ = oldVal$knd, val = oldVal$val)
            i <- i + 1
        }
    }
    if (length(itmLst) == 0) stop(sprintf("No old value in (%s):\n \"%s\"\n\n", spcTxt, crrRcd))

    list(itm = itmLst, new = newVal)
}

# =================================================================================================
# storing a recoding (into a new variable) as jamovi "Transformed variable": (1) the column gets the attributes
# columnType = "Recoded", formula = RECODE(...), formulaMessage, parentId (id of the original variable) and transform
# (id of the transform), (2) the attribute "transforms" of the data set gets a new entry (a list with name, id, suffix,
# formula, formulaMessage, measureType, description; as in the file that jamovi exports for transforms), (3) the values
# are calculated here (rcdVar). The formula of a transform is a list: condition 1, value 1, condition 2, value 2, ...,
# else-value. Each condition begins with an operator (it is applied to the original variable; e.g., "<= 45 and Gender ==
# 1"), the first condition that is fulfilled determines the value. A recoding is only stored as Transformed variable
# if jamovi's calculation (nested in xfmEvl) gives the same values as the ones calculated here.

# above this number of conditions, jamovi would be slowed down too much (unless frcXfm = TRUE)
xfmLim <- 100

# registry (environment, so that it can be filled by rcdOne): ent - the recodings, bad - variables that are changed by
# other commands (calculate_vars_omv)
xfmNew <- function() {
    xfmReg <- new.env()
    xfmReg$ent <- list()
    xfmReg$bad <- character(0)

    xfmReg
}

fmtNum <- function(crrNum = 0) format(crrNum, digits = 15, scientific = FALSE, trim = TRUE)

# the conditions and values for one original variable (one recoding or a sequence of them, as the branches of
# DO IF ... ELSE IF ... END IF), NULL if this isn't possible. drpLow: lower bounds of ranges are dropped if all smaller
# values are covered by earlier conditions ("<= 45" instead of ">= 0 and $source <= 45"; the first match counts)
xfmPrs <- function(dtaFrm = NULL, srcNme = "", srcVal = NULL, entLst = list(), drpLow = TRUE) {
    srcChr <- is.character(srcVal)
    nRow   <- length(srcVal)
    srcNnA <- srcVal[!is.na(srcVal)]
    # are all values integers (then, after a value / range up to n, n + 1 is the next one)
    stpInt <- if (!srcChr && all(srcNnA == round(srcNnA))) 1 else 0
    prsLst <- list()
    elsRes <- list(txt = "NA", knd = "sys", val = NA)
    for (i in seq_along(entLst)) {
        crrEnt <- entLst[[i]]
        cndFor <- NULL
        cndMsk <- rep(TRUE, nRow)
        if (!is.null(crrEnt$cnd)) {
            if (is.na(crrEnt$cnd)) return(NULL)
            cndFor <- cndFml(dtaFrm, crrEnt$cnd)
            if (is.null(cndFor)) return(NULL)
            cndMsk <- cndSel(dtaFrm, crrEnt$cnd)
            if (grepl("\\bor\\b", cndFor)) cndFor <- paste0("(", cndFor, ")")
        }
        # everything up to cvr is covered by earlier conditions of this recoding
        cvr <- if (srcChr || length(srcNnA) == 0) -Inf else min(srcNnA) - stpInt
        for (crrSpc in crrEnt$spc) {
            newKnd <- crrSpc$new$knd
            newVal <- if (newKnd %in% c("num", "str")) crrSpc$new$val else NA
            if (newKnd == "str" && grepl("['\\\\]", newVal)) return(NULL)
            newTxt <- switch(newKnd, num = fmtNum(newVal), str = paste0("'", newVal, "'"), cpy = "$source", "NA")
            spcStr <- length(prsLst)
            for (crrItm in crrSpc$itm) {
                typ <- crrItm$typ
                if (typ == "els") {
                    # ELSE with a missing value as result doesn't change anything; otherwise, it is the else-value of
                    # the transform and only possible in the last command and if there is no condition
                    if (!newKnd %in% c("sys", "mis")) {
                        if (i < length(entLst) || !is.null(crrEnt$cnd) || length(crrSpc$itm) > 1) return(NULL)
                        elsRes <- list(txt = newTxt, knd = newKnd, val = newVal)
                    }
                    break
                }
                if (typ == "num" && !srcChr) {
                    if (drpLow && stpInt == 1 && crrItm$val == cvr + 1) {
                        crrOpr <- list(txt = paste("<=", fmtNum(crrItm$val)), knd = "le", hi = crrItm$val)
                        cvr <- crrItm$val
                    } else {
                        crrOpr <- list(txt = paste("==", fmtNum(crrItm$val)), knd = "eq", val = crrItm$val)
                    }
                } else if (typ == "str" && srcChr) {
                    if (grepl("['\\\\]", crrItm$val)) return(NULL)
                    crrOpr <- list(txt = paste0("== '", crrItm$val, "'"), knd = "eq", val = crrItm$val)
                } else if (typ == "rng" && !srcChr) {
                    lo <- crrItm$lo
                    hi <- crrItm$hi
                    if (is.infinite(lo) && is.infinite(hi)) return(NULL)
                    cntLow <- is.infinite(lo) || (drpLow && lo <= cvr + stpInt)
                    if (is.infinite(hi)) {
                        crrOpr <- list(txt = paste(">=", fmtNum(lo)), knd = "ge", lo = lo)
                        if (cntLow) cvr <- Inf
                    } else if (cntLow) {
                        crrOpr <- list(txt = paste("<=", fmtNum(hi)), knd = "le", hi = hi)
                        cvr <- max(cvr, hi)
                    } else {
                        # (the second part of a range needs the variable: $source is replaced by jamovi with the original variable)
                        crrOpr <- list(txt = paste(">=", fmtNum(lo), "and $source <=", fmtNum(hi)), knd = "rg", lo = lo, hi = hi)
                    }
                } else {
                    # missing values as old values (or a value that doesn't fit to the variable)
                    return(NULL)
                }
                crrMsk <- switch(crrOpr$knd, le = srcVal <= crrOpr$hi, ge = srcVal >= crrOpr$lo,
                                 rg = srcVal >= crrOpr$lo & srcVal <= crrOpr$hi, eq = srcVal == crrOpr$val)
                crrMsk <- (crrMsk %in% TRUE) & cndMsk
                # several values / ranges of one specification that follow one another (e.g., 140, 141 = 67) result in
                # one condition (the last one: "<= 141"), because the first match counts
                if (length(prsLst) > spcStr && crrOpr$knd == "le" && prsLst[[length(prsLst)]]$knd == "le" &&
                    crrOpr$hi >= prsLst[[length(prsLst)]]$hi) {
                    prsLst[[length(prsLst)]] <- NULL
                }
                prsLst[[length(prsLst) + 1]] <- list(cnd = paste0(crrOpr$txt, if (is.null(cndFor)) "" else paste0(" and ", cndFor)),
                                                     val = newTxt, msk = crrMsk, knd = crrOpr$knd, hi = crrOpr$hi,
                                                     vKd = newKnd, vVl = newVal)
            }
            # everything after ELSE is never reached
            if (any(vapply(crrSpc$itm, function(x) x$typ == "els", logical(1)))) break
        }
    }

    list(prs = prsLst, els = elsRes)
}

# the values that jamovi calculates for the conditions in xfmPrs: the first condition that is fulfilled determines the
# value, missing values in the original variable stay missing, and all other values get the else-value
xfmEvl <- function(prsRes = NULL, srcVal = NULL) {
    outVal <- rep(NA, length(srcVal))
    fndVal <- rep(FALSE, length(srcVal))
    for (crrPrs in prsRes$prs) {
        crrSel <- crrPrs$msk & !fndVal
        outVal[crrSel] <- if (crrPrs$vKd == "cpy") srcVal[crrSel] else crrPrs$vVl
        fndVal <- fndVal | crrSel
    }
    crrSel <- !fndVal & !is.na(srcVal)
    outVal[crrSel] <- if (prsRes$els$knd == "cpy") srcVal[crrSel] else prsRes$els$val

    outVal
}

xfmSme <- function(valA = NULL, valB = NULL) {
    length(valA) == length(valB) && identical(is.na(valA), is.na(valB)) && all(valA[!is.na(valA)] == valB[!is.na(valB)])
}

# conditions / values for storing a recoding as Transformed variable: list(frm = formula of the transform, ...) or NULL
xfmBld <- function(dtaFrm = NULL, srcNme = "", tgtNme = "", entLst = list()) {
    srcVal <- cnvInp(dtaFrm[[srcNme]])
    tgtVal <- cnvInp(dtaFrm[[tgtNme]])
    for (drpLow in c(TRUE, FALSE)) {
        prsRes <- xfmPrs(dtaFrm, srcNme, srcVal, entLst, drpLow)
        if (is.null(prsRes)) return(NULL)
        if (xfmSme(xfmEvl(prsRes, srcVal), tgtVal)) {
            return(c(unlist(lapply(prsRes$prs, function(x) c(x$cnd, x$val))), prsRes$els$txt))
        }
    }

    NULL
}

# make sure that all columns have unique ids (as attribute "id"; parentId needs to refer to them)
xfmIds <- function(dtaFrm = NULL) {
    idVec <- vapply(dtaFrm, function(x) {
        crrId <- suppressWarnings(as.integer(attr(x, "id")[1]))
        if (length(crrId) == 0) NA_integer_ else crrId
    }, integer(1))
    if (anyDuplicated(idVec[!is.na(idVec)]) > 0) idVec[] <- NA_integer_
    misPos <- which(is.na(idVec))
    idVec[misPos] <- max(0L, idVec, na.rm = TRUE) + seq_along(misPos)
    for (i in seq_along(dtaFrm)) attr(dtaFrm[[i]], "id") <- idVec[i]

    dtaFrm
}

# store the recodings that are registered in xfmReg as Transformed variables (if possible and reasonable)
xfmFin <- function(dtaFrm = NULL, xfmReg = NULL, frcXfm = FALSE) {
    if (is.null(xfmReg) || length(xfmReg$ent) == 0) return(dtaFrm)

    bldLst <- list()
    for (tgtNme in unique(vapply(xfmReg$ent, function(x) x$tgt, character(1)))) {
        entLst <- Filter(function(x) identical(x$tgt, tgtNme), xfmReg$ent)
        srcNme <- entLst[[1]]$src
        # not possible: recoding in place, several original variables, or target changed by another command
        if (identical(srcNme, tgtNme) || tgtNme %in% xfmReg$bad ||
            !all(vapply(entLst, function(x) identical(x$src, srcNme), logical(1)))) next
        nCnd <- sum(vapply(entLst, function(x) sum(vapply(x$spc, function(y) length(y$itm), numeric(1))), numeric(1)))
        if (nCnd > xfmLim && !frcXfm) {
            warning(sprintf(paste0("Variable \"%s\" is recoded using %d conditions. Storing this as a Transformed ",
                                   "variable in jamovi would slow jamovi down considerably (all calculations are ",
                                   "repeated whenever data are changed). Therefore, the values are stored as a Data ",
                                   "variable. Use frcXfm = TRUE to enforce storing it as Transformed variable."),
                            tgtNme, nCnd))
            next
        }
        frmTrf <- xfmBld(dtaFrm, srcNme, tgtNme, entLst)
        if (is.null(frmTrf)) {
            if (frcXfm) {
                warning(sprintf(paste0("The recoding into variable \"%s\" can't be expressed as Transformed variable in jamovi (or gives ",
                                       "different results); the values are stored as a Data variable."), tgtNme))
            }
            next
        }
        bldLst[[tgtNme]] <- list(src = srcNme, frm = frmTrf)
    }
    if (length(bldLst) == 0) return(dtaFrm)

    # existing transforms (e.g., from the input file) are retained and re-used if one has the same formula (and
    # measureType "None"); otherwise, a new one is appended (the id counts up)
    dtaFrm <- xfmIds(dtaFrm)
    trfAll <- attr(dtaFrm, "transforms")
    if (!is.list(trfAll)) trfAll <- list()
    nxtId  <- max(0L, as.integer(unlist(lapply(trfAll, function(x) x$id))))
    for (tgtNme in names(bldLst)) {
        crrBld <- bldLst[[tgtNme]]
        trfPos <- which(vapply(trfAll, function(x) identical(unlist(x$formula), crrBld$frm) && identical(x$measureType, "None"), logical(1)))[1]
        if (is.na(trfPos)) {
            nxtId <- nxtId + 1L
            trfAll[[length(trfAll) + 1]] <- list(name = paste("Transform", length(trfAll) + 1), id = nxtId, suffix = "",
                                                 formula = as.list(crrBld$frm),
                                                 formulaMessage = as.list(rep("", length(crrBld$frm))),
                                                 measureType = "None", description = "")
            trfPos <- length(trfAll)
        }
        crrFrm <- crrBld$frm
        nPair  <- (length(crrFrm) - 1) %/% 2
        fmlPrt <- character(0)
        for (k in seq_len(nPair)) fmlPrt <- c(fmlPrt, paste0("`", crrBld$src, "` ", crrFrm[2 * k - 1]), crrFrm[2 * k])
        fmlStr <- paste0("RECODE(`", crrBld$src, "`,",
                         paste(c(fmlPrt, "IFMISS($source, NA, 1)", crrFrm[length(crrFrm)]), collapse = ","), ")")

        crrCol <- dtaFrm[[tgtNme]]
        attr(crrCol, "columnType")     <- "Recoded"
        attr(crrCol, "formula")        <- fmlStr
        attr(crrCol, "formulaMessage") <- ""
        attr(crrCol, "parentId")       <- attr(dtaFrm[[crrBld$src]], "id")
        attr(crrCol, "transform")      <- trfAll[[trfPos]]$id
        dtaFrm[[tgtNme]] <- crrCol
    }
    attr(dtaFrm, "transforms") <- trfAll

    dtaFrm
}
