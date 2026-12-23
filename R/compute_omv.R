# jamovi Computed variables
# https://raw.githubusercontent.com/jamovi/jamovi/refs/heads/main/client/main/vareditor/formulatoolbar.ts
# on Linux: curl -s https://raw.githubusercontent.com/jamovi/jamovi/refs/heads/main/client/main/vareditor/formulatoolbar.ts | grep "^\s*{ name:" | cut -d\' -f2 | sort | sed ':a;N;$!ba;s/\n/", "/g'
# SPSS COMPUTE command
# https://www.ibm.com/docs/en/spss-statistics/SaaS?topic=expressions-arithmetic-operations
# https://www.ibm.com/docs/en/spss-statistics/SaaS?topic=expressions-relational-operators
# https://www.ibm.com/docs/en/spss-statistics/SaaS?topic=expressions-logical-operators
# https://www.ibm.com/docs/en/spss-statistics/SaaS?topic=expressions-not-logical-operator

#' Compute a variable (using jamovi- or SPSS-syntax) in .omv-files for the statistical spreadsheet 'jamovi'
#' (<https://www.jamovi.org>)
#'
#' @inheritParams aggregate_omv dtaInp fleOut usePkg selSet
#' @param crrSyn Character (vector) with one or more commands that calculate variables (see Details)
#' @param crrCnd Condition (default: NULL) that restricts the calculation to certain cases / rows (see Details). Either
#'               a logical vector (with one entry per row) or a character with a logical expression (e.g., `"Sales >
#'               100"`)
#' @param psvAnl Whether analyses that are contained in the input file shall be transferred to the output file (TRUE /
#'               FALSE; default: FALSE)
#' @param ...    Additional arguments passed on to methods; see Details below
#'
#' @return a data frame (only returned if `fleOut` is empty) that contains the calculated variable(s)
#'
#' @details
#' * `crrSyn` can contain commands in the syntax of the SPSS-command `COMPUTE` (e.g., `"COMPUTE ratio = Sales /
#'   Adverts."`) or in the syntax of the jamovi formulas (e.g., `"ratio = Sales / Adverts"`). If the command begins
#'   with `COMPUTE`, SPSS-syntax is assumed, i.e., `=` within the expression is a comparison (and not an assignment),
#'   the logical operators `AND`, `OR`, `NOT`, `~`, `EQ`, `NE`, `LT`, `LE`, `GT`, `GE`, `<>` are available, variable
#'   lists can be abbreviated using `TO`, the SPSS-functions are available (e.g., `SD`, `RND`, `LG10`, `CONCAT`,
#'   `RV.NORMAL`, or `CDF.NORMAL`) and functions for missing values (e.g., `MEAN`, `SUM`) ignore missing values
#'   (`MEAN.3(...)` requires at least three valid values). If several commands are given, they are executed in the
#'   order in which they are given.
#' * If all functions that are used in a command are available in jamovi, the variable is created as a "Computed
#'   variable" and the formula is stored (using the jamovi-syntax) in the output file. Otherwise, the values are
#'   calculated (and stored) but the variable is a normal data variable.
#' * Only functions from a fixed list (the jamovi- and SPSS-functions that are implemented) and the usual arithmetic,
#'   relational and logical operators are executed; arbitrary R code is not evaluated. SPSS-functions that are not
#'   implemented (e.g., date and time functions, or some distributions) throw an error.
#' * `crrCnd` restricts the calculation to the rows for which the condition is `TRUE` (equivalent to `DO IF` or `IF`
#'   in SPSS). In the other rows, the existing values of the variable are retained (or it is missing, if the variable
#'   is new). Rows for which the condition cannot be evaluated (i.e., `NA`) are treated as if the condition was
#'   `FALSE`. See [jmvReadWrite::calculate_vars_omv()] (that also accepts several commands of different types in one
#'   call) for complete `DO IF`...`END IF`-structures.
#' * The ellipsis-parameter (`...`) can be used to submit arguments / parameters to the functions that are used for
#'   reading the data. By clicking on the respective function under "See also", you can get a more detailed overview
#'   over which parameters each of those functions take.
#'
#' @seealso
#' `compute_omv` internally uses the following functions for reading and writing data files in different formats:
#' [jmvReadWrite::read_omv()] and [jmvReadWrite::write_omv()] for jamovi-files, [utils::read.table()] for CSV / TSV
#' files, [load()] for reading .RData-files, [readRDS()] for .rds-files, [haven::read_sav()] or [foreign::read.spss()]
#' for SPSS-files, [haven::read_dta()] or [foreign::read.dta()] for Stata-files, [haven::read_sas()] for
#' SAS-data-files, and [haven::read_xpt()] or [foreign::read.xport()] for SAS-transport-files.
#'
#' @examples
#' dtaFrm <- jmvReadWrite::compute_omv(dtaInp = jmvReadWrite::AlbumSales,
#'                                     crrSyn = c("COMPUTE logAdv = LG10(Adverts + 1).",
#'                                                "COMPUTE hiImg = Image >= 8."))
#' head(dtaFrm[, c("Adverts", "logAdv", "Image", "hiImg")])
#' # jamovi-syntax can be used as well (note that "==" tests for equality)
#' dtaFrm <- jmvReadWrite::compute_omv(dtaInp = jmvReadWrite::AlbumSales,
#'                                     crrSyn = "bigSale = IF(Sales > 100, 1, 0)")
#' table(dtaFrm[, "bigSale"])
#' # calculate a variable only for those rows where a condition is fulfilled
#' dtaFrm <- jmvReadWrite::compute_omv(dtaInp = jmvReadWrite::AlbumSales,
#'                                     crrSyn = "COMPUTE ratio = Sales / Adverts.", crrCnd = "Adverts > 0")
#' summary(dtaFrm[, "ratio"])
#'
#' @export compute_omv
compute_omv <- function(dtaInp = NULL, fleOut = "", crrSyn = NULL, crrCnd = NULL, psvAnl = FALSE,
                        usePkg = c("foreign", "haven"), selSet = "", ...) {

    if (!is.character(crrSyn) || length(crrSyn) == 0 || !all(nzchar(trimws(crrSyn)))) {
        stop("Calling compute_omv requires giving at least one command (as character) that calculates a variable (crrSyn).")
    }

    # check and import input data set (either as data frame or from a file)
    if (!is.null(list(...)[["fleInp"]])) stop("Please use the argument dtaInp instead of fleInp.")
    dtaFrm <- inp2DF(dtaInp = dtaInp, usePkg = usePkg, selSet = selSet, ...)

    # check the syntax (COMPUTE-commands or jamovi-syntax, known functions and variables) before anything is calculated
    prsSyn(crrSyn, names(dtaFrm), vldKnd = c("COMPUTE", "jamovi"))

    # run the calculations (one or several commands), the condition is evaluated once (before the first command is executed)
    selRow <- cndSel(dtaFrm, crrCnd)
    for (crrCmp in crrSyn) dtaFrm <- cmpOne(dtaFrm, crrCmp, selRow)

    # rtnDta in globals.R (unified function to either write the data frame or return it)
    rtnDta(dtaFrm = dtaFrm, fleOut = fleOut, psvAnl = psvAnl, dtaInp = dtaInp, ...)
}

# =================================================================================================
# the main workhorse function: cmpOne (compute commands one-by-one)
cmpOne <- function(dtaFrm = NULL, crrCmp = "", selRow = NULL) {
    nRow <- nrow(dtaFrm)
    allVar <- names(dtaFrm)
    if (is.null(selRow)) selRow <- rep(TRUE, nRow)

    # split the command into the target variable and the expression
    cmpCmd <- cmpSpl(crrCmp)
    isSPS  <- cmpCmd$isSPS
    tgtNme <- cmpCmd$tgt
    expStr <- cmpCmd$exp

    # parse the expression, check it, and evaluate it
    fcnEnv <- cmpFcn(nRow)
    prsExp <- cmpPrs(expStr, isSPS, allVar, fcnEnv, crrCmp)
    crrVal <- cmpEvl(prsExp$exp, dtaFrm, fcnEnv, crrCmp)
    if (is.logical(crrVal)) crrVal <- as.numeric(crrVal)
    if (!length(crrVal) %in% c(1L, nRow)) {
        stop(sprintf("The result of the expression has an incorrect length (%d; the data have %d rows):\n \"%s\"\n\n",
                     length(crrVal), nRow, crrCmp))
    }
    crrVal <- rep_len(crrVal, nRow)

    # SPSS variable names are not case-sensitive: use the spelling of an already existing variable
    if (any(tolower(allVar) == tolower(tgtNme))) tgtNme <- allVar[tolower(allVar) == tolower(tgtNme)][1]

    if (all(selRow)) {
        # if the command contains only functions that are available in jamovi, assign the required attributes
        # to mark the variable as "Computed variable"
        if (prsExp$jmv) {
            attr(crrVal, "columnType")     <- "Computed"
            attr(crrVal, "formula")        <- paste(deparse(prsExp$exp, width.cutoff = 500L), collapse = " ")
            attr(crrVal, "formulaMessage") <- ""
        }
        dtaFrm[[tgtNme]] <- crrVal
    } else {
        # conditional calculation: rows that are not selected keep their values (or are missing in new variables);
        # since a formula can't contain the condition, the variable is a normal data column
        oldVal <- if (tgtNme %in% allVar) cnvInp(dtaFrm[[tgtNme]]) else rep(NA, nRow)
        oldVal[selRow] <- crrVal[selRow]
        dtaFrm[[tgtNme]] <- oldVal
    }

    dtaFrm
}

# split a command into the type of syntax, the target variable, and the expression: SPSS-syntax if the command
# starts with COMPUTE (the command and a closing period are removed), otherwise jamovi-syntax; the target is
# separated from the expression by the first "="
cmpSpl <- function(crrCmp = "") {
    cmpStr <- trimws(crrCmp)
    isSPS  <- grepl("^COMPUTE\\b", cmpStr, ignore.case = TRUE)
    if (isSPS) cmpStr <- trimws(sub("\\.$", "", trimws(sub("^COMPUTE", "", cmpStr, ignore.case = TRUE))))
    eqlPos <- regexpr("=", cmpStr, fixed = TRUE)[1]
    tgtNme <- if (eqlPos < 2) "" else trimws(substr(cmpStr, 1, eqlPos - 1))
    expStr <- if (eqlPos < 2) "" else trimws(substr(cmpStr, eqlPos + 1, nchar(cmpStr)))
    if (!nzchar(tgtNme) || !nzchar(expStr)) {
        stop(sprintf("The command is not of the form \"target = expression\":\n \"%s\"\n\n", crrCmp))
    }

    list(isSPS = isSPS, tgt = tgtNme, exp = expStr)
}

# =================================================================================================
# translating the expression: parsing, translating SPSS-operators, resolving variable and function
# names, checking whether the expression can be stored as jamovi-formula

# operators that are permitted in expressions (everything else has to be a known function)
opsVld <- c("+", "-", "*", "/", "^", "(", "!", "&", "|", "==", "!=", "<", ">", "<=", ">=", "%%", "%/%")

# SPSS (and some jamovi-) function names that are translated to the name of a jamovi-function or to the name of a
# function implemented here; to: the new name, pre: arguments added in front, keep: max. number of arguments to keep
fcnAls <- list(LG10  = list(to = "LOG10"), SD = list(to = "STDEV"), VARIANCE = list(to = "VAR"), SCALE = list(to = "Z"),
               LAG = list(to = "OFFSET"), NTRIM = list(to = "RTRIM"), STRING = list(to = "TEXT", keep = 1),
               NUMBER = list(to = "VALUE", keep = 1), INDEX = list(to = "CHAR.INDEX"), RINDEX = list(to = "CHAR.RINDEX"),
               LENGTH = list(to = "CHAR.LENGTH"), LPAD  = list(to = "CHAR.LPAD"), RPAD = list(to = "CHAR.RPAD"),
               SUBSTR = list(to = "CHAR.SUBSTR"), RV.BETA = list(to = "BETA"), RV.GAMMA = list(to = "GAMMA"),
               RV.NORMAL = list(to = "NORM"), RV.UNIFORM = list(to = "UNIF"), NORMAL = list(to = "NORM", pre = list(0)),
               UNIFORM = list(to = "UNIF", pre = list(0)))

# functions that, in SPSS, ignore missing values (and get the argument ignore_missing = 1 added if SPSS-syntax is used)
fcnIgM <- c("MEAN", "SUM", "STDEV", "VAR", "MIN", "MAX", "MEDIAN", "CFVAR")

# the jamovi-functions (names), and the named arguments that jamovi permits for them
jmvFcn <- function() {
    fcnNme <- c("ABS", "ABSIQR", "ABSZ", "BETA", "BOXCOX", "CEILING", "CONTAINS", "COUNT", "DATE", "DATEVALUE", "EXP",
                "FILTER", "FLOOR", "GAMMA", "HLOOKUP", "IF", "IFMISS", "INT", "IQR", "LN", "LOG10", "MATCH", "MAX",
                "MAXABSIQR", "MAXABSZ", "MEAN", "MIN", "NORM", "NOT", "OFFSET", "RANK", "ROUND", "ROW", "SAMPLE",
                "SCALE", "SPLIT", "SQRT", "STDEV", "SUM", "TEXT", "UNIF", "VALUE", "VAR", "VMAD", "VMADR", "VMAX",
                "VMEAN", "VMED", "VMIN", "VMODE", "VN", "VROWS", "VSE", "VSTDEV", "VSUM", "VVAR", "Z")

    fcnLst <- rep(list(character(0)), length(fcnNme))
    names(fcnLst) <- fcnNme
    fcnLst[c("MEAN", "SUM")]                                                          <- list(c("ignore_missing", "min_valid"))
    fcnLst[c("STDEV", "VAR")]                                                         <- list("ignore_missing")
    fcnLst[c("ABSZ", "MAXABSZ", "Z", "VMAX", "VMEAN", "VMED", "VMIN", "VMODE", "VN", "VROWS", "VSE", "VSTDEV", "VSUM", "VVAR")] <- list("group_by")
    fcnLst[["SAMPLE"]] <- "otherwise"
    fcnLst[["SPLIT"]]  <- c("sep", "piece")

    fcnLst
}

# split a string into parts within and outside quotes, apply a function to the parts outside quotes, and re-assemble
qtdMap <- function(inpStr = "", fcnMap = identity) {
    ptnQtd <- "\"[^\"]*\"|'[^']*'"
    qtdStr <- regmatches(inpStr, gregexpr(ptnQtd, inpStr))[[1]]
    othStr <- regmatches(inpStr, gregexpr(ptnQtd, inpStr), invert = TRUE)[[1]]
    outStr <- ""
    for (i in seq_along(othStr)) {
        outStr <- paste0(outStr, fcnMap(othStr[i]), if (i <= length(qtdStr)) qtdStr[i] else "")
    }

    outStr
}

# expand variable lists (a TO c) into a comma-separated list of variable names
expTO <- function(crrStr = "", allVar = c()) {
    ptnVar <- "[A-Za-z_@][A-Za-z0-9_.@]*"
    mtcTO  <- gregexpr(paste0(ptnVar, "\\s+TO\\s+", ptnVar), crrStr, ignore.case = TRUE, perl = TRUE)
    if (mtcTO[[1]][1] == -1) return(crrStr)
    expLst <- vapply(regmatches(crrStr, mtcTO)[[1]], function(x) {
        vrsTO <- trimws(strsplit(gsub("\\s+[Tt][Oo]\\s+", "\001", x), "\001", fixed = TRUE)[[1]])
        vrsPs <- match(tolower(vrsTO), tolower(allVar))
        if (anyNA(vrsPs) || vrsPs[1] > vrsPs[2]) {
            stop(sprintf("The variable list \"%s\" is invalid (a variable is not contained in the data, or they are in the wrong order).", x))
        }
        paste(allVar[seq(vrsPs[1], vrsPs[2])], collapse = ", ")
    }, character(1), USE.NAMES = FALSE)
    regmatches(crrStr, mtcTO) <- list(expLst)

    crrStr
}

# translate the SPSS-operators into R-operators (only applied to the parts of the expression outside of quotes)
cmpPcs <- function(crrStr = "", isSPS = FALSE, allVar = c()) {
    if (!isSPS) return(crrStr)
    crrStr <- gsub("\\$SYSMIS",  "NA",    crrStr, ignore.case = TRUE)
    crrStr <- gsub("\\$CASENUM", "ROW()", crrStr, ignore.case = TRUE)
    crrStr <- expTO(crrStr, allVar)
    crrStr <- gsub("<>", "!=", gsub("~=", "!=", crrStr, fixed = TRUE), fixed = TRUE)
    crrStr <- gsub("~",  "!",  crrStr, fixed = TRUE)
    for (opr in list(c("AND", "&"), c("OR", "|"), c("NOT", "!"), c("EQ", "=="), c("NE", "!="),
                     c("LT", "<"), c("LE", "<="), c("GT", ">"), c("GE", ">="))) {
        crrStr <- gsub(paste0("\\b", opr[1], "\\b"), opr[2], crrStr, ignore.case = TRUE, perl = TRUE)
    }
    # a single "=" is a comparison in SPSS, but the named arguments of functions are left alone
    crrStr <- gsub("\\b(ignore_missing|min_valid|group_by|sep|piece|otherwise)\\s*=(?!=)", "\\1 \001", crrStr, perl = TRUE)
    crrStr <- gsub("(?<![<>!=])=(?!=)", "==", crrStr, perl = TRUE)
    crrStr <- gsub("\001", "=", crrStr, fixed = TRUE)

    crrStr
}

# parse the expression and translate it into an expression that only contains known functions / variables
# (the result is a list with the expression and a flag whether it can be stored as jamovi-formula)
cmpPrs <- function(crrStr = "", isSPS = FALSE, allVar = c(), fcnEnv = NULL, crrCmp = "") {
    prsStr <- qtdMap(crrStr, function(x) cmpPcs(x, isSPS, allVar))
    prsExp <- tryCatch(parse(text = prsStr, keep.source = FALSE),
                       error = function(e) {
                           stop(sprintf("The expression could not be parsed:\n \"%s\"\n%s\n\n", crrCmp, conditionMessage(e)),
                                call. = FALSE)
                       })
    if (length(prsExp) != 1) stop(sprintf("The expression must consist of exactly one term:\n \"%s\"\n\n", crrCmp))
    fcnInf <- new.env()
    fcnInf$jmv <- TRUE
    nrmExp <- cmpNrm(prsExp[[1]], isSPS, allVar, fcnEnv, fcnInf, crrCmp)

    list(exp = nrmExp, jmv = fcnInf$jmv)
}

cmpNrm <- function(crrExp = NULL, isSPS = FALSE, allVar = c(), fcnEnv = NULL, fcnInf = NULL, crrCmp = "") {
    if (is.call(crrExp)) {
        if (!is.symbol(crrExp[[1]])) stop(sprintf("Only named functions can be called in expressions:\n \"%s\"\n\n", crrCmp))
        fcnNme <- as.character(crrExp[[1]])
        crrArg <- lapply(as.list(crrExp)[-1], cmpNrm, isSPS = isSPS, allVar = allVar, fcnEnv = fcnEnv, fcnInf = fcnInf, crrCmp = crrCmp)
        # operators are kept (but their arguments have been checked)
        if (fcnNme %in% opsVld) return(as.call(c(list(crrExp[[1]]), crrArg)))

        # functions: translate names (e.g., MEAN.3 -> MEAN, LG10 -> LOG10), arguments, and check that the function exists
        fcnUpp <- toupper(fcnNme)
        mnVld  <- NULL
        if (grepl("^(MEAN|SUM|SD|VARIANCE|VAR|MIN|MAX|MEDIAN|CFVAR)\\.[0-9]+$", fcnUpp)) {
            mnVld  <- as.integer(sub("^.*\\.", "", fcnUpp))
            fcnUpp <- sub("\\.[0-9]+$", "", fcnUpp)
        }
        # SPSS: VALUE(variable) returns the value of the variable (ignoring user-defined missing values)
        if (isSPS && fcnUpp == "VALUE") return(crrArg[[1]])
        if (!is.null(fcnAls[[fcnUpp]])) {
            fcnDfn <- fcnAls[[fcnUpp]]
            fcnUpp <- fcnDfn$to
            if (!is.null(fcnDfn$keep) && length(crrArg) > fcnDfn$keep) crrArg <- crrArg[seq_len(fcnDfn$keep)]
            if (!is.null(fcnDfn$pre)) crrArg <- c(fcnDfn$pre, crrArg)
        }
        if (!is.null(mnVld)) crrArg <- c(crrArg, list(min_valid = mnVld))
        if (isSPS && fcnUpp %in% fcnIgM && !("ignore_missing" %in% names(crrArg))) crrArg <- c(crrArg, list(ignore_missing = 1))
        if (!exists(fcnUpp, envir = fcnEnv, inherits = FALSE)) {
            stop(sprintf("The function \"%s\" is unknown or not implemented:\n \"%s\"\n\n", fcnNme, crrCmp))
        }
        # the expression can only be stored as jamovi-formula if the function and the named arguments exist in jamovi
        jmvLst <- jmvFcn()
        argNme <- names(crrArg)[nzchar(names(crrArg))]
        if (!(fcnUpp %in% names(jmvLst)) || !all(argNme %in% jmvLst[[fcnUpp]])) fcnInf$jmv <- FALSE

        as.call(c(list(as.symbol(fcnUpp)), crrArg))
    } else if (is.symbol(crrExp)) {
        # variables: allow for different upper- / lowercase spelling
        varNme <- as.character(crrExp)
        if (varNme %in% allVar) {
            crrExp
        } else if (any(tolower(allVar) == tolower(varNme))) {
            as.symbol(allVar[tolower(allVar) == tolower(varNme)][1])
        } else {
            stop(sprintf("Variable \"%s\" is not contained in the data, formula can't be calculated:\n \"%s\"\n\n", varNme, crrCmp))
        }
    } else {
        crrExp
    }
}

# convert a data column for calculations: factors become numeric (if all levels are numbers) or character,
# and all attributes (e.g., jamovi-attributes) are removed
cnvInp <- function(crrCol = NULL) {
    if (is.factor(crrCol)) {
        crrLvl <- levels(crrCol)
        if (length(crrLvl) > 0 && !anyNA(suppressWarnings(as.numeric(crrLvl)))) {
            crrCol <- as.numeric(crrLvl)[as.integer(crrCol)]
        } else {
            crrCol <- as.character(crrCol)
        }
    }
    attributes(crrCol) <- NULL

    crrCol
}

# evaluate the (checked) expression; the variables of the data frame are visible, and the functions are looked up
# in the environment containing the implemented functions (fcnEnv)
cmpEvl <- function(crrExp = NULL, dtaFrm = NULL, fcnEnv = NULL, crrCmp = "") {
    datEnv <- list2env(lapply(dtaFrm, cnvInp), parent = fcnEnv)
    crrRes <- tryCatch(eval(crrExp, datEnv),
                       error = function(e) {
                           stop(sprintf("The expression could not be evaluated:\n \"%s\"\n%s\n\n", crrCmp, conditionMessage(e)),
                                call. = FALSE)
                       })
    if (is.factor(crrRes)) crrRes <- as.character(crrRes)
    attributes(crrRes) <- NULL

    crrRes
}

# =================================================================================================
# the functions that can be used in expressions: an environment is generated (with the number of
# rows of the data as parameter, since it is needed for generating random numbers and row numbers)
cmpFcn <- function(nRow = 1L) {
    fcnEnv <- new.env(parent = baseenv())

    # ---------------------------------------------------------------------------------------------
    # helper functions
    # row-wise statistics: FUN is applied to the values of the variables (vlsLst) in each row; if ignMis is TRUE
    # (or minVld > 0) missing values are removed before, and the result is missing if there are less than
    # minVld (or: 1) valid values
    rowFcn <- function(FUN, vlsLst, ignMis = 0, minVld = 0) {
        vlsMtx <- do.call(cbind, vlsLst)
        ignMis <- isTRUE(as.logical(ignMis)) || minVld > 0
        vldCnt <- rowSums(!is.na(vlsMtx))
        crrRes <- vapply(seq_len(nrow(vlsMtx)), function(i) {
            x <- vlsMtx[i, ]
            if (ignMis) x <- x[!is.na(x)]
            suppressWarnings(as.numeric(FUN(x)))
        }, numeric(1))
        crrRes[vldCnt < max(minVld, ifelse(ignMis, 1, 0))] <- NA

        crrRes
    }
    # column-wise statistics (with optional grouping variable): the function is applied to the valid values
    vFn <- function(FUN) {
        function(v) {
            v <- v[!is.na(v)]
            if (length(v) == 0) NaN else FUN(v)
        }
    }
    noGrp <- function(g) is.null(g) || (length(g) == 1 && !is.na(g) && g == 0)
    grpFcn <- function(x, grp, FUN) {
        if (noGrp(grp)) return(rep(FUN(x), length(x)))
        grp <- as.character(grp)
        crrRes <- x
        crrRes[] <- NA
        for (crrGrp in unique(grp[!is.na(grp)])) {
            selGrp <- which(grp == crrGrp)
            crrRes[selGrp] <- FUN(x[selGrp])
        }

        crrRes
    }
    mdeVal <- function(v) {
        unqVal <- unique(v)
        unqVal[which.max(tabulate(match(v, unqVal)))]
    }
    zFcn <- function(x, group_by = 0) {
        (x - grpFcn(x, group_by, vFn(mean))) / grpFcn(x, group_by, vFn(stats::sd))
    }
    iqrFcn <- function(x) {
        qntVal <- stats::quantile(x, c(0.25, 0.75), na.rm = TRUE, names = FALSE)
        crrRes <- rep(0, length(x))
        selLow <- !is.na(x) & x <= qntVal[1]
        selHgh <- !is.na(x) & x >= qntVal[2]
        crrRes[selLow] <- (x[selLow] - qntVal[1]) / diff(qntVal)
        crrRes[selHgh] <- (x[selHgh] - qntVal[2]) / diff(qntVal)
        crrRes[is.na(x)] <- NA

        crrRes
    }
    # remove a character from the left / right of a string
    trmFcn <- function(x, chr = " ", lft = TRUE) {
        vapply(as.character(x), function(s) {
            if (is.na(s)) return(NA_character_)
            if (lft) {
                while (nzchar(s) && substr(s, 1, 1) == chr) s <- substring(s, 2)
            } else {
                while (nzchar(s) && substring(s, nchar(s)) == chr) s <- substr(s, 1, nchar(s) - 1)
            }
            s
        }, character(1), USE.NAMES = FALSE)
    }
    # position of the first / last occurrence of ndl in hay (0 if it doesn't occur)
    posFcn <- function(hay, ndl, lst = FALSE) {
        hay <- rep_len(as.character(hay), nRow)
        ndl <- rep_len(as.character(ndl), nRow)
        vapply(seq_len(nRow), function(i) {
            if (is.na(hay[i]) || is.na(ndl[i])) return(NA_integer_)
            if (!nzchar(ndl[i])) return(0L)
            strPos <- seq_len(max(nchar(hay[i]) - nchar(ndl[i]) + 1, 0))
            hitPos <- strPos[substring(hay[i], strPos, strPos + nchar(ndl[i]) - 1) == ndl[i]]
            if (length(hitPos) == 0) 0L else as.integer(ifelse(lst, max(hitPos), min(hitPos)))
        }, integer(1))
    }
    # generates a function that draws nRow random numbers
    mkRnd <- function(FUN) function(...) FUN(nRow, ...)

    # ---------------------------------------------------------------------------------------------
    # convert jamovi- / SPSS-functions into R-functions
    fcnLst <- list(
        # arithmetic and mathematical functions
        ABS      = function(x) abs(x),
        CEILING  = function(x) ceiling(x),
        FLOOR    = function(x) floor(x),
        EXP      = function(x) exp(x),
        INT      = function(x) trunc(x),
        TRUNC    = function(x, ...) trunc(x),
        LN       = function(x) {
            x[!is.na(x) & x == 0] <- NaN
            suppressWarnings(log(x))
        },
        LOG10    = function(x) suppressWarnings(log10(x)),
        SQRT     = function(x) suppressWarnings(sqrt(x)),
        LNGAMMA  = function(x) suppressWarnings(lgamma(x)),
        ROUND    = function(x, digits = 0) round(x, digits),
        RND      = function(x, mult = 1, fuzzbits = 0) sign(x) * floor(abs(x) / mult + 0.5) * mult,
        MOD      = function(x, y) x - y * trunc(x / y),
        SIN      = function(x) sin(x),
        COS      = function(x) cos(x),
        ARSIN    = function(x) suppressWarnings(asin(x)),
        ARTAN    = function(x) atan(x),
        BOXCOX   = function(x, lambda = 0) if (lambda[1] == 0) suppressWarnings(log(x)) else (x ^ lambda[1] - 1) / lambda[1],
        # logical functions, handling of missing values
        IF       = function(expr, yes, no) ifelse(rep_len(as.logical(expr), nRow), yes, no),
        IFMISS   = function(x, yes, no) ifelse(rep_len(is.na(x), nRow), yes, no),
        NOT      = function(x) !as.logical(x),
        ANY      = function(x, ...) {
            crrRes <- rep(FALSE, length(x))
            for (v in list(...)) crrRes <- crrRes | (!is.na(x) & !is.na(v) & x == v)
            crrRes[is.na(x)] <- NA
            as.numeric(crrRes)
        },
        RANGE    = function(x, ...) {
            bndLst <- list(...)
            if (length(bndLst) == 0 || length(bndLst) %% 2 != 0) stop("RANGE requires pairs of lower and upper bounds.")
            crrRes <- rep(FALSE, length(x))
            for (i in seq_len(length(bndLst) %/% 2)) {
                crrRes <- crrRes | (!is.na(x) & x >= bndLst[[2 * i - 1]] & x <= bndLst[[2 * i]])
            }
            crrRes[is.na(x)] <- NA
            as.numeric(crrRes)
        },
        MISSING  = function(x) as.numeric(is.na(x)),
        SYSMIS   = function(x) as.numeric(is.na(x)),
        NMISS    = function(...) as.numeric(rowSums(is.na(cbind(...)))),
        NVALID   = function(...) as.numeric(rowSums(!is.na(cbind(...)))),
        # row-wise statistics
        MEAN     = function(..., ignore_missing = 0, min_valid = 0) rowFcn(mean,          list(...), ignore_missing, min_valid),
        SUM      = function(..., ignore_missing = 0, min_valid = 0) rowFcn(sum,           list(...), ignore_missing, min_valid),
        MIN      = function(..., ignore_missing = 0, min_valid = 0) rowFcn(min,           list(...), ignore_missing, min_valid),
        MAX      = function(..., ignore_missing = 0, min_valid = 0) rowFcn(max,           list(...), ignore_missing, min_valid),
        MEDIAN   = function(..., ignore_missing = 0, min_valid = 0) rowFcn(stats::median, list(...), ignore_missing, min_valid),
        STDEV    = function(..., ignore_missing = 0, min_valid = 0) rowFcn(stats::sd,     list(...), ignore_missing, min_valid),
        VAR      = function(..., ignore_missing = 0, min_valid = 0) rowFcn(stats::var,    list(...), ignore_missing, min_valid),
        CFVAR    = function(..., ignore_missing = 0, min_valid = 0) rowFcn(function(x) stats::sd(x) / mean(x), list(...), ignore_missing, min_valid),
        # column-wise statistics (optionally per group)
        VMAX     = function(x, group_by = 0) grpFcn(x, group_by, vFn(max)),
        VMEAN    = function(x, group_by = 0) grpFcn(x, group_by, vFn(mean)),
        VMED     = function(x, group_by = 0) grpFcn(x, group_by, vFn(stats::median)),
        VMIN     = function(x, group_by = 0) grpFcn(x, group_by, vFn(min)),
        VMODE    = function(x, group_by = 0) grpFcn(x, group_by, vFn(mdeVal)),
        VN       = function(x, group_by = 0) grpFcn(x, group_by, function(v) sum(!is.na(v))),
        VROWS    = function(x, group_by = 0) grpFcn(x, group_by, length),
        VSE      = function(x, group_by = 0) grpFcn(x, group_by, vFn(function(v) stats::sd(v) / sqrt(length(v)))),
        VSTDEV   = function(x, group_by = 0) grpFcn(x, group_by, vFn(stats::sd)),
        VSUM     = function(x, group_by = 0) grpFcn(x, group_by, vFn(sum)),
        VVAR     = function(x, group_by = 0) grpFcn(x, group_by, vFn(stats::var)),
        Z        = function(x, group_by = 0) zFcn(x, group_by),
        ABSZ     = function(x, group_by = 0) abs(zFcn(x, group_by)),
        MAXABSZ  = function(..., group_by = 0) rowFcn(max, lapply(list(...), function(v) abs(zFcn(v, group_by))), 1, 1),
        IQR      = function(x) iqrFcn(x),
        ABSIQR   = function(x) abs(iqrFcn(x)),
        MAXABSIQR = function(...) rowFcn(max, lapply(list(...), function(v) abs(iqrFcn(v))), 1, 1),
        RANK     = function(x) rank(x, na.last = "keep", ties.method = "average"),
        # shifting values, row numbers, sampling, look-up
        OFFSET   = function(x, n = 1) {
            n   <- as.integer(n[1])
            idx <- seq_along(x) - n
            x[ifelse(idx >= 1 & idx <= length(x), idx, NA_integer_)]
        },
        ROW      = function() seq_len(nRow),
        SAMPLE   = function(x, n, otherwise = NA) {
            x      <- rep_len(x, nRow)
            crrRes <- x
            crrRes[] <- otherwise
            selSmp <- sample.int(nRow, min(n[1], nRow))
            crrRes[selSmp] <- x[selSmp]
            crrRes
        },
        FILTER   = function(x, expr) {
            x <- rep_len(x, nRow)
            x[!(rep_len(as.logical(expr), nRow) %in% TRUE)] <- NA
            x
        },
        MATCH    = function(x, ...) {
            vlsLst <- lapply(list(...), rep_len, length.out = nRow)
            x      <- rep_len(x, nRow)
            crrRes <- rep(NA_integer_, nRow)
            # backwards, so that the first match is retained
            for (j in rev(seq_along(vlsLst))) {
                crrHit <- !is.na(x) & !is.na(vlsLst[[j]]) & x == vlsLst[[j]]
                crrRes[crrHit] <- j
            }
            crrRes
        },
        HLOOKUP  = function(index, ...) {
            vlsMtx <- do.call(cbind, lapply(list(...), rep_len, length.out = nRow))
            index  <- rep_len(index, nRow)
            badIdx <- is.na(index) | index < 1 | index > ncol(vlsMtx)
            index[badIdx] <- 1
            crrRes <- vlsMtx[cbind(seq_len(nRow), as.integer(index))]
            crrRes[badIdx] <- NA
            crrRes
        },
        CONTAINS = function(needle, haystack) {
            needle   <- rep_len(needle,   nRow)
            haystack <- rep_len(haystack, nRow)
            if (is.character(needle) || is.character(haystack)) {
                crrRes <- mapply(function(a, b) if (is.na(a) || is.na(b)) NA else grepl(a, b, fixed = TRUE),
                                 as.character(needle), as.character(haystack), USE.NAMES = FALSE)
            } else {
                crrRes <- needle == haystack
            }
            as.integer(crrRes)
        },
        # random numbers
        BETA     = function(alpha, beta)  stats::rbeta(nRow, alpha, beta),
        GAMMA    = function(shape, scale) stats::rgamma(nRow, shape = shape, scale = scale),
        NORM     = function(mean, sd)     stats::rnorm(nRow, mean, sd),
        UNIF     = function(low, high)    stats::runif(nRow, low, high),
        # type conversion, text functions
        TEXT     = function(x) as.character(x),
        VALUE    = function(x) suppressWarnings(as.numeric(x)),
        SPLIT    = function(x, sep = ",", piece = NA) {
            vapply(as.character(x), function(s) {
                if (is.na(s)) return(NA_character_)
                pcs <- strsplit(s, sep, fixed = TRUE)[[1]]
                if (is.na(piece)) {
                    paste(pcs, collapse = " ")
                } else if (piece >= 1 && piece <= length(pcs)) {
                    pcs[piece]
                } else {
                    NA_character_
                }
            }, character(1), USE.NAMES = FALSE)
        },
        CONCAT   = function(...) {
            do.call(paste0, lapply(list(...), function(v) {
                v <- as.character(v)
                v[is.na(v)] <- ""
                v
            }))
        },
        LOWER    = function(x) tolower(as.character(x)),
        UPCASE   = function(x) toupper(as.character(x)),
        LTRIM    = function(x, chr = " ") trmFcn(x, chr, TRUE),
        RTRIM    = function(x, chr = " ") trmFcn(x, chr, FALSE),
        CHAR.LENGTH = function(x) nchar(as.character(x)),
        CHAR.SUBSTR = function(x, pos, len = NULL) {
            x <- as.character(x)
            if (is.null(len)) substring(x, pos) else substr(x, pos, pos + len - 1)
        },
        CHAR.LPAD = function(x, len, chr = " ") {
            x <- as.character(x)
            paste0(strrep(chr, pmax(len - nchar(x), 0)), x)
        },
        CHAR.RPAD = function(x, len, chr = " ") {
            x <- as.character(x)
            paste0(x, strrep(chr, pmax(len - nchar(x), 0)))
        },
        CHAR.INDEX  = function(haystack, needle, divisor = NULL) {
            if (!is.null(divisor)) stop("The third argument (divisor) of CHAR.INDEX / INDEX is not implemented.")
            posFcn(haystack, needle, FALSE)
        },
        CHAR.RINDEX = function(haystack, needle, divisor = NULL) {
            if (!is.null(divisor)) stop("The third argument (divisor) of CHAR.RINDEX / RINDEX is not implemented.")
            posFcn(haystack, needle, TRUE)
        },
        REPLACE  = function(x, old, new, count = NULL) {
            if (!is.null(count)) stop("The fourth argument (count) of REPLACE is not implemented.")
            x   <- rep_len(as.character(x),   nRow)
            old <- rep_len(as.character(old), nRow)
            new <- rep_len(as.character(new), nRow)
            vapply(seq_len(nRow), function(i) {
                if (anyNA(c(x[i], old[i], new[i]))) NA_character_
                else if (!nzchar(old[i]))           x[i]
                else                                gsub(old[i], new[i], x[i], fixed = TRUE)
            }, character(1))
        },
        STRUNC   = function(x, len) sub(" +$", "", substr(as.character(x), 1, len)),
        # distribution functions (SPSS) that are not related to a particular distribution
        CDFNORM  = function(x) stats::pnorm(x),
        PROBIT   = function(p) stats::qnorm(p),
        SIG.CHISQ = function(q, df)        stats::pchisq(q, df, lower.tail = FALSE),
        SIG.F     = function(q, df1, df2)  stats::pf(q, df1, df2, lower.tail = FALSE)
    )
    for (fcnNme in names(fcnLst)) assign(fcnNme, fcnLst[[fcnNme]], envir = fcnEnv)

    # ---------------------------------------------------------------------------------------------
    # SPSS distribution functions: CDF.xxx (cumulative distribution function, "p"), PDF.xxx (probability density
    # function, "d"), IDF.xxx (inverse distribution function, "q"), and RV.xxx (random numbers, "r"). The
    # parameters of the distributions are according to the SPSS-documentation (e.g., scale instead of rate)
    dstLst <- list(
        BERNOULLI = list(p = function(q, pr) stats::pbinom(q, 1, pr),
                         d = function(q, pr) stats::dbinom(q, 1, pr),
                         r = function(n, pr) stats::rbinom(n, 1, pr)),
        BETA      = list(p = stats::pbeta,    d = stats::dbeta,    q = stats::qbeta,    r = stats::rbeta),
        BINOM     = list(p = stats::pbinom,   d = stats::dbinom,                        r = stats::rbinom),
        CAUCHY    = list(p = stats::pcauchy,  d = stats::dcauchy,  q = stats::qcauchy,  r = stats::rcauchy),
        CHISQ     = list(p = stats::pchisq,   d = stats::dchisq,   q = stats::qchisq,   r = stats::rchisq),
        EXP       = list(p = function(q, a) stats::pexp(q, 1 / a),
                         d = function(q, a) stats::dexp(q, 1 / a),
                         q = function(p, a) stats::qexp(p, 1 / a),
                         r = function(n, a) stats::rexp(n, 1 / a)),
        F         = list(p = stats::pf,       d = stats::df,       q = stats::qf,       r = stats::rf),
        GAMMA     = list(p = function(q, a, b) stats::pgamma(q, shape = a, scale = b),
                         d = function(q, a, b) stats::dgamma(q, shape = a, scale = b),
                         q = function(p, a, b) stats::qgamma(p, shape = a, scale = b),
                         r = function(n, a, b) stats::rgamma(n, shape = a, scale = b)),
        GEOM      = list(p = function(q, pr) stats::pgeom(q - 1, pr),
                         d = function(q, pr) stats::dgeom(q - 1, pr),
                         r = function(n, pr) stats::rgeom(n, pr) + 1),
        HYPER     = list(p = function(q, tot, smp, hits) stats::phyper(q, hits, tot - hits, smp),
                         d = function(q, tot, smp, hits) stats::dhyper(q, hits, tot - hits, smp),
                         r = function(n, tot, smp, hits) stats::rhyper(n, hits, tot - hits, smp)),
        LNORMAL   = list(p = stats::plnorm,   d = stats::dlnorm,   q = stats::qlnorm,   r = stats::rlnorm),
        LOGISTIC  = list(p = stats::plogis,   d = stats::dlogis,   q = stats::qlogis,   r = stats::rlogis),
        NORMAL    = list(p = stats::pnorm,    d = stats::dnorm,    q = stats::qnorm,    r = stats::rnorm),
        POISSON   = list(p = stats::ppois,    d = stats::dpois,                         r = stats::rpois),
        SRANGE    = list(p = function(q, k, df) stats::ptukey(q, nmeans = k, df = df),
                         q = function(p, k, df) stats::qtukey(p, nmeans = k, df = df)),
        T         = list(p = stats::pt,       d = stats::dt,       q = stats::qt,       r = stats::rt),
        UNIFORM   = list(p = stats::punif,    d = stats::dunif,    q = stats::qunif,    r = stats::runif),
        WEIBULL   = list(p = stats::pweibull, d = stats::dweibull, q = stats::qweibull, r = stats::rweibull)
    )
    fcnPfx <- c(p = "CDF", d = "PDF", q = "IDF", r = "RV")
    for (dstNme in names(dstLst)) {
        for (fcnTyp in names(fcnPfx)) {
            if (is.null(dstLst[[dstNme]][[fcnTyp]])) next
            assign(paste0(fcnPfx[[fcnTyp]], ".", dstNme),
                   if (fcnTyp == "r") mkRnd(dstLst[[dstNme]][[fcnTyp]]) else dstLst[[dstNme]][[fcnTyp]], envir = fcnEnv)
        }
    }

    fcnEnv
}
