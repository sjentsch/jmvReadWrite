#' Add value labels (using SPSS-syntax) in .omv-files for the statistical spreadsheet 'jamovi'
#' (<https://www.jamovi.org>)
#'
#' @inheritParams aggregate_omv dtaInp fleOut usePkg selSet
#' @param crrSyn Character (vector) with one or more VALUE LABELS- or ADD VALUE LABELS-commands (see Details)
#' @param psvAnl Whether analyses that are contained in the input file shall be transferred to the output file (TRUE /
#'               FALSE; default: FALSE)
#' @param ...    Additional arguments passed on to methods; see Details below
#'
#' @return a data frame (only returned if `fleOut` is empty) where the labelled variable(s) are factors
#'
#' @details
#' * `crrSyn` contains commands in the syntax of the SPSS-commands `VALUE LABELS` and `ADD VALUE LABELS`:
#'   `VALUE LABELS varlist value 'label' value 'label' ... [/ varlist value 'label' ...].` (the closing period is
#'   optional). Several variables can be labelled using the same values and labels (variables can be abbreviated using
#'   `TO`), and several variable lists (each with its own values and labels) can be separated by `/`. Labels are
#'   enclosed in quotation marks (a quotation mark within a label is doubled). Variable names are not case-sensitive.
#' * `VALUE LABELS` replaces the existing labels of the variable, `ADD VALUE LABELS` retains them and adds the
#'   new labels (or replaces the labels of the values that are given).
#' * The labelled variable becomes a factor: its levels are the labels, and its values (the codes) are stored in the
#'   attribute `values` (as for integer variables with labels that are read from jamovi-files, i.e., it is
#'   the data type "Integer" in jamovi and the codes are written to the file). Values without a label obtain the
#'   value as label. Levels are sorted by the values. As jamovi only labels integers, the values must be integers.
#'   Labelled values that do not occur in the data are retained; the attribute `jmv-retain-unused` (jamovi:
#'   "Retain unused levels in analyses") is then set. Values in the data that are not given in the command keep
#'   their value as label.
#' * Text (string) variables become factors whose levels are the labels (data type "Text" in jamovi; no attribute
#'   `values`). If a factor already has labels (e.g., it was read from a SPSS-file) but its codes are not known
#'   (no attribute `values`, and the levels are not numbers), the values in the command are compared with the
#'   levels (text), and the levels are renamed.
#' * If a command can't be applied to a variable (e.g., the values are not integers, or the type of the variable is
#'   not supported), a warning is issued and the variable remains unchanged. Commands that can't be parsed, or that
#'   contain variables that are not contained in the data, lead to an error (before anything is changed).
#' * The ellipsis-parameter (`...`) can be used to submit arguments / parameters to the functions that are used for
#'   reading the data. By clicking on the respective function under "See also", you can get a more detailed overview
#'   over which parameters each of those functions take.
#'
#' @seealso
#' `value_labels_omv` internally uses the following functions for reading and writing data files in different formats:
#' [jmvReadWrite::read_omv()] and [jmvReadWrite::write_omv()] for jamovi-files, [utils::read.table()] for CSV / TSV
#' files, [load()] for reading .RData-files, [readRDS()] for .rds-files, [haven::read_sav()] or [foreign::read.spss()]
#' for SPSS-files, [haven::read_dta()] or [foreign::read.dta()] for Stata-files, [haven::read_sas()] for
#' SAS-data-files, and [haven::read_xpt()] or [foreign::read.xport()] for SAS-transport-files.
#'
#' @examples
#' # label the lowest and the highest rating of the variable "Image"; the other values obtain their value as label
#' dtaFrm <- jmvReadWrite::value_labels_omv(dtaInp = jmvReadWrite::AlbumSales,
#'                                          crrSyn = "VALUE LABELS Image 1 'unattractive' 10 'attractive'.")
#' levels(dtaFrm$Image)
#' attr(dtaFrm$Image, "values")
#' # add a label to a variable that already has labels
#' dtaFrm <- jmvReadWrite::value_labels_omv(dtaInp = dtaFrm, crrSyn = "ADD VALUE LABELS Image 5 'average'.")
#' levels(dtaFrm$Image)
#'
#' @export value_labels_omv
#'
value_labels_omv <- function(dtaInp = NULL, fleOut = "", crrSyn = NULL, psvAnl = FALSE, usePkg = c("foreign", "haven"),
                             selSet = "", ...) {

    if (!is.character(crrSyn) || length(crrSyn) == 0 || !all(nzchar(trimws(crrSyn)))) {
        stop(paste("Calling value_labels_omv requires giving at least one VALUE LABELS- or ADD VALUE LABELS-command",
                   "(as character; crrSyn)."))
    }

    # check and import input data set (either as data frame or from a file)
    if (!is.null(list(...)[["fleInp"]])) stop("Please use the argument dtaInp instead of fleInp.")
    dtaFrm <- inp2DF(dtaInp = dtaInp, usePkg = usePkg, selSet = selSet, ...)

    # check the syntax (kind of command, correct specifications, existing variables) before anything is labelled
    stmVec <- stmSpl(crrSyn)
    stmVec <- stmVec[!grepl("^(EXECUTE|COMMENT)\\b", stmVec, ignore.case = TRUE)]
    if (length(stmVec) == 0) stop("The syntax (crrSyn) doesn't contain a VALUE LABELS- or ADD VALUE LABELS-command.")
    stmLst <- lapply(stmVec, vlsPrs, allVar = names(dtaFrm))

    # assign the labels
    for (crrStm in stmLst) dtaFrm <- vlsApl(dtaFrm, crrStm)

    # rtnDta in globals.R (unified function to either write the data frame or return it)
    rtnDta(dtaFrm = dtaFrm, fleOut = fleOut, psvAnl = psvAnl, dtaInp = dtaInp, ...)
}

# =================================================================================================
# VALUE LABELS and ADD VALUE LABELS: the labelled column becomes a factor, the labels are its levels, and the codes (the
# values in the SPSS-data) are stored in the attribute "values" (as for integer columns that are read by read_omv; if
# the dataType is "Integer", jamovi stores the codes in the file and the labels in xdata.json). Values without a label
# obtain their own number as label (as in jamovi). Labelled values that don't occur in the data are retained (and the
# attribute "jmv-retain-unused" is set, see read_omv). Text variables (string variables in SPSS) become factors without
# "values" (dataType "Text"). VALUE LABELS replaces the existing labels, ADD VALUE LABELS adds to them (and replaces the
# labels of the same values).
#
# vlsPrs: one command (is it ADD VALUE LABELS, the blocks with the variables, values, and labels); vlsBlk: one block
# (variable list and pairs of values and labels); vlsVar: the variables of a block; vlsApl: assigns the labels of one
# command; setVlL: assigns the labels to one column

# parses one command; returns a list with add (ADD VALUE LABELS), cmd (the command), and blk (the blocks, separated by
# "/"; each with the variables [var], values [vlu], whether they were quoted [qtd], and labels [lbl])
vlsPrs <- function(crrStm = "", allVar = character(0)) {
    addLbl <- grepl("^ADD\\s+VALUE\\s+LABELS\\b", crrStm, ignore.case = TRUE)
    if (!addLbl && !grepl("^VALUE\\s+LABELS\\b", crrStm, ignore.case = TRUE)) {
        stop(sprintf("Only VALUE LABELS and ADD VALUE LABELS are permitted here, but the command is:\n \"%s\"\n\n",
                     crrStm))
    }
    blkTxt <- scnTop(sub("^(ADD\\s+)?VALUE\\s+LABELS\\s*", "", crrStm, ignore.case = TRUE), "/")
    blkTxt <- blkTxt[nzchar(blkTxt)]
    if (length(blkTxt) == 0) {
        stop(sprintf("The command doesn't contain variables, values and labels:\n \"%s\"\n\n", crrStm))
    }
    blkLst <- lapply(blkTxt, vlsBlk, crrStm = crrStm)
    for (i in seq_along(blkLst)) blkLst[[i]]$var <- vlsVar(blkLst[[i]]$var, allVar, crrStm)

    list(add = addLbl, cmd = crrStm, blk = blkLst)
}

# splits a block (variables, followed by pairs of values and labels): the variables are returned as text (var) and
# are checked by vlsVar
vlsBlk <- function(blkTxt = "", crrStm = "") {
    ptnTkn <- "'(?:[^']|'')*'|\"(?:[^\"]|\"\")*\"|[^[:space:]'\"]+"
    ptnNmb <- "^[+-]?([0-9]+\\.?[0-9]*|\\.[0-9]+)$"
    tknLst <- regmatches(blkTxt, gregexpr(ptnTkn, blkTxt, perl = TRUE))[[1]]
    isQtd  <- grepl("^['\"]", tknLst)
    isVlu  <- grepl(ptnNmb, tknLst) | isQtd
    if (!any(isVlu) || which(isVlu)[1] == 1) {
        stop(sprintf("Each variable list requires one or more values with labels (value 'label'):\n \"%s\"\n\n",
                     crrStm))
    }
    fstVlu <- which(isVlu)[1]
    vluLbl <- tknLst[fstVlu:length(tknLst)]
    qtdLbl <- isQtd[fstVlu:length(tknLst)]
    # the variables have to be followed by pairs of values and labels (the labels have to be strings)
    if (length(vluLbl) %% 2 != 0 || !all(qtdLbl[c(FALSE, TRUE)])) {
        stop(sprintf("The values have to be followed by their labels (as strings in quotation marks):\n \"%s\"\n\n",
                     crrStm))
    }

    list(var = paste(tknLst[seq_len(fstVlu - 1)], collapse = " "), vlu = unqStr(vluLbl[c(TRUE, FALSE)]),
         qtd = qtdLbl[c(TRUE, FALSE)], lbl = unqStr(vluLbl[c(FALSE, TRUE)]))
}

# the variables of a block (variable names are not case-sensitive; "a TO c" is expanded)
vlsVar <- function(vrsTxt = "", allVar = character(0), crrStm = "") {
    vrsVec <- strsplit(trimws(expTO(vrsTxt, allVar)), "[[:space:],]+")[[1]]
    vrsVec <- vrsVec[nzchar(vrsVec)]
    vrsPos <- match(tolower(vrsVec), tolower(allVar))
    if (anyNA(vrsPos)) {
        stop(sprintf("Variable(s) \"%s\" not contained in the data, labelling is not possible:\n \"%s\"\n\n",
                     paste(vrsVec[is.na(vrsPos)], collapse = "\", \""), crrStm))
    }

    allVar[vrsPos]
}

# assigns the labels of one (parsed) command; labels that can't be applied to a column lead to a warning
vlsApl <- function(dtaFrm = NULL, vlsStm = NULL) {
    for (crrBlk in vlsStm$blk) {
        for (crrVar in crrBlk$var) {
            crrRes <- setVlL(dtaFrm[[crrVar]], crrBlk$vlu, crrBlk$lbl, vlsStm$add)
            if (is.null(crrRes$col)) {
                warning(sprintf("The labels for variable \"%s\" were not applied (%s):\n \"%s\"\n",
                                crrVar, crrRes$msg, vlsStm$cmd), call. = FALSE)
            } else {
                dtaFrm[[crrVar]] <- crrRes$col
            }
        }
    }

    dtaFrm
}

# the text of quoted strings (SPSS: a quotation mark within a string is doubled); other strings are not changed
unqStr <- function(inpStr = character(0)) {
    vapply(inpStr, function(x) {
        qtdChr <- substr(x, 1, 1)
        if (qtdChr %in% c("'", "\"")) x <- gsub(strrep(qtdChr, 2), qtdChr, substr(x, 2, nchar(x) - 1), fixed = TRUE)
        x
    }, character(1), USE.NAMES = FALSE)
}

# the number as it is written in the data (without scientific notation)
fmtNmb <- function(inpNmb = numeric(0)) {
    vapply(inpNmb, function(x) format(x, scientific = FALSE, trim = TRUE), character(1), USE.NAMES = FALSE)
}

# labels have to be unique (they are the levels of the factor): if not, the code is added
uniLbl <- function(crrLbl = character(0), crrCod = character(0)) {
    dupLbl <- duplicated(crrLbl) | duplicated(crrLbl, fromLast = TRUE)
    crrLbl[dupLbl] <- paste0(crrLbl[dupLbl], " (", crrCod[dupLbl], ")")

    crrLbl
}

# a factor from the codes (with the labels as levels), the attributes of the original column are retained
nwFctV <- function(datCod = NULL, codLst = NULL, lblLst = NULL, crrAtt = list(), isTxt = FALSE) {
    # labelled values that don't occur in the data are retained in jamovi (Rj: "jmv-retain-unused")
    rtnUnu <- !all(codLst %in% datCod)
    outCol <- factor(match(datCod, codLst), levels = seq_along(codLst), labels = lblLst,
                     ordered = identical(crrAtt[["class"]][1], "ordered"))
    for (crrNme in setdiff(names(crrAtt), c("levels", "class", "values", "names", "dim", "dimnames"))) {
        attr(outCol, crrNme) <- crrAtt[[crrNme]]
    }
    if (!isTxt) attr(outCol, "values") <- as.integer(codLst)
    if (rtnUnu) attr(outCol, "jmv-retain-unused") <- TRUE
    # the attributes that depend on the type of the column are adapted (if they exist)
    if (!is.null(attr(outCol, "type")))     attr(outCol, "type")     <- "integer"
    if (!is.null(attr(outCol, "dataType"))) attr(outCol, "dataType") <- ifelse(isTxt, "Text", "Integer")
    if (!is.null(attr(outCol, "measureType")) && !(attr(outCol, "measureType") %in% c("Nominal", "Ordinal"))) {
        attr(outCol, "measureType") <- "Nominal"
    }

    outCol
}

# applies the labels (values: vluNew, labels: lblNew) to one column. Returns a list with the new column (col) and a
# message (msg) that is not empty if the labels could not be applied (the column is then NULL)
setVlL <- function(crrCol = NULL, vluNew = character(0), lblNew = character(0), addLbl = FALSE) {
    crrAtt <- attributes(crrCol)
    nmbNew <- suppressWarnings(as.numeric(vluNew))
    if (is.logical(crrCol)) crrCol <- as.integer(crrCol)
    isTxt  <- is.character(crrCol)
    oldLbl <- NULL
    if (is.factor(crrCol)) {
        crrVlu <- crrAtt[["values"]]
        if (length(crrVlu) != nlevels(crrCol) && nlevels(crrCol) > 0 && intFnC(crrCol)) {
            crrVlu <- as.integer(levels(crrCol))
        }
        if (length(crrVlu) == nlevels(crrCol) && nlevels(crrCol) > 0) {
            datCod <- crrVlu[as.integer(crrCol)]
            codLst <- crrVlu
            oldLbl <- levels(crrCol)
        } else if (any(trimws(vluNew) %in% levels(crrCol))) {
            # factor with text as levels: the levels are the values of the (string) variable
            isTxt  <- TRUE
            crrCol <- as.character(crrCol)
        } else {
            return(list(col = NULL, msg = "the codes of the levels of the (already labelled) variable are not known"))
        }
    }
    if (isTxt) {
        # a column that was a factor keeps its levels, the values of a string column are trimmed
        datCod <- if (is.null(crrAtt[["levels"]])) trimws(crrCol) else crrCol
        codLst <- if (is.null(crrAtt[["levels"]])) {
            sort(unique(c(datCod[!is.na(datCod)], trimws(vluNew))))
        } else {
            crrAtt[["levels"]]
        }
        if (length(codLst) == 0) return(list(col = NULL, msg = "the variable does not contain any value"))
        newLbl <- codLst
        mtcVlu <- match(trimws(vluNew), codLst)
        newLbl[mtcVlu[!is.na(mtcVlu)]] <- lblNew[!is.na(mtcVlu)]
        newLbl <- uniLbl(newLbl, codLst)

        return(list(col = nwFctV(datCod, codLst, newLbl, crrAtt, isTxt = TRUE), msg = ""))
    }
    if (!is.numeric(crrCol) && is.null(oldLbl)) {
        return(list(col = NULL, msg = "the type of the variable is not supported"))
    }
    if (is.null(oldLbl)) {
        datCod <- crrCol
        codLst <- sort(unique(crrCol[!is.na(crrCol)]))
    }
    if (any(is.na(nmbNew))) return(list(col = NULL, msg = "the values to be labelled are not numbers"))
    if (any(codLst %% 1 != 0) || any(nmbNew %% 1 != 0)) {
        return(list(col = NULL, msg = "jamovi can only label integer values"))
    }
    if (length(codLst) == 0) return(list(col = NULL, msg = "the variable does not contain any value"))
    # labelled values are retained even if they don't occur in the data; the labels: ADD VALUE LABELS retains the
    # existing labels (and levels), VALUE LABELS replaces them (existing levels that are not labelled and don't occur
    # in the data are removed)
    allCod <- sort(unique(c(codLst, nmbNew)))
    newLbl <- fmtNmb(allCod)
    if (addLbl && !is.null(oldLbl)) newLbl[match(codLst, allCod)] <- oldLbl
    newLbl[match(nmbNew, allCod)] <- lblNew
    if (!addLbl) {
        kepCod <- allCod %in% c(datCod, nmbNew)
        allCod <- allCod[kepCod]
        newLbl <- newLbl[kepCod]
    }
    newLbl <- uniLbl(newLbl, fmtNmb(allCod))

    list(col = nwFctV(datCod, allCod, newLbl, crrAtt), msg = "")
}
