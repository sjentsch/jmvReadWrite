# binds the protcol buffer variables jamovi.coms.AnalysisResponse, jamovi.coms.AnalysisOptions,
# jamovi.coms.AnalysisOption, jamovi.coms.ResultsElement, and jamovi.coms.ResultsGroup locally
# to the function, otherwise devtools::check() - required before submitting to CRAN - throws an
# error
if (getRversion() >= "2.15.1") {
    utils::globalVariables(c("jamovi.coms.AnalysisResponse", "jamovi.coms.AnalysisOptions",
                             "jamovi.coms.AnalysisOption", "jamovi.coms.ResultsElement",
                             "jamovi.coms.ResultsGroup"))
}

# =================================================================================================
# functions for checking parameters (file and directory existence, correct file extension, correct
# dimensions and existence of data frames) and normalizing the file name

#            jamovi        CSV    TSV    Rdata           RDS    SPSS           Stata  SAS
vldExt <- c("omv", "omt", "csv", "tsv", "rdata", "rda", "rds", "sav", "zsav", "dta", "sas7bdat", "sd2", "sd7", "xpt", "stx", "stc")

# =================================================================================================
# the next lines store the currently supported versions (stored in meta / MANIFEST.MF)
# and the string that precedes the version number
lstMnf <- list(mnfVer = c("Manifest-Version",        "1.0"),
               datVer = c("Data-Archive-Version",    "1.0.2"),
               jmvVer = c("jamovi-Archive-Version",  "11.0"),
               crtStr =   "Created-By")

# the next lines are dealing with storing the global and the data column attributes (that go into
# metadata.json inside the .omv-file; the currently defined defaults are in accordance with
# jamovi-Archive-Version: 11.0 (from jamovi 1.8)
mtaGlb <- list(rowCount = NA, columnCount = NA, removedRows = list(), addedRows = list(), fields = list(), transforms = list(), weights = NULL)
mtaFld <- list(name = "", id = NA, columnType = "Data", dataType = "Integer", measureType = "Nominal", formula = "", formulaMessage = "",
               parentId = 0, width = 100, type = "number", outputAnalysisId = NA, outputOptionName = "", outputName = "",
               outputDesiredColumnName = "", outputAssignedColumnName = "", importName = "", description = "", transform = 0,
               edits = list(), missingValues = list(), trimLevels = TRUE, filterNo = NA, active = FALSE)
grpMta <- paste0("^", paste(c(names(mtaGlb), names(mtaFld)), collapse = "$|^"), "$")

# =================================================================================================
# definition of the possible calculations
aggStr <- c("N",  "Mss",   "Mn",   "Mdn",    "Mde",  "Sum",  "SD",  "Var",      "Rng",   "Min",  "Max",  "IQR")
aggDsc <- c("N",  "Miss.", "Mean", "Median", "Mode", "Sum",  "SD",  "Variance", "Range", "Min.", "Max.", "IQR")

# =================================================================================================
# REMEMBER: requires the full file name, NOT the directory
chkDir <- function(fleNme = "", wrtPrm = TRUE) {
    if (! utils::file_test("-d", dirname(fleNme))) {
        stop(sprintf("Directory (%s) doesn\'t exist.", dirname(fleNme)))
    }
    if (file.access(dirname(fleNme), mode = 2) != 0) {
        stop(sprintf("The directory (%s) exists, but you don\'t have writing permissions in that directory.", dirname(fleNme)))
    }

    TRUE
}

chkDtF <- function(dtaFrm = NULL, minSze = c(0, 1)) {
    if (length(minSze) != 2) minSze <- rep(minSze[1], 2)
    if (is.null(dtaFrm) || !is.data.frame(dtaFrm) || length(dim(dtaFrm)) != 2) {
        stop("Input data are either not a data frame or have incorrect (only one or more than two) dimensions.")
    } else if (any(dim(dtaFrm) < minSze)) {
        stop(sprintf("The %s dimension of the input data frame has not the required size (%d < %d).",
                     ifelse(which(dim(dtaFrm) < minSze)[1] == 1, "first", "second"),
                     dim(dtaFrm)[dim(dtaFrm) < minSze][1], minSze[dim(dtaFrm) < minSze][1]))
    }

    TRUE
}

chkExt <- function(fleNme = "", extNme = "") {
    if (any(nzchar(tools::file_ext(fleNme))) && !hasExt(fleNme, extNme)) {
        stop(sprintf("File name (%s) contains an unsupported file extension (%s).",
                     basename(fleNme),
                     paste(paste0(".", tools::file_ext(fleNme)[tools::file_ext(fleNme) != extNme]), collapse = ", ")))
    }

    TRUE
}

chkFle <- function(fleNme = "", isZIP = FALSE, fleCnt = "") {
    if (!is.character(fleNme) || !is.logical(isZIP) || !is.character(fleCnt)) {
        stop("chkFle: Unsupported input parameter type.")
    }
    if (!utils::file_test("-f", fleNme)) {
        stop(sprintf("File \"%s\" not found.", fleNme))
    }
    if (isZIP) {
        tmpHdl <- file(fleNme, "rb")
        hdrStr <- readBin(tmpHdl, "character")
        close(tmpHdl)
        # only "PK\003\004" is considered, not "PK\005\006" (empty ZIP) or "PK\007\008" (spanned [over several files])
        if (hdrStr != "PK\003\004\024" && hdrStr != "PK\003\004") {
            stop(sprintf("chkFle: File \"%s\" has not the correct file format (is not a ZIP archive).", basename(fleNme)))
        }
    }
    if (nchar(fleCnt) > 0) {
        if (!any(grepl(fleCnt, zip::zip_list(fleNme)$filename))) {
            stop(sprintf("chkFle: File \"%s\" doesn\'t contain the file \"%s\".", basename(fleNme), fleCnt))
        }
    }

    TRUE
}

chkVar <- function(dtaFrm = NULL, varNme = NULL) {
    if (is.null(varNme) || length(varNme) == 0 || !all(nzchar(varNme))) return(FALSE)
    if (!all(varNme %in% names(dtaFrm))) {
        stop(sprintf("The variable(s) %s are not contained in the current data set.",
                     paste(varNme[! (varNme %in% names(dtaFrm))], collapse = ", ")))
    }

    TRUE
}

hasExt <- function(fleNme = "", extNme = "") {
    any(tolower(tools::file_ext(fleNme)) == tolower(extNme))
}

hasPkg <- function(usePkg = NULL) {
    all(vapply(usePkg, function(X) nzchar(system.file(package = X)), logical(1)))
}

nrmFle <- function(fleNme = "") {
    file.path(normalizePath(dirname(fleNme)), basename(fleNme))
}

fmtFlI <- function(fleInp = NULL, minLng = 1, maxLng = Inf, excExt = "") {
    # normalize the path of the input file and then check whether the file exists and whether it is of a supported file type
    if (length(fleInp) < minLng || length(fleInp) > maxLng) {
        clsRmv()
        stop("The fleInp-argument is supposed to be a character vector with a minimal length ",
             sprintf("of %.0f and a maximal length of %.0f (current length is %.0f).", minLng, maxLng, length(fleInp)),
             rep("\n  If you would like to process several files, call the function individually for each.", length(fleInp) > maxLng))
    }
    fleInp <- unname(vapply(fleInp, nrmFle, character(1)))
    all(vapply(fleInp, chkFle, logical(1)))
    all(vapply(fleInp, chkExt, logical(1), setdiff(vldExt, excExt)))
    fleInp
}

fmtFlO <- function(fleOut = "") {
    if (!nzchar(fleOut) || !hasExt(fleOut, c("omv", "omt"))) {
        clsRmv()
        stop("fleOut needs to be a valid non-empty file name (character), and the file extension for output file needs to be .omv or .omt.")
    }
    nrmFle(fleOut)
}

# close and remove files, and remove the file handles
clsRmv <- function() {
    for (i in getAllConnections()) {
        if (i < 3) next # on all OSes: stdin [0], stdout [1], stderr [2]
        fleHdl <- getConnection(i)
        crrFle <- summary(fleHdl)[["description"]]
        close(fleHdl)
        unlink(crrFle)
        rm(crrFle)
    }

    TRUE
}

# =================================================================================================
# convert columns to another class (e.g., integer to factor) preserving attributes, check whether
# a column contains / can be converted into integers, and convert undefined characters into UTF-8

# The target type "ordered" converts into a factor first (see below) and then into an ordered factor. If the levels are
# numbers (e.g., a character column or a factor with the levels "1", "10", "2"), they are sorted numerically before
# (this differs from SPSS, where the order is given by the values, but is most likely what is intended). For text
# values, the order is the one of the factor levels (alphabetical if the source is not a factor), which is why a warning
# is issued in this case.
cnvCol <- function(crrCol = NULL, tgtTyp = "character") {
    if (methods::is(crrCol, tgtTyp)) return(crrCol)
    wasFct <- is.factor(crrCol)

    # store attributes
    crrAtt <- attributes(crrCol)
    dffAtt <- setdiff(names(crrAtt), c("levels", "class"))
    # pre-processing (convert date, trim spaces and round where necessary)
    if (methods::is(crrCol, "POSIXct")) crrCol <- as.Date(crrCol)
    if (is.character(crrCol)) crrCol <- trimws(crrCol)
    # character columns: values that can't be converted into numbers would become NA (the warning replaces R's own)
    lstNum <- is.character(crrCol) && tgtTyp %in% c("integer", "numeric") && !numFnC(crrCol)
    if (lstNum) warning("Not all values can be converted into numbers: those are set to missing (NA).", call. = FALSE)
    if (is.numeric(crrCol) && tgtTyp ==  "integer") crrCol <- round(crrCol)
    # actual conversion; jamovi stores factors differently depending on whether they have the dataType Integer or Text
    if (is.factor(crrCol) && tgtTyp %in% c("integer", "numeric")) {
        # the attribute "values" contains the codes of the levels (e.g., 1 = "male", 2 = "female")
        if (length(crrAtt[["values"]]) == nlevels(crrCol) && nlevels(crrCol) > 0) {
            crrCol <- methods::as(crrAtt[["values"]][as.integer(crrCol)], tgtTyp)
        } else {
        crrCol <- if (intFnC(crrCol)) methods::as(as.character(crrCol), tgtTyp) else as.integer(crrCol) - 1L
        }
    } else if (tgtTyp %in% c("factor", "ordered")) {
        # tibble: conversion if the source is a column with the type dbl+lbl
        if ("labels" %in% names(crrAtt)) {
            crrCol <- fctVlL(crrCol, unname(crrAtt$labels), names(crrAtt$labels))
            dffAtt <- setdiff(dffAtt, "labels")
        # foreign: conversion if the source is a column that has the attribute "value.labels"
        } else if ("value.labels" %in% names(crrAtt)) {
            crrCol <- fctVlL(crrCol, unname(crrAtt[["value.labels"]]), cnvUTF(names(crrAtt[["value.labels"]])))
            dffAtt <- setdiff(dffAtt, "value.labels")
        # “usual” columns (without specified attributes)
        } else {
            crrCol <- as.factor(crrCol)
        }
        if (tgtTyp == "ordered") {
            # the order of the levels is given by the codes if there are any (attribute "values")
            if (length(attr(crrCol, "values")) != nlevels(crrCol)) {
                if (nlevels(crrCol) > 1 && numFnC(crrCol)) {
                    lvlNum <- as.numeric(levels(crrCol))
                    if (is.unsorted(lvlNum)) {
                        ordAtt <- attributes(crrCol)
                        crrCol <- factor(as.character(crrCol), levels = levels(crrCol)[order(lvlNum)])
                        for (ordNme in setdiff(names(ordAtt), c("levels", "class", "names"))) {
                            attr(crrCol, ordNme) <- ordAtt[[ordNme]]
                        }
                    }
                } else if (!wasFct && nlevels(crrCol) > 1 && !numFnC(crrCol)) {
                    warning("The values are text: they were ordered alphabetically, which may not be the intended order.",
                            call. = FALSE)
                }
            }
            class(crrCol) <- c("ordered", "factor")
        }
    } else {
        crrCol <- if (lstNum) suppressWarnings(methods::as(crrCol, tgtTyp)) else methods::as(crrCol, tgtTyp)
    }
    if (length(dffAtt) > 0) crrCol <- setAtt(attLst = dffAtt, inpObj = crrAtt, outObj = as.data.frame(crrCol))[[1]]

    crrCol
}

# a factor from values (crrVlu), the values that have a label (lblVlu) and their labels (lblNme); the levels are sorted
# by the values. Values that occur in the data but have no label obtain the value as label (as in SPSS and jamovi),
# labelled values that don't occur in the data are retained (and the attribute "jmv-retain-unused" is set). If the
# values are integers, they are stored in the attribute "values" (the codes of the levels, see read_omv).
fctVlL <- function(crrVlu = NULL, lblVlu = NULL, lblNme = character(0)) {
    crrVlu <- as.vector(unclass(crrVlu))
    lblVlu <- as.vector(unclass(lblVlu))
    if (is.character(crrVlu)) {
        crrVlu <- trimws(crrVlu)
        lblVlu <- trimws(lblVlu)
    }
    allVlu <- sort(unique(c(lblVlu, crrVlu[!is.na(crrVlu)])))
    mtcLbl <- match(allVlu, lblVlu)
    allNme <- ifelse(is.na(mtcLbl),
                     vapply(allVlu, function(x) format(x, scientific = FALSE, trim = TRUE), character(1),
                            USE.NAMES = FALSE),
                     lblNme[mtcLbl])
    # the labels are the levels and have to be unique
    dupNme <- duplicated(allNme) | duplicated(allNme, fromLast = TRUE)
    allNme[dupNme] <- paste0(allNme[dupNme], " (", allVlu[dupNme], ")")
    outCol <- factor(match(crrVlu, allVlu), levels = seq_along(allVlu), labels = allNme)
    if (is.numeric(allVlu) && all(allVlu %% 1 == 0)) attr(outCol, "values") <- as.integer(allVlu)
    if (!all(allVlu %in% crrVlu)) attr(outCol, "jmv-retain-unused") <- TRUE

    outCol
}

# determine whether the values of a column can be converted into numbers: numeric and logical columns and factors with
# the attribute "values" (the codes of the levels) can; for character columns and factors without codes, the (trimmed)
# values / levels are checked (missing values and empty strings are ignored since they don't get lost)
numFnC <- function(crrCol = NULL) {
    if (is.numeric(crrCol) || is.logical(crrCol)) return(TRUE)
    if (is.factor(crrCol) && length(attr(crrCol, "values")) == nlevels(crrCol) && nlevels(crrCol) > 0) return(TRUE)
    facLvl <- if (is.factor(crrCol)) levels(crrCol) else unique(trimws(crrCol))
    facLvl <- facLvl[!is.na(facLvl) & nzchar(facLvl)]

    !anyNA(suppressWarnings(as.numeric(facLvl)))
}

# removes the quotation marks around a string (SPSS: a quotation mark within a string is doubled, e.g. 'it''s'); leading
# and trailing spaces are removed; strings that are not quoted are not changed (apart from the spaces)
unqStr <- function(inpStr = character(0)) {
    vapply(trimws(inpStr), function(x) {
        qtdChr <- substr(x, 1, 1)
        if (qtdChr %in% c("'", "\"")) x <- gsub(strrep(qtdChr, 2), qtdChr, substr(x, 2, nchar(x) - 1), fixed = TRUE)
        x
    }, character(1), USE.NAMES = FALSE)
}

intFnC <- function(crrCol = NULL) {
    facLvl <- if (is.factor(crrCol)) levels(crrCol) else unique(trimws(crrCol))

    !anyNA(suppressWarnings(as.integer(facLvl))) && all(as.character(as.integer(facLvl)) == facLvl)
}

cnvUTF <- function(inpStr = NULL) {
    # assign "latin1" to those entries that have special characters (e.g., ä, æ, ß, etc.)
    Encoding(inpStr) == "latin1"
    # return a trimmed version of the input vector that is converted into UTF-8
    trimws(enc2utf8(inpStr))
}


# =================================================================================================
# initializing and handling ProtoBuffers

jmvPtB <- function() {
    # exit with TRUE if the ProtoBuffers are already initialized
    if (exists("jamovi.coms.Status")) return(TRUE)
    # check whether all required packages are present
    synPkg <- c("RProtoBuf", "jmvcore")
    if (!hasPkg(synPkg)) {
        warning(sprintf("For using protocol buffers, the package(s) \"%s\" need(s) to be installed.\n\n",
                        paste(synPkg[!vapply(synPkg, hasPkg, logical(1))], collapse = "\", \"")))
        return(FALSE)
    }
    # check the two possible places for the jamovi.proto file
    flePtB <- system.file("jamovi.proto", package = "jmvcore")
    if (!nzchar(flePtB)) flePtB <- system.file("inst", "jamovi.proto", package = "jmvcore")
    if (!nzchar(flePtB)) {
        warning("For using protocol buffers, the protocol file \"jamovi.proto\" (from the jmvcore-package) is required.\n\n")
        return(FALSE)
    }
    # read protocol file and initialize the protobuffers with it
    if (requireNamespace("RProtoBuf", quietly = TRUE)) {
        # try reading the protobuffer-file (if it can be read / parsed, tryCatch returns TRUE and the syntax can be extracted)
        # the is.null() is a way to enforce one-liners: either command readProtoFiles and message returns NULL and hence, either
        # TRUE (first line - is.null = TRUE) or FALSE (second line - !is.null = FALSE) are returned
        tryCatch(expr  = is.null(RProtoBuf::readProtoFiles(flePtB)),
                 error = function(e) !is.null(message("Error when loading protocol definition, syntax can\'t be extracted:\n", e)))
    } else {
        warning("The package RProtoBuf can not be initialized, try re-installing it.\n\n")
        FALSE
    }
}

var2PB <- function(inpVar = NULL) {
    # ensure that the jamovi protocol buffers are initiailized
    jmvPtB()
    # the protocol buffers in jamovi actually only support lists as data
    # structures, hence the as.list() conversions for converting vectors

    # NULL (o) ================================================================
    if        (is.null(inpVar)) {
        tmpPB   <- RProtoBuf::new(jamovi.coms.AnalysisOption)
        tmpPB$o <- 2
        tmpPB
    # BOOLEAN (o) =============================================================
    } else if (is.logical(inpVar)) {
        if (length(inpVar) == 1) {
            tmpPB   <- RProtoBuf::new(jamovi.coms.AnalysisOption)
            tmpPB$o <- as.integer(inpVar)
            tmpPB
        } else {
            var2PB(as.list(inpVar))
        }
    # INTEGER (i) =============================================================
    } else if (is.numeric(inpVar) &&  all(inpVar - floor(inpVar) == 0)) {
        if (length(inpVar) == 1) {
            RProtoBuf::new(jamovi.coms.AnalysisOption, i = inpVar)
        } else {
            var2PB(as.list(inpVar))
        }
    # DECIMAL (d) =============================================================
    } else if (is.numeric(inpVar)) {
        if (length(inpVar) == 1) {
            tmpPB   <- RProtoBuf::new(jamovi.coms.AnalysisOption)
            tmpPB$d <- inpVar
            tmpPB
        } else {
            var2PB(as.list(inpVar))
        }
    # STRING (s) ==============================================================
    } else if (is.character(inpVar)) {
        if (length(inpVar) == 1) {
            RProtoBuf::new(jamovi.coms.AnalysisOption, s = inpVar)
        } else {
            var2PB(as.list(inpVar))
        }
    # CONTAINER (c) ===========================================================
    } else if (is.list(inpVar)) {
        resLst <- list()
        for (i in seq_along(inpVar)) {
            resLst[[i]] <- var2PB(inpVar[[i]])
        }
        tmpPB <- RProtoBuf::new(jamovi.coms.AnalysisOptions, options = resLst)
        if (!is.null(names(inpVar))) {
            tmpPB$hasNames <- TRUE
            tmpPB$names    <- names(inpVar)
        }
        RProtoBuf::new(jamovi.coms.AnalysisOption, c = tmpPB)
    # otherwise, throw error ==================================================
    } else {
        clsRmv()
        stop("Element not implemented for conversion to protocol buffer.")
    }
}


# =================================================================================================
# get function arguments and adjust them / select those valid for the current function call

adjArg <- function(fcnNme = NULL, dflArg = list(), varArg = list(), fxdArg = NULL) {
    chgArg <- setdiff(intersect(fcnArg(fcnNme), names(varArg)), fxdArg)
    c(dflArg[setdiff(names(dflArg), chgArg)], varArg[chgArg])
}

fcnArg <- function(fcnNme = NULL) {
    if        (is.character(fcnNme) && length(fcnNme) == 1) {
        eval(parse(text = paste0("formalArgs(", fcnNme, ")")))
    } else if (is.character(fcnNme) && length(fcnNme) == 2) {
        eval(parse(text = paste0("formalArgs(getS3method(\"", fcnNme[1], "\", \"", fcnNme[2], "\"))")))
    } else {
        clsRmv()
        stop("The argument to fcnArg must be a character (vector) with 1 or 2 elements.")
    }
}


# =================================================================================================
# functions for handling setting and storing metadata-information / attributes

bckAtt <- function(dtaFrm = NULL, bckCol = FALSE) {
    attLst <- list(dtaFrm = list(), dtaCol = list())
    if (is.null(dtaFrm)) return(attLst)
    if (is.data.frame(dtaFrm)) dtaFrm <- list(dtaFrm)
    for (i in seq_along(dtaFrm)) {
        attLst[["dtaCol"]] <- c(attLst[["dtaCol"]], lapply(dtaFrm[[i]][, setdiff(names(dtaFrm[[i]]), names(attLst[["dtaCol"]]))], attributes))
    }
    attLst[["dtaFrm"]] <- attributes(dtaFrm[[1]])

    attLst
}

setAtt <- function(attLst = NULL, inpObj = NULL, outObj = NULL) {
    if (!is.character(attLst)) stop("setAtt: The parameter attLst is supposed to be a character vector.")
    if (!is.list(inpObj))      stop("setAtt: The parameter inpObj is supposed to be either a list or a data frame.")
    if (!is.list(outObj))      stop("setAtt: The parameter outObj is supposed to be either a list or a data frame.")

    for (attNme in attLst) {
        # ensure that we have one data frame and one list; the problem is that data frames
        # frames are both lists and data frames, and therefore an error is thrown if BOTH
        # input and output objects are lists but not data frames
        if (identical(sort(c(class(inpObj), class(outObj))), c("data.frame", "list"))) {
            # if the output object is the mtaDta-variable, the input object must be the data frame
            # which contains the attribute in attNme (chkAtt), that are then stored in the mtaDta-
            # variable; the attribute might be empty (chkAtt == FALSE), and then the default is kept
            if        (is.data.frame(inpObj)) {
                if        (dim(inpObj)[2] >  1 &&  chkAtt(inpObj,      attNme)) {
                    outObj[[attNme]] <- attr(inpObj,      attNme)
                } else if (dim(inpObj)[2] == 1 &&  chkAtt(inpObj[[1]], attNme)) {
                    outObj[[attNme]] <- attr(inpObj[[1]], attNme)
                }
#               eval(parse(text = paste0("")))
            # if the input object is the mtaDta-variable (which is a list), then the attribute is set
            # in the output object unless the attribute already exists in the ouput object (!chkAtt -
            # it shouldn't be overwritten)
            } else if (is.data.frame(outObj)) {
                if        (dim(outObj)[2] >  1 && !chkAtt(outObj,      attNme)) {
                    attr(outObj,      attNme) <- inpObj[[attNme]]
                } else if (dim(outObj)[2] == 1 && !chkAtt(outObj[[1]], attNme)) {
                    attr(outObj[[1]], attNme) <- inpObj[[attNme]]
                }
#               eval(parse(text = paste0("attr(outObj", ifelse(dim(outObj)[2] == 1, "[[1]]", ""), ", attNme) <- inpObj[[attNme]]")))
            }
        # the case which is critical is if both input and output objects are lists (then the first
        # part of the if-conditions above - is.list - wouldn't work)
        } else {
            errDsc <- paste0("\nOne input object (inpObj or outObj) must be a list, the other must be a data frame.\n\n",
                             "attNme: ", attNme, "\n",
                             "attLst: ", paste(attLst, collapse = ", "), "\n\n",
                             "inpObj:\n", utils::capture.output(utils::str(inpObj)), "\n\n",
                             "outObj:\n", utils::capture.output(utils::str(outObj)), "\n\n")
            stop("Error when storing or accessing meta-data information. Please send the file causing the error to ",
                 "sebastian.jentschke@uib.no\n", errDsc)
        }
    }

    outObj
}

# rmvAtt is used in the unit tests, and in several places in jTransform
rmvAtt <- function(attObj = NULL, att2Rm = NULL) {
    if (is.null(att2Rm))
        att2Rm <- setdiff(names(attributes(attObj)),
                          c("class", "comment", "dim", "jmv-id", "jmv-desc", "jmv-retain-unused", "levels", "names", "row.names",
                            "values"))
    for (crrAtt in att2Rm) {
        attr(attObj, crrAtt) <- NULL
    }

    attObj
}

nllAtt <- function(attObj = NULL, att2Rs = NULL) {
    for (crrAtt in att2Rs) {
        if (crrAtt %in% names(attributes(attObj))) attr(attObj, crrAtt) <- methods::as(NULL, class(attr(attObj, crrAtt)))
    }

    attObj
}

rstAtt <- function(dtaFrm = NULL, attLst = NULL) {
    for (crrAtt in setdiff(names(attLst[["dtaFrm"]]), c("names", "row.names", "class", "fltLst"))) attr(dtaFrm, crrAtt) <- attLst[["dtaFrm"]][[crrAtt]]
    for (crrNme in names(dtaFrm)) {
        if (!is.null(attLst[["dtaCol"]][[crrNme]])) {
            dtaFrm[crrNme] <- setAtt(setdiff(names(attLst[["dtaCol"]][[crrNme]]), names(attributes(dtaFrm[crrNme]))), attLst[["dtaCol"]][[crrNme]], dtaFrm[crrNme])
        }
    }

    dtaFrm
}

chkAtt <- function(attObj = NULL, attNme = "", attVal = NULL) {
   ((attNme %in% names(attributes(attObj))) && length(attr(attObj, attNme)) > 0 &&
    (is.null(attVal) || grepl(attVal, attr(attObj, attNme))))
}

chkFld <- function(fldObj = NULL, fldNme = "", fldVal = NULL) {
   ((fldNme %in% names(fldObj)) && length(fldObj[[fldNme]]) > 0 && (is.null(fldVal) || grepl(fldVal, fldObj[[fldNme]])))
}

# =================================================================================================

# Definitions: SPSS commands (copied from the left panel in https://www.ibm.com/docs/en/spss-statistics/cd?topic=reference-universals,
# replace "-" with "\n", restore "T-TEST" manually, find commands with a ":" and delete them, sort the commands, and
# replace "\n" with "", "", manually added "ELSE", "ELSE IF" and "END IF"as well as the command terminator "." after
# "CACHE", "ELSE", all "END ..."-commands, "EXECUTE", "NEW FILE", "PRESERVE", "RESTORE")
cmdSPS <- c("2SLS", "ACF", "ADD DOCUMENT", "ADD FILES", "ADD VALUE LABELS", "ADP", "AGGREGATE", "AIM", "ALSCAL",
            "ALTER TYPE", "ANACOR", "ANOVA", "APPLY DICTIONARY", "AREG", "ARIMA", "AUTORECODE", "BAYES ANOVA",
            "BAYES CORRELATION", "BAYES INDEPENDENT", "BAYES LOGLINEAR", "BAYES ONESAMPLE", "BAYES REGRESSION",
            "BAYES RELATED", "BAYES REPEATED", "BEGIN DATA", "BEGIN EXPR", "BEGIN GPL", "BEGIN PROGRAM", "BLDATMAN",
            "BOOTSTRAP", "BREAK", "CACHE.", "CASEPLOT", "CASESTOVARS", "CATPCA", "CATREG", "CCF", "CD",
            "CHISQUARE INDEPENDENCE", "CLEAR TIME PROGRAM", "CLEAR TRANSFORMATIONS", "CLUSTER", "CODEBOOK", "COMMENT",
            "COMPARE DATASETS", "COMPUTE", "CONJOINT", "CORRELATIONS", "CORRESPONDENCE", "COUNT", "COXREG", "CREATE",
            "CROSSTABS", "CSCOXREG", "CSDESCRIPTIVES", "CSGLM", "CSLOGISTIC", "CSORDINAL", "CSPLAN", "CSSELECT",
            "CSTABULATE", "CTABLES", "CURVEFIT", "DATAFILE ATTRIBUTE", "DATA LIST", "DATASET ACTIVATE", "DATASET CLOSE",
            "DATASET COPY", "DATASET DECLARE", "DATASET DISPLAY", "DATASET NAME", "DATE", "DEFINE", "DELETE VARIABLES",
            "DESCRIPTIVES", "DETECTANOMALY", "DISCRIMINANT", "DISPLAY", "DISTANCE CORRELATION", "DMCLUSTER",
            "DMLOGISTIC", "DMROC", "DMTABLES", "DMTREE", "DOCUMENT", "DO IF", "DO REPEAT", "DROP DOCUMENTS", "ECHO",
            "ELSE.", "ELSE IF", "END CASE.", "END DATA.", "!ENDDEFINE.", "END EXPR.", "END FILE.", "END FILE TYPE.",
            "END GPL.", "END IF.", "END INPUT PROGRAM.", "END LOOP.", "END MATRIX.", "END PROGRAM.", "END REPEAT.",
            "ERASE", "EXAMINE", "EXECUTE.", "EXPORT", "EXSMOOTH", "EXTENSION", "FACTOR", "FILE HANDLE", "FILE LABEL",
            "FILE TYPE", "FILTER", "FINISH", "FIT", "FLEISS MULTIRATER KAPPA", "FLIP", "FORMATS", "FREQUENCIES",
            "GENLIN", "GENLINMIXED", "GENLOG", "GENOSTAT", "GET", "GET CAPTURE", "GET DATA", "GET SAS", "GET STATA",
            "GET TRANSLATE", "GETCOGNOS", "GETTM1", "GGRAPH", "GLM", "GRAPH", "HILOGLINEAR", "HOMALS", "HOST", "IF",
            "IGRAPH", "IMPORT", "INCLUDE", "INFO", "INPUT PROGRAM", "INSERT", "INSERT EXEC", "INSERT HIDDEN",
            "KEYED DATA LIST", "KM", "KNN", "KRR", "LEAVE", "LINEAR", "LINEAR_ELASTIC_NET", "LINEAR_LASSO",
            "LINEAR_RIDGE", "LIST", "LOGISTIC REGRESSION", "LOGLINEAR", "LOOP", "MANOVA", "MATCH FILES", "MATRIX",
            "MATRIX DATA", "MCONVERT", "MEANS", "MEDIATION ANALYSIS", "META BINARY", "META ES BINARY",
            "META CONTINUOUS", "META ES CONTINUOUS", "META REGRESSION", "MISSING VALUES", "MIXED", "MLP",
            "MODEL CLOSE", "MODEL HANDLE", "MODEL LIST", "MODEL NAME", "MRSETS", "MULTIPLE CORRESPONDENCE",
            "MULTIPLE IMPUTATION", "MULT RESPONSE", "MVA", "NAIVEBAYES", "NEW FILE.", "NLR", "N OF CASES", "NOMREG",
            "NONPAR CORR", "NPAR TESTS", "NPTESTS", "NUMERIC", "OLAP CUBES", "OMS", "OMSEND", "OMSINFO", "OMSLOG",
            "ONEWAY", "OPTIMAL BINNING", "ORTHOPLAN", "OUTPUT ACTIVATE", "OUTPUT CLOSE", "OUTPUT CREATE",
            "OUTPUT DISPLAY", "OUTPUT EXPORT", "OUTPUT MODIFY", "OUTPUT NAME", "OUTPUT NEW", "OUTPUT OPEN",
            "OUTPUT SAVE", "OVERALS", "PACF", "PARTIAL CORR", "PERMISSIONS", "PLANCARDS", "PLS", "PLUM", "POINT",
            "POWER MEANS INDEPENDENT", "POWER MEANS ONESAMPLE", "POWER MEANS RELATED", "POWER ONEWAY ANOVA",
            "POWER PARTIALCORR", "POWER PEARSON ONESAMPLE", "POWER PROPORTIONS INDEPENDENT",
            "POWER PROPORTIONS ONESAMPLE", "POWER PROPORTIONS RELATED", "POWER SPEARMAN ONESAMPLE",
            "POWER UNIVARIATE LINEAR", "PPLOT", "PREDICT", "PREFSCAL", "PRESERVE", "PRINCALS", "PRINT", "PRINT EJECT",
            "PRINT FORMATS", "PRINT SPACE", "PROBIT", "PROCEDURE OUTPUT", "PROPORTIONS", "PROXIMITIES", "PROXMAP",
            "PROXSCAL", "QUANTILE REGRESSION", "QUICK CLUSTER", "RANK", "RATIO STATISTICS", "RBF", "READ MODEL",
            "RECODE", "RECORD TYPE", "REFORMAT", "REGRESSION", "RELATIONSHIP MAP", "RELIABILITY", "RENAME VARIABLES",
            "REPEATING DATA", "REPORT", "REPOSITORY ATTRIBUTES", "REPOSITORY CONNECT", "REPOSITORY COPY", "REREAD",
            "RESPONSE RATE", "RESTORE.", "RMV", "ROC", "ROC ANALYSIS", "SAMPLE", "SAVE", "SAVE CODEPAGE", "SAVE MODEL",
            "SAVE TRANSLATE", "SAVETM1", "SCRIPT", "SEASON", "SELECT IF", "SELECTPRED", "SET", "SHIFT VALUES", "SHOW",
            "SIMPLAN", "SIMPREP BEGIN", "SIMPREP END", "SIMRUN", "SORT CASES", "SORT VARIABLES",
            "SPATIAL ASSOCIATION RULES", "SPATIAL MAPSPEC", "SPATIAL TEMPORAL PREDICTION", "SPCHART", "SPECTRA",
            "SPLIT FILE", "STAR JOIN", "STRING", "SUBTITLE", "SUMMARIZE", "SURVIVAL", "SURVREG AFT",
            "SURVREG RECURRENT", "SYSFILE INFO", "TABLES", "TCM ANALYSIS", "TCM APPLY", "TCM MODEL", "TDISPLAY",
            "TEMPORARY", "TIME PROGRAM", "TITLE", "TMS BEGIN", "TMS END", "TMS IMPORT", "TMS MERGE", "TREE", "TSAPPLY",
            "TSET", "TSHOW", "TSMODEL", "TSPLOT", "T-TEST", "TWOSTEP CLUSTER", "UNIANOVA", "UPDATE", "USE",
            "VALIDATEDATA", "VALUE LABELS", "VARCOMP", "VAR MODEL", "VARIABLE ALIGNMENT", "VARIABLE ATTRIBUTE",
            "VARIABLE LABELS", "VARIABLE LEVEL", "VARIABLE ROLE", "VARIABLE WIDTH", "VARSTOCASES", "VECTOR", "VERIFY",
            "WEIGHT", "WEIGHTED KAPPA", "WLS", "WORKBOOK EXPORT", "WORKBOOK MODIFY", "WORKBOOK SAVE", "WRITE",
            "WRITE FORMATS", "XGRAPH", "XSAVE")

# only the following commands / analyses are covered (included) in the conversion ...
cmdAnl <- c("ANOVA", "CORRELATIONS", "CROSSTABS", "CTABLES", "DESCRIPTIVES", "EXAMINE", "FACTOR", "FREQUENCIES", "GLM",
            "GRAPH", "LOGISTIC REGRESSION", "LOGLINEAR", "MANOVA", "MEANS", "NONPAR CORR", "NPAR TESTS", "NPTESTS",
            "ONEWAY", "PARTIAL CORR", "REGRESSION", "RELIABILITY", "SUMMARIZE", "T-TEST", "UNIANOVA")
# the following commands are used to modify the data set (the difference is that for the commands under "cmdAnl" extracting the variables is necessary) ...
cmdMod <- c("ADD VALUE LABELS", "ALTER TYPE", "COMMENT", "COMPUTE", "DELETE VARIABLES", "FILTER", "NUMERIC", "RANK",
            "RECODE", "RENAME VARIABLES", "SAMPLE", "SORT CASES", "SORT VARIABLES", "STRING", "USE", "VALUE LABELS",
            "VARIABLE LABELS", "VARIABLE LEVEL")
# and the following commands are used to load or save data sets
cmdDta <- c("SAVE OUTFILE", "GET FILE", "GET DATA", "NEW FILE.")

# grep: match complete commands - assumes that the command is followed by one or more white spaces (or no whitespace if it ends in ".")
grcSPS <- gsub("\\.\\\\s+", "\\\\.", paste0(paste0(paste0("^", cmdSPS), collapse = "\\s+|"), "\\s+"))
grpAnl <- gsub("\\.\\\\s+", "\\\\.", paste0(paste0(paste0("^", cmdAnl), collapse = "\\s+|"), "\\s+"))
grpMod <- gsub("\\.\\\\s+", "\\\\.", paste0(paste0(paste0("^", cmdMod), collapse = "\\s+|"), "\\s+"))
grpDta <- gsub("\\.\\\\s+", "\\\\.", paste0(paste0(paste0("^", cmdMod), collapse = "\\s+|"), "\\s+"))
# grep: match abbreviated commands (SPSS permits that commands only contain of the first three characters [or more if the first 3 can"t be resolved without ambiguity])
# adding a "\\s+" (one or more whitespaces) is for convenience, for the other matching condition (end of string), "\\s+" is replaced with "$" (see lneCmd = ...)
graSPS <- ""
for (cmdCnt in seq_along(cmdSPS)) {
    if (! grepl(" ", cmdSPS[cmdCnt], fixed = TRUE)) {
        cmdLng <- 3
        while (length(grep(paste0("^", substr(cmdSPS[cmdCnt], 1, cmdLng)), cmdSPS)) > 1 && cmdLng < nchar(cmdSPS[cmdCnt])) {
            cmdLng <- cmdLng + 1
        }
        graSPS <- paste0(graSPS, "^", gsub("\\.$", "", substr(cmdSPS[[cmdCnt]], 1, cmdLng)),
                         ifelse(nchar(gsub("\\.$", "", cmdSPS[[cmdCnt]])) > cmdLng, "[A-Z]*", ""))
    } else {
        splSPS <- strsplit(cmdSPS[[cmdCnt]], " ", fixed = TRUE)[[1]]
        for (splCnt in seq_along(splSPS)) {
            graSPS <- paste0(graSPS, ifelse(splCnt > 1, " ", "^"), gsub("\\.$", "", substr(splSPS[splCnt], 1, 3)), ifelse(nchar(gsub("\\.$", "", splSPS[splCnt])) > 3, "[A-Z]*", ""))
        }
    }
    graSPS <- paste0(graSPS, ifelse(grepl("\\.$", cmdSPS[[cmdCnt]]), "\\.", "\\s+"), ifelse(cmdCnt < length(cmdSPS), "|", ""))
}

# =================================================================================================
# function handling to have either a data frame or a character (pointing to a file) as input
inp2DF <- function(dtaInp = NULL, minDF = 1, maxDF = 1, rmvEmp = FALSE, usePkg = c("foreign", "haven"), selSet = "", ...) {
    usePkg <- match.arg(usePkg)
    # check and format input and output files, handle / check further input arguments:
    # if the input is a data frame, it is “embedded” in a list (in order to permit to read
    # and to concatenate this data frame with further data frames given as fleInp-attribute
    # and read via the lapply function)
    if (is.data.frame(dtaInp) && chkDtF(dtaInp)) {
        lstDF <- list(dtaInp)
        if (!is.null(attr(dtaInp, "fleInp"))) {
            lstDF <- c(lstDF, lapply(fmtFlI(attr(dtaInp, "fleInp"), minLng = minDF - 1, maxLng = maxDF - 1), function(x) read_all(fleInp = x, usePkg = usePkg, selSet = selSet, ...)))
        }
    # if the input is a character vector (with file names), all file names are read into
    # data frames (using the lapply function)
    } else if (is.character(dtaInp)) {
        lstDF <-              lapply(fmtFlI(dtaInp,                 minLng = minDF - 0, maxLng = maxDF - 0), function(x) read_all(fleInp = x, usePkg = usePkg, selSet = selSet, ...))
    } else {
        clsRmv()
        stop("dtaInp must either be a data frame or a character (pointing to a location where the input file can be found).")
    }
    # if rmvEmp is set, check for rows that are completely empty and remove them
    if (rmvEmp) {
        for (i in seq_along(lstDF)) {
            blnEmp <- apply(lstDF[[i]], 1, function(x) all(is.na(x)))
            if (blnEmp[1] && sum(diff(blnEmp) == -1) == 1) {
                lstDF[[i]] <- lstDF[[i]][-seq(1, which(diff(blnEmp) == -1)), ]
                blnEmp <- apply(lstDF[[i]], 1, function(x) all(is.na(x)))
            }
            if (blnEmp[length(blnEmp)] && sum(diff(blnEmp) == 1) == 1) {
                lstDF[[i]] <- lstDF[[i]][seq(which(diff(blnEmp) == 1)), ]
                blnEmp <- apply(lstDF[[i]], 1, function(x) all(is.na(x)))
            }
            if (any(blnEmp)) {
                stop("Empty rows are not permitted execpt from the begin or the end of an input data frame (in such case, they are automatically removed).")
            }
        }
    }
    # most functions expect only one data frame to be returned, thus, the list
    # used for reading processing those data frames is unpacked if there is
    # only one data frame to return
    if (maxDF == 1) lstDF[[1]] else lstDF
}

# =================================================================================================
# Unified function to handle data frames at the end of the helper functions
# * if the output file name is not empty, the data frame is written to the output file
# * if no output file name was given:
#   - open the data frame in a new session (only in jamovi, and if fleOut is an empty character vector)
#   - return the data frame (in R in any case, or in jamovi if fleOut is NULL)
#   NB: this makes opening the data frame in a new session the default, if in jamovi
rtnDta <- function(dtaFrm = NULL, fleOut = "", dtaTtl = "", wrtPtB = FALSE, psvAnl = FALSE, dtaInp = NULL, ...) {
    if        (psvAnl && (!is.character(dtaInp) || !nzchar(dtaInp[1]))) {
        warning("psvAnl is only possible if dtaInp is a file name (analyses are not stored in data frames, ",
                "only in the jamovi files).")
    } else if (psvAnl && (!is.character(fleOut) || !nzchar(fleOut[1]))) {
        warning("psvAnl is only possible if fleOut is a file name (analyses are not stored in data frames, ",
                "only in the jamovi files).")
    }

    if (is.character(fleOut) && nzchar(fleOut[1])) {
        fleOut <- fmtFlO(fleOut[1])
        write_omv(dtaFrm = dtaFrm, fleOut = fleOut, wrtPtB = wrtPtB, ...)
        # transfer analyses from input to output file
        if (psvAnl && is.character(dtaInp) && nzchar(dtaInp[1])) xfrAnl(dtaInp[1], fleOut)
        invisible(NULL)
    } else {
        dtaFrm
    }
}

# =================================================================================================
# convert matrix from full to sparse - used for proximities_omv and distances_omv
mtxF2S <- function(dtaFrm = NULL, rmvTrU = FALSE, rmvDgn = FALSE, mtxXps = FALSE, mtxSps = FALSE) {
    if (diff(dim(dtaFrm)) == 0) rownames(dtaFrm) <- names(dtaFrm)
    if (!isSymmetric(as.matrix(dtaFrm))) stop("Input matrix needs to be symmetric.")

    C <- ncol(dtaFrm)
    if (rmvTrU || mtxSps) dtaFrm[upper.tri(dtaFrm)] <- NA
    if (rmvDgn || mtxSps) diag(dtaFrm) <- NA
    if (mtxXps) dtaFrm <- as.data.frame(t(dtaFrm))
    if (mtxSps) dtaFrm <- cbind(data.frame(Variable = names(dtaFrm)[seq(1, C)[ifelse(mtxXps, -C, -1)]]),
                                dtaFrm[seq(1, C)[ifelse(mtxXps, -C, -1)], seq(1, C)[ifelse(mtxXps, -1, -C)]])
    for (crrClm in names(dtaFrm))
        attr(dtaFrm[, crrClm], "measureType") <- ifelse(crrClm == "Variable", "Nominal", "Continuous")

    dtaFrm
}

# =================================================================================================
# function for copying analyses from one data file to another

xfrAnl <- function(fleOrg = "", fleTgt = "") {
    # check whether input and output files are valid and format input and output file names
    chkExt(fleOrg, c("omv", "omt")) && chkFle(fleOrg, isZIP = TRUE) && chkFle(fleOrg, fleCnt = "meta|MANIFEST.MF")
    fleOrg <- fmtFlI(fleOrg, maxLng = 1)
    fleTgt <- fmtFlI(fleTgt, maxLng = 1)

    # extract the list of files contained in the input file, assign tempdir()
    lstOrg <- zip::zip_list(fleOrg)$filename
    lst2Cp <- lstOrg[grepl("index.html|[0-9].*\\s[a-z].*?/", lstOrg)]
    lstCmb <- union(zip::zip_list(fleTgt)$filename, lst2Cp)
    xfrDir <- file.path(tempdir(), "xfrAnl")

    # create a list of files to be copied, extract them from the input file and
    # append them to the output file
    zip::unzip(fleTgt,                 exdir = xfrDir)
    zip::unzip(fleOrg, files = lst2Cp, exdir = xfrDir, overwrite = TRUE)
    zip::zip(fleTgt,   files = lstCmb, root  = xfrDir)

    # remove the files and directories from the list of files to be copied
    unlink(xfrDir, recursive = TRUE)

    TRUE
}

# =================================================================================================
# function for checking which OS is running, whether we are running inside jamovi, for adding
# attributes used by jamovi to data frames (e.g., those opened in Rj or via jTransform), and for
# opening a data set in jamovi (if fleOut is left blank, typically a data frame is returned; if we
# are running inside jamovi, a new data set is opened)

getOS <- function() {
    sysInf <- Sys.info()
    if (!is.null(sysInf)) {
        tolower(gsub("Darwin", "macos", sysInf[["sysname"]], fixed = TRUE))
    } else if (grepl("^darwin",   R.version$os, fixed = TRUE)) {
        "macos"
    } else if (grepl("linux-gnu", R.version$os, fixed = TRUE)) {
        "linux"
    } else {
        tolower(.Platform$OS.type)
    }
}

# jmvOpn is used by jTransform and Rj
jmvOpn <- function(dtaFrm = NULL, dtaTtl = "", rtnOut = TRUE) {
    # on both Windows and Linux, jamovi is in the path, and, hence,
    # Sys.which should give the full location
    jmvEXE <- Sys.which("jamovi")
    # if not, we have to determine the position of jamovi under the
    # current OS
    if (!nzchar(jmvEXE)) {
        crrOS <- getOS()
        if        (crrOS == "windows") {
            jmvHme <- jmvPth(R.home(), "Frameworks", TRUE)
            if (!is.null(jmvHme)) jmvEXE <- normalizePath(file.path(jmvHme, "bin", "jamovi.exe"))
        } else if (crrOS == "macos")   {
            jmvHme <- jmvPth(R.home(), "Contents", FALSE)
            if (!is.null(jmvHme)) jmvEXE <- file.path(jmvHme,  "MacOS", "jamovi")
        } else if (crrOS == "linux")   {
            jmvHme <- jmvPth(R.home(), "lib", TRUE)
            if (!is.null(jmvHme)) jmvEXE <- file.path(jmvHme, "bin", "jamovi")
        } else {
            stop(sprintf("Your OS (%s) is currently not implemented. Please report more details to sebastian.jentschke@uib.no to fix that.", crrOS))
        }
    }
    if (nzchar(jmvEXE) && file.exists(jmvEXE)) {
        tmpOut <- tempfile(fileext = ".omv")
        write_omv(dtaFrm = dtaFrm, fleOut = tmpOut)
        system2(jmvEXE, args = paste0(" --temp --title=\"", dtaTtl, "\" ", tmpOut), stderr = rtnOut, stdout = rtnOut)
    } else {
        stop("The position of the jamovi executable could not be determined or it was not found at the determined position. ",
             sprintf("Determined position: %s", jmvEXE))
    }
}

jmvPth <- function(inpPth = "", strTgt = "", bfrTgt = TRUE) {
    mtcTgt <- gregexpr(strTgt, inpPth)[[1]][1]
    if (mtcTgt > 0) {
        return(substr(inpPth, 1, mtcTgt + ifelse(bfrTgt, -2, nchar(strTgt) - 1)))
    } else {
        return()
    }
}

# =================================================================================================
# functions for parsing and checking the syntax used by calculate_vars_omv, compute_omv, and recode_omv

# commands of the SPSS-syntax (the first match is used, therefore "ELSE IF" precedes "ELSE" and "IF" is the last)
synKnd <- c("DO IF"   = "^DO\\s+IF\\b",   "ELSE IF" = "^ELSE\\s+IF\\b", "ELSE"    = "^ELSE\\s*$", "END IF" = "^END\\s+IF\\s*$",
            "COMPUTE" = "^COMPUTE\\b",    "RECODE"  = "^RECODE\\b",     "IF"      = "^IF\\b",     "IGNORE" = "^(EXECUTE|COMMENT)\\b")

# the syntax is either SPSS-syntax (commands COMPUTE, RECODE, IF, DO IF ... END IF, EXECUTE) or jamovi-syntax
# (formulas of the form "target = expression"; one per element of crrSyn), but not a mixture of both.
# prsSyn checks (without changing any data)
# * that all commands are supported (and not mixing SPSS and jamovi),
# * that DO IF - ELSE IF - ELSE - END IF are correctly structured,
# * that the commands, specified in vldKnd (default: NULL, i.e., all), are the only ones used,
# * and (if the variable names allVar are given), that all expressions can be parsed, that they contain only the
#   implemented functions and that all variables exist (in the data or created by an earlier command).
# it returns a list containing the type of syntax (typ: "SPSS" or "jamovi") and the commands (stm), where each
# command is a list with the command (cmd) and its kind (knd: DO IF, ELSE IF, ELSE, END IF, COMPUTE, RECODE, IF, IGNORE,
# or jamovi)
prsSyn <- function(crrSyn = NULL, allVar = NULL, synTyp = c("auto", "SPSS", "jamovi"), vldKnd = NULL) {
    synTyp <- match.arg(synTyp)
    if (!is.character(crrSyn) || length(crrSyn) == 0 || !any(nzchar(trimws(crrSyn)))) {
        stop("The syntax has to be a character (vector) that contains at least one command.")
    }

    # determine the type of syntax and split it into commands
    synLns <- unlist(strsplit(crrSyn, "\n", fixed = TRUE))
    hasSPS <- any(grepl("^\\s*(COMPUTE|RECODE|DO\\s+IF|ELSE|END\\s+IF|IF|EXECUTE|COMMENT)\\b", synLns, ignore.case = TRUE))
    if (synTyp == "jamovi" && hasSPS) stop("The syntax contains SPSS-commands, but jamovi-syntax was requested.")
    if (synTyp == "SPSS" || (synTyp == "auto" && hasSPS)) {
        synTyp <- "SPSS"
        stmVec <- stmSpl(crrSyn)
    } else {
        synTyp <- "jamovi"
        stmVec <- trimws(synLns)
        stmVec <- stmVec[nzchar(stmVec)]
    }

    # classify the commands and check the structure of DO IF
    stmLst <- list()
    elsLst <- logical(0)
    for (crrStm in stmVec) {
        crrKnd <- if (synTyp == "jamovi") "jamovi" else names(synKnd)[vapply(synKnd, grepl, logical(1), x = crrStm, ignore.case = TRUE)][1]
        if (is.na(crrKnd) || (crrKnd == "jamovi" && !grepl("^[^=]+=(?!=)", crrStm, perl = TRUE))) {
            if (synTyp == "SPSS" && grepl("^[^=()]+=(?!=)", crrStm, perl = TRUE)) {
                stop(sprintf("The syntax mixes SPSS-commands and jamovi-syntax (\"target = expression\" without COMPUTE):\n \"%s\"\n\n", crrStm))
            } else if (synTyp == "SPSS") {
                stop(sprintf("The SPSS-command is not supported (only COMPUTE, RECODE, IF, and DO IF ... END IF):\n \"%s\"\n\n", crrStm))
            } else {
                stop(sprintf(paste0("The command is neither a supported SPSS-command (COMPUTE, RECODE, IF, DO IF ... END IF) nor jamovi-syntax ",
                                    "(\"target = expression\"):\n \"%s\"\n\n"), crrStm))
            }
        }
        if (!is.null(vldKnd) && !(crrKnd %in% vldKnd)) {
            stop(sprintf("Only the following kinds of commands are permitted here: %s. The command \"%s\" is of the kind %s.",
                         paste(vldKnd, collapse = ", "), crrStm, crrKnd))
        }
        if        (crrKnd == "DO IF") {
            elsLst <- c(elsLst, FALSE)
        } else if (crrKnd == "ELSE IF") {
            if (length(elsLst) == 0) stop("ELSE IF without a preceding DO IF.")
            if (elsLst[length(elsLst)]) stop("ELSE IF after ELSE (within the same DO IF).")
        } else if (crrKnd == "ELSE") {
            if (length(elsLst) == 0) stop("ELSE without a preceding DO IF.")
            if (elsLst[length(elsLst)]) stop("More than one ELSE within the same DO IF.")
            elsLst[length(elsLst)] <- TRUE
        } else if (crrKnd == "END IF") {
            if (length(elsLst) == 0) stop("END IF without a preceding DO IF.")
            elsLst <- elsLst[-length(elsLst)]
        }
        stmLst[[length(stmLst) + 1]] <- list(cmd = crrStm, knd = crrKnd)
    }
    if (length(elsLst) > 0) stop("DO IF without a corresponding END IF.")

    # check expressions (functions, variables); variables that are created are available for the following commands
    if (!is.null(allVar)) {
        fnEnv  <- cmpFcn(1L)
        newVar <- allVar
        addVar <- function(crrVar) if (!any(tolower(newVar) == tolower(crrVar))) c(newVar, crrVar) else newVar
        for (crrStm in stmLst) {
            if        (crrStm$knd %in% c("DO IF", "ELSE IF")) {
                cmpPrs(trimws(sub("^(DO|ELSE)\\s+IF\\s*", "", crrStm$cmd, ignore.case = TRUE)), TRUE, newVar, fnEnv, crrStm$cmd)
            } else if (crrStm$knd %in% c("COMPUTE", "jamovi", "IF")) {
                crrCmp <- crrStm$cmd
                if (crrStm$knd == "IF") {
                    ifStm <- ifSpl(crrCmp)
                    cmpPrs(ifStm$cnd, TRUE, newVar, fnEnv, crrCmp)
                    crrCmp <- ifStm$cmd
                }
                cmpCmd <- cmpSpl(crrCmp)
                cmpPrs(cmpCmd$exp, cmpCmd$isSPS, newVar, fnEnv, crrCmp)
                newVar <- addVar(cmpCmd$tgt)
            } else if (crrStm$knd == "RECODE") {
                for (crrTgt in vldRcd(crrStm$cmd, newVar)) newVar <- addVar(crrTgt)
            }
        }
    }

    list(typ = synTyp, stm = stmLst)
}

# split the SPSS-syntax into commands (that are terminated with a period that is followed by white space or the end);
# periods within parentheses or quotes (e.g., in numbers or strings) do not terminate a command, lines starting with "*"
# (comments) are removed; if a line doesn't end with a period but the next line starts with a command, a period is added
stmSpl <- function(crrSyn = "") {
    synLns <- unlist(strsplit(crrSyn, "\n", fixed = TRUE))
    synLns <- synLns[!grepl("^\\s*\\*", synLns) & nzchar(trimws(synLns))]
    for (i in seq_len(max(length(synLns) - 1, 0))) {
        if (!grepl("\\.\\s*$", synLns[i]) &&
            grepl(paste0("^\\s*(COMPUTE|RECODE|DO\\s+IF|ELSE|END\\s+IF|IF|EXECUTE|COMMENT|VALUE\\s+LABELS|",
                         "ADD\\s+VALUE\\s+LABELS)\\b"), synLns[i + 1], ignore.case = TRUE)) {
            synLns[i] <- paste0(synLns[i], ".")
        }
    }
    synTxt <- paste(synLns, collapse = "\n")
    chrVec <- strsplit(synTxt, "", fixed = TRUE)[[1]]
    stmVec <- character(0)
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
        } else if (chrVec[i] == "." && dpt <= 0 && (i == length(chrVec) || grepl("\\s", chrVec[i + 1]))) {
            stmVec <- c(stmVec, substr(synTxt, staPos, i - 1))
            staPos <- i + 1
        }
    }
    # a final command without a period is accepted
    if (staPos <= nchar(synTxt)) stmVec <- c(stmVec, substr(synTxt, staPos, nchar(synTxt)))
    # line breaks and multiple spaces outside quotes are replaced by one space
    stmVec <- trimws(vapply(stmVec, function(x) qtdMap(x, function(y) gsub("\\s+", " ", y)), character(1), USE.NAMES = FALSE))

    stmVec[nzchar(stmVec)]
}

# position of the closing parenthesis that belongs to the opening parenthesis at the position staPos
grpEnd <- function(inpStr = "", staPos = 1, crrCmd = "") {
    chrVec <- strsplit(inpStr, "", fixed = TRUE)[[1]]
    qteChr <- ""
    dpt    <- 0
    for (i in seq(staPos, length(chrVec))) {
        if (nzchar(qteChr)) {
            if (chrVec[i] == qteChr) qteChr <- ""
        } else if (chrVec[i] == "'" || chrVec[i] == "\"") {
            qteChr <- chrVec[i]
        } else if (chrVec[i] == "(") {
            dpt <- dpt + 1
        } else if (chrVec[i] == ")") {
            dpt <- dpt - 1
            if (dpt == 0) return(i)
        }
    }

    stop(sprintf("Unbalanced parentheses in the command:\n \"%s\"\n\n", crrCmd))
}

# split the SPSS-command IF (condition) target = expression into the condition and a COMPUTE-command
ifSpl <- function(ifStm = "") {
    ifStr <- trimws(sub("^IF", "", ifStm, ignore.case = TRUE))
    if (!startsWith(ifStr, "(")) stop(sprintf("The condition of IF must be enclosed in parentheses:\n \"%s\"\n\n", ifStm))
    endPos <- grpEnd(ifStr, 1, ifStm)

    list(cnd = substr(ifStr, 1, endPos), cmd = paste("COMPUTE", trimws(substr(ifStr, endPos + 1, nchar(ifStr)))))
}

# =================================================================================================
# evaluate a condition and return a logical vector (cndEvl; may contain NA) or select rows (cndSel; NA is treated as
# FALSE) - used by compute_omv, recode_omv, and calculate_vars_omv

cndEvl <- function(dtaFrm = NULL, crrCnd = NULL) {
    nRow <- nrow(dtaFrm)
    if (is.null(crrCnd)) return(rep(TRUE, nRow))
    if (is.character(crrCnd)) {
        if (length(crrCnd) != 1 || !nzchar(trimws(crrCnd))) stop("A condition given as character must be a single, non-empty character string.")
        fcnEnv <- cmpFcn(nRow)
        prsCnd <- cmpPrs(trimws(crrCnd), TRUE, names(dtaFrm), fcnEnv, crrCnd)
        crrCnd <- cmpEvl(prsCnd$exp, dtaFrm, fcnEnv, crrCnd, prsCnd$txt)
    }
    crrCnd <- as.logical(crrCnd)
    if (length(crrCnd) == 1) crrCnd <- rep(crrCnd, nRow)
    if (length(crrCnd) != nRow) {
        stop(sprintf("The condition must either be a single value or have one value per row (%d), but has %d values.", nRow, length(crrCnd)))
    }

    crrCnd
}

cndSel <- function(dtaFrm = NULL, crrCnd = NULL) {
    selRow <- cndEvl(dtaFrm, crrCnd)
    selRow[is.na(selRow)] <- FALSE

    selRow
}
