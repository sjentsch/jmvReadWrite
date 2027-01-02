#' Convert SPSS with existing analyses into .omv-files for the statistical spreadsheet 'jamovi'
#' (<https://www.jamovi.org>), containing the same analyses (the conversion happens via jamovi's jmv:: syntax)
#'
#' @inheritParams aggregate_omv fleOut usePkg
#' @param fleSPV SPSS-output file (*.spv) to extract analyses (and data file names) from, which are then converted into
#'               jamovi-syntax (jmv::...) and stored as jamovi files (*.omv) containing the converted analyses
#' @param fleSPS SPSS-syntax file (*.sps) that are converted into jamovi-syntax and stored as jamovi files (*.omv)
#'               containing the converted analyses
#' @param crrSPS SPSS-syntax given directly as character vector (one command or one line per element); the location
#'               of the SPSS data file can be given as attribute "datafile" (alternatively, it has to be contained in
#'               the syntax, i.e., in a `GET FILE` or `GET DATA` command)
#'
#' @param frcXfm Whether `RECODE` into a new variable is stored as a jamovi "Transformed variable" even if the
#'                specification is long (TRUE / FALSE; default: FALSE; see [jmvReadWrite::recode_omv()])
#' @param runMsV Whether analyses that contain variables that are not in the data set are run with the missing
#'               variables excluded (TRUE) or commented out (FALSE; default)
#' @param rmvInv Whether lines in the output of SPSS (fleSPV) that can't be interpreted (e.g., unknown warnings or
#'               errors) are removed (TRUE) or cause an error (FALSE; default)
#' @param ...    Additional arguments passed on to methods; see Details below
#'
#' @return a named list (the names are the names of the SPSS data files, in case of several data files, the analyses
#'         are distributed between them). Each element is a character vector with the converted jamovi-syntax
#'         (jmv::...) and contains the data set after the modifications that were done in the syntax (e.g., COMPUTE,
#'         RECODE) in the attribute "dataset"
#'
#' @details
#' * `spss_to_omv` employs several steps for converting the existing SPSS analyses. These analyses are either extracted
#'   from SPSS-output-files (*.spv) and from there converted into SPSS-syntax or given directly (either as file via
#'   fleSPS or as code via crrSPS). The SPSS-syntax is then converted into jamovi-syntax (jmv::..) and finally stored as
#'   analyses (using [jmvReadWrite::create_analyses_omv()]; since this function is not yet available, the converted
#'   syntax is currently returned and `fleOut` is not yet used).
#' * Exactly one of fleSPV, fleSPS, and crrSPS has to be given.
#' * All modifications of the data set are carried out first: the commands `COMPUTE`, `RECODE`, `IF`, and `DO IF` ...
#'   `END IF` are executed on the data set using [jmvReadWrite::calculate_vars_omv()]; if that fails, an error is
#'   thrown (the following analyses would be based on a wrong data set). Value labels (`VALUE LABELS`, `ADD VALUE
#'   LABELS`) are assigned using [jmvReadWrite::value_labels_omv()]. `SORT CASES` is only executed for the last
#'   command (earlier ones are commented, unless commands that depend on the order of the cases follow: `N OF CASES`,
#'   `SAMPLE`, `$CASENUM`, `LAG`, `OFFSET`, and `ROW`). `DELETE VARIABLES` is executed after the analyses were
#'   converted (variables that are used in analyses are retained). Since all analyses use the final data set,
#'   variables that are modified (e.g., recoded) after an analysis was run differ from SPSS.
#' * jamovi has no equivalent of `FILTER`, `USE ALL`, `N OF CASES`, `SAMPLE`, and `SPLIT FILE` that applies to all
#'   analyses (a filter in jamovi can't be used inside of the syntax of jmv-analyses). The analyses that follow these
#'   commands therefore use variables that are filtered using Computed variables (`<variable>_<suffix> =
#'   FILTER(<variable>, <condition>)`; they are added to the data set). For `FILTER BY`, the suffixes are F01, F02, ...
#'   (one for each different filter; if the filter variable was calculated using `COMPUTE`, its formula is used as
#'   condition), for `N OF CASES` and `SAMPLE` S1, S2, ... (the cases are selected via `ROW()`; the sample is drawn
#'   when converting and differs from the one drawn by SPSS), and for the groups of `T-TEST GROUPS=` and `NPAR TESTS`
#'   with `M-W` G. For `SPLIT FILE`, the suffix is the level (or the combination of levels) of the variable(s), and the
#'   analyses are repeated for each of them. `FILTER OFF` and `SPLIT FILE OFF` (and `USE ALL` for `FILTER` and
#'   `SAMPLE` / `N OF CASES`) cause that the original variables are used again. SPSS-commands that are not (yet)
#'   converted lead to a warning and are included as comment in the converted syntax.
#' * `INCLUDE` and `INSERT` are expanded (for `fleSPS` and `crrSPS`; the syntax files are looked for at the given
#'   position, in the directory of `fleSPS`, and in the current working directory; `.spv`-files already contain the
#'   executed commands). Commands that could not be expanded (file not found, circular references) lead to a warning.
#' * `AGGREGATE` is converted using `aggregate_omv` (the functions required, e.g., mean or median, are determined
#'   first, and calculated for the variables that are aggregated) and `arrange_cols_omv` (which removes the columns
#'   that are not required). `MODE=ADDVARIABLES` adds the new variables to the data set. If the data set is replaced
#'   (`MODE=REPLACE`, the default), the commands that follow use the aggregated data, which are returned as an
#'   additional entry (named "<data file>_aggregated"). Supported functions: `N`, `NU`, `NMISS`, `NUMISS`, `MEAN`,
#'   `MEDIAN`, `SUM`, `SD`, `MIN`, and `MAX` (others lead to a warning); cases with missing values in the break
#'   variables are excluded. Writing to other files (`OUTFILE='<file>'`) is not converted.
#' * Variables are modified using the jmvReadWrite-functions: `VARIABLE LABELS` (`label_vars_omv`), `VARIABLE LEVEL`
#'   (the type of the column determines the measure type in jamovi: `SCALE` - numeric, `NOMINAL` - factor, `ORDINAL` -
#'   ordered factor), `RENAME VARIABLES` (analyses before the command use the new names; `rename_vars_omv` is planned),
#'   `SORT VARIABLES` (`NAME`, `LABEL`, `MEASURE`), `DELETE VARIABLES`, `KEEP` / `DROP` / `RENAME` in `GET FILE`
#'   (`arrange_cols_omv`, which keeps the attributes of the data set and the columns), and `SORT CASES` (`sort_omv`).
#' * `MATCH FILES` (`merge_cols_omv`), `ADD FILES` (`merge_rows_omv`), `CASESTOVARS` (`long2wide_omv`), and
#'   `VARSTOCASES` (`wide2long_omv`) replace the data set like `AGGREGATE` (see above): the commands that follow use
#'   the new data, which are returned as an additional entry ("<data file>_merged", "_added", "_wide", "_long"). `USE n
#'   THRU m` (also with `FIRST` and `LAST`) is converted like `N OF CASES` (it replaces a `FILTER BY`, `USE ALL` makes
#'   all cases available again).
#' * SPSS-files and the syntax contained in them can involve several data files. In such case, the extracted analyses
#'   are distributed between the same data files, and a warning is issued.
#' * The SPSS data files need to be either in the place referred to in the SPSS files (full path), the directory
#'   where the file used as input (fleSPV or fleSPS) is located, or the current working directory. If they are not
#'   found in any of these places, an error is thrown.
#'
#' @seealso
#' `spss_to_omv` internally uses the following functions for reading and writing data files in different formats:
#' [jmvReadWrite::write_omv()] for writing jamovi-files, [haven::read_sav()] or [foreign::read.spss()] for reading
#' SPSS-files, [utils::read.table()] for CSV / TSV files, [load()] for reading .RData-files, [readRDS()] for .rds-files,
#' [haven::read_dta()] or [foreign::read.dta()] for Stata-files, [haven::read_sas()] for SAS-data-files, and
#' [haven::read_xpt()] or [foreign::read.xport()] for SAS-transport-files.
#'
#' @export spss_to_omv
#'
spss_to_omv <- function(fleSPV = "", fleSPS = "", crrSPS = NULL, fleOut = "", usePkg = c("foreign", "haven"),
                        frcXfm = FALSE, runMsV = FALSE, rmvInv = FALSE, ...) {
    # [1] input checks: exactly one of the sources has to be given, and the file / syntax has to exist / not be empty
    usePkg <- match.arg(usePkg)
    for (crrPar in c("frcXfm", "runMsV", "rmvInv")) {
        if (!isTRUE(get(crrPar)) && !isFALSE(get(crrPar))) stop(sprintf("%s has to be either TRUE or FALSE.", crrPar))
    }
    isStr <- function(inpStr) is.character(inpStr) && length(inpStr) == 1 && !is.na(inpStr) && nzchar(inpStr)
    srcLst <- c(fleSPV = isStr(fleSPV), fleSPS = isStr(fleSPS), crrSPS = !is.null(crrSPS))
    if (sum(srcLst) != 1) stop("Exactly one of the parameters fleSPV, fleSPS, and crrSPS has to be given.")

    fleDir <- ""
    datFle <- NULL
    if        (srcLst[["crrSPS"]]) {
        if (!is.character(crrSPS) || !any(nzchar(trimws(crrSPS)))) {
            stop("crrSPS has to be a character vector that contains SPSS-syntax (it is empty or of a wrong type).")
        }
        datFle <- attr(crrSPS, "datafile")
        crrSPS <- prpSPS(crrSPS)
    } else if (srcLst[["fleSPS"]]) {
        fleSPS <- nrmFle(fleSPS)
        chkFle(fleSPS)
        chkExt(fleSPS, "sps")
        fleDir <- dirname(fleSPS)
        crrSPS <- getSPS(fleSPS)
    } else {
        fleSPV <- nrmFle(fleSPV)
        chkFle(fleSPV, isZIP = TRUE)
        chkExt(fleSPV, "spv")
        fleDir <- dirname(fleSPV)
        crrSPS <- spv2sps(fleSPV, rmvInv)
        datFle <- attr(crrSPS, "datafile")
    }
    # INCLUDE / INSERT are expanded (except for .spv-files, where the log already contains the executed commands)
    if (!srcLst[["fleSPV"]]) crrSPS <- expInc(crrSPS, fleDir)
    if (length(crrSPS) == 0) stop("The input does not contain any SPSS-commands.")
    if (isStr(fleOut)) {
        warning("fleOut is not yet used: the analyses can only be stored in jamovi-files once create_analyses_omv ",
                "is available. The converted syntax is returned instead.", call. = FALSE)
    }

    # [2] distribute the commands between the data sets and check that all data sets are available (before anything
    # is converted, so that the function doesn't fail after a long time of calculation)
    stmDta <- splDta(crrSPS, datFle)
    if (length(stmDta$fle) > 1) {
        warning(sprintf("The syntax involves %d data files (%s). The analyses are distributed between them.",
                        length(stmDta$fle), paste(basename(stmDta$fle), collapse = ", ")), call. = FALSE)
    }
    fndDta <- vapply(stmDta$fle, fndFle, character(1), fleDir = fleDir, USE.NAMES = FALSE)

    # [3] read the data sets and convert the syntax; AGGREGATE-commands that replace the data set (MODE=REPLACE)
    # split the commands: the following commands use the aggregated data and are stored as a separate entry
    outJMV <- list()
    for (i in seq_along(fndDta)) {
        dtaFrm <- inp2DF(fndDta[i], usePkg = usePkg, ...)
        # GET FILE can select (KEEP, DROP) and rename variables
        getRes <- getSel(dtaFrm, stmDta$get[i])
        aggSeg <- splAgg(stmDta$stm[[i]])
        prvDta <- getRes$dta
        for (k in seq_along(aggSeg)) {
            crrSeg <- aggSeg[[k]]
            segHdr <- if (k == 1) getRes$cmt else character(0)
            if (k > 1) {
                aggRes <- rplSPS(prvDta, crrSeg$cmd, fleDir = fleDir, usePkg = usePkg, ...)
                if (is.null(aggRes)) {
                    segHdr <- c("", paste0("# SPSS: ", crrSeg$cmd),
                                "# Not executed: the following commands use the data set as it was before.")
                } else {
                    prvDta <- aggRes$dta
                    segHdr <- c("", paste0("# SPSS: ", crrSeg$cmd), aggRes$cmt)
                }
            }
            if (length(crrSeg$stm) > 0) {
                segRes <- sps2jmv(crrSeg$stm, prvDta, runMsV = runMsV, frcXfm = frcXfm)
                prvDta <- attr(segRes, "dataset")
            } else {
                segRes <- structure(character(0), dataset = prvDta)
            }
            if (k == 1 && length(crrSeg$stm) == 0) next
            segRes <- structure(c(segHdr[cumsum(nzchar(segHdr)) > 0], segRes), dataset = attr(segRes, "dataset"))
            segNme <- if (k == 1) basename(stmDta$fle[i]) else sprintf("%s_%s%s", basename(stmDta$fle[i]),
                                                                    rplWrd(crrSeg$cmd),
                                                                    if (k > 2) paste0("_", k - 1) else "")
            outJMV[[segNme]] <- segRes
        }
    }

    outJMV
}

# ======================================================================================================================
# Helper functions of spss_to_omv: assigning the commands to the data files and locating the data files
# ======================================================================================================================

# expands INCLUDE FILE='...' and INSERT FILE='...' (with their subcommands, such as SYNTAX, ERROR, CD, and ENCODING,
# which are ignored): the command is replaced with the commands from the syntax file (which are read and cleaned in the
# same way as the main syntax file; INCLUDE / INSERT in them are expanded as well), preceded and followed by a
# COMMENT that marks where the file begins and ends. The syntax file is looked for at the position given in the
# command, in the directories in fleDir (e.g., the directory of the syntax file that contains the command), and in the
# current working directory (in this order); if only the file name is found in one of these, it is used (this makes it
# work when the syntax was written on another computer). fleStk are the files that are currently being expanded
# (to detect circular references). If a file can't be expanded, the command is retained and a warning is issued
expInc <- function(crrSPS = character(0), fleDir = "", fleStk = character(0)) {
    isInc <- grepl("^(INCLUDE|INSERT)\\s", crrSPS, ignore.case = TRUE)
    if (!any(isInc)) return(crrSPS)

    ptnInc <- "^(INCLUDE|INSERT)\\s+(FILE\\s*=\\s*)?(['\"])(.*?)\\3"
    outSPS <- vector("list", length(crrSPS))
    for (i in seq_along(crrSPS)) {
        crrCmd <- crrSPS[i]
        outSPS[[i]] <- crrCmd
        if (!isInc[i]) next
        if (!grepl(ptnInc, crrCmd, ignore.case = TRUE, perl = TRUE)) {
            warning(sprintf(paste("The syntax file could not be extracted from \"%s\" (it has to be given in quotation",
                                  "marks, a file handle is not supported): the command is not expanded."), crrCmd),
                    call. = FALSE)
            next
        }
        fleInc <- gsub("\\\\", "/", sub(paste0(ptnInc, ".*$"), "\\4", crrCmd, ignore.case = TRUE, perl = TRUE))
        dirCnd <- c(fleDir[nzchar(fleDir)], getwd())
        fleCnd <- unique(c(fleInc, file.path(dirCnd, fleInc), file.path(dirCnd, basename(fleInc))))
        fleFnd <- fleCnd[utils::file_test("-f", fleCnd)]
        if (length(fleFnd) == 0) {
            warning(sprintf(paste0("The syntax file \"%s\" (%s) was not found (it is expected at the position given ",
                                   "in the command, in the directory of the syntax file, or in the current working ",
                                   "directory): the command is not expanded, the commands in the file are missing."),
                            basename(fleInc), crrCmd), call. = FALSE)
            next
        }
        fleNrm <- normalizePath(fleFnd[1], winslash = "/")
        if (fleNrm %in% fleStk) {
            warning(sprintf("The syntax file \"%s\" includes itself (directly or via other files): not expanded again.",
                            basename(fleInc)), call. = FALSE)
            next
        }
        incSPS <- tryCatch(getSPS(fleFnd[1]), error = function(e) {
            stop(sprintf("The syntax file \"%s\" (%s) could not be read:\n%s", basename(fleInc), crrCmd,
                         conditionMessage(e)), call. = FALSE)
        })
        incSPS <- expInc(incSPS, unique(c(dirname(fleNrm), fleDir)), c(fleStk, fleNrm))
        outSPS[[i]] <- c(sprintf("COMMENT begin of the included syntax file %s.", basename(fleInc)), incSPS,
                         sprintf("COMMENT end of the included syntax file %s.", basename(fleInc)))
    }

    as.character(unlist(outSPS, use.names = FALSE))
}

# splits the commands between the data files: GET FILE and GET DATA open a new data file (the commands before the first
# one of these are assigned to the file given as datFle, if there is any); returns a list with the file names (fle)
# and a list (stm) with the commands that belong to each of the files (the GET-commands themselves are removed, but
# kept in get since they may select variables with KEEP and DROP)
splDta <- function(crrSPS = character(0), datFle = NULL) {
    fleLst <- if (length(datFle) > 0) datFle[1] else NA_character_
    getLst <- NA_character_
    stmLst <- list(character(0))
    for (crrCmd in crrSPS) {
        if (!grepl("^GET\\s+(FILE|DATA)", crrCmd, ignore.case = TRUE)) {
            stmLst[[length(stmLst)]] <- c(stmLst[[length(stmLst)]], crrCmd)
            next
        }
        ptnFle <- "FILE\\s*=\\s*(['\"])(.*?)\\1"
        if (!grepl(ptnFle, crrCmd, ignore.case = TRUE, perl = TRUE)) {
            warning(sprintf("The data file could not be extracted from \"%s\".", crrCmd), call. = FALSE)
            next
        }
        fleGet <- gsub("\\\\", "/", sub(paste0("^.*?", ptnFle, ".*$"), "\\2", crrCmd, ignore.case = TRUE, perl = TRUE))
        if (is.na(fleLst[length(fleLst)]) && length(stmLst[[length(stmLst)]]) == 0) {
            fleLst[length(fleLst)] <- fleGet
            getLst[length(getLst)] <- crrCmd
        } else {
            fleLst <- c(fleLst, fleGet)
            getLst <- c(getLst, crrCmd)
            stmLst <- c(stmLst, list(character(0)))
        }
    }
    # segments without commands are of no interest; commands without a data file are an error
    hasStm <- vapply(stmLst, length, integer(1)) > 0
    if (any(hasStm & is.na(fleLst))) {
        stop("The SPSS-syntax does not contain the name of a data file (GET FILE or GET DATA) and no data file was ",
             "given (e.g., as attribute \"datafile\" of crrSPS).")
    }

    list(fle = fleLst[hasStm], stm = stmLst[hasStm], get = getLst[hasStm])
}

# looks for the data file at the position given in the syntax, in the directory of the input file, and in the current
# working directory (in this order) and returns the first one found; otherwise, an error is thrown
fndFle <- function(fleDta = "", fleDir = "") {
    fleDta <- gsub("\\\\", "/", fleDta)
    fleCnd <- unique(c(fleDta, if (nzchar(fleDir)) file.path(fleDir, basename(fleDta)),
                       file.path(getwd(), basename(fleDta))))
    fleFnd <- fleCnd[utils::file_test("-f", fleCnd)]
    if (length(fleFnd) == 0) {
        stop(sprintf(paste0("\n\nSPSS data file \"%s\" not found:\nIt is expected to be found either at the position ",
                            "that is stored in the SPSS-file (\"%s\"),\nthe directory of the input file (\"%s\"), or\n",
                            "the current working directory (\"%s\").\nPlease copy the data file to one of these ",
                            "places and run the function again.\n\n"),
                     basename(fleDta), dirname(fleDta), fleDir, getwd()))
    }

    fleFnd[1]
}

# ======================================================================================================================
# Reads SPSS output files (.spv) and extracts the syntax and the data file used in the analyses from them
#
# fleSPV is a file name (incl. path) of the SPSS-output-file to be read ("FILENAME.spv") and rmvInv determines whether
# to remove lines that can't be interpreted (TRUE) or whether to throw an error (FALSE; default). What is returned is a
# character vector with SPSS commands (like what is typically stored in SPSS syntax files - *.sps). The vector contains
# one command per entry and the position of the SPSS-data-file (incl. path) that was used in the analyses is stored as
# character in the attribute "datafile" (the attribute is missing if either the SPSS-datafile used in the analyses was
# not stored or if there was more than one data file used in the analyses stored in the .spv-file)
#
# An .spv-file is a ZIP-archive. The log (i.e., the commands, errors, warnings, etc.) is contained as HTML within
# the "outputViewerXXX.xml"-files, the name of the data file in binary files ("XXX_lightNotesData.bin").
# ======================================================================================================================
spv2sps <- function(fleSPV = "", rmvInv = FALSE) {
    # cmdSPS, grcSPS, and graSPS are defined in globals.R
    fleSPV <- nrmFle(fleSPV)
    chkFle(fleSPV, isZIP = TRUE)
    lstZIP <- zip::zip_list(fleSPV)$filename

    crrSPS <- character(0)
    for (fleLog in grep("outputViewer[0-9]+\\.xml$", lstZIP, value = TRUE)) {
        txtLog <- rawToChar(rdZIP(fleSPV, fleLog))
        # the content is stored in a "container" (all but the first and the last part are not of interest)
        txtLog <- strsplit(strsplit(txtLog, "<container[^>]*>")[[1]][2], "</container>", fixed = TRUE)[[1]][1]
        if (is.na(txtLog)) next
        # skip titles, stop if the content is of an unknown type
        if (grepl("<vtx:text[^>]*type=[\"'](page-)?title[\"']", txtLog)) next
        if (!grepl("<vtx:text[^>]*type=[\"']log[\"']", txtLog)) {
            stop(sprintf(paste0("Unrecognized content type of the input file.\n\nPlease register an issue at ",
                                "https://github.com/sjentsch/jmvReadWrite/issues\nRemember to include the SPV-file ",
                                "that caused the error (%s).\n"), fleSPV))
        }
        # the text is stored as CDATA - extract it, remove the HTML-formatting, and split it into lines
        txtLog <- sub("(?s)\\]\\]>.*$", "", sub("(?s)^.*?<!\\[CDATA\\[", "", txtLog, perl = TRUE), perl = TRUE)
        txtSPS <- gsub("\\s+", " ", trimws(strsplit(htm2txt(txtLog), "\n", fixed = TRUE)[[1]]))
        # remove information messages (before the commands are assembled, so that messages can't become part of them)
        txtSPS <- rmvInf(txtSPS)
        if (length(txtSPS) == 0) next
        # remove comments and assemble the SPSS commands, then handle warnings and errors
        txtSPS <- hdlErr(clnSPS(txtSPS), rmvInv, fleSPV, fleLog)
        # remove empty lines, adjacent duplicates, and "EXECUTE." as first command
        txtSPS <- rmvDup(txtSPS[nzchar(txtSPS)])
        if (length(txtSPS) >= 1 && txtSPS[1] == "EXECUTE.") txtSPS <- txtSPS[-1]
        # check that all lines are commands and end with a "."
        crrSPS <- c(crrSPS, vldSPS(txtSPS, rmvInv, sprintf("fleSPV = \"%s\"\nfleLog = \"%s\"", fleSPV, fleLog)))
    }
    if (length(crrSPS) == 0) {
        stop(sprintf("The SPV-file \"%s\" doesn't contain any log-entries with SPSS-syntax.", fleSPV))
    }

    # the data file is only returned if exactly one was used; the existence of the file is checked in spss_to_omv
    fleSAV <- fndSAV(fleSPV, lstZIP)
    if        (length(fleSAV) == 1) {
        attr(crrSPS, "datafile") <- fleSAV
    } else if (length(fleSAV) == 0) {
        warning(sprintf(paste0("\n\nThe name of the data file for the analyses stored in %s was unavailable / not ",
                               "stored (e.g., because you worked with a dataset with values that were typed in but ",
                               "not stored before conducting the analyses)."), fleSPV), call. = FALSE)
    } else {
        warning(sprintf("\n\nMore than one data file was used in the analyses stored in the .spv-file (%s):\n%s\n\n",
                        fleSPV, paste0(fleSAV, collapse = "\n")), call. = FALSE)
    }

    crrSPS
}

# reads one file from a ZIP-archive (as raw vector; the file is extracted to a temporary directory and removed again)
rdZIP <- function(fleZIP = "", fleCnt = "") {
    tmpDir <- tempfile("spv")
    dir.create(tmpDir)
    on.exit(unlink(tmpDir, recursive = TRUE), add = TRUE)
    zip::unzip(fleZIP, files = fleCnt, exdir = tmpDir, junkpaths = TRUE)
    fleTmp <- file.path(tmpDir, basename(fleCnt))

    readBin(fleTmp, "raw", file.info(fleTmp)$size)
}

# converts HTML to text: remove the head, replace line breaks, remove all tags (before the entities are replaced,
# since "&gt;" and "&lt;" become characters that look like tags), replace the entities ("&amp;" has to be the last)
htm2txt <- function(txtHtm = "") {
    txtHtm <- enc2utf8(iconv(txtHtm, from = "UTF-8", to = "latin1", sub = " "))
    txtHtm <- gsub("(?s)<head.*?</head>", "", txtHtm, perl = TRUE)
    txtHtm <- gsub("\r\n", "\n", txtHtm, fixed = TRUE)
    txtHtm <- gsub("<[Bb][Rr]\\s*/?>", "\n ", txtHtm)
    txtHtm <- gsub("<[^>]*>", " ", txtHtm)
    for (crrEnt in list(c("&nbsp;", " "), c("&#160;", " "), c("\u00a0", " "), c("&gt;", ">"), c("&lt;", "<"),
                        c("&quot;", "\""), c("&apos;", "'"), c("&#39;", "'"), c("&amp;", "&"))) {
        txtHtm <- gsub(crrEnt[1], crrEnt[2], txtHtm, fixed = TRUE)
    }

    txtHtm
}

# removes lines by their indices (x[-integer(0)] would remove everything)
dltLne <- function(inpLne = character(0), idxLne = integer(0)) {
    if (length(idxLne) == 0) inpLne else inpLne[-unique(idxLne)]
}

# removes adjacent duplicates
rmvDup <- function(inpLne = character(0)) {
    if (length(inpLne) < 2) return(inpLne)
    inpLne[c(TRUE, inpLne[-1] != inpLne[-length(inpLne)])]
}

# removes the information messages from the SPSS-log (translations can be added with "|")
rmvInf <- function(txtSPS = character(0)) {
    ptnCF1 <- "^Any changes made to the working file"
    ptnCF2 <- "^The time now is"
    ptnDV1 <- "^Renaming has created two variables named"
    ptnDW1 <- "^Data written to "
    ptnDW2 <- "^\\d+ variables and \\d+ cases written\\."
    ptnDW3 <- "^Variable: "
    ptnOM1 <- "^Out of Memory"
    ptnOO1 <- "^File #\\d+$"
    ptnOO2 <- "^KEY: "

    # messages that are followed by a second line
    for (ptnMsg in list(c(ptnCF1, ptnCF2), c(ptnOO1, ptnOO2))) {
        lneMsg <- grep(ptnMsg[1], txtSPS)
        txtSPS <- dltLne(txtSPS, c(lneMsg, lneMsg[grepl(ptnMsg[2], txtSPS[lneMsg + 1])] + 1))
    }
    # "Data written to": followed by the number of variables and cases and by a list of variables
    for (lneDW in rev(grep(ptnDW1, txtSPS))) {
        lneEnd <- lneDW
        while (lneEnd < length(txtSPS) && grepl(paste0(ptnDW2, "|", ptnDW3), txtSPS[lneEnd + 1])) lneEnd <- lneEnd + 1
        txtSPS <- txtSPS[-(lneDW:lneEnd)]
    }
    # one-line-messages
    dltLne(txtSPS, grep(paste0(ptnOM1, "|", ptnDV1), txtSPS))
}

# merges adjacent lines of an error / warning (beginning with ">") into one line
mrgErr <- function(txtSPS = character(0)) {
    rleErr <- rle(grepl("^>", txtSPS))
    endErr <- cumsum(rleErr$lengths)
    bgnErr <- endErr - rleErr$lengths + 1
    kepLne <- rep(TRUE, length(txtSPS))
    for (i in which(rleErr$values & rleErr$lengths > 1)) {
        rngErr <- bgnErr[i]:endErr[i]
        txtSPS[rngErr[1]] <- paste(c(sub("\\.?$", ".", txtSPS[rngErr[1]]), sub("^>\\s*", "", txtSPS[rngErr[-1]])),
                                   collapse = " ")
        kepLne[rngErr[-1]] <- FALSE
    }

    txtSPS[kepLne]
}

# finds the (first line of the) command that caused an error: either via the name of the command, via the text that is
# given in the error message, or - if neither is given - the last line before the error that is not empty; 0 if not
# found
fndErr <- function(txtSPS = character(0), lneErr = 1) {
    crrErr <- txtSPS[lneErr]
    prvSPS <- toupper(txtSPS[seq_len(lneErr - 1)])
    lstEnd <- function(lneSel) if (length(lneSel) == 0) 0L else max(lneSel)
    if        (grepl("Command name: ", crrErr)) {
        namCmd <- toupper(strSpl(strSpl(crrErr, "Command name: ")[2], "\\.")[1])
        lstEnd(which(startsWith(prvSPS, namCmd)))
    } else if (grepl("(Text|Fehler.*Text): ", crrErr) && nzchar(strSpl(strSpl(crrErr, "Text: ")[2], "\\.")[1])) {
        lneTxt <- which(vapply(prvSPS,
                               function(x) grepl(toupper(strSpl(strSpl(crrErr, "Text: ")[2], "\\.")[1]), x, fixed = TRUE),
                               logical(1)))
        lstEnd(lneTxt[nzchar(prvSPS[lneTxt])])
    } else if (grepl("All the files in ", crrErr)) {
        lstEnd(which(startsWith(prvSPS, toupper(strSpl(strSpl(crrErr, "All the files in ")[2], " ")[1]))))
    } else {
        lstEnd(which(nzchar(prvSPS) & !startsWith(prvSPS, ">")))
    }
}

# handles errors and warnings: warnings are removed; if a command could not be executed, it is removed together with
# the error message; if an error / warning is unknown, an error is thrown (or the line is removed if rmvInv = TRUE)
hdlErr <- function(txtSPS = character(0), rmvInv = FALSE, fleSPV = "", fleLog = "") {
    # error messages: execution stopped / command not executed (the German message is an example for a translation)
    ptnEC <- paste0("Execution of this command stops\\.$|This command not executed\\.$|",
                    "Die Ausf\u00fchrung dieses Befehls wurde unterbrochen\\.$")
    # warnings and further messages that don't require to remove a command
    ptnWN <- paste0("^>Error .*Error when writing the dictionary to a new data file\\.$|^>Warning # \\d+|",
                    "^>Warning\\. Command name: |^>Specific symptom number: \\d+")
    fmtMsg <- function(crrMsg, crrTxt) {
        sprintf("\n\n%s:\nfleSPV = \"%s\"\nfleLog = \"%s\"\n\n%s\n\n", crrMsg, fleSPV, fleLog,
                paste0(crrTxt, collapse = "\n"))
    }

    txtSPS <- mrgErr(txtSPS)
    while (any(grepl("^>", txtSPS))) {
        lneErr <- max(grep("^>", txtSPS))
        if        (grepl(ptnEC, txtSPS[lneErr])) {
            lneCmd <- fndErr(txtSPS, lneErr)
            if (lneCmd == 0 || lneErr - lneCmd > 10) {
                if (!rmvInv) {
                    stop(fmtMsg("Error (execution stopped): preceding command not found or too far away",
                                txtSPS[lneErr]))
                }
                message("Removed (command not found): ", txtSPS[lneErr])
                txtSPS <- txtSPS[-lneErr]
                next
            }
            # if the command was interrupted by the error message, the rest of the command is removed as well
            lneEnd <- lneErr
            if (!any(grepl("\\.$", txtSPS[lneCmd:(lneErr - 1)]))) {
                while (lneEnd < length(txtSPS) && nzchar(txtSPS[lneEnd + 1]) && !grepl("^>", txtSPS[lneEnd + 1]) &&
                       !grepl(grcSPS, txtSPS[lneEnd + 1])) {
                    lneEnd <- lneEnd + 1
                    if (grepl("\\.$", txtSPS[lneEnd])) break
                }
            }
            txtSPS <- txtSPS[-(lneCmd:lneEnd)]
        } else if (grepl(ptnWN, txtSPS[lneErr])) {
            txtSPS <- txtSPS[-lneErr]
        } else if (rmvInv) {
            message("Removed (unknown error / warning): ", txtSPS[lneErr])
            txtSPS <- txtSPS[-lneErr]
        } else {
            stop(fmtMsg("Error / warning: Not yet implemented (use rmvInv = TRUE to remove it)", txtSPS[lneErr]))
        }
    }

    txtSPS
}

# the data file (.sav) that was used for an analysis is stored in binary files whose names end with
# "lightNotesData.bin" or "notesData.bin" (those contain the element called Notes, usually hidden, at the begin of each
# analysis); inside the files, we look for the string ".sav" followed by either 0 or 1 (the end of the file name),
# the begin of the file name is the 0 preceding the string
fndSAV <- function(fleSPV = "", lstZIP = character(0)) {
    fleSAV <- character(0)
    for (fleNte in grep("[0-9]+_(light)?[nN]otesData\\.bin$", lstZIP, value = TRUE)) {
        binNte <- rdZIP(fleSPV, fleNte)
        lngNte <- length(binNte)
        if (lngNte < 6) next
        savPos <- which(binNte[1:(lngNte - 4)] == charToRaw(".") & binNte[2:(lngNte - 3)] == charToRaw("s") &
                        binNte[3:(lngNte - 2)] == charToRaw("a") & binNte[4:(lngNte - 1)] == charToRaw("v") &
                       (binNte[5:lngNte] == as.raw(0) | binNte[5:lngNte] == as.raw(1)))
        if (length(savPos) == 0) next
        zrsPos <- which(binNte[seq_len(savPos[1])] == as.raw(0))
        bgnPos <- if (length(zrsPos) > 0) max(zrsPos) + 1 else 1
        fleSAV <- c(fleSAV, gsub("\\\\", "/", rawToChar(binNte[bgnPos:(savPos[1] + 3)])))
    }

    unique(fleSAV)
}

# ======================================================================================================================
# Cleaning of SPSS-syntax: remove comments, assemble commands that are spread over several lines, split lines with
# several commands, and expand abbreviated commands. The syntax is processed in the following steps (the functions
# are used both for syntax in .sps-files and for the log in .spv-files, where the lines with errors / warnings
# (beginning with ">") and empty lines are retained; they are handled by spv2sps):
# * rmvCmt: comments (lines beginning with "*" up to the next "." or empty line; "/* ... */"; "/* ..." up to the end)
# * joinCmd: commands that are spread over several lines
# * splCmd: lines with several commands
# * expCmd (mtcCmd): abbreviated commands (e.g. "FREQ" -> "FREQUENCIES")
# * chkQtd: check that quotation marks are closed
# ======================================================================================================================
clnSPS <- function(txtSPS = character(0)) {
    txtSPS <- gsub("\\s+", " ", trimws(txtSPS))
    # lines can be indented using "+" (e.g., in DO IF-structures)
    txtSPS <- sub("^\\+\\s*(?=[A-Za-z])", "", txtSPS, perl = TRUE)
    txtSPS <- joinCmd(rmvCmt(txtSPS))
    if (length(txtSPS) == 0) return(character(0))
    txtSPS <- as.character(unlist(lapply(txtSPS, splCmd), use.names = FALSE))
    # string concatenation ("abc" + "def")
    txtSPS <- gsub("([\"'])\\s*\\+\\s*\\1", "", txtSPS)
    txtSPS <- expCmd(txtSPS)
    chkQtd(txtSPS)

    gsub("\\s+\\.$", ".", txtSPS)
}

# cleans the syntax, removes empty lines, and checks that all lines are SPSS-commands that end with a "."
prpSPS <- function(txtSPS = character(0)) {
    txtSPS <- clnSPS(txtSPS)
    vldSPS(txtSPS[!grepl("^\\.?$", txtSPS)])
}

# reads SPSS-syntax from a file (.sps) and cleans it
getSPS <- function(fleSPS = "") {
    if (!utils::file_test("-f", fleSPS)) stop(sprintf("\"%s\" does not exist.", fleSPS))
    txtSPS <- readLines(fleSPS, warn = FALSE, encoding = "UTF-8")
    # files that are not stored as UTF-8 (typically from Windows) are assumed to be Latin-1
    txtSPS[!validUTF8(txtSPS)] <- iconv(txtSPS[!validUTF8(txtSPS)], from = "latin1", to = "UTF-8", sub = " ")

    prpSPS(txtSPS)
}

# checks that all lines are SPSS-commands and end with a "." (otherwise, an error is thrown or - if rmvInv is TRUE -
# the lines are removed)
vldSPS <- function(txtSPS = character(0), rmvInv = FALSE, crrCtx = "") {
    isVld <- grepl(grcSPS, txtSPS) & grepl("\\.$", txtSPS)
    if (!all(isVld)) {
        if (!rmvInv) {
            stop(sprintf(paste0("\n\nThe syntax contains commands that could not be parsed or that don't end ",
                                "with a \".\":\n%s\n\n%s\n\n"),
                         crrCtx, paste0(txtSPS[!isVld], collapse = "\n")))
        }
        message("Removed (not a valid SPSS-command): ", paste0(txtSPS[!isVld], collapse = " | "))
        txtSPS <- txtSPS[isVld]
    }

    txtSPS
}

# does a line begin with a SPSS command (either the full name or an abbreviation; the second pattern is for commands
# that stand alone in the line, i.e., that are not followed by a space)
isCmd <- function(inpLne = character(0)) {
    grepl(graSPS, inpLne, ignore.case = TRUE) | grepl(gsub("\\\\s\\+", "$", graSPS), inpLne, ignore.case = TRUE)
}

# removes comments
rmvCmt <- function(txtSPS = character(0)) {
    # inline comments: "/* ... */" or - if there is no "*/" - "/* ..." up to the end of the line
    orgSPS <- txtSPS
    txtSPS <- trimws(sub("\\s*/\\*.*$", "", gsub("\\s*/\\*.*?\\*/", "", txtSPS, perl = TRUE)))
    kepLne <- !(nzchar(orgSPS) & !nzchar(txtSPS))
    # comments with "*": up to the next line ending with "." (the next empty line or error ends it as well)
    outSPS <- character(0)
    inCmt <- FALSE
    for (crrLne in txtSPS[kepLne]) {
        if (!inCmt && grepl("^\\*", crrLne)) inCmt <- TRUE
        if (inCmt) {
            if (!nzchar(crrLne) || grepl("^>", crrLne)) {
                inCmt <- FALSE
                outSPS <- c(outSPS, crrLne)
            } else if (grepl("\\.$", crrLne)) {
                inCmt <- FALSE
            }
            next
        }
        outSPS <- c(outSPS, crrLne)
    }

    outSPS
}

# assembles commands that are spread over several lines (up to the line that ends with a "."); the following ends a
# command as well: an empty line, the begin of the next command, and the end of the syntax (in such case, the "." is
# added); lines with errors / warnings (">") don't end a command (and no "." is added) since the command might have been
# interrupted by an error message, which is handled by spv2sps
joinCmd <- function(txtSPS = character(0)) {
    outSPS <- character(0)
    i <- 1
    while (i <= length(txtSPS)) {
        crrLne <- txtSPS[i]
        i <- i + 1
        if (isCmd(crrLne) && !grepl("\\.$", crrLne)) {
            isTrm <- FALSE
            while (i <= length(txtSPS) && !grepl("^>", txtSPS[i])) {
                if (!nzchar(txtSPS[i]) || isCmd(txtSPS[i]) || grepl(grcSPS, txtSPS[i])) {
                    isTrm <- TRUE
                    break
                }
                crrLne <- paste(crrLne, txtSPS[i])
                i <- i + 1
                if (grepl("\\.$", crrLne)) break
            }
            if (!grepl("\\.$", crrLne) && (isTrm || i > length(txtSPS))) crrLne <- paste0(crrLne, ".")
        }
        outSPS <- c(outSPS, crrLne)
    }

    outSPS
}

# splits a line that contains several commands (e.g. "EXECUTE. COMPUTE a = 1."); the "." has to be outside of quotation
# marks and has to be followed by a command
splCmd <- function(crrLne = "") {
    if (!isCmd(crrLne) || !grepl("\\.\\s+\\S", crrLne)) return(crrLne)
    prtLne <- strsplit(qtdMap(crrLne, function(x) gsub("\\.\\s+(?=\\S)", ".\001", x, perl = TRUE)), "\001",
                       fixed = TRUE)[[1]]
    outLne <- prtLne[1]
    for (crrPrt in prtLne[-1]) {
        if (isCmd(crrPrt)) {
            outLne <- c(outLne, crrPrt)
        } else {
            outLne[length(outLne)] <- paste(outLne[length(outLne)], crrPrt)
        }
    }

    outLne
}

# replaces abbreviated commands (SPSS permits to abbreviate commands with the first three characters, or more if
# those are not unique) with the full name
expCmd <- function(txtSPS = character(0)) {
    for (i in which(isCmd(txtSPS) & !grepl(grcSPS, txtSPS))) {
        rplCmd <- mtcCmd(txtSPS[i])
        if (!is.null(rplCmd)) txtSPS[i] <- rplCmd
    }

    txtSPS
}

# finds the SPSS-command (in cmdSPS) that matches the beginning of a line: for each word of the line, the number of
# commands that begin with the words is reduced; NULL is returned if no command is found
mtcCmd <- function(inpLne = "") {
    wrdInp <- strsplit(inpLne, " ", fixed = TRUE)[[1]]
    wrdCmd <- strsplit(cmdSPS, " ", fixed = TRUE)
    mtcLst <- seq_along(cmdSPS)
    lngCmd <- 0
    for (k in seq_along(wrdInp)) {
        wrdCrr <- toupper(sub("\\.$", "", wrdInp[k]))
        nxtLst <- mtcLst[vapply(wrdCmd[mtcLst], function(x) length(x) >= k && startsWith(sub("\\.$", "", x[k]), wrdCrr),
                                logical(1))]
        if (length(nxtLst) == 0) break
        mtcLst <- nxtLst
        lngCmd <- k
    }
    if (lngCmd == 0) return(NULL)
    # only commands with the same number of words are matches; if there is a perfect match, it is preferred
    mtcLst <- mtcLst[lengths(wrdCmd[mtcLst]) == lngCmd]
    if (length(mtcLst) == 0) return(NULL)
    wrdUpp <- toupper(sub("\\.$", "", wrdInp[seq_len(lngCmd)]))
    prfLst <- mtcLst[vapply(wrdCmd[mtcLst], function(x) all(sub("\\.$", "", x) == wrdUpp), logical(1))]
    crrCmd <- cmdSPS[if (length(prfLst) > 0) prfLst[1] else mtcLst[1]]
    outCmd <- paste(c(crrCmd, wrdInp[-seq_len(lngCmd)]), collapse = " ")
    if (lngCmd == length(wrdInp) && !grepl("\\.$", crrCmd) && grepl("\\.$", inpLne)) outCmd <- paste0(outCmd, ".")

    outCmd
}

# checks that quotation marks in commands are closed
chkQtd <- function(txtSPS = character(0)) {
    lneBad <- which(isCmd(txtSPS) & grepl("[\"']", gsub("\"[^\"]*\"|'[^']*'", "", txtSPS)))
    if (length(lneBad) > 0) {
        stop(sprintf("\n\nMalformatted command (opens a quotation mark but doesn't close it):\n\n%s\n\n",
                     paste0(txtSPS[lneBad], collapse = "\n")))
    }

    invisible(TRUE)
}

# ======================================================================================================================
# Converts SPSS-syntax (either from a SPSS-syntax-file .sps or read from a SPSS-output-file .spv using spv2sps) into
# jamovi / jmv-syntax.
#
# crrSPS is a character vector with SPSS-commands (one command per element, each ending with "."; the format is the one
# that is returned from getSPS or spv2sps) and dtaFrm is the data set that the commands are applied to. runMsV
# indicates whether to run analyses even though there are variables missing; if the value is set to FALSE (default), the
# whole analysis is preceded by "#" which would cause it not to be evaluated; if the value is set to TRUE, only the
# variable that is not found in the data set is excluded and the analyses are conducted with the remaining variables
# (which will lead to results that are different from those originally conducted in SPSS). frcXfm is passed on to
# calculate_vars_omv (storing RECODE as jamovi "Transformed variable").
#
# The function returns a character vector with the jmv-analysis-function-calls (SPSS-commands are included as comments)
# and the data set (after the modifications through COMPUTE, RECODE, etc.) in the attribute "dataset".
#
# The conversion happens in two passes:
# [1] All modifications of the data set are carried out first: COMPUTE, RECODE, IF, DO IF, ... (consecutive commands
#     are collected and executed as a block, so that DO IF-structures can be handled) are executed with
#     calculate_vars_omv (and thereby with compute_omv and recode_omv), the value labels are assigned
#     (value_labels_omv), and SORT CASES is executed (only the last SORT CASES, unless commands that depend on the
#     order of the cases (N OF CASES, SAMPLE, $CASENUM, LAG, OFFSET, ROW) follow the earlier ones). These commands are
#     (as comments) at the beginning of the output. In this pass, also the cases selected by FILTER BY, N OF CASES, and
#     SAMPLE are determined (as conditions in jamovi-syntax). DELETE VARIABLES is executed after the analyses (the
#     variables are retained if they are used in analyses).
# [2] The analyses are converted into jmv-calls (see cnvAnl). jamovi has no equivalent for FILTER, SPLIT FILE, etc.
#     that applies to all analyses. The analyses that follow these commands therefore use variables that were
#     filtered using Computed variables (FILTER(variable, condition); see addSel): F01, F02, ... for the filters
#     (FILTER BY), S1, S2, ... for N OF CASES and SAMPLE, and the levels of the variables for SPLIT FILE (the analyses
#     are repeated for each level). The names of these variables consist of the name of the original variable and the
#     suffix. FILTER OFF and USE ALL, SPLIT FILE OFF, ... cause that the original variables are used again.
# Not (yet) implemented commands lead to a warning.
# ======================================================================================================================
sps2jmv <- function(crrSPS = character(0), dtaFrm = NULL, runMsV = FALSE, frcXfm = FALSE) {
    if (!is.character(crrSPS) || length(crrSPS) == 0) {
        stop("sps2jmv requires a character vector (crrSPS) with SPSS-commands (one command per element).")
    }
    chkDtF(dtaFrm)
    # "$" in SPSS variable names is not valid in jamovi: it is replaced with "_" (e.g., filter_$ -> filter__)
    names(dtaFrm) <- gsub("$", "_", names(dtaFrm), fixed = TRUE)
    crrSPS <- vapply(crrSPS, function(x) qtdMap(x, function(y) gsub("([A-Za-z0-9_.@])\\$", "\\1_", y)), character(1),
                     USE.NAMES = FALSE)

    # ==================================================================================================================
    # [1] modifications of the data set (comments for them are stored in trfLst, the conditions for selecting cases
    #     with FILTER BY, N OF CASES, and SAMPLE are stored in ctlLst, the variables to be deleted in delLst)
    # ==================================================================================================================
    kndSPS <- vapply(crrSPS, cmdKnd, character(1), USE.NAMES = FALSE)
    idxSPS <- seq_along(crrSPS)
    # SORT CASES is only executed if it is the last one or if commands that depend on the order of the cases follow
    srtPos <- which(kndSPS == "sort")
    rowDep <- grepl("^(N OF CASES|SAMPLE)\\s|^USE\\s+(FIRST|[0-9])|\\$CASENUM|\\b(LAG|OFFSET|ROW)\\s*\\(", crrSPS)
    # the original position of the cases (the cases are identified by it when selecting them with N OF CASES / SAMPLE)
    rowIds <- seq_len(nrow(dtaFrm))
    rowAlv <- rowIds
    trfLst <- vector("list", length(crrSPS))
    ctlLst <- vector("list", length(crrSPS))
    delLst <- vector("list", length(crrSPS))
    rnmLst <- list()
    i <- 1
    while (i <= length(crrSPS)) {
        crrCmd <- crrSPS[i]
        crrKnd <- kndSPS[i]
        if        (crrKnd == "calc") {
            # collect the block of commands that modify the data (DO IF-structures must not be torn apart)
            blkSyn <- character(0)
            dptIf  <- 0
            j <- i
            while (j <= length(crrSPS)) {
                if (kndSPS[j] == "calc") {
                    dptIf  <- dptIf + grepl("^DO IF\\s", crrSPS[j]) - grepl("^END IF", crrSPS[j])
                    blkSyn <- c(blkSyn, crrSPS[j])
                } else if (!(dptIf > 0 && kndSPS[j] == "ign")) {
                    break
                }
                j <- j + 1
            }
            if (dptIf != 0) {
                stop(sprintf(paste0("DO IF without END IF or other commands than COMPUTE, RECODE, IF, DO IF, ELSE IF, ",
                                    "ELSE, and END IF inside of DO IF (commands %d - %d):\n%s\n\n"),
                             i, j - 1, paste(c(blkSyn, crrSPS[j]), collapse = "\n")))
            }
            dtaFrm <- tryCatch(calculate_vars_omv(dtaInp = dtaFrm, crrSyn = blkSyn, frcXfm = frcXfm),
                               error = function(e) {
                                   stop(sprintf(paste0("The following SPSS-commands (commands %d - %d) could not be ",
                                                       "executed, the following analyses would be based on wrong ",
                                                       "data:\n%s\n\n%s\n"),
                                                i, j - 1, paste(blkSyn, collapse = "\n"), conditionMessage(e)),
                                        call. = FALSE)
                               })
            trfLst[[i]] <- c("", paste0("# SPSS: ", blkSyn))
            i <- j
            next
        } else if (crrKnd == "lbl") {
            # commands for labels (the labels of the filter variable don't matter); value labels are assigned using
            # value_labels_omv, errors and warnings are issued as warnings (and are noted in the output)
            trfLst[[i]] <- c("", paste0("# SPSS: ", crrCmd))
            if (grepl("filter__", crrCmd, fixed = TRUE)) {
                # not converted, no warning
            } else if (grepl("^VARIABLE (LABELS|LEVEL)\\s", crrCmd)) {
                # variable labels (label_vars_omv) and the measurement level (the type of the column)
                lblRes <- cptMsg(function() if (grepl("^VARIABLE LABELS", crrCmd)) lblVrs(dtaFrm, crrCmd) else
                                 lvlVrs(dtaFrm, crrCmd), dtaFrm)
                dtaFrm <- lblRes$val
                for (crrMsg in lblRes$msg) {
                    warning(sprintf("SPSS-command no. %d: %s", i, trimws(crrMsg)), call. = FALSE)
                }
                if (length(lblRes$msg) > 0) {
                    trfLst[[i]] <- c(trfLst[[i]], "# Not (or only partly) applied (see warnings).")
                }
            } else if (grepl("^(ADD )?VALUE LABELS\\s", crrCmd)) {
                lblMsg <- character(0)
                dtaFrm <- withCallingHandlers(
                    tryCatch(value_labels_omv(dtaInp = dtaFrm, crrSyn = crrCmd),
                             error = function(e) {
                                 lblMsg <<- c(lblMsg, conditionMessage(e))
                                 dtaFrm
                             }),
                    warning = function(w) {
                        lblMsg <<- c(lblMsg, conditionMessage(w))
                        invokeRestart("muffleWarning")
                    })
                for (crrMsg in lblMsg) {
                    warning(sprintf("SPSS-command no. %d: %s", i, trimws(crrMsg)), call. = FALSE)
                }
                if (length(lblMsg) > 0) {
                    trfLst[[i]] <- c(trfLst[[i]], "# The labels were not (or only partly) applied (see warnings).")
                }
            } else {
                warning(sprintf("SPSS-command no. %d not converted: %s", i, crrCmd), call. = FALSE)
            }
        } else if (crrKnd == "sort") {
            trfLst[[i]] <- c("", paste0("# SPSS: ", crrCmd))
            srtVar <- srtCmd(crrCmd, names(dtaFrm))
            nxtPos <- srtPos[srtPos > i][1]
            if (is.null(srtVar)) {
                warning(sprintf("SORT CASES no. %d could not be executed (variable(s) not found).", i), call. = FALSE)
                trfLst[[i]] <- c(trfLst[[i]], "# Not executed: variable(s) not found in the data set.")
            } else if (is.na(nxtPos) || any(rowDep & idxSPS > i & idxSPS < nxtPos)) {
                dtaFrm[, ".rowIdn"] <- rowIds
                dtaFrm <- sort_omv(dtaInp = dtaFrm, varSrt = srtVar)
                rowIds <- dtaFrm[, ".rowIdn"]
                dtaFrm[, ".rowIdn"] <- NULL
            } else {
                lstPos <- srtPos[length(srtPos)]
                trfLst[[i]] <- c(trfLst[[i]],
                                 sprintf("# Not executed: the data set is sorted later (command no. %d: %s),", lstPos,
                                         sub("\\.$", "", crrSPS[lstPos])),
                                 "# which determines the order of the cases.")
            }
        } else if (crrKnd == "delete") {
            trfLst[[i]] <- c("", paste0("# SPSS: ", crrCmd))
            delVar <- strSpl(sub("\\.$", "", sub("^DELETE VARIABLES", "", crrCmd)), "\\s+")
            delVar <- fixVar(delVar, crrCmd, names(dtaFrm))
            delLst[[i]] <- delVar[!grepl("^#", delVar)]
        } else if (crrKnd == "filter" && grepl("^FILTER BY", crrCmd)) {
            # the condition is the formula of the filter variable (if it is a Computed variable, e.g.: COMPUTE
            # filter_$ = (x > 5)), otherwise it is derived from the variable (see fltCnd)
            fltVar <- fixVar(trimws(sub("\\.$", "", sub("^FILTER BY", "", crrCmd))), crrCmd, names(dtaFrm))
            fltFml <- if (length(fltVar) == 1 && !grepl("^#", fltVar)) attr(dtaFrm[, fltVar], "formula") else NULL
            fltRes <- if (length(fltVar) != 1 || grepl("^#", fltVar)) {
                NULL
            } else if (is.character(fltFml) && length(fltFml) == 1 && nzchar(fltFml)) {
                fltFml
            } else {
                fltCnd(dtaFrm, fltVar)
            }
            ctlLst[[i]] <- list(typ = "F", cnd = fltRes)
        } else if (crrKnd == "filter" && grepl("^USE\\s", crrCmd) && !grepl("^USE\\s+ALL", crrCmd)) {
            # USE n THRU m: like N OF CASES, but the other cases are not removed (USE ALL makes them available again)
            useRes <- useCmd(crrCmd, rowIds, rowAlv, any(grepl("^DATE\\s", crrSPS)))
            if (is.null(useRes)) {
                warning(sprintf("SPSS-command no. %d could not be converted (time series are not supported): %s", i,
                                crrCmd), call. = FALSE)
            } else {
                ctlLst[[i]] <- list(typ = "S", ids = useRes$ids, txt = useRes$txt)
            }
        } else if (crrKnd == "rows") {
            rowRes <- rowCmd(crrCmd, rowIds, rowAlv)
            if (is.null(rowRes)) {
                warning(sprintf("SPSS-command no. %d could not be converted: %s", i, crrCmd), call. = FALSE)
            } else {
                rowAlv <- rowRes$ids
                ctlLst[[i]] <- list(typ = "S", ids = rowRes$ids, txt = rowRes$txt)
            }
        } else if (crrKnd == "rnm") {
            trfLst[[i]] <- c("", paste0("# SPSS: ", crrCmd))
            rnmDef <- rnmPrs(crrCmd, crrCmd, names(dtaFrm))
            if (is.null(rnmDef)) {
                trfLst[[i]] <- c(trfLst[[i]], "# Not executed (see warnings).")
            } else {
                dtaFrm <- rnmFrm(dtaFrm, rnmDef$old, rnmDef$new)
                rnmLst[[length(rnmLst) + 1]] <- list(idx = i, old = rnmDef$old, new = rnmDef$new)
                trfLst[[i]] <- c(trfLst[[i]], "# The names in the analyses before this command are adapted.")
            }
        } else if (crrKnd == "srv") {
            trfLst[[i]] <- c("", paste0("# SPSS: ", crrCmd))
            srvRes <- srvVrs(dtaFrm, crrCmd)
            if (is.null(srvRes)) trfLst[[i]] <- c(trfLst[[i]], "# Not executed (see warnings).") else dtaFrm <- srvRes
        } else if (crrKnd == "agg" || crrKnd == "rpl") {
            trfLst[[i]] <- c("", paste0("# SPSS: ", crrCmd))
            aggRes <- if (crrKnd == "agg" && aggMde(crrCmd) == "ADDVARIABLES") aggSPS(dtaFrm, crrCmd) else NULL
            if (is.null(aggRes)) {
                if (crrKnd == "rpl" || aggMde(crrCmd) != "ADDVARIABLES") {
                    warning(sprintf(paste("SPSS-command no. %d replaces the data set or writes a file: only converted",
                                          "by spss_to_omv (not by sps2jmv)."), i), call. = FALSE)
                }
                trfLst[[i]] <- c(trfLst[[i]], "# Not executed.")
            } else {
                dtaFrm <- aggRes$dta
                trfLst[[i]] <- c(trfLst[[i]], aggRes$cmt)
            }
        }
        i <- i + 1
    }

    # the suffixes for the selection of cases: F01, F02, ... for the (different) filters, and S1, S2, ... for
    # N OF CASES and SAMPLE (the number of digits depends on how many are there)
    fltKey <- unique(unlist(lapply(ctlLst, function(x) if (identical(x$typ, "F")) x$cnd)))
    fltWdt <- as.integer(max(2, nchar(length(fltKey))))
    smpIdx <- which(vapply(ctlLst, function(x) identical(x$typ, "S"), logical(1)))

    # ==================================================================================================================
    # [2] the analyses (and the commands that select cases)
    # ==================================================================================================================
    anlLne <- character(0)
    # the selection of cases that is currently active, either NULL or a list with a suffix (tag) and a condition (cnd)
    selFlt <- NULL
    selSmp <- NULL
    # the levels of the variables used for SPLIT FILE (a list with a suffix, a condition, and a description)
    splLst <- NULL
    for (i in idxSPS) {
        crrCmd <- crrSPS[i]
        crrKnd <- kndSPS[i]
        # commands before RENAME VARIABLES use the new names (all modifications of the data are carried out first)
        if (crrKnd %in% c("anl", "split")) crrCmd <- mapRnm(crrCmd, rnmLst, i)
        if (crrKnd == "anl" && !identical(crrCmd, crrSPS[i])) {
            anlLne <- c(anlLne, "", "# The names of the variables are adapted to a later RENAME VARIABLES.")
        }
        if        (crrKnd %in% c("calc", "lbl", "sort", "delete", "agg", "rnm", "srv", "rpl")) {
            # already processed in [1] (and noted in the comments at the beginning)
            next
        } else if (crrKnd == "ign") {
            anlLne <- c(anlLne, "", paste0("# SPSS: ", crrCmd))
        } else if (crrKnd == "split") {
            anlLne <- c(anlLne, "", paste0("# SPSS: ", crrCmd))
            splLst <- NULL
            if (grepl("^SPLIT FILE OFF", crrCmd)) {
                anlLne <- c(anlLne, "# The analyses below are no longer split.")
                next
            }
            splVar <- strSpl(sub("\\.$", "", sub("^SPLIT FILE\\s+((LAYERED|SEPARATE)\\s+)?BY\\s+", "", crrCmd)), "\\s+")
            splVar <- fixVar(splVar, crrCmd, names(dtaFrm))
            if (length(splVar) == 0 || any(grepl("^#", splVar))) {
                warning(sprintf("SPLIT FILE (no. %d) could not be converted: the analyses below are NOT split.", i),
                        call. = FALSE)
                anlLne <- c(anlLne, "# Variable(s) not found: the analyses below are not split.")
            } else {
                splLst <- splCmb(dtaFrm, splVar)
                if (length(splLst) == 0) splLst <- NULL
                anlLne <- c(anlLne, "# jamovi has no split-file. The analyses below are repeated for each level (each",
                            paste("# combination of levels) of", paste(splVar, collapse = ", "), "with variables that"),
                            "# are filtered using FILTER (the suffix is the level).")
            }
        } else if (crrKnd == "filter") {
            anlLne <- c(anlLne, "", paste0("# SPSS: ", crrCmd))
            if (grepl("^(FILTER OFF|USE ALL)", crrCmd)) {
                selFlt <- NULL
                if (grepl("^USE ALL", crrCmd)) selSmp <- NULL
                anlLne <- c(anlLne, "# The analyses below use the original variables again.")
            } else if (grepl("^FILTER BY", crrCmd)) {
                fltTxt <- ctlLst[[i]]$cnd
                if (is.null(fltTxt)) {
                    warning(sprintf("The filter no. %d could not be converted, the analyses are NOT filtered.", i),
                            call. = FALSE)
                    selFlt <- NULL
                    anlLne <- c(anlLne, "# The filter variable was not found or has an unsupported type: not applied.")
                } else {
                    selFlt <- list(tag = sprintf("F%0*d", fltWdt, match(fltTxt, fltKey)),
                                   cnd = mapRnm(fltTxt, rnmLst, i))
                    anlLne <- c(anlLne, selTxt(selFlt, "filtered"))
                }
            } else if (is.null(ctlLst[[i]])) {
                anlLne <- c(anlLne, "# Not converted (see warnings): the analyses below don't honour this command.")
            } else {
                # USE n THRU m replaces the filter (FILTER BY) and is handled like N OF CASES
                selFlt <- NULL
                selSmp <- list(tag = sprintf("S%0*d", as.integer(nchar(length(smpIdx))), match(i, smpIdx)),
                               cnd = rowFml(match(ctlLst[[i]]$ids, rowIds)))
                anlLne <- c(anlLne, paste0("# ", ctlLst[[i]]$txt), selTxt(selSmp, "restricted to the selected cases"))
            }
        } else if (crrKnd == "rows") {
            anlLne <- c(anlLne, "", paste0("# SPSS: ", crrCmd))
            if (is.null(ctlLst[[i]])) {
                anlLne <- c(anlLne, "# Not converted (see warnings): the analyses below don't honour this command.")
            } else {
                smpCnd <- rowFml(match(ctlLst[[i]]$ids, rowIds))
                smpWdt <- as.integer(nchar(length(smpIdx)))
                selSmp <- list(tag = sprintf("S%0*d", smpWdt, match(i, smpIdx)), cnd = smpCnd)
                anlLne <- c(anlLne, paste0("# ", ctlLst[[i]]$txt), selTxt(selSmp, "restricted to the selected cases"))
            }
        } else if (crrKnd == "anl") {
            selLst <- Filter(Negate(is.null), list(selFlt, selSmp))
            for (k in seq_len(max(length(splLst), 1))) {
                crrSel <- c(selLst, if (!is.null(splLst)) list(splLst[[k]]))
                # the warnings are only issued once (not for each level)
                if (k == 1) {
                    anlRes <- cnvAnl(crrCmd, dtaFrm, crrSel, runMsV, i)
                } else {
                    anlRes <- suppressWarnings(cnvAnl(crrCmd, dtaFrm, crrSel, runMsV, i))
                }
                dtaFrm <- attr(anlRes, "dataset")
                anlPfx <- attr(anlRes, "prefix")
                anlRes <- as.vector(anlRes)
                anlRst <- anlRes[seq_along(anlRes) > anlPfx]
                if (is.null(splLst) || length(anlRst) == 0) {
                    anlLne <- c(anlLne, anlRes)
                    break
                }
                anlLne <- c(anlLne, if (k == 1) anlRes[seq_along(anlRes) <= anlPfx] else "",
                            paste0("# SPLIT FILE: ", splLst[[k]]$txt), anlRst)
            }
        } else {
            warning(sprintf("SPSS-command no. %d is not (yet) implemented: %s", i, crrCmd), call. = FALSE)
            anlLne <- c(anlLne, "", paste0("# SPSS: ", crrCmd), "# This SPSS-command is not (yet) implemented.")
        }
    }

    # DELETE VARIABLES is executed after the analyses (variables that are used in analyses or in the formulas of
    # Computed variables are retained)
    for (i in which(!vapply(delLst, is.null, logical(1)))) {
        usdTxt <- paste(c(anlLne[!grepl("^#", anlLne)], unlist(lapply(dtaFrm, attr, "formula"))), collapse = " ")
        usdTkn <- unlist(regmatches(usdTxt, gregexpr("[A-Za-z0-9_.@]+|`[^`]+`", usdTxt)))
        usdTkn <- gsub("`", "", usdTkn, fixed = TRUE)
        delNme <- mapNme(delLst[[i]], rnmLst, i)
        keepVr <- delNme[delNme %in% usdTkn]
        delVar <- setdiff(delNme, keepVr)
        if (length(keepVr) > 0) {
            trfLst[[i]] <- c(trfLst[[i]],
                             paste("# Not deleted (they are used in analyses):", paste(keepVr, collapse = ", ")))
        }
        dtaFrm <- selCol(dtaFrm, setdiff(names(dtaFrm), delVar))
    }

    # clean up the output vector: remove empty first and last lines, and adjacent duplicate lines
    outJMV <- rmvDup(c(unlist(trfLst), anlLne))
    outJMV <- outJMV[cumsum(nzchar(outJMV)) > 0]
    while (length(outJMV) > 0 && !nzchar(outJMV[length(outJMV)])) outJMV <- outJMV[-length(outJMV)]
    attr(outJMV, "dataset") <- dtaFrm

    outJMV
}

# the comment that describes which variables the following analyses use (for FILTER BY, N OF CASES, and SAMPLE)
selTxt <- function(crrSel = NULL, txtSel = "") {
    c(sprintf("# The analyses below use variables that are %s (Computed variables with the suffix _%s):",
              txtSel, crrSel$tag),
      sprintf("# <variable>_%s = FILTER(<variable>, %s)", crrSel$tag, crrSel$cnd))
}

# the type of a command: calc - modifies the data via calculate_vars_omv; ign - ignored (no influence on the data or the
# analyses); lbl - labels, levels, etc. (not converted); rows - N OF CASES and SAMPLE; split, filter, delete, sort - see
# sps2jmv; rnm, srv - RENAME / SORT VARIABLES; rpl - MATCH FILES, ADD FILES, CASESTOVARS, VARSTOCASES; agg - AGGREGATE
# (see splAgg, rplSPS); anl - analysis
cmdKnd <- function(crrCmd = "") {
    if        (grepl("^(COMPUTE|RECODE|DO IF|ELSE IF)\\s|^IF\\s*\\(|^(ELSE|END IF)\\.", crrCmd)) {
        "calc"
    } else if (grepl(paste0("^(EXECUTE|COMMENT|TITLE|SUBTITLE|SET|DATASET|PRESERVE|RESTORE|CACHE|FORMATS|SAVE|GET|",
                            "NEW FILE|FINISH|OUTPUT|DISPLAY|SHOW|ECHO|VARIABLE WIDTH|VARIABLE ALIGNMENT|",
                            "VARIABLE ROLE|INCLUDE|INSERT)(\\s|\\.|$)"), crrCmd)) {
        "ign"
    } else if (grepl("^(VARIABLE LABELS|VALUE LABELS|ADD VALUE LABELS|VARIABLE LEVEL|MISSING VALUES|NUMERIC|STRING)\\s",
                     crrCmd)) {
        "lbl"
    } else if (grepl("^SPLIT FILE", crrCmd)) {
        "split"
    } else if (grepl("^(N OF CASES|SAMPLE)\\s", crrCmd)) {
        "rows"
    } else if (grepl("^(FILTER|USE)(\\s|\\.)", crrCmd)) {
        "filter"
    } else if (grepl("^DELETE VARIABLES\\s", crrCmd)) {
        "delete"
    } else if (grepl("^SORT CASES\\s", crrCmd)) {
        "sort"
    } else if (grepl("^RENAME VARIABLES(\\s|\\.|$)", crrCmd)) {
        "rnm"
    } else if (grepl("^SORT VARIABLES(\\s|\\.|$)", crrCmd)) {
        "srv"
    } else if (grepl("^(MATCH FILES|ADD FILES|CASESTOVARS|VARSTOCASES)(\\s|\\.|$)", crrCmd)) {
        "rpl"
    } else if (grepl("^AGGREGATE(\\s|\\.|$)", crrCmd)) {
        "agg"
    } else if (grepl(grpAnl, crrCmd)) {
        "anl"
    } else {
        "other"
    }
}

# the (jamovi-)condition for restricting the analyses to the cases that are selected by a filter variable (SPSS: all
# cases for which the variable is not 0 and not missing; the lowest level of a factor stands for 0), NULL if it can't be
# done
fltCnd <- function(dtaFrm = NULL, fltVar = "") {
    crrCol <- dtaFrm[, fltVar]
    if        (is.numeric(crrCol) || is.logical(crrCol)) {
        paste0(fmtNme(fltVar), " != 0")
    } else if (is.factor(crrCol)) {
        # the level with the code 0 (attribute "values"), otherwise the lowest level
        crrPos <- if (length(attr(crrCol, "values")) == nlevels(crrCol)) match(0, attr(crrCol, "values")) else 1
        paste0(fmtNme(fltVar), " != \"", levels(crrCol)[ifelse(is.na(crrPos), 1, crrPos)], "\"")
    } else {
        NULL
    }
}

# N OF CASES n (the first n cases) and SAMPLE p / SAMPLE n FROM m (a random sample of the proportion p of the cases /
# of n of the first m cases): returns the selected cases (ids: the original positions of the cases, in the order of the
# data) and a description (txt); crrIds are all cases (in the order of the data) and crrAlv are the cases that are
# still selected by earlier commands of this kind; NULL if the command can't be converted
rowCmd <- function(crrCmd = "", crrIds = integer(0), crrAlv = integer(0)) {
    crrAlv <- crrIds[crrIds %in% crrAlv]
    crrPrm <- trimws(sub("\\.$", "", sub("^(N OF CASES|SAMPLE)\\s+", "", crrCmd)))
    if (grepl("^N OF CASES", crrCmd)) {
        numRow <- suppressWarnings(as.integer(sub("\\s.*$", "", crrPrm)))
        if (is.na(numRow) || numRow < 0) return(NULL)
        numRow <- min(numRow, length(crrAlv))

        return(list(ids = crrAlv[seq_len(numRow)],
                    txt = sprintf("N OF CASES: the first %d cases are selected.", numRow)))
    }
    if (grepl("\\sFROM\\s", crrPrm)) {
        numPrm <- suppressWarnings(as.integer(strSpl(crrPrm, "\\s+FROM\\s+")))
        if (length(numPrm) != 2 || anyNA(numPrm) || any(numPrm < 0)) return(NULL)
        crrAlv <- crrAlv[seq_len(min(numPrm[2], length(crrAlv)))]
        numRow <- min(numPrm[1], length(crrAlv))
    } else {
        prpRow <- suppressWarnings(as.numeric(crrPrm))
        if (is.na(prpRow) || prpRow <= 0 || prpRow >= 1) return(NULL)
        numRow <- round(prpRow * length(crrAlv))
    }
    smpIds <- crrAlv[sort(sample.int(length(crrAlv), numRow))]

    list(ids = smpIds, txt = sprintf(paste("SAMPLE: a random sample of %d cases was drawn (during the conversion), the",
                                           "cases are selected via their row number; SPSS draws a different sample."),
                                     numRow))
}

# the condition for selecting rows (positions): ROW() <= n for the first n rows; otherwise, ranges of rows (consecutive
# rows, e.g., ROW() >= 9 and ROW() <= 20), linked with "or", or MATCH(ROW(), ...) - whichever is shorter (ranges are
# shorter for rows in a few blocks, e.g., after sorting; MATCH is shorter for scattered rows, e.g., from SAMPLE)
rowFml <- function(crrPos = integer(0)) {
    crrPos <- sort(unique(crrPos))
    if (identical(as.integer(crrPos), seq_along(crrPos))) return(sprintf("ROW() <= %d", length(crrPos)))

    mtcFml <- sprintf("MATCH(ROW(), %s)", paste(crrPos, collapse = ", "))
    # blocks of consecutive rows
    endPos <- c(which(diff(crrPos) != 1), length(crrPos))
    bgnPos <- c(1, endPos[-length(endPos)] + 1)
    rngFml <- ifelse(crrPos[endPos] == crrPos[bgnPos], sprintf("ROW() == %d", crrPos[bgnPos]),
                     sprintf("ROW() >= %d and ROW() <= %d", crrPos[bgnPos], crrPos[endPos]))
    if (length(rngFml) > 1) rngFml <- ifelse(grepl(" and ", rngFml, fixed = TRUE), paste0("(", rngFml, ")"), rngFml)
    rngFml <- paste(rngFml, collapse = " or ")

    if (nchar(rngFml) < nchar(mtcFml)) rngFml else mtcFml
}

# the levels (or the combinations of levels) of the variables for SPLIT FILE: a list that contains for each of them the
# suffix for the variable (tag), the condition (cnd; jamovi-syntax), and a description (txt)
splCmb <- function(dtaFrm = NULL, splVar = character(0)) {
    cmbFrm <- unique(dtaFrm[stats::complete.cases(dtaFrm[, splVar, drop = FALSE]), splVar, drop = FALSE])
    cmbFrm <- cmbFrm[do.call(order, lapply(cmbFrm, function(x) if (is.factor(x)) as.integer(x) else x)), , drop = FALSE]
    fmtLvl <- function(crrVlu) {
        if (is.numeric(crrVlu)) format(crrVlu, scientific = FALSE, trim = TRUE) else as.character(crrVlu)
    }
    lapply(seq_len(nrow(cmbFrm)), function(j) {
        lvlTxt <- vapply(splVar, function(x) fmtLvl(cmbFrm[, x][j]), character(1))
        lvlCnd <- ifelse(vapply(splVar, function(x) is.numeric(cmbFrm[, x]), logical(1)), lvlTxt,
                         paste0("\"", gsub("\"", "\\\\\"", lvlTxt), "\""))
        list(tag = gsub("^_+|_+$", "", gsub("[^[:alnum:]]+", "_", paste(lvlTxt, collapse = "_"))),
             cnd = paste(sprintf("%s == %s", fmtNme(splVar), lvlCnd), collapse = " and "),
             txt = paste(sprintf("%s = %s", splVar, lvlTxt), collapse = ", "))
    })
}

# adds the variables (crrVar) filtered with the selection (selCmp: a list with components that contain a suffix (tag)
# and a condition (cnd; jamovi-syntax)) to the data set as Computed variables: <variable>_<suffix> = FILTER(<variable>,
# <condition>) (if there are several components, their suffixes are combined, and the conditions linked with "and").
# An existing variable with the same name is re-used if it contains the same formula (otherwise a number is added).
# Returns a list with the data set (dta), the names of the new variables (nme), and comments (cmt) or NULL if the
# variables could not be created
addSel <- function(dtaFrm = NULL, crrVar = character(0), selCmp = list(), crrCmd = "") {
    selTag <- paste(vapply(selCmp, function(x) x$tag, character(1)), collapse = "_")
    selCnd <- vapply(selCmp, function(x) x$cnd, character(1))
    selCnd <- if (length(selCnd) == 1) selCnd else paste0("(", selCnd, ")", collapse = " and ")
    nmeNew <- character(0)
    cmtNew <- character(0)
    for (crrNme in crrVar) {
        fmlTxt <- sprintf("FILTER(%s, %s)", fmtNme(crrNme), selCnd)
        tmpFrm <- tryCatch(compute_omv(dtaInp = dtaFrm, crrSyn = paste0("jmvSelTmp = ", fmlTxt)),
                           error = function(e) NULL)
        if (is.null(tmpFrm)) {
            warning(sprintf("The variable %s could not be filtered with the condition %s (%s).", crrNme, selCnd,
                            crrCmd), call. = FALSE)
            return(NULL)
        }
        newCol <- tmpFrm[, "jmvSelTmp"]
        newFml <- attr(newCol, "formula")
        j <- 1
        repeat {
            tgtNme <- paste0(crrNme, "_", selTag, if (j > 1) paste0("_", j))
            if (!(tgtNme %in% names(dtaFrm))) break
            if (is.null(newFml)) {
                if (identical(as.vector(dtaFrm[, tgtNme]), as.vector(newCol))) break
            } else {
                if (identical(attr(dtaFrm[, tgtNme], "formula"), newFml)) break
            }
            j <- j + 1
        }
        if (!(tgtNme %in% names(dtaFrm))) {
            dtaFrm[, tgtNme] <- newCol
            cmtNew <- c(cmtNew, sprintf("# Computed variable: %s = %s", tgtNme, fmlTxt))
            if (all(is.na(newCol))) {
                warning(sprintf("The condition for selecting cases (%s) selects no cases (%s).", selCnd, crrCmd),
                        call. = FALSE)
            }
        }
        nmeNew <- c(nmeNew, tgtNme)
    }

    list(dta = dtaFrm, nme = nmeNew, cmt = cmtNew)
}

# SORT CASES BY a (D) b (A): returns the variables for srtFrm (descending order: "-" in front of the name)
srtCmd <- function(crrCmd = "", allVar = character(0)) {
    srtTkn <- strSpl(gsub("\\(", " (", sub("\\.$", "", sub("^SORT CASES BY", "", crrCmd))), "\\s+")
    srtVar <- character(0)
    for (crrTkn in srtTkn) {
        if (!grepl("^\\([AaDd]\\)$", crrTkn)) {
            srtVar <- c(srtVar, crrTkn)
        } else if (grepl("^\\([Dd]\\)$", crrTkn) && length(srtVar) > 0) {
            srtVar[length(srtVar)] <- paste0("-", srtVar[length(srtVar)])
        }
    }
    fixSrt <- fixVar(sub("^-", "", srtVar), crrCmd, allVar)
    if (length(srtVar) == 0 || length(fixSrt) != length(srtVar) || any(grepl("^#", fixSrt))) return(NULL)

    paste0(ifelse(grepl("^-", srtVar), "-", ""), fixSrt)
}

# ======================================================================================================================
# Conversion of analyses: cnvAnl splits the command, determines the type of the analysis (typAnl), extracts the
# variables (getVar), calls the converter for the type of analysis (cnv...) that returns a list with the jmv-function
# (fnc), its arguments (arg), comments (cmt), and a condition for selecting cases (flt; e.g., the groups that are
# compared), and finally assembles the jmv-command.
# ======================================================================================================================
cnvAnl <- function(crrCmd = "", dtaFrm = NULL, selLst = list(), runMsV = FALSE, lneNmb = NA) {
    hdrLne <- c("", paste0("# SPSS: ", crrCmd))
    # the result: the lines, the data set (it may have obtained variables that are filtered; see addSel), and the
    # number of lines at the beginning that describe the command (header and comments)
    rtnAnl <- function(inpLne = character(0), nmbPfx = length(inpLne)) {
        structure(inpLne, dataset = dtaFrm, prefix = nmbPfx)
    }
    crrSPS <- spSub(crrCmd)
    crrTyp <- typAnl(crrSPS)
    if (crrTyp$id != "ukn" && !hasPkg("jmv")) stop("Converting analyses requires the package jmv.")
    selCmt <- character(0)
    if (crrTyp$id != "ukn") {
        crrVar <- getVar(crrSPS, dtaFrm)
        # 0 - no missing variables; 1 - missing variables, but run analyses with those variables excluded;
        # 2 - missing variables, do not run analyses including such variables (the analysis is commented out)
        crrMsV <- chkMsV(crrVar, runMsV)
        if (crrMsV == 1) crrVar <- lapply(crrVar, function(x) x[!grepl("^#", x)])
        if (crrMsV == 2) crrVar <- lapply(crrVar, function(x) if (!is.null(x)) gsub("^#", "", x))
        crrNmV <- vapply(crrVar, length, integer(1))
        # at least one of the variable categories has to contain variables
        if (all(crrNmV == 0)) {
            warning(sprintf("SPSS-command no. %s: none of the variables is available: %s", lneNmb, crrCmd),
                    call. = FALSE)
            return(rtnAnl(c(hdrLne, "# None of the variables of this analysis is contained in the data set.")))
        }
        cnvFnc <- function(inpVar = list()) {
            switch(crrTyp$id,
                   dsc = , exm = , frq = , grp = , mns = , kst = cnvDsc(crrSPS, inpVar, crrTyp$id),
                   tti = , mwt = , ttp = , wcp = , tt1 = cnvTtt(crrSPS, inpVar, crrTyp$id, dtaFrm),
                   onw = , uni = , grm = cnvAnv(crrSPS, inpVar, crrTyp$id, crrNmV),
                   cor = , ncr = , scp = , reg = cnvCor(crrSPS, inpVar, crrTyp$id, dtaFrm),
                   crs = cnvCrs(crrSPS, inpVar))
        }
        # the converters can issue warnings: they are collected, so that they are only issued once (see below)
        cnvRun <- function(inpVar = list()) {
            wrnLst <- character(0)
            cnvOut <- withCallingHandlers(cnvFnc(inpVar), warning = function(w) {
                wrnLst <<- c(wrnLst, conditionMessage(w))
                invokeRestart("muffleWarning")
            })
            list(res = cnvOut, wrn = wrnLst)
        }
        cnvOut <- cnvRun(crrVar)
        cnvRes <- cnvOut$res
        wrnLst <- cnvOut$wrn

        # the data: either the original variables or - if cases are selected (FILTER, N OF CASES, SAMPLE, SPLIT FILE)
        # and / or the groups are selected (e.g., T-TEST GROUPS=g(1 2)) - the variables filtered using FILTER (jamovi
        # has no equivalent of subset): the dependent variables (and for the selection of groups also the other ones)
        # are replaced by the filtered variables, and the converter is run again
        if (!is.null(cnvRes) && crrMsV < 2 && (length(selLst) > 0 || nzchar(cnvRes$flt))) {
            selCmp <- c(selLst, if (nzchar(cnvRes$flt)) list(list(tag = "G", cnd = cnvRes$flt)))
            mapCat <- if (nzchar(cnvRes$flt)) 1:3 else c(1, if (crrTyp$id %in% c("ttp", "wcp", "cor", "ncr", "scp")) 3)
            newVar <- crrVar
            newCmt <- character(0)
            for (k in mapCat) {
                if (length(crrVar[[k]]) == 0) next
                selRes <- addSel(dtaFrm, crrVar[[k]], selCmp, crrCmd)
                if (is.null(selRes)) {
                    newVar <- NULL
                    break
                }
                dtaFrm <- selRes$dta
                newVar[[k]] <- selRes$nme
                newCmt <- c(newCmt, selRes$cmt)
            }
            newOut <- if (is.null(newVar)) NULL else cnvRun(newVar)
            if (is.null(newOut) || is.null(newOut$res)) {
                warning(sprintf(paste("SPSS-command no. %s: the selection of cases could not be applied, the analysis",
                                      "is NOT filtered."), lneNmb), call. = FALSE)
                selCmt <- "# The selection of cases (see above) could not be applied: the analysis is NOT filtered."
            } else {
                crrVar <- newVar
                cnvRes <- newOut$res
                wrnLst <- unique(c(wrnLst, newOut$wrn))
                selCmt <- newCmt
            }
        }
        for (crrWrn in wrnLst) warning(crrWrn, call. = FALSE)
        if (is.null(cnvRes)) {
            crrTyp <- list(id = "ukn", fnc = "", msg = "combination of variables / options")
        } else {
            msvRes <- cnvMsV(crrSPS, crrTyp$id, cnvRes$arg, crrVar)
            cnvRes$arg <- msvRes$arg
            cnvRes$cmt <- c(cnvRes$cmt, msvRes$cmt)
        }
    }
    if (crrTyp$id == "ukn") {
        warning(sprintf("SPSS-command no. %s is not (yet) converted: %s", lneNmb, crrCmd), call. = FALSE)
        return(rtnAnl(c(hdrLne, "# This SPSS-command is not (yet) converted.",
                 if (nzchar(crrTyp$fnc)) paste("# jamovi: the analysis is available as", crrTyp$fnc),
                 if (nzchar(crrTyp$msg)) paste("#", crrTyp$msg))))
    }

    crrArg <- c(list(data = rawTxt("data")), rmvDfl(cnvRes$arg, cnvRes$fnc))
    crrJMV <- paste0(cnvRes$fnc, "(", paste(names(crrArg), "=", vapply(crrArg, dpsVal, character(1)), collapse = ", "),
                     ")")
    cmtLne <- getCmt(crrMsV, crrSPS, cnvRes$cmt)

    rtnAnl(c(hdrLne, cmtLne, selCmt, paste0(if (crrMsV > 1) "# ", crrJMV)), length(hdrLne) + length(cmtLne))
}

# splits a command into the command and its subcommands: "/" outside of quotation marks (the "." is removed)
spSub <- function(crrCmd = "") {
    crrCmd <- qtdMap(trimws(sub("\\.$", "", crrCmd)), function(x) gsub("\\s*/", "\001", x))
    crrSub <- trimws(strsplit(crrCmd, "\001", fixed = TRUE)[[1]])

    crrSub[nzchar(crrSub)]
}

# commands that are not (yet) converted: [1] beginning of the command, [2] keyword that has to be contained in the
# command or "", [3] jmv-function, [4] note
ukwLst <- list(
    c("^ANOVA", "", "jmv::ANOVA", ""),
    c("^MANOVA", "", "jmv::ANOVA, jmv::ancova, jmv::mancova, or jmv::anovaRM", ""),
    c("^GLM", "", "jmv::mancova (several dependent variables)", ""),
    c("^NPAR TESTS", "K-W", "jmv::anovaNP", ""),
    c("^NPTESTS", "KRUSKAL_WALLIS", "jmv::anovaNP", ""),
    c("^NPAR TESTS", "FRIEDMAN", "jmv::anovaRMNP", ""),
    c("^NPTESTS", "FRIEDMAN", "jmv::anovaRMNP", ""),
    c("^NPAR TESTS", "BINOMIAL", "jmv::propTest2", ""),
    c("^NPTESTS", "BINOMIAL", "jmv::propTest2", ""),
    c("^NPAR TESTS", "CHISQUARE", "jmv::propTestN", ""),
    c("^NPTESTS", "CHISQUARE", "jmv::propTestN", ""),
    c("^NPAR TESTS", "MCNEMAR", "jmv::contTablesPaired", ""),
    c("^NPTESTS", "MCNEMAR", "jmv::contTablesPaired", ""),
    c("^NPAR TESTS", "WILCOXON", "jmv::ttestOneS (Wilcoxon, one sample)", ""),
    c("^NPTESTS", "WILCOXON", "jmv::ttestOneS or jmv::ttestPS (Wilcoxon)", ""),
    c("^NPTESTS", "MANN_WHITNEY", "jmv::ttestIS (Mann-Whitney U)", ""),
    c("^PARTIAL CORR", "", "jmv::corrPart", ""),
    c("^LOGISTIC REGRESSION", "", "jmv::logRegBin", ""),
    c("^DISCRIMINANT", "", "jmv::logRegBin",
      paste("Logistic regression typically reveals results that are similar to a linear discriminant analysis (LDA).",
            "If an LDA is required, it has to be implemented in R-code (e.g., with MASS).")),
    c("^LOGLINEAR", "", "jmv::logLinear", ""),
    c("^CTABLES", "", "jmv::contTables", ""),
    c("^RELIABILITY", "", "jmv::reliability", ""),
    c("^FACTOR", "", "jmv::pca or jmv::efa", ""),
    c("^GRAPH", "", "jmv::descriptives / jmv::corrMatrix",
      "Only simple bar charts, histograms, and scatterplots are converted.")
)

# determines the type of the analysis (id) and - if it is not (yet) converted ("ukn") - the jmv-function that is
# available for it (fnc) and a note (msg)
typAnl <- function(crrSPS = character(0)) {
    cmd1 <- crrSPS[1]
    hasK <- function(inpPtn) any(grepl(inpPtn, crrSPS))
    rtnTyp <- function(crrId, crrFnc = "", crrMsg = "") list(id = crrId, fnc = crrFnc, msg = crrMsg)

    if (grepl("^DESCRIPTIVES", cmd1)) return(rtnTyp("dsc"))
    if (grepl("^EXAMINE", cmd1)) return(rtnTyp("exm"))
    if (grepl("^FREQUENCIES", cmd1)) return(rtnTyp("frq"))
    if (grepl("^(MEANS|SUMMARIZE)", cmd1)) return(rtnTyp("mns"))
    if (grepl("^GRAPH", cmd1) && hasK("^(BAR|HISTOGRAM)")) return(rtnTyp("grp"))
    if (grepl("^GRAPH", cmd1) && hasK("^SCATTERPLOT")) return(rtnTyp("scp"))
    if ((grepl("^NPAR TESTS", cmd1) && hasK("K-S\\s*\\(NORMAL\\)")) ||
        (grepl("^NPTESTS", cmd1) && hasK("ONESAMPLE") && hasK("KOLMOGOROV"))) return(rtnTyp("kst"))
    if (grepl("^NPAR TESTS", cmd1) && hasK("M-W")) return(rtnTyp("mwt"))
    if (grepl("^NPAR TESTS", cmd1) && hasK("WILCOXON") && hasK("PAIRED")) return(rtnTyp("wcp"))
    if (grepl("^T-TEST", cmd1) && grepl("GROUPS\\s*=", cmd1)) return(rtnTyp("tti"))
    if (grepl("^T-TEST PAIRS", cmd1)) return(rtnTyp("ttp"))
    if (grepl("^T-TEST", cmd1) && hasK("TESTVAL")) return(rtnTyp("tt1"))
    if (grepl("^ONEWAY", cmd1)) return(rtnTyp("onw"))
    if (grepl("^(UNIANOVA|GLM)", cmd1) && hasK("^RANDOM\\s*=")) {
        return(rtnTyp("ukn", "jmv::anovaRM", "RANDOM (repeated measures in long format) has no equivalent in jmv."))
    }
    if (grepl("^GLM", cmd1) && hasK("^WSFACTOR")) return(rtnTyp("grm"))
    if (grepl("^(UNIANOVA|GLM)", cmd1) && !hasK("^WSFACTOR")) return(rtnTyp("uni"))
    if (grepl("^CORRELATIONS", cmd1)) return(rtnTyp("cor"))
    if (grepl("^NONPAR CORR", cmd1)) return(rtnTyp("ncr"))
    if (grepl("^REGRESSION", cmd1)) return(rtnTyp("reg"))
    if (grepl("^CROSSTABS", cmd1) && !grepl("VARIABLES\\s*=", cmd1)) return(rtnTyp("crs"))
    for (crrUkw in ukwLst) {
        if (grepl(crrUkw[1], cmd1) && (!nzchar(crrUkw[2]) || hasK(crrUkw[2]))) {
            return(rtnTyp("ukn", crrUkw[3], crrUkw[4]))
        }
    }

    rtnTyp("ukn")
}

# ----------------------------------------------------------------------------------------------------------------------
# converters for the types of analyses
# ----------------------------------------------------------------------------------------------------------------------

# keyword in a subcommand (lines in crrSPS beginning with begKey; kwdPtn is a regular expression for the keywords,
# which have to be delimited by space, "=", ",", or parentheses)
hasKwd <- function(crrSPS = character(0), begKey = "", kwdPtn = "") {
    if (nzchar(kwdPtn)) kwdPtn <- paste0("(^|[ =,(])(", kwdPtn, ")([ ,)=]|$)")
    any(grepl(begKey, crrSPS) & grepl(kwdPtn, crrSPS))
}

# flags for options that are selected by keywords in a subcommand (subKey): tblKwd is a named vector with the options
# and the keywords, ALL selects all of them, DEFAULT those in dflOpt; if there is no such subcommand, the options
# in noSub are selected
stsFlg <- function(crrSPS = character(0), subKey = "", tblKwd = NULL, dflOpt = character(0), noSub = dflOpt) {
    hasSub <- any(grepl(subKey, crrSPS))
    outFlg <- lapply(names(tblKwd), function(x) {
        if (!hasSub) return(x %in% noSub)
        hasKwd(crrSPS, subKey, paste0(tblKwd[[x]], "|ALL", if (x %in% dflOpt) "|DEFAULT"))
    })
    names(outFlg) <- names(tblKwd)

    outFlg
}

# Descriptives (DESCRIPTIVES, EXAMINE, FREQUENCIES, GRAPH - BAR and HISTOGRAM, MEANS, SUMMARIZE, NPAR TESTS - K-S)
cnvDsc <- function(crrSPS = character(0), crrVar = list(), crrTyp = "") {
    # all statistics are switched off (the defaults of jmv::descriptives switch several on), and afterwards selected
    stsNme <- c("mean", "median", "mode", "sum", "sd", "variance", "range", "min", "max", "iqr", "se", "skew", "kurt",
                "sw", "ci")
    offSts <- stats::setNames(rep(list(FALSE), length(stsNme)), stsNme)
    crrArg <- updArg(getArg("jmv::descriptives"), list(vars = fmtVar(crrVar[[1]]), splitBy = fmtVar(crrVar[[2]]),
                                                       freq = FALSE, desc = "columns"))
    dflSts <- c("mean", "sd", "min", "max")
    if        (crrTyp == "dsc") {
        tblKwd <- c(mean = "MEAN", sd = "STDDEV", min = "MIN", max = "MAX", se = "SEMEAN", variance = "VARIANCE",
                    skew = "SKEWNESS", kurt = "KURTOSIS", sum = "SUM", range = "RANGE")
        crrArg <- updArg(crrArg, utils::modifyList(offSts, stsFlg(crrSPS, "^STATISTICS", tblKwd, dflSts)))
        # not implemented in jmv: SAVE (could be implemented later by calculating z-scores), SORT
    } else if (crrTyp == "exm") {
        # DESCRIPTIVES is the default of the subcommand STATISTICS
        dscFlg <- !any(grepl("^STATISTICS", crrSPS)) || hasKwd(crrSPS, "^STATISTICS", "DESCRIPTIVES|ALL")
        stsDsc <- c("mean", "median", "se", "variance", "sd", "min", "max", "range", "iqr", "skew", "kurt")
        crrArg <- updArg(crrArg, utils::modifyList(offSts, c(stats::setNames(rep(list(dscFlg), length(stsDsc)), stsDsc),
                         list(sw = hasKwd(crrSPS, "^PLOT", "NPPLOT|ALL")))))
        crrArg <- updArg(crrArg, list(box  = hasKwd(crrSPS, "^PLOT", "BOXPLOT|ALL"),
                                      hist = hasKwd(crrSPS, "^PLOT", "HISTOGRAM|ALL"),
                                      qq   = hasKwd(crrSPS, "^PLOT", "NPPLOT|ALL")))
        if (any(grepl("^PERCENTILES", crrSPS))) crrArg <- updArg(crrArg, argTls(crrSPS))
        # not implemented in jmv: COMPARE, TOTAL, ID, MESTIMATOR, CINTERVAL, STATISTICS: EXTREMES
    } else if (crrTyp == "frq") {
        tblKwd <- c(mean = "MEAN", sd = "STDDEV", min = "MIN", max = "MAX", median = "MEDIAN", se = "SEMEAN",
                    variance = "VARIANCE", skew = "SKEWNESS", kurt = "KURTOSIS", sum = "SUM", range = "RANGE",
                    mode = "MODE")
        crrArg <- updArg(crrArg, utils::modifyList(offSts, stsFlg(crrSPS, "^STATISTICS", tblKwd, dflSts, character(0))))
        crrArg <- updArg(crrArg, list(freq = TRUE, bar = any(grepl("^BARCHART", crrSPS)),
                                      barCounts = any(grepl("^BARCHART", crrSPS)),
                                      hist = any(grepl("^HISTOGRAM", crrSPS)), dens = any(grepl("^HISTOGRAM", crrSPS))))
        if (any(grepl("^NTILES|^PERCENTILES", crrSPS))) crrArg <- updArg(crrArg, argTls(crrSPS))
        # not implemented in jmv: FORMAT, PIECHART, GROUPED, ORDER, MINIMUM / MAXIMUM / FREQ / PERCENT / NORMAL
        #                         (BARCHART and HISTOGRAM; NORMAL is replaced by dens)
    } else if (crrTyp == "grp") {
        crrArg <- updArg(crrArg, offSts)
        crrArg <- updArg(crrArg, list(n = FALSE, missing = FALSE, bar = any(grepl("^BAR", crrSPS)),
                                      barCounts = any(grepl("^BAR", crrSPS)), hist = any(grepl("^HISTOGRAM", crrSPS)),
                                      dens = any(grepl("^HISTOGRAM", crrSPS))))
        # not implemented in jmv: TITLE, SUBTITLE, FOOTNOTE, LINE, PIE, PARETO, HILO, ERRORBAR, PANEL, INTERVAL,
        #                         TEMPLATE
    } else if (crrTyp == "mns") {
        tblKwd <- c(n = "COUNT", mean = "MEAN", sd = "STDDEV", median = "MEDIAN", se = "SEMEAN", sum = "SUM",
                    min = "MIN", max = "MAX", range = "RANGE", variance = "VARIANCE", kurt = "KURT", skew = "SKEW")
        crrArg <- updArg(crrArg, utils::modifyList(c(list(n = FALSE), offSts),
                                                   stsFlg(crrSPS, "^CELLS", tblKwd, c("n", "mean", "sd"))))
        # not implemented in jmv: TITLE, FOOTNOTE, FORMAT, STATISTICS, CELLS: GMEDIAN, SEKURT, SESKEW, FIRST, LAST,
        #                         NPCT, SPCT, HARMONIC, GEOMETRIC
    } else {
        # K-S (NPAR TESTS) / NPTESTS - ONESAMPLE: the test for normality (Shapiro-Wilk) is the closest in jmv
        crrArg <- updArg(crrArg, utils::modifyList(offSts, list(sw = TRUE)))
        crrArg <- updArg(crrArg, list(desc = "rows", missing = FALSE))
        # not implemented in jmv: CRITERIA; Kolmogorov-Smirnov is replaced by Shapiro-Wilk
    }

    list(fnc = "jmv::descriptives", arg = crrArg, cmt = character(0), flt = "")
}

# T-tests (independent samples: T-TEST GROUPS, NPAR TESTS - M-W; paired samples: T-TEST PAIRS, NPAR TESTS - WILCOXON;
# one sample: T-TEST with TESTVAL)
cnvTtt <- function(crrSPS = character(0), crrVar = list(), crrTyp = "", dtaFrm = NULL) {
    crrCmt <- character(0)
    crrFlt <- ""
    if        (crrTyp %in% c("tti", "mwt")) {
        grpVar <- crrVar[[2]][1]
        if (length(grpVar) == 0 || is.na(grpVar)) return(NULL)
        # the groups that are compared (SPSS: two values; one value is a cut point that is not available in jmv)
        grpVlu <- grpVal(grep(ifelse(crrTyp == "tti", "GROUPS\\s*=", "M-W"), crrSPS, value = TRUE)[1])
        if (length(grpVlu) >= 2) {
            # the condition is in jamovi-syntax (it is used for FILTER, see addSel)
            crrFlt <- paste(sprintf("%s == %s", fmtNme(grpVar), fmtVlu(dtaFrm[, grpVar], grpVlu)), collapse = " or ")
        } else {
            warning("The groups are defined with a cut point which is not available in jmv, all cases are used.",
                    call. = FALSE)
            crrCmt <- "The groups were defined with a cut point in SPSS; jmv requires a categorical variable."
        }
        crrArg <- list(vars = fmtVar(crrVar[[1]]), group = fmtVar(grpVar))
        if (crrTyp == "tti") {
            crrArg <- c(crrArg, list(students = TRUE, welchs = TRUE, mann = FALSE, eqv = TRUE, meanDiff = TRUE,
                                     desc = TRUE, effectSize = hasKwd(crrSPS, "^ES")))
            if (any(grepl("^CRITERIA=CI", crrSPS))) crrArg <- c(crrArg, argCI(crrSPS, ci4ES = crrArg$effectSize))
            # not implemented in jmv: subcommand ES: STANDARDIZER (defaults to SD, i.e., Cohen's d - as in jmv)
        } else {
            crrArg <- c(crrArg, list(students = FALSE, welchs = FALSE, mann = TRUE, eqv = TRUE, meanDiff = TRUE,
                                     desc = hasKwd(crrSPS, "^STATISTICS", "DESCRIPTIVES|ALL"), effectSize = FALSE))
            # not implemented in jmv: CRITERIA, STATISTICS (METHODS = MC, SAMPLES, EXACT)
        }
        crrFnc <- "jmv::ttestIS"
    } else if (crrTyp %in% c("ttp", "wcp")) {
        if (length(crrVar[[1]]) != length(crrVar[[3]]) || length(crrVar[[1]]) == 0) return(NULL)
        crrPrs <- lapply(seq_along(crrVar[[1]]), function(x) list(i1 = crrVar[[1]][x], i2 = crrVar[[3]][x]))
        if (crrTyp == "ttp") {
            crrArg <- list(pairs = crrPrs, students = TRUE, wilcoxon = FALSE, meanDiff = TRUE, desc = TRUE,
                           effectSize = hasKwd(crrSPS, "^ES"))
            if (any(grepl("^CRITERIA=CI", crrSPS))) crrArg <- c(crrArg, argCI(crrSPS, ci4ES = crrArg$effectSize))
        } else {
            crrArg <- list(pairs = crrPrs, students = FALSE, wilcoxon = TRUE, meanDiff = TRUE,
                           desc = hasKwd(crrSPS, "^STATISTICS", "DESCRIPTIVES|ALL"), effectSize = FALSE)
        }
        crrFnc <- "jmv::ttestPS"
    } else {
        crrArg <- list(vars = fmtVar(crrVar[[1]]), students = TRUE, wilcoxon = FALSE,
                       testValue = as.numeric(getLst(crrSPS, "^TESTVAL\\s*=")[1]), hypothesis = "dt", meanDiff = TRUE,
                       desc = TRUE, effectSize = hasKwd(crrSPS, "^ES"))
        if (any(grepl("^CRITERIA=CI", crrSPS))) crrArg <- c(crrArg, argCI(crrSPS))
        crrFnc <- "jmv::ttestOneS"
    }

    list(fnc = crrFnc, arg = updArg(getArg(crrFnc), crrArg), cmt = crrCmt, flt = crrFlt)
}

# the values (e.g. (1 2)) that define the groups in T-TEST GROUPS= and NPAR TESTS /M-W= (the last parentheses)
grpVal <- function(crrLne = "") {
    if (is.na(crrLne) || !grepl("\\(([^()]*)\\)\\s*$", crrLne)) return(character(0))

    strSpl(sub("^.*\\(([^()]*)\\)\\s*$", "\\1", crrLne), "\\s+|,")
}

# the values as R-code: numbers for numeric variables, otherwise strings; if the values are not levels of a factor but
# integers, they are assumed to be the number of the level
fmtVlu <- function(crrCol = NULL, crrVlu = character(0)) {
    if (is.numeric(crrCol) || is.logical(crrCol)) {
        numVlu <- suppressWarnings(as.numeric(crrVlu))
        if (!anyNA(numVlu)) return(as.character(numVlu))
    }
    if (is.factor(crrCol) && !all(crrVlu %in% levels(crrCol))) {
        intVlu <- suppressWarnings(as.integer(crrVlu))
        # the values are codes of the levels (attribute "values")
        crrCod <- attr(crrCol, "values")
        if (length(crrCod) == nlevels(crrCol) && !anyNA(intVlu) && all(intVlu %in% crrCod)) {
            return(paste0("\"", levels(crrCol)[match(intVlu, crrCod)], "\""))
        }
        if (!anyNA(intVlu) && all(intVlu %in% seq_along(levels(crrCol)))) {
            warning("The values that define the groups were interpreted as the numbers of the factor levels.",
                    call. = FALSE)
            crrVlu <- levels(crrCol)[intVlu]
        }
    }

    paste0("\"", crrVlu, "\"")
}

# ANOVAs: ONEWAY and UNIANOVA / GLM (one dependent variable) with one factor (jmv::anovaOneW), several factors
# (jmv::ANOVA), and covariates (jmv::ancova); GLM with WSFACTOR (jmv::anovaRM)
cnvAnv <- function(crrSPS = character(0), crrVar = list(), crrTyp = "", crrNmV = NULL) {
    prtKwd <- function(inpPtn) hasKwd(crrSPS, "^PRINT|^STATISTICS", inpPtn)
    zRes   <- any(grepl("^SAVE\\s*=\\s*ZRESID$", crrSPS))
    if        (crrTyp == "onw" && crrNmV[2] == 1 && crrNmV[3] == 0) {
        crrFnc <- "jmv::anovaOneW"
        crrArg <- list(deps = fmtVar(crrVar[[1]]), group = fmtVar(crrVar[[2]][1]), fishers = TRUE,
                       welchs = hasKwd(crrSPS, "^STATISTICS", "WELCH|ALL"),
                       desc = hasKwd(crrSPS, "^STATISTICS", "DESCRIPTIVES|ALL"), descPlot = any(grepl("^PLOT", crrSPS)),
                       eqv = hasKwd(crrSPS, "^STATISTICS", "HOMOGENEITY|ALL"))
        # not implemented in jmv: POLYNOMIAL / CONTRAST, STATISTICS (EFFECTS, BROWNFORSYTHE), MATRIX, TEMPLATE,
        #                         CRITERIA, ES
    } else if (crrTyp == "uni" && crrNmV[1] == 1 && crrNmV[2] == 1 && crrNmV[3] == 0) {
        crrFnc <- "jmv::anovaOneW"
        crrArg <- list(deps = fmtVar(crrVar[[1]][1]), group = fmtVar(crrVar[[2]][1]), fishers = TRUE,
                       welchs = prtKwd("WELCH"), desc = prtKwd("DESCRIPTIVES"), descPlot = any(grepl("^PLOT", crrSPS)),
                       norm = zRes, qq = zRes, eqv = prtKwd("HOMOGENEITY"))
    } else if (crrTyp == "uni" && crrNmV[1] == 1 && crrNmV[2] >= 1) {
        crrFnc <- ifelse(crrNmV[3] == 0, "jmv::ANOVA", "jmv::ancova")
        crrArg <- list(dep = fmtVar(crrVar[[1]][1]), factors = fmtVar(crrVar[[2]]), modelTest = TRUE,
                       ss = argSS(crrSPS, crrFnc), homo = prtKwd("HOMOGENEITY"), norm = zRes, qq = zRes)
        if (crrNmV[3] > 0) crrArg <- c(crrArg, list(covs = fmtVar(crrVar[[3]])))
        # the default (full factorial design) is only changed if a design is given
        if (any(grepl("^DESIGN\\s*=", crrSPS))) {
            crrArg <- c(crrArg, list(modelTerms = fmtTrm(getLst(crrSPS, "^DESIGN\\s*="))))
        }
        if (prtKwd("ETASQ")) crrArg <- c(crrArg, list(effectSize = "partEta"))
        if (any(grepl("^CONTRAST", crrSPS))) crrArg <- c(crrArg, argCon(crrSPS))
        if (any(grepl("^PLOT.*?PROFILE", crrSPS))) crrArg <- c(crrArg, argEmm(crrSPS))
        # not implemented in jmv: RANDOM, REGWGT, INTERCEPT, CRITERIA, TEST, LMATRIX, KMATRIX, EMMEANS, ROBUST, SAVE,
        #                         OUTFILE, MBPDESIGN, BPDESIGN, FDESIGN, PRINT / STATISTICS (only HOMOGENEITY, ETASQ)
    } else if (crrTyp == "grm") {
        crrFnc <- "jmv::anovaRM"
        crrRpM <- getRpM(crrSPS, crrVar[[1]])
        if (is.null(crrRpM)) return(NULL)
        crrArg <- list(rm = crrRpM[[1]], rmCells = crrRpM[[2]], ss = argSS(crrSPS, crrFnc), groupSumm = TRUE)
        if (!is.null(crrVar[[2]])) crrArg <- c(crrArg, list(bs = fmtVar(crrVar[[2]])))
        if (!is.null(crrVar[[3]])) crrArg <- c(crrArg, list(cov = fmtVar(crrVar[[3]])))
        if (any(grepl("^WSDESIGN\\s*=", crrSPS))) {
            crrArg <- c(crrArg, list(rmTerms = fmtTrm(getLst(crrSPS, "^WSDESIGN\\s*="))))
        }
        if (any(grepl("^DESIGN\\s*=", crrSPS))) {
            crrArg <- c(crrArg, list(bsTerms = fmtTrm(getLst(crrSPS, "^DESIGN\\s*="))))
        }
        if (any(crrRpM[[3]] > 2)) crrArg <- c(crrArg, list(spherTests = TRUE, spherCorr = list("none", "GG", "HF")))
        if (hasKwd(crrSPS, "^PRINT", "ETASQ")) crrArg <- c(crrArg, list(effectSize = "partEta"))
        if (any(grepl("^PLOT.*?PROFILE", crrSPS))) crrArg <- c(crrArg, argEmm(crrSPS))
        if (any(grepl("^MEASURE\\s*=", crrSPS))) {
            crrArg <- c(crrArg, list(depLabel = getLst(crrSPS, "^MEASURE\\s*=", FALSE)))
        }
        # not implemented in jmv: contrasts (POLYNOMIAL, etc.), REGWGT, METHOD (only type 2 and 3), INTERCEPT,
        #                         PLOT (some parameters), PRINT (except ETASQ), SAVE, CRITERIA, EMMEANS
        # TO ADD: if MEASURE contains more than one variable - split models
    } else {
        return(NULL)
    }
    if (any(grepl("^POSTHOC", crrSPS))) crrArg <- c(crrArg, argPHT(crrSPS, crrFnc))

    list(fnc = crrFnc, arg = updArg(getArg(crrFnc), crrArg), cmt = character(0), flt = "")
}

# Correlations (CORRELATIONS, NONPAR CORR, GRAPH - SCATTERPLOT) and linear regression (REGRESSION)
cnvCor <- function(crrSPS = character(0), crrVar = list(), crrTyp = "", dtaFrm = NULL) {
    crrCmt <- character(0)
    oneTail <- ifelse(hasKwd(crrSPS, "^PRINT", "ONETAIL"), "pos", "corr")
    # NB: SPSS only implements ONETAIL without specifying the direction (pos. / neg. correlations); "pos" was assumed
    if        (crrTyp == "cor") {
        crrFnc <- "jmv::corrMatrix"
        crrArg <- list(vars = fmtVar(crrVar[[1]]), pearson = TRUE, spearman = FALSE, kendall = FALSE, sig = TRUE,
                       flag = hasKwd(crrSPS, "^PRINT", "NOSIG"), n = TRUE, hypothesis = oneTail)
    } else if (crrTyp == "ncr") {
        crrFnc <- "jmv::corrMatrix"
        crrArg <- list(vars = fmtVar(crrVar[[1]]), pearson = FALSE,
                       spearman = !any(grepl("^PRINT", crrSPS)) || hasKwd(crrSPS, "^PRINT", "SPEARMAN|BOTH"),
                       kendall = hasKwd(crrSPS, "^PRINT", "KENDALL|BOTH"), sig = TRUE,
                       flag = hasKwd(crrSPS, "^PRINT", "NOSIG"), n = TRUE, hypothesis = oneTail)
    } else if (crrTyp == "scp") {
        crrFnc <- "jmv::corrMatrix"
        if (!is.null(crrVar[[2]])) crrCmt <- "The group-factor of the SPSS-command can't be used with the jmv-command."
        crrArg <- list(vars = fmtVar(c(crrVar[[1]], crrVar[[3]])), pearson = TRUE, spearman = FALSE, kendall = FALSE,
                       sig = FALSE, plots = TRUE, plotStats = TRUE)
        # not implemented in jmv: TITLE, SUBTITLE, FOOTNOTE, LINE, PIE, PARETO, HILO, ERRORBAR, PANEL, INTERVAL,
        #                         TEMPLATE
    } else {
        crrFnc <- "jmv::linReg"
        stsDfl <- function(inpPtn) {
            !any(grepl("^STATISTICS", crrSPS)) || hasKwd(crrSPS, "^STATISTICS", paste0(inpPtn, "|DEFAULTS|ALL"))
        }
        resFlg <- function(inpPtn) {
            hasKwd(crrSPS, "^RESIDUALS", paste0(inpPtn, "|DEFAULTS")) || any(grepl("^SAVE", crrSPS))
        }
        crrArg <- list(dep = fmtVar(crrVar[[1]][1]), factors = fmtVar(crrVar[[2]]), covs = fmtVar(crrVar[[3]]),
                       blocks = getBlk(crrSPS, crrVar, dtaFrm), refLevels = getRfL(crrVar[[2]], dtaFrm),
                       intercept = "grandMean", r = stsDfl("R"), r2 = stsDfl("R"), r2Adj = stsDfl("R"),
                       modelTest = stsDfl("ANOVA"), stdEst = stsDfl("COEFF"),
                       anova = hasKwd(crrSPS, "^STATISTICS", "F|ALL"),
                       collin = hasKwd(crrSPS, "^STATISTICS", "COLLIN|ALL"),
                       norm = resFlg("NORMPROB"), qqPlot = resFlg("NORMPROB"), durbin = resFlg("DURBIN"),
                       resPlots = any(grepl("^SCATTERPLOT|^PARTIALPLOT|^SAVE", crrSPS)),
                       cooks = any(grepl("^SAVE.*?COOKS", crrSPS)))
        if (any(grepl("^STATISTICS.*?CI", crrSPS))) {
            crrArg <- c(crrArg, argCI(crrSPS, ci4Std = crrArg$stdEst))
        }
        # not implemented in jmv: CASEWISE, CRITERIA (jamovi doesn't support step-wise), DESCRIPTIVES (some measures),
        #                         MATRIX, METHOD, ORIGIN, OUTFILE, REGWGT, RESIDUALS (some measures), SELECT,
        #                         STATISTICS (some measures), SAVE, TEMPLATE
    }

    list(fnc = crrFnc, arg = updArg(getArg(crrFnc), crrArg), cmt = crrCmt, flt = "")
}

# Contingency tables (CROSSTABS)
cnvCrs <- function(crrSPS = character(0), crrVar = list()) {
    chiSqr <- hasKwd(crrSPS, "^STATISTIC", "CHISQ|ALL")
    cllKwd <- function(inpPtn) hasKwd(crrSPS, "^CELLS", inpPtn)
    crrArg <- list(rows = fmtVar(crrVar[[1]][1]), cols = fmtVar(crrVar[[2]][1]), layers = fmtVar(crrVar[[2]][2]),
                   chiSq = chiSqr, likeRat = chiSqr, mh = chiSqr, fisher = chiSqr, chiSqCorr = chiSqr,
                   phiCra = hasKwd(crrSPS, "^STATISTIC", "ALL|PHI"), contCoef = hasKwd(crrSPS, "^STATISTIC", "ALL|CC"),
                   taub = hasKwd(crrSPS, "^STATISTIC", "ALL|BTAU"), gamma = hasKwd(crrSPS, "^STATISTIC", "ALL|GAMMA"),
                   relRisk = hasKwd(crrSPS, "^STATISTIC", "ALL|RISK"),
                   obs = !any(grepl("^CELLS", crrSPS)) || cllKwd("COUNT|ALL"), exp = cllKwd("EXPECTED|ALL"),
                   pcRow = cllKwd("ROW|ALL"), pcCol = cllKwd("COLUMN|ALL"), pcTot = cllKwd("TOTAL|ALL"),
                   diffProp = cllKwd("BPROP|ALL"), barplot = any(grepl("^BARCHART", crrSPS)))
    if (any(grepl("^METHOD.*?CIN", crrSPS))) crrArg <- c(crrArg, argCI(crrSPS))
    # not implemented in jmv: CELLS (RESID, SRESID, ASRESID, PROP), STATISTIC (LAMBDA, UC, CTAU, D, ETA, CORR, KAPPA,
    #                         MCNEMAR, CMH), METHOD (all except CIN), FORMAT, COUNT, WRITE, HIDESMALLCOUNTS,
    #                         SHOWDIM

    list(fnc = "jmv::contTables", arg = updArg(getArg("jmv::contTables"), crrArg), cmt = character(0), flt = "")
}

# ======================================================================================================================
# Extraction of the variables from a command
# ======================================================================================================================

# extracts the variables from the (split) command and returns a list with three elements: [1] dependent variables (or
# variables that are not split into groups), [2] independent variables: factors / categorical (after BY), and
# [3] independent variables: numeric / continuous (after WITH). Variables that are not contained in the data are
# preceded by "#", and the keywords ALL and TO are replaced by the variables.
getVar <- function(crrSPS = character(0), dtaFrm = NULL) {
    crrVar <- character(0)
    dtaNme <- names(dtaFrm)
    # handle REGRESSION first (the variables are determined by the class of the variables), and afterwards the most
    # common cases (the keywords VARIABLES and TABLES)
    if        (grepl("^REGRESSION", crrSPS[1])) {
        mthLne <- crrSPS[grepl("^METHOD\\s*=", crrSPS)]
        idvVar <- unique(strSpl(gsub("[()]", " ", sub("^METHOD\\s*=\\s*[A-Z]+", "", mthLne)), "\\s+|,"))
        isFct  <- vapply(idvVar, function(x) {
            mtcVar <- match(tolower(x), tolower(dtaNme))
            !is.na(mtcVar) && !is.numeric(dtaFrm[, mtcVar])
        }, logical(1))
        crrVar <- c(getLst(crrSPS, c("^DEPENDENT", "=")), if (any(isFct)) c("BY", idvVar[isFct]),
                    if (!all(isFct)) c("WITH", idvVar[!isFct]))
    } else if (any(grepl("VARIABLES", crrSPS))) {
        lneVar <- strSpl(grep("VARIABLES", crrSPS, value = TRUE)[1], "VARIABLES\\s?")[2]
        lneVar <- gsub("REPORTMISSING\\s*=\\s*NO\\s*", "", lneVar)
        lneVar <- gsub("MISSING\\s*=\\s*[A-Za-z]+\\s*", "", lneVar)
        lneVar <- gsub("DISPLAY\\s*=\\s*[A-Za-z]+\\s*", "", lneVar)
        crrVar <- strSpl(gsub("\\(.*?\\)", "", gsub("\\s*=\\s*", "", lneVar)), "\\s+")
        if (grepl("^T-TEST\\s+GROUPS=", crrSPS[1])) {
            crrVar <- c(crrVar, "BY", getLst(crrSPS[1], c("^T-TEST\\s+GROUPS=", "\\(.*?\\)")))
        }
    } else if (any(grepl("TABLES\\s*=", crrSPS))) {
        crrVar <- strSpl(gsub("=", "", strSpl(grep("TABLES", crrSPS, value = TRUE)[1], "TABLES\\s?")[2]), "\\s+")
    } else {
        # afterwards, go through a list with less common keywords to match and remove
        for (begKey in list(c("COUNT", "^.*?=\\s*", "\\(.*?\\)$"), c("^GLM\\s+"), c("^K-S\\(NORMAL\\)="),
                            c("^M-W=", "\\(.*?\\)"), c("^ONESAMPLE", "TEST\\s+\\(", "\\)"), c("^ONEWAY"),
                            c("^T-TEST\\s+PAIRS=", "\\(PAIRED\\)"), c("^UNIANOVA\\s+"), c("^WILCOXON=", "\\(PAIRED\\)"),
                            c("^SCATTERPLOT", "\\(BIV.*?\\)", "=", "VALUE\\(", "\\)"),
                            c("^BAR", "\\(SIMPLE\\)|\\(GROUPED\\)|\\(STACKED\\)|\\(RANGE\\)", "=", "VALUE\\(", "\\)"),
                            c("^HISTOGRAM", "\\(NORMAL\\)", "=", "VALUE\\(", "\\)"))) {
            if (any(grepl(begKey[1], crrSPS))) {
                crrVar <- getLst(crrSPS, begKey)
                break
            }
        }
    }
    crrVar <- unique(as.character(ifelse(toupper(crrVar) %in% c("BY", "WITH", "TO", "ALL"), toupper(crrVar), crrVar)))
    # check whether all variables are contained in the data file, also takes care of replacing ALL and TO
    crrVar <- fixVar(crrVar, crrSPS, dtaNme)

    # split the variables into a list with 3 elements (dependent, factor / categorical, numeric / continuous)
    outVar <- vector("list", 3)
    posBnW <- grep("^(BY|WITH)$", crrVar)
    if (length(posBnW) > 0) {
        for (j in posBnW) {
            endPos <- min(c(posBnW[posBnW > j] - 1, length(crrVar)))
            if (endPos > j) outVar[[ifelse(crrVar[j] == "BY", 2, 3)]] <- c(outVar[[ifelse(crrVar[j] == "BY", 2, 3)]],
                                                                          crrVar[(j + 1):endPos])
        }
        outVar[[1]] <- crrVar[seq_len(min(posBnW) - 1)]
    } else {
        outVar[[1]] <- crrVar
    }

    outVar
}

# extracts a list from the subcommands that begin with begKey[1] (all elements of begKey are removed from it)
getLst <- function(crrSPS = character(0), begKey = NULL, splLst = TRUE) {
    vecLst <- crrSPS[grepl(begKey[1], crrSPS)]
    for (j in seq_along(begKey)) vecLst <- trimws(gsub(begKey[j], "", vecLst))
    if (splLst) strSpl(vecLst, "\\s+|,") else vecLst
}

strSpl <- function(inpStr = "", dlmSpl = "") {
    trimws(unlist(strsplit(trimws(inpStr), dlmSpl)))
}

# the function checks, and - if necessary - automatically fixes a vector of variables:
# (1) names that were split by a line break are concatenated, (2) the capitalization is adapted to the data, (3)
# variables that are not found are preceded by "#" (so that they can be excluded from the analysis), (4) the keywords
# ALL and TO are replaced
fixVar <- function(crrVar = character(0), crrSPS = "", allVar = character(0), wrnMsV = TRUE) {
    selVar <- which(!grepl("^(BY|WITH|TO|ALL)$", crrVar))
    for (j in seq_along(selVar)) {
        crrPos <- selVar[j]
        if (!(tolower(crrVar[crrPos]) %in% tolower(allVar))) {
            nxtPos <- if (j < length(selVar)) selVar[j + 1] else NA
            prvPos <- if (j > 1) selVar[j - 1] else NA
            if (!is.na(nxtPos) && tolower(paste0(crrVar[crrPos], crrVar[nxtPos])) %in% tolower(allVar)) {
                crrVar[nxtPos] <- paste0(crrVar[crrPos], crrVar[nxtPos])
                crrVar[crrPos] <- ""
                next
            }
            if (!is.na(prvPos) && nzchar(crrVar[prvPos]) &&
                tolower(paste0(crrVar[prvPos], crrVar[crrPos])) %in% tolower(allVar)) {
                crrVar[crrPos] <- paste0(crrVar[prvPos], crrVar[crrPos])
                crrVar[prvPos] <- ""
            }
        }
        mtcVar <- match(tolower(crrVar[crrPos]), tolower(allVar))
        if (!is.na(mtcVar)) {
            crrVar[crrPos] <- allVar[mtcVar]
        } else {
            if (wrnMsV) {
                warning(sprintf("Variable \"%s\" is not contained in the dataset.\nSPSS-command: %s\n\n",
                                crrVar[crrPos], paste(crrSPS, collapse = " /")), call. = FALSE)
            }
            crrVar[crrPos] <- paste0("#", crrVar[crrPos])
        }
    }
    # remove empty entries that may have occurred as consequence of (1)
    crrVar <- crrVar[nzchar(crrVar)]

    if (any(crrVar == "ALL")) return(allVar)
    while (any(crrVar == "TO")) {
        j <- which(crrVar == "TO")[1]
        bgnPos <- match(crrVar[max(j - 1, 1)], allVar)
        endPos <- match(crrVar[min(j + 1, length(crrVar))], allVar)
        if (j < 2 || j > length(crrVar) - 1 || is.na(bgnPos) || is.na(endPos) || bgnPos >= endPos) {
            stop(sprintf("The keyword \"TO\" has to be between two variables of the data (in this order):\n%s\n\n",
                         paste(crrSPS, collapse = " /")))
        }
        crrVar <- c(crrVar[seq_len(j - 1)],
                    allVar[seq(bgnPos + 1, endPos - 1, length.out = max(endPos - bgnPos - 1, 0))],
                    crrVar[(j + 1):length(crrVar)])
    }

    crrVar
}

# 0 - none of the variables is missing; 1 - variables are missing (they are preceded by "#"), but the analysis can be
# run without them (if runMsV is TRUE and at least one variable remains in each category); 2 - the analysis can't be run
chkMsV <- function(inpVar = list(), inpMsV = FALSE) {
    if (!any(vapply(inpVar, function(x) any(grepl("^#", x)), logical(1)))) return(0)

    ifelse(inpMsV && all(vapply(inpVar, function(x) length(x) == 0 || !all(grepl("^#", x)), logical(1))), 1, 2)
}

# the number of levels of the within-subject factors, the levels, and the cells for GLM with WSFACTOR:
# [[1]] rm, [[2]] rmCells, [[3]] number of levels; NULL if the variables don't match the factors
getRpM <- function(crrSPS = character(0), inpVar = character(0)) {
    crrWSF <- getLst(crrSPS, "WSFACTOR\\s*=")
    # each WSFACTOR has a name followed by the number of levels, the contrast (may be left out) and a further parameter
    posLvl <- grep("^\\d+$", crrWSF)
    numLvl <- as.integer(crrWSF[posLvl])
    if (length(posLvl) == 0 || any(posLvl < 2) || length(inpVar) != prod(numLvl)) {
        warning("GLM with WSFACTOR: the number of within-subject variables does not match the number of levels.",
                call. = FALSE)
        return(NULL)
    }
    rmFct  <- vector("list", length(posLvl))
    cmbLvl <- character(0)
    for (j in seq_along(posLvl)) {
        lvlFct <- paste0(crrWSF[posLvl[j] - 1], seq_len(numLvl[j]))
        rmFct[[j]] <- list(label = crrWSF[posLvl[j] - 1], levels = lvlFct)
        cmbLvl <- if (j == 1) lvlFct else paste(rep(cmbLvl, each = numLvl[j]), rep(lvlFct, length(cmbLvl)), sep = ", ")
    }
    rmCll <- lapply(seq_along(cmbLvl), function(j) list(measure = inpVar[j], cell = strSpl(cmbLvl[j], ",")))
    # TO-DO: extract contrasts

    list(rmFct, rmCll, numLvl)
}

# the blocks of REGRESSION (each METHOD-subcommand adds a block; jmv does not support BACKWARD, REMOVE, and TEST)
getBlk <- function(crrSPS = character(0), crrVar = list(), dtaFrm = NULL) {
    outBlk <- list()
    for (crrLne in grep("^METHOD\\s*=", crrSPS, value = TRUE)) {
        if (grepl("^METHOD\\s*=\\s*(BACKWARD|REMOVE|TEST)", crrLne)) {
            warning("REGRESSION: The METHODs BACKWARD, REMOVE and TEST are currently not implemented.", call. = FALSE)
            next
        }
        blkVar <- strSpl(sub("^METHOD\\s*=\\s*(ENTER|STEPWISE|FORWARD)", "", crrLne), "\\s+|,")
        blkVar <- fixVar(blkVar, crrLne, names(dtaFrm), FALSE)
        blkVar <- setdiff(blkVar[!grepl("^#", blkVar)], unlist(outBlk))
        if (length(blkVar) > 0) outBlk[[length(outBlk) + 1]] <- as.list(blkVar)
    }
    # without variables in METHOD, all independent variables are entered in one block
    if (length(outBlk) == 0) outBlk <- list(as.list(c(crrVar[[2]], crrVar[[3]])))

    outBlk
}

# the reference levels (the most frequent level) of the factors
getRfL <- function(facVar = character(0), dtaFrm = NULL) {
    facVar <- facVar[facVar %in% names(dtaFrm)]
    if (length(facVar) == 0) return(NULL)

    lapply(facVar, function(x) list(var = x, ref = names(which.max(table(dtaFrm[, x])))))
}

# comments for the analysis (e.g., missing variables) and the comments from the converter
getCmt <- function(inpMsV = 0, inpSPS = character(0), inpCmt = character(0)) {
    outCmt <- character(0)
    if        (inpMsV == 1) {
        outCmt <- c(outCmt, paste("# The analysis below (jmv::...) can be run but (at least) one variable is missing.",
                                  "The results are therefore going to be different from the results obtained in SPSS."))
    } else if (inpMsV == 2) {
        outCmt <- c(outCmt, "# The analysis below (jmv::...) involves variables that are not contained in the dataset;",
                    "# it is therefore commented out (begins with \"#\") so that it is not run.",
                    paste("# If the command is commented out although you tried to enforce running analyses containing",
                          "missing variables (runMsV = TRUE), all variables within one category (e.g., dependent) were",
                          "missing."))
    }
    if (any(grepl("ZRE_\\d+", inpSPS))) {
        outCmt <- c(outCmt, paste("# Saving residuals or std. residuals is often done to evaluate whether they are",
                                  "normally distributed, etc. jamovi often offers this within analyses."))
    } else if (any(grepl("MAH_\\d+", inpSPS))) {
        outCmt <- c(outCmt, paste("# Saving the Mahalanobis distance is done to evaluate whether the data contain",
                                  "multivariate outliers; jamovi needs to do this with syntax."))
    }
    if (length(inpCmt) > 0) outCmt <- c(outCmt, paste("#", inpCmt[nzchar(inpCmt)]))

    outCmt
}

# ======================================================================================================================
# Arguments of the jmv-functions
# ======================================================================================================================

# the default values of the arguments (the options of the function in jmv)
getArg <- function(crrFnc = "") {
    fncNme <- sub("^jmv::", "", crrFnc)
    optObj <- get(paste0(ifelse(fncNme == "ANOVA", "anova", fncNme), "Options"), envir = asNamespace("jmv"))
    crrArg <- as.list(optObj$new()$values())
    # options with the default NULL (vars, group, splitBy, ...) are not contained in values(); the complete list (in
    # the order of the arguments of the function) is obtained from the arguments of the initializer
    allNme <- setdiff(names(formals(optObj$public_methods$initialize)), c("...", "levels"))
    if (length(allNme) > 0) {
        rtnArg <- stats::setNames(vector("list", length(allNme)), allNme)
        crrNme <- intersect(allNme, names(crrArg))
        rtnArg[crrNme] <- crrArg[crrNme]
        return(rtnArg)
    }

    crrArg[setdiff(names(crrArg), "levels")]
}

# updates the arguments (NULL does not change the argument)
updArg <- function(crrArg = list(), addArg = list()) {
    for (addNme in names(addArg)) {
        if (!(addNme %in% names(crrArg))) {
            warning(sprintf("\"%s\" is not a valid argument of this jmv-function (omitted).", addNme), call. = FALSE)
        } else if (!is.null(addArg[[addNme]])) {
            crrArg[[addNme]] <- addArg[[addNme]]
        }
    }

    crrArg
}

# removes the arguments that have the default value
rmvDfl <- function(crrArg = list(), crrFnc = "") {
    defArg <- getArg(crrFnc)
    for (argNme in intersect(names(defArg), names(crrArg))) {
        if (identical(crrArg[[argNme]], defArg[[argNme]])) crrArg[[argNme]] <- NULL
    }

    crrArg
}

# confidence intervals: SPSS is inconsistent: with EXAMINE it is CINTERVAL and a percent value, with T-TEST it is
# CRITERIA=CI and a proportion (0 - 1), with NPTESTS it is CRITERIA ... CILEVEL; the default is 95
argCI <- function(crrSPS = character(0), ci4ES = FALSE, ci4Std = FALSE, ci4EMM = FALSE) {
    lneCI  <- crrSPS[grepl("^CINTERVAL|^CRITERIA|^CI\\s+|^METHOD.*?CI|^STATISTICS", crrSPS)]
    crrCIW <- suppressWarnings(as.numeric(strSpl(gsub("^.*?CI\\(|^.*?CILEVEL\\s*=|^.*?CIN\\(|^CINTERVAL|\\).*$", "",
                                                      lneCI), "\\s+")[1]))
    crrCIW <- if (is.na(crrCIW)) 95 else round(crrCIW * ifelse(crrCIW <= 1, 100, 1), 4)
    outCI  <- list(ci = TRUE, ciWidth = crrCIW)
    if (ci4ES)  outCI <- c(outCI, list(ciES     = TRUE, ciWidthES     = crrCIW))
    if (ci4Std) outCI <- c(outCI, list(ciStdEst = TRUE, ciWidthStdEst = crrCIW))
    if (ci4EMM) outCI <- c(outCI, list(ciEmm    = TRUE, ciWidthEmm    = crrCIW))

    outCI
}

# contrasts
argCon <- function(crrSPS = character(0)) {
    lstCon <- lapply(grep("^CONTRAST", crrSPS, value = TRUE), function(x) {
        splCon <- strSpl(sub("^CONTRAST\\(", "", x), "\\)\\s*=")
        list(var = splCon[1], type = sub("special", "deviation", tolower(strSpl(splCon[2], "\\(")[1])))
    })

    list(contrasts = lstCon)
}

# estimated marginal means (PLOT = PROFILE (...) ERRORBAR = ...)
argEmm <- function(crrSPS = character(0)) {
    lnePlt <- grep("^PLOT.*PROFILE", crrSPS, value = TRUE)[1]
    trmEmm <- strSpl(sub("\\).*$", "", sub("^[^(]*\\(", "", lnePlt)), "\\s+")
    errBar <- ifelse(grepl("ERRORBAR", lnePlt),
                     tolower(sub("^NO$", "NONE", strSpl(sub("^.*ERRORBAR\\s*=\\s*", "", lnePlt), "\\(|\\s+")[1])), "ci")
    list(emMeans = fmtTrm(trmEmm), emmPlots = TRUE,
         emmPlotError = ifelse(errBar %in% c("none", "ci", "se"), errBar, "ci"),
         emmTables = any(grepl("^EMMEANS.*TABLES", crrSPS)))
    # two further arguments that are not implemented: emmWeights and ciWidthEmm
}

# handling of missing values: the keywords of the subcommand MISSING (upper case; character(0) if it is not given)
getMsV <- function(crrSPS = character(0)) {
    msvSub <- crrSPS[grepl("^MISSING", crrSPS)]
    if (length(msvSub) == 0) return(character(0))
    msvKwd <- toupper(unlist(strsplit(sub("^MISSING", "", msvSub), "[[:space:],=]+")))

    msvKwd[nzchar(msvKwd)]
}

# jamovi's option miss: "listwise" or (otherwise) "perAnalysis"
argMsV <- function(crrSPS = character(0)) {
    list(miss = ifelse("LISTWISE" %in% getMsV(crrSPS), "listwise", "perAnalysis"))
}

# SPSS's and jamovi's handling of missing values are classified as: "sep" - each variable / analysis / table uses all
# of its valid cases; "pair" - each pair of variables uses all of its valid cases; "list" - cases with a missing value
# in any of the variables are excluded from the whole analysis. If the jmv-function has the argument miss (t-tests,
# one-way ANOVA), "sep" and "list" are set according to SPSS and there is no difference. Otherwise, the handling of
# jamovi is fixed (second element), and if it differs from SPSS (the MISSING subcommand or the default of the
# command; first element), a comment is added in front of the jmv-command. Returns the arguments and the comments.
cnvMsV <- function(crrSPS = character(0), crrTyp = "", crrArg = list(), crrVar = list()) {
    msvTbl <- list(dsc = c("sep", "sep"), exm = c("list", "sep"), frq = c("sep", "sep"), grp = c("list", "sep"),
                   mns = c("sep", "sep"), kst = c("sep", "sep"), tti = c("sep", "sep"), mwt = c("sep", "sep"),
                   ttp = c("sep", "sep"), wcp = c("sep", "sep"), tt1 = c("sep", "sep"), onw = c("sep", "sep"),
                   uni = c("list", "list"), grm = c("list", "list"), cor = c("pair", "pair"), ncr = c("pair", "pair"),
                   scp = c("list", "pair"), reg = c("list", "list"), crs = c("sep", "sep"))
    msvKwd <- getMsV(crrSPS)
    if (!crrTyp %in% names(msvTbl)) return(list(arg = crrArg, cmt = character(0)))
    spsCls <- msvTbl[[crrTyp]][1]
    if ("LISTWISE" %in% msvKwd) {
        spsCls <- "list"
    } else if ("PAIRWISE" %in% msvKwd) {
        spsCls <- "pair"
    } else if (any(c("ANALYSIS", "VARIABLEWISE", "VARIABLE", "TABLE") %in% msvKwd)) {
        spsCls <- "sep"
    }
    jmvCls <- msvTbl[[crrTyp]][2]
    if ("miss" %in% names(crrArg) && spsCls %in% c("sep", "list")) {
        jmvCls <- spsCls
        if (length(msvKwd) > 0) crrArg$miss <- ifelse(spsCls == "list", "listwise", "perAnalysis")
    }

    # the handling differs only if more than one variable (more than two for pairs) is involved
    nmbVar <- length(unique(unlist(crrVar[switch(crrTyp, scp = c(1, 3), reg = 1:3, 1)])))
    outCmt <- character(0)
    if (spsCls != jmvCls && nmbVar > ifelse("pair" %in% c(spsCls, jmvCls), 2, 1)) {
        clsDsc <- c(sep = "separately for each variable / analysis (all valid cases are used)",
                    pair = "pairwise (for each pair of variables, all of its valid cases are used)",
                    list = "listwise (cases with a missing value in any variable are excluded from the whole analysis)")
        outCmt <- c(sprintf("Handling of missing values: SPSS uses %s%s,",
                            ifelse(length(msvKwd) > 0, "", "by default "), clsDsc[spsCls]),
                    sprintf("jamovi uses %s. The results may therefore differ from the results obtained in SPSS.",
                            clsDsc[jmvCls]))
    }
    if ("INCLUDE" %in% msvKwd) {
        outCmt <- c(outCmt, "MISSING=INCLUDE: SPSS treats user-defined missing values as valid, jamovi always excludes",
                    "them. The results may therefore differ from the results obtained in SPSS.")
    }
    if ("REPORT" %in% msvKwd) {
        outCmt <- c(outCmt, "MISSING=REPORT: SPSS treats missing values of the factors as a category, jamovi can't do",
                    "that. The results may therefore differ from the results obtained in SPSS.")
    }
    if ("DEPENDENT" %in% msvKwd) {
        outCmt <- c(outCmt, "MISSING=DEPENDENT: SPSS treats missing values of the grouping variables as valid, jamovi",
                    "excludes them. The results may therefore differ from the results obtained in SPSS.")
    }
    if ("MEANSUBSTITUTION" %in% msvKwd) {
        outCmt <- c(outCmt, "MISSING=MEANSUBSTITUTION: SPSS replaces missing values by the mean, jamovi excludes cases",
                    "listwise. The results may therefore differ from the results obtained in SPSS.")
    }

    list(arg = crrArg, cmt = outCmt)
}

# post-hoc tests: POSTHOC = effects (tests)
argPHT <- function(crrSPS = character(0), crrFnc = "") {
    # those post-hoc tests are not implemented in jamovi anyway
    excPHT <- c("snk", "btukey", "duncan", "dunnett", "dunnettl", "dunnettr", "lsd", "sidak", "gt2", "gabriel", "fregw",
                "qregw", "t2", "t3", "c", "waller")
    if        (crrFnc %in% c("jmv::anovaRM", "jmv::ANOVA", "jmv::ancova")) {
        excPHT <- c(excPHT, "gamesHowell")
    } else if (crrFnc == "jmv::anovaOneW") {
        excPHT <- c(excPHT, "scheffe", "bonf", "holm")
    } else {
        stop(sprintf("argPHT: Not implemented for \"%s\" (or parameter crrFnc not given).", crrFnc))
    }
    # the effects are before the tests (in parentheses): e.g., POSTHOC = Group Time*Group (TUKEY BONFERRONI)
    lnePHT <- getLst(crrSPS, c("^POSTHOC\\s*=", "ALPHA\\(.*?\\)"), FALSE)[1]
    effPHT <- strSpl(gsub("\\(.*?\\)", " ", lnePHT), "\\s+")
    tstPHT <- unlist(regmatches(lnePHT, gregexpr("\\(([^)]*)\\)", lnePHT)))
    tstPHT <- strSpl(gsub("bonferroni", "bonf holm", tolower(gsub("[()]", " ", tstPHT))), "\\s+")
    tstPHT <- unique(sub("^gh$", "gamesHowell", tstPHT))
    tstPHT <- tstPHT[nzchar(tstPHT) & !(tstPHT %in% excPHT)]
    if (length(tstPHT) == 0) tstPHT <- "tukey"

    if (crrFnc == "jmv::anovaOneW") {
        list(phMethod = tstPHT[1])
    } else {
        list(postHoc = lapply(effPHT, function(x) strSpl(x, "\\*")), postHocCorr = as.list(tstPHT))
    }
}

# the type of the sum of squares (jmv has no type 4; anovaRM does not support type 1)
argSS <- function(crrSPS = character(0), crrFnc = "") {
    strSS <- getLst(crrSPS, c("^METHOD\\s*=", "SSTYPE\\(", "\\)"))
    if (length(strSS) == 0 || strSS[1] == "4" || (strSS[1] == "1" && crrFnc == "jmv::anovaRM")) "3" else strSS[1]
}

# percentiles and quantiles: EXAMINE: PERCENTILES(10,50,90)=EMPIRICAL, FREQUENCIES: PERCENTILES=10 50 90 and NTILES=4
argTls <- function(crrSPS = character(0)) {
    outTls <- list()
    lnePct <- grep("^PERCENTILES", crrSPS, value = TRUE)[1]
    lneNtl <- grep("^NTILES", crrSPS, value = TRUE)[1]
    if (!is.na(lnePct)) {
        valPct <- sub("^[^=]*=", "", lnePct)
        if (grepl("\\(", lnePct)) valPct <- sub("\\).*$", "", sub("^[^(]*\\(", "", lnePct))
        outTls <- c(outTls, list(pc = TRUE, pcValues = paste(strSpl(valPct, "\\s+|,"), collapse = ",")))
    }
    if (!is.na(lneNtl)) {
        outTls <- c(outTls, list(pcEqGr = TRUE, pcNEqGr = as.integer(strSpl(sub("^[^=]*=", "", lneNtl), "\\s+")[1])))
    }

    outTls
}

# ======================================================================================================================
# Formatting of the arguments (as text, such that it is evaluated as it is: variables as vars(a, b), lists as list(...))
# ======================================================================================================================

# text that is written as it is (without quotation marks)
rawTxt <- function(inpTxt = "") structure(inpTxt, class = "rawTxt")

# variable names that are not valid in R are enclosed in backticks
fmtNme <- function(inpNme = character(0)) {
    ifelse(make.names(inpNme) == inpNme, inpNme, paste0("`", inpNme, "`"))
}

# variables: one variable as name, several as vars(a, b); NULL if there are none
fmtVar <- function(inpVar = character(0)) {
    if (length(inpVar) == 0 || anyNA(inpVar)) return(NULL)

    rawTxt(ifelse(length(inpVar) > 1, paste0("vars(", paste(fmtNme(inpVar), collapse = ", "), ")"), fmtNme(inpVar)))
}

# terms (a*b is an interaction) as formula
fmtTrm <- function(inpVar = character(0)) {
    if (length(inpVar) == 0) return(NULL)

    rawTxt(paste0("~ ", paste(vapply(strsplit(inpVar, "[*:]"), function(x) paste(fmtNme(trimws(x)), collapse = ":"),
                                     character(1)), collapse = " + ")))
}

# converts an R-object into text (the format of jmv-syntax): character vectors are enclosed in quotation marks, vectors
# with more than one element in c(), lists in list()
dpsVal <- function(inpVal = NULL) {
    if (inherits(inpVal, "rawTxt")) return(paste(unclass(inpVal), collapse = ""))
    if (is.null(inpVal)) return("NULL")
    if (is.list(inpVal)) {
        lstTxt <- vapply(inpVal, dpsVal, character(1))
        if (!is.null(names(inpVal))) {
            lstTxt <- ifelse(nzchar(names(inpVal)), paste0(names(inpVal), " = ", lstTxt), lstTxt)
        }
        return(paste0("list(", paste(lstTxt, collapse = ", "), ")"))
    }
    vecTxt <- as.character(inpVal)
    if (is.character(inpVal)) vecTxt <- paste0("\"", gsub("([\"\\\\])", "\\\\\\1", inpVal), "\"")
    if (length(vecTxt) > 1) paste0("c(", paste(vecTxt, collapse = ", "), ")") else vecTxt
}

# ======================================================================================================================
# AGGREGATE: converted using aggregate_omv (calculating the aggregations) and arrange_cols_omv (removing the columns
# that are not required)
# ======================================================================================================================

# the SPSS-functions of AGGREGATE that can be converted, and the suffix that aggregate_omv appends to the variable
# (N and NU: number of valid cases / of cases, NMISS and NUMISS: number of missing values)
aggFnc <- c(N = "N", NU = "N", NMISS = "Mss", NUMISS = "Mss", MEAN = "Mn", MEDIAN = "Mdn", SUM = "Sum", SD = "SD",
            MIN = "Min", MAX = "Max")
# the arguments of aggregate_omv for these suffixes
aggClc <- c(N = "clcN", Mss = "clcMss", Mn = "clcMn", Mdn = "clcMdn", Sum = "clcSum", SD = "clcSD", Min = "clcMin",
            Max = "clcMax")

# the mode of an AGGREGATE-command: "REPLACE" (the aggregated data replace the active data set; SPSS: default),
# "ADDVARIABLES" (the aggregated variables are added to the active data set), or "FILE" (the aggregated data are written
# to a file or another data set: not converted)
aggMde <- function(crrCmd = "") {
    ptnOut <- "^.*?\\bOUTFILE\\s*=\\s*(\\*|'[^']*'|\"[^\"]*\"|[^\\s/]+).*$"
    outFle <- if (grepl(ptnOut, crrCmd, ignore.case = TRUE, perl = TRUE)) {
        sub(ptnOut, "\\1", crrCmd, ignore.case = TRUE, perl = TRUE)
    } else {
        "*"
    }
    if (outFle != "*") return("FILE")

    if (grepl("\\bMODE\\s*=\\s*ADDVARIABLES", crrCmd, ignore.case = TRUE)) "ADDVARIABLES" else "REPLACE"
}

# parses an AGGREGATE-command: returns a list with the break variables (brk) and whether they are sorted in descending
# order (dsc), a data frame (def) with the aggregated variables (tgt: name of the new variable; lbl: label; fnc: SPSS-
# function; src: source variable; sfx: suffix that aggregate_omv appends to the source variable) that can be converted,
# and comments (cmt); NULL if nothing can be converted (the reasons are issued as warnings)
aggPrs <- function(crrCmd = "", allVar = character(0)) {
    crrSub <- spSub(sub("\\.\\s*$", "", trimws(crrCmd)))
    crrSub[1] <- trimws(sub("^AGGREGATE\\s*", "", crrSub[1]))
    crrSub <- crrSub[nzchar(crrSub)]
    brkVar <- character(0)
    brkDsc <- logical(0)
    aggDef <- data.frame(tgt = character(0), lbl = character(0), fnc = character(0), src = character(0),
                         sfx = character(0), stringsAsFactors = FALSE)
    crrCmt <- character(0)
    ptnFnc <- "([A-Za-z]+)(\\.\\d*)?\\s*(?:\\(([^)]*)\\))?"
    ptnTgt <- "([^\\s'\"]+)(?:\\s*(['\"])(.*?)\\2)?"
    for (crrDef in crrSub) {
        if (grepl("^(OUTFILE|MODE|OVERWRITE)\\s*=|^(PRESORTED|DOCUMENT)", crrDef, ignore.case = TRUE)) {
            next
        } else if (grepl("^MISSING\\s*=", crrDef, ignore.case = TRUE)) {
            crrCmt <- c(crrCmt, paste("MISSING=COLUMNWISE: SPSS treats a case as missing for all aggregations if it is",
                                      "missing for one of the variables; aggregate_omv aggregates each variable using",
                                      "its valid values (the results may differ from SPSS)."))
        } else if (grepl("^BREAK(\\s|=|$)", crrDef, ignore.case = TRUE)) {
            brkTkn <- strSpl(gsub("\\(", " (", sub("^BREAK\\s*=?\\s*", "", crrDef, ignore.case = TRUE)), "\\s+")
            crrGrp <- character(0)
            for (crrTkn in brkTkn) {
                if (grepl("^\\([AaDd]\\)$", crrTkn)) {
                    brkFix <- fixVar(crrGrp, crrCmd, allVar)
                    brkVar <- c(brkVar, brkFix)
                    brkDsc <- c(brkDsc, rep(grepl("^\\([Dd]\\)$", crrTkn), length(brkFix)))
                    crrGrp <- character(0)
                } else {
                    crrGrp <- c(crrGrp, crrTkn)
                }
            }
            if (length(crrGrp) > 0) {
                brkFix <- fixVar(crrGrp, crrCmd, allVar)
                brkVar <- c(brkVar, brkFix)
                brkDsc <- c(brkDsc, rep(FALSE, length(brkFix)))
            }
        } else if (grepl("=", crrDef, fixed = TRUE)) {
            # aggregated variables: target1 'label1' target2 ... = FUNCTION1(var1 var2) FUNCTION2(var3) ...
            eqlPos <- regexpr("\001", qtdMap(crrDef, function(x) gsub("=", "\001", x, fixed = TRUE)), fixed = TRUE)
            lhsStr <- trimws(substr(crrDef, 1, eqlPos - 1))
            rhsStr <- trimws(substring(crrDef, eqlPos + 1))
            tgtMtc <- regmatches(lhsStr, gregexpr(ptnTgt, lhsStr, perl = TRUE))[[1]]
            tgtNme <- sub(ptnTgt, "\\1", tgtMtc, perl = TRUE)
            tgtLbl <- sub(ptnTgt, "\\3", tgtMtc, perl = TRUE)
            fncMtc <- regmatches(rhsStr, gregexpr(ptnFnc, rhsStr, perl = TRUE))[[1]]
            prsFnc <- data.frame(fnc = character(0), src = character(0), stringsAsFactors = FALSE)
            for (crrMtc in fncMtc) {
                crrFnc <- toupper(sub(ptnFnc, "\\1", crrMtc, perl = TRUE))
                crrArg <- strSpl(sub(ptnFnc, "\\3", crrMtc, perl = TRUE), "[\\s,]+")
                if (!(crrFnc %in% names(aggFnc))) {
                    # (the arguments of these functions can't be assigned to targets; 1 target is assumed)
                    prsFnc <- rbind(prsFnc, data.frame(fnc = crrFnc, src = NA_character_, stringsAsFactors = FALSE))
                } else if (length(crrArg) == 0 && crrFnc %in% c("N", "NU")) {
                    # number of cases in the group (without argument): a variable with the value 1 is used
                    prsFnc <- rbind(prsFnc, data.frame(fnc = crrFnc, src = "jmvCse", stringsAsFactors = FALSE))
                } else {
                    prsFnc <- rbind(prsFnc, data.frame(fnc = crrFnc, src = fixVar(crrArg, crrCmd, allVar),
                                                       stringsAsFactors = FALSE))
                }
            }
            if (length(tgtNme) != nrow(prsFnc)) {
                warning(sprintf(paste("AGGREGATE: the number of new variables (%d) differs from the number of",
                                      "aggregations (%d) in \"%s\": not converted."),
                                length(tgtNme), nrow(prsFnc), crrDef), call. = FALSE)
                next
            }
            for (j in seq_along(tgtNme)) {
                if (is.na(prsFnc$src[j]) || grepl("^#", prsFnc$src[j])) {
                    warning(sprintf("AGGREGATE: %s (new variable: %s) is not converted (%s).", prsFnc$fnc[j],
                                    tgtNme[j], "not supported or variable missing"), call. = FALSE)
                    crrCmt <- c(crrCmt, sprintf("%s = %s: not converted (not supported or variable missing).",
                                                tgtNme[j], prsFnc$fnc[j]))
                    next
                }
                aggDef <- rbind(aggDef, data.frame(tgt = tgtNme[j], lbl = tgtLbl[j], fnc = prsFnc$fnc[j],
                                                   src = prsFnc$src[j], sfx = aggFnc[[prsFnc$fnc[j]]],
                                                   stringsAsFactors = FALSE))
            }
        }
    }
    if (any(grepl("^#", brkVar))) {
        warning("AGGREGATE: break variable(s) not found: not converted.", call. = FALSE)
        return(NULL)
    }
    if (nrow(aggDef) == 0) {
        warning(sprintf("AGGREGATE: none of the aggregations can be converted: %s", crrCmd), call. = FALSE)
        return(NULL)
    }

    list(brk = brkVar, dsc = brkDsc, def = aggDef, cmt = crrCmt)
}

# converts an AGGREGATE-command (SPSS) into an aggregation of the data set using aggregate_omv. For this, it is
# determined which aggregations (mean, median, etc.) are required; they are calculated for all variables that are
# aggregated, and the columns that are not required are removed using arrange_cols_omv. Depending on the mode (see
# aggMde), the aggregated data are the new data set (MODE=REPLACE: the break variables followed by the new variables,
# sorted by the break variables), or the new variables are added to the data set (MODE=ADDVARIABLES). The function
# returns a list with the new data set (dta) and comments (cmt), or NULL if the command can't be converted (as warning)
aggSPS <- function(dtaFrm = NULL, crrCmd = "") {
    # "$" in names is replaced (see sps2jmv)
    names(dtaFrm) <- gsub("$", "_", names(dtaFrm), fixed = TRUE)
    crrCmd <- qtdMap(crrCmd, function(y) gsub("([A-Za-z0-9_.@])\\$", "\\1_", y))
    crrMde <- aggMde(crrCmd)
    if (crrMde == "FILE") {
        warning("AGGREGATE writes the aggregated data to another file / data set: not converted.", call. = FALSE)
        return(NULL)
    }
    aggPrm <- aggPrs(crrCmd, names(dtaFrm))
    if (is.null(aggPrm)) return(NULL)
    aggDef <- aggPrm$def
    brkVar <- aggPrm$brk
    orgFrm <- dtaFrm
    # a variable with the value 1 (to count cases) and a break variable with the value 1 (if there is none, i.e., the
    # aggregation is carried out over all cases) are added to the data
    if ("jmvCse" %in% aggDef$src) dtaFrm[, "jmvCse"] <- rep(1L, nrow(dtaFrm))
    grpVar <- brkVar
    if (length(grpVar) == 0) {
        dtaFrm[, "jmvBrk"] <- rep(1L, nrow(dtaFrm))
        grpVar <- "jmvBrk"
    }
    # [1] aggregate_omv calculates each of the aggregations for each of the variables
    clcUse <- names(aggClc) %in% aggDef$sfx
    aggFrm <- do.call(aggregate_omv, c(list(dtaInp = dtaFrm, varAgg = unique(aggDef$src), grpAgg = grpVar, drpNA = TRUE,
                                            varAdj = TRUE), as.list(stats::setNames(clcUse, aggClc))))
    # [2] the columns with the results that are required are copied to the names of the new variables (the label is
    # the description; copying before assigning, as the name of a new variable may be one of the other columns)
    clmReq <- lapply(sprintf("%s_%s", aggDef$src, aggDef$sfx), function(x) aggFrm[, x])
    for (j in seq_len(nrow(aggDef))) {
        aggFrm[, aggDef$tgt[j]] <- clmReq[[j]]
        if (nzchar(aggDef$lbl[j])) attr(aggFrm[, aggDef$tgt[j]], "jmv-desc") <- aggDef$lbl[j]
    }
    # [3] all other columns are removed using arrange_cols_omv (see selCol)
    aggFrm <- selCol(aggFrm, c(brkVar, unique(aggDef$tgt)))
    # the attributes of the break variables (e.g., the codes of the levels) are retained, and the data are sorted
    for (crrBrk in brkVar) {
        orgAtt <- attributes(orgFrm[, crrBrk])
        for (crrAtt in setdiff(names(orgAtt), c("levels", "class", "names", "dim", "dimnames"))) {
            if (is.null(attr(aggFrm[, crrBrk], crrAtt))) attr(aggFrm[, crrBrk], crrAtt) <- orgAtt[[crrAtt]]
        }
    }
    if (length(brkVar) > 0) aggFrm <- sort_omv(dtaInp = aggFrm, varSrt = paste0(ifelse(aggPrm$dsc, "-", ""), brkVar))

    # [4] MODE=ADDVARIABLES: the new variables are added to the data set (the values are repeated for each case)
    if (crrMde == "ADDVARIABLES") {
        mkKey <- function(inpFrm) {
            if (length(brkVar) == 0) return(rep("", nrow(inpFrm)))
            do.call(paste, c(unname(lapply(inpFrm[brkVar], as.character)), sep = "\r"))
        }
        keyIdx <- match(mkKey(orgFrm), mkKey(aggFrm))
        for (crrTgt in unique(aggDef$tgt)) {
            newCol <- aggFrm[, crrTgt][keyIdx]
            attr(newCol, "jmv-desc") <- attr(aggFrm[, crrTgt], "jmv-desc")
            orgFrm[, crrTgt] <- newCol
        }
        aggFrm <- orgFrm
    }

    crrCmt <- c(sprintf("# AGGREGATE (MODE=%s; aggregate_omv and arrange_cols_omv): %s", crrMde,
                        if (length(brkVar) == 0) "all cases" else paste("break variable(s):", paste0(brkVar, ifelse(
                            aggPrm$dsc, " (D)", ""), collapse = ", "))),
                sprintf("#   %s = %s(%s)", aggDef$tgt, aggDef$fnc, ifelse(aggDef$src == "jmvCse", "", aggDef$src)),
                if (length(aggPrm$cmt) > 0) paste("# ", aggPrm$cmt))
    if (length(brkVar) > 0 && anyNA(orgFrm[brkVar])) {
        crrCmt <- c(crrCmt, paste("# Cases with a missing value in a break variable are excluded (SPSS treats missing",
                                  "values as a separate group)."))
    }

    list(dta = aggFrm, cmt = crrCmt)
}

# splits the commands of a data set at the commands that replace the data set (AGGREGATE with MODE=REPLACE, MATCH FILES,
# ADD FILES, CASESTOVARS, and VARSTOCASES): the commands that
# follow use the aggregated data; returns a list with an entry for each of the data sets, containing the command that
# aggregates the preceding data set (cmd; NULL for the first data set) and the commands (stm)
splAgg <- function(crrSPS = character(0)) {
    isAgg <- vapply(crrSPS, function(x) {
        cmdKnd(x) == "rpl" || (cmdKnd(x) == "agg" && aggMde(x) == "REPLACE")
    }, logical(1), USE.NAMES = FALSE)
    segLst <- list(list(cmd = NULL, stm = character(0)))
    for (i in seq_along(crrSPS)) {
        if (isAgg[i]) {
            segLst <- c(segLst, list(list(cmd = crrSPS[i], stm = character(0))))
        } else {
            segLst[[length(segLst)]]$stm <- c(segLst[[length(segLst)]]$stm, crrSPS[i])
        }
    }

    segLst
}

# ======================================================================================================================
# Commands that modify the variables (columns) of the data set: VARIABLE LABELS (label_vars_omv), VARIABLE LEVEL (the
# type of the column determines the measure type in jamovi), RENAME VARIABLES, SORT VARIABLES and DELETE VARIABLES
# (arrange_cols_omv); selecting variables is always done using arrange_cols_omv (otherwise, the attributes of the data
# set and of the columns would be lost)
# ======================================================================================================================

# selects the variables varSel (in this order) using arrange_cols_omv, which keeps the attributes of the data set and
# the columns (the warning that variables are dropped is not wanted)
selCol <- function(dtaFrm = NULL, varSel = character(0)) {
    varSel <- unique(varSel[varSel %in% names(dtaFrm)])
    if (length(varSel) == 0) return(dtaFrm)
    if (length(varSel) == 1) {
        # arrange_cols_omv would return a vector if only one column is selected
        attLst <- bckAtt(dtaFrm)
        dtaFrm <- dtaFrm[, varSel, drop = FALSE]
        return(rstAtt(dtaFrm, attLst))
    }

    withCallingHandlers(arrange_cols_omv(dtaInp = dtaFrm, varOrd = varSel),
                        warning = function(w) {
                            if (grepl("not contained in varOrd", conditionMessage(w), fixed = TRUE)) {
                                invokeRestart("muffleWarning")
                            }
                        })
}

# selects the rows (keepRow: logical or positions) keeping the attributes of the data set and the columns
selRow <- function(dtaFrm = NULL, keepRow = TRUE) {
    attLst <- bckAtt(dtaFrm)
    dtaFrm <- dtaFrm[keepRow, , drop = FALSE]
    rownames(dtaFrm) <- NULL

    rstAtt(dtaFrm, attLst)
}

# evaluates the function fncExp and collects the warnings and errors (that are not issued) in msg; in case of an error,
# the result is rstVal
cptMsg <- function(fncExp = NULL, rstVal = NULL) {
    msgLst <- character(0)
    rtnVal <- withCallingHandlers(
        tryCatch(fncExp(), error = function(e) {
            msgLst <<- c(msgLst, conditionMessage(e))
            rstVal
        }),
        warning = function(w) {
            msgLst <<- c(msgLst, conditionMessage(w))
            invokeRestart("muffleWarning")
        })

    list(val = rtnVal, msg = msgLst)
}

# the argument of a subcommand (e.g., "ID" in "ID=id1 id2"), NULL if the subcommand does not exist
subArg <- function(crrSub = character(0), subKwd = "") {
    selSub <- grep(paste0("^", subKwd, "(\\s|=|$)"), crrSub, ignore.case = TRUE)
    if (length(selSub) == 0) return(NULL)

    trimws(sub(paste0("^", subKwd, "\\s*=?\\s*"), "", crrSub[selSub[1]], ignore.case = TRUE))
}

# the variables (TO and ALL are resolved) that are the argument of a subcommand; NULL if the subcommand does not exist
varArg <- function(crrSub = character(0), subKwd = "", crrCmd = "", allVar = character(0)) {
    crrArg <- subArg(crrSub, subKwd)
    if (is.null(crrArg)) return(NULL)

    fixVar(strSpl(crrArg, "\\s+"), crrCmd, allVar)
}

# "$" in names is replaced (see sps2jmv)
fixDlr <- function(crrCmd = "") qtdMap(crrCmd, function(y) gsub("([A-Za-z0-9_.@])\\$", "\\1_", y))

# VARIABLE LABELS (the labels are assigned using label_vars_omv)
lblVrs <- function(dtaFrm = NULL, crrCmd = "") {
    crrSub <- spSub(crrCmd)
    crrSub[1] <- sub("^VARIABLE LABELS\\s*", "", crrSub[1])
    ptnLbl <- "([^\\s'\"/]+)\\s*(['\"])(.*?)\\2"
    lblNme <- character(0)
    lblTxt <- character(0)
    for (crrLbl in crrSub[nzchar(crrSub)]) {
        crrMtc <- regmatches(crrLbl, gregexpr(ptnLbl, crrLbl, perl = TRUE))[[1]]
        lblNme <- c(lblNme, sub(ptnLbl, "\\1", crrMtc, perl = TRUE))
        lblTxt <- c(lblTxt, sub(ptnLbl, "\\3", crrMtc, perl = TRUE))
    }
    lblNme <- vapply(lblNme, function(x) fixVar(x, crrCmd, names(dtaFrm)), character(1), USE.NAMES = FALSE)
    fndVar <- !grepl("^#", lblNme)
    if (!any(fndVar)) return(dtaFrm)

    label_vars_omv(dtaInp = dtaFrm, varLbl = data.frame(varNme = lblNme[fndVar], varLbl = lblTxt[fndVar],
                                                        stringsAsFactors = FALSE))
}

# the column with the type that corresponds to the measurement level given by VARIABLE LEVEL: SCALE - numeric
# (Continuous in jamovi), NOMINAL - factor (Nominal), ORDINAL - ordered factor (Ordinal); the other
# attributes of the column are retained; NULL if it can't be converted
lvlCol <- function(crrCol = NULL, crrLvl = "SCALE") {
    if (crrLvl == "SCALE") {
        if (is.numeric(crrCol)) return(crrCol)
        if (is.character(crrCol) && !numFnC(crrCol)) return(NULL)
        crrCol <- cnvCol(crrCol, "numeric")
        # the codes and the settings that only make sense for factors are removed
        attr(crrCol, "values") <- NULL
        attr(crrCol, "jmv-retain-unused") <- NULL
        return(crrCol)
    }
    if (crrLvl == "ORDINAL") return(cnvCol(crrCol, "ordered"))
    if (!is.factor(crrCol)) crrCol <- cnvCol(crrCol, "factor")
    if (is.ordered(crrCol)) class(crrCol) <- "factor"

    crrCol
}

# VARIABLE LEVEL
lvlVrs <- function(dtaFrm = NULL, crrCmd = "") {
    crrPrm <- sub("^VARIABLE LEVEL\\s*", "", sub("\\.$", "", crrCmd))
    ptnLvl <- "([^()/]+)\\(\\s*(SCALE|ORDINAL|NOMINAL)\\s*\\)"
    lvlMtc <- regmatches(crrPrm, gregexpr(ptnLvl, crrPrm, perl = TRUE, ignore.case = TRUE))[[1]]
    for (crrMtc in lvlMtc) {
        crrLvl <- toupper(sub(ptnLvl, "\\2", crrMtc, perl = TRUE, ignore.case = TRUE))
        crrVar <- fixVar(strSpl(sub(ptnLvl, "\\1", crrMtc, perl = TRUE, ignore.case = TRUE), "\\s+"), crrCmd,
                         names(dtaFrm))
        for (selVar in crrVar[!grepl("^#", crrVar)]) {
            newCol <- lvlCol(dtaFrm[, selVar], crrLvl)
            if (is.null(newCol)) {
                warning(sprintf("VARIABLE LEVEL: %s can't be converted to SCALE (it contains non-numeric values).",
                                selVar), call. = FALSE)
            } else {
                dtaFrm[, selVar] <- newCol
            }
        }
    }

    dtaFrm
}

# the names (old) and the new names (new) in the groups in parentheses, e.g., (a = b) (c d = e f); NULL if they can't be
# converted (as warning)
rnmPrs <- function(crrTxt = "", crrCmd = "", allVar = character(0)) {
    grpMtc <- regmatches(crrTxt, gregexpr("\\([^()]*\\)", crrTxt))[[1]]
    oldAll <- character(0)
    newAll <- character(0)
    for (crrGrp in grpMtc) {
        crrSpl <- strsplit(gsub("^\\(|\\)$", "", crrGrp), "=", fixed = TRUE)[[1]]
        oldNme <- if (length(crrSpl) == 2) fixVar(strSpl(crrSpl[1], "\\s+"), crrCmd, allVar) else character(0)
        newNme <- if (length(crrSpl) == 2) strSpl(crrSpl[2], "\\s+") else character(0)
        if (length(oldNme) == 0 || length(oldNme) != length(newNme) || any(grepl("^#", oldNme))) {
            warning(sprintf("RENAME: \"%s\" can't be converted (variables not found or different numbers of names).",
                            crrGrp), call. = FALSE)
            return(NULL)
        }
        oldAll <- c(oldAll, oldNme)
        newAll <- c(newAll, newNme)
    }
    finNme <- replace(allVar, match(oldAll, allVar), newAll)
    if (length(oldAll) == 0 || anyDuplicated(tolower(finNme)) > 0 || anyDuplicated(oldAll) > 0) {
        warning(sprintf("RENAME: the new names are not unique or no variables are renamed: %s", crrCmd), call. = FALSE)
        return(NULL)
    }

    list(old = oldAll, new = newAll)
}

# replaces the (variable) names in a text (the formula of a Computed variable, an SPSS-command); the text in quotation
# marks is not changed
rplTkn <- function(crrTxt = "", oldNme = character(0), newNme = character(0)) {
    if (length(crrTxt) != 1 || is.na(crrTxt) || !nzchar(crrTxt) || length(oldNme) == 0) return(crrTxt)

    qtdMap(crrTxt, function(x) {
        tknPos <- gregexpr("[A-Za-z_@#][A-Za-z0-9_.@#]*", x, perl = TRUE)
        tknMtc <- regmatches(x, tknPos)[[1]]
        if (length(tknMtc) == 0) return(x)
        # dots at the end of a token (the end of the command) are retained
        bseMtc <- sub("\\.+$", "", tknMtc)
        mtcIdx <- match(toupper(bseMtc), toupper(oldNme))
        tknMtc[!is.na(mtcIdx)] <- paste0(newNme[mtcIdx[!is.na(mtcIdx)]],
                                         substring(tknMtc, nchar(bseMtc) + 1)[!is.na(mtcIdx)])
        regmatches(x, tknPos) <- list(tknMtc)

        x
    })
}

# applies the renaming (RENAME VARIABLES) that follows the command at position crrPos to a text (mapRnm) or to names
# (mapNme); rnmLst: a list with the position (idx), the old, and the new names for each of the RENAME VARIABLES
mapRnm <- function(crrTxt = "", rnmLst = list(), crrPos = 0) {
    for (crrRnm in rnmLst) if (crrRnm$idx > crrPos) crrTxt <- rplTkn(crrTxt, crrRnm$old, crrRnm$new)

    crrTxt
}
mapNme <- function(crrNme = character(0), rnmLst = list(), crrPos = 0) {
    for (crrRnm in rnmLst) {
        if (crrRnm$idx <= crrPos) next
        mtcIdx <- match(crrNme, crrRnm$old)
        crrNme[!is.na(mtcIdx)] <- crrRnm$new[mtcIdx[!is.na(mtcIdx)]]
    }

    crrNme
}

# renames the columns (the formulas of the Computed variables are adapted); this is the place where rename_vars_omv
# (planned for jmvReadWrite) should be used
rnmFrm <- function(dtaFrm = NULL, oldNme = character(0), newNme = character(0)) {
    names(dtaFrm)[match(oldNme, names(dtaFrm))] <- newNme
    for (crrNme in names(dtaFrm)) {
        crrFml <- attr(dtaFrm[, crrNme], "formula")
        if (is.character(crrFml) && length(crrFml) == 1) {
            attr(dtaFrm[, crrNme], "formula") <- rplTkn(crrFml, oldNme, newNme)
        }
    }

    dtaFrm
}

# SORT VARIABLES: the order of the variables according to NAME, LABEL, or MEASURE (ascending or descending); the
# columns are arranged using arrange_cols_omv; NULL if it is not possible (as warning)
srvVrs <- function(dtaFrm = NULL, crrCmd = "") {
    crrPrm <- toupper(trimws(sub("\\.$", "", sub("^SORT VARIABLES\\s*(BY)?\\s*", "", crrCmd))))
    srtKey <- trimws(sub("\\(.*$", "", crrPrm))
    lblFnc <- function(x) if (is.null(attr(x, "jmv-desc"))) "" else tolower(as.character(attr(x, "jmv-desc")[1]))
    mseFnc <- function(x) if (is.factor(x)) ifelse(is.ordered(x), "Ordinal", "Nominal") else "Scale"
    srtVlu <- switch(srtKey, NAME = tolower(names(dtaFrm)), LABEL = vapply(dtaFrm, lblFnc, character(1)),
                     MEASURE = vapply(dtaFrm, mseFnc, character(1)), NULL)
    if (is.null(srtVlu)) {
        warning(sprintf("SORT VARIABLES: only NAME, LABEL, and MEASURE are converted: %s", crrCmd), call. = FALSE)
        return(NULL)
    }
    srtOrd <- order(unname(srtVlu), decreasing = grepl("\\(D\\)", crrPrm), method = "radix")

    selCol(dtaFrm, names(dtaFrm)[srtOrd])
}

# GET FILE with KEEP, DROP, and RENAME: returns the data set (dta) and comments (cmt)
getSel <- function(dtaFrm = NULL, getCmd = NA_character_) {
    rtnLst <- list(dta = dtaFrm, cmt = character(0))
    if (is.na(getCmd) || !grepl("/\\s*(KEEP|DROP|RENAME)\\b", getCmd, ignore.case = TRUE)) return(rtnLst)

    names(dtaFrm) <- gsub("$", "_", names(dtaFrm), fixed = TRUE)
    getCmd <- fixDlr(getCmd)
    crrSub <- spSub(getCmd)
    for (crrDef in crrSub[-1]) {
        if        (grepl("^(KEEP|DROP)(\\s|=)", crrDef, ignore.case = TRUE)) {
            crrKwd <- toupper(sub("^(KEEP|DROP).*$", "\\1", crrDef, ignore.case = TRUE))
            selVar <- fixVar(strSpl(subArg(crrDef, crrKwd), "\\s+"), getCmd, names(dtaFrm))
            selVar <- selVar[!grepl("^#", selVar)]
            dtaFrm <- selCol(dtaFrm, if (crrKwd == "KEEP") selVar else setdiff(names(dtaFrm), selVar))
        } else if (grepl("^RENAME(\\s|=|\\()", crrDef, ignore.case = TRUE)) {
            rnmDef <- rnmPrs(crrDef, getCmd, names(dtaFrm))
            if (!is.null(rnmDef)) dtaFrm <- rnmFrm(dtaFrm, rnmDef$old, rnmDef$new)
        }
    }

    list(dta = dtaFrm, cmt = c("", paste0("# SPSS: ", getCmd),
                               "# The variables were selected / renamed when reading the data."))
}

# ======================================================================================================================
# Commands that replace the data set by a new one: MATCH FILES (merge_cols_omv), CASESTOVARS (long2wide_omv), and
# VARSTOCASES (wide2long_omv); together with AGGREGATE (MODE=REPLACE), see splAgg and aggSPS
# ======================================================================================================================

# reads the files of the subcommands FILE and TABLE (FILE=* is the active data set, otherwise a file) of MATCH FILES /
# ADD FILES and collects the subcommands that belong to them: BY (brk), IN, RENAME, DROP, and KEEP (before BY; they
# apply to the file that precedes them; the variable names are adapted, IN is returned in inp); RENAME, DROP, and KEEP
# after BY apply to the merged data and are returned in glb. Returns a list with the data frames (frm), the types (typ;
# FILE or TABLE), the file names (nme), the indicator variables (inp), the BY-variables (brk), and glb; NULL if a file
# can't be read (as warning)
rdFles <- function(crrSub = character(0), crrCmd = "", cmdNme = "", dtaFrm = NULL, fleDir = "", usePkg = "foreign",
                   ...) {
    frmLst <- list()
    typFle <- character(0)
    nmeFle <- character(0)
    inpVar <- character(0)
    brkVar <- NULL
    aftBrk <- FALSE
    glbOps <- list()
    for (crrDef in crrSub) {
        if        (grepl("^(FILE|TABLE)\\s*=", crrDef, ignore.case = TRUE)) {
            crrFle <- trimws(sub("^(FILE|TABLE)\\s*=\\s*", "", crrDef, ignore.case = TRUE))
            if (crrFle == "*") {
                crrFrm <- dtaFrm
            } else if (grepl("^['\"]", crrFle)) {
                fleFnd <- tryCatch(fndFle(unqStr(crrFle), fleDir), error = function(e) NULL)
                if (is.null(fleFnd)) {
                    warning(sprintf("%s: the file %s was not found: not converted.", cmdNme, crrFle), call. = FALSE)
                    return(NULL)
                }
                crrFrm <- inp2DF(fleFnd, usePkg = usePkg, ...)
                names(crrFrm) <- gsub("$", "_", names(crrFrm), fixed = TRUE)
            } else {
                warning(sprintf("%s: data sets (%s) are not supported (only files): not converted.", cmdNme, crrFle),
                        call. = FALSE)
                return(NULL)
            }
            frmLst <- c(frmLst, list(crrFrm))
            typFle <- c(typFle, toupper(sub("^(FILE|TABLE).*$", "\\1", crrDef, ignore.case = TRUE)))
            nmeFle <- c(nmeFle, crrFle)
            inpVar <- c(inpVar, "")
        } else if (grepl("^BY(\\s|=|$)", crrDef, ignore.case = TRUE)) {
            aftBrk <- TRUE
            brkVar <- strSpl(subArg(crrDef, "BY"), "\\s+")
            brkVar <- fixVar(brkVar, crrCmd, names(frmLst[[1]]))
        } else if (grepl("^(IN|RENAME|DROP|KEEP)(\\s|=|\\()", crrDef, ignore.case = TRUE) && !aftBrk &&
                   length(frmLst) > 0) {
            # applies to the last file
            lstPos <- length(frmLst)
            crrKwd <- toupper(sub("^(IN|RENAME|DROP|KEEP).*$", "\\1", crrDef, ignore.case = TRUE))
            if        (crrKwd == "IN") {
                inpVar[lstPos] <- subArg(crrDef, "IN")
            } else if (crrKwd == "RENAME") {
                rnmDef <- rnmPrs(crrDef, crrCmd, names(frmLst[[lstPos]]))
                if (!is.null(rnmDef)) frmLst[[lstPos]] <- rnmFrm(frmLst[[lstPos]], rnmDef$old, rnmDef$new)
            } else {
                selVar <- fixVar(strSpl(subArg(crrDef, crrKwd), "\\s+"), crrCmd, names(frmLst[[lstPos]]))
                selVar <- selVar[!grepl("^#", selVar)]
                frmLst[[lstPos]] <- selCol(frmLst[[lstPos]], if (crrKwd == "KEEP") selVar else
                                           setdiff(names(frmLst[[lstPos]]), selVar))
            }
        } else if (grepl("^(RENAME|DROP|KEEP)(\\s|=|\\()", crrDef, ignore.case = TRUE)) {
            glbOps <- c(glbOps, crrDef)
        }
    }
    list(frm = frmLst, typ = typFle, nme = nmeFle, inp = inpVar, brk = brkVar, glb = glbOps)
}

# KEEP, DROP, and RENAME of the merged data set (glbOps: the subcommands)
apyGlb <- function(mrgFrm = NULL, glbOps = list(), crrCmd = "") {
    for (crrDef in glbOps) {
        crrKwd <- toupper(sub("^(RENAME|DROP|KEEP).*$", "\\1", crrDef, ignore.case = TRUE))
        if (crrKwd == "RENAME") {
            rnmDef <- rnmPrs(crrDef, crrCmd, names(mrgFrm))
            if (!is.null(rnmDef)) mrgFrm <- rnmFrm(mrgFrm, rnmDef$old, rnmDef$new)
        } else {
            selVar <- fixVar(strSpl(subArg(crrDef, crrKwd), "\\s+"), crrCmd, names(mrgFrm))
            selVar <- selVar[!grepl("^#", selVar)]
            mrgFrm <- selCol(mrgFrm, if (crrKwd == "KEEP") selVar else setdiff(names(mrgFrm), selVar))
        }
    }

    mrgFrm
}

# converts ADD FILES (the cases of the files are appended) using merge_rows_omv (all variables of all files are
# retained; cases missing a variable get NA). With BY, the cases are sorted by the BY-variables (as in SPSS, the files
# are interleaved); IN, KEEP, DROP, and RENAME are supported, FIRST, LAST, and MAP are ignored
addSPS <- function(dtaFrm = NULL, crrCmd = "", fleDir = "", usePkg = "foreign", ...) {
    crrSub <- spSub(crrCmd)
    crrSub[1] <- trimws(sub("^ADD FILES\\s*", "", crrSub[1]))
    crrSub <- crrSub[nzchar(crrSub)]
    fleRes <- rdFles(crrSub, crrCmd, "ADD FILES", dtaFrm, fleDir, usePkg, ...)
    if (is.null(fleRes)) return(NULL)
    frmLst <- fleRes$frm
    brkVar <- fleRes$brk
    if (length(frmLst) < 2 || any(fleRes$typ != "FILE")) {
        warning("ADD FILES: at least two files are required and TABLE is not allowed: not converted.", call. = FALSE)
        return(NULL)
    }
    if (length(brkVar) > 0 && (any(grepl("^#", brkVar)) ||
                               !all(vapply(frmLst, function(x) all(brkVar %in% names(x)), logical(1))))) {
        warning("ADD FILES: the BY-variable(s) are not contained in all files: not converted.", call. = FALSE)
        return(NULL)
    }
    for (ukwSub in c("FIRST", "LAST")) {
        if (!is.null(subArg(crrSub, ukwSub))) warning(sprintf("ADD FILES: %s is ignored.", ukwSub), call. = FALSE)
    }
    inpVar <- fleRes$inp
    for (j in which(nzchar(inpVar))) frmLst[[j]][[inpVar[j]]] <- rep(1L, nrow(frmLst[[j]]))
    tmpFle <- vapply(frmLst, function(x) {
        crrFle <- tempfile(fileext = ".rds")
        saveRDS(x, crrFle)
        crrFle
    }, character(1))
    on.exit(unlink(tmpFle), add = TRUE)
    mrgFrm <- tryCatch(merge_rows_omv(dtaInp = tmpFle, typMrg = "all", varSrt = if (length(brkVar) > 0) brkVar),
                       error = function(e) {
                           warning(sprintf("ADD FILES: %s: not converted.", trimws(conditionMessage(e))), call. = FALSE)
                           NULL
                       })
    if (is.null(mrgFrm)) return(NULL)
    # the indicators (IN) are 0 for the cases that are not from the file
    for (crrVar in inpVar[nzchar(inpVar)]) mrgFrm[, crrVar][is.na(mrgFrm[, crrVar])] <- 0L
    mrgFrm <- apyGlb(mrgFrm, fleRes$glb, crrCmd)

    srtTxt <- if (length(brkVar) > 0) paste("; sorted by", paste(brkVar, collapse = ", ")) else ""

    list(dta = mrgFrm, cmt = sprintf("# ADD FILES (merge_rows_omv): %s%s", paste(fleRes$nme, collapse = ", "), srtTxt))
}

# converts MATCH FILES: the data (FILE=* is the active data set, otherwise a file) are merged by the variables
# given with BY (without BY, the cases are matched by their position) using merge_cols_omv; TABLE leads to a "left"
# merge (the cases of the first file are kept, the others serve as lookup tables), otherwise the merge is "outer".
# As in SPSS, a variable that is contained in several files is taken from the first one. IN, KEEP, DROP, and RENAME are
# supported
# (RENAME, DROP, and KEEP before BY apply to the file that precedes them)
mtcSPS <- function(dtaFrm = NULL, crrCmd = "", fleDir = "", usePkg = "foreign", ...) {
    crrSub <- spSub(crrCmd)
    crrSub[1] <- trimws(sub("^MATCH FILES\\s*", "", crrSub[1]))
    crrSub <- crrSub[nzchar(crrSub)]
    fleRes <- rdFles(crrSub, crrCmd, "MATCH FILES", dtaFrm, fleDir, usePkg, ...)
    if (is.null(fleRes)) return(NULL)
    frmLst <- fleRes$frm
    typFle <- fleRes$typ
    nmeFle <- fleRes$nme
    inpVar <- fleRes$inp
    brkVar <- fleRes$brk
    glbOps <- fleRes$glb
    if (length(frmLst) < 2 || typFle[1] != "FILE") {
        warning("MATCH FILES: at least two files are required (the first one has to be a FILE): not converted.",
                call. = FALSE)
        return(NULL)
    }
    # the cases are matched by the position of the cases if there is no BY
    if (length(brkVar) == 0) {
        if (any(typFle == "TABLE")) {
            warning("MATCH FILES: TABLE requires BY: not converted.", call. = FALSE)
            return(NULL)
        }
        brkUse <- "jmvRow"
        frmLst <- lapply(frmLst, function(x) {
            x[[brkUse]] <- seq_len(nrow(x))
            x
        })
    } else if (any(grepl("^#", brkVar)) || !all(vapply(frmLst, function(x) all(brkVar %in% names(x)), logical(1)))) {
        warning("MATCH FILES: the BY-variable(s) are not contained in all files: not converted.", call. = FALSE)
        return(NULL)
    } else {
        brkUse <- brkVar
    }
    # indicators (IN): 1 for the cases that come from the file
    for (j in which(nzchar(inpVar))) frmLst[[j]][[inpVar[j]]] <- rep(1L, nrow(frmLst[[j]]))
    # as in SPSS, variables that are contained in several files are taken from the first file
    ordVar <- character(0)
    dupMsg <- character(0)
    for (j in seq_along(frmLst)) {
        dupVar <- setdiff(intersect(names(frmLst[[j]]), ordVar), brkUse)
        if (length(dupVar) > 0) {
            dupMsg <- c(dupMsg, sprintf("# %s: %s is taken from the first file.", nmeFle[j],
                                        paste(dupVar, collapse = ", ")))
            frmLst[[j]] <- selCol(frmLst[[j]], setdiff(names(frmLst[[j]]), dupVar))
        }
        ordVar <- union(ordVar, names(frmLst[[j]]))
    }
    # the files are merged
    tmpFle <- vapply(frmLst, function(x) {
        crrFle <- tempfile(fileext = ".rds")
        saveRDS(x, crrFle)
        crrFle
    }, character(1))
    on.exit(unlink(tmpFle), add = TRUE)
    typMrg <- if (any(typFle == "TABLE")) "left" else "outer"
    mrgFrm <- merge_cols_omv(dtaInp = tmpFle, typMrg = typMrg, varBy = brkUse, varSrt = if (length(brkVar) > 0) brkVar)
    # the order of the variables is the one in the files, the indicators are set to 0 for cases that are not in a file
    mrgFrm <- selCol(mrgFrm, setdiff(ordVar, if (length(brkVar) == 0) brkUse))
    for (crrVar in inpVar[nzchar(inpVar)]) mrgFrm[, crrVar][is.na(mrgFrm[, crrVar])] <- 0L
    mrgFrm <- apyGlb(mrgFrm, glbOps, crrCmd)
    crrCmt <- c(sprintf("# MATCH FILES (merge_cols_omv, %s): %s; %s", typMrg, paste(nmeFle, collapse = ", "),
                        if (length(brkVar) > 0) paste("matched by", paste(brkVar, collapse = ", ")) else
                            "matched by the position of the cases"), dupMsg)
    if (any(typFle == "TABLE") && sum(typFle == "FILE") > 1) {
        crrCmt <- c(crrCmt, "# NB: FILE and TABLE are mixed: all cases of the first file are kept (SPSS: all FILEs).")
    }

    list(dta = mrgFrm, cmt = crrCmt)
}

# converts CASESTOVARS using long2wide_omv: ID (one variable) - varID, INDEX - varTme, SEPARATOR - varSep (default:
# "."), GROUPBY - varOrd (VARIABLE: the variables are grouped; INDEX: the steps of the index are grouped), FIXED -
# varExc (with AUTOFIX, variables that are constant for each case are added), DROP; COUNT, VIND, and RENAME are
# ignored (as warning)
c2vSPS <- function(dtaFrm = NULL, crrCmd = "") {
    crrSub <- spSub(crrCmd)
    crrSub[1] <- trimws(sub("^CASESTOVARS\\s*", "", crrSub[1]))
    crrSub <- crrSub[nzchar(crrSub)]
    allVar <- names(dtaFrm)
    idVar <- varArg(crrSub, "ID", crrCmd, allVar)
    idxVar <- varArg(crrSub, "INDEX", crrCmd, allVar)
    if (length(idVar) != 1 || length(idxVar) < 1 || any(grepl("^#", c(idVar, idxVar)))) {
        warning("CASESTOVARS: ID (exactly one variable) and INDEX (existing variables) are required: not converted.",
                call. = FALSE)
        return(NULL)
    }
    for (ukwSub in c("COUNT", "VIND", "RENAME")) {
        if (!is.null(subArg(crrSub, ukwSub))) {
            warning(sprintf("CASESTOVARS: the subcommand %s is ignored.", ukwSub), call. = FALSE)
        }
    }
    drpVar <- varArg(crrSub, "DROP", crrCmd, allVar)
    if (length(drpVar) > 0) dtaFrm <- selCol(dtaFrm, setdiff(allVar, drpVar))
    fixVr <- varArg(crrSub, "FIXED", crrCmd, allVar)
    othVar <- setdiff(names(dtaFrm), c(idVar, idxVar, fixVr))
    # AUTOFIX: variables that are constant within each case are fixed
    crrAut <- subArg(crrSub, "AUTOFIX")
    if ((is.null(crrAut) || !grepl("^NO", crrAut, ignore.case = TRUE)) && length(othVar) > 0) {
        nmbId <- nrow(unique(dtaFrm[idVar]))
        cstVar <- vapply(othVar, function(x) nrow(unique(dtaFrm[c(idVar, x)])) == nmbId, logical(1))
        fixVr  <- c(fixVr, othVar[cstVar])
        othVar <- othVar[!cstVar]
    }
    if (length(othVar) == 0) {
        warning("CASESTOVARS: there are no variables that vary within the cases: not converted.", call. = FALSE)
        return(NULL)
    }
    sepStr <- if (is.null(subArg(crrSub, "SEPARATOR"))) "." else unqStr(subArg(crrSub, "SEPARATOR"))
    crrGrp <- subArg(crrSub, "GROUPBY")
    grpBy  <- if (!is.null(crrGrp) && grepl("^INDEX", crrGrp, ignore.case = TRUE)) "vars" else "times"
    outFrm <- long2wide_omv(dtaInp = dtaFrm, varTgt = othVar, varExc = if (length(fixVr) > 0) fixVr, varID = idVar,
                            varTme = idxVar, varSep = sepStr, varOrd = grpBy, varAgg = "first", varSrt = idVar)

    list(dta = outFrm, cmt = c(sprintf("# CASESTOVARS (long2wide_omv): ID: %s, INDEX: %s, varying: %s", idVar,
                                       paste(idxVar, collapse = ", "), paste(othVar, collapse = ", ")),
                               if (length(fixVr) > 0) paste("# fixed:", paste(fixVr, collapse = ", "))))
}

# converts VARSTOCASES using wide2long_omv (only one INDEX variable): the variables that are contained in a MAKE are
# temporarily renamed to <new variable>@@<number> (the position in the MAKE) so that wide2long_omv can determine the
# structure (excLvl = 1: the first part - the new variable - is not a condition but the target, otherwise the new
# variables would be stacked, too); ID - varID (if it does not exist, the variable is created), NULL=DROP removes the
# cases where all new variables are missing, KEEP and DROP select the other variables; COUNT is ignored (as warning)
v2cSPS <- function(dtaFrm = NULL, crrCmd = "") {
    crrSub <- spSub(crrCmd)
    crrSub[1] <- trimws(sub("^VARSTOCASES\\s*", "", crrSub[1]))
    crrSub <- crrSub[nzchar(crrSub)]
    allVar <- names(dtaFrm)
    ptnMke <- "^MAKE\\s+(\\S+)\\s+(?:(['\"]).*?\\2\\s+)?FROM\\s+(.*)$"
    mkeSub <- grep("^MAKE\\s", crrSub, ignore.case = TRUE, value = TRUE)
    if (length(mkeSub) == 0 || !all(grepl(ptnMke, mkeSub, ignore.case = TRUE, perl = TRUE))) {
        warning("VARSTOCASES: the MAKE-subcommand(s) could not be analysed: not converted.", call. = FALSE)
        return(NULL)
    }
    tgtNme <- sub(ptnMke, "\\1", mkeSub, ignore.case = TRUE, perl = TRUE)
    srcLst <- lapply(sub(ptnMke, "\\3", mkeSub, ignore.case = TRUE, perl = TRUE),
                     function(x) fixVar(strSpl(x, "\\s+"), crrCmd, allVar))
    allSrc <- unlist(srcLst)
    if (any(grepl("^#", allSrc)) || anyDuplicated(allSrc) > 0 || length(unique(lengths(srcLst))) != 1) {
        warning(paste("VARSTOCASES: the MAKE-subcommands must refer to existing variables, a variable must not be used",
                      "twice, and the number of variables must be the same: not converted."), call. = FALSE)
        return(NULL)
    }
    idxArg <- subArg(crrSub, "INDEX")
    if (!is.null(idxArg) && length(strSpl(gsub("\\([^)]*\\)", "", idxArg), "\\s+")) > 1) {
        warning("VARSTOCASES: several INDEX variables are not supported: not converted.", call. = FALSE)
        return(NULL)
    }
    idxNme <- if (is.null(idxArg)) "Index1" else sub("^(\\w+).*$", "\\1", idxArg)
    idNme  <- subArg(crrSub, "ID")
    if (!is.null(subArg(crrSub, "COUNT"))) warning("VARSTOCASES: the subcommand COUNT is ignored.", call. = FALSE)
    if (any(c(tgtNme, idxNme) %in% setdiff(allVar, allSrc)) || anyDuplicated(tgtNme) > 0) {
        warning("VARSTOCASES: the names of the new variables are already used or not unique: not converted.",
                call. = FALSE)
        return(NULL)
    }
    # KEEP / DROP: the variables that are not in a MAKE
    kepVar <- varArg(crrSub, "KEEP", crrCmd, allVar)
    drpVar <- varArg(crrSub, "DROP", crrCmd, allVar)
    selVar <- if (length(kepVar) > 0) union(kepVar, allSrc) else setdiff(allVar, drpVar)
    tmpFrm <- selCol(dtaFrm, intersect(allVar, selVar))
    # the variables in MAKE are renamed to <new variable>@@<number> and wide2long_omv is called
    sepStr <- "@@"
    tmpNme <- unlist(lapply(seq_along(tgtNme), function(j) paste0(tgtNme[j], sepStr, seq_along(srcLst[[j]]))))
    tmpFrm <- rnmFrm(tmpFrm, allSrc, tmpNme)
    outFrm <- wide2long_omv(dtaInp = tmpFrm, varLst = tmpNme, varID = if (!is.null(idNme)) idNme else "ID",
                            varTme = idxNme, varSep = sepStr, excLvl = 1)
    if (identical(toupper(subArg(crrSub, "NULL")), "DROP")) {
        outFrm <- selRow(outFrm, rowSums(!is.na(outFrm[tgtNme])) > 0)
    }

    list(dta = outFrm, cmt = c(sprintf("# VARSTOCASES (wide2long_omv): new variable(s): %s, INDEX: %s (a factor)",
                                       paste(tgtNme, collapse = ", "), idxNme),
                               if (is.null(idNme)) "# ID: the variable ID identifies the cases (SPSS: none)"))
}

# dispatches the commands that replace the data set
rplSPS <- function(dtaFrm = NULL, crrCmd = "", fleDir = "", usePkg = "foreign", ...) {
    names(dtaFrm) <- gsub("$", "_", names(dtaFrm), fixed = TRUE)
    crrCmd <- fixDlr(crrCmd)
    if        (grepl("^MATCH FILES", crrCmd)) {
        mtcSPS(dtaFrm, crrCmd, fleDir, usePkg, ...)
    } else if (grepl("^ADD FILES", crrCmd)) {
        addSPS(dtaFrm, crrCmd, fleDir, usePkg, ...)
    } else if (grepl("^CASESTOVARS", crrCmd)) {
        c2vSPS(dtaFrm, crrCmd)
    } else if (grepl("^VARSTOCASES", crrCmd)) {
        v2cSPS(dtaFrm, crrCmd)
    } else {
        aggSPS(dtaFrm, crrCmd)
    }
}

# the selection of cases with USE n THRU m (and FIRST, LAST), analogous to N OF CASES: the cases are numbered among the
# cases that are still selected by earlier N OF CASES / SAMPLE (crrAlv); returns the selected cases (ids), and a
# description (txt); NULL if the command can't be converted
useCmd <- function(crrCmd = "", crrIds = integer(0), crrAlv = integer(0), tmsSrs = FALSE) {
    crrAlv <- crrIds[crrIds %in% crrAlv]
    crrPrm <- toupper(trimws(sub("\\s*/\\s*PERMANENT\\s*$", "", sub("\\.$", "", sub("^USE\\s+", "", crrCmd)),
                                 ignore.case = TRUE)))
    ptnRng <- "^(FIRST|[0-9]+)\\s+(THRU|TO)\\s+(LAST|[0-9]+)$"
    if (tmsSrs || !grepl(ptnRng, crrPrm)) return(NULL)

    bgnRow <- suppressWarnings(as.integer(sub(ptnRng, "\\1", crrPrm)))
    endRow <- suppressWarnings(as.integer(sub(ptnRng, "\\3", crrPrm)))
    if (is.na(bgnRow)) bgnRow <- 1L
    if (is.na(endRow)) endRow <- length(crrAlv)
    endRow <- min(endRow, length(crrAlv))
    if (bgnRow < 1 || bgnRow > endRow) return(NULL)

    list(ids = crrAlv[bgnRow:endRow], txt = sprintf("USE: the cases %d to %d are selected.", bgnRow, endRow))
}

# the word that describes the new data set that results from a command that replaces the data set
rplWrd <- function(crrCmd = "") {
    c(AGGREGATE = "aggregated", MATCH = "merged", ADD = "added", CASESTOVARS = "wide", VARSTOCASES = "long")[[
        sub("^(AGGREGATE|MATCH|ADD|CASESTOVARS|VARSTOCASES).*$", "\\1", crrCmd)]]
}
