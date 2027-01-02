test_that("globals work", {
    nmeOMV <- tempfile(fileext = ".omv")
    write_omv(stats::setNames(as.data.frame(matrix(runif(200, -10, 10), ncol = 8)), paste0("X_", sprintf("%02d", 1:8))), nmeOMV)
    expect_identical(adjArg("read_omv", list(fleInp = "Trial_dflArg.omv", getSyn = TRUE, getHTM = TRUE),
                                    list(fleInp = "Trial_varArg.omv", sveAtt = FALSE, getSyn = FALSE, getHTM = FALSE),
                                    fxdArg = c("fleInp", "getSyn")),
                 list(fleInp = "Trial_dflArg.omv", getSyn = TRUE, sveAtt = FALSE, getHTM = FALSE))
    expect_identical(fcnArg(c("merge", "data.frame")),
                     c("x", "y", "by", "by.x", "by.y", "all", "all.x", "all.y", "sort", "suffixes", "no.dups", "incomparables", "..."))
    expect_true(chkDir(nmeOMV))
    if (.Platform$OS.type == "unix" && Sys.getenv("NO_CHKDIR") != "true") {
        # permissions on *nix-systems
        dir.create(file.path(tempdir(), "chkPrm"), mode = "0111")
        expect_error(chkDir(file.path(tempdir(), "chkPrm", "Trial.omv")),
          regexp = "The directory \\(.*\\) exists, but you don't have writing permissions in that directory\\.")
        unlink(file.path(tempdir(), "chkPrm"), recursive = TRUE)
    }
    expect_true(chkDtF(jmvReadWrite::ToothGrowth, minSze = c(60, 7)))
    expect_true(chkExt(nmeOMV, vldExt))
    expect_true(chkExt(gsub("omv$", "rds", nmeOMV), vldExt))
    expect_true(chkFle(nmeOMV, isZIP = TRUE))
    expect_true(chkFle(nmeOMV, fleCnt = "meta"))
    expect_true(chkVar(jmvReadWrite::ToothGrowth, c("len", "dose", "supp")))
    expect_error(chkDir(file.path(tempdir(), "not", "file")), "^Directory \\(.*?\\) doesn't exist\\.")
    expect_error(chkFle(NA),            regexp = "^chkFle: Unsupported input parameter type\\.")
    expect_error(chkFle("", isZIP = 1), regexp = "^chkFle: Unsupported input parameter type\\.")
    expect_error(chkFle(tempfile()), regexp = "^File \".*?\" not found\\.")
    expect_error(chkDtF(data.frame(A = runif(n = 100)), minSze = 2),
                 "^The \\w+ dimension of the input data frame has not the required size")
    expect_true(chkExt(tempfile(), ""))
    expect_true(chkExt(tempfile(), "omv"))
    expect_true(chkExt(tempfile(fileext = ".omv"), "omv"))
    expect_error(chkExt(tempfile(fileext = ".omv"), "chk"),
                 "^File name \\(.*?\\) contains an unsupported file extension \\(.*?\\)\\.")
    expect_error(chkFle("no_file"), regexp = "^File \".*?\" not found.")
    expect_error(chkFle(nmeOMV, fleCnt = "no_file"), "^chkFle: File \".*?\" doesn't contain the file \".*?\"\\.")
    expect_error(chkVar(dtaFrm = data.frame(A = runif(100)), varNme = c("A", "B")),
                 "^The variable\\(s\\) \\w+ are not contained in the current data set\\.")

    set.seed(1)
    tmpDF <- setAtt("value.labels",
                    list(value.labels = setNames(seq(4), sprintf("Level %d", seq(4)))),
                    data.frame(tmpCol = sample(seq(4), 200, replace = TRUE)))
    tmpDF[, 1] <- cnvCol(tmpDF[, 1], "factor")
    expect_s3_class(tmpDF[, 1], "factor")
    expect_identical(levels(tmpDF[, 1]), sprintf("Level %d", seq(4)))
    expect_identical(as.integer(table(tmpDF[, 1])), c(51L, 54L, 51L, 44L))

    expect_error(fmtFlI(fleInp = tempfile(), minLng = 2),
                 "^The fleInp-argument is supposed to be a character vector with a minimal length of \\d+ and a maximal length of")
    expect_error(fmtFlI(fleInp = c(tempfile(), tempfile()), maxLng = 1),
                 "^The fleInp-argument is supposed to be a character vector with a minimal length of \\d+ and a maximal length of")
    expect_error(fmtFlO(fleOut = ""),
                 paste("^fleOut needs to be a valid non-empty file name \\(character\\), and the file extension for",
                       "output file needs to be \\.omv\\ or \\.omt\\."))
    expect_error(fmtFlO(fleOut = "Trial"),
                 paste("^fleOut needs to be a valid non-empty file name \\(character\\), and the file extension for",
                       "output file needs to be \\.omv\\ or \\.omt\\."))
    expect_error(fmtFlO(fleOut = "Trial.rds"),
                 paste("^fleOut needs to be a valid non-empty file name \\(character\\), and the file extension for",
                       "output file needs to be \\.omv\\ or \\.omt\\."))
    expect_error(fcnArg(c("stats::sd", "stats::mean", "C")),
                 "^The argument to fcnArg must be a character \\(vector\\) with 1 or 2 elements.")
    expect_true(jmvPtB())
    tmpPB <- var2PB(inpVar = list(list(A = NULL, B = TRUE, C = 1, D = 0.01, E = "Trial", F = c(TRUE, FALSE, TRUE),
                                       G = c(1, 2, 3), H = c(0.01, 0.02, 0.03), I = c("A", "B"))))
    expect_s4_class(tmpPB, "Message")
    expect_length(tmpPB, 1)
    expect_length(tmpPB$c$options[[1]]$c$options, 9)
    expect_identical(tmpPB$as.character(),
                     paste0("c {\n  options {\n    c {\n      options {\n        o: NONE\n      }\n      options {\n",
                            "        o: TRUE\n      }\n      options {\n        i: 1\n      }\n      options {\n",
                            "        d: 0.01\n      }\n      options {\n        s: \"Trial\"\n      }\n      options {\n",
                            "        c {\n          options {\n            o: TRUE\n          }\n          options {\n",
                            "            o: FALSE\n          }\n          options {\n            o: TRUE\n          }\n",
                            "        }\n      }\n      options {\n        c {\n          options {\n            i: 1\n",
                            "          }\n          options {\n            i: 2\n          }\n          options {\n",
                            "            i: 3\n          }\n        }\n      }\n      options {\n        c {\n",
                            "          options {\n            d: 0.01\n          }\n          options {\n            ",
                            "d: 0.02\n          }\n          options {\n            d: 0.03\n          }\n        }\n",
                            "      }\n      options {\n        c {\n          options {\n            s: \"A\"\n",
                            "          }\n          options {\n            s: \"B\"\n          }\n        }\n      }\n",
                            "      hasNames: true\n      names: \"A\"\n      names: \"B\"\n      names: \"C\"\n      ",
                            "names: \"D\"\n      names: \"E\"\n      names: \"F\"\n      names: \"G\"\n      names: ",
                            "\"H\"\n      names: \"I\"\n    }\n  }\n}\n"))
    expect_error(var2PB(inpVar = as.complex(pi)), "^Element not implemented for conversion to protocol buffer.")
    expect_error(setAtt(attLst = "Trial", inpObj = list(),       outObj = list()),
      regexp = "^Error when storing or accessing meta-data information\\. Please send the file")
    expect_error(setAtt(attLst = "Trial", inpObj = data.frame(), outObj = data.frame()),
      regexp = "^Error when storing or accessing meta-data information\\. Please send the file")
    expect_error(setAtt(attLst = NULL,    inpObj = data.frame(), outObj = data.frame()),
                 "^setAtt: The parameter attLst is supposed to be a character vector\\.")
    expect_error(setAtt(attLst = "Trial", inpObj = NULL,         outObj = data.frame()),
                 "^setAtt: The parameter inpObj is supposed to be either a list or a data frame\\.")
    expect_error(setAtt(attLst = "Trial", inpObj = data.frame(), outObj = NULL),
                 "^setAtt: The parameter outObj is supposed to be either a list or a data frame\\.")
    expect_named(attributes(rmvAtt(jmvReadWrite::AlbumSales)), c("names", "class", "row.names"))
    expect_identical(setdiff(names(attributes(jmvReadWrite::AlbumSales)), names(attributes(rmvAtt(jmvReadWrite::AlbumSales)))),
                     c("datalabel", "var.labels"))
    unlink(nmeOMV)

    expect_identical(bckAtt(jmvReadWrite::AlbumSales),
      list(dtaFrm = attributes(jmvReadWrite::AlbumSales),
           dtaCol = setNames(rep(list(NULL), ncol(jmvReadWrite::AlbumSales)), names(jmvReadWrite::AlbumSales))))
    expect_identical(bckAtt(NULL), list(dtaFrm = list(), dtaCol = list()))

    tmpDF <- nllAtt(jmvReadWrite::AlbumSales, c("datalabel", "var.labels"))
    expect_named(attributes(tmpDF), names(attributes(jmvReadWrite::AlbumSales)))
    expect_identical(attr(tmpDF, "datalabel"),  character(0))
    expect_identical(attr(tmpDF, "var.labels"), character(0))
    expect_length(attr(tmpDF, "datalabel"),  0)
    expect_length(attr(tmpDF, "var.labels"), 0)

    expect_error(inp2DF(dtaInp = 1),
                 "^dtaInp must either be a data frame or a character \\(pointing to a location where the input file can be found\\)\\.")
    inpDF <- jmvReadWrite::AlbumSales
    inpNme <- file.path("..", "ToothGrowth.omv")
    expect_s3_class(inp2DF(dtaInp = inpNme), "data.frame")
    expect_identical(dim(inp2DF(dtaInp = inpNme)), c(60L, 16L))

    inpDF <- jmvReadWrite::AlbumSales
    attr(inpDF, "fleInp") <- file.path("..", "ToothGrowth.omv")
    expect_error(inp2DF(dtaInp = inpDF), regexp = "")
    df4Chk <- inp2DF(dtaInp = inpDF, minDF = 2, maxDF = 2)
    expect_type(df4Chk, "list")
    expect_length(df4Chk, 2)
    expect_s3_class(df4Chk[[1]], "data.frame")
    expect_s3_class(df4Chk[[2]], "data.frame")
    expect_identical(dim(df4Chk[[1]]), c(200L, 5L))
    expect_identical(dim(df4Chk[[2]]), c(60L, 16L))
    expect_named(df4Chk[[1]], c("selSbj", "Adverts", "Airplay", "Image", "Sales"))
    expect_named(df4Chk[[2]],
                 c("Filter 1", "ID", "logLen", "supp - Transform 1", "len", "supp", "dose", "dose2", "dose3", "Trial",
                   "Residuals", "J", "K", "L", "M", "weights"))
    expect_named(attributes(df4Chk[[1]]), c("datalabel", "names", "var.labels", "class", "row.names", "fleInp"))
    expect_identical(attr(df4Chk[[1]], "fleInp"), file.path("..", "ToothGrowth.omv"))

    inpDF <- rbind(jmvReadWrite::AlbumSales[seq(sample(10)), ] * NA, jmvReadWrite::AlbumSales, jmvReadWrite::AlbumSales[seq(sample(10)), ] * NA)
    df4Chk <- inp2DF(dtaInp = inpDF, rmvEmp = TRUE)
    expect_s3_class(df4Chk, "data.frame")
    expect_identical(dim(df4Chk), c(200L, 5L))
    expect_named(df4Chk, c("selSbj", "Adverts", "Airplay", "Image", "Sales"))
    expect_named(attributes(df4Chk), c("names", "row.names", "class"))
    expect_true(all(df4Chk == jmvReadWrite::AlbumSales))

    inpDF <- rbind(jmvReadWrite::AlbumSales[seq(sample(10)), ] * NA, jmvReadWrite::AlbumSales[seq(1, 100), ],
                   jmvReadWrite::AlbumSales[1, ] * NA, jmvReadWrite::AlbumSales[seq(101, 200), ],
                   jmvReadWrite::AlbumSales[seq(sample(10)), ] * NA)
    expect_error(df4Chk <- inp2DF(dtaInp = inpDF, rmvEmp = TRUE),
                 paste("Empty rows are not permitted execpt from the begin or the end of an input data frame \\(in such",
                       "case, they are automatically removed\\)\\."))

    Sys.setenv(JAMOVI_R_VERSION = paste0(R.version$major, ".", R.version$minor))
    expect_error(jmvOpn(),
                 paste("The position of the jamovi executable could not be determined or it was not found at the",
                       "determined position\\. Determined position:"))
    Sys.unsetenv("JAMOVI_R_VERSION")
    expect_null(jmvPth(inpPth = R.home(), strTgt = "not_in_path", bfrTgt = TRUE))

    expect_warning(rtnDta(dtaFrm = jmvReadWrite::AlbumSales, fleOut = nmeOMV, psvAnl = TRUE),
                   paste("psvAnl is only possible if dtaInp is a file name \\(analyses are not stored in data frames,",
                         "only in the jamovi files\\)\\."))
    unlink(nmeOMV)
    expect_warning(rtnDta(dtaFrm = jmvReadWrite::AlbumSales, dtaInp = jmvReadWrite::AlbumSales, fleOut = nmeOMV, psvAnl = TRUE),
                   paste("psvAnl is only possible if dtaInp is a file name \\(analyses are not stored in data frames,",
                         "only in the jamovi files\\)\\."))
    expect_warning(rtnDta(dtaInp = file.path("..", "ToothGrowth.omv"), fleOut = "", psvAnl = TRUE),
                   paste("psvAnl is only possible if fleOut is a file name \\(analyses are not stored in data frames,",
                         "only in the jamovi files\\)\\."))

    set.seed(1)
    tmpDF <- as.data.frame(cor(matrix(rnorm(1000), nrow = 100)))
    expect_error(mtxF2S(tmpDF[-1, ]), regexp = "Input matrix needs to be symmetric.")
    df4Chk <- mtxF2S(tmpDF)
    expect_identical(dim(df4Chk), c(10L, 10L))
    expect_named(df4Chk, row.names(df4Chk))
    expect_named(df4Chk, sprintf("V%d", seq(10)))
    expect_false(anyNA(df4Chk))
    expect_identical(unname(colMeans(df4Chk)),
                     c(0.128183893, 0.096625131, 0.070568445, 0.115919003, 0.139886614, 0.058323693, 0.092441925,
                       0.106711615, 0.168887776, 0.10403618),
                     tolerance = 1e-6)

    df4Chk <- mtxF2S(tmpDF, rmvTrU = TRUE)
    expect_identical(dim(df4Chk), c(10L, 10L))
    expect_named(df4Chk, row.names(df4Chk))
    expect_named(df4Chk, sprintf("V%d", seq(10)))
    expect_identical(as.integer(colSums(is.na(df4Chk))), seq(0, 9))
    expect_identical(unname(colMeans(df4Chk, na.rm = TRUE)),
                     c(0.12818389, 0.10747174, 0.09210481, 0.16532417, 0.17717275, 0.18858648, 0.25467175, 0.34689183,
                       0.59969889, 1),
                     tolerance = 1e-6)

    df4Chk <- mtxF2S(tmpDF, rmvDgn = TRUE)
    expect_identical(dim(df4Chk), c(10L, 10L))
    expect_named(df4Chk, row.names(df4Chk))
    expect_named(df4Chk, sprintf("V%d", seq(10)))
    expect_identical(unname(colSums(is.na(df4Chk))), rep(1, 10))
    expect_identical(unname(colMeans(df4Chk, na.rm = TRUE)),
                     c(0.031315436, -0.003749854, -0.032701727, 0.017687781, 0.044318459, -0.046307008, -0.008397862,
                       0.007457349, 0.076541973, 0.004484645),
                     tolerance = 1e-6)

    df4Chk <- mtxF2S(tmpDF, rmvTrU = TRUE, mtxXps = TRUE)
    expect_identical(dim(df4Chk), c(10L, 10L))
    expect_named(df4Chk, row.names(df4Chk))
    expect_named(df4Chk, sprintf("V%d", seq(10)))
    expect_identical(as.integer(colSums(is.na(df4Chk))), seq(9, 0))
    expect_identical(unname(colMeans(df4Chk, na.rm = TRUE)),
                     c(1, 0.49950284, 0.322948658, 0.250480203, 0.26716593, 0.106717426, 0.129390323, 0.128305082,
                       0.165497776, 0.10403618),
                     tolerance = 1e-6)

    df4Chk <- mtxF2S(tmpDF, rmvTrU = TRUE, rmvDgn = TRUE, mtxXps = TRUE)
    expect_identical(dim(df4Chk), c(10L, 10L))
    expect_named(df4Chk, row.names(df4Chk))
    expect_named(df4Chk, sprintf("V%d", seq(10)))
    expect_identical(as.integer(colSums(is.na(df4Chk))), seq(10, 1))
    expect_identical(unname(colMeans(df4Chk, na.rm = TRUE)),
                     c(NA, -0.0009943199, -0.0155770134, 0.0006402703, 0.0839574127, -0.0719390890, -0.0157112896,
                       0.0037772361, 0.0611849980, 0.0044846446),
                     tolerance = 1e-6)

    df4Chk <- mtxF2S(tmpDF, mtxSps = TRUE)
    expect_identical(dim(df4Chk), c(9L, 10L))
    expect_named(df4Chk, c("Variable", sprintf("V%d", seq(1, 9))))
    expect_identical(row.names(df4Chk), sprintf("V%d", seq(2, 10)))
    expect_identical(unname(colSums(is.na(df4Chk))), c(0, seq(0, 8)))
    expect_identical(unname(colMeans(df4Chk[, -1], na.rm = TRUE)),
                     c(0.031315436, -0.004094296, -0.037594503,  0.026211536, 0.012607297, -0.014266906, 0.006228995,
                       0.020337746, 0.199397772),
                     tolerance = 1e-6)

    expect_identical(prsSyn("COMPUTE a = 1.")$typ, "SPSS")
    expect_identical(prsSyn(c("x = a + 1", "y = x * 2"))$typ, "jamovi")
    prsRes <- prsSyn(c("DO IF (a > 1).", "COMPUTE b = 2.", "END IF."))
    expect_identical(vapply(prsRes$stm, function(x) x$knd, character(1)), c("DO IF", "COMPUTE", "END IF"))
    expect_identical(vapply(prsSyn(c("COMPUTE a = 1", "COMPUTE b = 2"))$stm, function(x) x$cmd, character(1)), c("COMPUTE a = 1", "COMPUTE b = 2"))
    expect_error(prsSyn(c("COMPUTE a = 1.", "b = 2")), "mixes SPSS-commands and jamovi-syntax")
    expect_error(prsSyn("b = 2", synTyp = "SPSS"), "mixes SPSS-commands and jamovi-syntax")
    expect_error(prsSyn("COMPUTE a = 1.", synTyp = "jamovi"), "SPSS-commands, but jamovi")
    expect_error(prsSyn("SORT CASES BY a.", synTyp = "SPSS"), "SPSS-command is not supported")
    expect_error(prsSyn("SORT CASES BY a."), "neither a supported SPSS-command")
    expect_error(prsSyn("RECODE a (1 = 2).", vldKnd = "COMPUTE"), "Only the following kinds")
    expect_error(prsSyn(c("DO IF (a > 1).", "ELSE.", "ELSE.", "END IF.")), "More than one ELSE")
    expect_error(prsSyn(c("DO IF (a > 1).", "ELSE.", "ELSE IF (a > 2).", "END IF.")), "ELSE IF after ELSE")
    expect_error(prsSyn(c("ELSE IF (a > 1).", "ELSE.", "END IF.")), "ELSE IF without a preceding DO IF")
    expect_error(prsSyn(c(1, 2)), "has to be a character")
    # checking functions and variables
    expect_error(prsSyn("COMPUTE b = zz + 1.", "a"), "not contained in the data")
    expect_error(prsSyn("COMPUTE b = SYSTEM(a).", "a"), "unknown or not implemented")
    expect_error(prsSyn("b = SYSTEM(a)", "a"), "unknown or not implemented")
    expect_error(prsSyn("RECODE zz (1 = 2).", "a"), "not contained in the data")
    expect_error(prsSyn(c("COMPUTE d = c + 1.", "COMPUTE c = 1."), "a"), "not contained in the data")
    expect_identical(prsSyn(c("COMPUTE b = a + 1.", "RECODE b (1 = 2) INTO c.", "COMPUTE d = c + b."), "a")$typ, "SPSS")

    expect_identical(stmSpl("COMPUTE a = 1.5.\nCOMPUTE b = 'x. y'."), c("COMPUTE a = 1.5", "COMPUTE b = 'x. y'"))
    expect_identical(stmSpl(c("DO IF (a > 1).", "  COMPUTE b = 2.", "END IF")), c("DO IF (a > 1)", "COMPUTE b = 2", "END IF"))

    expect_identical(grpEnd("(a (b)) c", 1), 7L)
    expect_identical(grpEnd("(a)", 1), 3L)
    expect_identical(grpEnd("(a (b)) c", 1), 7L)
    expect_identical(grpEnd("x (a) y", 3), 5L)
    expect_identical(grpEnd("(a = ')') b", 1), 9L)
    expect_identical(grpEnd("(a = \")\") b", 1), 9L)
    expect_identical(grpEnd("(a = '(') b", 1), 9L)
    expect_identical(grpEnd("(')' (x))", 1), 9L)
    expect_identical(grpEnd("(\"x\" = 'y') z", 1), 11L)
    expect_identical(grpEnd("('a\"b)')", 1), 8L)
    expect_identical(grpEnd("(\"a'b)\")", 1), 8L)
    expect_error(grpEnd("(a", 1, "IF (a"), "IF (a", fixed = TRUE)
    expect_error(grpEnd("(a (b)", 1), "Unbalanced parentheses")
    expect_error(grpEnd("(a ')", 1), "Unbalanced parentheses")
    expect_error(grpEnd("(a = ')'", 1), "Unbalanced parentheses")

    expect_error(cndSel(tmpDF, c(TRUE, FALSE)), "condition must either be a single value or have one value per row")
    expect_error(cndSel(tmpDF, ""), "condition given as character must be a single, non-empty character string")
})

test_that("numFnC checks whether the values can be converted into numbers; cnvCol warns if they can't", {
    expect_true(numFnC(c(1.5, NA, 3)))
    expect_true(numFnC(c(TRUE, FALSE)))
    expect_true(numFnC(c("1", " 2.5 ", NA, "", "1e3")))
    expect_false(numFnC(c("1", "a")))
    expect_true(numFnC(factor(c("10", "20"))))
    expect_false(numFnC(factor(c("f", "m"))))
    fctCol <- factor(c("f", "m"))
    attr(fctCol, "values") <- c(1L, 2L)
    expect_true(numFnC(fctCol))
    # cnvCol: convertible character columns give no warning, the others a warning (and NA)
    expect_silent(numCol <- cnvCol(c("1", " 2 ", NA), "numeric"))
    expect_identical(numCol, c(1, 2, NA))
    expect_warning(numCol <- cnvCol(c("1", "a"), "numeric"), "Not all values can be converted into numbers")
    expect_identical(numCol, c(1, NA))
    expect_warning(cnvCol(c("1", "a"), "integer"), "Not all values can be converted into numbers")
})

test_that("cnvCol converts into ordered factors (numeric levels are sorted numerically)", {
    ordRes <- cnvCol(c("1", "10", "2", NA), "ordered")
    expect_true(is.ordered(ordRes))
    expect_identical(levels(ordRes), c("1", "2", "10"))
    expect_identical(as.character(ordRes), c("1", "10", "2", NA))
    # a factor with numeric levels in the wrong order; the attributes are retained
    fctCol <- factor(c("1", "10", "2"))
    attr(fctCol, "jmv-desc") <- "Label"
    ordRes <- cnvCol(fctCol, "ordered")
    expect_identical(levels(ordRes), c("1", "2", "10"))
    expect_identical(attr(ordRes, "jmv-desc"), "Label")
    expect_true(is.ordered(cnvCol(c(3, 1, 2), "ordered")))
    expect_identical(levels(cnvCol(c(3, 1, 2), "ordered")), c("1", "2", "3"))
    # a factor with codes: the order of the levels is retained; already ordered columns are not changed
    fctCol <- factor(c("m", "f"), levels = c("f", "m"))
    attr(fctCol, "values") <- c(1L, 2L)
    expect_identical(levels(cnvCol(fctCol, "ordered")), c("f", "m"))
    expect_true(is.ordered(cnvCol(fctCol, "ordered")))
    # labelled columns (attribute "labels" as in haven; the codes are stored in "values") become ordered, too
    lblCol <- c(1, 2, 1, 3)
    attr(lblCol, "labels") <- c(low = 1, medium = 2, high = 3)
    lblRes <- cnvCol(lblCol, "ordered")
    expect_true(is.ordered(lblRes))
    expect_identical(levels(lblRes), c("low", "medium", "high"))
    expect_identical(attr(lblRes, "values"), 1:3)
    expect_identical(cnvCol(ordRes, "ordered"), ordRes)
    # text: the order of the levels of a factor is retained (no warning); characters are sorted alphabetically (warning)
    expect_silent(ordRes <- cnvCol(factor(c("low", "high"), levels = c("low", "high")), "ordered"))
    expect_identical(levels(ordRes), c("low", "high"))
    expect_warning(ordRes <- cnvCol(c("low", "high"), "ordered"), "ordered alphabetically")
    expect_identical(levels(ordRes), c("high", "low"))
})

test_that("unqStr removes the quotation marks of strings", {
    expect_identical(unqStr(c("'abc'", "\"it\"\"s\"", "12")), c("abc", "it\"s", "12"))
    expect_identical(unqStr(c("  'a b'  ", " x ")), c("a b", "x"))
    expect_identical(unqStr("\"_\""), "_")
    expect_identical(unqStr(character(0)), character(0))
})
