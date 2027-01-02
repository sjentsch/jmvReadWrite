test_that("clnSPS cleans SPSS-syntax", {
    # comments, commands spread over several lines, abbreviated and lowercase commands, several commands per line
    expect_identical(clnSPS(c("* a comment.", "COMPUTE a = 1.", "  EXECUTE.")), c("COMPUTE a = 1.", "EXECUTE."))
    expect_identical(clnSPS(c("COMPUTE a =", "  1 + 2.")), "COMPUTE a = 1 + 2.")
    expect_identical(clnSPS("COMPUTE a = 1. /* a comment */"), "COMPUTE a = 1.")
    expect_identical(clnSPS("EXECUTE. COMPUTE a = 1."), c("EXECUTE.", "COMPUTE a = 1."))
    expect_identical(clnSPS("compute a = 1."), "COMPUTE a = 1.")
    expect_identical(clnSPS("FREQ VARIABLES=x."), "FREQUENCIES VARIABLES=x.")
    expect_identical(clnSPS("COMPUTE a = 'abc' + 'def'."), "COMPUTE a = 'abcdef'.")
    # text inside quotation marks is not split
    expect_identical(clnSPS("TITLE 'one. two'."), "TITLE 'one. two'.")
    expect_error(clnSPS("TITLE 'one."), "quotation mark")
    # prpSPS also removes empty lines and checks that the commands are valid
    expect_identical(prpSPS(c("", "COMPUTE a = 1.", "")), "COMPUTE a = 1.")
    expect_error(prpSPS("This is not a command."), "could not be parsed")
})

test_that("mtcCmd expands abbreviated commands", {
    expect_identical(mtcCmd("SORT CAS BY x."), "SORT CASES BY x.")
    expect_identical(mtcCmd("DESC VARIABLES=x."), "DESCRIPTIVES VARIABLES=x.")
    expect_null(mtcCmd("QQQQQ x."))
})

test_that("spv2sps helpers work", {
    expect_identical(htm2txt("a &gt; b &amp;&amp; c<br>d <b>e</b>"), "a > b && c\n d  e ")
    expect_identical(rmvInf(c("COMPUTE a = 1.", "Any changes made to the working file", "The time now is 10:10",
                              "FREQUENCIES VARIABLES=a.")),
                     c("COMPUTE a = 1.", "FREQUENCIES VARIABLES=a."))
    expect_identical(rmvInf(c("Data written to a.sav.", "3 variables and 20 cases written.", "Variable: a",
                              "Variable: b", "", "EXECUTE.")),
                     c("", "EXECUTE."))
    expect_identical(mrgErr(c(">Error # 1 in column 2.", ">The command is not recognized.", "EXECUTE.")),
                     c(">Error # 1 in column 2. The command is not recognized.", "EXECUTE."))
    # warnings are removed, commands that were not executed are removed together with the error message
    expect_identical(hdlErr(c("EXECUTE.", ">Warning # 1", ">Some text.", "COMPUTE a = 1.")),
                     c("EXECUTE.", "COMPUTE a = 1."))
    txtErr <- c("COMPUTE a = 1.", "FREQUENCIES VARIABLES=nope.", ">Error # 4095 in column 23.  Text: nope",
                ">The variable is unknown.", ">This command not executed.", "EXECUTE.")
    expect_identical(hdlErr(txtErr), c("COMPUTE a = 1.", "EXECUTE."))
    expect_error(suppressMessages(hdlErr(c("EXECUTE.", ">Something unknown."))), "Not yet implemented")
    expect_identical(suppressMessages(hdlErr(c("EXECUTE.", ">Something unknown."), rmvInv = TRUE)), "EXECUTE.")
    expect_identical(rmvDup(c("a", "a", "b", "a")), c("a", "b", "a"))
    expect_identical(rmvDup(character(0)), character(0))
})

test_that("splDta distributes commands between data files", {
    expect_identical(splDta(c("COMPUTE a = 1.", "FREQUENCIES VARIABLES=a."), "a.sav"),
                     list(fle = "a.sav", stm = list(c("COMPUTE a = 1.", "FREQUENCIES VARIABLES=a.")),
                          get = NA_character_))
    stmDta <- splDta(c("GET FILE='C:\\data\\a.sav'.", "COMPUTE a = 1.", "GET FILE='b.sav'.", "EXECUTE."))
    expect_identical(stmDta$fle, c("C:/data/a.sav", "b.sav"))
    expect_identical(stmDta$stm, list("COMPUTE a = 1.", "EXECUTE."))
    # the GET-commands are kept (they may contain KEEP, DROP, and RENAME)
    expect_identical(stmDta$get, c("GET FILE='C:\\data\\a.sav'.", "GET FILE='b.sav'."))
    expect_error(splDta("COMPUTE a = 1."), "does not contain the name of a data file")
    expect_error(fndFle("not_existing.sav", tempdir()), "not found")
    fleTmp <- tempfile(fileext = ".csv")
    writeLines("a", fleTmp)
    expect_identical(fndFle(file.path("not_existing_dir", basename(fleTmp)), dirname(fleTmp)),
                     file.path(dirname(fleTmp), basename(fleTmp)))
    unlink(fleTmp)
})

test_that("variables are extracted from commands", {
    dtaFrm <- data.frame(Group = rep(1:2, 3), x = 1:6, y = 6:1, z = c(2, 4, 1, 3, 6, 5))
    expect_identical(spSub("T-TEST GROUPS=Group(1 2) /VARIABLES=x /CRITERIA=CI(.95)."),
                     c("T-TEST GROUPS=Group(1 2)", "VARIABLES=x", "CRITERIA=CI(.95)"))
    expect_identical(getVar(spSub("T-TEST GROUPS=Group(1 2) /VARIABLES=x y."), dtaFrm),
                     list(c("x", "y"), "Group", NULL))
    expect_identical(getVar(spSub("DESCRIPTIVES VARIABLES=x TO z."), dtaFrm)[[1]], c("x", "y", "z"))
    expect_identical(getVar(spSub("DESCRIPTIVES VARIABLES=X."), dtaFrm)[[1]], "x")
    expect_warning(crrVar <- getVar(spSub("DESCRIPTIVES VARIABLES=x nope."), dtaFrm), "not contained")
    expect_identical(crrVar[[1]], c("x", "#nope"))
    expect_identical(chkMsV(crrVar, FALSE), 2)
    expect_identical(chkMsV(crrVar, TRUE), 1)
    expect_identical(chkMsV(getVar(spSub("DESCRIPTIVES VARIABLES=x y."), dtaFrm), TRUE), 0)
    expect_identical(getVar(spSub("CROSSTABS /TABLES=x BY y BY z."), dtaFrm), list("x", c("y", "z"), NULL))
    expect_identical(getVar(spSub("REGRESSION /DEPENDENT x /METHOD=ENTER y z."), dtaFrm), list("x", NULL, c("y", "z")))
    expect_identical(fixVar(c("x", "BY", "GROUP"), "", names(dtaFrm), FALSE), c("x", "BY", "Group"))
    expect_error(fixVar(c("TO", "z"), "", names(dtaFrm), FALSE), "TO")
})

test_that("arguments of jmv-functions are formatted", {
    expect_identical(dpsVal(list(a = "x", b = c(1, 2), c = TRUE, d = rawTxt("vars(a, b)"))),
                     "list(a = \"x\", b = c(1, 2), c = TRUE, d = vars(a, b))")
    expect_identical(dpsVal(fmtVar(c("a b", "c"))), "vars(`a b`, c)")
    expect_identical(dpsVal(fmtVar("a")), "a")
    expect_null(fmtVar(character(0)))
    expect_identical(dpsVal(fmtTrm(c("a*b", "c"))), "~ a:b + c")
    expect_identical(argCI("CRITERIA=CI(.95)"), list(ci = TRUE, ciWidth = 95))
    expect_identical(argCI("CINTERVAL 90"), list(ci = TRUE, ciWidth = 90))
    expect_identical(argTls("PERCENTILES(10,50,90)=EMPIRICAL"), list(pc = TRUE, pcValues = "10,50,90"))
    expect_identical(argTls("PERCENTILES=25 50 75"), list(pc = TRUE, pcValues = "25,50,75"))
    expect_identical(argTls("NTILES=4"), list(pcEqGr = TRUE, pcNEqGr = 4L))
    expect_identical(argSS(c("UNIANOVA y BY a", "METHOD=SSTYPE(2)"), "jmv::ANOVA"), "2")
    expect_identical(argSS("UNIANOVA y BY a", "jmv::ANOVA"), "3")
    expect_identical(argPHT("POSTHOC=a(TUKEY)", "jmv::anovaOneW"), list(phMethod = "tukey"))
    expect_identical(argMsV("MISSING=LISTWISE"), list(miss = "listwise"))
    expect_identical(grpVal("T-TEST GROUPS=Group(1 2)"), c("1", "2"))
    expect_identical(grpVal("T-TEST GROUPS=Group(50)"), "50")
    expect_identical(fmtVlu(1:3, c("1", "2")), c("1", "2"))
    expect_identical(fmtVlu(c("a", "b"), c("a", "b")), c("\"a\"", "\"b\""))
})

test_that("sps2jmv executes data modifications and converts analyses", {
    skip_if_not_installed("jmv")
    dtaFrm <- data.frame(Group = rep(1:2, each = 5), x = c(3, 5, 4, 6, 7, 8, 9, 7, 6, 10),
                         y = c(1, 3, 2, 5, 4, 6, 7, 5, 4, 8))

    # COMPUTE (via calculate_vars_omv), FILTER, and SORT CASES change the data / the analyses that follow
    crrSPS <- c("COMPUTE z = x + y.", "COMPUTE filter_$ = (x > 5).", "FILTER BY filter_$.", "EXECUTE.",
                "SORT CASES BY y (D).", "DESCRIPTIVES VARIABLES=x z /STATISTICS=MEAN STDDEV.", "FILTER OFF.",
                "T-TEST GROUPS=Group(1 2) /VARIABLES=x /CRITERIA=CI(.95).")
    crrJMV <- sps2jmv(crrSPS, dtaFrm)
    dtaRes <- attr(crrJMV, "dataset")
    expect_identical(as.numeric(dtaRes$z), as.numeric(dtaRes$x + dtaRes$y))
    expect_identical(as.numeric(dtaRes$y), c(8, 7, 6, 5, 5, 4, 4, 3, 2, 1))
    # the filter (x > 5) is applied via Computed variables that are filtered with FILTER (jamovi has no subset)
    expect_true(any(grepl("^jmv::descriptives\\(data = data, vars = vars\\(x_F01, z_F01\\)", crrJMV)))
    expect_identical(as.numeric(dtaRes$x_F01), ifelse(dtaRes$x > 5, dtaRes$x, NA_real_))
    expect_identical(as.numeric(dtaRes$z_F01), ifelse(dtaRes$x > 5, dtaRes$z, NA_real_))
    expect_match(attr(dtaRes$x_F01, "formula"), "^FILTER\\(x, ")
    expect_true(any(grepl("^# <variable>_F01 = FILTER\\(<variable>, ", crrJMV)))
    # the groups of the t-test are selected in the same way (the filter was switched off)
    expect_true(any(grepl("^jmv::ttestIS\\(data = data, vars = x_G, group = Group_G", crrJMV)))
    expect_match(attr(dtaRes$x_G, "formula"), "^FILTER\\(x, ")
    expect_false(any(grepl("subset", crrJMV, fixed = TRUE)))
    expect_identical(crrJMV[1], "# SPSS: COMPUTE z = x + y.")

    # commands that are not implemented lead to a warning and are included as comment
    expect_warning(crrJMV <- sps2jmv("WEIGHT BY x.", dtaFrm), "not \\(yet\\) implemented")
    expect_identical(crrJMV, structure(c("# SPSS: WEIGHT BY x.", "# This SPSS-command is not (yet) implemented."),
                                       dataset = dtaFrm))
    expect_warning(crrJMV <- sps2jmv("FACTOR VARIABLES=x y.", dtaFrm), "not \\(yet\\) converted")
    expect_true(any(grepl("jmv::pca or jmv::efa", crrJMV, fixed = TRUE)))

    # analyses with variables that are not in the data are commented out (unless runMsV is set)
    expect_warning(crrJMV <- sps2jmv("DESCRIPTIVES VARIABLES=x nope.", dtaFrm), "not contained")
    expect_true(any(grepl("^# jmv::descriptives\\(", crrJMV)))
    expect_warning(crrJMV <- sps2jmv("DESCRIPTIVES VARIABLES=x nope.", dtaFrm, runMsV = TRUE), "not contained")
    expect_true(any(grepl("^jmv::descriptives\\(", crrJMV)))

    # DELETE VARIABLES
    expect_named(attr(sps2jmv("DELETE VARIABLES y.", dtaFrm), "dataset"), c("Group", "x"))
    # errors in COMPUTE are not tolerated
    expect_error(sps2jmv("COMPUTE z = nope + 1.", dtaFrm), "could not be executed")
    expect_error(sps2jmv(character(0), dtaFrm), "requires a character vector")
})

test_that("spss_to_omv checks its input", {
    expect_error(spss_to_omv(), "Exactly one")
    expect_error(spss_to_omv(fleSPS = "a.sps", crrSPS = "EXECUTE."), "Exactly one")
    expect_error(spss_to_omv(crrSPS = character(0)), "has to be a character vector")
    expect_error(spss_to_omv(crrSPS = "EXECUTE.", rmvInv = NA), "TRUE or FALSE")
    expect_error(spss_to_omv(fleSPS = file.path(tempdir(), "not_existing.sps")), "not found")
    expect_error(spss_to_omv(fleSPV = file.path(tempdir(), "not_existing.spv")), "not found")
    # SPSS-syntax without a data file
    expect_error(spss_to_omv(crrSPS = "FREQUENCIES VARIABLES=x."), "does not contain the name of a data file")
    # the data file can't be found
    expect_error(spss_to_omv(crrSPS = c("GET FILE='not_existing.sav'.", "FREQUENCIES VARIABLES=x.")), "not found")
})

test_that("spss_to_omv converts syntax with a data file", {
    skip_if_not_installed("jmv")
    dtaFrm <- data.frame(Group = rep(1:2, each = 5), x = c(3, 5, 4, 6, 7, 8, 9, 7, 6, 10))
    fleCSV <- file.path(tempdir(), "spss_to_omv_test.csv")
    utils::write.csv(dtaFrm, fleCSV, row.names = FALSE)
    crrSPS <- c(sprintf("GET FILE='%s'.", fleCSV), "COMPUTE y = x * 2.", "EXECUTE.", "FREQUENCIES VARIABLES=y.")
    crrJMV <- spss_to_omv(crrSPS = crrSPS)
    expect_named(crrJMV, "spss_to_omv_test.csv")
    expect_true(any(grepl("^jmv::descriptives\\(data = data, vars = y", crrJMV[[1]])))
    expect_identical(as.numeric(attr(crrJMV[[1]], "dataset")$y), dtaFrm$x * 2)
    # the same syntax from a file (the data file is found since the data file is in the same directory)
    fleSPS <- file.path(tempdir(), "spss_to_omv_test.sps")
    writeLines(crrSPS, fleSPS)
    expect_identical(spss_to_omv(fleSPS = fleSPS), crrJMV)
    expect_warning(spss_to_omv(fleSPS = fleSPS, fleOut = file.path(tempdir(), "out.omv")), "fleOut is not yet used")
    unlink(c(fleCSV, fleSPS))
})

test_that("getMsV and cnvMsV handle the subcommand MISSING", {
    expect_identical(getMsV(c("DESCRIPTIVES VARIABLES=x", "STATISTICS=MEAN")), character(0))
    expect_identical(getMsV(c("DESCRIPTIVES VARIABLES=x", "MISSING=LISTWISE INCLUDE")), c("LISTWISE", "INCLUDE"))
    expect_identical(getMsV(c("NPTESTS", "MISSING SCOPE=ANALYSIS USERMISSING=EXCLUDE")),
                     c("SCOPE", "ANALYSIS", "USERMISSING", "EXCLUDE"))
    # same handling as in SPSS: no comment
    expect_identical(cnvMsV("DESCRIPTIVES VARIABLES=x y", "dsc", list(), list(c("x", "y")))$cmt, character(0))
    expect_identical(cnvMsV("MISSING=LISTWISE", "reg", list(), list("y", NULL, c("a", "b")))$cmt, character(0))
    # SPSS: listwise (explicit), jamovi: separately for each variable -> comment (only for more than one variable)
    msvRes <- cnvMsV(c("DESCRIPTIVES VARIABLES=x y", "MISSING=LISTWISE"), "dsc", list(), list(c("x", "y")))
    expect_length(msvRes$cmt, 2)
    expect_match(msvRes$cmt[1], "SPSS uses listwise")
    expect_match(msvRes$cmt[2], "jamovi uses separately")
    expect_identical(cnvMsV("MISSING=LISTWISE", "dsc", list(), list("x"))$cmt, character(0))
    # SPSS: listwise (default of EXAMINE)
    expect_match(cnvMsV("EXAMINE VARIABLES=x y", "exm", list(), list(c("x", "y")))$cmt[1], "by default listwise")
    # SPSS: default pairwise, listwise requested; for two variables there is no difference
    expect_length(cnvMsV("MISSING=LISTWISE", "cor", list(), list(c("a", "b", "c")))$cmt, 2)
    expect_identical(cnvMsV("MISSING=LISTWISE", "cor", list(), list(c("a", "b")))$cmt, character(0))
    expect_match(cnvMsV("MISSING=PAIRWISE", "reg", list(), list("y", NULL, c("a", "b")))$cmt[1], "SPSS uses pairwise")
    # if the jmv-function has the argument miss, it is set and there is no comment
    cmdTTs <- c("T-TEST GROUPS=g(1 2)", "MISSING=LISTWISE")
    msvRes <- cnvMsV(cmdTTs, "tti", list(miss = "perAnalysis"), list(c("x", "y")))
    expect_identical(msvRes$arg$miss, "listwise")
    expect_identical(msvRes$cmt, character(0))
    msvRes <- cnvMsV("T-TEST GROUPS=g(1 2)", "tti", list(miss = "perAnalysis"), list("x"))
    expect_identical(msvRes$arg$miss, "perAnalysis")
    # keywords with an effect that is independent of the number of variables
    expect_match(cnvMsV("MISSING=INCLUDE", "frq", list(), list("x"))$cmt[1], "user-defined missing values")
    expect_match(cnvMsV("MISSING=MEANSUBSTITUTION", "reg", list(), list("y", NULL, "a"))$cmt[1], "MEANSUBSTITUTION")
    expect_match(cnvMsV("MISSING=DEPENDENT", "mns", list(), list("x"))$cmt[1], "grouping variables")
})

test_that("sps2jmv assigns value labels and issues warnings if they can't be applied", {
    dtaFrm <- data.frame(g = c(1, 2, 2, 1))
    crrJMV <- sps2jmv(c("VALUE LABELS g 1 'male' 2 'female'.", "COMPUTE h = g * 10.", "EXECUTE."), dtaFrm)
    expect_identical(levels(attr(crrJMV, "dataset")$g), c("male", "female"))
    expect_identical(as.numeric(attr(crrJMV, "dataset")$h), c(10, 20, 20, 10))
    expect_true(any(grepl("^# SPSS: VALUE LABELS g", crrJMV)))
    expect_warning(crrJMV <- sps2jmv("VALUE LABELS zz 1 'a'.", dtaFrm),
                   "SPSS-command no. 1: Variable\\(s\\) \"zz\" not contained in the data")
    expect_true(any(grepl("not (or only partly) applied", crrJMV, fixed = TRUE)))
    expect_identical(attr(crrJMV, "dataset")$g, dtaFrm$g)
    # the labels of the filter variable are ignored
    fltJMV <- sps2jmv("VALUE LABELS filter_$ 0 'Not Selected' 1 'Selected'.", data.frame(filter__ = c(0, 1)))
    expect_identical(attr(fltJMV, "dataset")$filter__, c(0, 1))
})

test_that("sps2jmv carries out the modifications of the data first and handles SORT CASES", {
    skip_if_not_installed("jmv")
    dtaFrm <- data.frame(Group = rep(1:2, each = 5), x = c(3, 5, 4, 6, 7, 8, 9, 7, 6, 10),
                         y = c(1, 3, 2, 5, 4, 6, 7, 5, 4, 8))
    # the modification of the data comes first, also if it is after the analysis (and is therefore used by it)
    crrJMV <- sps2jmv(c("DESCRIPTIVES VARIABLES=x.", "COMPUTE z = x * 2."), dtaFrm)
    expect_identical(crrJMV[1], "# SPSS: COMPUTE z = x * 2.")
    expect_identical(as.numeric(attr(crrJMV, "dataset")$z), dtaFrm$x * 2)
    expect_true(grep("^# SPSS: COMPUTE", crrJMV) < grep("^# SPSS: DESCRIPTIVES", crrJMV))
    # only the last SORT CASES is executed, the earlier ones are replaced with a comment
    crrJMV <- sps2jmv(c("SORT CASES BY x.", "SORT CASES BY y (D).", "DESCRIPTIVES VARIABLES=x."), dtaFrm)
    expect_identical(as.numeric(attr(crrJMV, "dataset")$y), sort(dtaFrm$y, decreasing = TRUE))
    expect_true(any(grepl("# Not executed: the data set is sorted later (command no. 2: SORT CASES BY y (D)),",
                          crrJMV, fixed = TRUE)))
    # if commands follow that depend on the order of the cases, the earlier SORT CASES is executed
    crrJMV <- sps2jmv(c("SORT CASES BY x.", "N OF CASES 3.", "SORT CASES BY y (D).", "DESCRIPTIVES VARIABLES=x."),
                      dtaFrm)
    expect_false(any(grepl("Not executed", crrJMV, fixed = TRUE)))
    expect_identical(as.numeric(attr(crrJMV, "dataset")$y), sort(dtaFrm$y, decreasing = TRUE))
    # DELETE VARIABLES: variables that are used in analyses are retained
    crrJMV <- sps2jmv(c("DELETE VARIABLES y z.", "DESCRIPTIVES VARIABLES=y."), cbind(dtaFrm, z = 1))
    expect_named(attr(crrJMV, "dataset"), c("Group", "x", "y"))
    expect_true(any(grepl("# Not deleted (they are used in analyses): y", crrJMV, fixed = TRUE)))
})

test_that("sps2jmv converts FILTER into Computed variables", {
    skip_if_not_installed("jmv")
    dtaFrm <- data.frame(x = c(3, 5, 4, 6, 7, 8), y = c(1, 3, 2, 5, 4, 6), flt = c(1, 0, 1, 1, 0, 1))
    # several (different) filters are numbered consecutively, the same filter obtains the same suffix
    crrSPS <- c("COMPUTE f1 = (x > 4).", "FILTER BY f1.", "DESCRIPTIVES VARIABLES=x.", "FILTER BY flt.",
                "DESCRIPTIVES VARIABLES=x y.", "FILTER OFF.", "DESCRIPTIVES VARIABLES=x.", "FILTER BY f1.",
                "DESCRIPTIVES VARIABLES=y.")
    crrJMV <- sps2jmv(crrSPS, dtaFrm)
    dtaRes <- attr(crrJMV, "dataset")
    expect_true(all(c("x_F01", "x_F02", "y_F02", "y_F01") %in% names(dtaRes)))
    expect_identical(as.numeric(dtaRes$x_F01), c(NA, 5, NA, 6, 7, 8))
    expect_identical(as.numeric(dtaRes$x_F02), c(3, NA, 4, 6, NA, 8))
    dscJMV <- grep("^jmv::descriptives", crrJMV, value = TRUE)
    expect_length(dscJMV, 4)
    expect_match(dscJMV[1], "^jmv::descriptives\\(data = data, vars = x_F01[,)]")
    expect_match(dscJMV[2], "^jmv::descriptives\\(data = data, vars = vars\\(x_F02, y_F02\\)")
    expect_match(dscJMV[3], "^jmv::descriptives\\(data = data, vars = x[,)]")
    expect_match(dscJMV[4], "^jmv::descriptives\\(data = data, vars = y_F01[,)]")
    expect_true(any(grepl("^# The analyses below use the original variables again.", crrJMV)))
    # an existing variable with the same name but a different formula is not overwritten
    selRes <- addSel(dtaRes, "x", list(list(tag = "F01", cnd = "y > 2")), "DESCRIPTIVES VARIABLES=x.")
    expect_identical(selRes$nme, "x_F01_2")
    expect_identical(as.numeric(selRes$dta$x_F01), as.numeric(dtaRes$x_F01))
    oldCnd <- sub("^FILTER\\(x, (.*)\\)$", "\\1", attr(dtaRes$x_F01, "formula"))
    selRes <- addSel(dtaRes, "x", list(list(tag = "F01", cnd = oldCnd)), "DESCRIPTIVES VARIABLES=x.")
    expect_identical(selRes$nme, "x_F01")
    expect_length(selRes$cmt, 0)
    # a filter variable that can't be converted: a warning, the analyses are not filtered
    expect_warning(expect_warning(crrJMV <- sps2jmv(c("FILTER BY nope.", "DESCRIPTIVES VARIABLES=x."), dtaFrm),
                                  "not contained"), "could not be converted")
    expect_true(any(grepl("^jmv::descriptives\\(data = data, vars = x[,)]", crrJMV)))
    # a filter that doesn't select any case
    expect_warning(sps2jmv(c("COMPUTE f0 = (x > 100).", "FILTER BY f0.", "DESCRIPTIVES VARIABLES=x."), dtaFrm),
                   "selects no cases")
})

test_that("sps2jmv converts SPLIT FILE into analyses for each level", {
    skip_if_not_installed("jmv")
    dtaFrm <- data.frame(Sex = rep(c("Male", "Female"), 3), Grp = rep(1:3, each = 2), x = c(3, 5, 4, 6, 7, 8))
    crrSPS <- c("SPLIT FILE BY Sex.", "DESCRIPTIVES VARIABLES=x.", "SPLIT FILE OFF.", "DESCRIPTIVES VARIABLES=x.")
    crrJMV <- sps2jmv(crrSPS, dtaFrm)
    dtaRes <- attr(crrJMV, "dataset")
    expect_identical(as.numeric(dtaRes$x_Female), c(NA, 5, NA, 6, NA, 8))
    expect_identical(as.numeric(dtaRes$x_Male), c(3, NA, 4, NA, 7, NA))
    expect_match(attr(dtaRes$x_Male, "formula"), "^FILTER\\(x, Sex == .Male.\\)")
    dscJMV <- grep("^jmv::descriptives", crrJMV, value = TRUE)
    expect_length(dscJMV, 3)
    expect_match(dscJMV[1], "vars = x_Female[,)]")
    expect_match(dscJMV[2], "vars = x_Male[,)]")
    expect_match(dscJMV[3], "vars = x[,)]")
    expect_true(any(grepl("^# SPLIT FILE: Sex = Female", crrJMV)))
    expect_true(any(grepl("^# SPLIT FILE: Sex = Male", crrJMV)))
    expect_true(any(grepl("^# The analyses below are no longer split.", crrJMV)))
    # the SPSS-command is only noted once (and not for each level)
    expect_length(grep("^# SPSS: DESCRIPTIVES", crrJMV), 2)
    # several variables: all combinations of the levels (numbers as levels), and they can be combined with filters
    crrJMV <- sps2jmv(c("COMPUTE f1 = (x > 3).", "FILTER BY f1.", "SPLIT FILE LAYERED BY Sex Grp.",
                        "DESCRIPTIVES VARIABLES=x."), dtaFrm)
    dtaRes <- attr(crrJMV, "dataset")
    expect_true(all(c("x_F01_Female_1", "x_F01_Male_1", "x_F01_Female_2", "x_F01_Male_3") %in% names(dtaRes)))
    expect_length(grep("^jmv::descriptives", crrJMV), 6)
    expect_identical(as.numeric(dtaRes$x_F01_Male_3), c(NA, NA, NA, NA, 7, NA))
    # variables that are not found: a warning, and no split
    expect_warning(expect_warning(crrJMV <- sps2jmv(c("SPLIT FILE BY nope.", "DESCRIPTIVES VARIABLES=x."), dtaFrm),
                                  "not contained"), "NOT split")
    expect_true(any(grepl("^jmv::descriptives\\(data = data, vars = x[,)]", crrJMV)))
    # splCmb
    splLst <- splCmb(dtaFrm, "Sex")
    expect_identical(vapply(splLst, function(x) x$tag, character(1)), c("Female", "Male"))
    expect_identical(splLst[[1]]$cnd, "Sex == \"Female\"")
    expect_identical(splCmb(dtaFrm, c("Sex", "Grp"))[[4]]$cnd, "Sex == \"Male\" and Grp == 1")
})

test_that("sps2jmv converts N OF CASES and SAMPLE into Computed variables", {
    skip_if_not_installed("jmv")
    dtaFrm <- data.frame(x = c(3, 5, 4, 6, 7, 8, 9, 7, 6, 10), y = 1:10)
    crrJMV <- sps2jmv(c("N OF CASES 3.", "DESCRIPTIVES VARIABLES=x.", "USE ALL.", "DESCRIPTIVES VARIABLES=x."), dtaFrm)
    dtaRes <- attr(crrJMV, "dataset")
    expect_identical(as.numeric(dtaRes$x_S1), c(3, 5, 4, rep(NA, 7)))
    expect_match(attr(dtaRes$x_S1, "formula"), "^FILTER\\(x, ROW\\(\\) <= 3\\)")
    dscJMV <- grep("^jmv::descriptives", crrJMV, value = TRUE)
    expect_match(dscJMV[1], "vars = x_S1[,)]")
    expect_match(dscJMV[2], "vars = x[,)]")
    # SAMPLE: a proportion, or n out of the first m cases; the suffixes are numbered consecutively
    set.seed(1)
    crrJMV <- sps2jmv(c("SAMPLE 0.5.", "DESCRIPTIVES VARIABLES=x.", "SAMPLE 4 FROM 8.", "DESCRIPTIVES VARIABLES=x."),
                      dtaFrm)
    dtaRes <- attr(crrJMV, "dataset")
    expect_identical(sum(!is.na(dtaRes$x_S1)), 5L)
    expect_identical(sum(!is.na(dtaRes$x_S2)), 4L)
    expect_match(attr(dtaRes$x_S2, "formula"), "^FILTER\\(x, MATCH\\(ROW\\(\\), ")
    # the second sample is drawn from the cases that were selected by the first
    expect_true(all(which(!is.na(dtaRes$x_S2)) %in% which(!is.na(dtaRes$x_S1))))
    expect_true(any(grepl("^# SAMPLE: a random sample of 5 cases", crrJMV)))
    # the rows are the rows of the (finally) sorted data
    crrJMV <- sps2jmv(c("N OF CASES 2.", "SORT CASES BY y (D).", "DESCRIPTIVES VARIABLES=x."), dtaFrm)
    expect_identical(as.numeric(attr(crrJMV, "dataset")$x_S1), c(rep(NA, 8), 5, 3))
    # invalid commands
    expect_warning(sps2jmv(c("N OF CASES x.", "DESCRIPTIVES VARIABLES=x."), dtaFrm), "could not be converted")
    expect_warning(sps2jmv(c("SAMPLE 2.", "DESCRIPTIVES VARIABLES=x."), dtaFrm), "could not be converted")
    # rowCmd and rowFml
    expect_identical(rowCmd("N OF CASES 3.", 1:10, 1:10)$ids, 1:3)
    expect_identical(rowCmd("N OF CASES 30 ESTIMATED.", 1:10, 1:10)$ids, 1:10)
    expect_length(rowCmd("SAMPLE 0.3.", 1:10, 1:10)$ids, 3)
    expect_true(all(rowCmd("SAMPLE 3 FROM 5.", 1:10, 1:10)$ids <= 5))
    expect_identical(rowCmd("N OF CASES 3.", 10:1, c(10, 9, 5, 2))$ids, c(10L, 9L, 5L))
    expect_null(rowCmd("SAMPLE x FROM 5.", 1:10, 1:10))
    expect_identical(rowFml(1:3), "ROW() <= 3")
    expect_identical(rowFml(c(5, 2)), "MATCH(ROW(), 2, 5)")
    expect_identical(rowFml(c(9, 10)), "MATCH(ROW(), 9, 10)")
    # blocks of consecutive rows (e.g., after sorting) are written as ranges if that is shorter than MATCH
    expect_identical(rowFml(20:30), "ROW() >= 20 and ROW() <= 30")
    expect_identical(rowFml(c(10:20, 30:40)), "(ROW() >= 10 and ROW() <= 20) or (ROW() >= 30 and ROW() <= 40)")
    expect_identical(rowFml(c(5, 7:30)), "ROW() == 5 or (ROW() >= 7 and ROW() <= 30)")
    expect_identical(rowFml(integer(0)), "ROW() <= 0")
    # a few scattered rows (e.g., from SAMPLE): MATCH
    expect_identical(rowFml(c(3, 8, 20, 21, 40)), "MATCH(ROW(), 3, 8, 20, 21, 40)")
    # N OF CASES followed by a sort: the cases are in the last rows (a range instead of the first rows)
    crrJMV <- sps2jmv(c("N OF CASES 6.", "SORT CASES BY y (D).", "DESCRIPTIVES VARIABLES=x."), dtaFrm)
    expect_match(attr(attr(crrJMV, "dataset")$x_S1, "formula"),
                 "^FILTER\\(x, ROW\\(\\) >= 5 and ROW\\(\\) <= 10\\)")
})

test_that("expInc expands INCLUDE and INSERT", {
    fleDir <- tempfile("inc")
    dir.create(fleDir)
    on.exit(unlink(fleDir, recursive = TRUE), add = TRUE)
    fleInc <- gsub("\\", "/", file.path(fleDir, "inc.sps"), fixed = TRUE)
    writeLines(c("* a comment.", "COMPUTE z = x + y.", "EXECUTE."), fleInc)
    cmtBgn <- "COMMENT begin of the included syntax file inc.sps."
    cmtEnd <- "COMMENT end of the included syntax file inc.sps."
    expInc2 <- function(crrCmd, ...) expInc(c(crrCmd, "DESCRIPTIVES VARIABLES=z."), ...)
    expRes <- c(cmtBgn, "COMPUTE z = x + y.", "EXECUTE.", cmtEnd, "DESCRIPTIVES VARIABLES=z.")
    # commands without INCLUDE / INSERT are not changed
    expect_identical(expInc("DESCRIPTIVES VARIABLES=z."), "DESCRIPTIVES VARIABLES=z.")
    # INCLUDE and INSERT (with subcommands, case-insensitive, with and without FILE=, and both kinds of quotes)
    expect_identical(expInc2(sprintf("INCLUDE FILE='%s'.", fleInc)), expRes)
    expect_identical(expInc2(sprintf("INCLUDE '%s'.", fleInc)), expRes)
    expect_identical(expInc2(sprintf("INSERT FILE=\"%s\" SYNTAX=INTERACTIVE ERROR=CONTINUE CD=YES.", fleInc)), expRes)
    expect_identical(expInc2(sprintf("insert file = '%s'.", fleInc)), expRes)
    # the file is looked for in the directory of the syntax file (also when the syntax was written on another computer)
    expect_identical(expInc2("INCLUDE FILE='inc.sps'.", fleDir), expRes)
    expect_identical(expInc2("INCLUDE FILE='C:\\Some\\other\\place\\inc.sps'.", fleDir), expRes)
    # in the current working directory
    oldWD <- setwd(fleDir)
    on.exit(setwd(oldWD), add = TRUE)
    expect_identical(expInc2("INCLUDE FILE='inc.sps'."), expRes)
    setwd(oldWD)
    # nested INCLUDE (relative to the directory of the including file)
    writeLines(c("INCLUDE FILE='inc.sps'.", "COMPUTE w = z * 2."), file.path(fleDir, "outer.sps"))
    expect_identical(expInc2("INCLUDE FILE='outer.sps'.", fleDir),
                     c("COMMENT begin of the included syntax file outer.sps.", cmtBgn, "COMPUTE z = x + y.", "EXECUTE.",
                       cmtEnd, "COMPUTE w = z * 2.", "COMMENT end of the included syntax file outer.sps.",
                       "DESCRIPTIVES VARIABLES=z."))
    # not found, a file handle, and circular references: warnings, the command is retained
    expect_warning(expRes <- expInc2("INCLUDE FILE='nonexistent.sps'.", fleDir), "was not found")
    expect_identical(expRes, c("INCLUDE FILE='nonexistent.sps'.", "DESCRIPTIVES VARIABLES=z."))
    expect_warning(expRes <- expInc2("INCLUDE FILE=myhandle."), "could not be extracted")
    expect_identical(expRes, c("INCLUDE FILE=myhandle.", "DESCRIPTIVES VARIABLES=z."))
    writeLines("INCLUDE FILE='self.sps'.", file.path(fleDir, "self.sps"))
    expect_warning(expRes <- expInc2("INCLUDE FILE='self.sps'.", fleDir), "includes itself")
    expect_identical(expRes[1:3], c("COMMENT begin of the included syntax file self.sps.", "INCLUDE FILE='self.sps'.",
                                    "COMMENT end of the included syntax file self.sps."))
    # an included file that can't be parsed
    writeLines("xyz abc.", file.path(fleDir, "wrong.sps"))
    expect_error(expInc2("INCLUDE FILE='wrong.sps'.", fleDir), "could not be read")
})

test_that("spss_to_omv expands INCLUDE (and the commands remain as comments if they are not expanded)", {
    skip_if_not_installed("jmv")
    fleDir <- tempfile("inc")
    dir.create(fleDir)
    on.exit(unlink(fleDir, recursive = TRUE), add = TRUE)
    dtaFrm <- data.frame(Group = rep(1:2, each = 5), x = c(3, 5, 4, 6, 7, 8, 9, 7, 6, 10),
                         y = c(1, 3, 2, 5, 4, 6, 7, 5, 4, 8))
    fleDta <- gsub("\\", "/", file.path(fleDir, "data.rds"), fixed = TRUE)
    saveRDS(dtaFrm, fleDta)
    writeLines(c("COMPUTE z = x + y.", "EXECUTE."), file.path(fleDir, "inc.sps"))
    writeLines(c("INCLUDE FILE='inc.sps'.", "DESCRIPTIVES VARIABLES=z."), file.path(fleDir, "main.sps"))
    # a syntax file (the data file is given as attribute of crrSPS)
    crrJMV <- spss_to_omv(crrSPS = structure(c(sprintf("INCLUDE FILE='%s'.", file.path(fleDir, "inc.sps")),
                                               "DESCRIPTIVES VARIABLES=z."), datafile = fleDta))[[1]]
    expect_identical(as.numeric(attr(crrJMV, "dataset")$z), dtaFrm$x + dtaFrm$y)
    expect_true(any(grepl("^# SPSS: COMPUTE z = x \\+ y\\.", crrJMV)))
    expect_true(any(grepl("^jmv::descriptives\\(data = data, vars = z", crrJMV)))
    # INCLUDE is expanded in spss_to_omv, in sps2jmv the command is only noted as comment
    crrJMV <- sps2jmv("INCLUDE FILE='inc.sps'.", dtaFrm)
    expect_identical(crrJMV, structure("# SPSS: INCLUDE FILE='inc.sps'.", dataset = dtaFrm))
})

test_that("aggMde and aggPrs analyse AGGREGATE", {
    dtaFrm <- data.frame(Group = rep(1:2, each = 3), x = c(1, 2, 3, 4, 5, 9), y = c(2, 4, 6, 8, 10, 12))
    expect_identical(aggMde("AGGREGATE /BREAK=Group /m = MEAN(x)."), "REPLACE")
    expect_identical(aggMde("AGGREGATE /OUTFILE=* MODE=ADDVARIABLES /BREAK=Group /m = MEAN(x)."), "ADDVARIABLES")
    expect_identical(aggMde("AGGREGATE /OUTFILE='a.sav' /BREAK=Group /m = MEAN(x)."), "FILE")
    aggPrm <- aggPrs("AGGREGATE /BREAK=Group(D) /mx 'Mean of x' my = MEAN(x, y) /n = N.", names(dtaFrm))
    expect_identical(aggPrm$brk, "Group")
    expect_identical(aggPrm$dsc, TRUE)
    expect_identical(aggPrm$def$tgt, c("mx", "my", "n"))
    expect_identical(aggPrm$def$src, c("x", "y", "jmvCse"))
    expect_identical(aggPrm$def$sfx, c("Mn", "Mn", "N"))
    expect_identical(aggPrm$def$lbl, c("Mean of x", "", ""))
    expect_warning(expect_warning(aggPrs("AGGREGATE /BREAK=Group /p = PGT(x, 2).", names(dtaFrm)),
                   "none of the aggregations"), "not converted")
    expect_warning(expect_warning(aggPrs("AGGREGATE /BREAK=Group /a b = MEAN(x).", names(dtaFrm)),
                   "differs from"), "none of the aggregations can be converted")
})

test_that("aggSPS aggregates using aggregate_omv and arrange_cols_omv", {
    dtaFrm <- data.frame(Group = rep(1:2, each = 3), x = c(1, 2, 3, 4, 5, 9), y = c(2, 4, 6, 8, 10, 12))
    aggRes <- aggSPS(dtaFrm, "AGGREGATE /OUTFILE=* /BREAK=Group /mx 'Mean of x' = MEAN(x) /md = MEDIAN(y) /n = N.")
    expect_identical(names(aggRes$dta), c("Group", "mx", "md", "n"))
    expect_identical(as.numeric(aggRes$dta$Group), c(1, 2))
    expect_equal(as.numeric(aggRes$dta$mx), c(2, 6))
    expect_equal(as.numeric(aggRes$dta$md), c(4, 10))
    expect_equal(as.numeric(aggRes$dta$n), c(3, 3))
    expect_identical(attr(aggRes$dta$mx, "jmv-desc"), "Mean of x")
    # descending break variable
    aggRes <- aggSPS(dtaFrm, "AGGREGATE /BREAK=Group(D) /s = SUM(x).")
    expect_equal(as.numeric(aggRes$dta$s), c(18, 6))
    # without BREAK: all cases
    aggRes <- aggSPS(dtaFrm, "AGGREGATE /mx = MAX(y) /sm = SD(x).")
    expect_identical(names(aggRes$dta), c("mx", "sm"))
    expect_equal(nrow(aggRes$dta), 1)
    expect_equal(as.numeric(aggRes$dta$mx), 12)
    # MODE=ADDVARIABLES: the values are repeated for each case
    aggRes <- aggSPS(dtaFrm, "AGGREGATE /OUTFILE=* MODE=ADDVARIABLES /BREAK=Group /mx = MEAN(x).")
    expect_identical(names(aggRes$dta), c("Group", "x", "y", "mx"))
    expect_equal(as.numeric(aggRes$dta$mx), rep(c(2, 6), each = 3))
    # not converted
    expect_warning(res <- aggSPS(dtaFrm, "AGGREGATE /OUTFILE='a.sav' /BREAK=Group /mx = MEAN(x)."), "not converted")
    expect_null(res)
})

test_that("splAgg splits the commands at AGGREGATE (MODE=REPLACE)", {
    segLst <- splAgg(c("COMPUTE z = x.", "AGGREGATE /BREAK=g /m = MEAN(x).", "DESCRIPTIVES VARIABLES=m.",
                       "AGGREGATE /OUTFILE=* MODE=ADDVARIABLES /BREAK=g /n = N."))
    expect_length(segLst, 2)
    expect_null(segLst[[1]]$cmd)
    expect_identical(segLst[[1]]$stm, "COMPUTE z = x.")
    expect_identical(segLst[[2]]$cmd, "AGGREGATE /BREAK=g /m = MEAN(x).")
    expect_length(segLst[[2]]$stm, 2)
})

test_that("sps2jmv adds variables with AGGREGATE (MODE=ADDVARIABLES) and warns for MODE=REPLACE", {
    dtaFrm <- data.frame(Group = rep(1:2, each = 3), x = c(1, 2, 3, 4, 5, 9))
    crrJMV <- sps2jmv("AGGREGATE /OUTFILE=* MODE=ADDVARIABLES /BREAK=Group /mx = MEAN(x).", dtaFrm)
    expect_equal(as.numeric(attr(crrJMV, "dataset")$mx), rep(c(2, 6), each = 3))
    expect_true(any(grepl("^# SPSS: AGGREGATE", crrJMV)))
    expect_warning(crrJMV <- sps2jmv("AGGREGATE /BREAK=Group /mx = MEAN(x).", dtaFrm), "only converted by spss_to_omv")
    expect_identical(attr(crrJMV, "dataset"), dtaFrm)
})

test_that("spss_to_omv returns an additional entry for AGGREGATE (MODE=REPLACE)", {
    skip_if_not_installed("jmv")
    fleDir <- tempfile("agg")
    dir.create(fleDir)
    on.exit(unlink(fleDir, recursive = TRUE), add = TRUE)
    dtaFrm <- data.frame(Group = rep(1:2, each = 3), x = c(1, 2, 3, 4, 5, 9))
    fleDta <- gsub("\\", "/", file.path(fleDir, "data.rds"), fixed = TRUE)
    saveRDS(dtaFrm, fleDta)
    crrJMV <- spss_to_omv(crrSPS = structure(c("DESCRIPTIVES VARIABLES=x.",
                                               "AGGREGATE /OUTFILE=* /BREAK=Group /mx = MEAN(x).",
                                               "DESCRIPTIVES VARIABLES=mx."), datafile = fleDta))
    expect_identical(names(crrJMV), c("data.rds", "data.rds_aggregated"))
    expect_identical(names(attr(crrJMV[[2]], "dataset")), c("Group", "mx"))
    expect_true(any(grepl("^# SPSS: AGGREGATE", crrJMV[[2]])))
    expect_true(any(grepl("^jmv::descriptives\\(data = data, vars = mx", crrJMV[[2]])))
})

test_that("selCol selects variables and keeps the attributes of the data set and the columns", {
    dtaFrm <- data.frame(a = 1:3, b = c(2, 4, 6), c = c("u", "v", "w"))
    attr(dtaFrm$b, "jmv-desc") <- "Variable b"
    attr(dtaFrm, "myAttribute") <- "test"
    dtaRes <- selCol(dtaFrm, c("c", "b"))
    expect_identical(names(dtaRes), c("c", "b"))
    expect_identical(attr(dtaRes$b, "jmv-desc"), "Variable b")
    expect_identical(attr(dtaRes, "myAttribute"), "test")
    # only one column remains (stays a data frame)
    dtaRes <- selCol(dtaFrm, "b")
    expect_s3_class(dtaRes, "data.frame")
    expect_identical(attr(dtaRes$b, "jmv-desc"), "Variable b")
    expect_identical(attr(dtaRes, "myAttribute"), "test")
    # variables that do not exist are ignored
    expect_identical(names(selCol(dtaFrm, c("a", "z"))), "a")
    # selRow
    dtaRes <- selRow(dtaFrm, c(TRUE, FALSE, TRUE))
    expect_identical(dtaRes$a, c(1L, 3L))
    expect_identical(attr(dtaRes$b, "jmv-desc"), "Variable b")
})

test_that("lblVrs, lvlVrs, and lvlCol convert VARIABLE LABELS and VARIABLE LEVEL", {
    dtaFrm <- data.frame(x = c(1, 2, 3, 4), y = c(1L, 2L, 1L, 2L), z = c("1", "2", "3", "4"))
    dtaRes <- lblVrs(dtaFrm, "VARIABLE LABELS x 'Label of x' /y \"Label of y\".")
    expect_identical(attr(dtaRes$x, "jmv-desc"), "Label of x")
    expect_identical(attr(dtaRes$y, "jmv-desc"), "Label of y")
    expect_null(attr(dtaRes$z, "jmv-desc"))
    expect_warning(dtaRes <- lblVrs(dtaFrm, "VARIABLE LABELS x 'Label of x' nonexistent 'Label'."), "not contained")
    expect_identical(attr(dtaRes$x, "jmv-desc"), "Label of x")
    # the measurement level changes the type of the column (SCALE - numeric, NOMINAL - factor, ORDINAL - ordered)
    dtaRes <- lvlVrs(dtaFrm, "VARIABLE LEVEL x y (NOMINAL) / z (SCALE).")
    expect_s3_class(dtaRes$x, "factor")
    expect_false(is.ordered(dtaRes$x))
    expect_s3_class(dtaRes$y, "factor")
    expect_identical(dtaRes$z, c(1, 2, 3, 4))
    # numbers in a character column are sorted numerically
    dtaRes <- lvlVrs(data.frame(a = c("1", "10", "2")), "VARIABLE LEVEL a (ORDINAL).")
    expect_identical(levels(dtaRes$a), c("1", "2", "10"))
    dtaRes <- lvlVrs(dtaFrm, "VARIABLE LEVEL y (ORDINAL).")
    expect_true(is.ordered(dtaRes$y))
    # ... and back; the attributes (labels) are retained
    attr(dtaRes$y, "jmv-desc") <- "Label of y"
    dtaRes <- lvlVrs(dtaRes, "VARIABLE LEVEL y (NOMINAL).")
    expect_false(is.ordered(dtaRes$y))
    expect_identical(attr(dtaRes$y, "jmv-desc"), "Label of y")
    dtaRes <- lvlVrs(dtaRes, "VARIABLE LEVEL y (SCALE).")
    expect_identical(as.numeric(dtaRes$y), c(1, 2, 1, 2))
    expect_identical(attr(dtaRes$y, "jmv-desc"), "Label of y")
    # factors with codes
    crrCol <- factor(c("f", "m", "f"), levels = c("f", "m"))
    attr(crrCol, "values") <- c(1L, 2L)
    expect_identical(as.numeric(lvlCol(crrCol, "SCALE")), c(1, 2, 1))
    expect_null(attr(lvlCol(crrCol, "SCALE"), "values"))
    # character columns that are not numeric can't be SCALE
    expect_null(lvlCol(c("a", "b"), "SCALE"))
    expect_warning(lvlVrs(data.frame(a = c("a", "b")), "VARIABLE LEVEL a (SCALE)."), "non-numeric")
})

test_that("RENAME VARIABLES: rnmPrs, rnmFrm, rplTkn, mapRnm, mapNme", {
    expect_identical(rnmPrs("RENAME VARIABLES (x = xx) (y z = yy zz).", "", c("x", "y", "z")),
                     list(old = c("x", "y", "z"), new = c("xx", "yy", "zz")))
    expect_warning(expect_null(rnmPrs("RENAME VARIABLES (x y = xx).", "", c("x", "y"))), "can't be converted")
    expect_warning(expect_null(rnmPrs("RENAME VARIABLES (x = y).", "", c("x", "y"))), "not unique")
    dtaFrm <- data.frame(x = 1:2, y = 3:4)
    attr(dtaFrm$x, "jmv-desc") <- "Label of x"
    attr(dtaFrm$y, "formula") <- "x + 1"
    dtaRes <- rnmFrm(dtaFrm, "x", "xx")
    expect_identical(names(dtaRes), c("xx", "y"))
    expect_identical(attr(dtaRes$xx, "jmv-desc"), "Label of x")
    expect_identical(attr(dtaRes$y, "formula"), "xx + 1")
    expect_identical(rplTkn("DESCRIPTIVES VARIABLES=x y_x.", "x", "xx"), "DESCRIPTIVES VARIABLES=xx y_x.")
    expect_identical(rplTkn("T-TEST GROUPS=g(1 2) /VARIABLES=x 'x'.", c("x", "g"), c("a", "b")),
                     "T-TEST GROUPS=b(1 2) /VARIABLES=a 'x'.")
    # swapping the names
    expect_identical(rplTkn("a b", c("a", "b"), c("b", "a")), "b a")
    rnmLst <- list(list(idx = 5, old = "x", new = "xx"), list(idx = 8, old = "xx", new = "xxx"))
    expect_identical(mapRnm("FREQUENCIES VARIABLES=x.", rnmLst, 3), "FREQUENCIES VARIABLES=xxx.")
    expect_identical(mapRnm("FREQUENCIES VARIABLES=xx.", rnmLst, 6), "FREQUENCIES VARIABLES=xxx.")
    expect_identical(mapRnm("FREQUENCIES VARIABLES=xxx.", rnmLst, 9), "FREQUENCIES VARIABLES=xxx.")
    expect_identical(mapNme(c("x", "y"), rnmLst, 3), c("xxx", "y"))
})

test_that("srvVrs sorts the variables (SORT VARIABLES)", {
    dtaFrm <- data.frame(b = 1:2, A = 3:4, c = 5:6)
    attr(dtaFrm$A, "jmv-desc") <- "Zzz"
    attr(dtaFrm$b, "jmv-desc") <- "Aaa"
    expect_identical(names(srvVrs(dtaFrm, "SORT VARIABLES BY NAME.")), c("A", "b", "c"))
    expect_identical(names(srvVrs(dtaFrm, "SORT VARIABLES BY NAME (D).")), c("c", "b", "A"))
    dtaRes <- srvVrs(dtaFrm, "SORT VARIABLES BY LABEL.")
    expect_identical(names(dtaRes), c("c", "b", "A"))
    expect_identical(attr(dtaRes$A, "jmv-desc"), "Zzz")
    expect_warning(expect_null(srvVrs(dtaFrm, "SORT VARIABLES BY TYPE.")), "only NAME, LABEL, and MEASURE")
})

test_that("sps2jmv: modifications of variables are carried out before the analyses", {
    skip_if_not_installed("jmv")
    dtaFrm <- data.frame(x = c(3, 5, 4, 6), y = c(1, 2, 3, 4), z = c(9, 8, 7, 6))
    # an analysis before RENAME VARIABLES uses the new name (the data modifications are carried out first)
    crrJMV <- sps2jmv(c("DESCRIPTIVES VARIABLES=x.", "RENAME VARIABLES (x = xx).", "DESCRIPTIVES VARIABLES=xx."),
                      dtaFrm)
    dscJMV <- grep("^jmv::descriptives", crrJMV, value = TRUE)
    expect_match(dscJMV[1], "vars = xx[,)]")
    expect_match(dscJMV[2], "vars = xx[,)]")
    expect_identical(names(attr(crrJMV, "dataset")), c("xx", "y", "z"))
    # VARIABLE LABELS, VARIABLE LEVEL, SORT VARIABLES
    crrJMV <- sps2jmv(c("VARIABLE LABELS x 'Label of x'.", "VARIABLE LEVEL y (NOMINAL).", "SORT VARIABLES BY NAME (D).",
                        "DESCRIPTIVES VARIABLES=x."), dtaFrm)
    dtaRes <- attr(crrJMV, "dataset")
    expect_identical(names(dtaRes), c("z", "y", "x"))
    expect_identical(attr(dtaRes$x, "jmv-desc"), "Label of x")
    expect_s3_class(dtaRes$y, "factor")
    # DELETE VARIABLES keeps the attributes (also if one variable remains)
    dtaFrm2 <- dtaFrm
    attr(dtaFrm2$x, "jmv-desc") <- "Label of x"
    crrJMV <- sps2jmv(c("DELETE VARIABLES y z.", "DESCRIPTIVES VARIABLES=x."), dtaFrm2)
    dtaRes <- attr(crrJMV, "dataset")
    expect_s3_class(dtaRes, "data.frame")
    expect_identical(names(dtaRes), "x")
    expect_identical(attr(dtaRes$x, "jmv-desc"), "Label of x")
})

test_that("USE n THRU m is converted like N OF CASES", {
    skip_if_not_installed("jmv")
    dtaFrm <- data.frame(x = c(3, 5, 4, 6, 7, 8, 9, 7, 6, 10), y = 1:10)
    crrJMV <- sps2jmv(c("USE 3 THRU 8.", "DESCRIPTIVES VARIABLES=x.", "USE ALL.", "DESCRIPTIVES VARIABLES=x.",
                        "USE FIRST THRU 4.", "DESCRIPTIVES VARIABLES=x.", "USE 9 THRU LAST.",
                        "DESCRIPTIVES VARIABLES=x."), dtaFrm)
    dtaRes <- attr(crrJMV, "dataset")
    expect_identical(as.numeric(dtaRes$x_S1), c(NA, NA, 4, 6, 7, 8, 9, 7, NA, NA))
    expect_match(attr(dtaRes$x_S1, "formula"), "^FILTER\\(x, ROW\\(\\) >= 3 and ROW\\(\\) <= 8\\)")
    expect_match(attr(dtaRes$x_S2, "formula"), "^FILTER\\(x, ROW\\(\\) <= 4\\)")
    expect_match(attr(dtaRes$x_S3, "formula"), "^FILTER\\(x, MATCH\\(ROW\\(\\), 9, 10\\)\\)")
    dscJMV <- grep("^jmv::descriptives", crrJMV, value = TRUE)
    expect_match(dscJMV[1], "vars = x_S1[,)]")
    expect_match(dscJMV[2], "vars = x[,)]")
    expect_match(dscJMV[3], "vars = x_S2[,)]")
    expect_match(dscJMV[4], "vars = x_S3[,)]")
    # USE replaces a filter
    crrJMV <- sps2jmv(c("COMPUTE flt = (x > 4).", "FILTER BY flt.", "USE 1 THRU 5.", "DESCRIPTIVES VARIABLES=x."),
                      dtaFrm)
    expect_match(grep("^jmv::descriptives", crrJMV, value = TRUE), "vars = x_S1[,)]")
    # useCmd
    expect_identical(useCmd("USE 2 THRU 4.", 1:10, 1:10)$ids, 2:4)
    expect_identical(useCmd("USE 2 THRU 40.", 1:10, 1:10)$ids, 2:10)
    expect_identical(useCmd("USE FIRST THRU 2 /PERMANENT.", 1:10, 1:10)$ids, 1:2)
    expect_identical(useCmd("USE 2 THRU LAST.", 10:1, c(10, 9, 5, 2))$ids, c(9L, 5L, 2L))
    expect_null(useCmd("USE 5 THRU 2.", 1:10, 1:10))
    expect_null(useCmd("USE 1991 THRU 1992.", 1:10, 1:10, tmsSrs = TRUE))
    expect_warning(sps2jmv(c("USE x THRU y.", "DESCRIPTIVES VARIABLES=x."), dtaFrm), "could not be converted")
})

test_that("getSel selects and renames variables of GET FILE", {
    dtaFrm <- data.frame(id = 1:2, x = 3:4, y = 5:6)
    attr(dtaFrm$x, "jmv-desc") <- "Label of x"
    expect_identical(getSel(dtaFrm, NA_character_)$dta, dtaFrm)
    expect_identical(getSel(dtaFrm, "GET FILE='a.sav'.")$cmt, character(0))
    getRes <- getSel(dtaFrm, "GET FILE='a.sav' /KEEP=x id /RENAME=(x = xx).")
    expect_identical(names(getRes$dta), c("xx", "id"))
    expect_identical(attr(getRes$dta$xx, "jmv-desc"), "Label of x")
    expect_identical(names(getSel(dtaFrm, "GET FILE='a.sav' /DROP=x.")$dta), c("id", "y"))
})

test_that("c2vSPS (CASESTOVARS) and v2cSPS (VARSTOCASES) use long2wide_omv and wide2long_omv", {
    dtaLng <- data.frame(id = rep(1:3, each = 2), t = rep(1:2, 3), x = 1:6, g = rep(c("a", "b", "c"), each = 2))
    c2vRes <- c2vSPS(dtaLng, "CASESTOVARS /ID=id /INDEX=t /SEPARATOR=\"_\".")
    expect_true(all(c("id", "g", "x_1", "x_2") %in% names(c2vRes$dta)))
    expect_identical(nrow(c2vRes$dta), 3L)
    expect_identical(as.numeric(c2vRes$dta$x_1), c(1, 3, 5))
    expect_identical(as.numeric(c2vRes$dta$x_2), c(2, 4, 6))
    expect_warning(expect_null(c2vSPS(dtaLng, "CASESTOVARS /ID=id.")), "ID \\(exactly one variable\\) and INDEX")
    dtaWde <- data.frame(id = 1:3, x1 = 1:3, x2 = 4:6, y1 = 7:9, y2 = 10:12, g = c("a", "b", "c"))
    v2cRes <- v2cSPS(dtaWde, "VARSTOCASES /MAKE x FROM x1 x2 /MAKE y FROM y1 y2 /INDEX=time(2) /ID=id.")
    expect_true(all(c("id", "time", "x", "y", "g") %in% names(v2cRes$dta)))
    expect_identical(nrow(v2cRes$dta), 6L)
    expect_identical(sum(as.numeric(v2cRes$dta$x)), sum(as.numeric(1:6)))
    expect_identical(sum(as.numeric(v2cRes$dta$y)), sum(as.numeric(7:12)))
    expect_warning(expect_null(v2cSPS(dtaWde, "VARSTOCASES /MAKE x FROM x1 x2 /MAKE y FROM y1.")), "not converted")
})

test_that("mtcSPS (MATCH FILES) merges files using merge_cols_omv", {
    fleDir <- tempfile("mtc")
    dir.create(fleDir)
    on.exit(unlink(fleDir, recursive = TRUE), add = TRUE)
    dtaFr1 <- data.frame(id = 1:4, x = c(5, 6, 7, 8))
    dtaFr2 <- data.frame(id = c(2L, 3L, 5L), y = c(20, 30, 50), x = c(0, 0, 0))
    fleDt2 <- gsub("\\", "/", file.path(fleDir, "second.rds"), fixed = TRUE)
    saveRDS(dtaFr2, fleDt2)
    mtcRes <- mtcSPS(dtaFr1, sprintf("MATCH FILES /FILE=* /FILE='%s' /IN=inSecond /BY id.", fleDt2))
    expect_identical(names(mtcRes$dta), c("id", "x", "y", "inSecond"))
    expect_identical(as.numeric(mtcRes$dta$id), 1:5 + 0)
    # variables that are in several files are taken from the first file
    expect_identical(as.numeric(mtcRes$dta$x[1:4]), c(5, 6, 7, 8))
    expect_identical(as.numeric(mtcRes$dta$inSecond), c(0, 1, 1, 0, 1))
    # TABLE: the cases of the first file are kept
    mtcRes <- mtcSPS(dtaFr1, sprintf("MATCH FILES /FILE=* /TABLE='%s' /BY id /DROP=x.", fleDt2))
    expect_identical(names(mtcRes$dta), c("id", "y"))
    expect_identical(as.numeric(mtcRes$dta$y), c(NA, 20, 30, NA))
    # files that don't exist, missing BY-variables, ...
    expect_warning(expect_null(mtcSPS(dtaFr1, "MATCH FILES /FILE=* /FILE='not_existing.sav' /BY id.")), "not found")
    expect_warning(expect_warning(expect_null(mtcSPS(dtaFr1, sprintf("MATCH FILES /FILE=* /FILE='%s' /BY nonexistent.",
                                                                     fleDt2))), "not contained in"), "not converted")
})

test_that("spss_to_omv handles MATCH FILES, CASESTOVARS, VARSTOCASES, and KEEP in GET FILE", {
    skip_if_not_installed("jmv")
    fleDir <- tempfile("rpl")
    dir.create(fleDir)
    on.exit(unlink(fleDir, recursive = TRUE), add = TRUE)
    dtaFr1 <- data.frame(id = 1:4, x = c(5, 6, 7, 8), u = 1:4)
    dtaFr2 <- data.frame(id = c(2L, 3L, 4L), y = c(20, 30, 40))
    fleDt1 <- gsub("\\", "/", file.path(fleDir, "first.rds"), fixed = TRUE)
    fleDt2 <- gsub("\\", "/", file.path(fleDir, "second.rds"), fixed = TRUE)
    saveRDS(dtaFr1, fleDt1)
    saveRDS(dtaFr2, fleDt2)
    crrJMV <- spss_to_omv(crrSPS = c(sprintf("GET FILE='%s' /KEEP=id x.", fleDt1), "DESCRIPTIVES VARIABLES=x.",
                                     sprintf("MATCH FILES /FILE=* /FILE='%s' /BY id.", fleDt2),
                                     "DESCRIPTIVES VARIABLES=y."))
    expect_identical(names(crrJMV), c("first.rds", "first.rds_merged"))
    expect_identical(names(attr(crrJMV[[1]], "dataset")), c("id", "x"))
    expect_identical(names(attr(crrJMV[[2]], "dataset")), c("id", "x", "y"))
    expect_true(any(grepl("^# SPSS: GET FILE", crrJMV[[1]])))
    expect_true(any(grepl("^# SPSS: MATCH FILES", crrJMV[[2]])))
    expect_true(any(grepl("^# MATCH FILES \\(merge_cols_omv, outer\\)", crrJMV[[2]])))
    expect_true(any(grepl("^jmv::descriptives\\(data = data, vars = y", crrJMV[[2]])))
})

test_that("addSPS (ADD FILES) appends the cases of files using merge_rows_omv", {
    fleDir <- tempfile("add")
    dir.create(fleDir)
    on.exit(unlink(fleDir, recursive = TRUE), add = TRUE)
    dtaFr1 <- data.frame(id = c(1L, 4L), x = c(5, 8))
    dtaFr2 <- data.frame(id = c(2L, 3L), x = c(6, 7), y = c(20, 30))
    fleDt2 <- gsub("\\", "/", file.path(fleDir, "second.rds"), fixed = TRUE)
    saveRDS(dtaFr2, fleDt2)
    addRes <- addSPS(dtaFr1, sprintf("ADD FILES /FILE=* /FILE='%s' /IN=inSecond.", fleDt2))
    expect_identical(nrow(addRes$dta), 4L)
    expect_true(all(c("id", "x", "y", "inSecond") %in% names(addRes$dta)))
    expect_identical(as.numeric(addRes$dta$id), c(1, 4, 2, 3))
    expect_identical(as.numeric(addRes$dta$inSecond), c(0, 0, 1, 1))
    expect_identical(as.numeric(addRes$dta$y), c(NA, NA, 20, 30))
    # BY: the files are interleaved; DROP applies to the result
    addRes <- addSPS(dtaFr1, sprintf("ADD FILES /FILE=* /FILE='%s' /BY id /DROP=y.", fleDt2))
    expect_identical(as.numeric(addRes$dta$id), c(1, 2, 3, 4))
    expect_identical(names(addRes$dta), c("id", "x"))
    # TABLE is not allowed, missing files, missing BY-variables
    expect_warning(expect_null(addSPS(dtaFr1, sprintf("ADD FILES /FILE=* /TABLE='%s' /BY id.", fleDt2))), "TABLE")
    expect_warning(expect_null(addSPS(dtaFr1, "ADD FILES /FILE=* /FILE='not_existing.sav'.")), "not found")
    expect_warning(expect_warning(expect_null(addSPS(dtaFr1, sprintf("ADD FILES /FILE=* /FILE='%s' /BY nonexistent.",
                                                                     fleDt2))), "not contained in"), "not converted")
    expect_identical(rplWrd("ADD FILES /FILE=*."), "added")
})

# ======================================================================================================================
# Tests that cover the remaining code of spss_to_omv.R (syntax cleaning, .spv-files, analyses, helper functions)
# ======================================================================================================================

# runs sps2jmv and collects the warnings (instead of issuing them); returns the lines, the warnings, and the data set
runSPS <- function(crrSPS = character(0), dtaFrm = NULL, ...) {
    wrnLst <- character(0)
    crrJMV <- withCallingHandlers(sps2jmv(crrSPS, dtaFrm, ...), warning = function(w) {
        wrnLst <<- c(wrnLst, conditionMessage(w))
        invokeRestart("muffleWarning")
    })

    list(res = as.vector(crrJMV), wrn = wrnLst, dta = attr(crrJMV, "dataset"))
}

test_that("the cleaning of SPSS-syntax handles special cases", {
    expect_identical(clnSPS("* only a comment."), character(0))
    expect_identical(rmvCmt(c("* a comment", "", "COMPUTE a = 1.")), c("", "COMPUTE a = 1."))
    expect_identical(rmvCmt(c("* a comment", ">Error # 1", "EXECUTE.")), c(">Error # 1", "EXECUTE."))
    # commands that are not ended with a "." (an empty line, the next command, or the end ends them)
    expect_identical(joinCmd(c("COMPUTE a = 1", "", "EXECUTE.")), c("COMPUTE a = 1.", "", "EXECUTE."))
    expect_identical(joinCmd(c("COMPUTE a = 1", "EXECUTE.")), c("COMPUTE a = 1.", "EXECUTE."))
    expect_identical(joinCmd("COMPUTE a = 1"), "COMPUTE a = 1.")
    # a "." that is not followed by a command does not split the line
    expect_identical(splCmd("COMPUTE a = 1. + 2."), "COMPUTE a = 1. + 2.")
    expect_identical(mtcCmd("FREQ."), "FREQUENCIES.")
    expect_null(mtcCmd("SORT x."))
    expect_identical(vldSPS("COMPUTE a = 1."), "COMPUTE a = 1.")
    expect_error(vldSPS(c("COMPUTE a = 1.", "garbage")), "could not be parsed")
    expect_message(expect_identical(vldSPS(c("COMPUTE a = 1.", "garbage"), rmvInv = TRUE), "COMPUTE a = 1."),
                   "Removed")
    expect_error(getSPS(file.path(tempdir(), "not_existing.sps")), "does not exist")
    fleSPS <- tempfile(fileext = ".sps")
    # files that are not stored as UTF-8 are assumed to be Latin-1
    writeBin(c(charToRaw("TITLE 'caf"), as.raw(233), charToRaw("'.\n"), charToRaw("EXECUTE.\n")), fleSPS)
    expect_identical(getSPS(fleSPS), c("TITLE 'caf\u00e9'.", "EXECUTE."))
    unlink(fleSPS)
    expect_warning(expect_identical(splDta(c("GET DATA /TYPE=TXT.", "COMPUTE a = 1."), "a.sav")$fle, "a.sav"),
                   "could not be extracted")
    expect_error(spss_to_omv(crrSPS = "* only a comment."), "does not contain any SPSS-commands")
})

test_that("hdlErr finds the commands that caused an error", {
    # the name of the command is given in the message
    txtErr <- c("COMPUTE a = 1.", "FREQUENCIES VARIABLES=a.", ">Error # 1. Command name: FREQUENCIES",
                ">This command not executed.", "EXECUTE.")
    expect_identical(hdlErr(txtErr), c("COMPUTE a = 1.", "EXECUTE."))
    # the files of a command are mentioned in the message
    txtErr <- c("MATCH FILES /FILE=* /BY id.",
                ">Error # 5. All the files in MATCH must be sorted. Execution of this command stops.", "EXECUTE.")
    expect_identical(hdlErr(txtErr), "EXECUTE.")
    # nothing is given: the last line before the message is the command
    expect_identical(hdlErr(c("EXECUTE.", "COMPUTE a = 1.", ">Error # 1. Execution of this command stops.")),
                     "EXECUTE.")
    # a command that is interrupted by the message: the remaining lines of it are removed as well
    expect_identical(hdlErr(c("FREQUENCIES VARIABLES=a", ">Error # 1. Execution of this command stops.",
                              "/STATISTICS=MEAN.", "EXECUTE.")), "EXECUTE.")
    # there is no command
    expect_error(hdlErr(">Error # 1. Execution of this command stops."), "preceding command not found")
    expect_message(expect_identical(hdlErr(">Error # 1. Execution of this command stops.", rmvInv = TRUE),
                                    character(0)), "Removed")
    expect_identical(fndErr(c("COMPUTE a = 1.", ">Error # 1. Execution of this command stops."), 2), 1L)
    expect_identical(fndErr(">Error # 1. Execution of this command stops.", 1), 0L)
})

test_that("spv2sps and spss_to_omv read the log and the name of the data file from .spv-files", {
    skip_if_not_installed("zip")
    fleDir <- tempfile("spv")
    dir.create(fleDir)
    on.exit(unlink(fleDir, recursive = TRUE), add = TRUE)
    # creates an .spv-file: the log (HTML) in outputViewer0.xml, further XML-files, and the notes (with data file names)
    mkSPV <- function(fleNme = "a.spv", txtLog = character(0), nmeSAV = character(0), typLog = "log") {
        tmpDir <- tempfile("cnt", tmpdir = fleDir)
        dir.create(tmpDir)
        mkXML <- function(crrTyp, crrTxt) {
            sprintf("<?xml version=\"1.0\"?><root><container visibility=\"visible\"><vtx:text type=\"%s\">%s%s%s",
                    crrTyp, "<![CDATA[", crrTxt, "]]></vtx:text></container></root>")
        }
        writeLines(mkXML(typLog, paste0("<html><body>", paste(txtLog, collapse = "<br>"), "</body></html>")),
                   file.path(tmpDir, "outputViewer0.xml"))
        writeLines(mkXML("title", "A title"), file.path(tmpDir, "outputViewer1.xml"))
        # without a container
        writeLines("<?xml version=\"1.0\"?><root></root>", file.path(tmpDir, "outputViewer2.xml"))
        fleCnt <- c("outputViewer0.xml", "outputViewer1.xml", "outputViewer2.xml")
        # notes: too short, without a file name, and with file names
        binLst <- c(list(as.raw(1:3), as.raw(rep(7, 10))), lapply(nmeSAV, function(x) {
            c(as.raw(c(5, 0)), charToRaw(x), as.raw(c(0, 9)))
        }))
        for (j in seq_along(binLst)) {
            fleCnt <- c(fleCnt, sprintf("%d_lightNotesData.bin", j))
            writeBin(binLst[[j]], file.path(tmpDir, fleCnt[length(fleCnt)]))
        }
        fleSPV <- file.path(fleDir, fleNme)
        zip::zipr(fleSPV, fleCnt, root = tmpDir)

        fleSPV
    }
    txtLog <- c("COMPUTE a = 1.", "FREQUENCIES VARIABLES=nope.", "&gt;Error # 1. Command name: FREQUENCIES",
                "&gt;This command not executed.", "DESCRIPTIVES VARIABLES=x.")
    fleOne <- mkSPV("one.spv", txtLog, "C:\\data\\a.sav")
    crrSPS <- spv2sps(fleOne)
    expect_identical(as.vector(crrSPS), c("COMPUTE a = 1.", "DESCRIPTIVES VARIABLES=x."))
    expect_identical(attr(crrSPS, "datafile"), "C:/data/a.sav")
    expect_match(rawToChar(rdZIP(fleOne, "outputViewer2.xml")), "<root></root>", fixed = TRUE)
    # more than one data file, no data file
    expect_warning(crrSPS <- spv2sps(mkSPV("two.spv", "COMPUTE a = 1.", c("C:\\a.sav", "D:\\b.sav"))),
                   "More than one data file")
    expect_null(attr(crrSPS, "datafile"))
    expect_warning(crrSPS <- spv2sps(mkSPV("none.spv", "COMPUTE a = 1.")), "unavailable / not stored")
    expect_null(attr(crrSPS, "datafile"))
    # unknown content, nothing in the log, and files that are not ZIP-archives
    expect_error(spv2sps(mkSPV("other.spv", "COMPUTE a = 1.", typLog = "other")), "Unrecognized content type")
    expect_error(spv2sps(mkSPV("empty.spv", "EXECUTE.", "C:\\a.sav")), "doesn't contain any log-entries")
    # a log that only contains information messages
    fleInf <- mkSPV("info.spv", c("Any changes made to the working file", "The time now is 10:10"), "C:\\a.sav")
    expect_error(spv2sps(fleInf), "doesn't contain any log-entries")
    # the name of the data file is at the begin of the notes (there is no 0-byte before it)
    tmpBin <- tempfile("bin", tmpdir = fleDir)
    dir.create(tmpBin)
    writeBin(c(charToRaw("data.sav"), as.raw(0)), file.path(tmpBin, "0_lightNotesData.bin"))
    fleBin <- file.path(fleDir, "bin.zip")
    zip::zipr(fleBin, "0_lightNotesData.bin", root = tmpBin)
    expect_identical(fndSAV(fleBin, "0_lightNotesData.bin"), "data.sav")
    fleTxt <- file.path(fleDir, "not_a_zip.spv")
    # (chkFle reads the header up to the first 0-byte)
    writeBin(c(charToRaw("not a zip"), as.raw(0)), fleTxt)
    expect_error(spv2sps(fleTxt), "not the correct file format")

    # spss_to_omv: the data file is looked for in the directory of the .spv-file
    skip_if_not_installed("haven")
    skip_if_not_installed("jmv")
    haven::write_sav(data.frame(id = 1:4, x = c(3, 5, 4, 6)), file.path(fleDir, "data.sav"))
    fleSPV <- mkSPV("data.spv", c("DESCRIPTIVES VARIABLES=x."), "C:\\elsewhere\\data.sav")
    crrJMV <- spss_to_omv(fleSPV = fleSPV)
    expect_named(crrJMV, "data.sav")
    expect_true(any(grepl("^jmv::descriptives\\(data = data, vars = x", crrJMV[[1]])))
    expect_warning(spss_to_omv(fleSPV = fleSPV, fleOut = file.path(fleDir, "out.omv")), "fleOut is not yet used")
    fleZIP <- file.path(fleDir, "data.zip")
    file.copy(fleSPV, fleZIP)
    expect_error(spss_to_omv(fleSPV = fleZIP), "unsupported file extension")
})

test_that("spss_to_omv handles several data files and commands that replace the data set", {
    skip_if_not_installed("jmv")
    fleDir <- tempfile("seg")
    dir.create(fleDir)
    on.exit(unlink(fleDir, recursive = TRUE), add = TRUE)
    fleDt1 <- gsub("\\", "/", file.path(fleDir, "first.rds"), fixed = TRUE)
    fleDt2 <- gsub("\\", "/", file.path(fleDir, "second.rds"), fixed = TRUE)
    saveRDS(data.frame(id = 1:4, x = c(5, 6, 7, 8)), fleDt1)
    saveRDS(data.frame(id = 5:6, x = c(9, 10)), fleDt2)
    crrSPS <- c(sprintf("GET FILE='%s'.", fleDt1), "DESCRIPTIVES VARIABLES=x.", sprintf("GET FILE='%s'.", fleDt2),
                "DESCRIPTIVES VARIABLES=x.")
    expect_warning(crrJMV <- spss_to_omv(crrSPS = crrSPS), "involves 2 data files")
    expect_named(crrJMV, c("first.rds", "second.rds"))
    # the first command replaces the data set (i.e., the first segment is empty), which can't be executed (the file does
    # not exist); the last command has no commands that follow it
    crrSPS <- c(sprintf("GET FILE='%s'.", fleDt1), "MATCH FILES /FILE=* /FILE='not_existing.sav' /BY id.",
                "DESCRIPTIVES VARIABLES=x.", sprintf("ADD FILES /FILE=* /FILE='%s'.", fleDt2))
    expect_warning(crrJMV <- spss_to_omv(crrSPS = crrSPS), "not found")
    expect_named(crrJMV, c("first.rds_merged", "first.rds_added_2"))
    expect_true(any(grepl("^# Not executed: the following commands use the data set as it was before.", crrJMV[[1]])))
    expect_identical(nrow(attr(crrJMV[[1]], "dataset")), 4L)
    expect_identical(nrow(attr(crrJMV[[2]], "dataset")), 6L)
})

test_that("sps2jmv converts the different types of analyses", {
    skip_if_not_installed("jmv")
    dtaAnl <- data.frame(id = 1:12, x = c(3, 5, 4, 6, 7, 8, 9, 7, 6, 10, 4, 5),
                         y = c(1, 3, 2, 5, 4, 6, 7, 5, 4, 8, 3, 2),
                         z = c(2, 1, 4, 3, 6, 5, 8, 7, 9, 10, 12, 11), s = rep(1:2, 6),
                         g = factor(rep(c("a", "b", "c"), 4)), h = factor(rep(c("u", "v"), each = 6)))
    dtaAnl$m1 <- dtaAnl$x
    dtaAnl$m2 <- dtaAnl$y
    dtaAnl$m3 <- dtaAnl$z
    dtaAnl$m4 <- dtaAnl$x + dtaAnl$y
    cmdLst <- list(
        c("DESCRIPTIVES VARIABLES=x y /STATISTICS=ALL.", "descriptives"),
        c(paste("EXAMINE VARIABLES=x BY g /PLOT=BOXPLOT HISTOGRAM NPPLOT /STATISTICS=DESCRIPTIVES",
                "/PERCENTILES(10,50,90)=EMPIRICAL."), "descriptives"),
        c(paste("FREQUENCIES VARIABLES=g /STATISTICS=MEAN MEDIAN /BARCHART /HISTOGRAM NORMAL /NTILES=4",
                "/PERCENTILES=10 90."), "descriptives"),
        c("GRAPH /HISTOGRAM(NORMAL)=x.", "descriptives"),
        c("GRAPH /SCATTERPLOT(BIVAR)=x WITH y.", "corrMatrix"),
        c("MEANS TABLES=x BY g /CELLS=COUNT MEAN SD.", "descriptives"),
        c("NPAR TESTS /K-S(NORMAL)=x.", "descriptives"),
        c("T-TEST GROUPS=s(1 2) /VARIABLES=x y /ES DISPLAY(TRUE) /CRITERIA=CI(.95).", "ttestIS"),
        c("NPAR TESTS /M-W=x BY s(1 2) /STATISTICS=DESCRIPTIVES.", "ttestIS"),
        c("T-TEST PAIRS=x WITH y (PAIRED) /CRITERIA=CI(.95).", "ttestPS"),
        c("NPAR TESTS /WILCOXON=x WITH y (PAIRED) /STATISTICS=DESCRIPTIVES.", "ttestPS"),
        c("T-TEST /TESTVAL=5 /VARIABLES=x /CRITERIA=CI(.90).", "ttestOneS"),
        c("ONEWAY x BY g /STATISTICS=DESCRIPTIVES WELCH HOMOGENEITY /PLOT=MEANS /POSTHOC=TUKEY ALPHA(.05).",
          "anovaOneW"),
        c("UNIANOVA x BY g /PRINT=WELCH DESCRIPTIVES /SAVE=ZRESID.", "anovaOneW"),
        c(paste("UNIANOVA x BY g h /METHOD=SSTYPE(3) /PRINT=HOMOGENEITY ETASQ /CONTRAST(g)=DEVIATION",
                "/PLOT=PROFILE(g*h) /POSTHOC=g h(TUKEY BONFERRONI) /DESIGN=g h g*h."), "ANOVA"),
        c("UNIANOVA x BY g WITH z /DESIGN=g z.", "ancova"),
        c(paste("GLM m1 m2 m3 m4 BY h WITH z /WSFACTOR=A 2 Polynomial B 2 Polynomial /MEASURE=rt",
                "/WSDESIGN=A B A*B /DESIGN=h z /PRINT=ETASQ /PLOT=PROFILE(A*B) /POSTHOC=h(TUKEY)."), "anovaRM"),
        c("GLM m1 m2 m3 /WSFACTOR=T 3 /WSDESIGN=T.", "anovaRM"),
        c("CORRELATIONS /VARIABLES=x y z /PRINT=TWOTAIL NOSIG /MISSING=PAIRWISE.", "corrMatrix"),
        c("NONPAR CORR /VARIABLES=x y /PRINT=BOTH ONETAIL.", "corrMatrix"),
        c(paste("REGRESSION /MISSING LISTWISE /STATISTICS COEFF OUTS R ANOVA CI(95) /DEPENDENT x",
                "/METHOD=BACKWARD z /METHOD=ENTER y g /RESIDUALS DURBIN NORMPROB(ZRESID)",
                "/SAVE COOKS ZRESID(ZRE_1)."), "linReg"),
        c("REGRESSION /DEPENDENT x /METHOD=ENTER y z /SAVE MAHAL(MAH_1).", "linReg"),
        c("CROSSTABS /TABLES=g BY h /STATISTICS=CHISQ PHI /CELLS=COUNT EXPECTED ROW /BARCHART.", "contTables")
    )
    for (crrCmd in cmdLst) {
        runRes <- runSPS(crrCmd[1], dtaAnl)
        expect_true(any(grepl(paste0("^jmv::", crrCmd[2], "\\("), runRes$res)), info = crrCmd[1])
    }
    # the comments of the converters
    runRes <- runSPS("REGRESSION /DEPENDENT x /METHOD=ENTER y z /SAVE MAHAL(MAH_1).", dtaAnl)
    expect_true(any(grepl("Mahalanobis", runRes$res)))
    runRes <- runSPS("REGRESSION /DEPENDENT x /METHOD=ENTER y z /SAVE ZRESID(ZRE_1).", dtaAnl)
    expect_true(any(grepl("normally distributed", runRes$res)))
    expect_true(any(grepl("^jmv::anovaRM\\(.*spherTests = TRUE", runSPS("GLM m1 m2 m3 /WSFACTOR=T 3.", dtaAnl)$res)))

    # the groups are defined by a cut point (which is not available in jmv)
    runRes <- runSPS("T-TEST GROUPS=s(1) /VARIABLES=x.", dtaAnl)
    expect_true(any(grepl("cut point", runRes$wrn)))
    expect_true(any(grepl("^jmv::ttestIS\\(", runRes$res)))
    # variables that do not fit to the factors, variables of pairs that don't match
    runRes <- runSPS("GLM m1 m2 m3 /WSFACTOR=T 2.", dtaAnl)
    expect_true(any(grepl("WSFACTOR", runRes$wrn)))
    expect_true(any(grepl("not (yet) converted", runRes$res, fixed = TRUE)))
    runRes <- runSPS("T-TEST PAIRS=x y z WITH y x (PAIRED).", dtaAnl)
    expect_true(any(grepl("not (yet) converted", runRes$wrn, fixed = TRUE)))
    # analyses that are not converted, but for which information is available
    runRes <- runSPS("RELIABILITY VARIABLES=x y z.", dtaAnl)
    expect_true(any(grepl("not (yet) converted", runRes$wrn, fixed = TRUE)))
    expect_true(any(grepl("jmv::reliability", runRes$res)))
    # none of the variables is available
    runRes <- runSPS("DESCRIPTIVES VARIABLES=.", dtaAnl)
    expect_true(any(grepl("none of the variables is available", runRes$wrn)))
    expect_true(any(grepl("None of the variables of this analysis", runRes$res)))
    runRes <- runSPS("DESCRIPTIVES VARIABLES=x nope.", dtaAnl, runMsV = TRUE)
    expect_true(any(grepl("one variable is missing", runRes$res)))
    runRes <- runSPS("DESCRIPTIVES VARIABLES=x nope.", dtaAnl)
    expect_true(any(grepl("not contained in the dataset", runRes$res)))
    # the selection of cases together with analyses that define groups, SPLIT FILE with a factor
    runRes <- runSPS(c("N OF CASES 8.", "T-TEST GROUPS=s(1 2) /VARIABLES=x."), dtaAnl)
    expect_true(any(grepl("^jmv::ttestIS\\(data = data, vars = x_S1_G, group = s_S1_G", runRes$res)))
    runRes <- runSPS(c("SPLIT FILE BY g.", "DESCRIPTIVES VARIABLES=x.", "SPLIT FILE OFF.", "SPLIT FILE BY nope.",
                       "DESCRIPTIVES VARIABLES=x."), dtaAnl)
    expect_true(any(grepl("# SPLIT FILE: g = a", runRes$res, fixed = TRUE)))
    expect_true(any(grepl("# SPLIT FILE: g = c", runRes$res, fixed = TRUE)))
    expect_true(any(grepl("could not be converted: the analyses below are NOT split", runRes$wrn)))
    expect_true(any(grepl("# Variable(s) not found: the analyses below are not split.", runRes$res, fixed = TRUE)))
    # a SPLIT FILE-variable with only missing values
    dtaNA <- dtaAnl
    dtaNA$na <- NA_real_
    runRes <- runSPS(c("SPLIT FILE BY na.", "DESCRIPTIVES VARIABLES=x."), dtaNA)
    expect_true(any(grepl("^jmv::descriptives\\(data = data, vars = x", runRes$res)))
})

test_that("sps2jmv issues warnings for data modifications that can't be applied", {
    dtaFrm <- data.frame(x = c(3, 5, 4, 6), y = c(1, 3, 2, 5), f = factor(c("no", "yes", "yes", "no")),
                         ch = c("a", "b", "a", "b"), stringsAsFactors = FALSE)
    expect_error(sps2jmv(c("DO IF (x > 3).", "COMPUTE z = 1."), dtaFrm), "DO IF without END IF")
    # labels: variables that don't exist (VARIABLE LABELS), the labels of the filter variable (not converted, but no
    # warning), and commands that are not converted
    runRes <- runSPS("VARIABLE LABELS nope 'A label'.", dtaFrm)
    expect_true(any(grepl("SPSS-command no. 1", runRes$wrn)))
    expect_true(any(grepl("# Not (or only partly) applied (see warnings).", runRes$res, fixed = TRUE)))
    expect_length(runSPS("VARIABLE LABELS filter_$ 'A filter'.", dtaFrm)$wrn, 0)
    runRes <- runSPS("MISSING VALUES x (99).", dtaFrm)
    expect_true(any(grepl("not converted", runRes$wrn)))
    # SORT CASES, RENAME VARIABLES, SORT VARIABLES, N OF CASES: the variables / values are not valid
    runRes <- runSPS("SORT CASES BY nope.", dtaFrm)
    expect_true(any(grepl("could not be executed", runRes$wrn)))
    expect_true(any(grepl("# Not executed: variable(s) not found in the data set.", runRes$res, fixed = TRUE)))
    runRes <- runSPS("RENAME VARIABLES (nope = a).", dtaFrm)
    expect_true(any(grepl("RENAME", runRes$wrn)))
    expect_true(any(grepl("# Not executed (see warnings).", runRes$res, fixed = TRUE)))
    runRes <- runSPS("SORT VARIABLES BY FOO.", dtaFrm)
    expect_true(any(grepl("only NAME, LABEL, and MEASURE", runRes$wrn)))
    expect_true(any(grepl("# Not executed (see warnings).", runRes$res, fixed = TRUE)))
    runRes <- runSPS("N OF CASES nope.", dtaFrm)
    expect_true(any(grepl("could not be converted", runRes$wrn)))
    # filter variables: a factor (the level with the code 0), a character variable (not possible)
    dtaFct <- dtaFrm
    attr(dtaFct$f, "values") <- c(0L, 1L)
    expect_identical(fltCnd(dtaFct, "f"), "f != \"no\"")
    expect_identical(fltCnd(dtaFrm, "ch"), NULL)
    expect_identical(fltCnd(dtaFrm, "x"), "x != 0")
    runRes <- runSPS(c("FILTER BY f.", "DESCRIPTIVES VARIABLES=x."), dtaFct)
    expect_true(any(grepl("f != \"no\"", runRes$res, fixed = TRUE)))
    runRes <- runSPS(c("FILTER BY ch.", "DESCRIPTIVES VARIABLES=x."), dtaFrm)
    expect_true(any(grepl("The filter no. 1 could not be converted", runRes$wrn)))
    expect_true(any(grepl("unsupported type: not applied", runRes$res)))
    # addSel: a condition that can't be evaluated, re-using and numbering the variables
    selCnd <- list(list(tag = "A", cnd = "x > 3"))
    addRes <- addSel(dtaFrm, "x", selCnd, "CMD")
    expect_identical(addRes$nme, "x_A")
    expect_identical(addSel(addRes$dta, "x", selCnd, "CMD")$nme, "x_A")
    expect_identical(addSel(addRes$dta, "x", list(list(tag = "A", cnd = "x > 4")), "CMD")$nme, "x_A_2")
    expect_warning(addSel(dtaFrm, "x", list(list(tag = "A", cnd = "x > 100")), "CMD"), "selects no cases")
})

test_that("the helper functions for the analyses work", {
    expect_null(fmtTrm(character(0)))
    expect_identical(grpVal(NA_character_), character(0))
    # values of groups that are codes / numbers of the levels of a factor
    fctCol <- factor(c("a", "b", "a"))
    attr(fctCol, "values") <- c(1L, 2L)
    expect_identical(fmtVlu(fctCol, c("2", "1")), c("\"b\"", "\"a\""))
    expect_warning(expect_identical(fmtVlu(factor(c("a", "b")), c("1", "2")), c("\"a\"", "\"b\"")),
                   "numbers of the factor")
    # reference levels, comments
    expect_null(getRfL(character(0), data.frame(a = 1)))
    expect_null(getRfL("nope", data.frame(a = 1)))
    expect_identical(getRfL("a", data.frame(a = factor(c("u", "v", "v")))), list(list(var = "a", ref = "v")))
    expect_match(getCmt(1, character(0), character(0)), "at least\\) one variable is missing")
    expect_match(getCmt(2, character(0), character(0))[1], "not contained in the dataset")
    expect_match(getCmt(0, "SAVE ZRESID(ZRE_1)"), "normally distributed")
    expect_match(getCmt(0, "SAVE MAHAL(MAH_1)"), "Mahalanobis")
    expect_identical(getCmt(0, character(0), c("a", "")), "# a")
    # names that were split by a line break, ALL
    expect_identical(fixVar(c("my", "Var"), "CMD", c("myVar", "b")), "myVar")
    expect_identical(fixVar("ALL", "CMD", c("a", "b")), c("a", "b"))
    expect_identical(getVar(spSub("DESCRIPTIVES VARIABLES=ALL."), data.frame(a = 1, b = 2))[[1]], c("a", "b"))
    expect_warning(expect_identical(updArg(list(a = 1), list(b = 2, a = 3)), list(a = 3)), "not a valid argument")
    # confidence intervals, post-hoc tests, missing values
    expect_identical(argCI("CRITERIA=CI(.99)", ci4ES = TRUE, ci4Std = TRUE, ci4EMM = TRUE),
                     list(ci = TRUE, ciWidth = 99, ciES = TRUE, ciWidthES = 99, ciStdEst = TRUE, ciWidthStdEst = 99,
                          ciEmm = TRUE, ciWidthEmm = 99))
    expect_identical(argCI("CINTERVAL 90")$ciWidth, 90)
    expect_identical(argPHT("POSTHOC=g(GH)", "jmv::anovaOneW"), list(phMethod = "gamesHowell"))
    expect_identical(argPHT("POSTHOC=g", "jmv::anovaOneW"), list(phMethod = "tukey"))
    expect_identical(argPHT("POSTHOC=g h(TUKEY BONFERRONI)", "jmv::ANOVA"),
                     list(postHoc = list("g", "h"), postHocCorr = list("tukey", "bonf", "holm")))
    expect_identical(argPHT("POSTHOC=g(GH)", "jmv::ANOVA")$postHocCorr, list("tukey"))
    expect_error(argPHT("POSTHOC=g(TUKEY)", "jmv::corrMatrix"), "Not implemented")
    expect_identical(cnvMsV("X", "xyz", list(a = 1), list("x")), list(arg = list(a = 1), cmt = character(0)))
    expect_identical(cnvMsV(c("DESCRIPTIVES VARIABLES=x y", "MISSING=ANALYSIS"), "dsc", list(), list(c("x", "y")))$cmt,
                     character(0))
    msvRes <- cnvMsV(c("DESCRIPTIVES VARIABLES=x", "MISSING=REPORT"), "dsc", list(), list("x"))
    expect_true(any(grepl("MISSING=REPORT", msvRes$cmt)))
    msvRes <- cnvMsV("REGRESSION", "reg", list(), list("y", "x", "z"))
    expect_identical(msvRes$cmt, character(0))
    msvRes <- cnvMsV(c("DESCRIPTIVES VARIABLES=x y", "MISSING=LISTWISE"), "dsc", list(), list(c("x", "y")))
    expect_true(any(grepl("Handling of missing values", msvRes$cmt)))
    msvRes <- cnvMsV("GRAPH", "scp", list(), list("x", NULL, "y"))
    expect_false(any(grepl("Handling of missing values", msvRes$cmt)))
})

test_that("aggPrs and aggSPS handle MISSING, missing break variables, and the attributes of break variables", {
    dtaFrm <- data.frame(Group = rep(1:2, each = 3), x = c(1, 2, 3, 4, 5, 9))
    aggPrm <- aggPrs("AGGREGATE /BREAK=Group /MISSING=COLUMNWISE /m = MEAN(x).", names(dtaFrm))
    expect_match(aggPrm$cmt, "MISSING=COLUMNWISE")
    wrnLst <- character(0)
    aggPrm <- withCallingHandlers(aggPrs("AGGREGATE /BREAK=nope /m = MEAN(x).", names(dtaFrm)), warning = function(w) {
        wrnLst <<- c(wrnLst, conditionMessage(w))
        invokeRestart("muffleWarning")
    })
    expect_null(aggPrm)
    expect_true(any(grepl("break variable\\(s\\) not found", wrnLst)))
    expect_null(suppressWarnings(aggSPS(dtaFrm, "AGGREGATE /BREAK=nope /m = MEAN(x).")))
    # the attributes of the break variables are retained, cases with missing values in them are excluded
    attr(dtaFrm$Group, "testAtt") <- "abc"
    aggRes <- aggSPS(dtaFrm, "AGGREGATE /BREAK=Group /MISSING=COLUMNWISE /m = MEAN(x).")
    expect_identical(attr(aggRes$dta$Group, "testAtt"), "abc")
    expect_true(any(grepl("MISSING=COLUMNWISE", aggRes$cmt)))
    dtaNA <- dtaFrm
    dtaNA$Group[1] <- NA
    aggRes <- aggSPS(dtaNA, "AGGREGATE /OUTFILE=* MODE=ADDVARIABLES /BREAK=Group /m = MEAN(x).")
    expect_true(any(grepl("missing value in a break variable", aggRes$cmt)))
    expect_identical(nrow(aggRes$dta), 6L)
    # MODE=ADDVARIABLES without a break variable
    aggRes <- aggSPS(dtaFrm, "AGGREGATE /OUTFILE=* MODE=ADDVARIABLES /m = MEAN(x).")
    expect_equal(as.numeric(aggRes$dta$m), rep(mean(dtaFrm$x), 6))
})

test_that("the functions for variables handle special cases", {
    dtaFrm <- data.frame(a = 1:2, b = factor(c("u", "v")), c = ordered(c("p", "q")))
    expect_identical(selCol(dtaFrm, "nope"), dtaFrm)
    expect_identical(cptMsg(function() stop("an error"), 5), list(val = 5, msg = "an error"))
    expect_identical(cptMsg(function() {
        warning("a warning")
        1
    }), list(val = 1, msg = "a warning"))
    expect_warning(expect_identical(lblVrs(dtaFrm, "VARIABLE LABELS nope 'a'."), dtaFrm), "not contained")
    expect_identical(lvlCol(c(1, 2), "SCALE"), c(1, 2))
    expect_warning(expect_null(rnmPrs("(a b)", "RENAME VARIABLES (a b).", names(dtaFrm))), "can't be converted")
    expect_identical(rplTkn("a", character(0), character(0)), "a")
    expect_identical(rplTkn(NA_character_, "a", "b"), NA_character_)
    expect_identical(mapNme("a", list(list(idx = 1, old = "a", new = "b")), 2), "a")
    expect_identical(mapNme("a", list(list(idx = 3, old = "a", new = "b")), 2), "b")
    expect_identical(names(srvVrs(dtaFrm, "SORT VARIABLES BY MEASURE.")), c("b", "c", "a"))
    expect_identical(names(srvVrs(dtaFrm, "SORT VARIABLES BY MEASURE (D).")), c("a", "c", "b"))
    expect_warning(expect_null(srvVrs(dtaFrm, "SORT VARIABLES BY FOO.")), "only NAME, LABEL, and MEASURE")
})

test_that("mtcSPS, addSPS, c2vSPS, v2cSPS, and rplSPS handle special cases", {
    fleDir <- tempfile("rpl")
    dir.create(fleDir)
    on.exit(unlink(fleDir, recursive = TRUE), add = TRUE)
    dtaFr1 <- data.frame(id = 1:4, x = c(5, 6, 7, 8))
    fleDt2 <- gsub("\\", "/", file.path(fleDir, "second.rds"), fixed = TRUE)
    fleDt3 <- gsub("\\", "/", file.path(fleDir, "third.rds"), fixed = TRUE)
    fleDt4 <- gsub("\\", "/", file.path(fleDir, "fourth.rds"), fixed = TRUE)
    saveRDS(data.frame(id = c(2L, 3L, 5L), y = c(20, 30, 50), z = c(1, 2, 3)), fleDt2)
    saveRDS(data.frame(id = 1:2, w = c(7, 8)), fleDt3)
    saveRDS(data.frame(v = c(10, 20, 30, 40)), fleDt4)
    # MATCH FILES: RENAME, DROP, KEEP of a file (before BY) and of the merged data (after BY)
    mtcRes <- mtcSPS(dtaFr1, sprintf("MATCH FILES /FILE=* /FILE='%s' /RENAME=(y = yy) /DROP=z /BY id.", fleDt2))
    expect_identical(names(mtcRes$dta), c("id", "x", "yy"))
    mtcRes <- mtcSPS(dtaFr1, sprintf("MATCH FILES /FILE=* /FILE='%s' /KEEP=id y /BY id.", fleDt2))
    expect_identical(names(mtcRes$dta), c("id", "x", "y"))
    mtcRes <- mtcSPS(dtaFr1, sprintf("MATCH FILES /FILE=* /FILE='%s' /BY id /RENAME=(y = yy) /KEEP=id yy.", fleDt2))
    expect_identical(names(mtcRes$dta), c("id", "yy"))
    # the cases are matched by their position (no BY)
    mtcRes <- mtcSPS(dtaFr1, sprintf("MATCH FILES /FILE=* /FILE='%s'.", fleDt4))
    expect_identical(names(mtcRes$dta), c("id", "x", "v"))
    expect_identical(as.numeric(mtcRes$dta$v), c(10, 20, 30, 40))
    expect_true(any(grepl("matched by the position of the cases", mtcRes$cmt)))
    # FILE and TABLE are mixed
    mtcRes <- mtcSPS(dtaFr1, sprintf("MATCH FILES /FILE=* /FILE='%s' /TABLE='%s' /BY id.", fleDt2, fleDt3))
    expect_true(any(grepl("FILE and TABLE are mixed", mtcRes$cmt)))
    # not converted
    expect_warning(expect_null(mtcSPS(dtaFr1, "MATCH FILES /FILE=*.")), "at least two files")
    expect_warning(expect_null(mtcSPS(dtaFr1, sprintf("MATCH FILES /FILE=* /TABLE='%s'.", fleDt3))),
                   "TABLE requires BY")
    expect_warning(expect_null(mtcSPS(dtaFr1, "MATCH FILES /FILE=* /FILE=other /BY id.")), "not supported")
    # ADD FILES: FIRST is ignored, too few files
    expect_warning(addRes <- addSPS(dtaFr1, sprintf("ADD FILES /FILE=* /FILE='%s' /FIRST=src.", fleDt3)),
                   "FIRST is ignored")
    expect_identical(nrow(addRes$dta), 6L)
    expect_warning(expect_null(addSPS(dtaFr1, "ADD FILES /FILE=*.")), "at least two files")

    # CASESTOVARS: the default separator, DROP, GROUPBY, ignored subcommands, no varying variables
    dtaLng <- data.frame(id = rep(1:3, each = 2), t = rep(1:2, 3), x = 1:6, g = rep(c("a", "b", "c"), each = 2))
    c2vRes <- c2vSPS(dtaLng, "CASESTOVARS /ID=id /INDEX=t /DROP=g /GROUPBY=INDEX.")
    expect_true(all(c("id", "x.1", "x.2") %in% names(c2vRes$dta)))
    expect_false("g" %in% names(c2vRes$dta))
    expect_warning(c2vSPS(dtaLng, "CASESTOVARS /ID=id /INDEX=t /COUNT=n."), "COUNT is ignored")
    dtaCst <- data.frame(id = rep(1:2, each = 2), t = rep(1:2, 2), g = rep(c("a", "b"), each = 2))
    expect_warning(expect_null(c2vSPS(dtaCst, "CASESTOVARS /ID=id /INDEX=t.")), "no variables that vary")
    # VARSTOCASES: without INDEX / ID, KEEP, NULL=DROP, COUNT, several INDEX, missing MAKE, names that are used
    dtaWde <- data.frame(id = 1:3, x1 = c(1, 2, NA), x2 = c(4, 5, NA), g = c("a", "b", "c"), stringsAsFactors = FALSE)
    v2cRes <- v2cSPS(dtaWde, "VARSTOCASES /MAKE x FROM x1 x2.")
    expect_true(all(c("ID", "Index1", "x", "g") %in% names(v2cRes$dta)))
    expect_true(any(grepl("the variable ID identifies the cases", v2cRes$cmt)))
    v2cRes <- v2cSPS(dtaWde, "VARSTOCASES /MAKE x FROM x1 x2 /INDEX=time /ID=id /KEEP=id /NULL=DROP.")
    expect_false("g" %in% names(v2cRes$dta))
    expect_false(anyNA(v2cRes$dta$x))
    expect_warning(v2cSPS(dtaWde, "VARSTOCASES /MAKE x FROM x1 x2 /COUNT=n."), "COUNT is ignored")
    expect_warning(expect_null(v2cSPS(dtaWde, "VARSTOCASES /MAKE x FROM x1 x2 /INDEX=a b.")), "several INDEX")
    expect_warning(expect_null(v2cSPS(dtaWde, "VARSTOCASES /INDEX=a.")), "could not be analysed")
    expect_warning(expect_null(v2cSPS(dtaWde, "VARSTOCASES /MAKE g FROM x1 x2.")), "already used")
    # rplSPS dispatches the commands
    expect_identical(nrow(rplSPS(dtaFr1, sprintf("ADD FILES /FILE=* /FILE='%s'.", fleDt3))$dta), 6L)
    expect_true(all(c("id", "x.1", "x.2") %in% names(rplSPS(dtaLng, "CASESTOVARS /ID=id /INDEX=t.")$dta)))
    expect_true("x" %in% names(rplSPS(dtaWde, "VARSTOCASES /MAKE x FROM x1 x2 /INDEX=time.")$dta))
})

test_that("the remaining special cases of spss_to_omv.R are handled", {
    dtaFrm <- data.frame(x = c(3, 5, 4, 6, 7, 8, 9, 7), y = c(1, 3, 2, 5, 4, 6, 7, 5), g = factor(rep(c("a", "b"), 4)))
    # VALUE LABELS: warnings (instead of errors) of value_labels_omv are passed on
    expect_warning(crrJMV <- sps2jmv("VALUE LABELS x 1.5 'a'.", dtaFrm), "can only label integer values")
    expect_true(any(grepl("not (or only partly) applied", crrJMV, fixed = TRUE)))
    # filter variables: a factor without the codes of the levels (the lowest level is 0)
    expect_identical(fltCnd(data.frame(f = factor(c("b", "a"))), "f"), "f != \"a\"")
    # addSel: a condition that can't be evaluated
    expect_warning(expect_null(addSel(dtaFrm, "x", list(list(tag = "A", cnd = "nope > 1")), "CMD")),
                   "could not be filtered")
    # ... which is also the case if the formula of the filter variable refers to a variable that doesn't exist
    dtaFlt <- dtaFrm
    dtaFlt$fv <- c(1, 0, 1, 0, 1, 0, 1, 0)
    attr(dtaFlt$fv, "formula") <- "nope > 1"
    skip_if_not_installed("jmv")
    runRes <- runSPS(c("FILTER BY fv.", "DESCRIPTIVES VARIABLES=x."), dtaFlt)
    expect_true(any(grepl("the selection of cases could not be applied", runRes$wrn)))
    expect_true(any(grepl("the analysis is NOT filtered", runRes$res)))
    # selection of cases and paired variables (the second variable list is filtered as well)
    runRes <- runSPS(c("N OF CASES 6.", "T-TEST PAIRS=x WITH y (PAIRED)."), dtaFrm)
    expect_true(any(grepl("^jmv::ttestPS\\(data = data, pairs = list\\(list\\(i1 = \"x_S1\", i2 = \"y_S1\"\\)",
                          runRes$res)))
    # RANDOM (not converted), commands that aren't known
    runRes <- runSPS("UNIANOVA x BY g /RANDOM=g /DESIGN=g.", dtaFrm)
    expect_true(any(grepl("jmv::anovaRM", runRes$res)))
    expect_true(any(grepl("RANDOM", runRes$res)))
    expect_identical(typAnl("FOO BAR")$id, "ukn")
    # converters: no group variable, no factor, a group factor in a scatterplot, CIs in CROSSTABS
    expect_null(cnvTtt(c("NPAR TESTS", "M-W=x"), list("x", NULL, NULL), "mwt", dtaFrm))
    expect_null(cnvAnv("ONEWAY x", list("x", NULL, NULL), "onw", c(1L, 0L, 0L)))
    scpRes <- cnvCor(c("GRAPH", "SCATTERPLOT(BIVAR)=x WITH y BY g"), list("x", "g", "y"), "scp", dtaFrm)
    expect_match(scpRes$cmt, "group-factor")
    crsRes <- suppressWarnings(cnvCrs(c("CROSSTABS", "TABLES=g BY h", "METHOD=CIN(95)"), list("g", "h")))
    expect_identical(crsRes$fnc, "jmv::contTables")
    expect_identical(getBlk("REGRESSION", list("x", "g", "y"), NULL), list(list("g", "y")))
    expect_identical(argCI("CINTERVAL")$ciWidth, 95)
    expect_identical(fixVar(c("my", "Var"), "CMD", c("my", "myVar")), "myVar")
})

test_that("cnvAnl requires jmv and addSPS passes on errors of merge_rows_omv (mocked)", {
    skip_if(utils::packageVersion("testthat") < "3.2.0", "local_mocked_bindings requires testthat 3.2.0")
    testthat::local_mocked_bindings(hasPkg = function(usePkg = NULL) FALSE)
    expect_error(cnvAnl("DESCRIPTIVES VARIABLES=x.", data.frame(x = 1:3)), "requires the package jmv")
})

test_that("addSPS issues a warning if merge_rows_omv fails (mocked)", {
    skip_if(utils::packageVersion("testthat") < "3.2.0", "local_mocked_bindings requires testthat 3.2.0")
    fleDt2 <- tempfile(fileext = ".rds")
    on.exit(unlink(fleDt2), add = TRUE)
    saveRDS(data.frame(id = 5:6), fleDt2)
    testthat::local_mocked_bindings(merge_rows_omv = function(...) stop("mocked error"))
    expect_warning(expect_null(addSPS(data.frame(id = 1:2), sprintf("ADD FILES /FILE=* /FILE='%s'.",
                                                                    gsub("\\", "/", fleDt2, fixed = TRUE)))),
                   "mocked error: not converted")
})

test_that("rmvDfl removes the arguments that have the default value", {
    skip_if_not_installed("jmv")
    dfl <- getArg("jmv::descriptives")
    crrArg <- dfl
    crrArg$vars <- rawTxt("x")
    crrArg$mean <- !dfl$mean
    expect_setequal(names(rmvDfl(crrArg, "jmv::descriptives")), c("vars", "mean"))
    expect_length(rmvDfl(dfl, "jmv::descriptives"), 0)
})
