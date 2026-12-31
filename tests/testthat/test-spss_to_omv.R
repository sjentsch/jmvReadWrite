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
                     list(fle = "a.sav", stm = list(c("COMPUTE a = 1.", "FREQUENCIES VARIABLES=a."))))
    stmDta <- splDta(c("GET FILE='C:\\data\\a.sav'.", "COMPUTE a = 1.", "GET FILE='b.sav'.", "EXECUTE."))
    expect_identical(stmDta$fle, c("C:/data/a.sav", "b.sav"))
    expect_identical(stmDta$stm, list("COMPUTE a = 1.", "EXECUTE."))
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
    expect_true(any(grepl("^jmv::descriptives\\(data = subset\\(data, filter__ != 0\\), vars = vars\\(x, z\\)",
                          crrJMV)))
    expect_true(any(grepl("^jmv::ttestIS\\(data = subset\\(data, Group %in% c\\(1, 2\\)\\), vars = x, group = Group",
                          crrJMV)))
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
