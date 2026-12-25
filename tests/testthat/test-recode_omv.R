test_that("recode_omv works", {
    dtaInp <- data.frame(w = rep(1, 6), x = c(1, 2, 3, 4, 5, NA), y = c(6, 5, 4, 3, 2, 1), z = c(1, 2, 3, 4, 5, 6),
                         s = c("a", "b", "c", "a", "z", NA), stringsAsFactors = FALSE)
    varAll <- names(dtaInp)

    # in place; single values and lists of values (separated by comma or space)
    expect_identical(rcdOne(dtaInp, "RECODE x (1 = 10) (2,3 = 20).")$x, c(10, 20, 20, 4, 5, NA))
    expect_identical(rcdOne(dtaInp, "RECODE x (1 = 10) (2 3 = 20).")$x, c(10, 20, 20, 4, 5, NA))
    expect_identical(rcdOne(dtaInp, "RECODE x (1 = 10) (2 3 = 20)")$x,  c(10, 20, 20, 4, 5, NA))
    expect_identical(rcdOne(dtaInp, "recode x (1 = 10).")$x, c(10, 2, 3, 4, 5, NA))
    expect_identical(rcdOne(dtaInp, "x (1 = 10).")$x,        c(10, 2, 3, 4, 5, NA))
    # ranges, LO and HI; into a new variable, the original variable is retained and values that are
    # not covered are missing
    df4Chk <- rcdOne(dtaInp, "RECODE x (LO THRU 2 = 1) (3 THRU HI = 2) INTO a.")
    expect_named(df4Chk, c(varAll, "a"))
    expect_identical(df4Chk$x, dtaInp$x)
    expect_identical(df4Chk$a, c(1, 1, 2, 2, 2, NA))
    expect_identical(rcdOne(dtaInp, "RECODE x (LOWEST THRU 2 = 1) (3 THRU HIGHEST = 2) INTO a.")$a, c(1, 1, 2, 2, 2, NA))
    expect_identical(rcdOne(dtaInp, "RECODE x (1 THRU 3 = 1) (2 THRU 5 = 2) INTO a.")$a, c(1, 1, 1, 2, 2, NA))
    expect_identical(rcdOne(dtaInp, "RECODE x (1 = 0) (ELSE = 9) INTO y.")$y, c(0, 9, 9, 9, 9, 9))
    expect_identical(rcdOne(dtaInp, "RECODE x (SYSMIS = -1) (ELSE = COPY) INTO y.")$y, c(1, 2, 3, 4, 5, -1))
    expect_identical(rcdOne(dtaInp, "RECODE x (MISSING = 0).")$x, c(1, 2, 3, 4, 5, 0))
    expect_identical(rcdOne(dtaInp, "RECODE x (5 = SYSMIS).")$x, c(1, 2, 3, 4, NA, NA))
    expect_identical(rcdOne(dtaInp, "RECODE x (1.5 THRU 3.5 = 0).")$x, c(1, 0, 0, 4, 5, NA))
    expect_identical(rcdOne(dtaInp, "RECODE x (-1 THRU 1 = 0).")$x, c(0, 2, 3, 4, 5, NA))
    # recoding into an existing variable: values that are not covered are retained
    expect_identical(rcdOne(rcdOne(dtaInp, "RECODE x (ELSE = 0) INTO a."), "RECODE x (1 = 5) INTO a.")$a, c(5, 0, 0, 0, 0, 0))

    expect_identical(rcdOne(dtaInp, "RECODE s ('a' = 'A') ('b','c' = 'B').")$s, c("A", "B", "B", "A", "z", NA))
    expect_identical(rcdOne(dtaInp, "RECODE s (\"a\" = \"A\").")$s, c("A", "b", "c", "A", "z", NA))
    # strings into numbers needs INTO
    expect_identical(rcdOne(dtaInp, "RECODE s ('a' = 1) ('b' = 2) (ELSE = 0) INTO n.")$n, c(1, 2, 0, 1, 0, 0))
    expect_identical(rcdOne(dtaInp, "RECODE x (1 THRU 2 = 'low') (ELSE = 'high') INTO t.")$t,
                     c("low", "low", "high", "high", "high", "high"))
    expect_identical(rcdOne(dtaInp, "RECODE s (ELSE = COPY) (SYSMIS = 'none') INTO t.")$t,
                     c("a", "b", "c", "a", "z", NA))
    expect_identical(rcdOne(dtaInp, "RECODE s (SYSMIS = 'none') (ELSE = COPY) INTO t.")$t,
                     c("a", "b", "c", "a", "z", "none"))
    # factors: numeric levels are treated as numbers, other levels as strings
    dtaFct <- data.frame(f = factor(c("1", "2", "3")), g = factor(c("u", "v", "u")))
    expect_identical(rcdOne(dtaFct, "RECODE f (1 = 10).")$f, c(10, 2, 3))
    expect_identical(rcdOne(dtaFct, "RECODE g ('u' = 'U').")$g, c("U", "v", "U"))

    # the same specification applied to several variables (in place or INTO)
    expect_identical(rcdOne(dtaInp, "RECODE w x y (1 = 9).")[, c("w", "x", "y")],
                     data.frame(w = rep(9, 6), x = c(9, 2, 3, 4, 5, NA), y = c(6, 5, 4, 3, 2, 9)))
    df4Chk <- rcdOne(dtaInp, "RECODE w x y (1 = 9) (ELSE = 0) INTO w2 x2 y2.")
    expect_identical(df4Chk[, c("w2", "x2", "y2")],
                     data.frame(w2 = rep(9, 6), x2 = c(9, 0, 0, 0, 0, 0), y2 = c(0, 0, 0, 0, 0, 9)))
    expect_identical(rcdOne(dtaInp, "RECODE w TO z (1 = 9).")[, -5],
                     data.frame(w = rep(9, 6), x = c(9, 2, 3, 4, 5, NA), y = c(6, 5, 4, 3, 2, 9), z = c(9, 2, 3, 4, 5, 6)))
    # several variable lists separated by "/"
    df4Chk <- rcdOne(dtaInp, "RECODE x (1 = 100) / s ('a' = 'Z').")
    expect_identical(df4Chk$x, c(100, 2, 3, 4, 5, NA))
    expect_identical(df4Chk$s, c("Z", "b", "c", "Z", "z", NA))
    # case-insensitive variable names
    expect_identical(rcdOne(dtaInp, "RECODE X (1 = 10).")$x, c(10, 2, 3, 4, 5, NA))
    # conditions: logical vector or expression, missing values count as FALSE
    expect_identical(rcdOne(dtaInp, "RECODE x (1 THRU 5 = 0)", selRow = cndSel(dtaInp, "x > 3"))$x, c(1, 2, 3, 0, 0, NA))
    expect_identical(rcdOne(dtaInp, "RECODE x (1 THRU 5 = 0)", selRow = dtaInp$x > 3)$x, c(1, 2, 3, 0, 0, NA))
    expect_identical(rcdOne(dtaInp, "RECODE x (1 THRU 5 = 0) INTO a", selRow = cndSel(dtaInp, "x > 3"))$a,
                     c(NA, NA, NA, 0, 0, NA))
    expect_identical(rcdOne(dtaInp, "RECODE x (1 THRU 5 = 0) INTO a", selRow = cndSel(dtaInp, "s = 'a'"))$a,
                     c(0, NA, NA, 0, NA, NA))

    expect_identical(scnTop("a / b (1/2) / 'c/d'", "/"), c("a", "b (1/2)", "'c/d'"))
    expect_identical(scnTop("1 = 2", "="), c("1", "2"))
    expect_identical(scnTop("'a=b' = 2", "="), c("'a=b'", "2"))
    scnRes <- rcdScn("p q (1 = 2) (ELSE = 'a)') INTO r s")
    expect_identical(scnRes$head, "p q")
    expect_identical(scnRes$grp, c("1 = 2", "ELSE = 'a)'"))
    expect_identical(scnRes$tail, "INTO r s")
    expect_error(rcdScn("p (1 = 2"), "Unbalanced")
    expect_identical(rcdVal("lo")$knd, "lo")
    expect_identical(rcdVal("'abc'")$val, "abc")
    expect_identical(rcdVal("-1.5")$val, -1.5)
    expect_error(rcdVal("abc"), "Unrecognized value")

    expect_error(rcdMtc(c(1, 2), list(typ = "foo"), FALSE, "x", "RECODE x (1 = 2)"), "Unknown type of specification: foo")
    expect_identical(rcdMtc(c(1, NA), list(typ = "els"), FALSE, "x", ""), c(TRUE, TRUE))
    expect_identical(rcdMtc(c(1, NA), list(typ = "sys"), FALSE, "x", ""), c(FALSE, TRUE))
    expect_identical(rcdMtc(c(1, NA), list(typ = "mis"), FALSE, "x", ""), c(FALSE, TRUE))
    expect_identical(rcdMtc(c(1, 2, NA), list(typ = "num", val = 2), FALSE, "x", ""), c(FALSE, TRUE, FALSE))
    expect_identical(rcdMtc(c("a", "b ", NA), list(typ = "str", val = "b"), TRUE, "s", ""), c(FALSE, TRUE, FALSE))
    expect_identical(rcdMtc(c(1, 2, 3, NA), list(typ = "rng", lo = 2, hi = Inf), FALSE, "x", ""), c(FALSE, TRUE, TRUE, FALSE))
    expect_error(rcdMtc("a", list(typ = "num", val = 1), TRUE, "s", "cmd"), "old values used for it are numbers")
    expect_error(rcdMtc(1, list(typ = "str", val = "a"), FALSE, "x", "cmd"), "old values used for it are strings")
    expect_error(rcdMtc("a", list(typ = "rng", lo = 1, hi = 2), TRUE, "s", "cmd"), "old values used for it are numbers")

    expect_error(rcdScn("x ) (1 = 2) (", "RECODE x ) (1 = 2) ("), "Unbalanced parentheses or quotation marks")
    expect_error(rcdScn("x (1 = 2))", "cmd"), "Unbalanced parentheses or quotation marks")
    expect_error(rcdScn(")", "cmd"), "Unbalanced parentheses or quotation marks")
    expect_error(rcdOne(dtaInp, "RECODE x 1 = 2) (3 = 4)"), "Unbalanced parentheses or quotation marks")
    expect_error(rcdScn("x (1 = 2))", "my command"), "my command")

    expect_error(rcdSpc(", = 1", "RECODE x (, = 1)"), "No old value in")
    expect_error(rcdSpc(",, , = 1", "cmd"), "No old value in")
    expect_error(rcdOne(dtaInp, "RECODE x (, = 1)."), "No old value in")
    expect_error(vldRcd("RECODE x (1 = 2) (, = 3).", "x"), "No old value in")
    expect_error(rcdSpc(" = 1", "cmd"), "must have the form")

    expect_error(rcdOne(dtaInp, "RECODE zz (1 = 2)."), "not contained in the data")
    expect_error(rcdOne(dtaInp, "RECODE x ('a' = 1)."), "old values used for it are strings")
    expect_error(rcdOne(dtaInp, "RECODE s (1 = 'a')."), "old values used for it are numbers")
    expect_error(rcdOne(dtaInp, "RECODE x (1 = 'a')."), "In order to change the type")
    expect_error(rcdOne(dtaInp, "RECODE x (1 = 'a') (2 = 3) INTO y."), "all be numbers or all be strings")
    expect_error(rcdOne(dtaInp, "RECODE x (1 = 2) INTO y z."), "have to match up")
    expect_error(rcdOne(dtaInp, "RECODE x (1 = 2) (3)."), "old values = new value|must have the form")
    expect_error(rcdOne(dtaInp, "RECODE x (1 = 2 3)."), "Only one new value")
    expect_error(rcdOne(dtaInp, "RECODE x (1 = LO)."), "permitted as new value")
    expect_error(rcdOne(dtaInp, "RECODE x (1 = 2) JUNK."), "Unexpected text")
    expect_error(rcdOne(dtaInp, "RECODE x."), "at least one pair")
    expect_error(recode_omv(dtaInp = dtaInp), "requires giving at least one RECODE-command")

    expect_identical(vldRcd("RECODE x (1 = 2).", varAll), character(0))
    expect_identical(vldRcd("RECODE x y (1 = 2) INTO a b.", varAll), c("a", "b"))
    expect_identical(vldRcd("RECODE x (1 = 2) INTO a / s ('a' = 'b') INTO t.", varAll), c("a", "t"))
    expect_identical(vldRcd("RECODE x TO y (LO THRU 2 = 1) (ELSE = COPY).", varAll), character(0))
    expect_error(vldRcd("RECODE zz (1 = 2).", varAll), "not contained in the data")
    expect_error(vldRcd("RECODE x (1 = 2) / zz (1 = 2).", varAll), "not contained in the data")
    expect_error(vldRcd("RECODE x TO zz (1 = 2).", varAll), "invalid")
    expect_error(vldRcd("RECODE (1 = 2).", varAll), "doesn't contain a variable")
    expect_error(vldRcd("RECODE x.", varAll), "at least one pair")
    expect_error(vldRcd("RECODE x (1 = 2", varAll), "Unbalanced")
    expect_error(vldRcd("RECODE x (1 = 'a)", varAll), "Unbalanced")
    expect_error(vldRcd("RECODE x (1 2).", varAll), "must have the form")
    expect_error(vldRcd("RECODE x (1 = ).", varAll), "must have the form")
    expect_error(vldRcd("RECODE x (1 = 2 3).", varAll), "Only one new value")
    expect_error(vldRcd("RECODE x (1 = LO).", varAll), "permitted as new value")
    expect_error(vldRcd("RECODE x (1 = ELSE).", varAll), "permitted as new value")
    expect_error(vldRcd("RECODE x (abc = 1).", varAll), "Unrecognized value")
    expect_error(vldRcd("RECODE x (LO = 1).", varAll), "can't be used as old value")
    expect_error(vldRcd("RECODE x (COPY = 1).", varAll), "can't be used as old value")
    expect_error(vldRcd("RECODE s ('a' THRU 'c' = 1).", varAll), "only possible between numbers")
    expect_error(vldRcd("RECODE x (HI THRU 5 = 1).", varAll), "only possible between numbers")
    expect_error(vldRcd("RECODE x (1 = 2) (3 THRU 4 = 5) (6 = 7 8).", varAll), "Only one new value")
    expect_identical(prsSyn(c("RECODE x (1 = 2) INTO a.", "RECODE a (2 = 3)."), "x")$typ, "SPSS")
    expect_error(prsSyn(c("RECODE a (2 = 3).", "RECODE x (1 = 2) INTO a."), "x"), "not contained in the data")

    df4Chk <- recode_omv(dtaInp = jmvReadWrite::AlbumSales,
                         crrSyn = "RECODE Image (LO THRU 4 = 1) (5 THRU 7 = 2) (ELSE = 3) INTO ImgCat.")
    expect_s3_class(df4Chk, "data.frame")
    expect_identical(dim(df4Chk), c(nrow(jmvReadWrite::AlbumSales), ncol(jmvReadWrite::AlbumSales) + 1L))
    imgVal <- jmvReadWrite::AlbumSales$Image
    expect_identical(df4Chk$ImgCat[!is.na(imgVal)], ifelse(imgVal <= 4, 1, ifelse(imgVal <= 7, 2, 3))[!is.na(imgVal)])

    nmeOut <- tempfile(fileext = ".omv")
    expect_null(recode_omv(dtaInp = jmvReadWrite::AlbumSales, fleOut = nmeOut,
                           crrSyn = "RECODE Image (LO THRU 4 = 1) (5 THRU 7 = 2) (ELSE = 3) INTO ImgCat."))
    expect_true(file.exists(nmeOut))
    expect_true(chkFle(nmeOut, isZIP = TRUE))
    df4Chk <- read_omv(nmeOut)
    expect_true("ImgCat" %in% names(df4Chk))
    expect_identical(as.numeric(df4Chk$ImgCat)[!is.na(imgVal)], as.numeric(df4Chk$ImgCat)[!is.na(imgVal)])
    unlink(nmeOut)

    expect_error(recode_omv(fleInp = tempfile(fileext = ".omv"), crrSyn = "RECODE a (2 = 3)."),
                 regexp = "Please use the argument dtaInp instead of fleInp\\.")
})
