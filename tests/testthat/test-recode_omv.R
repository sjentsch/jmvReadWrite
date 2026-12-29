test_that("recode_omv works", {
    frmLst <- function(dtaFrm) unlist(attr(dtaFrm, "transforms")[[1]]$formula)
    dtaInp <- data.frame(u = c(1.5, 2.5, NA, -1.2, 0.2, 3), v = c(1, 1, 2, 2, 1, 1), w = rep(1, 6),
                         x = c(1, 2, 3, 4, 5, NA), y = c(6, 5, 4, 3, 2, 1), z = c(1, 2, 3, 4, 5, 6),
                         s = c("a", "b", "c", "a", "z", NA),  t = c("it's", "b", "c", "a", NA, "b"),
                         stringsAsFactors = FALSE)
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
    expect_identical(rcdOne(dtaInp, "RECODE w x y (1 = 9) (ELSE = 0) INTO w2 x2 y2.")[, c("w2", "x2", "y2")],
                     data.frame(w2 = rep(9, 6), x2 = c(9, 0, 0, 0, 0, 0), y2 = c(0, 0, 0, 0, 0, 9)))
    expect_identical(rcdOne(dtaInp, "RECODE w TO z (1 = 9).")[, c("w", "x", "y", "z")],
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
    expect_error(recode_omv(dtaInp), "requires giving at least one RECODE-command")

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
    expect_identical(as.vector(df4Chk$ImgCat)[!is.na(imgVal)], as.vector(df4Chk$ImgCat)[!is.na(imgVal)])
    unlink(nmeOut)

    # ensure that recode_omv stores recodings into new variables as Transformed variables
    # ranges that follow one another: only upper bounds (the first match counts)
    df4Chk <- recode_omv(dtaInp, crrSyn = "RECODE x (LO THRU 2 = 1) (3 THRU 4 = 2) (5 = 3) INTO a.")
    expect_identical(as.vector(df4Chk$a), c(1, 1, 2, 2, 3, NA))
    expect_identical(attr(df4Chk$a, "columnType"), "Recoded")
    expect_identical(attr(df4Chk$a, "formula"), "RECODE(`x`,`x` <= 2,1,`x` <= 4,2,`x` <= 5,3,IFMISS($source, NA, 1),NA)")
    expect_identical(attr(df4Chk$a, "formulaMessage"), "")
    expect_identical(attr(df4Chk$a, "transform"), 1L)
    expect_identical(attr(df4Chk$a, "parentId"), attr(df4Chk$x, "id"))
    trfLst <- attr(df4Chk, "transforms")
    expect_length(trfLst, 1)
    expect_identical(trfLst[[1]]$name, "Transform 1")
    expect_identical(trfLst[[1]]$id, 1L)
    expect_identical(trfLst[[1]]$suffix, "")
    expect_identical(unlist(trfLst[[1]]$formula), c("<= 2", "1", "<= 4", "2", "<= 5", "3", "NA"))
    expect_identical(trfLst[[1]]$formulaMessage, as.list(rep("", 7)))
    expect_identical(trfLst[[1]]$measureType, "None")
    expect_identical(trfLst[[1]]$description, "")

    # several values that follow one another result in one condition; gaps need both bounds
    df4Chk <- recode_omv(dtaInp, crrSyn = "RECODE x (1, 2 = 7) (3 = 8) INTO a.")
    expect_identical(unlist(attr(df4Chk, "transforms")[[1]]$formula), c("<= 2", "7", "<= 3", "8", "NA"))
    df4Chk <- recode_omv(dtaInp, crrSyn = "RECODE x (1 = 7) (3 THRU 4 = 8) INTO a.")
    expect_identical(unlist(attr(df4Chk, "transforms")[[1]]$formula), c("<= 1", "7", ">= 3 and $source <= 4", "8", "NA"))

    # comma-separated values: non-adjacent values result in separate conditions with the same new value ...
    df4Chk <- recode_omv(dtaInp, crrSyn = "RECODE x (1, 3 = 7) (2 = 8) INTO a.")
    expect_identical(as.vector(df4Chk$a), c(7, 8, 7, NA, NA, NA))
    expect_identical(unlist(attr(df4Chk, "transforms")[[1]]$formula), c("<= 1", "7", "== 3", "7", "<= 2", "8", "NA"))
    # ... also if the list doesn't start where the already covered values end
    df4Chk <- recode_omv(dtaInp, crrSyn = "RECODE x (2, 3 = 7) INTO a.")
    expect_identical(as.vector(df4Chk$a), c(NA, 7, 7, NA, NA, NA))
    expect_identical(unlist(attr(df4Chk, "transforms")[[1]]$formula), c("== 2", "7", "== 3", "7", "NA"))
    # ... adjacent values that follow a range are treated like THRU
    df4Chk <- recode_omv(dtaInp, crrSyn = "RECODE x (1 THRU 2 = 5) (3, 4 = 6) INTO a.")
    expect_identical(as.vector(df4Chk$a), c(5, 5, 6, 6, NA, NA))
    expect_identical(unlist(attr(df4Chk, "transforms")[[1]]$formula), c("<= 2", "5", "<= 4", "6", "NA"))

    # with a condition
    df4Chk <- recode_omv(dtaInp, crrSyn = "RECODE x (1 = 10) (2 = 20) INTO a.", crrCnd = "v = 1")
    expect_identical(as.vector(df4Chk$a), c(10, 20, NA, NA, NA, NA))
    crrXfm <- unlist(attr(df4Chk, "transforms")[[1]]$formula)
    expect_length(crrXfm, 5)
    expect_true(all(grepl("^<= [12] and v == 1$", crrXfm[c(1, 3)])))
    # a condition that is not given as text can't be used
    df4Chk <- recode_omv(dtaInp, crrSyn = "RECODE x (1 = 10) (2 = 20) INTO a.", crrCnd = dtaInp$v == 1)
    expect_null(attr(df4Chk$a, "columnType"))
    expect_null(attr(df4Chk, "transforms"))

    # not possible (but the values are calculated): in place, missing values as old values, ELSE with a value
    expect_null(attr(recode_omv(dtaInp, crrSyn = "RECODE x (1 = 5).")$x, "columnType"))
    expect_null(attr(recode_omv(dtaInp, crrSyn = "RECODE x (SYSMIS = 0) (ELSE = COPY) INTO a.")$a, "columnType"))
    expect_null(attr(recode_omv(dtaInp, crrSyn = "RECODE x (1 = 0) (ELSE = 9) INTO a.")$a, "columnType"))
    expect_warning(df4Chk <- recode_omv(dtaInp, crrSyn = "RECODE x (1 = 0) (ELSE = 9) INTO a.", frcXfm = TRUE), "can't be expressed")
    expect_identical(as.vector(df4Chk$a), c(0, 9, 9, 9, 9, 9))

    # several variables with the same specification share the transform
    df4Chk <- recode_omv(dtaInp = data.frame(p = 1:3, q = 1:3), crrSyn = "RECODE p q (1 = 5) (2 = 6) INTO r s.")
    expect_length(attr(df4Chk, "transforms"), 1)
    expect_identical(attr(df4Chk$r, "transform"), attr(df4Chk$s, "transform"))
    expect_identical(attr(df4Chk$r, "parentId"), attr(df4Chk$p, "id"))
    expect_identical(attr(df4Chk$s, "parentId"), attr(df4Chk$q, "id"))

    # existing transforms are retained, the id counts up
    xfmReg <- xfmNew()
    dtaOld <- dtaInp
    attr(dtaOld, "transforms") <- list(list(name = "Transform 1", id = 1L, suffix = "", formula = list("MATCH($source, 'a')"),
                                            formulaMessage = list(""), measureType = "None", description = ""))
    dtaOld <- rcdOne(dtaOld, "RECODE x (1 = 5) INTO a.", NULL, NULL, xfmReg)
    dtaOld <- xfmFin(dtaOld, xfmReg)
    expect_length(attr(dtaOld, "transforms"), 2)
    expect_identical(attr(dtaOld, "transforms")[[1]]$id, 1L)
    expect_identical(attr(dtaOld, "transforms")[[2]]$id, 2L)
    expect_identical(attr(dtaOld, "transforms")[[2]]$name, "Transform 2")
    expect_identical(attr(dtaOld$a, "transform"), 2L)

    # an existing transform with the same formula is re-used (also from an earlier call), not created anew
    dtaTwo <- recode_omv(dtaInp, crrSyn = "RECODE x (1 = 5) INTO a.")
    dtaTwo <- recode_omv(dtaInp = dtaTwo, crrSyn = c("RECODE x (1 = 5) INTO b.", "RECODE x (1 = 6) INTO d."))
    expect_length(attr(dtaTwo, "transforms"), 2)
    expect_identical(attr(dtaTwo$a, "transform"), attr(dtaTwo$b, "transform"))
    expect_identical(attr(dtaTwo$d, "transform"), 2L)
    expect_identical(attr(dtaTwo, "transforms")[[2]]$name, "Transform 2")

    # long specifications: warning and a normal variable, unless it is enforced
    lngSyn <- paste0("RECODE x ", paste0("(", 1:101, " = ", 101:201, ")", collapse = " "), " INTO a.")
    dtaLng <- data.frame(x = 1:101)
    expect_warning(df4Chk <- recode_omv(dtaInp = dtaLng, crrSyn = lngSyn), "frcXfm")
    expect_identical(as.vector(df4Chk$a), as.numeric(seq(101, 201)))
    expect_null(attr(df4Chk$a, "columnType"))
    expect_null(attr(df4Chk, "transforms"))
    expect_no_warning(df4Chk <- recode_omv(dtaInp = dtaLng, crrSyn = lngSyn, frcXfm = TRUE))
    expect_identical(attr(df4Chk$a, "columnType"), "Recoded")
    expect_length(unlist(attr(df4Chk, "transforms")[[1]]$formula), 203)

    # not all values are integers: the lower bound is only dropped for ranges, single values use "=="
    df4Chk <- recode_omv(dtaInp, crrSyn = "RECODE u (LO THRU 2 = 1) (2.5 = 2) INTO a.")
    expect_identical(as.vector(df4Chk$a), c(1, 2, NA, 1, 1, NA))
    expect_identical(frmLst(df4Chk), c("<= 2", "1", "== 2.5", "2", "NA"))
    # only missing values in the original variable
    df4Chk <- recode_omv(dtaInp = data.frame(x = rep(NA_real_, 6)), crrSyn = "RECODE x (1 = 5) INTO a.")
    expect_identical(as.vector(df4Chk$a), rep(NA_real_, 6))
    expect_identical(frmLst(df4Chk), c("== 1", "5", "NA"))
    # a range up to HI that follows the covered values
    df4Chk <- recode_omv(dtaInp = dtaInp, crrSyn = "RECODE x (LO THRU 2 = 1) (3 THRU HI = 2) INTO a.")
    expect_identical(as.vector(df4Chk$a), c(1, 1, 2, 2, 2, NA))
    expect_identical(frmLst(df4Chk), c("<= 2", "1", ">= 3", "2", "NA"))
    # a range without limits can't be written as condition
    df4Chk <- recode_omv(dtaInp = dtaInp, crrSyn = "RECODE x (LO THRU HI = 1) INTO a.")
    expect_identical(as.vector(df4Chk$a), c(1, 1, 1, 1, 1, NA))
    expect_null(attr(df4Chk$a, "columnType"))

    # strings: as old values and as new values
    df4Chk <- recode_omv(dtaInp = dtaInp, crrSyn = "RECODE t ('b' = 1) ('c' = 2) INTO n.")
    expect_identical(as.vector(df4Chk$n), c(NA, 1, 2, NA, NA, 1))
    expect_identical(frmLst(df4Chk), c("== 'b'", "1", "== 'c'", "2", "NA"))
    df4Chk <- recode_omv(dtaInp = dtaInp, crrSyn = "RECODE x (1 = 'low') (2 = 'high') INTO a.")
    expect_identical(as.character(df4Chk$a), c("low", "high", NA, NA, NA, NA))
    expect_identical(frmLst(df4Chk), c("<= 1", "'low'", "<= 2", "'high'", "NA"))
    # strings with a quotation mark can't be used in a formula (but the values are recoded)
    df4Chk <- recode_omv(dtaInp = dtaInp, crrSyn = "RECODE t (\"it's\" = 1) INTO n.")
    expect_identical(as.vector(df4Chk$n), c(1, NA, NA, NA, NA, NA))
    expect_null(attr(df4Chk$n, "columnType"))
    df4Chk <- recode_omv(dtaInp = dtaInp, crrSyn = "RECODE x (1 = \"it's\") INTO t.")
    expect_identical(as.character(df4Chk$t)[1], "it's")
    expect_null(attr(df4Chk$t, "columnType"))

    # COPY as new value and as ELSE
    df4Chk <- recode_omv(dtaInp = dtaInp, crrSyn = "RECODE x (1 = COPY) (2 = 9) INTO a.")
    expect_identical(as.vector(df4Chk$a), c(1, 9, NA, NA, NA, NA))
    expect_identical(frmLst(df4Chk), c("<= 1", "$source", "<= 2", "9", "NA"))
    df4Chk <- recode_omv(dtaInp = dtaInp, crrSyn = "RECODE x (1 = 5) (ELSE = COPY) INTO a.")
    expect_identical(as.vector(df4Chk$a), c(5, 2, 3, 4, 5, NA))
    expect_identical(frmLst(df4Chk), c("<= 1", "5", "$source"))
    expect_identical(attr(df4Chk$a, "formula"), "RECODE(`x`,`x` <= 1,5,IFMISS($source, NA, 1),$source)")
    df4Chk <- recode_omv(dtaInp = dtaInp, crrSyn = "RECODE x (1 = SYSMIS) (2 = 5) INTO a.")
    expect_identical(as.vector(df4Chk$a), c(NA, 5, NA, NA, NA, NA))
    expect_identical(frmLst(df4Chk), c("<= 1", "NA", "<= 2", "5", "NA"))
    expect_identical(frmLst(recode_omv(dtaInp = dtaInp, crrSyn = "RECODE x (1 = MISSING) (2 = 5) INTO a.")), c("<= 1", "NA", "<= 2", "5", "NA"))

    # conditions: with "or" (needs parentheses), and conditions that can't be written in jamovi
    df4Chk <- recode_omv(dtaInp = dtaInp, crrSyn = "RECODE x (1 = 10) (2 = 20) INTO a.", crrCnd = "v = 1 OR  v = 2")
    expect_identical(as.vector(df4Chk$a), c(10, 20, NA, NA, NA, NA))
    expect_true(grepl(" and \\(v == 1 or v == 2\\)$", frmLst(df4Chk)[1]))
    df4Chk <- recode_omv(dtaInp = dtaInp, crrSyn = "RECODE x (1 = 5) INTO a.", crrCnd = "CDFNORM(x) > 0.5")
    expect_identical(as.vector(df4Chk$a), c(5, NA, NA, NA, NA, NA))
    expect_null(attr(df4Chk$a, "columnType"))

    # the transform evaluated like in jamovi (first condition that is fulfilled; missing values stay missing)
    prsRes <- xfmPrs(dtaInp, "x", dtaInp$x, list(list(src = "x", tgt = "a", cnd = NULL, spc = lapply(c("1 = COPY", "2 THRU 3 = 7"), rcdSpc))), TRUE)
    expect_identical(xfmEvl(prsRes, dtaInp$x), c(1, 7, 7, NA, NA, NA))

    # unique ids for the columns: duplicated ids are replaced, missing ones are added
    dtaIds <- data.frame(x = 1:2, y = 3:4)
    attr(dtaIds$x, "id") <- 1L
    attr(dtaIds$y, "id") <- 1L
    expect_identical(vapply(xfmIds(dtaIds), attr, integer(1), "id"), c(x = 1L, y = 2L))
    dtaIds <- data.frame(x = 1:2, y = 3:4)
    attr(dtaIds$x, "id") <- 5L
    expect_identical(vapply(xfmIds(dtaIds), attr, integer(1), "id"), c(x = 5L, y = 6L))

    # the Transformed variable survives writing and reading
    nmeOut <- tempfile(fileext = ".omv")
    recode_omv(dtaInp, fleOut = nmeOut, crrSyn = "RECODE x (LO THRU 2 = 1) (3 THRU 4 = 2) INTO a.")
    df4Chk <- read_omv(nmeOut)
    expect_identical(attr(df4Chk$a, "columnType"), "Recoded")
    expect_length(attr(df4Chk, "transforms"), 1)
    unlink(nmeOut)

    # sanity check: a value that breaks a succession of values (here: 77 instead of 7, as 140141 instead of 140, 141)
    srsSpc <- function(oldVal) paste0("(", oldVal, " = ", seq_along(oldVal), ")", collapse = " ")
    expect_no_error(rcdOne(dtaInp, paste0("RECODE x ", srsSpc(1:12), " INTO a.")))
    expect_error(rcdOne(dtaInp, paste0("RECODE x ", srsSpc(c(1:6, 77, 8:12)), " INTO a.")),
                 "\"77\" breaks the succession.*up to 6.*from 8")
    expect_error(rcdOne(dtaInp, paste0("RECODE x ", srsSpc(c(1:6, 7000, 8:12)), ".")), "breaks the succession")
    expect_error(rcdOne(dtaInp, paste0("RECODE x ", srsSpc(c(1:6, 3, 8:12)), ".")), "breaks the succession")
    expect_error(vldRcd(paste0("RECODE x ", srsSpc(c(1:6, 77, 8:12)), "."), varAll), "breaks the succession")
    expect_error(recode_omv(dtaInp, crrSyn = paste0("RECODE x ", srsSpc(c(1:6, 77, 8:12)), " INTO a.")), "breaks the succession")
    # a range that is typed as one value (140141 instead of 140 THRU 141)
    expect_error(rcdOne(dtaInp, "RECODE x (1 THRU 3 = 1) (4 = 2) (5, 6 = 3) (7 = 4) (8, 9 = 5) (10 THRU 11 = 6) (1213 = 7) (14, 15 = 8)."),
                 "\"1213\" breaks the succession")
    # no error: gaps that are in order, unordered values in short specifications, non-integers, strings, and LO / HI
    expect_no_error(rcdOne(dtaInp, paste0("RECODE x ", srsSpc(c(1:6, 20, 30)), " INTO a.")))
    expect_no_error(rcdOne(dtaInp, "RECODE x (5 = 1) (1 = 2) (3 = 4) (2 = 3)."))
    expect_no_error(rcdOne(dtaInp, paste0("RECODE x ", srsSpc(c(1.5, 2:7, 77, 8:12)), " INTO a.")))
    expect_no_error(rcdOne(dtaInp, "RECODE x (LO THRU 2 = 1) (3 THRU 4 = 2) (5 THRU 6 = 3) (7 THRU HI = 4) INTO a."))
    expect_no_error(rcdSrs(list(), "RECODE x"))
    # no series (less than five steps without a gap): even a value that is out of order isn't an error
    expect_no_error(rcdOne(dtaInp, paste0("RECODE x ", srsSpc(c(1, 3, 5, 7, 9, 11, 13)), " INTO a.")))
    expect_no_error(rcdOne(dtaInp, paste0("RECODE x ", srsSpc(c(1, 3, 5, 77, 9, 11, 13)), " INTO a.")))
    # a range that breaks the succession is reported as range
    expect_error(rcdOne(dtaInp, paste0("RECODE x (1 = 1) (2 = 2) (3 = 3) (4 = 4) (5 = 5) (6 = 6) (70 THRU 71 = 7) ",
                                       "(8 = 8) (9 = 9) (10 = 10) (11 = 11) (12 = 12).")),
                 "\"70 THRU 71\" breaks the succession.*up to 6.*from 8")

    expect_error(recode_omv(fleInp = tempfile(fileext = ".omv"), crrSyn = "RECODE a (2 = 3)."),
                 regexp = "Please use the argument dtaInp instead of fleInp\\.")
})
