# the functions for value labels are in value_labels_omv.R

test_that("VALUE LABELS are parsed", {
    expect_identical(unqStr(c("'abc'", "\"it\"\"s\"", "12")), c("abc", "it\"s", "12"))
    allVar <- c("id", "gender", "q1", "q2", "q3", "s")
    crrStm <- vlsPrs("VALUE LABELS gender 1 'male' 2 'female' /q1 TO q3 0 'no' 1 'yes'", allVar)
    expect_false(crrStm$add)
    expect_length(crrStm$blk, 2)
    expect_identical(crrStm$blk[[1]]$var, "gender")
    expect_identical(crrStm$blk[[1]]$vlu, c("1", "2"))
    expect_identical(crrStm$blk[[1]]$lbl, c("male", "female"))
    expect_identical(crrStm$blk[[2]]$var, c("q1", "q2", "q3"))
    crrStm <- vlsPrs("add value labels S 'a' 'Alpha' 'b' 'Beta'", allVar)
    expect_true(crrStm$add)
    expect_identical(crrStm$blk[[1]]$var, "s")
    expect_identical(crrStm$blk[[1]]$vlu, c("a", "b"))
    expect_identical(crrStm$blk[[1]]$qtd, c(TRUE, TRUE))
    expect_identical(vlsPrs("VALUE LABELS s 1 'a/b'", allVar)$blk[[1]]$lbl, "a/b")
    # invalid commands: odd number of values / labels, labels that are not quoted, no values, unknown variables,
    # other commands
    expect_error(vlsPrs("VALUE LABELS s 1 'a' 2", allVar), "followed by their labels")
    expect_error(vlsPrs("VALUE LABELS s 1 a", allVar), "followed by their labels")
    expect_error(vlsPrs("VALUE LABELS 1 'a'", allVar), "requires one or more values with labels")
    expect_error(vlsPrs("VALUE LABELS", allVar), "doesn't contain variables, values and labels")
    expect_error(vlsPrs("VALUE LABELS zz 1 'a'", allVar), "Variable\\(s\\) \"zz\" not contained in the data")
    expect_error(vlsPrs("RECODE s (1 = 2)", allVar), "Only VALUE LABELS and ADD VALUE LABELS are permitted")
})

test_that("VALUE LABELS and ADD VALUE LABELS are applied to columns", {
    # numeric column: labels become the levels, the codes are stored in the attribute "values"
    crrCol <- c(1, 2, 2, NA, 1)
    attr(crrCol, "jmv-desc") <- "Gender"
    attr(crrCol, "type")     <- "number"
    crrRes <- setVlL(crrCol, c("1", "2"), c("male", "female"))
    expect_identical(crrRes$msg, "")
    expect_identical(levels(crrRes$col), c("male", "female"))
    expect_identical(attr(crrRes$col, "values"), c(1L, 2L))
    expect_identical(as.character(crrRes$col), c("male", "female", "female", NA, "male"))
    expect_identical(attr(crrRes$col, "jmv-desc"), "Gender")
    expect_identical(attr(crrRes$col, "type"), "integer")
    # values without a label obtain their own number as label
    crrRes <- setVlL(c(1, 2, 3, 4, 4), c("1", "4"), c("low", "high"))
    expect_identical(levels(crrRes$col), c("low", "2", "3", "high"))
    expect_identical(attr(crrRes$col, "values"), 1:4)
    # logical columns (0 / 1)
    crrRes <- setVlL(c(TRUE, FALSE, TRUE), c("0", "1"), c("no", "yes"))
    expect_identical(levels(crrRes$col), c("no", "yes"))
    expect_identical(attr(crrRes$col, "values"), c(0L, 1L))
    # ADD VALUE LABELS retains the other labels, VALUE LABELS replaces them
    fctCol <- setVlL(c(1, 2, 2, 1), c("1", "2"), c("male", "female"))$col
    expect_identical(levels(setVlL(fctCol, "2", "woman", addLbl = TRUE)$col), c("male", "woman"))
    expect_identical(levels(setVlL(fctCol, "2", "woman", addLbl = FALSE)$col), c("1", "woman"))
    expect_identical(attr(setVlL(fctCol, "2", "woman", addLbl = TRUE)$col, "values"), c(1L, 2L))
    # duplicated labels are made unique
    expect_identical(levels(setVlL(c(1, 2), c("1", "2"), c("a", "a"))$col), c("a (1)", "a (2)"))
    # string columns: no attribute "values"
    crrRes <- setVlL(c("a", "b", "a"), c("a", "b"), c("Alpha", "Beta"))
    expect_identical(as.character(crrRes$col), c("Alpha", "Beta", "Alpha"))
    expect_null(attr(crrRes$col, "values"))
    # factors with text as levels (codes are not known): the levels are the values of a string variable
    expect_identical(levels(setVlL(factor(c("a", "b")), "a", "Alpha")$col), c("Alpha", "b"))
    expect_null(setVlL(factor(c("m", "f")), "1", "male")$col)
    expect_match(setVlL(factor(c("m", "f")), "1", "male")$msg, "codes of the levels")
    # not possible
    expect_match(setVlL(c(1.5, 2), c("1.5", "2"), c("a", "b"))$msg, "integer")
    expect_match(setVlL(c(1, 2), "a", "b")$msg, "not numbers")
})

test_that("value_labels_omv labels data frames", {
    dtaFrm <- data.frame(g = c(1, 2, 2, 1), a = c(0, 1, 0, 1), b = c(1, 1, 0, 0), x = 1:4)
    # one command, several variable lists; several commands (the closing period is optional)
    for (crrSyn in list("VALUE LABELS g 1 'male' 2 'female' /a TO b 0 'no' 1 'yes'.",
                        c("VALUE LABELS g 1 'male' 2 'female'", "VALUE LABELS A TO B 0 'no' 1 'yes'"))) {
        df4Chk <- value_labels_omv(dtaInp = dtaFrm, crrSyn = crrSyn)
        expect_identical(levels(df4Chk$g), c("male", "female"))
        expect_identical(attr(df4Chk$g, "values"), 1:2)
        expect_identical(levels(df4Chk$a), c("no", "yes"))
        expect_identical(levels(df4Chk$b), c("no", "yes"))
        expect_identical(df4Chk$x, 1:4)
    }
    # ADD VALUE LABELS retains the existing labels
    df4Chk <- value_labels_omv(dtaInp = dtaFrm, crrSyn = "VALUE LABELS g 1 'male' 2 'female'.")
    df4Chk <- value_labels_omv(dtaInp = df4Chk, crrSyn = "ADD VALUE LABELS g 2 'woman'.")
    expect_identical(levels(df4Chk$g), c("male", "woman"))
    # commands that can't be applied lead to a warning (the column is not changed), syntax errors to an error
    expect_warning(df4Chk <- value_labels_omv(dtaInp = dtaFrm, crrSyn = "VALUE LABELS g 1.5 'a'."), "were not applied")
    expect_identical(df4Chk$g, dtaFrm$g)
    expect_error(value_labels_omv(dtaInp = dtaFrm, crrSyn = c("VALUE LABELS g 1 'a'.", "VALUE LABELS zz 1 'a'.")),
                 "Variable\\(s\\) \"zz\" not contained in the data")
    expect_error(value_labels_omv(dtaInp = dtaFrm),
                 "requires giving at least one VALUE LABELS- or ADD VALUE LABELS-command")
    expect_error(value_labels_omv(dtaInp = dtaFrm, crrSyn = ""), "requires giving at least one")
    expect_error(value_labels_omv(dtaInp = dtaFrm, crrSyn = "EXECUTE."), "doesn't contain a VALUE LABELS")
    expect_error(value_labels_omv(fleInp = "x.omv", crrSyn = "VALUE LABELS g 1 'a'."),
                 "Please use the argument dtaInp instead of fleInp\\.")
    # periods within labels don't terminate the command
    df4Chk <- value_labels_omv(dtaInp = dtaFrm, crrSyn = "VALUE LABELS g 1 'Dr. Smith' 2 'Ms. Jones'.")
    expect_identical(levels(df4Chk$g), c("Dr. Smith", "Ms. Jones"))
})

test_that("value_labels_omv reads and writes files", {
    nmeInp <- tempfile(fileext = "_I.omv")
    nmeOut <- tempfile(fileext = "_O.omv")
    write_omv(data.frame(g = c(1L, 2L, 2L, 1L), x = c(1.5, 2.5, 3.5, 4.5)), nmeInp)
    expect_null(value_labels_omv(dtaInp = nmeInp, fleOut = nmeOut, crrSyn = "VALUE LABELS g 1 'male' 2 'female'."))
    expect_true(chkFle(nmeOut, isZIP = TRUE))
    expect_true(chkFle(nmeOut, fleCnt = "xdata.json"))
    df4Chk <- read_omv(nmeOut, sveAtt = FALSE)
    expect_identical(levels(df4Chk$g), c("male", "female"))
    expect_identical(attr(df4Chk$g, "values"), 1:2)
    expect_identical(as.character(df4Chk$g), c("male", "female", "female", "male"))
    expect_identical(as.vector(df4Chk$x), c(1.5, 2.5, 3.5, 4.5))
    # the codes are written to the file: calculations with the labelled variable use the codes
    df4Chk <- compute_omv(dtaInp = nmeOut, crrSyn = "COMPUTE h = g * 10.")
    expect_identical(as.numeric(df4Chk$h), c(10, 20, 20, 10))
    unlink(c(nmeInp, nmeOut))
})

test_that("the codes (attribute \"values\") are used when reading, writing and converting columns", {
    fctCol <- factor(c("male", "female", "male"), levels = c("male", "female"))
    attr(fctCol, "values")   <- c(10L, 20L)
    attr(fctCol, "dataType") <- "Integer"
    expect_identical(as.vector(cnvCol(fctCol, "integer")), c(10L, 20L, 10L))
    expect_identical(cnvInp(fctCol), c(10, 20, 10))
    expect_identical(cnvInp(fctCol, txtFct = TRUE), c("male", "female", "male"))
    expect_identical(xtdCol(fctCol, "g")$labels,
                     list(list(10L, "male", "male", FALSE), list(20L, "female", "female", FALSE)))
    # reading: the codes are retained if they differ from the labels
    mtaCol <- list(name = "g", dataType = "Integer", columnType = "Data", measureType = "Nominal")
    xtdDta <- list(g = list(labels = list(list(1L, "male", "1", FALSE), list(2L, "female", "2", FALSE))))
    crrCol <- valLbl(c(1L, 2L, 1L), mtaCol, xtdDta)
    expect_identical(levels(crrCol), c("male", "female"))
    expect_identical(attr(crrCol, "values"), c(1L, 2L))
    # arguments of the analyses: codes are converted to labels
    expect_identical(fmtVlu(fctCol, c("10", "20")), c("\"male\"", "\"female\""))
    attr(fctCol, "values") <- c(0L, 1L)
    expect_match(fltCnd(data.frame(f = fctCol), "f"), "!= \"male\"", fixed = TRUE)
})

test_that("jmv-retain-unused (Rj) is the inverse of trimLevels (jamovi file)", {
    dtaFrm <- data.frame(x = c(1, 2, 3), f = factor(c("a", "b", "a")), g = factor(c("a", "b", "a")))
    attr(dtaFrm$f, "jmv-retain-unused") <- TRUE
    fleTmp <- tempfile(fileext = ".omv")
    dbgRes <- write_omv(dtaFrm, fleTmp, retDbg = TRUE)
    expect_false(dbgRes$mtaDta$fields[[2]]$trimLevels)
    expect_true(dbgRes$mtaDta$fields[[3]]$trimLevels)
    df4Chk <- read_omv(fleTmp)
    expect_true(attr(df4Chk$f, "jmv-retain-unused"))
    expect_null(attr(df4Chk$g, "jmv-retain-unused"))
    unlink(fleTmp)
})

test_that("labelled values that don't occur in the data are retained", {
    # VALUE LABELS: the value 3 has a label but doesn't occur in the data
    crrRes <- setVlL(c(1, 2, 2), c("1", "3"), c("a", "c"))
    expect_identical(levels(crrRes$col), c("a", "2", "c"))
    expect_identical(attr(crrRes$col, "values"), 1:3)
    expect_true(attr(crrRes$col, "jmv-retain-unused"))
    # all labelled values occur in the data: no attribute
    expect_null(attr(setVlL(c(1, 2, 2), c("1", "2"), c("a", "b"))$col, "jmv-retain-unused"))
    # VALUE LABELS replaces the labels: an unlabelled level that doesn't occur in the data is removed
    fctCol <- setVlL(c(1, 2, 2), c("1", "3"), c("a", "c"))$col
    expect_identical(levels(setVlL(fctCol, "1", "A", addLbl = TRUE)$col), c("A", "2", "c"))
    expect_identical(levels(setVlL(fctCol, "1", "A", addLbl = FALSE)$col), c("A", "2"))
    # string variables
    crrRes <- setVlL(c("a", "a"), c("a", "b"), c("Alpha", "Beta"))
    expect_identical(levels(crrRes$col), c("Alpha", "Beta"))
    expect_true(attr(crrRes$col, "jmv-retain-unused"))
})

test_that("cnvCol converts SPSS value labels (haven / foreign) to factors that retain all values", {
    # g4: only 1 and 4 are labelled, 2 occurs in the data; gc: the labelled value 40 doesn't occur in the data
    g4Hvn <- structure(c(1, 2, 4, 4, NA, 1), labels = c(low = 1, high = 4),
                       class = c("haven_labelled", "vctrs_vctr", "double"))
    g4Col <- cnvCol(g4Hvn, "factor")
    expect_identical(levels(g4Col), c("low", "2", "high"))
    expect_identical(attr(g4Col, "values"), c(1L, 2L, 4L))
    expect_identical(as.character(g4Col), c("low", "2", "high", "high", NA, "low"))
    expect_null(attr(g4Col, "jmv-retain-unused"))
    gcFgn <- structure(c(10, 20, 30, 10), value.labels = c(forty = 40, thirty = 30, twenty = 20, ten = 10))
    gcCol <- cnvCol(gcFgn, "factor")
    expect_identical(levels(gcCol), c("ten", "twenty", "thirty", "forty"))
    expect_identical(attr(gcCol, "values"), c(10L, 20L, 30L, 40L))
    expect_true(attr(gcCol, "jmv-retain-unused"))
    # string variables (foreign): no attribute "values"
    sFgn <- structure(c("a", "b", "a"), value.labels = c(Beta = "b", Alpha = "a"))
    sCol <- cnvCol(sFgn, "factor")
    expect_identical(levels(sCol), c("Alpha", "Beta"))
    expect_null(attr(sCol, "values"))
    # clnFgn converts the columns with value labels
    dtaFgn <- data.frame(id = 1:3)
    dtaFgn$g <- structure(c(1, 2, 2), value.labels = c(male = 1, female = 2))
    dtaFgn <- clnFgn(dtaFgn)
    expect_identical(levels(dtaFgn$g), c("male", "female"))
    expect_identical(attr(dtaFgn$g, "values"), 1:2)
})

test_that("setVlL handles factors with numbers as levels and columns that can't be labelled", {
    # a factor whose levels are numbers (no attribute "values"): the levels are used as codes
    crrRes <- setVlL(factor(c("1", "2", "1")), c("1", "2"), c("male", "female"))
    expect_identical(crrRes$msg, "")
    expect_identical(levels(crrRes$col), c("male", "female"))
    expect_identical(attr(crrRes$col, "values"), c(1L, 2L))
    expect_identical(as.character(crrRes$col), c("male", "female", "male"))
    # string columns without any value and without values to label
    crrRes <- setVlL(c(NA_character_, NA_character_), character(0), character(0))
    expect_null(crrRes$col)
    expect_match(crrRes$msg, "does not contain any value")
    # numeric columns without any value
    crrRes <- setVlL(c(NA_real_, NA_real_), "1", "a")
    expect_null(crrRes$col)
    expect_match(crrRes$msg, "does not contain any value")
    # types that are not supported
    crrRes <- setVlL(as.Date("2020-01-01") + 0:1, "1", "a")
    expect_null(crrRes$col)
    expect_match(crrRes$msg, "type of the variable is not supported")
})
