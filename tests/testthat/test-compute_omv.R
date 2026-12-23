dtaTst <- data.frame(a = c(1, 2, 3, NA), b = c(4, 5, 6, 7), s = c("x", "y", "x", "z"), stringsAsFactors = FALSE)

test_that("compute_omv: arithmetic, comparisons and logical operators (SPSS- and jamovi-syntax)", {
    # SPSS-syntax: COMPUTE ... and a final period
    dtaCmp <- cmpOne(dtaTst, "COMPUTE c = a + b.")
    expect_identical(names(dtaCmp), c("a", "b", "s", "c"))
    expect_equal(as.numeric(dtaCmp$c), c(5, 7, 9, NA))
    # jamovi-syntax (marked as computed variable, the formula is stored)
    dtaCmp <- cmpOne(dtaTst, "c = a * 2")
    expect_equal(as.numeric(dtaCmp$c), c(2, 4, 6, NA))
    expect_identical(attr(dtaCmp$c, "columnType"), "Computed")
    expect_identical(attr(dtaCmp$c, "formula"), "a * 2")
    # SPSS: "=" is a comparison, logical operators in words
    expect_equal(as.numeric(cmpOne(dtaTst, "COMPUTE c = (a = 2).")$c), c(0, 1, 0, NA))
    expect_equal(as.numeric(cmpOne(dtaTst, "COMPUTE c = a >= 2 AND b < 7.")$c), c(0, 1, 1, 0))
    expect_equal(as.numeric(cmpOne(dtaTst, "COMPUTE c = a EQ 1 OR b GT 6.")$c), c(1, 0, 0, 1))
    expect_equal(as.numeric(cmpOne(dtaTst, "COMPUTE c = a ~= 2.")$c), c(1, 0, 1, NA))
    expect_equal(as.numeric(cmpOne(dtaTst, "COMPUTE c = b ** 2 - 1.")$c), c(15, 24, 35, 48))
    # variable names are not case-sensitive in SPSS; the target variable is created with the given spelling
    dtaCmp <- cmpOne(dtaTst, "COMPUTE C = A + B.")
    expect_equal(as.numeric(dtaCmp$C), c(5, 7, 9, NA))
    # an existing variable is overwritten
    expect_equal(as.numeric(cmpOne(dtaTst, "COMPUTE B = b - 1.")$b), c(3, 4, 5, 6))
    expect_identical(ncol(cmpOne(dtaTst, "COMPUTE B = b - 1.")), 3L)
    # several commands are executed one after the other
    dtaCmp <- compute_omv(dtaTst, crrSyn = c("COMPUTE c = b * 2.", "COMPUTE d = c + 1."))
    expect_equal(as.numeric(dtaCmp$d), c(9, 11, 13, 15))
})

test_that("compute_omv: functions", {
    # SPSS: MEAN etc. ignore missing values, MEAN.n requires n valid values
    expect_equal(as.numeric(cmpOne(dtaTst, "COMPUTE m = MEAN(a, b).")$m), c(2.5, 3.5, 4.5, 7))
    expect_equal(as.numeric(cmpOne(dtaTst, "COMPUTE m = MEAN.2(a, b).")$m), c(2.5, 3.5, 4.5, NA))
    expect_equal(as.numeric(cmpOne(dtaTst, "COMPUTE m = SUM(a, b).")$m), c(5, 7, 9, 7))
    expect_equal(as.numeric(cmpOne(dtaTst, "COMPUTE m = MAX(a, b).")$m), c(4, 5, 6, 7))
    expect_equal(as.numeric(cmpOne(dtaTst, "COMPUTE m = NVALID(a, b).")$m), c(2, 2, 2, 1))
    # jamovi: missing values are only ignored if ignore_missing is set
    expect_equal(as.numeric(cmpOne(dtaTst, "m = MEAN(a, b)")$m), c(2.5, 3.5, 4.5, NA))
    expect_equal(as.numeric(cmpOne(dtaTst, "m = MEAN(a, b, ignore_missing = 1)")$m), c(2.5, 3.5, 4.5, 7))
    # variable lists (SPSS: TO)
    dtaMlt <- data.frame(x1 = c(1, 2), x2 = c(3, 4), x3 = c(5, 6), y = c(0, 0))
    expect_equal(as.numeric(cmpOne(dtaMlt, "COMPUTE t = SUM(x1 TO x3).")$t), c(9, 12))
    # SPSS-function names are translated to the jamovi-functions (and the formula is stored)
    dtaCmp <- cmpOne(dtaTst, "COMPUTE l = LG10(b).")
    expect_equal(as.numeric(dtaCmp$l), log10(c(4, 5, 6, 7)))
    expect_identical(attr(dtaCmp$l, "formula"), "LOG10(b)")
    expect_equal(as.numeric(cmpOne(dtaTst, "COMPUTE r = RND(2.5).")$r), rep(3, 4))
    expect_equal(as.numeric(cmpOne(dtaTst, "COMPUTE r = MOD(-7, 3).")$r), rep(-1, 4))
    expect_equal(as.numeric(cmpOne(dtaTst, "COMPUTE n = $CASENUM.")$n), 1:4)
    expect_equal(as.numeric(cmpOne(dtaTst, "x = IF(b > 5, 1, 0)")$x), c(0, 0, 1, 1))
    expect_equal(as.numeric(cmpOne(dtaTst, "x = IFMISS(a, -1, a)")$x), c(1, 2, 3, -1))
    expect_equal(as.numeric(cmpOne(dtaTst, "COMPUTE x = ANY(b, 5, 7).")$x), c(0, 1, 0, 1))
    expect_equal(as.numeric(cmpOne(dtaTst, "COMPUTE x = RANGE(b, 5, 6).")$x), c(0, 1, 1, 0))
    expect_equal(as.numeric(cmpOne(dtaTst, "COMPUTE x = MISSING(a).")$x), c(0, 0, 0, 1))
    expect_equal(as.numeric(cmpOne(dtaTst, "x = OFFSET(b, 1)")$x), c(NA, 4, 5, 6))
    # statistics of whole variables (optionally per group)
    expect_equal(as.numeric(cmpOne(dtaTst, "m = VMEAN(b)")$m), rep(5.5, 4))
    expect_equal(as.numeric(cmpOne(dtaTst, "z = Z(b)")$z), as.numeric(scale(dtaTst$b)))
    dtaGrp <- data.frame(g = c(1, 1, 2, 2), v = c(1, 3, 10, 30))
    expect_equal(as.numeric(cmpOne(dtaGrp, "m = VMEAN(v, group_by = g)")$m), c(2, 2, 20, 20))
    expect_equal(as.numeric(cmpOne(dtaGrp, "COMPUTE m = VMAX(v, group_by = g).")$m), c(3, 3, 30, 30))
    # distribution functions
    expect_equal(as.numeric(cmpOne(dtaTst, "COMPUTE p = CDF.NORMAL(0, 0, 1).")$p), rep(0.5, 4))
    expect_equal(as.numeric(cmpOne(dtaTst, "COMPUTE p = CDFNORM(1.96).")$p), rep(stats::pnorm(1.96), 4))
    expect_equal(as.numeric(cmpOne(dtaTst, "COMPUTE p = CDF.EXP(1, 2).")$p), rep(stats::pexp(1, 0.5), 4))
    # random numbers: the number of rows has to match
    expect_length(cmpOne(dtaTst, "COMPUTE r = RV.NORMAL(0, 1).")$r, 4)
    expect_length(cmpOne(dtaTst, "r = UNIF(0, 1)")$r, 4)
    expect_true(all(as.numeric(cmpOne(dtaTst, "COMPUTE r = UNIFORM(10).")$r) <= 10))
})

test_that("compute_omv: strings", {
    expect_identical(as.character(cmpOne(dtaTst, "COMPUTE u = UPCASE(s).")$u), c("X", "Y", "X", "Z"))
    expect_identical(as.character(cmpOne(dtaTst, "COMPUTE u = CONCAT(s, '_', s).")$u), c("x_x", "y_y", "x_x", "z_z"))
    expect_identical(as.character(cmpOne(dtaTst, "COMPUTE u = CHAR.SUBSTR(CONCAT(s, 'abc'), 2, 2).")$u), c("ab", "ab", "ab", "ab"))
    expect_equal(as.numeric(cmpOne(dtaTst, "COMPUTE u = (s = 'x').")$u), c(1, 0, 1, 0))
    expect_equal(as.numeric(cmpOne(dtaTst, "COMPUTE u = CHAR.INDEX(CONCAT('ab', s), 'b').")$u), rep(2, 4))
    # a quoted string containing an operator word isn't changed
    expect_identical(as.character(cmpOne(dtaTst, "COMPUTE u = CONCAT(s, ' AND ').")$u), c("x AND ", "y AND ", "x AND ", "z AND "))
    # variables that can't be stored as jamovi-formula are normal data variables
    expect_null(attr(cmpOne(dtaTst, "COMPUTE u = UPCASE(s).")$u, "columnType"))
})

test_that("compute_omv: conditions", {
    # logical vector or character with an expression; missing values in the condition count as FALSE
    expect_equal(cmpOne(dtaTst, "COMPUTE c = a + b.", selRow = cndSel(dtaTst, "b > 5"))$c, c(NA, NA, 9, NA))
    expect_equal(cmpOne(dtaTst, "COMPUTE b = 0.", selRow = cndSel(dtaTst, dtaTst$a > 1))$b, c(4, 0, 0, 7))
    expect_equal(cmpOne(dtaTst, "COMPUTE b = 0.", selRow = cndSel(dtaTst, "a > 1"))$b, c(4, 0, 0, 7))
    expect_equal(cmpOne(dtaTst, "COMPUTE b = 0.", selRow = cndSel(dtaTst, FALSE))$b, dtaTst$b)
    # a conditional calculation can't be stored as a formula
    expect_null(attr(cmpOne(dtaTst, "c = a + b", selRow = cndSel(dtaTst, "b > 5"))$c, "columnType"))
})

test_that("compute_omv: errors", {
    expect_error(cmpOne(dtaTst, "COMPUTE c = zz + 1."), "not contained in the data")
    expect_error(cmpOne(dtaTst, "COMPUTE c = a TO zz."), "invalid")
    expect_error(cmpOne(dtaTst, "COMPUTE c = SYSTEM('ls')."), "unknown or not implemented")
    expect_error(cmpOne(dtaTst, "COMPUTE c = CDF.PARETO(a, 1, 2)."), "unknown or not implemented")
    expect_error(cmpOne(dtaTst, "COMPUTE c = a +* b."), "could not be parsed")
    expect_error(cmpOne(dtaTst, "COMPUTE c."), "target = expression")
    expect_error(cmpOne(dtaTst, "COMPUTE c = a[1]."), "unknown or not implemented")
    expect_error(compute_omv(dtaInp = dtaTst), "requires giving at least one command")
    expect_error(compute_omv(dtaInp = dtaTst, crrSyn = "c = a", fleInp = "x.omv"), "Please use the argument dtaInp")
})

test_that("compute_omv works", {
    dtaCmp <- compute_omv(dtaInp = jmvReadWrite::AlbumSales, crrSyn = c("COMPUTE ratio = Sales / Adverts.", "COMPUTE logAdv = LG10(Adverts + 1)."))
    expect_s3_class(dtaCmp, "data.frame")
    expect_identical(dim(dtaCmp), c(nrow(jmvReadWrite::AlbumSales), ncol(jmvReadWrite::AlbumSales) + 2L))
    expect_equal(as.numeric(dtaCmp$ratio),  jmvReadWrite::AlbumSales$Sales / jmvReadWrite::AlbumSales$Adverts)
    expect_equal(as.numeric(dtaCmp$logAdv), log10(jmvReadWrite::AlbumSales$Adverts + 1))
    expect_identical(attr(dtaCmp$ratio, "columnType"), "Computed")

    # writing to a file and reading it
    nmeOut <- tempfile(fileext = ".omv")
    expect_null(compute_omv(dtaInp = jmvReadWrite::AlbumSales, fleOut = nmeOut, crrSyn = "COMPUTE ratio = Sales / Adverts."))
    expect_true(file.exists(nmeOut))
    expect_true(chkFle(nmeOut, isZIP = TRUE))
    df4Chk <- read_omv(nmeOut)
    expect_true("ratio" %in% names(df4Chk))
    expect_equal(as.numeric(df4Chk$ratio), jmvReadWrite::AlbumSales$Sales / jmvReadWrite::AlbumSales$Adverts, tolerance = 1e-6)
    unlink(nmeOut)
})
