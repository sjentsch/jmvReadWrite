test_that("compute_omv works", {
    dtaInp <- data.frame(a = c(1, 2, 3, NA), b = c(4, 5, 6, 7), s = c("x", "y", "x", "z"), stringsAsFactors = FALSE)

    # SPSS-syntax: COMPUTE ... and a final period
    df4Chk <- cmpOne(dtaInp, "COMPUTE c = a + b.")
    expect_named(df4Chk, c("a", "b", "s", "c"))
    expect_identical(as.numeric(df4Chk$c), c(5, 7, 9, NA))
    # jamovi-syntax (marked as computed variable, the formula is stored)
    df4Chk <- cmpOne(dtaInp, "c = a * 2")
    expect_identical(as.numeric(df4Chk$c), c(2, 4, 6, NA))
    expect_identical(attr(df4Chk$c, "columnType"), "Computed")
    expect_identical(attr(df4Chk$c, "formula"), "a * 2")
    # SPSS: "=" is a comparison, logical operators in words
    expect_identical(as.numeric(cmpOne(dtaInp, "COMPUTE c = (a = 2).")$c), c(0, 1, 0, NA))
    expect_identical(attributes(cmpOne(dtaInp, "COMPUTE c = (a = 2).")$c),
                     list(columnType = "Computed", formula = "(a == 2)", formulaMessage = ""))
    expect_identical(as.numeric(cmpOne(dtaInp, "COMPUTE c = a >= 2 AND b < 7.")$c), c(0, 1, 1, 0))
    expect_identical(attributes(cmpOne(dtaInp, "COMPUTE c = a >= 2 AND b < 7.")$c),
                     list(columnType = "Computed", formula = "a >= 2 & b < 7", formulaMessage = ""))
    expect_identical(as.numeric(cmpOne(dtaInp, "COMPUTE c = a EQ 1 OR b GT 6.")$c), c(1, 0, 0, 1))
    expect_identical(attributes(cmpOne(dtaInp, "COMPUTE c = a EQ 1 OR b GT 6.")$c),
                     list(columnType = "Computed", formula = "a == 1 | b > 6", formulaMessage = ""))
    expect_identical(as.numeric(cmpOne(dtaInp, "COMPUTE c = a ~= 2.")$c), c(1, 0, 1, NA))
    expect_identical(attributes(cmpOne(dtaInp, "COMPUTE c = a ~= 2.")$c),
                     list(columnType = "Computed", formula = "a != 2", formulaMessage = ""))
    expect_identical(as.numeric(cmpOne(dtaInp, "COMPUTE c = b ** 2 - 1.")$c), c(15, 24, 35, 48))
    expect_identical(attributes(cmpOne(dtaInp, "COMPUTE c = b ** 2 - 1.")$c),
                     list(columnType = "Computed", formula = "b^2 - 1", formulaMessage = ""))
    # variable names are not case-sensitive in SPSS; the target variable is created with the given spelling
    df4Chk <- cmpOne(dtaInp, "COMPUTE C = A + B.")
    expect_identical(as.numeric(df4Chk$C), c(5, 7, 9, NA))
    # an existing variable is overwritten
    expect_identical(as.numeric(cmpOne(dtaInp, "COMPUTE B = b - 1.")$b), c(3, 4, 5, 6))
    expect_identical(ncol(cmpOne(dtaInp, "COMPUTE B = b - 1.")), 3L)
    # several commands are executed one after the other
    df4Chk <- compute_omv(dtaInp, crrSyn = c("COMPUTE c = b * 2.", "COMPUTE d = c + 1."))
    expect_identical(as.numeric(df4Chk$d), c(9, 11, 13, 15))

    # SPSS: MEAN etc. ignore missing values, MEAN.n requires n valid values
    expect_identical(as.numeric(cmpOne(dtaInp, "COMPUTE m = MEAN(a, b).")$m), c(2.5, 3.5, 4.5, 7))
    expect_identical(as.numeric(cmpOne(dtaInp, "COMPUTE m = MEAN.2(a, b).")$m), c(2.5, 3.5, 4.5, NA))
    expect_identical(as.numeric(cmpOne(dtaInp, "COMPUTE m = SUM(a, b).")$m), c(5, 7, 9, 7))
    expect_identical(as.numeric(cmpOne(dtaInp, "COMPUTE m = MAX(a, b).")$m), c(4, 5, 6, 7))
    expect_identical(as.numeric(cmpOne(dtaInp, "COMPUTE m = NVALID(a, b).")$m), c(2, 2, 2, 1))
    # jamovi: missing values are only ignored if ignore_missing is set
    expect_identical(as.numeric(cmpOne(dtaInp, "m = MEAN(a, b)")$m), c(2.5, 3.5, 4.5, NA))
    expect_identical(as.numeric(cmpOne(dtaInp, "m = MEAN(a, b, ignore_missing = 1)")$m), c(2.5, 3.5, 4.5, 7))
    # variable lists (SPSS: TO)
    dtaMlt <- data.frame(x1 = c(1, 2), x2 = c(3, 4), x3 = c(5, 6), y = c(0, 0))
    expect_identical(as.numeric(cmpOne(dtaMlt, "COMPUTE t = SUM(x1 TO x3).")$t), c(9, 12))
    # SPSS-function names are translated to the jamovi-functions (and the formula is stored)
    df4Chk <- cmpOne(dtaInp, "COMPUTE l = LG10(b).")
    expect_identical(as.numeric(df4Chk$l), log10(c(4, 5, 6, 7)))
    expect_identical(attr(df4Chk$l, "formula"), "LOG10(b)")
    expect_identical(as.numeric(cmpOne(dtaInp, "COMPUTE r = RND(2.5).")$r), rep(3, 4))
    expect_identical(as.numeric(cmpOne(dtaInp, "COMPUTE r = MOD(-7, 3).")$r), rep(-1, 4))
    expect_identical(as.integer(cmpOne(dtaInp, "COMPUTE n = $CASENUM.")$n), seq(4))
    expect_identical(as.numeric(cmpOne(dtaInp, "x = IF(b > 5, 1, 0)")$x), c(0, 0, 1, 1))
    expect_identical(as.numeric(cmpOne(dtaInp, "x = IFMISS(a, -1, a)")$x), c(1, 2, 3, -1))
    expect_identical(as.numeric(cmpOne(dtaInp, "COMPUTE x = ANY(b, 5, 7).")$x), c(0, 1, 0, 1))
    expect_identical(as.numeric(cmpOne(dtaInp, "COMPUTE x = RANGE(b, 5, 6).")$x), c(0, 1, 1, 0))
    expect_identical(as.numeric(cmpOne(dtaInp, "COMPUTE x = MISSING(a).")$x), c(0, 0, 0, 1))
    expect_identical(as.numeric(cmpOne(dtaInp, "x = OFFSET(b, 1)")$x), c(NA, 4, 5, 6))
    # statistics of whole variables (optionally per group)
    expect_identical(as.numeric(cmpOne(dtaInp, "m = VMEAN(b)")$m), rep(5.5, 4))
    expect_identical(as.numeric(cmpOne(dtaInp, "z = Z(b)")$z), as.numeric(scale(dtaInp$b)))
    dtaGrp <- data.frame(g = c(1, 1, 2, 2), v = c(1, 3, 10, 30))
    expect_identical(as.numeric(cmpOne(dtaGrp, "m = VMEAN(v, group_by = g)")$m), c(2, 2, 20, 20))
    expect_identical(as.numeric(cmpOne(dtaGrp, "COMPUTE m = VMAX(v, group_by = g).")$m), c(3, 3, 30, 30))
    # distribution functions
    expect_identical(as.numeric(cmpOne(dtaInp, "COMPUTE p = CDF.NORMAL(0, 0, 1).")$p), rep(0.5, 4))
    expect_identical(as.numeric(cmpOne(dtaInp, "COMPUTE p = CDFNORM(1.96).")$p), rep(stats::pnorm(1.96), 4))
    expect_identical(as.numeric(cmpOne(dtaInp, "COMPUTE p = CDF.EXP(1, 2).")$p), rep(stats::pexp(1, 0.5), 4))
    # random numbers: the number of rows has to match
    expect_length(cmpOne(dtaInp, "COMPUTE r = RV.NORMAL(0, 1).")$r, 4)
    expect_length(cmpOne(dtaInp, "r = UNIF(0, 1)")$r, 4)
    expect_true(all(as.numeric(cmpOne(dtaInp, "COMPUTE r = UNIFORM(10).")$r) <= 10))

    expect_identical(as.character(cmpOne(dtaInp, "COMPUTE u = UPCASE(s).")$u), c("X", "Y", "X", "Z"))
    expect_identical(as.character(cmpOne(dtaInp, "COMPUTE u = CONCAT(s, '_', s).")$u), c("x_x", "y_y", "x_x", "z_z"))
    expect_identical(as.character(cmpOne(dtaInp, "COMPUTE u = CHAR.SUBSTR(CONCAT(s, 'abc'), 2, 2).")$u),
                     c("ab", "ab", "ab", "ab"))
    expect_identical(as.numeric(cmpOne(dtaInp, "COMPUTE u = (s = 'x').")$u), c(1, 0, 1, 0))
    expect_identical(as.numeric(cmpOne(dtaInp, "COMPUTE u = CHAR.INDEX(CONCAT('ab', s), 'b').")$u), rep(2, 4))
    # a quoted string containing an operator word isn't changed
    expect_identical(as.character(cmpOne(dtaInp, "COMPUTE u = CONCAT(s, ' AND ').")$u), c("x AND ", "y AND ", "x AND ", "z AND "))
    # variables that can't be stored as jamovi-formula are normal data variables
    expect_null(attr(cmpOne(dtaInp, "COMPUTE u = UPCASE(s).")$u, "columnType"))

    # logical vector or character with an expression; missing values in the condition count as FALSE
    expect_identical(cmpOne(dtaInp, "COMPUTE c = a + b.", selRow = cndSel(dtaInp, "b > 5"))$c, c(NA, NA, 9, NA))
    expect_identical(cmpOne(dtaInp, "COMPUTE b = 0.", selRow = cndSel(dtaInp, dtaInp$a > 1))$b, c(4, 0, 0, 7))
    expect_identical(cmpOne(dtaInp, "COMPUTE b = 0.", selRow = cndSel(dtaInp, "a > 1"))$b, c(4, 0, 0, 7))
    expect_identical(cmpOne(dtaInp, "COMPUTE b = 0.", selRow = cndSel(dtaInp, FALSE))$b, dtaInp$b)
    # a conditional calculation can't be stored as a formula
    expect_null(attr(cmpOne(dtaInp, "c = a + b", selRow = cndSel(dtaInp, "b > 5"))$c, "columnType"))

    expect_error(cmpOne(dtaInp, "COMPUTE c = zz + 1."), "not contained in the data")
    expect_error(cmpOne(dtaInp, "COMPUTE c = a TO zz."), "invalid")
    expect_error(cmpOne(dtaInp, "COMPUTE c = SYSTEM('ls')."), "unknown or not implemented")
    expect_error(cmpOne(dtaInp, "COMPUTE c = CDF.PARETO(a, 1, 2)."), "unknown or not implemented")
    expect_error(cmpOne(dtaInp, "COMPUTE c = a +* b."), "could not be parsed")
    expect_error(cmpOne(dtaInp, "COMPUTE c."), "target = expression")
    expect_error(cmpOne(dtaInp, "COMPUTE c = a[1]."), "unknown or not implemented")
    expect_error(compute_omv(dtaInp = dtaInp), "requires giving at least one command")
    expect_error(compute_omv(dtaInp = dtaInp, crrSyn = "c = a", fleInp = "x.omv"), "Please use the argument dtaInp")

    # test jamovi functions
    set.seed(1)
    dtaInp <- data.frame(d = sample(seq(as.Date('1970/01/01'), as.Date('2030/01/01'), by = "day"), 1000),
                         l = sample(c(TRUE, FALSE),  1000, replace = TRUE),
                         m = sample(c(seq(100), NA), 1000, replace = TRUE),
                         n = as.character(sample(c(seq(100), NA), 1000, replace = TRUE)),
                         s = paste0(sample(LETTERS, 1000, replace = TRUE), ", ", sample(letters, 1000, replace = TRUE)),
                         x = rnorm(1000), y = runif(1000), z = sample(1e6, 1000))
    dtaInp$u <- dtaInp[, c("m", "x", "y", "z")][cbind(seq(1000), seq(0, 999) %% 4 + 1)]

                   # ABS: ABS(number)
    jmvFnL <- list(list("ABS(x)", "double",
                        list(list(quote(round(mean(cl4Chk)      * 1e12)), 807819247115),
                             list(quote(round(stats::sd(cl4Chk) * 1e12)), 602557263267))),
                   # ABSIQR: ABSIQR(variable)
                   list("ABSIQR(y)", "double",
                        list(list(quote(round(mean(cl4Chk)      * 1e12)), 121853169248),
                             list(quote(round(stats::sd(cl4Chk) * 1e12)), 154508941410))),
                   # ABSZ: ABSZ(variable, group_by=0)
                   list("ABSZ(y)", "double",
                        list(list(quote(round(mean(cl4Chk)      * 1e12)), 874080686210),
                             list(quote(round(stats::sd(cl4Chk) * 1e12)), 484992960946))),
                   # BETA: BETA(alpha, beta)
                   list("BETA(2, 2)", "double",
                        list(list(quote(abs(median(cl4Chk) - 0.5) < 5e-2), TRUE),
                             list(quote(abs(mean(cl4Chk)   - 0.5) < 5e-2), TRUE))),
                   # BOXCOX: BOXCOX(variable, lambda)
                   list("BOXCOX(y, 0)", "double",
                        list(list(quote(round(mean(cl4Chk)      * 1e12)), -1005382585954),
                             list(quote(round(stats::sd(cl4Chk) * 1e12)),   996066318885),
                             list(quote(all(cl4Chk == log(dtaInp$y))), TRUE))),
                   # CEILING: CEILING(variable)
                   list("CEILING(x)", "double",
                        list(list(quote(round(mean(cl4Chk)      * 1e3)),            502),
                             list(quote(round(stats::sd(cl4Chk) * 1e12)), 1049331738345),
                             list(quote(as.vector(table(cl4Chk))), c(1L, 24L, 131L, 353L, 321L, 147L, 23L)))),
                   # CONTAINS: CONTAINS(item1, item2, item3, ..., in1, in2, in3, ...)
#                  list("CONTAINS(m, x, y, z, u)", "double",
                   list("CONTAINS(z, u)", "integer",
                        list(list(quote(all((cl4Chk == rep(c(0, 0, 0, 1), 250))[!is.na(cl4Chk)])), TRUE))),
                   # COUNT: COUNT(value 1, value 2, ...)
#                   list("COUNT(d, l, m, x, y, z)", "double",
#                        list(list(quote(all(cl4Chk == 6)), TRUE))),
                   # DATE: DATE(value, format='')
#                   list("DATE(x * 10000, '%Y')", "character",
#                        list())
                   # DATEVALUE: DATEVALUE(value, format='')
#                   list("DATEVALUE(d, '%Y-%m-%d')", "integer",
#                        list())
                   # EXP: EXP(number)
                   list("EXP(y)", "double",
                        list(list(quote(round(mean(cl4Chk)      * 1e12)), 1718799277463),
                             list(quote(round(stats::sd(cl4Chk) * 1e12)),  496508166040))),
                   # FILTER: FILTER(variable, filter expression)
                   list("FILTER(y, x > 0)", "double",
                        list(list(quote(round(mean(cl4Chk, na.rm = TRUE)      * 1e12)), 506236543855),
                             list(quote(round(stats::sd(cl4Chk, na.rm = TRUE) * 1e12)), 286991274686),
                             list(quote(sum(is.na(cl4Chk))), 509L),
                             list(quote(is.na(cl4Chk)), dtaInp$x <= 0))),
                   # FLOOR: FLOOR(variable)
                   list("FLOOR(x)", "double",
                        list(list(quote(round(mean(cl4Chk)      * 1e3)),           -498),
                             list(quote(round(stats::sd(cl4Chk) * 1e12)), 1049331738345),
                             list(quote(as.vector(table(cl4Chk))), c(1L, 24L, 131L, 353L, 321L, 147L, 23L)))),
                   # GAMMA: GAMMA(shape, scale)
                   list("GAMMA(2, 3)", "double",
                        list(list(quote(abs(mean(cl4Chk)       -  6) < 0.5), TRUE),
                             list(quote(abs(stats::var(cl4Chk) - 18) <   6), TRUE))),
                   # HLOOKUP: HLOOKUP(index, value 1, value 2, ..., ignore_missing=0)
#                   list("HLOOKUP((ROW() - 1) % 5 + 1, l, m, x, y, z)", "double",
#                        list()),
                   # IF: IF(expression, value, else)
                   list("IF(x < 0, y, z)", "double",
                        list(list(quote(round(mean(cl4Chk)      * 1e8)), 23612538985763),
                             list(quote(round(stats::sd(cl4Chk) * 1e8)), 31352053943767),
                             list(quote(all(cl4Chk[dtaInp$x <  0] == dtaInp[dtaInp$x <  0, "y"])), TRUE),
                             list(quote(all(cl4Chk[dtaInp$x >= 0] == dtaInp[dtaInp$x >= 0, "z"])), TRUE))),
                   # IFMISS: IFMISS(variable, value, else)
                   list("IFMISS(m, y, z)", "double",
                        list(list(quote(round(mean(cl4Chk)      * 1e8)), 47448747713797),
                             list(quote(round(stats::sd(cl4Chk) * 1e8)), 28625839837151),
                             list(quote(all(cl4Chk[is.na(dtaInp$m)]  == dtaInp[is.na(dtaInp$m),  "y"])), TRUE),
                             list(quote(all(cl4Chk[!is.na(dtaInp$m)] == dtaInp[!is.na(dtaInp$m), "z"])), TRUE))),
                   # INT: INT(number)
                   list("INT(x)", "double",
                        list(list(quote(all(cl4Chk == as.integer(dtaInp$x))), TRUE))),
                   # IQR: IQR(variable)
                   list("IQR(y)", "double",
                        list(list(quote(round(mean(cl4Chk)      * 1e12)),   1750116734),
                             list(quote(round(stats::sd(cl4Chk) * 1e12)), 196807024556))),
                   # LN: LN(number)
                   list("LN(y)", "double",
                        list(list(quote(round(mean(cl4Chk)      * 1e8)), -100538259),
                             list(quote(round(stats::sd(cl4Chk) * 1e8)),   99606632),
                             list(quote(as.numeric(cl4Chk)), log(dtaInp$y)))),
                   # LOG10: LOG10(number)
                   list("LOG10(y)", "double",
                        list(list(quote(round(mean(cl4Chk)      * 1e12)), -436632109282),
                             list(quote(round(stats::sd(cl4Chk) * 1e12)),  432586105901),
                             list(quote(as.numeric(cl4Chk)), log10(dtaInp$y)))),
                   # MATCH: MATCH(value, value 1, value 2, ...)
                   list("MATCH(u, m, x, y, z)", "integer",
#                       list(list(quote(as.integer(cl4Chk)), rep(seq(4), 250)))),
                        list(list(quote(all((cl4Chk == rep(seq(4), 250))[!is.na(cl4Chk)])), TRUE))),
                   # MAXABSIQR: MAXABSIQR( variable 1, variable 2, … )
                   list("MAXABSIQR(x, y, z)", "double",
                        list(list(quote(round(mean(cl4Chk)      * 1e12)), 355967690393),
                             list(quote(round(stats::sd(cl4Chk) * 1e12)), 290065896745),
                             list(quote(as.integer(table(ceiling(cl4Chk)))), c(127L, 834L, 38L, 1L)))),
                   # MAXABSZ: MAXABSZ( variable 1, variable 2, …, group_by=0 )
                   list("MAXABSZ(x, y, z)", "double",
                        list(list(quote(round(mean(cl4Chk)      * 1e12)), 1313362176993),
                             list(quote(round(stats::sd(cl4Chk) * 1e12)),  425466448697),
                             list(quote(as.integer(table(ceiling(cl4Chk)))), c(218L, 736L, 45L, 1L)))),
                   # MAX: MAX(variable)
                   list("MAX(x, y)", "double",
                        list(list(quote(round(mean(cl4Chk)      * 1e12)), 712301489446),
                             list(quote(round(stats::sd(cl4Chk) * 1e12)), 474427090328),
                             list(quote(as.integer(table(round(cl4Chk)))), c(345L, 591L, 56L, 8L)))),
                   # MEAN: MEAN(number 1, number 2, …, ignore_missing=0, min_valid=0)
                   list("MEAN(x, y, z)", "double",
                        list(list(quote(round(mean(cl4Chk)      * 1e6)), 160179364495),
                             list(quote(round(stats::sd(cl4Chk) * 1e6)),  94431202150),
                             list(quote(as.numeric(cl4Chk)), rowMeans(dtaInp[, c("x", "y", "z")])))),
                   # MIN: MIN(variable)
                   list("MIN(x, y)", "double",
                        list(list(quote(round(mean(cl4Chk)      * 1e12)), -219816361118),
                             list(quote(round(stats::sd(cl4Chk) * 1e12)),  754957614508),
                             list(quote(as.integer(table(round(cl4Chk)))), c(1L, 4L, 68L, 248L, 515L, 164L)))),
                   # NORM: NORM(mean, sd)
                   list("NORM(0, 1)", "double",
                        list(list(quote(abs(mean(cl4Chk))          < 2e-1), TRUE),
                             list(quote(abs(stats::sd(cl4Chk) - 1) < 2e-1), TRUE))),
                   # NOT: NOT(value)
                   list("NOT(l)", "double",
                        list(list(quote(!as.logical(cl4Chk)), dtaInp$l))),
                   # OFFSET: OFFSET(variable, integer)
                   list("OFFSET(x, 5)", "double",
                        list(list(quote(round(mean(cl4Chk, na.rm = TRUE)      * 1e12)),   -9082387376),
                             list(quote(round(stats::sd(cl4Chk, na.rm = TRUE) * 1e12)), 1008233041239),
                             list(quote(as.numeric(cl4Chk)), c(rep(NA, 5), dtaInp$x[1:995])))),
                   # RANK: RANK(variable)
                   list("RANK(x)", "double",
                        list(list(quote(mean(cl4Chk)),                              500.5),
                             list(quote(round(stats::sd(cl4Chk) * 1e12)), 288819436095749),
                             list(quote(as.numeric(cl4Chk)), rank(dtaInp$x)))),
                   # ROUND: ROUND(variable, digits=0)
                   list("ROUND(x, 4)", "double",
                        list(list(quote(round(mean(cl4Chk)      * 1e8)),        -693350),
                             list(quote(round(stats::sd(cl4Chk) * 1e12)), 1008094017449),
                             list(quote(as.numeric(cl4Chk)), round(dtaInp$x, 4)))),
                   # ROW: ROW(NO ARGUMENTS)
                   list("ROW()", "integer",
                        list(list(quote(all(cl4Chk == seq(1000))), TRUE))),
                   # SAMPLE: SAMPLE(variable, n, otherwise=NA)
                   list("SAMPLE(x, 1000)", "double",
                        list(list(quote(all(sort(cl4Chk) == sort(dtaInp$x))), TRUE),
                             list(quote(mean(cl4Chk)),      mean(dtaInp$x)),
                             list(quote(stats::sd(cl4Chk)), stats::sd(dtaInp$x)))),
                   # SCALE: SCALE(variable, group_by=0)
#                   list("SCALE(y)", "double",
#                        list(list(quote(round(mean(cl4Chk)      * 1e12)),    0),
#                             list(quote(round(stats::sd(cl4Chk) * 1e12)), 1e12),
#                             list(quote(all(cl4Chk == scale(dtaInp$y))),  TRUE))),
                   # SPLIT: SPLIT(variable, sep=',', piece = )
                   list("SPLIT(s, \",\", 1)", "character",
                        list(list(quote(as.character(cl4Chk)), substr(dtaInp$s, 1, 1)))),
                   # SQRT: SQRT(number)
                   list("SQRT(z)", "double",
                        list(list(quote(round(mean(cl4Chk)      * 1e8)), 65145860214),
                             list(quote(round(stats::sd(cl4Chk) * 1e8)), 23705587145))),
                   # STDEV: STDEV(number 1, number 2, …, ignore_missing=0)
                   list("STDEV(x, y, z)", "double",
                        list(list(quote(round(mean(cl4Chk)      * 1e6)), 277438371127),
                             list(quote(round(stats::sd(cl4Chk) * 1e6)), 163559631352),
                             list(quote(as.numeric(cl4Chk)), apply(dtaInp[, c("x", "y", "z")], 1, stats::sd)))),
                   # SUM: SUM(number 1, number 2, …, ignore_missing=0, min_valid=0)
                   list("SUM(x, y, z)", "double",
                        list(list(quote(round(mean(cl4Chk)      * 1e6)), 480538093485),
                             list(quote(round(stats::sd(cl4Chk) * 1e6)), 283293606451),
                             list(quote(as.numeric(cl4Chk)), rowSums(dtaInp[, c("x", "y", "z")])))),
                   # TEXT: TEXT(number)
                   list("TEXT(ROUND(x, 3))", "character",
                        list(list(quote(as.numeric(cl4Chk)), round(dtaInp$x, 3)))),
                   # UNIF: UNIF(low, high)
                   list("UNIF(0, 1)", "double",
                        list(list(quote(abs(mean(cl4Chk) - 0.5)               < 5e-2), TRUE),
                             list(quote(abs(stats::sd(cl4Chk) - sqrt(1 / 12)) < 5e-2), TRUE))),
                   # VALUE: VALUE(text)
                   list("VALUE(n)", "double",
                        list(list(quote(round(mean(cl4Chk, na.rm = TRUE)      * 1e6)), 50322581),
                             list(quote(round(stats::sd(cl4Chk, na.rm = TRUE) * 1e6)), 28942317),
                             list(quote(as.numeric(cl4Chk)), as.numeric(dtaInp$n)))),
                   # VAR: VAR(number 1, number 2, …, ignore_missing=0)
                   list("VAR(x, y, z)", "double",
                        list(list(quote(round(mean(cl4Chk)      * 1e4)), 1036970510285023),
                             list(quote(round(stats::sd(cl4Chk) * 1e4)),  947915370366258),
                             list(quote(as.numeric(cl4Chk)), apply(dtaInp[, c("x", "y", "z")], 1, stats::var)))),
                   # VMADR: VMADR(variable, group_by=0)
#                   list("VMADR(x)", "double",
#                        list(list(quote(diff(cl4Chk)), rep(0, 999)),
#                             list(quote(cl4Chk[1]), max(dtaInp$x)))),
                   # VMAD: VMAD(variable, group_by=0)
#                   list("VMAD(x)", "double",
#                        list(list(quote(diff(cl4Chk)), rep(0, 999)),
#                             list(quote(cl4Chk[1]), max(dtaInp$x)))),
                   # VMAX: VMAX(variable, group_by=0)
                   list("VMAX(x)", "double",
                        list(list(quote(diff(cl4Chk)), rep(0, 999)),
                             list(quote(cl4Chk[1]), max(dtaInp$x)))),
                   # VMEAN: VMEAN(variable, group_by=0)
                   list("VMEAN(x)", "double",
                        list(list(quote(diff(cl4Chk)), rep(0, 999)),
                             list(quote(cl4Chk[1]), mean(dtaInp$x)))),
                   # VMED: VMED(variable, group_by=0)
                   list("VMED(x)", "double",
                        list(list(quote(diff(cl4Chk)), rep(0, 999)),
                             list(quote(cl4Chk[1]), stats::median(dtaInp$x)))),
                   # VMIN: VMIN(variable, group_by=0)
                   list("VMIN(x)", "double",
                        list(list(quote(diff(cl4Chk)), rep(0, 999)),
                             list(quote(cl4Chk[1]), min(dtaInp$x)))),
                   # VMODE: VMODE(variable, group_by=0)
                   list("VMODE(l)", "double",
                        list(list(quote(diff(cl4Chk)), rep(0, 999)),
                             list(quote(cl4Chk[1]), 0))),
                   # VN: VN(variable, group_by=0)
                   list("VN(m)", "integer",
                        list(list(quote(diff(cl4Chk)), rep(0L, 999)),
                             list(quote(cl4Chk[1]), 989L))),
                   # VROWS: VROWS(variable, group_by=0)
                   list("VROWS(m)", "integer",
                        list(list(quote(diff(cl4Chk)), rep(0L, 999)),
                             list(quote(cl4Chk[1]), 1000L))),
                   # VSE: VSE(variable, group_by=0)
                   list("VSE(x)", "double",
                        list(list(quote(diff(cl4Chk)), rep(0, 999)),
                             list(quote(cl4Chk[1]), stats::sd(dtaInp$x) / sqrt(1000)))),
                   # VSTDEV: VSTDEV(variable, group_by=0)
                   list("VSTDEV(x)", "double",
                        list(list(quote(diff(cl4Chk)), rep(0, 999)),
                             list(quote(cl4Chk[1]), stats::sd(dtaInp$x)))),
                   # VSUM: VSUM(variable, group_by=0)
                   list("VSUM(x)", "double",
                        list(list(quote(diff(cl4Chk)), rep(0, 999)),
                             list(quote(cl4Chk[1]), sum(dtaInp$x)))),
                   # VVAR: VVAR(variable, group_by=0)
                   list("VVAR(x)", "double",
                        list(list(quote(diff(cl4Chk)), rep(0, 999)),
                             list(quote(cl4Chk[1]), stats::var(dtaInp$x)))),
                   # Z: Z(variable, group_by=0)
                   list("Z(y)", "double",
                        list(list(quote(round(mean(cl4Chk)      * 1e12)),    0),
                             list(quote(round(stats::sd(cl4Chk) * 1e12)), 1e12),
                             list(quote(all(cl4Chk == scale(dtaInp$y))),  TRUE)))
                   )

    for (crrFnc in jmvFnL) {
        cl4Chk <- compute_omv(dtaInp = dtaInp, crrSyn = paste0("a = ", crrFnc[[1]]))$a
        expect_identical(attributes(cl4Chk), list(columnType = "Computed", formula = crrFnc[[1]], formulaMessage = ""))
        expect_type(cl4Chk, crrFnc[[2]])
        for (crrTst in crrFnc[[3]]) {
            expect_identical(eval(crrTst[[1]]), crrTst[[2]], info = paste0(crrFnc[[1]], ": ", deparse(crrTst[[1]])))
        }
    }

    df4Chk <- compute_omv(dtaInp = jmvReadWrite::AlbumSales,
                          crrSyn = c("COMPUTE ratio = Sales / Adverts.", "COMPUTE logAdv = LG10(Adverts + 1)."))
    expect_s3_class(df4Chk, "data.frame")
    expect_identical(dim(df4Chk), c(nrow(jmvReadWrite::AlbumSales), ncol(jmvReadWrite::AlbumSales) + 2L))
    expect_identical(as.numeric(df4Chk$ratio),  jmvReadWrite::AlbumSales$Sales / jmvReadWrite::AlbumSales$Adverts)
    expect_identical(as.numeric(df4Chk$logAdv), log10(jmvReadWrite::AlbumSales$Adverts + 1))
    expect_identical(attr(df4Chk$ratio, "columnType"), "Computed")

    # writing to a file and reading it
    nmeOut <- tempfile(fileext = ".omv")
    expect_null(compute_omv(dtaInp = jmvReadWrite::AlbumSales, fleOut = nmeOut, crrSyn = "COMPUTE ratio = Sales / Adverts."))
    expect_true(file.exists(nmeOut))
    expect_true(chkFle(nmeOut, isZIP = TRUE))
    df4Chk <- read_omv(nmeOut)
    expect_true("ratio" %in% names(df4Chk))
    expect_identical(as.numeric(df4Chk$ratio), jmvReadWrite::AlbumSales$Sales / jmvReadWrite::AlbumSales$Adverts, tolerance = 1e-6)
    unlink(nmeOut)
})
