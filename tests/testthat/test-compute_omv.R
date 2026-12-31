test_that("compute_omv works", {
    dtaInp <- data.frame(a = c(1, 2, 3, NA), b = c(4, 5, 6, 7), c = c(8, 9, 10, 11), g = c(1, 1, 2, 2),
                         s = c("x", "y", "x", "z"), x = factor(c("5", "10", "5", "20")), y = factor(c("x", "y", "x", "z")),
                         z = factor(c("1.0", "007", "1.0", "12")), stringsAsFactors = FALSE)
    set.seed(1)
    dtaFnC <- data.frame(d = sample(seq(as.Date("1970/01/01"), as.Date("2030/01/01"), by = "day"), 1000),
                         l = sample(c(TRUE, FALSE),  1000, replace = TRUE),
                         m = sample(c(seq(100), NA), 1000, replace = TRUE),
                         n = as.character(sample(c(seq(100), NA), 1000, replace = TRUE)),
                         s = paste0(sample(LETTERS, 1000, replace = TRUE), ", ", sample(letters, 1000, replace = TRUE)),
                         x = rnorm(1000), y = runif(1000), z = sample(1e6, 1000))
    dtaFnC$u <- dtaFnC[, c("m", "x", "y", "z")][cbind(seq(1000), seq(0, 999) %% 4 + 1)]
    fcnEnv <- cmpFcn(4)
    crrTol <- adjTol()

    # SPSS-syntax: COMPUTE ... and a final period
    expect_named(cmpOne(dtaInp, "COMPUTE d = a + b."), c("a", "b", "c", "g", "s", "x", "y", "z", "d"))
    expect_identical(as.numeric(cmpOne(dtaInp, "COMPUTE c = a + b.")$c), c(5, 7, 9, NA))
    # jamovi-syntax (marked as computed variable, the formula is stored)
    expect_identical(as.numeric(cmpOne(dtaInp, "c = a * 2")$c), c(2, 4, 6, NA))
    expect_identical(attributes(cmpOne(dtaInp, "c = a * 2")$c),
                     list(columnType = "Computed", formula = "a * 2", formulaMessage = ""))
    # SPSS: "=" is a comparison, logical operators in words
    expect_identical(as.numeric(cmpOne(dtaInp, "COMPUTE c = (a = 2).")$c), c(0, 1, 0, NA))
    expect_identical(attributes(cmpOne(dtaInp, "COMPUTE c = (a = 2).")$c),
                     list(columnType = "Computed", formula = "(a == 2)", formulaMessage = ""))
    expect_identical(as.numeric(cmpOne(dtaInp, "COMPUTE c = a >= 2 AND b < 7.")$c), c(0, 1, 1, 0))
    expect_identical(attributes(cmpOne(dtaInp, "COMPUTE c = a >= 2 AND b < 7.")$c),
                     list(columnType = "Computed", formula = "a >= 2 and b < 7", formulaMessage = ""))
    expect_identical(as.numeric(cmpOne(dtaInp, "COMPUTE c = a EQ 1 OR b GT 6.")$c), c(1, 0, 0, 1))
    expect_identical(attributes(cmpOne(dtaInp, "COMPUTE c = a EQ 1 OR b GT 6.")$c),
                     list(columnType = "Computed", formula = "a == 1 or b > 6", formulaMessage = ""))
    expect_identical(as.numeric(cmpOne(dtaInp, "COMPUTE c = a ~= 2.")$c), c(1, 0, 1, NA))
    expect_identical(attributes(cmpOne(dtaInp, "COMPUTE c = a ~= 2.")$c),
                     list(columnType = "Computed", formula = "a != 2", formulaMessage = ""))
    expect_identical(as.numeric(cmpOne(dtaInp, "COMPUTE c = b ** 2 - 1.")$c), c(15, 24, 35, 48))
    expect_identical(attributes(cmpOne(dtaInp, "COMPUTE c = b ** 2 - 1.")$c),
                     list(columnType = "Computed", formula = "b ^ 2 - 1", formulaMessage = ""))
    # variable names are not case-sensitive in SPSS; the target variable is created with the given spelling
    expect_named(cmpOne(dtaInp, "COMPUTE D = A + B."), c("a", "b", "c", "g", "s", "x", "y", "z", "D"))
    expect_identical(as.numeric(cmpOne(dtaInp, "COMPUTE D = A + B.")$D), c(5, 7, 9, NA))
    expect_identical(attributes(cmpOne(dtaInp, "COMPUTE D = A + B.")$D),
                     list(columnType = "Computed", formula = "a + b", formulaMessage = ""))
    expect_named(cmpOne(dtaInp, "COMPUTE C = A + B."), c("a", "b", "c", "g", "s", "x", "y", "z"))
    expect_identical(as.numeric(cmpOne(dtaInp, "COMPUTE C = A + B.")$c), c(5, 7, 9, NA))
    # an existing variable is overwritten
    expect_identical(as.numeric(cmpOne(dtaInp, "COMPUTE B = b - 1.")$b), c(3, 4, 5, 6))
    expect_named(cmpOne(dtaInp, "COMPUTE B = b - 1."), c("a", "b", "c", "g", "s", "x", "y", "z"))
    # several commands are executed one after the other
    expect_identical(as.numeric(compute_omv(dtaInp, crrSyn = c("COMPUTE d = b * 2.", "COMPUTE e = d + 1."))$e),
                     c(9, 11, 13, 15))
    # SPSS: MEAN etc. ignore missing values, MEAN.n requires n valid values
    expect_identical(as.numeric(cmpOne(dtaInp, "COMPUTE m = MEAN(a, b).")$m), c(2.5, 3.5, 4.5, 7))
    expect_identical(as.numeric(cmpOne(dtaInp, "COMPUTE m = MEAN.2(a, b).")$m), c(2.5, 3.5, 4.5, NA))
    expect_identical(attributes(cmpOne(dtaInp, "COMPUTE m = MEAN.2(a, b).")$m),
                     list(columnType = "Computed", formula = "MEAN(a, b, min_valid = 2)", formulaMessage = ""))
    expect_identical(as.numeric(cmpOne(dtaInp, "COMPUTE m = SUM(a, b).")$m), c(5, 7, 9, 7))
    expect_identical(as.numeric(cmpOne(dtaInp, "COMPUTE m = MAX(a, b).")$m), c(4, 5, 6, 7))
    expect_identical(as.numeric(cmpOne(dtaInp, "COMPUTE m = NVALID(a, b).")$m), c(2, 2, 2, 1))
    # jamovi: missing values are only ignored if ignore_missing is set
    expect_identical(as.numeric(cmpOne(dtaInp, "m = MEAN(a, b)")$m), c(2.5, 3.5, 4.5, NA))
    expect_identical(as.numeric(cmpOne(dtaInp, "m = MEAN(a, b, ignore_missing = 1)")$m), c(2.5, 3.5, 4.5, 7))
    expect_identical(as.numeric(cmpOne(dtaInp, "COMPUTE t = SUM(a TO c).")$t), c(13, 16, 19, 18))
    expect_identical(attributes(cmpOne(dtaInp, "COMPUTE t = SUM(a TO c).")$t),
                     list(columnType = "Computed", formula = "SUM(a, b, c, ignore_missing = 1)", formulaMessage = ""))
    # SPSS-function names are translated to the jamovi-functions (and the formula is stored)
    expect_identical(as.numeric(cmpOne(dtaInp, "COMPUTE l = LG10(b).")$l), log10(c(4, 5, 6, 7)))
    expect_identical(as.numeric(cmpOne(dtaInp, "COMPUTE r = RND(2.5).")$r), rep(3, 4))
    expect_identical(as.numeric(cmpOne(dtaInp, "COMPUTE r = MOD(-7, 3).")$r), rep(2, 4))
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
    expect_identical(as.numeric(cmpOne(dtaInp, "m = VMEAN(b, group_by = g)")$m), c(4.5, 4.5, 6.5, 6.5))
    expect_identical(as.numeric(cmpOne(dtaInp, "COMPUTE m = VMAX(b, group_by = g).")$m), c(5, 5, 7, 7))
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
    # jamovi-syntax: and, or, not, % (modulo), // (integer division); the formula is written in the same syntax
    expect_identical(as.numeric(cmpOne(dtaInp, "c = a >= 2 and b < 7")$c), c(0, 1, 1, 0))
    expect_identical(attr(cmpOne(dtaInp, "c = a >= 2 and b < 7")$c, "formula"), "a >= 2 and b < 7")
    expect_identical(as.numeric(cmpOne(dtaInp, "c = a == 1 or b > 6")$c), c(1, 0, 0, 1))
    expect_identical(attr(cmpOne(dtaInp, "c = a == 1 or b > 6")$c, "formula"), "a == 1 or b > 6")
    expect_identical(as.numeric(cmpOne(dtaInp, "c = not a == 2")$c), c(1, 0, 1, NA))
    expect_identical(attr(cmpOne(dtaInp, "c = not a == 2")$c, "formula"), "not a == 2")
    expect_identical(as.numeric(cmpOne(dtaInp, "c = b % 3")$c), c(1, 2, 0, 1))
    expect_identical(attr(cmpOne(dtaInp, "c = b % 3")$c, "formula"), "b % 3")
    expect_identical(as.numeric(cmpOne(dtaInp, "c = b // 3")$c), c(1, 1, 2, 2))
    expect_identical(attr(cmpOne(dtaInp, "c = b // 3")$c, "formula"), "b // 3")
    expect_identical(as.numeric(cmpOne(dtaInp, "c = b ^ 2")$c), c(16, 25, 36, 49))
    expect_identical(attr(cmpOne(dtaInp, "c = b^2")$c, "formula"), "b ^ 2")
    # operators of the formula are written with the precedence of jamovi (Python), %% binds as strong as *
    expect_identical(jmvDps(quote(a %% 2 + b ^ 2)), "a % 2 + b ^ 2")
    expect_identical(jmvDps(quote(a * b %% c)), "a * (b % c)")
    expect_identical(jmvDps(quote((a | b) & c)), "(a or b) and c")
    expect_identical(jmvDps(quote(a | b & c)), "a or b and c")
    expect_identical(jmvDps(quote(!a)), "not a")
    expect_identical(jmvDps(quote(-a ^ 2)), "-a ^ 2")
    expect_identical(jmvDps(quote(2 ^ 3 ^ 2)), "2 ^ 3 ^ 2")
    expect_identical(jmvDps(call("-", quote(a), call("-", quote(b), quote(c)))), "a - (b - c)")
    expect_identical(jmvDps(call("^", call("-", quote(a)), 2)), "(-a) ^ 2")
    expect_identical(jmvDps(call("==", call("<", quote(a), quote(b)), quote(c))), "(a < b) == c")
    expect_identical(jmvDps(quote(a %/% b)), "a // b")
    expect_identical(jmvDps(TRUE), "1")
    expect_identical(jmvDps(call("MEAN", quote(a), min_valid = 2L)), "MEAN(a, min_valid = 2)")
    expect_identical(jmvDps(quote(ROW())), "ROW()")
    expect_identical(jmvDps(quote(`a b` + 1)), "`a b` + 1")
    # min_valid is written without L, and only one of ignore_missing and min_valid is used
    expect_identical(attr(cmpOne(dtaInp, "COMPUTE m = MEAN.2(a, b).")$m, "formula"), "MEAN(a, b, min_valid = 2)")
    expect_identical(attr(cmpOne(dtaInp, "COMPUTE m = SUM.2(a, b).")$m, "formula"), "SUM(a, b, min_valid = 2)")
    expect_identical(as.numeric(cmpOne(dtaInp, "COMPUTE m = SUM.2(a, b).")$m), c(5, 7, 9, NA))
    expect_identical(attr(cmpOne(dtaInp, "COMPUTE m = MEAN(a, b).")$m, "formula"), "MEAN(a, b, ignore_missing = 1)")
    expect_identical(attr(cmpOne(dtaInp, "m = MEAN(a, b, ignore_missing = 1, min_valid = 2)")$m, "formula"), "MEAN(a, b, min_valid = 2)")
    expect_identical(as.numeric(cmpOne(dtaInp, "m = MEAN(a, b, ignore_missing = 1, min_valid = 2)")$m), c(2.5, 3.5, 4.5, NA))
    expect_identical(attr(cmpOne(dtaInp, "COMPUTE m = MIN(a, b).")$m, "formula"), "MIN(a, b)")
    expect_identical(as.numeric(cmpOne(dtaInp, "COMPUTE m = MIN(a, b).")$m), c(1, 2, 3, 7))
    expect_identical(attr(cmpOne(dtaInp, "COMPUTE m = MEDIAN(a, b).")$m, "formula"), "MED(a, b, ignore_missing = 1)")
    expect_identical(as.numeric(cmpOne(dtaInp, "COMPUTE m = MEDIAN(a, b).")$m), c(2.5, 3.5, 4.5, 7))
    expect_identical(as.numeric(cmpOne(dtaInp, "m = MED(a, b, ignore_missing = 1)")$m), c(2.5, 3.5, 4.5, 7))
    expect_identical(attr(cmpOne(dtaInp, "COMPUTE m = SD(a, b).")$m, "formula"), "STDEV(a, b, ignore_missing = 1)")
    expect_identical(as.numeric(cmpOne(dtaInp, "COMPUTE m = SD(a, b).")$m)[1:3], c(sd(c(1, 4)), sd(c(2, 5)), sd(c(3, 6))))
    expect_identical(as.numeric(cmpOne(dtaInp, "COMPUTE m = CFVAR(a, b).")$m)[1], sd(c(1, 4)) / mean(c(1, 4)))
    # SD.n etc. can't be expressed in jamovi: the values are calculated, but the variable isn't a computed variable
    expect_null(attr(cmpOne(dtaInp, "COMPUTE m = SD.2(a, b).")$m, "columnType"))
    expect_identical(as.numeric(cmpOne(dtaInp, "COMPUTE m = SD.2(a, b).")$m)[1:4], c(sd(c(1, 4)), sd(c(2, 5)), sd(c(3, 6)), NA))
    expect_null(attr(cmpOne(dtaInp, "COMPUTE m = MIN.2(a, b).")$m, "columnType"))
    # SCALE is a function of its own (and not replaced by Z)
    expect_identical(attr(cmpOne(dtaInp, "z = SCALE(b)")$z, "formula"), "SCALE(b)")
    expect_identical(as.numeric(cmpOne(dtaInp, "z = SCALE(b)")$z), as.numeric(cmpOne(dtaInp, "z = Z(b)")$z))
    # SPSS-functions that don't have an equivalent in jamovi (or where it isn't the same): no formula
    for (crrFnc in c("RND(b, 2, 1)", "ARSIN(a / 10)", "NUMBER(b, F8.0)", "SD.2(a, b)", "CDFNORM(b)", "LNGAMMA(b)")) {
        expect_null(attr(cmpOne(dtaInp, paste0("COMPUTE x = ", crrFnc, "."))$x, "columnType"), info = crrFnc)
    }
    # a condition is stored as formula IF(condition, expression) (for a new variable)
    expect_identical(as.numeric(compute_omv(dtaInp, crrSyn = "COMPUTE d = a + b.", crrCnd = "b > 5")$d), c(NA, NA, 9, NA))
    expect_identical(attributes(compute_omv(dtaInp, crrSyn = "COMPUTE d = a + b.", crrCnd = "b > 5")$d),
                     list(columnType = "Computed", formula = "IF(b > 5, a + b)", formulaMessage = ""))
    expect_null(attr(compute_omv(dtaInp, crrSyn = "COMPUTE b = 0.", crrCnd = "a > 1")$b, "columnType"))
    expect_identical(compute_omv(dtaInp, crrSyn = "COMPUTE b = 0.", crrCnd = "a > 1")$b, c(4, 0, 0, 7))
    expect_identical(as.numeric(calculate_vars_omv(dtaInp, crrSyn = "IF (a > 1) d = b * 2.")$d), c(NA, 10, 12, NA))
    expect_identical(attributes(calculate_vars_omv(dtaInp, crrSyn = "IF (a > 1) d = b * 2.")$d),
                     list(columnType = "Computed", formula = "IF(a > 1, b * 2)", formulaMessage = ""))
    expect_identical(cndFml(dtaInp, "a >= 2 AND b < 7"), "a >= 2 and b < 7")
    expect_null(cndFml(dtaInp, NULL))
    expect_null(cndFml(dtaInp, c(TRUE, FALSE, TRUE, TRUE)))

    # factors: converted to numbers, except if they are used as text (this is decided for each variable)
    txtFml <- function(crrExp, isSPS = FALSE) cmpPrs(crrExp, isSPS, c("a", "b", "s", "t"), cmpFcn(1L), crrExp)$txt
    expect_identical(txtFml("a * 2"), character(0))
    expect_identical(txtFml("IF(a > 1, b, 0)"), character(0))
    expect_identical(txtFml("CONTAINS(\"a\", s)"), "s")
    expect_identical(txtFml("CONTAINS(s, t)"), c("s", "t"))
    expect_identical(txtFml("SPLIT(s, \",\", a)"), "s")
    expect_identical(txtFml("VALUE(s) + a"), "s")
    expect_identical(txtFml("DATEVALUE(s)"), "s")
    expect_identical(txtFml("TEXT(a)"), "a")
    expect_identical(txtFml("s + \"_\" + t + a"), c("s", "t", "a"))
    expect_identical(txtFml("s == \"x\""), "s")
    expect_identical(txtFml("a != \"x\" and b > 1"), "a")
    expect_identical(txtFml("MATCH(\"x\", s, t)"), c("s", "t"))
    expect_identical(txtFml("IF(CONTAINS(\"a\", s), a * 2, b)"), "s")
    expect_identical(txtFml("CONCAT(s, t)", TRUE), c("s", "t"))
    expect_identical(txtFml("VALUE(s) + a", TRUE), character(0))
    expect_identical(cnvInp(dtaInp$x), c(5, 10, 5, 20))
    expect_identical(cnvInp(dtaInp$y), c("x", "y", "x", "z"))
    expect_identical(cnvInp(dtaInp$z), c(1, 7, 1, 12))
    expect_identical(cnvInp(dtaInp$z, txtFct = TRUE), c("1.0", "007", "1.0", "12"))
    expect_identical(as.vector(cmpOne(dtaInp, "d = CONTAINS(\"x\", y)")$d), c(1L, 0L, 1L, 0L))
    expect_identical(as.vector(cmpOne(dtaInp, "d = y == \"x\"")$d), c(1, 0, 1, 0))
    expect_identical(as.vector(cmpOne(dtaInp, "d = CONTAINS(\"00\", z)")$d), c(0L, 1L, 0L, 0L))
    expect_identical(as.vector(cmpOne(dtaInp, "d = x * 2")$d), c(10, 20, 10, 40))
    expect_identical(as.vector(cmpOne(dtaInp, "d = IF(CONTAINS(\"00\", z), x * 2, 0)")$d), c(0, 20, 0, 0))

    # dates are text for the calculations
    dtaDte <- data.frame(d = as.Date(c("1970-01-02", "2000-02-29", NA)), t = c("2000-02-29", "1969-12-31", NA))
    expect_identical(as.integer(cmpOne(dtaDte, "x = DATEVALUE(d)")$x),   c(1L, 11016L, NA))
    expect_identical(as.integer(cmpOne(dtaDte, "x = DATEVALUE(t)")$x),   c(11016L, -1L, NA))
    expect_identical(as.integer(cmpOne(dtaDte, "x = DATEVALUE(t, \"%Y-%m-%d\")")$x), c(11016L, -1L, NA))
    expect_identical(as.character(cmpOne(dtaDte, "x = DATE(11016)")$x), rep("2000-02-29", 3))
    expect_identical(as.character(cmpOne(dtaDte, "x = DATE(DATEVALUE(d), \"%d.%m.%Y\")")$x), c("02.01.1970", "29.02.2000", NA))

    # variables that can't be stored as jamovi-formula are normal data variables
    expect_null(attr(cmpOne(dtaInp, "COMPUTE u = UPCASE(s).")$u, "columnType"))

    # logical vector or character with an expression; missing values in the condition count as FALSE, a conditional
    # calculation using selRow / booleans can't be stored as a formula
    expect_identical(cmpOne(dtaInp, "COMPUTE d = a + b.", selRow = cndSel(dtaInp, "b > 5"))$d, c(NA, NA, 9, NA))
    expect_identical(cmpOne(dtaInp, "COMPUTE b = 0.", selRow = cndSel(dtaInp, dtaInp$a > 1))$b, c(4, 0, 0, 7))
    expect_identical(cmpOne(dtaInp, "COMPUTE b = 0.", selRow = cndSel(dtaInp, "a > 1"))$b, c(4, 0, 0, 7))
    expect_identical(cmpOne(dtaInp, "COMPUTE b = 0.", selRow = cndSel(dtaInp, FALSE))$b, dtaInp$b)
    expect_null(attr(cmpOne(dtaInp, "c = a + b", selRow = cndSel(dtaInp, "b > 5"))$c, "columnType"))

    # STRING(x, n) in jamovi-syntax: the second argument is dropped
    expect_identical(deparse(cmpPrs("STRING(a, 3)", FALSE, names(dtaInp), fcnEnv, "d = STRING(a, 3)")$exp), "TEXT(a)")
    # TRUE / FALSE are written as 1 / 0 in jamovi-formulas
    expect_identical(cmpPrs("IF(a > 1, TRUE, FALSE)", FALSE, names(dtaInp), fcnEnv, "d = IF(a > 1, TRUE, FALSE)")$fml, "IF(a > 1, 1, 0)")

    # variables that are used as text: in parentheses and in IF
    expect_identical(txtVrs(quote(a + ("x"))), "a")
    expect_identical(txtVrs(quote(a + IF(b > 1, "x", "y"))), "a")
    expect_identical(txtVrs(quote(a + IF(b > 1, 1, 2))), character(0))
    # date-times are converted to text
    expect_identical(cnvInp(as.POSIXct("2020-01-02 03:04:05", tz = "UTC")), "2020-01-02 03:04:05")

    # cmpFcn without the number of rows (one row)
    expect_identical(cmpFcn()$ROW(), 1L)
    # row-wise statistics if only missing values are left: sums are 0, all others are missing
    expect_identical(fcnEnv$SUM(c(1, 2, 3, NA), ignore_missing = 1), c(1, 2, 3, 0))
    expect_identical(fcnEnv$MEAN(c(1, 2, 3, NA), ignore_missing = 1), c(1, 2, 3, NA))
    # IFMISS: empty text is also treated as missing
    expect_identical(cmpFcn(3)$IFMISS(c("a", "", NA), 1, 0), c(0, 1, 1))

    # Box-Cox: the lambda that maximizes the log-likelihood (compared to a grid search), missing if there are
    # less than two values or non-positive values
    xVal <- exp(c(-1, -0.5, -0.2, 0, 0.1, 0.4, 0.8, 1.2, 1.5))
    lglFcn <- function(l) (l - 1) * sum(log(xVal)) - length(xVal) / 2 * log(mean(((xVal ^ l - 1) / l - mean((xVal ^ l - 1) / l)) ^ 2))
    lmbGrd <- seq(-3, 3, by = 0.01)
    lmbGrd <- lmbGrd[abs(lmbGrd) > 1e-9]
    lmbBst <- lmbGrd[which.max(vapply(lmbGrd, lglFcn, numeric(1)))]
    fcnBcx <- cmpFcn(length(xVal))
    lmbEst <- fcnBcx$VBOXCOXLAMBDA(xVal)
    expect_length(unique(lmbEst), 1)
    expect_lt(abs(lmbEst[1] - lmbBst), 0.011)
    expect_identical(fcnBcx$BOXCOX(xVal), (xVal ^ lmbEst[1] - 1) / lmbEst[1])
    expect_true(all(is.nan(cmpFcn(3)$VBOXCOXLAMBDA(c(1, -1, 2)))))
    expect_true(all(is.nan(cmpFcn(2)$VBOXCOXLAMBDA(c(5, NA)))))

    # removing characters from the left / right of text (missing values stay missing)
    expect_identical(fcnEnv$LTRIM(c("  ab", NA, "a  ", "xxa")), c("ab", NA, "a  ", "xxa"))
    expect_identical(fcnEnv$RTRIM(c("  ab", NA, "a  ", "xxa")), c("  ab", NA, "a", "xxa"))
    expect_identical(fcnEnv$LTRIM(c("xxab", "ab", "x", ""), "x"), c("ab", "ab", "", ""))
    expect_identical(fcnEnv$RTRIM(c("abyy", "ab", "y", ""), "y"), c("ab", "ab", "", ""))
    # position of the first / last occurrence (0 if there is none or if the needle is empty; missing values are missing)
    expect_identical(fcnEnv$CHAR.INDEX(c("abcabc", NA, "abc", "abc"), c("bc", "a", "", "z")), c(2L, NA, 0L, 0L))
    expect_identical(fcnEnv$CHAR.RINDEX(c("abcabc", "abc", "abc", NA), c("bc", "bc", "z", "a")), c(5L, 2L, 0L, NA))
    expect_error(fcnEnv$CHAR.INDEX("a", "a", 1), "not implemented")
    expect_error(fcnEnv$CHAR.RINDEX("a", "a", 1), "not implemented")
    # substrings and padding
    expect_identical(fcnEnv$CHAR.SUBSTR("abcdef", 3), "cdef")
    expect_identical(fcnEnv$CHAR.SUBSTR("abcdef", 3, 2), "cd")
    expect_identical(fcnEnv$CHAR.LPAD("ab", 5, "*"), "***ab")
    expect_identical(fcnEnv$CHAR.LPAD("abcdef", 3, "*"), "abcdef")
    expect_identical(fcnEnv$CHAR.RPAD("ab", 5, "*"), "ab***")
    # REPLACE: missing values, an empty text to be replaced, and the (not implemented) fourth argument
    expect_identical(fcnEnv$REPLACE(c("abab", NA, "abc", "abc"), c("a", "a", "", "b"), c("X", "X", "Y", ".")), c("XbXb", NA, "abc", "a.c"))
    expect_error(fcnEnv$REPLACE("a", "a", "b", 1), "not implemented")
    # SPLIT: missing values and empty separators result in missing values
    expect_identical(cmpFcn(3)$SPLIT(c("a,b", NA, "a,b"), c(",", ",", "")), c("a b", NA, NA))
    # HLOOKUP: indices outside the columns are missing; ignore_missing removes the missing values before selecting
    expect_identical(cmpFcn(3)$HLOOKUP(c(2, 1, 5), c(1, 2, 3), c(4, NA, 6)), c(4, 2, NA))
    expect_identical(cmpFcn(3)$HLOOKUP(c(NA, 1, 2), c(1, 2, 3), c(4, NA, 6)), c(NA, 2, 6))
    expect_identical(cmpFcn(3)$HLOOKUP(c(2, 2, 2), c(NA, 2, 3), c(4, NA, 6)), c(4, NA, 6))
    expect_identical(cmpFcn(3)$HLOOKUP(c(2, 2, 2), c(NA, 2, 3), c(4, NA, 6), ignore_missing = 1), c(NA, NA, 6))

    # test jamovi functions
                   # ABS: ABS(number)
    jmvFnL <- list(list("ABS(x)", "double",
                        list(list(quote(mean(cl4Chk)),      0.80781925),
                             list(quote(stats::sd(cl4Chk)), 0.60255726))),
                   # ABSIQR: ABSIQR(variable)
                   list("ABSIQR(y)", "double",
                        list(list(quote(mean(cl4Chk)),      0.12185317),
                             list(quote(stats::sd(cl4Chk)), 0.15450894))),
                   # ABSZ: ABSZ(variable, group_by=0)
                   list("ABSZ(y)", "double",
                        list(list(quote(mean(cl4Chk)),      0.87408069),
                             list(quote(stats::sd(cl4Chk)), 0.48499296))),
                   # BETA: BETA(alpha, beta)
                   list("BETA()", "double",
                        list(list(quote(abs(mean(cl4Chk) -      0.5)          < 5e-2), TRUE),
                             list(quote(abs(stats::sd(cl4Chk) - sqrt(1 / 12)) < 5e-2), TRUE))),
                   list("BETA(2, 2)", "double",
                        list(list(quote(abs(mean(cl4Chk) -      0.5)          < 5e-2), TRUE),
                             list(quote(abs(stats::sd(cl4Chk) - sqrt(1 / 20)) < 5e-2), TRUE))),
                   # BOXCOX: BOXCOX(variable, lambda)
                   list("BOXCOX(y, 0)", "double",
                        list(list(quote(mean(cl4Chk)),      -1.005382586),
                             list(quote(stats::sd(cl4Chk)),  0.996066319),
                             list(quote(as.vector(cl4Chk)), log(dtaFnC$y)))),
                   list("BOXCOX(y, 0.5)", "double",
                        list(list(quote(as.vector(cl4Chk)), (dtaFnC$y ^ 0.5 - 1) / 0.5))),
                   # CEILING: CEILING(variable)
                   list("CEILING(x)", "double",
                        list(list(quote(mean(cl4Chk)),      0.502),
                             list(quote(stats::sd(cl4Chk)), 1.049331738),
                             list(quote(as.vector(table(cl4Chk))), c(1L, 24L, 131L, 353L, 321L, 147L, 23L)))),
                   # CONTAINS: CONTAINS(item1, item2, item3, ..., in1, in2, in3, ...)
                   list("CONTAINS(m, x, y, z, u)", "integer",
                        list(list(quote(as.vector(cl4Chk)), rep(1L, 1000)))),
                   list("CONTAINS(z, u)", "integer",
                        list(list(quote(as.vector(cl4Chk)), as.integer(rep(c(0, 0, 0, 1), 250))))),
                   list("CONTAINS(\"a\", s)", "integer",
                        list(list(quote(as.vector(cl4Chk)), as.integer(grepl("a", dtaFnC$s, fixed = TRUE))))),
                   list("CONTAINS(\"a\", \"b\", s)", "integer",
                        list(list(quote(as.vector(cl4Chk)), as.integer(grepl("a|b", dtaFnC$s))))),
                   list("CONTAINS(\"1\", n)", "integer",
                        list(list(quote(as.vector(cl4Chk)), as.integer(grepl("1", dtaFnC$n, fixed = TRUE) & !is.na(dtaFnC$n))))),
                   list("CONTAINS(n, s)", "integer",
                        list(list(quote(as.vector(cl4Chk)),
                                  as.integer(is.na(dtaFnC$n) | mapply(function(a, b) grepl(a, b, fixed = TRUE), dtaFnC$n, dtaFnC$s))))),
                   list("CONTAINS(\"5\", s, in2 = n)", "integer",
                        list(list(quote(as.vector(cl4Chk)),
                                  as.integer(grepl("5", dtaFnC$s, fixed = TRUE) | (!is.na(dtaFnC$n) & grepl("5", dtaFnC$n, fixed = TRUE)))))),
                   # COUNT: COUNT(value 1, value 2, ...)
                   list("COUNT(d, l, m, x, y, z)", "integer",
                        list(list(quote(as.vector(cl4Chk)), 5L + as.integer(!is.na(dtaFnC$m))))),
                   # DATE: DATE(value, format='')
                   list("DATE(DATEVALUE(d, \"%Y-%m-%d\"), \"%Y\")", "character",
                        list(list(quote(as.character(cl4Chk)), format(dtaFnC$d, "%Y")))),
                   # DATEVALUE: DATEVALUE(value, format='')
                   list("DATEVALUE(d, \"%Y-%m-%d\")", "integer",
                        list(list(quote(as.vector(cl4Chk)), as.integer(dtaFnC$d)))),
                   # EXP: EXP(number)
                   list("EXP(y)", "double",
                        list(list(quote(mean(cl4Chk)),      1.718799277),
                             list(quote(stats::sd(cl4Chk)), 0.496508166))),
                   # FILTER: FILTER(variable, filter expression)
                   list("FILTER(y, x > 0)", "double",
                        list(list(quote(mean(cl4Chk, na.rm = TRUE)),      0.506236544),
                             list(quote(stats::sd(cl4Chk, na.rm = TRUE)), 0.286991275),
                             list(quote(sum(is.na(cl4Chk))), 509L),
                             list(quote(is.na(cl4Chk)), dtaFnC$x <= 0))),
                   # FLOOR: FLOOR(variable)
                   list("FLOOR(x)", "double",
                        list(list(quote(mean(cl4Chk)),      -0.498),
                             list(quote(stats::sd(cl4Chk)),  1.049331738),
                             list(quote(as.vector(table(cl4Chk))), c(1L, 24L, 131L, 353L, 321L, 147L, 23L)))),
                   # GAMMA: GAMMA(shape, scale)
                   list("GAMMA()", "double",
                        list(list(quote(abs(mean(cl4Chk)       -  1) < 0.5), TRUE),
                             list(quote(abs(stats::var(cl4Chk) -  1) <   1), TRUE))),
                   list("GAMMA(2, 3)", "double",
                        list(list(quote(abs(mean(cl4Chk)       -  6) < 0.5), TRUE),
                             list(quote(abs(stats::var(cl4Chk) - 18) <   6), TRUE))),
                   # HLOOKUP: HLOOKUP(index, value 1, value 2, ..., ignore_missing=0)
                   list("HLOOKUP((ROW() - 1) % 5 + 1, l, m, x, y, z)", "double",
                        list(list(quote(as.vector(cl4Chk)),
                                  as.numeric(cbind(dtaFnC$l, dtaFnC$m, dtaFnC$x, dtaFnC$y, dtaFnC$z)[cbind(seq(1000), (seq(1000) - 1) %% 5 + 1)])))),
                   # IF: IF(expression, value, else)
                   list("IF(x < 0, y, z)", "double",
                        list(list(quote(as.vector(cl4Chk)), ifelse(dtaFnC$x < 0, dtaFnC$y, dtaFnC$z)))),
                   list("IF(x < 0, y)", "double",
                        list(list(quote(as.vector(cl4Chk)), ifelse(dtaFnC$x < 0, dtaFnC$y, NA)))),
                   # IFMISS: IFMISS(variable, value, else)
                   list("IFMISS(m, y, z)", "double",
                        list(list(quote(as.vector(cl4Chk)), ifelse(is.na(dtaFnC$m), dtaFnC$y, dtaFnC$z)))),
                   # INT: INT(number)
                   list("INT(x)", "double",
                        list(list(quote(as.vector(cl4Chk)), as.numeric(as.integer(dtaFnC$x))))),
                   # IQR: IQR(variable)
                   list("IQR(y)", "double",
                        list(list(quote(mean(cl4Chk)),      0.001750116734),
                             list(quote(stats::sd(cl4Chk)), 0.196807024556))),
                   # LN: LN(number)
                   list("LN(y)", "double",
                        list(list(quote(mean(cl4Chk)),      -1.00538259),
                             list(quote(stats::sd(cl4Chk)),  0.99606632),
                             list(quote(as.vector(cl4Chk)), log(dtaFnC$y)))),
                   # LOG10: LOG10(number)
                   list("LOG10(y)", "double",
                        list(list(quote(mean(cl4Chk)),      -0.436632109282),
                             list(quote(stats::sd(cl4Chk)),  0.432586105901),
                             list(quote(as.vector(cl4Chk)), log10(dtaFnC$y)))),
                   # MATCH: MATCH(value, value 1, value 2, ...)
                   list("MATCH(u, m, x, y, z)", "integer",
                        list(list(quote(as.vector(cl4Chk)), as.integer(replace(rep(seq(4), 250), is.na(dtaFnC$u), NA))))),
                   list("MATCH(\"B, c\", \"A, b\", s, n)", "integer",
                        list(list(quote(as.vector(cl4Chk)), as.integer(ifelse(dtaFnC$s == "B, c", 2, NA))))),
                   # MAXABSIQR: MAXABSIQR( variable 1, variable 2, … )
                   list("MAXABSIQR(x, y, z)", "double",
                        list(list(quote(mean(cl4Chk)),      0.355967690),
                             list(quote(stats::sd(cl4Chk)), 0.290065897),
                             list(quote(as.vector(table(ceiling(cl4Chk)))), c(127L, 834L, 38L, 1L)))),
                   # MAXABSZ: MAXABSZ( variable 1, variable 2, …, group_by=0 )
                   list("MAXABSZ(x, y, z)", "double",
                        list(list(quote(mean(cl4Chk)),      1.313362177),
                             list(quote(stats::sd(cl4Chk)), 0.425466449),
                             list(quote(as.vector(table(ceiling(cl4Chk)))), c(218L, 736L, 45L, 1L)))),
                   # MAX: MAX(variable)
                   list("MAX(x, y)", "double",
                        list(list(quote(mean(cl4Chk)),      0.712301489),
                             list(quote(stats::sd(cl4Chk)), 0.474427090),
                             list(quote(as.vector(table(round(cl4Chk)))), c(345L, 591L, 56L, 8L)))),
                   # MEAN: MEAN(number 1, number 2, …, ignore_missing=0, min_valid=0)
                   list("MEAN(x, y, z)", "double",
                        list(list(quote(mean(cl4Chk)),      160179.3645),
                             list(quote(stats::sd(cl4Chk)),  94431.2022),
                             list(quote(as.vector(cl4Chk)), rowMeans(dtaFnC[, c("x", "y", "z")])))),
                   # MED: MED(number 1, number 2, …, ignore_missing=0, min_valid=0)
                   list("MED(x, y, z)", "double",
                        list(list(quote(as.vector(cl4Chk)), apply(dtaFnC[, c("x", "y", "z")], 1, stats::median)))),
                   list("MED(m, x, ignore_missing = 1)", "double",
                        list(list(quote(as.vector(cl4Chk)), apply(dtaFnC[, c("m", "x")], 1, stats::median, na.rm = TRUE)))),
                   list("MED(m, x, min_valid = 2)", "double",
                        list(list(quote(as.vector(cl4Chk)), ifelse(is.na(dtaFnC$m), NA, apply(dtaFnC[, c("m", "x")], 1, stats::median))))),
                   # MIN: MIN(variable)
                   list("MIN(x, y)", "double",
                        list(list(quote(mean(cl4Chk)),      -0.219816361),
                             list(quote(stats::sd(cl4Chk)),  0.754957615),
                             list(quote(as.vector(table(round(cl4Chk)))), c(1L, 4L, 68L, 248L, 515L, 164L)))),
                   # NORM: NORM(mean, sd)
                   list("NORM()", "double",
                        list(list(quote(abs(mean(cl4Chk))          < 2e-1), TRUE),
                             list(quote(abs(stats::sd(cl4Chk) - 1) < 2e-1), TRUE))),
                   list("NORM(1, 4)", "double",
                        list(list(quote(abs(mean(cl4Chk) -      1) < 2e-1), TRUE),
                             list(quote(abs(stats::sd(cl4Chk) - 4) < 2e-1), TRUE))),
                   # NOT: NOT(value)
                   list("NOT(l)", "double",
                        list(list(quote(!as.logical(cl4Chk)), dtaFnC$l))),
                   # OFFSET: OFFSET(variable, integer)
                   list("OFFSET(x, 5)", "double",
                        list(list(quote(mean(cl4Chk, na.rm = TRUE)),      -0.0090823874),
                             list(quote(stats::sd(cl4Chk, na.rm = TRUE)),  1.0082330412),
                             list(quote(as.vector(cl4Chk)), c(rep(NA, 5), dtaFnC$x[1:995])))),
                   # RANK: RANK(variable)
                   list("RANK(x)", "double",
                        list(list(quote(mean(cl4Chk)),      500.5),
                             list(quote(stats::sd(cl4Chk)), 288.819436),
                             list(quote(as.vector(cl4Chk)), rank(dtaFnC$x)))),
                   # ROUND: ROUND(variable, digits=0)
                   list("ROUND(x, 4)", "double",
                        list(list(quote(mean(cl4Chk)),      -0.00693350),
                             list(quote(stats::sd(cl4Chk)),  1.00809402),
                             list(quote(as.vector(cl4Chk)), round(dtaFnC$x, 4)))),
                   # ROW: ROW(NO ARGUMENTS)
                   list("ROW()", "integer",
                        list(list(quote(as.vector(cl4Chk)), seq(1000)))),
                   # SAMPLE: SAMPLE(variable, n, otherwise=NA)
                   list("SAMPLE(x, 1000)", "double",
                        list(list(quote(sort(cl4Chk)),      sort(dtaFnC$x)),
                             list(quote(mean(cl4Chk)),      mean(dtaFnC$x)),
                             list(quote(stats::sd(cl4Chk)), stats::sd(dtaFnC$x)))),
                   # SCALE: SCALE(variable, group_by=0)
                   list("SCALE(y)", "double",
                        list(list(quote(mean(cl4Chk)),      0),
                             list(quote(stats::sd(cl4Chk)), 1),
                             list(quote(as.vector(cl4Chk)), as.vector(scale(dtaFnC$y))))),
                   # SPLIT: SPLIT(variable, sep=',', piece = )
                   list("SPLIT(s, \",\", 1)", "character",
                        list(list(quote(as.character(cl4Chk)), substr(dtaFnC$s, 1, 1)))),
                   list("SPLIT(s, \",\")", "character",
                        list(list(quote(as.character(cl4Chk)), sub(",", " ", dtaFnC$s, fixed = TRUE)))),
                   list("SPLIT(s, \",\", 0)", "character",
                        list(list(quote(as.character(cl4Chk)), rep("", 1000)))),
                   # SQRT: SQRT(number)
                   list("SQRT(z)", "double",
                        list(list(quote(mean(cl4Chk)),      651.458602),
                             list(quote(stats::sd(cl4Chk)), 237.055871))),
                   # STDEV: STDEV(number 1, number 2, …, ignore_missing=0)
                   list("STDEV(x, y, z)", "double",
                        list(list(quote(mean(cl4Chk)),      277438.371),
                             list(quote(stats::sd(cl4Chk)), 163559.631),
                             list(quote(as.vector(cl4Chk)), apply(dtaFnC[, c("x", "y", "z")], 1, stats::sd)))),
                   # SUM: SUM(number 1, number 2, …, ignore_missing=0, min_valid=0)
                   list("SUM(x, y, z)", "double",
                        list(list(quote(mean(cl4Chk)),      480538.093),
                             list(quote(stats::sd(cl4Chk)), 283293.606),
                             list(quote(as.vector(cl4Chk)), rowSums(dtaFnC[, c("x", "y", "z")])))),
                   # TEXT: TEXT(number)
                   list("TEXT(ROUND(x, 3))", "character",
                        list(list(quote(as.vector(cl4Chk)), as.character(round(dtaFnC$x, 3))))),
                   # UNIF: UNIF(low, high)
                   list("UNIF()", "double",
                        list(list(quote(abs(mean(cl4Chk) - 0.5)                < 5e-2), TRUE),
                             list(quote(abs(stats::sd(cl4Chk) - sqrt(1 / 12))  < 5e-2), TRUE),
                             list(quote(any(cl4Chk < 0 | cl4Chk > 1)), FALSE))),
                   list("UNIF(0, 4)", "double",
                        list(list(quote(abs(mean(cl4Chk) - 2)                  < 5e-2), TRUE),
                             list(quote(abs(stats::sd(cl4Chk) - sqrt(16 / 12)) < 5e-2), TRUE),
                             list(quote(any(cl4Chk < 0 | cl4Chk > 4)), FALSE))),
                   # VALUE: VALUE(text)
                   list("VALUE(n)", "double",
                        list(list(quote(mean(cl4Chk, na.rm = TRUE)),      50.322581),
                             list(quote(stats::sd(cl4Chk, na.rm = TRUE)), 28.942317),
                             list(quote(as.vector(cl4Chk)), as.numeric(dtaFnC$n)))),
                   # VAR: VAR(number 1, number 2, …, ignore_missing=0)
                   list("VAR(x, y, z)", "double",
                        list(list(quote(mean(cl4Chk)),      103697051028.5),
                             list(quote(stats::sd(cl4Chk)),  94791537036.6),
                             list(quote(as.vector(cl4Chk)), apply(dtaFnC[, c("x", "y", "z")], 1, stats::var)))),
                   # VMADR: VMADR(variable, group_by=0)
                   list("VMADR(x)", "double",
                        list(list(quote(diff(cl4Chk)), rep(0, 999)),
                             list(quote(cl4Chk[1]), stats::median(abs(dtaFnC$x - stats::median(dtaFnC$x))) * 1.4826))),
                   # VMAD: VMAD(variable, group_by=0)
                   list("VMAD(x)", "double",
                        list(list(quote(diff(cl4Chk)), rep(0, 999)),
                             list(quote(cl4Chk[1]), stats::median(abs(dtaFnC$x - stats::median(dtaFnC$x)))))),
                   # VMAX: VMAX(variable, group_by=0)
                   list("VMAX(x)", "double",
                        list(list(quote(diff(cl4Chk)), rep(0, 999)),
                             list(quote(cl4Chk[1]), max(dtaFnC$x)))),
                   # VMEAN: VMEAN(variable, group_by=0)
                   list("VMEAN(x)", "double",
                        list(list(quote(diff(cl4Chk)), rep(0, 999)),
                             list(quote(cl4Chk[1]), mean(dtaFnC$x)))),
                   # VMED: VMED(variable, group_by=0)
                   list("VMED(x)", "double",
                        list(list(quote(diff(cl4Chk)), rep(0, 999)),
                             list(quote(cl4Chk[1]), stats::median(dtaFnC$x)))),
                   # VMIN: VMIN(variable, group_by=0)
                   list("VMIN(x)", "double",
                        list(list(quote(diff(cl4Chk)), rep(0, 999)),
                             list(quote(cl4Chk[1]), min(dtaFnC$x)))),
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
                             list(quote(cl4Chk[1]), stats::sd(dtaFnC$x) / sqrt(1000)))),
                   # VSTDEV: VSTDEV(variable, group_by=0)
                   list("VSTDEV(x)", "double",
                        list(list(quote(diff(cl4Chk)), rep(0, 999)),
                             list(quote(cl4Chk[1]), stats::sd(dtaFnC$x)))),
                   # VSUM: VSUM(variable, group_by=0)
                   list("VSUM(x)", "double",
                        list(list(quote(diff(cl4Chk)), rep(0, 999)),
                             list(quote(cl4Chk[1]), sum(dtaFnC$x)))),
                   # VVAR: VVAR(variable, group_by=0)
                   list("VVAR(x)", "double",
                        list(list(quote(diff(cl4Chk)), rep(0, 999)),
                             list(quote(cl4Chk[1]), stats::var(dtaFnC$x)))),
                   # Z: Z(variable, group_by=0)
                   list("Z(y)", "double",
                        list(list(quote(mean(cl4Chk)),      0),
                             list(quote(stats::sd(cl4Chk)), 1),
                             list(quote(as.vector(cl4Chk)), as.vector(scale(dtaFnC$y)))))
                   )

    for (crrFnc in jmvFnL) {
        cl4Chk <- compute_omv(dtaFnC, crrSyn = paste0("a = ", crrFnc[[1]]))$a
        expect_identical(attributes(cl4Chk), list(columnType = "Computed", formula = crrFnc[[1]], formulaMessage = ""))
        expect_type(cl4Chk, crrFnc[[2]])
        for (crrTst in crrFnc[[3]]) {
            expect_equal(eval(crrTst[[1]]), crrTst[[2]], tolerance = crrTol,
                         info = paste0(crrFnc[[1]], ": ", deparse(crrTst[[1]])))
        }
    }

    # test the conversion of SPSS functions into jamovi functions
                   # $CASENUM -> ROW() (no arguments)
    spsFnL <- list(list("$CASENUM", "ROW()", "integer",
                        list(list(quote(as.vector(cl4Chk)), seq(1000)))),
                   # ANY(…) -> IF(…)
                   list("ANY(m, 5, 7)", "IF(m == 5 or m == 7, 1, 0)", "double",
                        list(list(quote(as.vector(cl4Chk)), rowSums(vapply(c(5, 7), function(t) dtaFnC$m == t, logical(nrow(dtaFnC))))))),
                   # CFVAR(…) -> STDEV(…) / MEAN(…)
                   list("CFVAR(x, y)", "STDEV(x, y, ignore_missing = 1) / MEAN(x, y, ignore_missing = 1)", "double",
                        list(list(quote(as.vector(cl4Chk)),
                                  apply(dtaFnC[, c("x", "y")], 1, sd, na.rm = TRUE) /
                                  rowMeans(dtaFnC[, c("x", "y")], na.rm = TRUE)))),
                   list("CFVAR(m, z)", "STDEV(m, z, ignore_missing = 1) / MEAN(m, z, ignore_missing = 1)", "double",
                        list(list(quote(as.vector(cl4Chk)),
                                  apply(dtaFnC[, c("m", "z")], 1, sd, na.rm = TRUE) /
                                  rowMeans(dtaFnC[, c("m", "z")], na.rm = TRUE)))),
                   # CONCAT(…)	… + … + …
                   list("CONCAT(n, \"_\", s)", "n + \"_\" + s", "character",
                        list(list(quote(as.vector(cl4Chk)), sub("NA", "", paste0(dtaFnC$n, "_", dtaFnC$s), fixed = TRUE)))),
                   # LAG(…)	-> OFFSET(…)
                   list("LAG(x)",    "OFFSET(x, 1)", "double",
                        list(list(quote(mean(cl4Chk, na.rm = TRUE)),      -0.0074114216),
                             list(quote(stats::sd(cl4Chk, na.rm = TRUE)),  1.0084855123),
                             list(quote(as.vector(cl4Chk)), c(NA, dtaFnC$x[1:999])))),
                   list("LAG(x, 5)", "OFFSET(x, 5)", "double",
                        list(list(quote(mean(cl4Chk, na.rm = TRUE)),      -0.0090823874),
                             list(quote(stats::sd(cl4Chk, na.rm = TRUE)),  1.0082330412),
                             list(quote(as.vector(cl4Chk)), c(rep(NA, 5), dtaFnC$x[1:995])))),
                   # LG10(…) -> LOG10(…)
                   list("LG10(y)", "LOG10(y)", "double",
                        list(list(quote(mean(cl4Chk)),      -0.436632109282),
                             list(quote(stats::sd(cl4Chk)),  0.432586105901),
                             list(quote(as.vector(cl4Chk)), log10(dtaFnC$y)))),
                   # MEDIAN(…) -> MED(…)
                   list("MEDIAN(x, y, z)", "MED(x, y, z, ignore_missing = 1)", "double",
                        list(list(quote(as.vector(cl4Chk)), apply(dtaFnC[, c("x", "y", "z")], 1, stats::median)))),
                   list("MEDIAN(m, x)", "MED(m, x, ignore_missing = 1)", "double",
                        list(list(quote(as.vector(cl4Chk)), apply(dtaFnC[, c("m", "x")], 1, stats::median, na.rm = TRUE)))),
                   list("MEDIAN.2(m, x)", "MED(m, x, min_valid = 2)", "double",
                        list(list(quote(as.vector(cl4Chk)), ifelse(is.na(dtaFnC$m), NA, apply(dtaFnC[, c("m", "x")], 1, stats::median))))),
                   # MISSING(…) -> IFMISS(…, 1, 0)
                   list("MISSING(m)", "IFMISS(m, 1, 0)", "double",
                        list(list(quote(as.vector(cl4Chk)), as.numeric(is.na(dtaFnC$m))))),
                   # MOD(x, y)-> x % y
                   list("MOD(m, 3)", "m % 3", "double",
                        list(list(quote(as.vector(cl4Chk)), dtaFnC$m %% 3))),
                   list("MOD(-m, 3)", "-m % 3", "double",
                        list(list(quote(as.vector(cl4Chk)), -dtaFnC$m %% 3))),
                   # NMISS(a, b) -> 2 - COUNT(a, b) - (2 = number of arguments)
                   list("NMISS(d, l, m, x, y, z)", "6 - COUNT(d, l, m, x, y, z)", "integer",
                        list(list(quote(as.vector(cl4Chk)), as.integer(is.na(dtaFnC$m))))),
                   # NUMBER(x) -> VALUE(x)
                   list("NUMBER(n)", "VALUE(n)", "double",
                        list(list(quote(mean(cl4Chk, na.rm = TRUE)),      50.322581),
                             list(quote(stats::sd(cl4Chk, na.rm = TRUE)), 28.942317),
                             list(quote(as.vector(cl4Chk)), as.numeric(dtaFnC$n)))),
                   # NVALID(x, …) -> COUNT(x, …)
                   list("NVALID(d, l, m, x, y, z)", "COUNT(d, l, m, x, y, z)", "integer",
                        list(list(quote(as.vector(cl4Chk)), 5L + as.integer(!is.na(dtaFnC$m))))),
                   # RANGE(x, lo, hi, …) -> IF(x >= lo and x <= hi or …, 1, 0)
                   list("RANGE(m, 5, 6)", "IF(m >= 5 and m <= 6, 1, 0)", "double",
                        list(list(quote(as.vector(cl4Chk)), ifelse(is.na(dtaFnC$m), NA, as.numeric(dtaFnC$m %in% c(5, 6)))))),
                   list("RANGE(m, 5, 10, 15, 20)", "IF(m >= 5 and m <= 10 or m >= 15 and m <= 20, 1, 0)", "double",
                        list(list(quote(as.vector(cl4Chk)),
                                  ifelse(is.na(dtaFnC$m), NA, as.numeric(dtaFnC$m %in% c(seq(5, 10), seq(15, 20))))))),
                   # RND(m, i) -> INT(m / i + IF(m < 0, -0.5, 0.5)) * i
                   list("RND(m / 3)", "INT(m / 3 + IF(m / 3 < 0, -0.5, 0.5))", "double",
                        list(list(quote(as.vector(cl4Chk)), floor(dtaFnC$m / 3 + sign(dtaFnC$m / 3) * 0.5)))),
                   list("RND(m, 3)",  "INT(m / 3 + IF(m < 0, -0.5, 0.5)) * 3", "double",
                        list(list(quote(as.vector(cl4Chk)), floor(dtaFnC$m / 3 + sign(dtaFnC$m) * 0.5) * 3))),
                   # RV.BETA() -> BETA()
                   list("RV.BETA()", "BETA()", "double",
                        list(list(quote(abs(median(cl4Chk) -    0.5)          < 5e-2), TRUE),
                             list(quote(abs(mean(cl4Chk) -      0.5)          < 5e-2), TRUE),
                             list(quote(abs(stats::sd(cl4Chk) - sqrt(1 / 12)) < 5e-2), TRUE))),
                   list("RV.BETA(2, 2)", "BETA(2, 2)", "double",
                        list(list(quote(abs(median(cl4Chk) -    0.5)          < 5e-2), TRUE),
                             list(quote(abs(mean(cl4Chk) -      0.5)          < 5e-2), TRUE),
                             list(quote(abs(stats::sd(cl4Chk) - sqrt(1 / 20)) < 5e-2), TRUE))),
                   # RV.GAMMA() -> GAMMA()
                   list("RV.GAMMA()", "GAMMA()", "double",
                        list(list(quote(abs(mean(cl4Chk)       -  1) < 0.5), TRUE),
                             list(quote(abs(stats::var(cl4Chk) -  1) <   1), TRUE))),
                   list("RV.GAMMA(2, 3)", "GAMMA(2, 3)", "double",
                        list(list(quote(abs(mean(cl4Chk)       -  6) < 0.5), TRUE),
                             list(quote(abs(stats::var(cl4Chk) - 18) <   6), TRUE))),
                   # RV.NORMAL() -> NORM()
                   list("RV.NORMAL()", "NORM()", "double",
                        list(list(quote(abs(mean(cl4Chk))          < 2e-1), TRUE),
                             list(quote(abs(stats::sd(cl4Chk) - 1) < 2e-1), TRUE))),
                   list("RV.NORMAL(1, 4)", "NORM(1, 4)", "double",
                        list(list(quote(abs(mean(cl4Chk) -      1) < 2e-1), TRUE),
                             list(quote(abs(stats::sd(cl4Chk) - 4) < 2e-1), TRUE))),
                   # RV.UNIFORM() -> UNIF()
                   list("RV.UNIFORM()", "UNIF()", "double",
                        list(list(quote(abs(mean(cl4Chk) - 0.5)                < 5e-2), TRUE),
                             list(quote(abs(stats::sd(cl4Chk) - sqrt(1 / 12))  < 5e-2), TRUE),
                             list(quote(any(cl4Chk < 0 | cl4Chk < 0)), FALSE))),
                   list("RV.UNIFORM(0, 4)", "UNIF(0, 4)", "double",
                        list(list(quote(abs(mean(cl4Chk) - 2)                  < 5e-2), TRUE),
                             list(quote(abs(stats::sd(cl4Chk) - sqrt(16 / 12)) < 5e-2), TRUE),
                             list(quote(any(cl4Chk < 0 | cl4Chk < 0)), FALSE))),
                   # SD(…) ->	STDEV(…)
                   list("SD(x, y, z)", "STDEV(x, y, z, ignore_missing = 1)", "double",
                        list(list(quote(mean(cl4Chk)),      277438.371),
                             list(quote(stats::sd(cl4Chk)), 163559.631),
                             list(quote(as.vector(cl4Chk)), apply(dtaFnC[, c("x", "y", "z")], 1, stats::sd)))),
                   # STRING(x) -> TEXT(x)
                   list("STRING(m)", "TEXT(m)", "character",
                        list(list(quote(as.vector(cl4Chk)), as.character(dtaFnC$m)))),
                   # SYSMIS(…) -> IFMISS(…, 1, 0)
                   list("MISSING(m)", "IFMISS(m, 1, 0)", "double",
                        list(list(quote(as.vector(cl4Chk)), as.numeric(is.na(dtaFnC$m))))),
                   # TRUNC(…) -> INT(…)
                   list("TRUNC(x)", "INT(x)", "double",
                        list(list(quote(as.vector(cl4Chk)), as.numeric(as.integer(dtaFnC$x))))),
                   list("TRUNC(x / 2)", "INT(x / 2)", "double",
                        list(list(quote(as.vector(cl4Chk)), as.numeric(as.integer(dtaFnC$x / 2))))),
                   # VARIANCE(…) -> VAR(…)
                   list("VARIANCE(x, y, z)", "VAR(x, y, z, ignore_missing = 1)", "double",
                        list(list(quote(mean(cl4Chk)),      103697051028.5),
                             list(quote(stats::sd(cl4Chk)),  94791537036.6),
                             list(quote(as.vector(cl4Chk)), apply(dtaFnC[, c("x", "y", "z")], 1, stats::var))))
                   )

    for (crrFnc in spsFnL) {
        cl4Chk <- compute_omv(dtaFnC, crrSyn = paste0("COMPUTE a = ", crrFnc[[1]], "."))$a
        expect_identical(attributes(cl4Chk), list(columnType = "Computed", formula = crrFnc[[2]], formulaMessage = ""))
        expect_type(cl4Chk, crrFnc[[3]])
        for (crrTst in crrFnc[[4]]) {
            expect_equal(eval(crrTst[[1]]), crrTst[[2]], tolerance = crrTol,
                         info = paste0(crrFnc[[1]], ": ", deparse(crrTst[[1]])))
        }
    }

    expect_error(cmpPrs("a; b", TRUE, names(dtaInp), fcnEnv, "COMPUTE d = a; b."), "exactly one term")
    expect_error(cmpPrs("ABS(1)(2)", FALSE, names(dtaInp), fcnEnv, "d = ABS(1)(2)"), "Only named functions")
    expect_error(fcnEnv$RANGE(c(1, 2, 3, 4)), "RANGE requires pairs")
    expect_error(cmpOne(dtaInp, "COMPUTE d = CONCAT()."), "incorrect length")
    expect_error(cmpOne(dtaInp, "COMPUTE d = RANGE(a, 1)."), "could not be evaluated.*RANGE requires pairs")
    expect_error(cmpOne(dtaInp, "COMPUTE d = RANGE(a, 1)."), "could not be evaluated.*RANGE requires pairs")
    expect_error(cmpOne(dtaInp, "COMPUTE c = zz + 1."), "not contained in the data")
    expect_error(cmpOne(dtaInp, "COMPUTE c = a TO zz."), "invalid")
    expect_error(cmpOne(dtaInp, "COMPUTE c = SYSTEM('ls')."), "unknown or not implemented")
    expect_error(cmpOne(dtaInp, "COMPUTE c = CDF.PARETO(a, 1, 2)."), "unknown or not implemented")
    expect_error(cmpOne(dtaInp, "COMPUTE c = a +* b."), "could not be parsed")
    expect_error(cmpOne(dtaInp, "COMPUTE c."), "target = expression")
    expect_error(cmpOne(dtaInp, "COMPUTE c = a[1]."), "unknown or not implemented")
    expect_error(compute_omv(dtaInp), "requires giving at least one command")
    expect_error(compute_omv(dtaInp, crrSyn = "c = a", fleInp = "x.omv"), "Please use the argument dtaInp")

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
