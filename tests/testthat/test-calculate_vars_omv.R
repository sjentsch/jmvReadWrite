test_that("calculate_vars_omv works", {
    dtaInp <- data.frame(v = c(1, 5, 10, NA))

    crrSyn <- c("DO IF (v < 3).", "COMPUTE g = 1.", "ELSE IF (v < 8).", "COMPUTE g = 2.", "ELSE.", "COMPUTE g = 3.", "END IF.")
    df4Chk <- calculate_vars_omv(dtaInp, crrSyn = crrSyn)
    expect_identical(df4Chk$g, c(1, 2, 3, NA))
    expect_identical(df4Chk$v, dtaInp$v)
    expect_identical(calculate_vars_omv(dtaInp, crrSyn = "DO IF (v < 3).\n  COMPUTE g = 1.\nELSE.\n  COMPUTE g = 0.\nEND IF.")$g,
                     c(1, 0, 0, NA))
    expect_identical(calculate_vars_omv(dtaInp, crrSyn = c("DO IF (v > 4).", "COMPUTE w = v * 2.", "END IF."))$w, c(NA, 10, 20, NA))
    expect_identical(calculate_vars_omv(dtaInp, crrSyn = c("DO IF (v > 4).", "COMPUTE v = 0.", "END IF."))$v, c(1, 0, 0, NA))

    crrSyn <- c("DO IF (v > 0).", "  DO IF (v > 6).", "    COMPUTE h = 2.", "  ELSE.", "    COMPUTE h = 1.", "  END IF.",
                "ELSE.", "  COMPUTE h = 0.", "END IF.")
    expect_identical(calculate_vars_omv(dtaInp, crrSyn = crrSyn)$h, c(1, 1, 2, NA))
    expect_identical(calculate_vars_omv(data.frame(v = c(-1, 5, 10)), crrSyn = crrSyn)$h, c(0, 1, 2))

    expect_identical(calculate_vars_omv(dtaInp, crrSyn = c("DO IF (v > 4).", "RECODE v (5 = 50).", "END IF."))$v, c(1, 50, 10, NA))
    df4Chk <- calculate_vars_omv(dtaInp, crrSyn = c("DO IF (v > 4).", "RECODE v (LO THRU 7 = 1) (ELSE = 2) INTO k.", "END IF."))
    expect_identical(df4Chk$k, c(NA, 1, 2, NA))
    expect_identical(as.numeric(calculate_vars_omv(dtaInp, crrSyn = "IF (v > 4) w = v * 2.")$w), c(NA, 10, 20, NA))
    expect_identical(calculate_vars_omv(dtaInp, crrSyn = c("DO IF (v > 4).", "IF (v < 8) w = 1.", "END IF."))$w, c(NA, 1, NA, NA))
    expect_identical(as.numeric(calculate_vars_omv(dtaInp, crrSyn = "* a comment that isn't a command.\nCOMPUTE w = v + 1.\nEXECUTE.")$w),
                     c(2, 6, 11, NA))

    expect_error(calculate_vars_omv(dtaInp, crrSyn = c("DO IF (v > 1).", "COMPUTE w = 1.")), "without a corresponding END IF")
    expect_error(calculate_vars_omv(dtaInp, crrSyn = "END IF."), "without a preceding DO IF")
    expect_error(calculate_vars_omv(dtaInp, crrSyn = "ELSE."), "without a preceding DO IF")
    expect_error(calculate_vars_omv(dtaInp, crrSyn = "SORT CASES BY v."), "neither a supported SPSS-command")
    expect_error(calculate_vars_omv(dtaInp, crrSyn = "IF v > 1 w = 2."), "enclosed in parentheses")
    expect_error(calculate_vars_omv(dtaInp = dtaInp), "requires giving SPSS-syntax")

    df4Chk <- calculate_vars_omv(dtaInp, crrSyn = c("w = v * 2", "k = w + 1"))
    expect_identical(as.numeric(df4Chk$k), c(3, 11, 21, NA))
    expect_identical(attr(df4Chk$w, "formula"), "v * 2")
    expect_error(calculate_vars_omv(dtaInp, crrSyn = c("COMPUTE w = 1.", "k = w + 1")), "mixes SPSS-commands and jamovi-syntax")
    expect_error(calculate_vars_omv(dtaInp, crrSyn = c("COMPUTE w = 1.", "COMPUTE k = SYSTEM(v).")), "unknown or not implemented")
    expect_error(calculate_vars_omv(dtaInp, crrSyn = c("COMPUTE w = 1.", "COMPUTE k = zz.")), "not contained in the data")
    expect_error(calculate_vars_omv(dtaInp, crrSyn = c("DO IF (zz > 1).", "COMPUTE k = 1.", "END IF.")), "not contained in the data")
    expect_identical(as.numeric(calculate_vars_omv(dtaInp, crrSyn = "COMPUTE w = v + 1.\nRECODE w (2 = 0) (ELSE = COPY) INTO k.\nCOMPUTE m = k + w.")$m),
                     c(2, 12, 22, NA))

    crrSyn <- c("DO IF (Adverts < 100).", "COMPUTE SalesGrp = 1.", "ELSE IF (Adverts < 500).", "COMPUTE SalesGrp = 2.",
                "ELSE.", "COMPUTE SalesGrp = 3.", "END IF.")
    df4Chk <- calculate_vars_omv(dtaInp = jmvReadWrite::AlbumSales, crrSyn = crrSyn)
    expect_s3_class(df4Chk, "data.frame")
    advVal <- jmvReadWrite::AlbumSales$Adverts
    expect_identical(as.numeric(df4Chk$SalesGrp)[!is.na(advVal)], ifelse(advVal < 100, 1, ifelse(advVal < 500, 2, 3))[!is.na(advVal)])

    expect_error(calculate_vars_omv(fleInp = tempfile(fileext = ".omv"), crrSyn = crrSyn),
                 regexp = "Please use the argument dtaInp instead of fleInp\\.")
})
