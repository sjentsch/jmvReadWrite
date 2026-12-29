test_that("calculate_vars_omv works", {
    dtaInp <- data.frame(v = c(-1, 1, 5, 10, 1, 3, 5, 6, 9, NA))

    crrSyn <- c("DO IF (v < 3).", "COMPUTE g = 1.", "ELSE IF (v < 8).", "COMPUTE g = 2.", "ELSE.", "COMPUTE g = 3.", "END IF.")
    df4Chk <- calculate_vars_omv(dtaInp, crrSyn = crrSyn)
    expect_identical(df4Chk$g, c(1, 1, 2, 3, 1, 2, 2, 2, 3, NA))
    expect_identical(df4Chk$v, dtaInp$v)
    expect_identical(calculate_vars_omv(dtaInp, crrSyn = "DO IF (v <= 3).\n  COMPUTE g = 1.\nELSE.\n  COMPUTE g = 0.\nEND IF.")$g,
                     c(1, 1, 0, 0, 1, 1, 0, 0, 0, NA))
    expect_identical(calculate_vars_omv(dtaInp, crrSyn = c("DO IF (v > 4).", "COMPUTE w = v * 2.", "END IF."))$w,
                     c(NA, NA, 10, 20, NA, NA, 10, 12, 18, NA))
    expect_identical(calculate_vars_omv(dtaInp, crrSyn = c("DO IF (v > 4).", "COMPUTE v = 0.", "END IF."))$v,
                     c(-1, 1, 0, 0, 1, 3, 0, 0, 0, NA))

    crrSyn <- c("DO IF (v > 0).", "  DO IF (v > 6).", "    COMPUTE h = 2.", "  ELSE.", "    COMPUTE h = 1.", "  END IF.",
                "ELSE.", "  COMPUTE h = 0.", "END IF.")
    expect_identical(calculate_vars_omv(dtaInp, crrSyn = crrSyn)$h, c(0, 1, 1, 2, 1, 1, 1, 1, 2, NA))

    expect_identical(calculate_vars_omv(dtaInp, crrSyn = c("DO IF (v > 4).", "RECODE v (5 = 50).", "END IF."))$v,
                     c(-1, 1, 50, 10, 1, 3, 50, 6, 9, NA))
    expect_identical(calculate_vars_omv(dtaInp, crrSyn = c("DO IF (v > 4).", "RECODE v (LO THRU 7 = 1) (ELSE = 2) INTO k.", "END IF."))$k,
                     c(NA, NA, 1, 2, NA, NA, 1, 1, 2, NA))
    expect_identical(as.vector(calculate_vars_omv(dtaInp, crrSyn = "IF (v > 4) w = v * 2.")$w),
                     c(NA, NA, 10, 20, NA, NA, 10, 12, 18, NA))
    expect_identical(calculate_vars_omv(dtaInp, crrSyn = c("DO IF (v > 4).", "IF (v < 8) w = 1.", "END IF."))$w,
                     c(NA, NA, 1, NA, NA, NA, 1, 1, NA, NA))
    expect_identical(as.vector(calculate_vars_omv(dtaInp, crrSyn = "* a comment that isn't a command.\nCOMPUTE w = v + 1.\nEXECUTE.")$w),
                     c(0, 2, 6, 11, 2, 4, 6, 7, 10, NA))

    crrSyn <- c("DO IF (v < 8).", "  DO IF (v > 2).", "    RECODE v (3 THRU 5 = 1) (6 THRU 7 = 2) INTO k.", "  END IF.", "END IF.")
    df4Chk <- calculate_vars_omv(dtaInp, crrSyn = crrSyn)
    expect_identical(as.numeric(df4Chk$k), c(NA, NA, 1, NA, NA, 1, 1, 2, NA, NA))
    expect_identical(attr(df4Chk$k, "columnType"), "Recoded")
    frmLst <- unlist(attr(df4Chk, "transforms")[[1]]$formula)
    expect_length(frmLst, 5)
    expect_true(all(grepl(" and \\(v < 8\\) and \\(v > 2\\)$", frmLst[c(1, 3)])))
    expect_identical(frmLst[c(2, 4, 5)], c("1", "2", "NA"))

    expect_error(calculate_vars_omv(dtaInp, crrSyn = c("DO IF (v > 1).", "COMPUTE w = 1.")), "without a corresponding END IF")
    expect_error(calculate_vars_omv(dtaInp, crrSyn = "END IF."), "without a preceding DO IF")
    expect_error(calculate_vars_omv(dtaInp, crrSyn = "ELSE."), "without a preceding DO IF")
    expect_error(calculate_vars_omv(dtaInp, crrSyn = "SORT CASES BY v."), "neither a supported SPSS-command")
    expect_error(calculate_vars_omv(dtaInp, crrSyn = "IF v > 1 w = 2."), "enclosed in parentheses")
    expect_error(calculate_vars_omv(dtaInp = dtaInp), "requires giving SPSS-syntax")

    df4Chk <- calculate_vars_omv(dtaInp, crrSyn = c("w = v * 2", "k = w + 1"))
    expect_identical(as.vector(df4Chk$k), c(-1, 3, 11, 21, 3, 7, 11, 13, 19, NA))
    expect_identical(attr(df4Chk$w, "formula"), "v * 2")
    expect_error(calculate_vars_omv(dtaInp, crrSyn = c("COMPUTE w = 1.", "k = w + 1")), "mixes SPSS-commands and jamovi-syntax")
    expect_error(calculate_vars_omv(dtaInp, crrSyn = c("COMPUTE w = 1.", "COMPUTE k = SYSTEM(v).")), "unknown or not implemented")
    expect_error(calculate_vars_omv(dtaInp, crrSyn = c("COMPUTE w = 1.", "COMPUTE k = zz.")), "not contained in the data")
    expect_error(calculate_vars_omv(dtaInp, crrSyn = c("DO IF (zz > 1).", "COMPUTE k = 1.", "END IF.")), "not contained in the data")
    expect_identical(as.vector(calculate_vars_omv(dtaInp, crrSyn = "COMPUTE w = v + 1.\nRECODE w (2 = 0) (ELSE = COPY) INTO k.\nCOMPUTE m = k + w.")$m),
                     c(0, 2, 12, 22, 2, 8, 12, 14, 20, NA))

    crrSyn <- c("DO IF (Adverts < 100).", "COMPUTE SalesGrp = 1.", "ELSE IF (Adverts < 500).", "COMPUTE SalesGrp = 2.",
                "ELSE.", "COMPUTE SalesGrp = 3.", "END IF.")
    df4Chk <- calculate_vars_omv(dtaInp = jmvReadWrite::AlbumSales, crrSyn = crrSyn)
    expect_s3_class(df4Chk, "data.frame")
    advVal <- jmvReadWrite::AlbumSales$Adverts
    expect_identical(as.vector(df4Chk$SalesGrp)[!is.na(advVal)], ifelse(advVal < 100, 1, ifelse(advVal < 500, 2, 3))[!is.na(advVal)])

    # check that calculate_vars_omv stores RECODE in DO IF-structures as Transformed variable
    crrSyn <- c("DO IF (v < 5).", "  RECODE v (LO THRU 2 = 1) (3 THRU 4 = 2) INTO k.", "ELSE IF (v >= 5).",
                "  RECODE v (5 THRU 7 = 3) (8 THRU HI = 4) INTO k.", "END IF.")
    df4Chk <- calculate_vars_omv(dtaInp, crrSyn = crrSyn)
    expect_identical(as.vector(df4Chk$k), c(1, 1, 3, 4, 1, 2, 3, 3, 4, NA))
    expect_identical(attr(df4Chk$k, "columnType"), "Recoded")
    trfLst <- attr(df4Chk, "transforms")
    expect_length(trfLst, 1)
    frmLst <- unlist(trfLst[[1]]$formula)
    expect_length(frmLst, 9)
    expect_identical(sub(" and v [<>=]+ 5$", "", frmLst[c(1, 3, 5, 7)]), c("<= 2", "<= 4", ">= 5 and $source <= 7", ">= 8"))
    expect_identical(frmLst[c(2, 4, 6, 8, 9)], c("1", "2", "3", "4", "NA"))
    expect_identical(attr(df4Chk$k, "transform"), trfLst[[1]]$id)
    expect_identical(attr(df4Chk$k, "parentId"), attr(df4Chk$v, "id"))

    # check handling of syntax that results in complex transformations (should issue a warning and enforce the
    # the transformation be stored as Data variables, unless frcXfm is set)
    df4Chk <- calculate_vars_omv(dtaInp, crrSyn = c("COMPUTE k = 0.", crrSyn))
    expect_null(attr(df4Chk, "transforms"))
    crrSyn <- c("DO IF (v < 5).", paste0("RECODE v ", paste0("(", 1:101, " = ", 101:201, ")", collapse = " "), " INTO k."), "END IF.")
    expect_warning(df4Chk <- calculate_vars_omv(dtaInp, crrSyn = crrSyn), "frcXfm")
    expect_null(attr(df4Chk, "transforms"))
    expect_no_warning(df4Chk <- calculate_vars_omv(dtaInp, crrSyn = crrSyn, frcXfm = TRUE))
    expect_length(attr(df4Chk, "transforms"), 1)

    expect_error(calculate_vars_omv(fleInp = tempfile(fileext = ".omv"), crrSyn = crrSyn),
                 regexp = "Please use the argument dtaInp instead of fleInp\\.")
})
