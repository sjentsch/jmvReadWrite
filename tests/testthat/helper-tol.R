adjTol <- function() {
    if (isTRUE(capabilities("long.double"))) testthat_tolerance() else 1e-6
}
