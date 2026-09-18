library(testthat)
library(rjd3highfreq)

correct_java <- check_java_version(silent = TRUE)

if (correct_java) {
    test_check("rjd3highfreq")
} else {
    message("Java 21 or newer is not available; tests skipped.")
}
