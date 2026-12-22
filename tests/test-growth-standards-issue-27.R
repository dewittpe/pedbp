# Regression tests for https://github.com/dewittpe/pedbp/issues/27
#
# Run with: Rscript tests/test-growth-standards-issue-27.R
# These assertions describe the fixed behavior. They fail on pedbp 2.1.0,
# documenting the original missing-input and WHO lookup defects.

library(pedbp)

failures <- character()
check <- function(label, condition) {
  if (!isTRUE(condition)) {
    failures <<- c(failures, label)
  }
}
near <- function(actual, expected, tolerance = 1e-4) {
  length(actual) == 1L && is.finite(actual) &&
    abs(actual - expected) <= tolerance
}

# All public growth-standard functions use cppPGSF1(). The lookup variable is
# age for the first five metrics and length/height for the last two. Valid
# inputs here are within both the CDC and WHO reference ranges.
# In 2.1.0, z_weight_for_age(10, 1, NA, "WHO") is 9.1286415, the same as age 0;
# z_weight_for_length(9, 1, NA, "WHO") is 11.3936256, the same as 45 cm.
cases <- data.frame(
  metric = c("bmi_for_age", "head_circumference_for_age", "height_for_age",
             "length_for_age", "weight_for_age", "weight_for_height",
             "weight_for_length"),
  lookup = c("age", "age", "age", "age", "age", "height", "length"),
  x = c(36, 12, 100, 12, 36, 100, 70),
  measurement = c(16, 46, 110, 75, 12, 16, 8),
  stringsAsFactors = FALSE
)

for (i in seq_len(nrow(cases))) {
  for (source in c("WHO", "CDC")) {
    for (method in c("z", "p", "q")) {
      fun <- get(paste0(method, "_", cases$metric[i]), mode = "function")
      value_arg <- if (method == "q") "p" else "q"
      value <- if (method == "q") 0.5 else cases$measurement[i]
      args <- list(male = 1L, source = source)
      args[[value_arg]] <- value
      args[[cases$lookup[i]]] <- cases$x[i]
      baseline <- do.call(fun, args)
      label <- paste(source, method, cases$metric[i])
      check(paste(label, "valid baseline"),
            length(baseline) == 1L && is.finite(baseline))

      # In 2.1.0, NA/NaN bypassed the range checks and the binary search used
      # the first LMS row. Both missing representations must return NA.
      for (missing_x in list(NA_real_, NaN)) {
        args[[cases$lookup[i]]] <- missing_x
        actual <- do.call(fun, args)
        check(paste(label, "missing lookup", if (is.nan(missing_x)) "NaN" else "NA"),
              length(actual) == 1L && is.na(actual))
      }
    }
  }
}

# A missing element must not change the result for another child in the same
# vector. Missing q/p already propagates; these checks keep that behavior.
for (source in c("WHO", "CDC")) {
  scalar <- z_weight_for_age(10, male = 1, age = 12, source = source)
  mixed <- z_weight_for_age(c(10, 10), male = 1,
                            age = c(12, NA_real_), source = source)
  check(paste(source, "mixed vector"),
        length(mixed) == 2L && near(mixed[1], scalar, 1e-12) && is.na(mixed[2]))
  check(paste(source, "missing measurement"),
        is.na(z_weight_for_age(NA_real_, 1, 12, source)) &&
          is.na(p_weight_for_age(NA_real_, 1, 12, source)) &&
          is.na(q_weight_for_age(NA_real_, 1, 12, source)))
}

# WHO Anthro converts months to days with 30.4375 days per month and rounds to
# the nearest whole day. Thus 24 months is day 731, not day 730. The issue's
# reference values below are rounded to four decimals. Pedbp 2.1.0 gave
# -2.1285 and -1.2005, respectively, because it selects the day-730 row.
check("WHO length-for-age at 24 months",
      near(z_length_for_age(81.3, 1, 24, "WHO"), -1.9075, 5e-4))
check("WHO BMI-for-age at 24 months",
      near(z_bmi_for_age(9.5 / 0.813^2, 1, 24, "WHO"), -1.4406, 5e-4))
check("WHO final daily age rounds into range",
      near(z_length_for_age(110, 1, 60.98, "WHO"),
           z_length_for_age(110, 1, 1856 / 30.4375, "WHO"), 1e-12))

# WHO weight-for-length/height needs interpolation between adjacent 0.1 cm
# LMS rows when a measurement has two decimals. In 2.1.0, 70.05 cm took the
# 70.0 cm row and yields -0.6314; the issue's WHO result is about -0.6480.
check("WHO weight-for-length at 70.05 cm",
      near(z_weight_for_length(8, 1, 70.05, "WHO"), -0.6480, 5e-4))
who_height_median <- q_weight_for_height(0.5, 1, c(100, 100.1), "WHO")
check("WHO weight-for-height median at 100.05 cm",
      near(q_weight_for_height(0.5, 1, 100.05, "WHO"),
           mean(who_height_median), 1e-8))

# Issue #27 also notes WHO's restricted LMS method beyond +/-3 SD. This is a
# separate API decision; no assertion is made here for an unspecified option.

if (length(failures)) {
  cat("Issue #27 regression failures:\n  - ",
      paste(failures, collapse = "\n  - "), "\n", sep = "")
  stop(length(failures), " issue #27 assertions failed", call. = FALSE)
}
cat("Issue #27 regression tests passed\n")
