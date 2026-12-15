test_that("stored NF3 scores identify a convention without changing the input", {
  dat <- data.frame(Q100 = c(2, 5, -98, -99), sad = c(2, 5, 1, NA),
                    Q111 = c(3, 4, 5, NA), intMem = c(3, 4, 5, NA),
                    Q223 = c(7, 5, -98, -99), impulsivity = c(1, 3, 1, NA),
                    Q226 = c(10, 0, -98, -99), QOL = c(10, 0, NA, NA))
  original <- dat
  result <- audit_nf_scores(dat)

  expect_identical(dat, original)
  expect_identical(result$status, "correct")
  expect_identical(result$input_coding, "agreement")
  expect_identical(result$scales$input_coding, c(NA, NA, "agreement", NA))
  expect_equal(result$scales$n_compared, c(3, 3, 3, 2))
  expect_equal(nrow(result$mismatches), 0)

  standardized <- transform(dat, Q223 = c(1, 3, -98, -99))
  expect_identical(audit_nf_scores(standardized)$input_coding, "higher_is_worse")
  expect_identical(audit_nf_scores(dat, scales = c("sad", "intMem"))$input_coding,
                   NA_character_)
})

test_that("the audit reports value and missingness mismatches and supports rounding", {
  dat <- data.frame(Q100 = c(2, 2, 5, NA), Q102 = c(2, 2, NA, NA),
                    Q42 = c(3, 3, NA, NA), sad = c(2.33, 6, NA, 4))
  expect_equal(audit_nf_scores(dat)$mismatches$row, 1:4)

  result <- audit_nf_scores(dat, tolerance = 0.005 + 1e-8)
  expect_identical(result$status, "incorrect")
  expect_equal(result$mismatches$row, 2:4)
  expect_equal(result$mismatches$agreement, c(7 / 3, 5, NA))
  expect_equal(result$mismatches$higher_is_worse, c(7 / 3, 5, NA))
})

test_that("different row conventions and within-row conflicts are distinguishable", {
  dat <- data.frame(Q223 = c(7, 1), impulsivity = c(1, 1))
  result <- audit_nf_scores(dat)
  expect_identical(result$status, "mixed")
  expect_identical(result$input_coding, NA_character_)
  expect_equal(result$scales$n_agreement, 1)
  expect_equal(result$scales$n_higher_is_worse, 1)

  dat <- transform(dat, Q204 = 7, socSup = 7)
  result <- audit_nf_scores(dat)
  expect_identical(result$status, "incorrect")
  expect_equal(result$mismatches$row, c(1L, 1L))
  expect_equal(result$mismatches$scale, c("impulsivity", "socSup"))
})

test_that("mixed versions follow package item keys and report unavailable comparisons", {
  dat <- data.frame(Ver_10 = c("NF2.1", "3.1", "unknown"),
                    Q10 = c(7, NA, NA), Q34 = c(NA, 3, NA),
                    Q3 = c(5, 7, NA), Q111 = c(1, 2, NA))
  scored <- score_all(dat, input_coding = "agreement")
  result <- audit_nf_scores(scored)
  expect_identical(result$status, "correct")
  expect_identical(result$input_coding, "agreement")
  expect_equal(scored$intAvoid, c(1, 3, NA))
  expect_equal(scored$ona, c(3, 2.5, NA))

  subset <- data.frame(Q100 = c(2, NA), sad = c(2, NA), intMem = c(5, NA))
  result <- audit_nf_scores(subset)
  expect_identical(result$status, "unverifiable")
  expect_equal(result$scales$n_unchecked, c(0, 1))
  expect_setequal(result$scales$missing_items[[2]], intMem.names.nf3)
  expect_identical(audit_nf_scores(subset[FALSE, ])$status, "unverifiable")
  expect_identical(audit_nf_scores(transform(subset, Ver_10 = "unknown"))$status,
                   "unverifiable")

  nf2 <- data.frame(Q10 = 7, internal = 1)
  expect_identical(audit_nf_scores(nf2, version = "2")$input_coding, "agreement")
})
