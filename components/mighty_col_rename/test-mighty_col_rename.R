test_that("renames source_column to column in place", {
  comp <- mighty.component::get_test_component(
    component = "mighty_col_rename.mustache",
    params = list(
      domain = "adlb",
      column = "SRCSEQ",
      source_column = "LBSEQ"
    )
  )

  adlb <- data.frame(
    USUBJID = c("01", "01", "02"),
    LBSEQ = c(1L, 2L, NA),
    PARAMCD = c("ALT", "AST", "ALT")
  )
  comp$assign("adlb", adlb)

  comp$eval()

  result <- comp$get("adlb")
  expected <- data.frame(
    USUBJID = c("01", "01", "02"),
    SRCSEQ = c(1L, 2L, NA),
    PARAMCD = c("ALT", "AST", "ALT")
  )

  expect_equal(result, expected)
})

test_that("existing column: errors on duplicate names", {
  # mighty does not select column into the domain before this component runs;
  # this test records the template's behavior if it ever does
  comp <- mighty.component::get_test_component(
    component = "mighty_col_rename.mustache",
    params = list(
      domain = "adlb",
      column = "SRCSEQ",
      source_column = "LBSEQ"
    ),
    check_coverage = FALSE
  )

  adlb <- data.frame(
    USUBJID = c("01", "02"),
    SRCSEQ = c(99L, 99L),
    LBSEQ = c(1L, 2L)
  )
  comp$assign("adlb", adlb)

  expect_error(
    comp$eval(),
    class = "vctrs_error_names_must_be_unique"
  )
})

test_that("missing source_column: errors instead of silently dropping column", {
  comp <- mighty.component::get_test_component(
    component = "mighty_col_rename.mustache",
    params = list(
      domain = "adlb",
      column = "SRCSEQ",
      source_column = "LBSEQ"
    ),
    check_coverage = FALSE
  )

  adlb <- data.frame(
    USUBJID = c("01", "02"),
    PARAMCD = c("ALT", "AST")
  )
  comp$assign("adlb", adlb)

  expect_error(
    comp$eval(),
    class = "vctrs_error_subscript_oob"
  )
})

test_that("tags: column type, depends on source column, outputs column", {
  comp <- mighty.component::get_test_component(
    component = "mighty_col_rename.mustache",
    params = list(domain = "adlb", column = "SRCSEQ", source_column = "LBSEQ"),
    check_coverage = FALSE
  )
  expect_equal(comp$type, "column")
  expect_equal(comp$depends, data.frame(domain = "adlb", column = "LBSEQ"))
  expect_equal(comp$outputs, "SRCSEQ")
})

test_that("tags: origin is Predecessor, method names the renamed column", {
  comp <- mighty.component::get_test_component(
    component = "mighty_col_rename.mustache",
    params = list(domain = "adlb", column = "SRCSEQ", source_column = "LBSEQ"),
    check_coverage = FALSE
  )
  expect_equal(comp$origin, "Predecessor")
  expect_equal(comp$method, "Renamed from LBSEQ in the base domain")
})
