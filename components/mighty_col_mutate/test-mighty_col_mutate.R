test_that("copies source_column into a new last column, keeps source", {
  comp <- mighty.component::get_test_component(
    component = "mighty_col_mutate.mustache",
    params = list(
      domain = "adlb",
      column = "AVAL",
      source_column = "LBSTRESN"
    )
  )

  adlb <- data.frame(
    USUBJID = c("01", "01", "02"),
    PARAMCD = c("ALT", "AST", "ALT"),
    LBSTRESN = c(1.5, NA, 3)
  )
  comp$assign("adlb", adlb)

  comp$eval()

  result <- comp$get("adlb")
  expected <- data.frame(
    USUBJID = c("01", "01", "02"),
    PARAMCD = c("ALT", "AST", "ALT"),
    LBSTRESN = c(1.5, NA, 3),
    AVAL = c(1.5, NA, 3)
  )

  expect_equal(result, expected)
})

test_that("existing column is overwritten in place", {
  comp <- mighty.component::get_test_component(
    component = "mighty_col_mutate.mustache",
    params = list(
      domain = "adlb",
      column = "AVAL",
      source_column = "LBSTRESN"
    )
  )

  adlb <- data.frame(
    USUBJID = c("01", "02"),
    AVAL = c(99, 99),
    LBSTRESN = c(1.5, NA)
  )
  comp$assign("adlb", adlb)

  comp$eval()

  result <- comp$get("adlb")
  expected <- data.frame(
    USUBJID = c("01", "02"),
    AVAL = c(1.5, NA),
    LBSTRESN = c(1.5, NA)
  )

  expect_equal(result, expected)
})

test_that("tags: column type, depends on source column, outputs column", {
  comp <- mighty.component::get_test_component(
    component = "mighty_col_mutate.mustache",
    params = list(domain = "adlb", column = "AVAL", source_column = "LBSTRESN"),
    check_coverage = FALSE
  )
  expect_equal(comp$type, "column")
  expect_equal(comp$depends, data.frame(domain = "adlb", column = "LBSTRESN"))
  expect_equal(comp$outputs, "AVAL")
})

test_that("tags: origin is Predecessor, method is the source reference", {
  comp <- mighty.component::get_test_component(
    component = "mighty_col_mutate.mustache",
    params = list(domain = "adlb", column = "AVAL", source_column = "LBSTRESN"),
    check_coverage = FALSE
  )
  expect_equal(comp$origin, "Predecessor")
  expect_equal(comp$method, "adlb.LBSTRESN")
})
