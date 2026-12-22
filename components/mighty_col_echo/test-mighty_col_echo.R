test_that("no rename: matches source data and keeps domain row count", {
  comp <- mighty.component::get_test_component(
    component = "mighty_col_echo.mustache",
    params = list(
      domain = "adlb",
      column = "SEX",
      source_domain = "adsl",
      source_column = "SEX",
      by = "USUBJID"
    )
  )

  adlb <- data.frame(
    USUBJID = c("01", "01", "02"),
    PARAM = c("ALT", "AST", "ALT")
  )
  adsl <- data.frame(
    USUBJID = c("01", "03"),
    SEX = c("F", "M"),
    IGNORED_COL = c("X", "Y")
  )
  comp$assign("adlb", adlb)
  comp$assign("adsl", adsl)

  comp$eval()

  result <- comp$get("adlb")
  expected <- data.frame(
    USUBJID = c("01", "01", "02"),
    PARAM = c("ALT", "AST", "ALT"),
    SEX = c("F", "F", NA_character_)
  )

  expect_equal(result, expected)
})

test_that("rename: column is added and source_column is absent in result", {
  comp <- mighty.component::get_test_component(
    component = "mighty_col_echo.mustache",
    params = list(
      domain = "adlb",
      column = "GENDER",
      source_domain = "adsl",
      source_column = "SEX",
      by = "USUBJID"
    )
  )

  adlb <- data.frame(
    USUBJID = c("01", "02")
  )
  adsl <- data.frame(
    USUBJID = c("01", "02"),
    SEX = c("F", "M")
  )
  comp$assign("adlb", adlb)
  comp$assign("adsl", adsl)

  comp$eval()

  result <- comp$get("adlb")
  expected <- data.frame(
    USUBJID = c("01", "02"),
    GENDER = c("F", "M")
  )

  expect_equal(result, expected)
})

test_that("two join keys: unmatched rows on second key receive NA", {
  comp <- mighty.component::get_test_component(
    component = "mighty_col_echo.mustache",
    params = list(
      domain = "adlb",
      column = "SEX",
      source_domain = "adsl",
      source_column = "SEX",
      by = c("STUDYID", "USUBJID")
    )
  )

  adlb <- data.frame(
    STUDYID = c("STUDY1", "STUDY2"),
    USUBJID = c("01", "01")
  )
  adsl <- data.frame(
    STUDYID = c("STUDY1"),
    USUBJID = c("01"),
    SEX = c("F")
  )
  comp$assign("adlb", adlb)
  comp$assign("adsl", adsl)

  comp$eval()

  result <- comp$get("adlb")
  expected <- data.frame(
    STUDYID = c("STUDY1", "STUDY2"),
    USUBJID = c("01", "01"),
    SEX = c("F", NA_character_)
  )

  expect_equal(result, expected)
})

test_that("duplicate key in source_domain raises many-to-one error", {
  comp <- mighty.component::get_test_component(
    component = "mighty_col_echo.mustache",
    params = list(
      domain = "adlb",
      column = "SEX",
      source_domain = "adsl",
      source_column = "SEX",
      by = "USUBJID"
    ),
    check_coverage = FALSE
  )

  adlb <- data.frame(
    USUBJID = c("01")
  )
  adsl <- data.frame(
    USUBJID = c("01", "01"),
    SEX = c("F", "M")
  )
  comp$assign("adlb", adlb)
  comp$assign("adsl", adsl)

  expect_error(
    comp$eval(),
    class = "dplyr_error_join_relationship_many_to_one"
  )
})

test_that("rename: existing source_column in domain is kept", {
  comp <- mighty.component::get_test_component(
    component = "mighty_col_echo.mustache",
    params = list(
      domain = "adlb",
      column = "GENDER",
      source_domain = "adsl",
      source_column = "SEX",
      by = "USUBJID"
    )
  )

  adlb <- data.frame(
    USUBJID = c("01", "02"),
    SEX = c("ORIGINAL_1", "ORIGINAL_2")
  )
  adsl <- data.frame(
    USUBJID = c("01", "02"),
    SEX = c("F", "M")
  )
  comp$assign("adlb", adlb)
  comp$assign("adsl", adsl)

  comp$eval()

  result <- comp$get("adlb")
  expected <- data.frame(
    USUBJID = c("01", "02"),
    SEX = c("ORIGINAL_1", "ORIGINAL_2"),
    GENDER = c("F", "M")
  )

  expect_equal(result, expected)
})

test_that("tags: column type, depends on source column and keys, outputs column", {
  comp <- mighty.component::get_test_component(
    component = "mighty_col_echo.mustache",
    params = list(
      domain = "adae",
      column = "GENDER",
      source_domain = "adsl",
      source_column = "SEX",
      by = c("STUDYID", "USUBJID")
    ),
    check_coverage = FALSE
  )

  expect_equal(comp$type, "column")
  expect_equal(
    comp$depends,
    data.frame(
      domain = c("adsl", "adae", "adsl", "adae", "adsl"),
      column = c("SEX", "STUDYID", "STUDYID", "USUBJID", "USUBJID")
    )
  )
  expect_equal(comp$outputs, "GENDER")
})

test_that("tags: origin is Predecessor, method is the source reference", {
  comp <- mighty.component::get_test_component(
    component = "mighty_col_echo.mustache",
    params = list(
      domain = "adae",
      column = "GENDER",
      source_domain = "adsl",
      source_column = "SEX",
      by = c("STUDYID", "USUBJID")
    ),
    check_coverage = FALSE
  )

  expect_equal(comp$origin, "Predecessor")
  expect_equal(comp$method, "adsl.SEX")
})
