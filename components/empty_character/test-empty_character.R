test_that("populated domain: adds an all-missing character column last", {
  comp <- mighty.component::get_test_component(
    component = "empty_character.mustache",
    params = list(domain = "adsl", column = "NEWVAR")
  )

  adsl <- data.frame(
    USUBJID = c("03", "01", "02"),
    AGE = c(45, NA, 62),
    SEX = c("F", "M", "F")
  )
  comp$assign("adsl", adsl)

  comp$eval()

  result <- comp$get("adsl")
  expected <- data.frame(
    USUBJID = c("03", "01", "02"),
    AGE = c(45, NA, 62),
    SEX = c("F", "M", "F"),
    NEWVAR = NA_character_
  )

  expect_equal(result, expected)
})

test_that("zero-row domain: adds a zero-length character column", {
  comp <- mighty.component::get_test_component(
    component = "empty_character.mustache",
    params = list(domain = "adsl", column = "NEWVAR")
  )

  adsl <- data.frame(USUBJID = character(), AGE = numeric())
  comp$assign("adsl", adsl)

  comp$eval()

  result <- comp$get("adsl")
  expected <- data.frame(
    USUBJID = character(),
    AGE = numeric(),
    NEWVAR = character()
  )

  expect_equal(result, expected)
})

test_that("valid input: no warnings or messages", {
  comp <- mighty.component::get_test_component(
    component = "empty_character.mustache",
    params = list(domain = "adsl", column = "NEWVAR"),
    check_coverage = FALSE
  )

  env <- new.env()
  env$adsl <- data.frame(USUBJID = c("01", "02"), AGE = c(45, NA))

  expect_no_warning(
    expect_no_message(eval(parse(text = comp$code), envir = env))
  )
})

test_that("tags: column type, no depends, outputs column", {
  comp <- mighty.component::get_test_component(
    component = "empty_character.mustache",
    params = list(domain = "adsl", column = "NEWVAR"),
    check_coverage = FALSE
  )
  expect_equal(comp$type, "column")
  expect_equal(nrow(comp$depends), 0)
  expect_equal(comp$outputs, "NEWVAR")
})

test_that("tags: origin is Assigned, method is Empty character column", {
  comp <- mighty.component::get_test_component(
    component = "empty_character.mustache",
    params = list(domain = "adsl", column = "NEWVAR"),
    check_coverage = FALSE
  )
  expect_equal(comp$origin, "Assigned")
  expect_equal(comp$method, "Empty character column")
})
