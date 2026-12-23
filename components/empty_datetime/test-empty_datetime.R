test_that("populated domain: adds an all-missing POSIXct column last", {
  comp <- mighty.component::get_test_component(
    component = "empty_datetime.mustache",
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
    NEWVAR = as.POSIXct(NA)
  )

  expect_equal(result, expected)
  expect_s3_class(result$NEWVAR, "POSIXct")
  tz <- attr(result$NEWVAR, "tzone")
  expect_true(is.null(tz) || identical(tz, ""))
})

test_that("zero-row domain: adds a zero-length POSIXct column", {
  comp <- mighty.component::get_test_component(
    component = "empty_datetime.mustache",
    params = list(domain = "adsl", column = "NEWVAR")
  )

  adsl <- data.frame(USUBJID = character(), AGE = numeric())
  comp$assign("adsl", adsl)

  comp$eval()

  result <- comp$get("adsl")
  expected <- data.frame(
    USUBJID = character(),
    AGE = numeric(),
    NEWVAR = as.POSIXct(character())
  )

  expect_equal(result, expected)
})

test_that("valid input: no warnings or messages", {
  comp <- mighty.component::get_test_component(
    component = "empty_datetime.mustache",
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
    component = "empty_datetime.mustache",
    params = list(domain = "adsl", column = "NEWVAR"),
    check_coverage = FALSE
  )
  expect_equal(comp$type, "column")
  expect_equal(nrow(comp$depends), 0)
  expect_equal(comp$outputs, "NEWVAR")
})

test_that("tags: origin is Assigned, method is Empty datetime column", {
  comp <- mighty.component::get_test_component(
    component = "empty_datetime.mustache",
    params = list(domain = "adsl", column = "NEWVAR"),
    check_coverage = FALSE
  )
  expect_equal(comp$origin, "Assigned")
  expect_equal(comp$method, "Empty datetime column")
})
