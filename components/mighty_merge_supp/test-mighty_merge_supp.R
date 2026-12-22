# Test numbers and clause numbers refer to #76.

# Replaces parameters, keeping those set to NULL (unlike `modifyList()`):
# render() needs every parameter, also when it is NULL.
set_params <- function(params, ...) {
  new <- list(...)
  params[names(new)] <- new
  params
}

# Parameters for tests 1-9: SUPPAE into ADAE.
ae_params <- function(...) {
  list(
    domain = "adae",
    column = "AESOSP",
    source_domain = "suppae",
    source_column = "QVAL",
    type = "character",
    filter = list(QNAM = "AESOSP"),
    domain_var = "DOMAIN",
    idvar = "AESEQ"
  ) |>
    set_params(...)
}

# Parameters for tests 10-11: SUPPVS and SUPPXV into ADVS.
vs_params <- function(...) {
  list(
    domain = "advs",
    column = "CLSIG",
    source_domain = c("suppvs", "suppxv"),
    source_column = "QVAL",
    type = "character",
    filter = list(QNAM = "CLSIG"),
    domain_var = "DOMAIN",
    idvar = "VSSPID"
  ) |>
    set_params(...)
}

# A SUPP-- data set. All columns are character (clause 11).
supp <- function(USUBJID, IDVAR, IDVARVAL, QNAM, QVAL, RDOMAIN = "AE") {
  data.frame(
    USUBJID = USUBJID,
    RDOMAIN = rep_len(RDOMAIN, length(USUBJID)),
    IDVAR = IDVAR,
    IDVARVAL = IDVARVAL,
    QNAM = QNAM,
    QVAL = QVAL
  )
}

# admiral >= 1.6 adds the class `admiral_df` to the output of
# derive_vars_merged() and keeps the existing classes. Check that the other
# classes are unchanged, then compare the data with the expected class.
expect_domain_equal <- function(result, expected) {
  expect_equal(setdiff(class(result), "admiral_df"), class(expected))
  class(result) <- class(expected)
  expect_equal(result, expected)
}

# Renders the component with `params`, assigns the data sets in `...`, runs
# the code and returns `domain`. Coverage is checked when the calling test
# ends, unless `check_coverage = FALSE`.
run_merge_supp <- function(
  params,
  ...,
  check_coverage = TRUE,
  env = parent.frame()
) {
  comp <- mighty.component::get_test_component(
    component = "mighty_merge_supp.mustache",
    params = params,
    check_coverage = check_coverage,
    teardown_env = env
  )
  data <- list(...)
  for (name in names(data)) {
    comp$assign(name, data[[name]])
  }
  comp$eval()
  comp$get(params$domain)
}

# Tests 1-9: SUPPAE into ADAE

test_that("1: numeric IDVAR column matches IDVARVAL as a number", {
  result <- run_merge_supp(
    ae_params(),
    adae = data.frame(
      USUBJID = c("S1", "S1", "S1", "S2"),
      DOMAIN = "AE",
      AESEQ = c(1, 2, 3, 100000)
    ),
    suppae = supp(
      USUBJID = c("S1", "S1", "S2"),
      IDVAR = "AESEQ",
      IDVARVAL = c("1", "02", "100000"),
      QNAM = "AESOSP",
      QVAL = c("Headache", "Migraine", "Rash")
    )
  )

  expect_domain_equal(
    result,
    data.frame(
      USUBJID = c("S1", "S1", "S1", "S2"),
      DOMAIN = "AE",
      AESEQ = c(1, 2, 3, 100000),
      AESOSP = c("Headache", "Migraine", NA, "Rash")
    )
  )
})

test_that("2: character IDVAR column matches the same text only", {
  result <- run_merge_supp(
    ae_params(idvar = "AESPID"),
    adae = data.frame(
      USUBJID = "S1",
      DOMAIN = "AE",
      AESPID = c("A1", "A01", "a1")
    ),
    suppae = supp(
      USUBJID = "S1",
      IDVAR = "AESPID",
      IDVARVAL = "A1",
      QNAM = "AESOSP",
      QVAL = "Mild"
    )
  )

  expect_domain_equal(
    result,
    data.frame(
      USUBJID = "S1",
      DOMAIN = "AE",
      AESPID = c("A1", "A01", "a1"),
      AESOSP = c("Mild", NA, NA)
    )
  )
})

test_that("3: subject-level records join on USUBJID only", {
  result <- run_merge_supp(
    list(
      domain = "advs",
      column = "RACEOTH",
      source_domain = "suppdm",
      source_column = "QVAL",
      type = "character",
      filter = list(QNAM = "RACEOTH"),
      domain_var = NULL,
      idvar = NULL
    ),
    advs = data.frame(
      USUBJID = c("S1", "S1", "S1", "S2", "S3"),
      DOMAIN = c("VS", "VS", "XV", "VS", "VS"),
      VSSPID = c("1", "2", "1", "1", "1")
    ),
    suppdm = supp(
      USUBJID = c("S1", "S2"),
      RDOMAIN = "DM",
      IDVAR = c("", NA),
      IDVARVAL = c("", NA),
      QNAM = "RACEOTH",
      QVAL = c("Other A", "Other B")
    )
  )

  expect_domain_equal(
    result,
    data.frame(
      USUBJID = c("S1", "S1", "S1", "S2", "S3"),
      DOMAIN = c("VS", "VS", "XV", "VS", "VS"),
      VSSPID = c("1", "2", "1", "1", "1"),
      RACEOTH = c("Other A", "Other A", "Other A", "Other B", NA)
    )
  )
})

test_that("4: one SUPP record matches several domain records", {
  result <- run_merge_supp(
    ae_params(idvar = "AEGRPID"),
    adae = data.frame(
      USUBJID = "S1",
      DOMAIN = "AE",
      AESEQ = c(1, 2, 3),
      AEGRPID = c("G1", "G1", "G2")
    ),
    suppae = supp(
      USUBJID = "S1",
      IDVAR = "AEGRPID",
      IDVARVAL = "G1",
      QNAM = "AESOSP",
      QVAL = "Headache"
    )
  )

  expect_domain_equal(
    result,
    data.frame(
      USUBJID = "S1",
      DOMAIN = "AE",
      AESEQ = c(1, 2, 3),
      AEGRPID = c("G1", "G1", "G2"),
      AESOSP = c("Headache", "Headache", NA)
    )
  )
})

test_that("5: missing value in the join column gets no value", {
  result <- run_merge_supp(
    ae_params(),
    adae = data.frame(
      USUBJID = "S1",
      DOMAIN = "AE",
      AESEQ = c(NA, 1)
    ),
    suppae = supp(
      USUBJID = "S1",
      IDVAR = "AESEQ",
      IDVARVAL = "1",
      QNAM = "AESOSP",
      QVAL = "Headache"
    )
  )

  expect_domain_equal(
    result,
    data.frame(
      USUBJID = "S1",
      DOMAIN = "AE",
      AESEQ = c(NA, 1),
      AESOSP = c(NA, "Headache")
    )
  )
})

test_that("6: source_domain with zero rows gives a missing typed column", {
  result <- run_merge_supp(
    ae_params(type = "integer"),
    adae = data.frame(
      USUBJID = "S1",
      DOMAIN = "AE",
      AESEQ = 1
    ),
    suppae = supp(
      USUBJID = character(),
      IDVAR = character(),
      IDVARVAL = character(),
      QNAM = character(),
      QVAL = character()
    )
  )

  expect_domain_equal(
    result,
    data.frame(
      USUBJID = "S1",
      DOMAIN = "AE",
      AESEQ = 1,
      AESOSP = NA_integer_
    )
  )
})

test_that("7: QNAM is matched as text and other QNAM values are ignored", {
  result <- run_merge_supp(
    ae_params(),
    adae = data.frame(
      USUBJID = "S1",
      DOMAIN = "AE",
      AESEQ = 1
    ),
    suppae = supp(
      USUBJID = "S1",
      IDVAR = c("AESEQ", "AEGRPID"),
      IDVARVAL = c("1", "G1"),
      QNAM = c("aesosp", "AEOTHER"),
      QVAL = c("Headache", "X")
    )
  )

  expect_domain_equal(
    result,
    data.frame(
      USUBJID = "S1",
      DOMAIN = "AE",
      AESEQ = 1,
      AESOSP = NA_character_
    )
  )
})

test_that("8: character QVAL conversion preserves its text", {
  result <- run_merge_supp(
    ae_params(),
    adae = data.frame(
      USUBJID = "S1",
      DOMAIN = "AE",
      AESEQ = c(1, 2, 3)
    ),
    suppae = supp(
      USUBJID = "S1",
      IDVAR = "AESEQ",
      IDVARVAL = c("1", "2", "3"),
      QNAM = "AESOSP",
      QVAL = c("007", "Mild ", "y")
    )
  )

  expect_domain_equal(
    result,
    data.frame(
      USUBJID = "S1",
      DOMAIN = "AE",
      AESEQ = c(1, 2, 3),
      AESOSP = c("007", "Mild ", "y")
    )
  )
})

test_that("source_column is converted to integer", {
  result <- run_merge_supp(
    ae_params(type = "integer"),
    adae = data.frame(
      USUBJID = c("S1", "S1"),
      DOMAIN = "AE",
      AESEQ = c(1, 2)
    ),
    suppae = supp(
      USUBJID = "S1",
      IDVAR = "AESEQ",
      IDVARVAL = c("1", "2"),
      QNAM = "AESOSP",
      QVAL = c("007", "02")
    )
  )

  expect_type(result$AESOSP, "integer")
  expect_equal(result$AESOSP, c(7L, 2L))
})

test_that("source_column is converted to double", {
  result <- run_merge_supp(
    ae_params(type = "double"),
    adae = data.frame(USUBJID = "S1", DOMAIN = "AE", AESEQ = 1),
    suppae = supp(
      USUBJID = "S1",
      IDVAR = "AESEQ",
      IDVARVAL = "1",
      QNAM = "AESOSP",
      QVAL = "1.5"
    )
  )

  expect_type(result$AESOSP, "double")
  expect_equal(result$AESOSP, 1.5)
})

test_that("source_column is converted to logical", {
  result <- run_merge_supp(
    ae_params(type = "logical"),
    adae = data.frame(
      USUBJID = c("S1", "S1"),
      DOMAIN = "AE",
      AESEQ = c(1, 2)
    ),
    suppae = supp(
      USUBJID = "S1",
      IDVAR = "AESEQ",
      IDVARVAL = c("1", "2"),
      QNAM = "AESOSP",
      QVAL = c("TRUE", "Y")
    )
  )

  expect_type(result$AESOSP, "logical")
  expect_equal(result$AESOSP, c(TRUE, NA))
})

test_that("subject-level source_column is converted to integer", {
  result <- run_merge_supp(
    list(
      domain = "advs",
      column = "RACEOTH",
      source_domain = "suppdm",
      source_column = "QVAL",
      type = "integer",
      filter = list(QNAM = "RACEOTH"),
      domain_var = NULL,
      idvar = NULL
    ),
    advs = data.frame(USUBJID = "S1"),
    suppdm = supp(
      USUBJID = "S1",
      RDOMAIN = "DM",
      IDVAR = "",
      IDVARVAL = "",
      QNAM = "RACEOTH",
      QVAL = "007"
    )
  )

  expect_type(result$RACEOTH, "integer")
  expect_equal(result$RACEOTH, 7L)
})

test_that("nonnumeric source_column values warn and become missing", {
  expect_warning(as.vector("text", "double"), "NAs introduced by coercion")

  result <- run_merge_supp(
    ae_params(type = "double"),
    adae = data.frame(USUBJID = "S1", DOMAIN = "AE", AESEQ = 1),
    suppae = supp(
      USUBJID = "S1",
      IDVAR = "AESEQ",
      IDVARVAL = "1",
      QNAM = "AESOSP",
      QVAL = "text"
    )
  )

  expect_type(result$AESOSP, "double")
  expect_equal(result$AESOSP, NA_real_)
})

test_that("9: domain with zero rows gets a typed column", {
  result <- run_merge_supp(
    ae_params(type = "integer"),
    adae = data.frame(
      USUBJID = character(),
      DOMAIN = character(),
      AESEQ = numeric()
    ),
    suppae = supp(
      USUBJID = "S1",
      IDVAR = "AESEQ",
      IDVARVAL = "1",
      QNAM = "AESOSP",
      QVAL = "Headache"
    )
  )

  expect_domain_equal(
    result,
    data.frame(
      USUBJID = character(),
      DOMAIN = character(),
      AESEQ = numeric(),
      AESOSP = integer()
    )
  )
})

# Tests 10-11: SUPPVS and SUPPXV into ADVS (base domains VS and XV)

test_that("10: two sources are matched by RDOMAIN, one source matches its own rows only", {
  advs <- data.frame(
    USUBJID = "S1",
    DOMAIN = c("VS", "VS", "XV", "XV"),
    VSSPID = c("1", "2", "1", NA)
  )
  suppvs <- supp(
    USUBJID = "S1",
    RDOMAIN = "VS",
    IDVAR = "VSSPID",
    IDVARVAL = "1",
    QNAM = "CLSIG",
    QVAL = "Y"
  )
  suppxv <- supp(
    USUBJID = "S1",
    RDOMAIN = "XV",
    IDVAR = "VSSPID",
    IDVARVAL = "1",
    QNAM = "CLSIG",
    QVAL = "N"
  )

  both <- run_merge_supp(
    vs_params(),
    advs = advs,
    suppvs = suppvs,
    suppxv = suppxv
  )
  one <- run_merge_supp(
    vs_params(source_domain = "suppvs"),
    advs = advs,
    suppvs = suppvs
  )

  expect_domain_equal(both, cbind(advs, CLSIG = c("Y", NA, "N", NA)))
  expect_domain_equal(one, cbind(advs, CLSIG = c("Y", NA, NA, NA)))
})

test_that("11: domain_var can be a rename of DOMAIN", {
  advs <- data.frame(
    USUBJID = "S1",
    SRCDOM = c("VS", "VS", "XV", "XV"),
    VSSPID = c("1", "2", "1", NA)
  )
  suppvs <- supp(
    USUBJID = "S1",
    RDOMAIN = "VS",
    IDVAR = "VSSPID",
    IDVARVAL = "1",
    QNAM = "CLSIG",
    QVAL = "Y"
  )
  suppxv <- supp(
    USUBJID = "S1",
    RDOMAIN = "XV",
    IDVAR = "VSSPID",
    IDVARVAL = "1",
    QNAM = "CLSIG",
    QVAL = "N"
  )

  result <- run_merge_supp(
    vs_params(domain_var = "SRCDOM"),
    advs = advs,
    suppvs = suppvs,
    suppxv = suppxv
  )

  expect_domain_equal(result, cbind(advs, CLSIG = c("Y", NA, "N", NA)))
})

# Test 12: tags

test_that("12: tags for one subject-level source", {
  comp <- mighty.component::get_rendered_component(
    component = "mighty_merge_supp.mustache",
    params = list(
      domain = "adsl",
      column = "EFFICACY",
      source_domain = "SUPPDM",
      source_column = "QVAL",
      type = "character",
      filter = list(QNAM = "EFFICACY"),
      domain_var = NULL,
      idvar = NULL
    )
  )

  expect_equal(comp$type, "column")
  expect_equal(comp$origin, "Predecessor")
  expect_equal(comp$method, 'SUPPDM.QVAL where QNAM="EFFICACY"')
  expect_equal(
    comp$depends,
    data.frame(
      domain = c("adsl", rep("SUPPDM", 6)),
      column = c(
        "USUBJID",
        "USUBJID", "RDOMAIN", "IDVAR", "IDVARVAL", "QNAM", "QVAL"
      )
    )
  )
  expect_equal(comp$outputs, "EFFICACY")
  # mighty.component does not parse @expects yet: check the rendered text
  expect_true(
    '#\' @expects any(SUPPDM) QNAM = "EFFICACY"' %in% comp$template
  )
})

test_that("12: tags for two record-level sources", {
  comp <- mighty.component::get_rendered_component(
    component = "mighty_merge_supp.mustache",
    params = vs_params(
      source_domain = c("SUPPVS", "SUPPXV"),
      domain_var = "SRCDOM",
      idvar = c("VSSPID", "VSSEQ")
    )
  )

  supp_columns <- c(
    "USUBJID", "RDOMAIN", "IDVAR", "IDVARVAL", "QNAM", "QVAL"
  )

  expect_equal(comp$type, "column")
  expect_equal(comp$origin, "Predecessor")
  expect_equal(
    comp$method,
    'SUPPVS.QVAL where QNAM="CLSIG" SUPPXV.QVAL where QNAM="CLSIG"'
  )
  expect_equal(
    comp$depends,
    data.frame(
      domain = c(rep("advs", 4), rep("SUPPVS", 6), rep("SUPPXV", 6)),
      column = c(
        "USUBJID", "VSSPID", "VSSEQ", "SRCDOM",
        supp_columns,
        supp_columns
      )
    )
  )
  expect_equal(comp$outputs, "CLSIG")
  expect_true(
    '#\' @expects any(SUPPVS,SUPPXV) QNAM = "CLSIG"' %in% comp$template
  )
})

# whisker renders a vector in `{{{x}}}` as comma separated text. This is not
# documented, so check it: the code and the @expects line rely on it.
test_that("12: a list of source data sets renders without trailing separator", {
  code <- function(source_domain) {
    mighty.component::get_rendered_component(
      component = "mighty_merge_supp.mustache",
      params = vs_params(source_domain = source_domain)
    )$template
  }

  expect_true("supp <- dplyr::bind_rows(SUPPVS) |>" %in% code("SUPPVS"))
  expect_true(
    "supp <- dplyr::bind_rows(SUPPVS,SUPPXV) |>" %in%
      code(c("SUPPVS", "SUPPXV"))
  )
})

# Framework rules and requires clauses

test_that("no warnings or messages for input that meets the requirements", {
  advs <- data.frame(
    USUBJID = "S1",
    DOMAIN = c("VS", "VS", "XV", "XV"),
    VSSPID = c("1", "2", "1", NA)
  )
  suppvs <- supp(
    USUBJID = "S1",
    RDOMAIN = "VS",
    IDVAR = "VSSPID",
    IDVARVAL = "1",
    QNAM = "CLSIG",
    QVAL = "Y"
  )
  suppxv <- supp(
    USUBJID = "S1",
    RDOMAIN = "XV",
    IDVAR = "VSSPID",
    IDVARVAL = "1",
    QNAM = "CLSIG",
    QVAL = "N"
  )
  comp <- mighty.component::get_rendered_component(
    component = "mighty_merge_supp.mustache",
    params = vs_params()
  )
  env <- list2env(list(advs = advs, suppvs = suppvs, suppxv = suppxv))

  # Run here, not in the test session, which does not pass on warnings.
  expect_silent(eval(parse(text = comp$code), envir = env))
  expect_domain_equal(env$advs, cbind(advs, CLSIG = c("Y", NA, "N", NA)))
})

test_that("clause 7: two records matching one domain record give an error", {
  expect_error(
    run_merge_supp(
      ae_params(),
      check_coverage = FALSE,
      adae = data.frame(USUBJID = "S1", DOMAIN = "AE", AESEQ = 1),
      suppae = supp(
        USUBJID = "S1",
        IDVAR = "AESEQ",
        IDVARVAL = "1",
        QNAM = "AESOSP",
        QVAL = c("A", "B")
      )
    ),
    class = "duplicate_records"
  )
})
