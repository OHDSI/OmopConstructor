test_that("test buildObservationPeriod", {
  collectOp <- function(x) {
    x |>
      dplyr::collect() |>
      dplyr::as_tibble() |>
      dplyr::arrange(.data$person_id, .data$observation_period_start_date)
  }

  cdm <- omopgenerics::cdmFromTables(
    tables = list(
      person = dplyr::tibble(
        person_id = 1:2L,
        gender_concept_id = 0L,
        year_of_birth = 1950L,
        race_concept_id = 0L,
        ethnicity_concept_id = 0L
      ),
      observation_period = dplyr::tibble(
        observation_period_id = integer(),
        person_id = integer(),
        observation_period_start_date = as.Date(character()),
        observation_period_end_date = as.Date(character()),
        period_type_concept_id = integer()
      ),
      visit_occurrence = dplyr::tibble(
        visit_occurrence_id = 1:3L,
        person_id = c(1L, 1L, 2L),
        visit_start_date = as.Date("2000-01-01") + c(0L, 29L, 70L),
        visit_end_date = as.Date("2000-01-01") + c(30L, 45L, 89L),
        visit_concept_id = 0L,
        visit_type_concept_id = 0L
      ),
      condition_occurrence = dplyr::tibble(
        condition_occurrence_id = 1:3L,
        person_id = c(1L, 2L, 2L),
        condition_start_date = as.Date("2000-01-01") + c(50L, 51L, 89L),
        condition_end_date = as.Date("2000-01-01") + c(NA, 77L, 90L),
        condition_concept_id = 0L,
        condition_type_concept_id = 0L
      ),
      death = dplyr::tibble(
        person_id = 1L,
        death_date = as.Date("2000-01-01") + 1830L
      )
    ),
    cdmName = "test"
  ) |>
    copyCdm()

  # different tables
  expect_message(cdm <- buildObservationPeriod(
    cdm = cdm,
    collapseDays = 0L,
    persistenceDays = 0L,
    dateRange = as.Date(c("1900-01-01", "2010-01-01")),
    censorAge = 120L,
    recordsFrom = "visit_occurrence"
  ))
  expect_equal(
    collectOp(cdm$observation_period),
    dplyr::tibble(
      observation_period_id = 1:2L,
      person_id = 1:2L,
      observation_period_start_date = as.Date("2000-01-01") + c(0, 70L),
      observation_period_end_date = as.Date("2000-01-01") + c(45L, 89L),
      period_type_concept_id = 32817L
    )
  )
  expect_message(cdm <- buildObservationPeriod(
    cdm = cdm,
    collapseDays = 0L,
    persistenceDays = 0L,
    dateRange = as.Date(c("1900-01-01", "2010-01-01")),
    censorAge = 120L,
    recordsFrom = c("visit_occurrence", "condition_occurrence")
  ))
  expect_equal(
    collectOp(cdm$observation_period),
    dplyr::tibble(
      observation_period_id = 1:3L,
      person_id = c(1L, 1L, 2L),
      observation_period_start_date = as.Date("2000-01-01") + c(0, 50L, 51L),
      observation_period_end_date = as.Date("2000-01-01") + c(45L, 50L, 90L),
      period_type_concept_id = 32817L
    )
  )
  expect_message(cdm <- buildObservationPeriod(
    cdm = cdm,
    collapseDays = 0L,
    persistenceDays = 0L,
    dateRange = as.Date(c("1900-01-01", "2010-01-01")),
    censorAge = 120L,
    recordsFrom = c("condition_occurrence", "death")
  ))
  expect_equal(
    collectOp(cdm$observation_period),
    dplyr::tibble(
      observation_period_id = 1:4L,
      person_id = c(1L, 1L, 2L, 2L),
      observation_period_start_date = as.Date("2000-01-01") + c(50L, 1830L, 51L, 89L),
      observation_period_end_date = as.Date("2000-01-01") + c(50L, 1830L, 77L, 90L),
      period_type_concept_id = 32817L
    )
  )

  # collapse era
  expect_message(cdm <- buildObservationPeriod(
    cdm = cdm,
    collapseDays = 0L,
    persistenceDays = 0L,
    dateRange = as.Date(c("1900-01-01", "2010-01-01")),
    censorAge = 120L,
    recordsFrom = c("visit_occurrence", "condition_occurrence")
  ))
  expect_equal(
    collectOp(cdm$observation_period),
    dplyr::tibble(
      observation_period_id = 1:3L,
      person_id = c(1L, 1L, 2L),
      observation_period_start_date = as.Date("2000-01-01") + c(0L, 50L, 51L),
      observation_period_end_date = as.Date("2000-01-01") + c(45L, 50L, 90L),
      period_type_concept_id = 32817L
    )
  )
  cdm <- buildObservationPeriod(
    cdm = cdm,
    collapseDays = 4L,
    persistenceDays = 0L,
    dateRange = as.Date(c("1900-01-01", "2010-01-01")),
    censorAge = 120L,
    recordsFrom = c("visit_occurrence", "condition_occurrence")
  )
  expect_equal(
    collectOp(cdm$observation_period),
    dplyr::tibble(
      observation_period_id = 1:3L,
      person_id = c(1L, 1L, 2L),
      observation_period_start_date = as.Date("2000-01-01") + c(0L, 50L, 51L),
      observation_period_end_date = as.Date("2000-01-01") + c(45L, 50L, 90L),
      period_type_concept_id = 32817L
    )
  )
  cdm <- buildObservationPeriod(
    cdm = cdm,
    collapseDays = 5L,
    persistenceDays = 0L,
    dateRange = as.Date(c("1900-01-01", "2010-01-01")),
    censorAge = 120L,
    recordsFrom = c("visit_occurrence", "condition_occurrence")
  )
  expect_equal(
    collectOp(cdm$observation_period),
    dplyr::tibble(
      observation_period_id = 1:2L,
      person_id = c(1L, 2L),
      observation_period_start_date = as.Date("2000-01-01") + c(0L, 51L),
      observation_period_end_date = as.Date("2000-01-01") + c(50L, 90L),
      period_type_concept_id = 32817L
    )
  )

  # persistence window
  cdm <- buildObservationPeriod(
    cdm = cdm,
    collapseDays = 4L,
    persistenceDays = 3L,
    dateRange = as.Date(c("1900-01-01", "2010-01-01")),
    censorAge = 120L,
    recordsFrom = c("visit_occurrence", "condition_occurrence")
  )
  expect_equal(
    collectOp(cdm$observation_period),
    dplyr::tibble(
      observation_period_id = 1:3L,
      person_id = c(1L, 1L, 2L),
      observation_period_start_date = as.Date("2000-01-01") + c(0L, 50L, 51L),
      observation_period_end_date = as.Date("2000-01-01") + c(48L, 53L, 93L),
      period_type_concept_id = 32817L
    )
  )
  cdm <- buildObservationPeriod(
    cdm = cdm,
    collapseDays = Inf,
    persistenceDays = 20L,
    dateRange = as.Date(c("1900-01-01", "2010-01-01")),
    censorAge = 120L,
    recordsFrom = c("visit_occurrence", "condition_occurrence")
  )
  expect_equal(
    collectOp(cdm$observation_period),
    dplyr::tibble(
      observation_period_id = 1:2L,
      person_id = c(1L, 2L),
      observation_period_start_date = as.Date("2000-01-01") + c(0L, 51L),
      observation_period_end_date = as.Date("2000-01-01") + c(70L, 110L),
      period_type_concept_id = 32817L
    )
  )

  # dateRange
  cdm <- buildObservationPeriod(
    cdm = cdm,
    collapseDays = Inf,
    persistenceDays = Inf,
    dateRange = c(as.Date("1900-01-01"), as.Date("2000-01-01") + 3000L),
    censorAge = 120L,
    recordsFrom = c("visit_occurrence", "condition_occurrence")
  )
  expect_equal(
    collectOp(cdm$observation_period),
    dplyr::tibble(
      observation_period_id = 1:2L,
      person_id = c(1L, 2L),
      observation_period_start_date = as.Date("2000-01-01") + c(0L, 51L),
      observation_period_end_date = as.Date("2000-01-01") + c(1830L, 3000L),
      period_type_concept_id = 32817L
    )
  )
  cdm <- buildObservationPeriod(
    cdm = cdm,
    collapseDays = Inf,
    persistenceDays = 930,
    dateRange = c(as.Date("1900-01-01"), as.Date("2000-01-01") + 1000L),
    censorAge = 120L,
    recordsFrom = c("visit_occurrence", "condition_occurrence")
  )
  expect_equal(
    collectOp(cdm$observation_period),
    dplyr::tibble(
      observation_period_id = 1:2L,
      person_id = c(1L, 2L),
      observation_period_start_date = as.Date("2000-01-01") + c(0L, 51L),
      observation_period_end_date = as.Date("2000-01-01") + c(980L, 1000L),
      period_type_concept_id = 32817L
    )
  )
  cdm <- buildObservationPeriod(
    cdm = cdm,
    collapseDays = Inf,
    persistenceDays = Inf,
    dateRange = c(as.Date("1900-01-01"), as.Date("2000-01-01") + 50L),
    censorAge = 120L,
    recordsFrom = c("visit_occurrence", "condition_occurrence")
  )
  expect_equal(
    collectOp(cdm$observation_period),
    dplyr::tibble(
      observation_period_id = 1L,
      person_id = 1L,
      observation_period_start_date = as.Date("2000-01-01") + c(0L),
      observation_period_end_date = as.Date("2000-01-01") + c(50L),
      period_type_concept_id = 32817L
    )
  )

  # censorAge
  expect_warning(cdm <- buildObservationPeriod(
    cdm = cdm,
    collapseDays = Inf,
    persistenceDays = Inf,
    dateRange = c(as.Date("1900-01-01"), as.Date("2000-01-01") + 10000L),
    censorAge = 70L,
    recordsFrom = c("visit_occurrence", "condition_occurrence")
  ))
  expect_equal(
    collectOp(cdm$observation_period),
    dplyr::tibble(
      observation_period_id = 1:2L,
      person_id = c(1L, 2L),
      observation_period_start_date = as.Date("2000-01-01") + c(0L, 51L),
      observation_period_end_date = as.Date("2000-01-01") + c(1830L, 7304L),
      period_type_concept_id = 32817L
    )
  )

  # expect error if persistence > collapse
  expect_error(cdm <- buildObservationPeriod(
    cdm = cdm,
    collapseDays = 180,
    persistenceDays = Inf,
    dateRange = c(as.Date("1900-01-01"), as.Date("2000-01-01") + 100L),
    censorAge = 70L,
    recordsFrom = c("visit_occurrence", "condition_occurrence")
  ))
  expect_error(cdm <- buildObservationPeriod(
    cdm = cdm,
    collapseDays = 180,
    persistenceDays = 181,
    dateRange = c(as.Date("1900-01-01"), as.Date("2000-01-01") + 100L),
    censorAge = 70L,
    recordsFrom = c("visit_occurrence", "condition_occurrence")
  ))

  # empty recordsFrom
  expect_warning(cdm <- buildObservationPeriod(
    cdm = cdm,
    collapseDays = Inf,
    persistenceDays = Inf,
    dateRange = c(as.Date("1900-01-01"), as.Date("2000-01-01") + 100L),
    censorAge = 70L,
    recordsFrom = character()
  ))

  # check dates are casted
  cdm$visit_occurrence <- cdm$visit_occurrence |>
    dplyr::mutate(
      visit_start_date = clock::add_days(x = .data$visit_start_date, n = 1L),
      visit_end_date = clock::add_days(x = .data$visit_end_date, n = 1L)
    )
  expect_no_error(cdm <- buildObservationPeriod(
    cdm = cdm,
    collapseDays = Inf,
    persistenceDays = Inf,
    dateRange = c(as.Date("1900-01-01"), as.Date("2000-01-01") + 100L),
    censorAge = 70L,
    recordsFrom = c("visit_occurrence", "condition_occurrence")
  ))

  dropCreatedTables(cdm = cdm)
})

test_that("back to back observation periods", {
  cdm <- omock::mockCdmFromTables(
    tables = list(
      visit_occurrence = dplyr::tibble(
        visit_occurrence_id = 1:3L,
        person_id = 1L,
        visit_start_date = as.Date("2000-01-01") + c(0L, 31L, 70L),
        visit_end_date = as.Date("2000-01-01") + c(30L, 45L, 89L),
        visit_concept_id = 0L,
        visit_type_concept_id = 0L
      )
    )
  ) |>
    copyCdm()

  # expect two observation periods by default as visits are back to back
  expect_message(expect_message(expect_no_error(
    cdm <- buildObservationPeriod(
      cdm = cdm, collapseDays = 0L, persistenceDays = 0L, censorAge = Inf,
      recordsFrom = "visit_occurrence"
    )
  )))
  expect_identical(omopgenerics::numberRecords(cdm$observation_period), 2L)

  # check with persistence 23 it is not collapsed
  expect_message(expect_no_error(
    cdm <- buildObservationPeriod(
      cdm = cdm, collapseDays = 24L, persistenceDays = 23L, censorAge = Inf,
      recordsFrom = "visit_occurrence"
    )
  ))
  expect_identical(omopgenerics::numberRecords(cdm$observation_period), 2L)

  # check with persistence 24 it is collapsed
  expect_message(expect_message(expect_no_error(
    cdm <- buildObservationPeriod(
      cdm = cdm, collapseDays = 24L, persistenceDays = 24L, censorAge = Inf,
      recordsFrom = "visit_occurrence"
    )
  )))
  expect_identical(omopgenerics::numberRecords(cdm$observation_period), 1L)

  dropCreatedTables(cdm = cdm)
})

test_that("dateRange from cdm_source", {
  cdm <- omock::mockCdmFromTables(
    tables = list(
      visit_occurrence = dplyr::tibble(
        visit_occurrence_id = 1,
        person_id = 1L,
        visit_start_date = as.Date("2000-01-01"),
        visit_end_date = as.Date("2000-12-31"),
        visit_concept_id = 0L,
        visit_type_concept_id = 0L
      ),
      cdm_source = dplyr::tibble(
        cdm_source_name = "mock",
        cdm_source_abbreviation = "MOCK",
        cdm_holder = "OHDSI",
        source_description = "mock db",
        source_documentation_reference = "http://ohdsi.github.io/omock",
        cdm_etl_reference = "-",
        source_release_date = as.Date("2015-01-01"),
        cdm_release_date = as.Date("2015-06-01"),
        cdm_version = "5.3",
        vocabulary_version = "v5.0 18-JAN-19"
      )
    )
  ) |>
    # issue in omock
    suppressWarnings() |>
    copyCdm()

  # expect censor at provided date
  expect_no_error(
    cdm <- buildObservationPeriod(
      cdm = cdm, collapseDays = Inf, persistenceDays = Inf, censorAge = Inf,
      recordsFrom = "visit_occurrence", dateRange = as.Date(c("1900-01-01", "2020-01-01"))
    )
  )
  expect_identical(omopgenerics::numberRecords(cdm$observation_period), 1L)
  expect_identical(
    cdm$observation_period |> dplyr::pull("observation_period_end_date"),
    as.Date("2020-01-01")
  )

  # expect censor at source_release_date
  expect_message(expect_no_error(
    cdm <- buildObservationPeriod(
      cdm = cdm, collapseDays = Inf, persistenceDays = Inf, censorAge = Inf,
      recordsFrom = "visit_occurrence"
    )
  ))
  expect_identical(omopgenerics::numberRecords(cdm$observation_period), 1L)
  expect_identical(
    cdm$observation_period |> dplyr::pull("observation_period_end_date"),
    as.Date("2015-01-01")
  )

  # NA to source_release_date
  cdm$cdm_source <- cdm$cdm_source |>
    dplyr::mutate(source_release_date = as.Date(NA_character_))

  # expect censor at cdm_release_date
  expect_message(expect_no_error(
    cdm <- buildObservationPeriod(
      cdm = cdm, collapseDays = Inf, persistenceDays = Inf, censorAge = Inf,
      recordsFrom = "visit_occurrence"
    )
  ))
  expect_identical(omopgenerics::numberRecords(cdm$observation_period), 1L)
  expect_identical(
    cdm$observation_period |> dplyr::pull("observation_period_end_date"),
    as.Date("2015-06-01")
  )

  # NA to cdm_release_date
  cdm$cdm_source <- cdm$cdm_source |>
    dplyr::mutate(cdm_release_date = as.Date(NA_character_))

  # expect to censor at extract date
  expect_message(expect_no_error(
    cdm <- buildObservationPeriod(
      cdm = cdm, collapseDays = Inf, persistenceDays = Inf, censorAge = Inf,
      recordsFrom = "visit_occurrence"
    )
  ))
  expect_identical(omopgenerics::numberRecords(cdm$observation_period), 1L)
  expect_identical(
    cdm$observation_period |> dplyr::pull("observation_period_end_date"),
    Sys.Date()
  )

  # expect to start at start date
  expect_message(expect_no_error(
    cdm <- buildObservationPeriod(
      cdm = cdm, collapseDays = Inf, persistenceDays = Inf, censorAge = Inf,
      recordsFrom = "visit_occurrence", dateRange = c("2000-05-01", NA)
    )
  ))
  expect_identical(omopgenerics::numberRecords(cdm$observation_period), 1L)
  expect_identical(
    cdm$observation_period |> dplyr::pull("observation_period_end_date"),
    Sys.Date()
  )
  expect_identical(
    cdm$observation_period |> dplyr::pull("observation_period_start_date"),
    as.Date("2000-05-01")
  )

  # expect to start at start date
  expect_no_error(
    cdm <- buildObservationPeriod(
      cdm = cdm, collapseDays = Inf, persistenceDays = Inf, censorAge = Inf,
      recordsFrom = "visit_occurrence", dateRange = c("2000-05-01", "2010-01-01")
    )
  )
  expect_identical(omopgenerics::numberRecords(cdm$observation_period), 1L)
  expect_identical(
    cdm$observation_period |> dplyr::pull("observation_period_end_date"),
    as.Date("2010-01-01")
  )
  expect_identical(
    cdm$observation_period |> dplyr::pull("observation_period_start_date"),
    as.Date("2000-05-01")
  )

  dropCreatedTables(cdm = cdm)
})

test_that("leap day date of birth with censorAge", {
  cdm <- omock::mockCdmFromTables(
    tables = list(
      person = dplyr::tibble(
        person_id = c(1L, 2L),
        gender_concept_id = 0L,
        year_of_birth = c(1980L, 2000L),
        month_of_birth = 2L,
        day_of_birth = 29L,
        race_concept_id = 0L,
        ethnicity_concept_id = 0L
      ),
      visit_occurrence = dplyr::tibble(
        visit_occurrence_id = c(1L, 2L),
        person_id = c(1L, 2L),
        visit_start_date = as.Date(c("1995-01-01", "2015-01-01")),
        visit_end_date = as.Date(c("1995-01-10", "2015-01-10")),
        visit_concept_id = 0L,
        visit_type_concept_id = 0L
      )
    )
  ) |>
    copyCdm()

  # default censorAge = 120L produces 2100-02-29 (non-leap year) for 1980-02-29
  expect_no_error(
    cdm <- buildObservationPeriod(
      cdm = cdm,
      collapseDays = Inf,
      persistenceDays = Inf,
      dateRange = as.Date(c("1900-01-01", "2020-01-01")),
      recordsFrom = "visit_occurrence"
    )
  )
  expect_identical(
    cdm$observation_period |>
      dplyr::collect() |>
      dplyr::arrange(.data$person_id) |>
      dplyr::pull("observation_period_end_date"),
    as.Date(c("2020-01-01", "2020-01-01"))
  )

  # censorAge = 19L censors leap-day births in non-leap years (day prior to Feb 28)
  expect_no_error(
    cdm <- buildObservationPeriod(
      cdm = cdm,
      collapseDays = Inf,
      persistenceDays = Inf,
      dateRange = as.Date(c("1900-01-01", "2025-01-01")),
      censorAge = 19L,
      recordsFrom = "visit_occurrence"
    )
  )
  expect_identical(
    cdm$observation_period |>
      dplyr::collect() |>
      dplyr::arrange(.data$person_id) |>
      dplyr::pull("observation_period_end_date"),
    as.Date(c("1999-02-27", "2019-02-27"))
  )

  dropCreatedTables(cdm = cdm)
})

