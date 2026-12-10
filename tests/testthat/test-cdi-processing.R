# The CDI helpers on hand-written rows, so they are covered without a release
# to read. test-cdi.R runs the same pipeline over real data.

library(tibble)

cdi_rows <- function(...) {
  tibble(
    subject_id = 1:3,
    language = c("English (American)", "English (American)",
                 "Spanish (Mexican)"),
    instrument_type = c("ws", "wg", "wsshort"),
    measure = c("prod", "comp", "prod"),
    age = c(24, 12, 20),
    sex = c("female", "male", "female"),
    rawscore = c(300, 100, 50),
    ...
  )
}

test_that("cleanup_cdi_data passes clean rows through untouched", {
  cdi <- cdi_rows()
  expect_silent(out <- cleanup_cdi_data(cdi))
  expect_equal(out, cdi)
})

test_that("cleanup_cdi_data keeps the highest of duplicate scores", {
  cdi <- dplyr::bind_rows(cdi_rows(),
                          dplyr::mutate(cdi_rows()[1, ], rawscore = 250))
  expect_warning(out <- suppressMessages(print(cleanup_cdi_data(cdi))),
                 "duplicate cdi values")
  expect_equal(nrow(out), 3)
  expect_equal(out$rawscore[out$subject_id == 1], 300)
})

test_that("cleanup_cdi_data names the columns it needs", {
  expect_error(cleanup_cdi_data(dplyr::select(cdi_rows(), -"rawscore")),
               "Missing required columns: rawscore")
})

test_that("append_relative_cdi_scores scores against the instrument length", {
  out <- append_relative_cdi_scores(cdi_rows())
  expect_equal(out$cdi_relative, c(300 / 680, 100 / 396, 50 / 100))
  # and does not leave its working column behind
  expect_false("instrument_length" %in% names(out))
})

test_that("append_relative_cdi_scores has no length for an unknown instrument", {
  out <- append_relative_cdi_scores(
    dplyr::mutate(cdi_rows(), instrument_type = "not_an_instrument"))
  expect_true(all(is.na(out$cdi_relative)))
})

test_that("append_relative_cdi_scores refuses to overwrite its output", {
  expect_error(append_relative_cdi_scores(cdi_rows(cdi_relative = 0)),
               "Output columns already exist: cdi_relative")
  expect_error(
    append_relative_cdi_scores(dplyr::select(cdi_rows(), -"measure")),
    "Missing required columns: measure")
})

test_that("populate_cdi_percentiles scores against the 2022 norms", {
  out <- populate_cdi_percentiles(cdi_rows())
  expect_true(all(c("reference_age", "reference_year", "percentile_all",
                    "percentile_sex", "norm_score_all", "norm_score_sex")
                  %in% names(out)))
  expect_equal(nrow(out), 3)
  expect_equal(out$reference_year[1:2], c("2022", "2022"))

  # the norms are read at the nearest age they tabulate
  expect_equal(out$reference_age[1:2], c(24, 12))
  expect_true(all(out$percentile_all[1:2] >= 5 & out$percentile_all[1:2] <= 99))
  # and the norm score the percentile was read at cannot exceed the raw score
  expect_true(all(out$norm_score_all[1:2] <= out$rawscore[1:2]))

  # no English norms for the Spanish instrument
  expect_true(is.na(out$percentile_all[3]))
})

test_that("populate_cdi_percentiles reads the sex-specific norms", {
  out <- populate_cdi_percentiles(cdi_rows())
  flipped <- populate_cdi_percentiles(
    dplyr::mutate(cdi_rows(), sex = c("male", "female", "female")))
  # percentile_all does not depend on sex, percentile_sex does
  expect_equal(out$percentile_all, flipped$percentile_all)
  expect_false(isTRUE(all.equal(out$percentile_sex[1:2],
                                flipped$percentile_sex[1:2])))
})

test_that("populate_cdi_percentiles guards its columns", {
  expect_error(populate_cdi_percentiles(cdi_rows(percentile_all = 0)),
               "Output columns already exist: percentile_all")
  expect_error(populate_cdi_percentiles(dplyr::select(cdi_rows(), -"age")),
               "Missing required columns: age")
})

# add_cdi_percentiles and add_cdi_proportions; expected values are read off
# inst/extdata/cdi_norms.csv and cdi_n_items.csv

english <- function(...) {
  tibble(language = "English (American)", ...)
}

test_that("add_cdi_percentiles fills in the percentiles between the published ones", {
  # Web-CDI's test cases for the same table, WG short (Level I) comprehension
  # at 16 months: 5th percentile 9 words, 10th 16, ..., 50th 52, 55th 55, ...,
  # 95th 85, 99th 88. So the 6th is 10.4 words and the 1st 3.4, and from the
  # 95th to the 99th each step is a quarter: the 96th is 85.75, the 97th
  # 86.5, the 98th 87.25. Web-CDI shows a score below the 1st as "<1".
  out <- add_cdi_percentiles(english(instrument_type = "wgshort",
                                     measure = "comp", age = 16.4,
                                     rawscore = c(0, 3, 4, 9, 10, 11, 52, 86,
                                                  87, 88, 400)))
  expect_equal(out$norm_age, rep(16, 11))
  expect_equal(out$norm_percentile, c(1, 1, 1, 5, 5, 6, 50, 96, 97, 99, 99))
})

test_that("add_cdi_percentiles reads WG and WS at every percentile", {
  # WS production at 24 months: 95th percentile 591 words, 96th 603, 99th 648,
  # where even steps from the 95th would put the 96th at 605.25. At 33 months
  # the 50th is 588 words and the 51st 592.
  out <- add_cdi_percentiles(english(instrument_type = "ws", measure = "prod",
                                     age = c(24, 33), rawscore = c(603, 588)))
  expect_equal(out$norm_age, c(24, 33))
  expect_equal(out$norm_percentile, c(96, 50))
})

test_that("add_cdi_percentiles gives a score several percentiles share the highest", {
  # WG production at 8 months: the 1st to the 28th percentile are all 0 words
  out <- add_cdi_percentiles(english(instrument_type = "wg", measure = "prod",
                                     age = 8, rawscore = 0))
  expect_equal(out$norm_percentile, 28)
})

test_that("add_cdi_percentiles compares against the same sex when it can", {
  # WS production at 24 months: overall the 50th percentile is 279 words and
  # the 51st 285; for girls the 47th is 279 and the 48th 284
  out <- add_cdi_percentiles(english(instrument_type = "ws", measure = "prod",
                                     age = 24, rawscore = 280,
                                     sex = c("female", "unspecified")))
  expect_equal(out$norm_percentile, c(50, 50))
  expect_equal(out$norm_percentile_sex, c(47, NA))
})

test_that("add_cdi_percentiles covers the English short forms", {
  # WS short (Level IIA) at 24 months: 50th percentile 62 words, 55th 66, so
  # the 51st is 62.8 words and the 52nd 63.6
  out <- add_cdi_percentiles(english(instrument_type = "wsshort",
                                     measure = "prod", age = 24,
                                     rawscore = 63))
  expect_equal(out$norm_percentile, 51)
})

test_that("add_cdi_percentiles scores WS short form B against Level IIB, and unnamed forms as A", {
  # at 24 months Level IIB's 50th percentile is 60 words and its 55th 64, so
  # 63 words reach the 53rd (62.4); on Level IIA they reach the 51st
  out <- add_cdi_percentiles(english(instrument_type = "wsshort", measure = "prod",
                                     age = 24, rawscore = 63,
                                     short_form_version = c("B", "A", NA)))
  expect_equal(out$norm_percentile, c(53, 51, 51))
})

test_that("add_cdi_percentiles covers Spanish (Mexican) WG and WS", {
  # WS production at 24 months: 50th percentile 236 words, 51st 241. WG
  # comprehension at 12 months: 49th 85 words, 50th 87; for boys the 50th is
  # 84 and the 51st 86, for girls the 47th 84 and the 48th 86.
  cdi <- tibble(language = "Spanish (Mexican)",
                instrument_type = c("ws", "wg", "wg"),
                measure = c("prod", "comp", "comp"), age = c(24, 12, 12),
                rawscore = c(238, 85, 85),
                sex = c("unspecified", "male", "female"))
  out <- add_cdi_percentiles(cdi)
  expect_equal(out$norm_percentile, c(50, 49, 49))
  expect_equal(out$norm_percentile_sex, c(NA, 50, 47))
})

test_that("add_cdi_percentiles compares ages outside the norms with the nearest", {
  # WG comprehension at 18 months: 14th percentile 96 words, 15th 101. WS
  # production at 16 months: 16th 10 words, 17th 11; at 36 months: 50th 643
  # words, 51st 646.
  cdi <- english(instrument_type = c("wg", "ws", "ws"),
                 measure = c("comp", "prod", "prod"),
                 age = c(30, 12, 40), rawscore = c(100, 10, 643))
  expect_message(out <- add_cdi_percentiles(cdi),
                 "3 of 3 scores are at ages outside the norms")
  expect_equal(out$norm_age, c(18, 16, 36))
  expect_equal(out$norm_percentile, c(14, 16, 50))
})

test_that("add_cdi_percentiles leaves scores on forms without norms NA and says so", {
  cdi <- tibble(language = "French (Quebecois)", instrument_type = "ws",
                measure = "prod", age = 24, rawscore = 300)
  expect_message(out <- add_cdi_percentiles(cdi),
                 "1 of 1 scores are on forms without norms")
  expect_true(is.na(out$norm_age))
  expect_true(is.na(out$norm_percentile))
  # no sex column, so no sex-specific percentile either
  expect_true(is.na(out$norm_percentile_sex))
})

test_that("add_cdi_percentiles names the references of the norms it used", {
  cdi <- tibble(language = c("Spanish (Mexican)", "French (Quebecois)"),
                instrument_type = "ws", measure = "prod", age = 24,
                rawscore = 300)
  messages <- capture_messages(add_cdi_percentiles(cdi))
  references <- messages[grepl("Please cite", messages)]
  expect_match(references, "Spanish \\(Mexican\\): Jackson-Maldonado")
  expect_no_match(references, "English|French")
})

test_that("every language with norms has a reference", {
  norms <- read.csv(system.file("extdata", "cdi_norms.csv",
                                package = "peekbankr"))
  expect_setequal(names(norm_references), unique(norms$language))
})

test_that("add_cdi_percentiles names the columns it needs", {
  expect_error(add_cdi_percentiles(english(instrument_type = "wg")),
               "Missing required columns: measure, age, rawscore")
})

test_that("add_cdi_proportions divides by the words on the form", {
  out <- add_cdi_proportions(english(instrument_type = c("ws", "wgshort"),
                                     rawscore = c(340, 89)))
  expect_equal(out$n_items, c(680L, 89L))
  expect_equal(out$proportion, c(0.5, 1))
})

test_that("add_cdi_proportions leaves unknown forms NA and names them", {
  expect_message(
    out <- add_cdi_proportions(english(instrument_type = "not_a_form",
                                       rawscore = 1)),
    "English \\(American\\) not_a_form")
  expect_true(is.na(out$proportion))
})

test_that("nearest_cdi takes the closest score on each form and measure", {
  administrations <- tibble(administration_id = 1:3, subject_id = c(1, 1, 2),
                            age = c(18, 24, 12), dataset_name = "a",
                            tracker = "eyelink")
  cdi <- english(
    subject_id = c(1, 1, 1, 1, 1, 2),
    dataset_name = "a",
    instrument_type = c("wg", "wg", "wg", "ws", "ws", "wg"),
    measure = c("prod", "prod", "comp", "prod", "prod", "comp"),
    age = c(16, 19, 18, 26, 22, 20),
    rawscore = 1:6
  )
  out <- nearest_cdi(administrations, cdi, max_age_diff = 3) %>%
    dplyr::arrange(administration_id, measure)

  # every column of both, the shared dataset_name once
  expect_setequal(names(out), c(names(administrations), "language",
                                "instrument_type", "measure", "cdi_age",
                                "rawscore"))
  # administration 3 has no score within 3 months
  expect_equal(out$administration_id, c(1, 1, 2))
  expect_equal(out$instrument_type, c("wg", "wg", "ws"))
  expect_equal(out$measure, c("comp", "prod", "prod"))
  # administration 2 is 2 months from both ws scores and gets the earlier one
  expect_equal(out$cdi_age, c(18, 19, 22))

  out <- nearest_cdi(administrations, cdi, max_age_diff = 3,
                     prefer_later = TRUE) %>%
    dplyr::arrange(administration_id, measure)
  expect_equal(out$cdi_age, c(18, 19, 26))
})

test_that("nearest_cdi keeps every row of the table, in its order", {
  trials <- tibble(trial_id = 1:3, subject_id = c(2, 1, 1),
                   age = c(24, 18, 18))
  cdi <- english(subject_id = 1:2, instrument_type = "ws", measure = "prod",
                 age = c(18, 24))
  out <- nearest_cdi(trials, cdi, max_age_diff = 3)
  expect_equal(out$trial_id, 1:3)
  expect_equal(out$cdi_age, c(24, 18, 18))
})

test_that("nearest_cdi takes a score in each language", {
  administrations <- tibble(administration_id = 1, subject_id = 1, age = 24)
  cdi <- tibble(subject_id = 1, instrument_type = "ws", measure = "prod",
                language = c("English (American)", "Spanish (Mexican)"),
                age = c(23, 25))
  out <- nearest_cdi(administrations, cdi, max_age_diff = 3)
  expect_setequal(out$language, c("English (American)", "Spanish (Mexican)"))
})

test_that("nearest_cdi takes a score on each WS short form", {
  administrations <- tibble(administration_id = 1, subject_id = 1, age = 24)
  cdi <- english(subject_id = 1, instrument_type = "wsshort", measure = "prod",
                 short_form_version = c("A", "B", "B"), age = c(23, 25, 26))
  out <- nearest_cdi(administrations, cdi, max_age_diff = 3)
  expect_equal(out$short_form_version, c("A", "B"))
  expect_equal(out$cdi_age, c(23, 25))
})

test_that("nearest_cdi stops when df and cdi disagree on a column they share", {
  # a language column of the table's own would otherwise decide which
  # language's scores are matched
  administrations <- tibble(administration_id = 1, subject_id = 1, age = 24,
                            language = "English (American)")
  cdi <- tibble(subject_id = 1, instrument_type = "ws", measure = "prod",
                language = c("English (American)", "Spanish (Mexican)"),
                age = c(23, 25))
  expect_error(nearest_cdi(administrations, cdi, max_age_diff = 3),
               "different values in `language` for the same subject")
})

test_that("add_cdi_percentiles gives the same before and after nearest_cdi", {
  administrations <- tibble(administration_id = 1:2, subject_id = 1:2,
                            age = c(18, 25))
  cdi <- english(subject_id = 1:2, instrument_type = "ws", measure = "prod",
                 sex = "female", age = c(20, 24), rawscore = c(50, 280))

  before <- nearest_cdi(administrations, add_cdi_percentiles(cdi),
                        max_age_diff = 3)
  after <- add_cdi_percentiles(nearest_cdi(administrations, cdi,
                                           max_age_diff = 3))
  # the norms are those of the scores' ages, not the administrations'
  expect_equal(after$norm_age, c(20, 24))
  expect_equal(after, before)
})
