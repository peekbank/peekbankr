# The checks of ds.validate_table() on hand-written tables. Each table check
# also runs on its own, so its cases only need the columns it reads.

library(tibble)

# .msg() wraps a long message over several elements, starting each new one
# with a space, so pasting them back together gives the message again
error_text <- function(result) paste(result$errors, collapse = "")

aoi_timepoints <- tibble(aoi_timepoint_id = 0:2, aoi = "target",
                         administration_id = 0L, t_norm = c(0L, 25L, 50L),
                         trial_id = 0L)

cdi_json <- function(language = "English (American)", rawscore = 300) {
  sprintf('{"instrument_type": "ws", "measure": "prod", "age": 24, "rawscore": %s, "language": "%s"}',
          rawscore, language)
}
subjects <- function(...) {
  tibble(lab_subject_id = paste0("s", seq_along(c(...))), subject_aux_data = c(...))
}
with_cdi <- function(...) sprintf('{"cdi_responses": [%s]}', paste(c(...), collapse = ", "))

# one cdi_items record, valid unless changed; a NULL removes a field or array
item_form <- function(...) {
  utils::modifyList(list(
    instrument_type = "wg", language = "English (American)", age = 16, source = "raw_data",
    wordbank_version = "v3.4",
    items = list(item = c("dog", "cat"), wordbank_item_id = c("item_57", "item_60"),
                 understands = c(TRUE, NA), produces = c(FALSE, FALSE))
  ), list(...))
}
with_items <- function(...) {
  as.character(jsonlite::toJSON(list(cdi_items = list(...)), auto_unbox = TRUE, na = "null"))
}

test_that("ds.validate_table passes a valid table", {
  expect_equal(peekbankr:::ds.validate_table(aoi_timepoints, "aoi_timepoints", FALSE, "."),
               list(errors = NULL, warnings = list()))
})

test_that("ds.validate_table reports timepoints off the 40 Hz grid once", {
  off_grid <- dplyr::mutate(aoi_timepoints, t_norm = c(0L, 30L, 50L))
  expect_equal(peekbankr:::ds.validate_table(off_grid, "aoi_timepoints", FALSE, ".")$errors,
               "- Column t_norm in table aoi_timepoints is not sampled at 40HZ.")
})

test_that("ds.validate_table reports a missing t_norm instead of stopping", {
  out <- peekbankr:::ds.validate_table(dplyr::select(aoi_timepoints, -"t_norm"), "aoi_timepoints", FALSE, ".")
  expect_match(error_text(out), "Cannot locate required field: t_norm")
})

test_that("check_fields holds the columns against the schema", {
  out <- peekbankr:::check_fields(
    dplyr::mutate(aoi_timepoints[1:2, ], aoi_timepoint_id = c(1L, 3L), trial_id = NULL,
                  extra = 1),
    "aoi_timepoints", TRUE)
  expect_match(error_text(out), "invalid columns found in aoi_timepoints: extra")
  expect_match(error_text(out), "Cannot locate required field: trial_id")
  expect_match(error_text(out), "aoi_timepoint_id should start at 0")
  expect_match(error_text(out), "aoi_timepoint_id is missing ids in its sequence")
})

test_that("check_fields lets nullable fields be left out when asked to", {
  expect_match(error_text(peekbankr:::check_fields(tibble(subject_id = 0L), "subjects", TRUE)),
               "Cannot locate required field: sex")
  expect_null(peekbankr:::check_fields(tibble(subject_id = 0L), "subjects", FALSE)$errors)
})

test_that("check_fields names the values a field with choices does not allow", {
  out <- peekbankr:::check_fields(tibble(subject_id = 0:1, sex = c("female", "f")), "subjects", FALSE)
  expect_match(error_text(out), "sex has values that are not allowed: f\\. Allowed are female, male")

  trial_types <- tibble(trial_type_id = 0:1, full_phrase_language = c("eng", "english"))
  out <- peekbankr:::check_fields(trial_types, "trial_types", FALSE)
  expect_match(error_text(out), "not allowed: english\\. Allowed are the codes of ds.list_language_choices\\(\\)\\.$")
})

test_that("check_subjects names the native languages the schema lacks", {
  out <- peekbankr:::check_subjects(tibble(native_language = c("eng", "eng, spa", "english", "english")))
  expect_match(error_text(out), "not in the allowed language list: english\\. Please")
  # a missing column is check_fields()'s to report
  expect_equal(peekbankr:::check_subjects(tibble(subject_id = 0L)), list())
})

test_that("check_subject_aux holds CDI data against cdi_expected", {
  expect_equal(peekbankr:::check_subject_aux(subjects(with_cdi(cdi_json())), TRUE),
               list(errors = NULL, warnings = list()))
  expect_equal(peekbankr:::check_subject_aux(subjects(with_cdi(cdi_json())), FALSE)$errors,
               "No cdi expected, but CDI data found")
  no_cdi <- subjects('{"lang_exposures": [{"language": "eng", "exposure": 50}]}')
  expect_match(error_text(peekbankr:::check_subject_aux(no_cdi, TRUE)), "No CDI data found")
})

test_that("check_subject_aux wants Wordbank's language names", {
  expect_output(out <- peekbankr:::check_subject_aux(subjects(with_cdi(cdi_json("English"))), TRUE),
                "English")
  expect_match(error_text(out), "CDI responses that have a language that does not follow")

  measures <- subjects('{"lang_measures": [{"instrument_type": "x", "language": "Klingon", "rawscore": 3}]}')
  expect_match(error_text(peekbankr:::check_subject_aux(measures, FALSE)),
               "lang_measures entries with a language .* Klingon")
})

test_that("check_subject_aux warns about a subject's duplicate CDI scores", {
  out <- peekbankr:::check_subject_aux(
    subjects(with_cdi(cdi_json(rawscore = 300), cdi_json(rawscore = 310)), with_cdi(cdi_json())),
    TRUE)
  expect_null(out$errors)
  expect_equal(out$warnings, list(cdi_collision = "- Duplicate CDI entries found for subject(s): s1"))
})

test_that("check_subject_aux wants a short_form_version of A or B, on WS short scores only", {
  short <- function(version, instrument = "wsshort") {
    sub('"ws"', sprintf('"%s", "short_form_version": "%s"', instrument, version), cdi_json())
  }
  # forms A and B at the same age are two scores, not a duplicate
  out <- peekbankr:::check_subject_aux(subjects(with_cdi(short("A"), short("B")), with_cdi(cdi_json())), TRUE)
  expect_equal(out, list(errors = NULL, warnings = list()))
  expect_match(error_text(peekbankr:::check_subject_aux(subjects(with_cdi(short("C"))), TRUE)),
               "short_form_version other than A or B")
  expect_match(error_text(peekbankr:::check_subject_aux(subjects(with_cdi(short("A", "ws"))), TRUE)),
               "short_form_version on a form other than wsshort")
})

test_that("check_subject_aux warns about a word given twice for one form and age", {
  for (twice in list(with_items(item_form(), item_form()),
                     with_items(item_form(items = list(item = c("dog", "dog")))))) {
    out <- peekbankr:::check_subject_aux(subjects(twice), FALSE)
    expect_null(out$errors)
    expect_match(paste(out$warnings$cdi_collision, collapse = ""), "list the same item twice .*: s1")
  }
  # with duplicate scores too, the one warning names both
  both <- sub("}$", paste0(", ", sub("^\\{", "", with_items(item_form(), item_form()))),
              with_cdi(cdi_json(), cdi_json()))
  warning <- paste(peekbankr:::check_subject_aux(subjects(both), TRUE)$warnings$cdi_collision, collapse = "")
  expect_match(warning, "list the same item twice")
  expect_match(warning, "Duplicate CDI entries found for subject(s): s1", fixed = TRUE)
})

test_that("check_trial_types and check_stimuli want rows that differ beyond their id", {
  expect_match(error_text(peekbankr:::check_trial_types(tibble(trial_type_id = 0:1, condition = "a"))),
               "trial types are not unique")
  expect_null(peekbankr:::check_trial_types(tibble(trial_type_id = 0:1, condition = c("a", "b")))$errors)

  dir <- tempfile()
  dir.create(file.path(dir, "processed_data"), recursive = TRUE)
  dir.create(file.path(dir, "raw_data"))
  stimuli <- tibble(stimulus_id = 0:1, stimulus_image_path = NA_character_)
  expect_match(error_text(peekbankr:::check_stimuli(stimuli, file.path(dir, "processed_data"))),
               "stimulus entries are not unique")
})

test_that("check_stimuli wants images that exist, in jpg or png", {
  dir <- tempfile()
  dir.create(file.path(dir, "processed_data"), recursive = TRUE)
  dir.create(file.path(dir, "raw_data"))
  file.create(file.path(dir, "raw_data", c("dog.jpg", "cat.gif")))
  stimuli <- tibble(stimulus_id = 0:2, stimulus_image_path = c("dog.jpg", "cat.gif", "Dog.jpg"))

  out <- peekbankr:::check_stimuli(stimuli, file.path(dir, "processed_data"))
  # case matters even where the file system ignores it
  expect_equal(out$errors, "- stimulus filepaths not found: Dog.jpg")
  expect_match(paste(out$warnings$stimulus_image_filetype, collapse = ""),
               "unsupported format .*: cat.gif$")

  expect_message(peekbankr:::check_stimuli(stimuli, file.path(tempfile(), "processed_data")),
                 "raw_data directory not found")
})

test_that("check_administrations converts lab ages by their unit", {
  # whole years count from the middle of the year
  admins <- tibble(lab_age = c(18, 2, 730.5), lab_age_units = c("months", "years", "days"),
                   age = c(18, 30, 24))
  expect_null(peekbankr:::check_administrations(admins)$errors)
  expect_match(error_text(peekbankr:::check_administrations(dplyr::mutate(admins, age = c(18, 24, 24)))),
               "some ages do not match")
})

test_that("check_trials wants excluded set, and reasons only on excluded trials", {
  # an NA excluded is reported once, with or without a reason
  expect_equal(error_text(peekbankr:::check_trials(tibble(excluded = c(FALSE, NA),
                                                          exclusion_reason = c(NA, "fussy")))),
               "- Column 'excluded' contains NA values. All trials must have excluded set to TRUE or FALSE.")
  expect_match(error_text(peekbankr:::check_trials(tibble(excluded = c(FALSE, TRUE),
                                                          exclusion_reason = "fussy"))),
               "exclusion reasons even though they are marked as included")
  expect_null(peekbankr:::check_trials(tibble(excluded = c(FALSE, TRUE),
                                              exclusion_reason = c("", "fussy")))$errors)
})

test_that("the table checks pass over columns the table lacks", {
  expect_equal(peekbankr:::check_trial_types(tibble(condition = "a")), list())
  expect_equal(peekbankr:::check_administrations(tibble(lab_age = 1, age = 1)), list())
  expect_null(peekbankr:::check_trials(tibble(excluded = FALSE))$errors)
  expect_null(peekbankr:::check_stimuli(tibble(stimulus_id = 0L), tempdir())$errors)
  # without the aux column there is no CDI data, and without lab_subject_id it
  # is still checked
  expect_equal(peekbankr:::check_subject_aux(tibble(lab_subject_id = "a"), TRUE)$errors,
               "No CDI data found, check subjects.csv and the column specification")
  expect_equal(peekbankr:::check_subject_aux(tibble(subject_aux_data = with_cdi(cdi_json())), TRUE),
               list(errors = NULL, warnings = list()))
})

test_that("check_subject_aux accepts item-level CDI records that follow the specification", {
  custom <- item_form(instrument_type = "custom", wordbank_version = NULL,
                      items = list(wordbank_item_id = NULL, raw_value = c("Says", "DK")))
  short <- item_form(instrument_type = "wsshort", short_form_version = "B", age = 24)
  unnamed_short <- item_form(instrument_type = "wsshort", age = 26)
  out <- peekbankr:::check_subject_aux(subjects(with_items(item_form(), custom), with_items(short, unnamed_short)), FALSE)
  expect_equal(out, list(errors = NULL, warnings = list()))
})

test_that("check_subject_aux names what is wrong with item-level CDI records", {
  broken <- list(
    "instrument_type other than" = item_form(instrument_type = "wsx"),
    "language that does not follow" = item_form(language = "English"),
    "source other than raw_data" = item_form(source = "lab"),
    "short_form_version other than A or B" = item_form(instrument_type = "wsshort", short_form_version = "C"),
    "short_form_version on a form other than wsshort" = item_form(short_form_version = "A"),
    "standard form without a wordbank_version" = item_form(wordbank_version = "current"),
    "custom list with a wordbank_version" = item_form(instrument_type = "custom", items = list(wordbank_item_id = NULL)),
    "cannot be read into one row per word" = item_form(items = list(produces = c(FALSE, FALSE, TRUE))),
    "empty item" = item_form(items = list(item = c("dog", ""))),
    "understands or produces other than" = item_form(items = list(understands = c("yes", "no"))),
    "standard form without wordbank_item_id" = item_form(items = list(wordbank_item_id = NULL)),
    "standard form with raw_value" = item_form(items = list(raw_value = c("x", "y")))
  )
  for (problem in names(broken)) {
    out <- peekbankr:::check_subject_aux(subjects(with_items(broken[[problem]])), FALSE)
    expect_match(error_text(out), problem, fixed = TRUE, info = problem)
  }
  # a one-element array next to longer ones is not repeated onto every word
  short <- peekbankr:::check_subject_aux(subjects(with_items(item_form(items = list(produces = I(FALSE))))), FALSE)
  expect_match(error_text(short), "Arrays of different lengths: item, wordbank_item_id, understands, produces")
  # a missing field is reported as missing, not also as a wrong value
  no_source <- peekbankr:::check_subject_aux(subjects(with_items(item_form(source = NULL))), FALSE)
  expect_equal(error_text(no_source),
               "- Some subject(s) have cdi_items records without instrument_type, language, age or source: s1.")
  extra <- peekbankr:::check_subject_aux(subjects(with_items(item_form(lab_code = "x"))), FALSE)
  expect_match(error_text(extra), "fields that are not part of the specification", fixed = TRUE)
})

test_that("check_cdi_item_map wants three string arrays, each label once per language, mapped to an item on a form in that language", {
  # the subject's English form has dog and cat; the dataset has English and French trials
  check <- function(map) {
    tables <- list(datasets = tibble(dataset_id = 0L, dataset_aux_data = map),
                   subjects = subjects(with_items(item_form())),
                   trial_types = tibble(full_phrase_language = c("eng", "fre")))
    paste(peekbankr:::check_cdi_item_map(tables), collapse = "")
  }
  map <- function(label, language, item, extra = "") {
    sprintf('{"cdi_item_map": {"label": %s, "language": %s, "item": %s%s}}', label, language, item, extra)
  }
  expect_equal(check(map('["doggy", "kitty"]', '["eng", "eng"]', '["dog", "cat"]')), "")
  expect_equal(check(NA), "")
  expect_match(check(map('["doggy", "kitty"]', '["eng", "eng"]', '["dog"]')),
               "cannot be read into one row per label")
  expect_match(check('{"cdi_item_map": {"label": ["doggy"], "item": ["dog"]}}'),
               "needs the arrays label, language and item")
  expect_match(check(map('["doggy"]', '["eng"]', '["dog"]', ', "note": ["x"]')),
               "has fields other than label, language and item: note")
  expect_match(check(map("[1]", '["eng"]', '["dog"]')), "has arrays that are not strings: label")
  expect_match(check(map('["doggy", ""]', '["eng", "eng"]', '["dog", "cat"]')),
               "has empty entries at positions: 2")
  expect_match(check(map('["doggy"]', '["English (American)"]', '["dog"]')),
               "gives languages no trial type of the dataset has: English (American)", fixed = TRUE)
  expect_match(check(map('["doggy", "doggy"]', '["eng", "eng"]', '["dog", "dog"]')),
               "gives these labels more than once: eng: doggy")
  expect_match(check(map('["fish"]', '["eng"]', '["fish (animal)"]')),
               "no cdi_items record in that language has: eng: fish (animal)", fixed = TRUE)
  expect_match(check(map('["chien"]', '["fre"]', '["dog"]')),
               "no cdi_items record in that language has: fre: dog", fixed = TRUE)
})

