library(tibble)

# Child 1 (dataset a, which maps Doggy and fish) has a WG form and the lab's
# own list at 15 months and another WG form at 20. Child 2 (dataset b, no map)
# has a WG form with both fish, and b has a fish trial of its own.
items_release <- function() {
  list(
    datasets = tibble(
      dataset_id = 0:1,
      dataset_name = c("a", "b"),
      dataset_aux_data = c(
        '{"cdi_item_map": {"label": ["Doggy", "fish"], "language": ["eng", "eng"],
                           "item": ["dog", "fish (animal)"]}}',
        NA
      )
    ),
    subjects = tibble(
      subject_id = 1:2,
      dataset_id = 0:1,
      subject_aux_data = c(
        '{"cdi_items": [
          {"instrument_type": "wg", "language": "English (American)", "age": 15,
           "items": {"item": ["ball", "dog", "fish (animal)", "fish (food)", "kitty"],
                     "understands": [true, true, true, false, false],
                     "produces": [true, false, false, false, false]}},
          {"instrument_type": "custom", "language": "English (American)", "age": 15,
           "items": {"item": ["kitty"], "understands": [true], "produces": [true],
                     "raw_value": ["says"]}},
          {"instrument_type": "wg", "language": "English (American)", "age": 20,
           "items": {"item": ["ball"], "understands": [true], "produces": [true]}}
        ]}',
        '{"cdi_items": [
          {"instrument_type": "wg", "language": "English (American)", "age": 15,
           "items": {"item": ["fish (animal)", "fish (food)"],
                     "understands": [true, true], "produces": [false, false]}}
        ]}'
      )
    ),
    stimuli = tibble(stimulus_id = 0:5,
                     original_stimulus_label = c("Ball", "Doggy", "fish", "kitty", "blicket", "fish"),
                     dataset_id = c(0L, 0L, 0L, 0L, 0L, 1L)),
    trial_types = tibble(trial_type_id = 0:3, target_id = c(0L, 1L, 2L, 5L),
                         distractor_id = c(1L, 3L, 4L, 4L), full_phrase_language = "eng")
  )
}

test_that("nearest_cdi_items adds the answers for each trial's target and distractor", {
  # a row per timepoint, so trial types repeat
  df <- tibble(subject_id = 1L, age = 16, trial_type_id = c(2L, 0L, 1L, 0L))
  out <- nearest_cdi_items(df, items_release(), max_age_diff = 3)

  expect_equal(names(out), c(names(df), paste0(
    rep(c("target_", "distractor_"), each = 4),
    c("cdi_item", "understands", "produces", "cdi_age")
  )))
  # Ball matches ball, Doggy and fish go through the map, blicket matches nothing
  expect_equal(out$target_cdi_item, c("fish (animal)", "ball", "dog", "ball"))
  expect_equal(out$distractor_cdi_item, c(NA, "dog", "kitty", "dog"))
  expect_equal(out$target_understands, c(TRUE, TRUE, TRUE, TRUE))
  # kitty is on both forms at 15 and the lab's own list wins
  expect_equal(out$distractor_produces, c(NA, FALSE, TRUE, FALSE))
  expect_equal(out$target_cdi_age, c(15, 15, 15, 15))
})

test_that("nearest_cdi_items takes the closest form within max_age_diff", {
  df <- tibble(subject_id = 1L, age = c(17.5, 18, 24), trial_type_id = 0L)
  out <- nearest_cdi_items(df, items_release(), max_age_diff = 3)
  # ball at 17.5 is as close to 15 as to 20 and gets the earlier form;
  # at 24 both forms are too far
  expect_equal(out$target_cdi_age, c(15, 20, NA))
  expect_equal(out$distractor_cdi_age, c(15, 15, NA))
})

test_that("nearest_cdi_items matches an item with a qualifier only through the map", {
  df <- tibble(subject_id = 1:2, age = 15, trial_type_id = c(2L, 3L))
  out <- nearest_cdi_items(df, items_release(), max_age_diff = 3)
  expect_equal(out$target_cdi_item, c("fish (animal)", NA))
})

test_that("nearest_cdi_items only counts forms in the trial's language", {
  release <- items_release()
  # "table" is on a bilingual child's English form at 15 and French form at 16
  release$subjects$subject_aux_data[1] <- '{"cdi_items": [
    {"instrument_type": "wg", "language": "English (American)", "age": 15,
     "items": {"item": ["table"], "understands": [true], "produces": [false]}},
    {"instrument_type": "wg", "language": "French (Quebecois)", "age": 16,
     "items": {"item": ["table"], "understands": [false], "produces": [false]}}
  ]}'
  release$stimuli <- tibble(stimulus_id = 0L, original_stimulus_label = "table", dataset_id = 0L)
  release$trial_types <- tibble(trial_type_id = 0:3, target_id = 0L, distractor_id = 0L,
                                full_phrase_language = c("eng", "fre", "multiple", "ger"))
  df <- tibble(subject_id = 1L, age = 16, trial_type_id = 0:3)
  out <- nearest_cdi_items(df, release, max_age_diff = 3)
  # the English trial skips the closer French form, and the mixed and German
  # trials have no form
  expect_equal(out$target_cdi_age, c(15, 16, NA, NA))
  expect_equal(out$target_understands, c(TRUE, FALSE, NA, NA))
})

test_that("nearest_cdi_items applies a cdi_item_map entry only to trials in its language", {
  release <- items_release()
  # garage is "garage" on the English form and "garage (essence)" on the French one
  release$subjects$subject_aux_data[1] <- '{"cdi_items": [
    {"instrument_type": "wg", "language": "English (American)", "age": 15,
     "items": {"item": ["garage"], "understands": [true], "produces": [false]}},
    {"instrument_type": "wg", "language": "French (Quebecois)", "age": 15,
     "items": {"item": ["garage (essence)"], "understands": [false], "produces": [false]}}
  ]}'
  release$datasets$dataset_aux_data[1] <-
    '{"cdi_item_map": {"label": ["garage"], "language": ["fre"], "item": ["garage (essence)"]}}'
  release$stimuli <- tibble(stimulus_id = 0L, original_stimulus_label = "garage", dataset_id = 0L)
  release$trial_types <- tibble(trial_type_id = 0:1, target_id = 0L, distractor_id = 0L,
                                full_phrase_language = c("eng", "fre"))
  df <- tibble(subject_id = 1L, age = 15, trial_type_id = 0:1)
  out <- nearest_cdi_items(df, release, max_age_diff = 3)
  expect_equal(out$target_cdi_item, c("garage", "garage (essence)"))
})

test_that("nearest_cdi_items works when no dataset has a cdi_item_map", {
  release <- items_release()
  release$datasets$dataset_aux_data <- NA
  df <- tibble(subject_id = 1L, age = 15, trial_type_id = 0L)
  expect_equal(nearest_cdi_items(df, release, max_age_diff = 3)$target_cdi_item, "ball")
})

test_that("nearest_cdi_items adds every column of the matched item with detailed", {
  df <- tibble(subject_id = 1L, age = 15, trial_type_id = 1L)
  out <- nearest_cdi_items(df, items_release(), max_age_diff = 3, detailed = TRUE)
  expect_equal(out$target_instrument_type, "wg")
  expect_equal(out$distractor_instrument_type, "custom")
  expect_equal(out$distractor_raw_value, "says")
})

test_that("nearest_cdi_items stops on a release without item-level CDI data", {
  release <- items_release()
  release$subjects$subject_aux_data <- NA
  df <- tibble(subject_id = 1L, age = 15, trial_type_id = 0L)
  expect_error(nearest_cdi_items(df, release, max_age_diff = 3),
               "no item-level CDI data")
})
