# offline unit tests for unnest_aux on synthetic aux JSON

library(tibble)

subjects <- tibble(
  subject_id = 1:4,
  sex = c("female", "male", "female", "male"),
  subject_aux_data = c(
    '{"native_language_non_iso": "Greenlandic", "cdi_responses": [{"instrument_type": "ws", "rawscore": 10}, {"instrument_type": "wg", "rawscore": 5}]}',
    NA_character_,
    '{"cdi_responses": [{"instrument_type": "ws", "rawscore": 7}]}',
    '{"lang_exposures": [{"language": "Danish", "exposure": 100}]}'
  )
)

test_that("a key of records gives one row per record, keeping the table's columns", {
  out <- unnest_aux(subjects, "cdi_responses")
  expect_equal(out$subject_id, c(1L, 1L, 3L))
  expect_equal(out$sex, c("female", "female", "female"))
  expect_equal(out$rawscore, c(10, 5, 7))
  expect_false("subject_aux_data" %in% names(out))
})

test_that("a key of one value becomes a column named after it", {
  out <- unnest_aux(subjects, "native_language_non_iso")
  expect_equal(out$subject_id, 1L)
  expect_equal(out$native_language_non_iso, "Greenlandic")
})

test_that("a key no row has gives no rows", {
  out <- unnest_aux(subjects, "not_a_key")
  expect_equal(nrow(out), 0)
  expect_equal(names(out), c("subject_id", "sex"))
})

test_that("an aux field repeating a table column is dropped with a warning", {
  df <- tibble(
    lab_subject_id = "a",
    subject_aux_data = '{"lang_exposures": [{"language": "Danish", "exposure": 100, "lab_subject_id": "b"}]}'
  )
  expect_warning(out <- unnest_aux(df, "lang_exposures"), "lab_subject_id")
  expect_equal(out$lab_subject_id, "a")
})

test_that("a table without an aux column is refused", {
  expect_error(unnest_aux(tibble(subject_id = 1), "cdi_responses"),
               "exactly one \\*_aux_data column")
})

test_that("a field of equal-length arrays gives one row per array position", {
  df <- tibble(
    lab_subject_id = c("a", "b"),
    subject_aux_data = c(
      '{"cdi_items": [{"instrument_type": "wg", "age": 16, "items": {"item": ["baa baa", "dog"], "wordbank_item_id": ["item_1", "item_57"], "understands": [true, null], "produces": [false, true]}}, {"instrument_type": "custom", "age": 16, "items": {"item": ["blicket"], "understands": [true], "produces": [null], "raw_value": ["DK"]}}]}',
      '{"cdi_items": [{"instrument_type": "wgshort", "age": 18, "items": {"item": ["moo"], "wordbank_item_id": ["item_6"], "understands": [false], "produces": [false]}}]}'
    )
  )
  out <- unnest_aux(df, "cdi_items")
  expect_equal(out$lab_subject_id, c("a", "a", "a", "b"))
  expect_equal(out$instrument_type, c("wg", "wg", "custom", "wgshort"))
  expect_equal(out$item, c("baa baa", "dog", "blicket", "moo"))
  expect_equal(out$understands, c(TRUE, NA, TRUE, FALSE))
  expect_equal(out$wordbank_item_id, c("item_1", "item_57", NA, "item_6"))
  expect_equal(out$raw_value, c(NA, NA, "DK", NA))
})

test_that("a key holding equal-length arrays gives one row per array position", {
  df <- tibble(dataset_id = 0L,
               dataset_aux_data = '{"cdi_item_map": {"label": ["doggy", "cowie"], "item": ["dog", "cow"]}}')
  out <- unnest_aux(df, "cdi_item_map")
  expect_equal(out$label, c("doggy", "cowie"))
  expect_equal(out$item, c("dog", "cow"))
})

test_that("a field holding an object of single values gives its keys as columns", {
  df <- tibble(lab_subject_id = "a",
               subject_aux_data = '{"lang_exposures": [{"language": "Danish", "source": {"who": "mother", "hours": 30}}]}')
  out <- unnest_aux(df, "lang_exposures")
  expect_equal(nrow(out), 1)
  expect_equal(out$who, "mother")
  expect_equal(out$hours, 30)
})

test_that("arrays of different lengths in one object are refused", {
  df <- tibble(lab_subject_id = "a",
               subject_aux_data = '{"cdi_items": [{"items": {"item": ["baa baa", "dog"], "produces": [true]}}]}')
  expect_error(unnest_aux(df, "cdi_items"), "Arrays of different lengths: item, produces")
})

