#' Expand one key of a table's aux data into rows
#'
#' Reads one key from the JSON in a table's `*_aux_data` column and turns what
#' the key holds into rows:
#'
#' * An array of objects, like `cdi_responses`, gives the rows of each object.
#' * A single object gives its rows.
#' * A plain value, or an array of them, gives one column named after the key,
#'   with a row per value.
#'
#' An object gives one row with a column per key, except that
#'
#' * a key holding an object gives that object's keys as columns instead of a
#'   column of its own;
#' * keys holding arrays give one row per array position, with the object's
#'   other values repeated on every row. These arrays must be equally long.
#'
#' A `cdi_items` record shows both: `{"instrument_type": "wg", "items": {"item":
#' ["baa baa", "dog"]}}` gives two rows, with the columns `instrument_type` and
#' `item`.
#'
#' A row of the table whose aux data lacks the key gives no rows. Every other
#' row's columns repeat on each row its aux data gives. A column from the aux
#' data with the name of a column of the table is dropped, with a warning.
#'
#' @param df A Peekbank table with a `*_aux_data` column, e.g. `pb$subjects`
#' @param key The aux key to expand, e.g. `"cdi_responses"`
#'
#' @return A tibble with the table's columns, without the aux column, followed
#'   by the columns from `key`
#' @export
#'
#' @examples
#' \dontrun{
#' pb <- peekbank("2026.1")
#' cdi <- unnest_aux(pb$subjects, "cdi_responses")
#' exposures <- unnest_aux(pb$subjects, "lang_exposures")
#' words <- unnest_aux(pb$subjects, "cdi_items")
#' }
unnest_aux <- function(df, key) {
  aux_col <- grep("_aux_data$", names(df), value = TRUE)
  if (length(aux_col) != 1) {
    stop("`df` needs exactly one *_aux_data column", call. = FALSE)
  }
  table_cols <- dplyr::as_tibble(df)[setdiff(names(df), aux_col)]

  row_tables <- lapply(df[[aux_col]], function(aux_text) {
    json <- if (is.na(aux_text)) NULL else jsonlite::fromJSON(aux_text, simplifyVector = FALSE)[[key]]
    if (length(json) == 0) return(NULL)
    tabulate_json(json, key)
  })
  n_rows <- vapply(row_tables, function(table) if (is.null(table)) 0L else nrow(table), integer(1))
  key_cols <- dplyr::bind_rows(row_tables)

  name_clashes <- intersect(names(key_cols), names(table_cols))
  if (length(name_clashes) > 0) {
    warning("Dropped columns from the aux data that repeat a column of the table: ",
            paste(name_clashes, collapse = ", "), call. = FALSE)
    key_cols <- key_cols[setdiff(names(key_cols), name_clashes)]
  }
  # a row without the key gets zero copies, so it drops out
  dplyr::bind_cols(tidyr::uncount(table_cols, .env$n_rows), key_cols)
}

# Parsed JSON as a table:
# * an object gives its rows
# * an array of objects gives the rows of each object
# * a plain value, or an array of them, gives one column named after `key`
tabulate_json <- function(json, key) {
  if (is_object(json)) return(tabulate_object(json))
  if (all(vapply(json, is_object, logical(1)))) return(dplyr::bind_rows(lapply(json, tabulate_object)))
  dplyr::tibble(!!key := as_vector(json))
}

# An object as a table:
# * one row, with a column per key
# * a key holding an object gives that object's keys as columns instead
# * keys holding arrays give one row per array position, with the other values
#   repeated
# For example
#   {"instrument_type": "wg", "items": {"item": ["baa baa", "dog"], "understands": [true, false]}}
# becomes
#   instrument_type  item     understands
#   wg               baa baa  TRUE
#   wg               dog      FALSE
tabulate_object <- function(object) {
  # as_tibble() would repeat a one-element array next to longer ones
  arrays <- Filter(is_array, object)
  if (length(unique(lengths(arrays))) > 1) {
    stop("Arrays of different lengths: ", paste(names(arrays), collapse = ", "), call. = FALSE)
  }
  columns <- lapply(object, function(value) {
    if (is_object(value)) tabulate_object(value) else as_vector(value)
  })
  tidyr::unpack(dplyr::as_tibble(columns), dplyr::where(is.data.frame))
}

# jsonlite reads a JSON object as a named list and an array as an unnamed one
is_object <- function(json) is.list(json) && !is.null(names(json))
is_array <- function(json) is.list(json) && is.null(names(json))

# an array or plain value as a vector, with null as NA
as_vector <- function(json) {
  if (is.null(json)) return(NA)
  unlist(lapply(json, function(value) if (is.null(value)) NA else value))
}
