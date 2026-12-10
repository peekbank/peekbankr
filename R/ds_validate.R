# Houses ds.validate_for_db_import(), which the import scripts run on a dataset's
# processed CSVs.

collapse_warnings <- function(warnings) {
  vapply(warnings, function(w) paste(w, collapse = " "), character(1))
}

#' Check if a file exists with exact case sensitivity
#'
#' @param ... character vectors, containing file paths
#'
#' @return logical value: TRUE if the file exists with the exact same case,
#'   FALSE otherwise
#'
#' @examples
#' \dontrun{
#' exists <- file.exists.case.sensitive("path/to/image.jpg")
#' }
#'
#' @keywords internal
file.exists.case.sensitive <- function(...) {
  paths <- file.path(...)

  sapply(paths, function(path) {
    if (!file.exists(path)) {
      return(FALSE)
    }

    path_parts <- strsplit(path, .Platform$file.sep)[[1]]
    filename <- path_parts[length(path_parts)]
    dir_path <- if(length(path_parts) > 1) {
      paste(path_parts[-length(path_parts)], collapse = .Platform$file.sep)
    } else {
      "."
    }

    files_in_dir <- list.files(dir_path)

    return(filename %in% files_in_dir)
  })
}


#' Check if a dataframe/table is compliant to peekbank json before database
#' import
#'
#' @param df_table the dataframe to be saved
#' @param table_type the type of dataframe, for the most updated table types
#'   specified by schema, please use ds.list_ds_tables()
#' @param cdi_expected specifies whether cdi_data is to be expected to be
#'   present in the imported data; only relevant for subjects table
#' @param dir_csv the folder directory containing all the csv files, used for
#'   stimulus image path validation
#' @param is_null_field_required by default is set to TRUE which means that
#'   all the columns in the json file are required; when user specifically
#'   sets this to FALSE, then the fields that are allowed null values are not
#'   required.
#'
#' @return A list with two elements:
#'   \describe{
#'     \item{errors}{Character vector of validation errors (blocking), or NULL if none.}
#'     \item{warnings}{Named list of validation warnings (suppressable). Names are warning IDs
#'       (e.g. \code{"cdi_collision"}).}
#'   }
#'
#' @examples
#' \dontrun{
#' result <- ds.validate_table(df_table = df_table, table_type = "xy_data",
#'                             cdi_expected = FALSE,
#'                             dir_csv = "../processed_data")
#' result$errors    # blocking issues
#' result$warnings  # warnings that can be opted out of on a case by case basis
#' }
#'
#' @noRd
ds.validate_table <- function(df_table, table_type, cdi_expected, dir_csv, is_null_field_required = TRUE) {
  checks <- c(
    list(check_fields(df_table, table_type, is_null_field_required)),
    # the table checks skip what needs a column the table lacks, as
    # check_fields() reports that
    switch(table_type,
           aoi_timepoints = ,
           xy_timepoints = list(check_timepoints(df_table, table_type)),
           subjects = list(check_subjects(df_table),
                           check_subject_aux(df_table, cdi_expected)),
           trial_types = list(check_trial_types(df_table)),
           stimuli = list(check_stimuli(df_table, dir_csv)),
           administrations = list(check_administrations(df_table)),
           trials = list(check_trials(df_table)))
  )

  msg_error <- c()
  msg_warning <- list()
  for (check in checks) {
    msg_error <- c(msg_error, check$errors)
    msg_warning <- c(msg_warning, check$warnings)
  }
  return(list(errors = msg_error, warnings = msg_warning))
}

# We check every table against this: columns against the schema and each
# field's values against the field's type and options
check_fields <- function(df_table, table_type, is_null_field_required) {
  msg_error <- c()
  colnames_table <- colnames(df_table)

  fields_json <- ds.get_json_fields(table_type = table_type)
  fieldnames_json <- fields_json$field_name

  unwanted_columns <- setdiff(colnames_table, fieldnames_json)
  if(length(unwanted_columns) > 0){
    msg_error <- c(msg_error, .msg("- invalid columns found in {table_type}: {unwanted_columns}."))
  }

  # check for non-UTF-8 characters in all character columns
  char_cols <- names(df_table)[sapply(df_table, is.character)]
  for (col in char_cols) {
    non_utf8 <- which(!validUTF8(df_table[[col]]))
    if (length(non_utf8) > 0) {
      msg_error <- c(msg_error, .msg("- Column {col} in {table_type} contains non-UTF-8 characters in {length(non_utf8)} row(s) (first rows: {paste(utils::head(non_utf8), collapse = ', ')}). Please ensure all text is UTF-8 encoded."))
    }
  }

  # start checking field/column one by one
  for (idx in seq_along(fieldnames_json)) {
    fieldname <- fieldnames_json[idx]
    fieldclass <- fields_json$field_class[idx]
    fieldoptions <- fields_json$options[idx, ]

    idx_tb <- match(fieldname, colnames_table)
    is_primary <- isTRUE(fieldoptions$primary_key)
    is_null_allowed <- fieldoptions$null
    is_field_missing <- is.na(idx_tb)

    # when user specifically sets this to FALSE, then the fields that are
    # allowed null values are not required.
    if (!is_null_field_required && is_null_allowed && is_field_missing) {
      next
    }

    # step 0: check if this is a required field
    # if this column is optional, we skip
    if (is_field_missing) {
      msg_new <- .msg("- Cannot locate required field: {fieldname}. Please add
                      the column into the {table_type} processed data file.")
      msg_error <- c(msg_error, msg_new)
      next
    }

    # step 1: check if values in primary_key and unique-option fields are unique
    content_tb <- df_table %>% dplyr::pull(dplyr::all_of(fieldname))

    if (is_primary || isTRUE(fieldoptions$unique)) {
      # first check if primary key is in integer forms, start from zero and are sequential
      if (is_primary) {
        content_tb <- as.integer(content_tb)
        if (min(content_tb) != 0) {
          msg_new <- .msg("- Primary key field {fieldname} should start at 0.")
          msg_error <- c(msg_error, msg_new)
        }
        # check if ids are incremented correctly
        if(length(content_tb) > 1 && any(stats::na.omit(sort(content_tb) - dplyr::lag(sort(content_tb)) != 1))){
          msg_new <- .msg("- Primary key field {fieldname} is missing ids in its sequence. IDs must start at 0 and increment by 1 each")
          msg_error <- c(msg_error, msg_new)
        }

      }
      # make sure primary key and unique fields have unique values
      is_unique <- length(content_tb) == length(unique(content_tb))
      if (!is_unique) {
        msg_new <- .msg("- The values in field {fieldname} are not unique.")
        msg_error <- c(msg_error, msg_new)
      }
      if (sum(is.na(content_tb)) > 0) {
        msg_new <- .msg("- Column {fieldname} cannot contain NA values.")
        msg_error <- c(msg_error, msg_new)
      }
    } else if (!is_null_allowed && any(is.na(content_tb))) {
      msg_new <- .msg("- Column {fieldname} cannot contain NA values.")
      msg_error <- c(msg_error, msg_new)
    }

    # step 1.5 check if any aux data is a top level list by mistake
    if(grepl("aux", fieldname) && any(grepl("^\\[", content_tb))){
      msg_new <- .msg("- {fieldname} should be an object at the top level or NA, not list.")
      msg_error <- c(msg_error, msg_new)
    }
    if (fieldclass == "JSONField") {
      aux <- as.character(content_tb[!is.na(content_tb) & content_tb != ""])
      n_invalid <- sum(!vapply(aux, function(x) isTRUE(jsonlite::validate(x)), logical(1)))
      if (n_invalid > 0) {
        msg_new <- .msg("- {fieldname} has {n_invalid} value(s) that are not valid JSON.")
        msg_error <- c(msg_error, msg_new)
      }
    }

    # step 2: check if values are in the required type/format
    # (read.csv reads a column with anything but numbers in it as character)
    if (!is_null_allowed && (fieldclass == "IntegerField" || fieldclass == "ForeignKey")) {
      is_type_valid <- is.integer(content_tb)
      if (!is_type_valid) {
        msg_new <- .msg("- {fieldclass} column {fieldname} should contain integers only.")
        msg_error <- c(msg_error, msg_new)
      }
    } else if (fieldclass %in% c("IntegerField", "ForeignKey", "FloatField")) {
      is_type_valid <- is.numeric(content_tb) || all(is.na(content_tb))
      if (!is_type_valid) {
        msg_new <- .msg("- Column {fieldname} should contain numbers only.")
        msg_error <- c(msg_error, msg_new)
      }
    } else if (fieldclass == "BooleanField") {
      is_type_valid <- is.logical(content_tb)
      if (!is_type_valid) {
        msg_new <- .msg("- Column {fieldname} should contain TRUE or FALSE only.")
        msg_error <- c(msg_error, msg_new)
      }
    } else if (!is_null_allowed && fieldclass == "CharField") {
      # numbers are allowed here as well since numbers can be converted into
      # chars
      is_type_valid <- is.character(content_tb) |
        (typeof(content_tb) == "integer")
      if (!is_type_valid) {
        msg_new <- .msg("- Column {fieldname} should contain characters only.")
        msg_error <- c(msg_error, msg_new)
      }
    } else {
      # no required data type
      is_type_valid <- TRUE
    }
    # the release stores these as 32-bit integers
    if (fieldclass %in% c("IntegerField", "ForeignKey") && is.numeric(content_tb) &&
        any(abs(content_tb) > .Machine$integer.max, na.rm = TRUE)) {
      msg_new <- .msg("- Column {fieldname} has values beyond the 32-bit integer range.")
      msg_error <- c(msg_error, msg_new)
    }

    # step 3: if word/label choices are required, check if the values are valid
    if ("choices" %in% colnames(fieldoptions)) {
      choices_json <- unique(unlist(fieldoptions$choices))

      if (is_type_valid && (length(choices_json) > 0)) {
        invalid <- setdiff(unique(content_tb), choices_json)
        if (length(invalid) > 0) {
          # the language codes are too many to list
          allowed <- if (fieldname == "full_phrase_language") {
            "the codes of ds.list_language_choices()"
          } else {
            paste(choices_json, collapse = ", ")
          }
          msg_new <- .msg("- Column {fieldname} has values that are not allowed:
                          {paste(invalid, collapse = ', ')}. Allowed are {allowed}.")
          msg_error <- c(msg_error, msg_new)
        }
      }
    }
  }

  list(errors = msg_error)
}

# timepoints have to be on the 40 Hz grid ds.resample_times() produces
check_timepoints <- function(df_table, table_type) {
  msg_error <- c()
  if (any(df_table[["t_norm"]] %% SAMPLE_DURATION != 0, na.rm = TRUE)) {
    msg_new <- .msg("- Column t_norm in table {table_type} is not sampled
                    at 40HZ.")
    msg_error <- c(msg_error, msg_new)
  }
  list(errors = msg_error)
}

# native languages have to be language codes the schema allows
check_subjects <- function(df_table) {
  if (!"native_language" %in% colnames(df_table)) return(list())

  msg_error <- c()
  language_list <- ds.list_language_choices()

  # go through every native language in the subjects table, check if all the
  # language codes are in the allowed list from json file
  invalid_languages <- df_table %>%
    dplyr::mutate(
      valid_language = .data$native_language %>%
        purrr::map_lgl(function(lang) {
          all(stringr::str_trim(stringr::str_split(lang, ",")[[1]]) %in%
                language_list)
        })
    ) %>%
    dplyr::filter(!.data$valid_language)

  if (nrow(invalid_languages) != 0) {
    invalid <- unique(invalid_languages$native_language)
    msg_new <- .msg("- These native languages are not in the allowed language
                    list: {paste(invalid, collapse = ', ')}. Please see function
                    ds.list_language_choices().")
    msg_error <- c(msg_error, msg_new)
  }
  list(errors = msg_error)
}

# the CDI scores, item-level CDI, language measures and language exposures in
# subject_aux_data have to follow their specification
check_subject_aux <- function(df_table, cdi_expected) {
  msg_error <- c()
  msg_warning <- list()

  # unpack subject aux data from JSON; without it there is no CDI data either
  sad <- if ("subject_aux_data" %in% colnames(df_table)) {
    df_table %>%
      dplyr::select(dplyr::any_of(c("lab_subject_id", "subject_aux_data"))) %>%
      unpack_aux_data() %>%
      tidyr::unnest("subject_aux_data")
  } else {
    dplyr::tibble()
  }

  if(cdi_expected && !("cdi_responses" %in% colnames(sad))){
    msg_error <- c(msg_error, "No CDI data found, check subjects.csv and the column specification")
  }

  # The fields an entry of each known list in subject_aux_data may have.
  # Other top-level keys are free-form.
  aux_fields <- list(
    cdi_responses = list(required = c("instrument_type", "measure", "age", "rawscore", "language"),
                         optional = c("percentile", "short_form_version")),
    lang_measures = list(required = c("instrument_type", "language", "rawscore"),
                         optional = "age"),
    lang_exposures = list(required = c("language", "exposure"),
                          optional = character())
  )
  # one row per entry of a list, with its subject in .subject. Binding the
  # entries keeps a stray field like lab_subject_id from clashing with the
  # subject's own columns.
  aux_entries <- function(key) {
    has <- vapply(sad[[key]], is.data.frame, logical(1))
    entries <- stats::setNames(sad[[key]][has], sad[["lab_subject_id"]][has])
    # A field that is text for one subject and a number for another cannot be
    # combined. It becomes text, which the type checks below then report.
    fields <- unique(unlist(lapply(entries, names)))
    mixed <- Filter(function(f) {
      values <- lapply(entries, function(d) d[intersect(f, names(d))])
      inherits(tryCatch(dplyr::bind_rows(values), error = identity), "error")
    }, fields)
    entries <- lapply(entries, function(d) dplyr::mutate(d, dplyr::across(dplyr::any_of(mixed), as.character)))
    dplyr::bind_rows(entries, .id = ".subject")
  }

  for (key in intersect(names(aux_fields), colnames(sad))) {
    entries <- aux_entries(key)
    if (nrow(entries) == 0) next
    fields <- setdiff(colnames(entries), ".subject")
    required <- aux_fields[[key]]$required
    extra <- setdiff(fields, c(required, aux_fields[[key]]$optional))
    if (length(extra) > 0) {
      msg_error <- c(msg_error, .msg("- Some subject(s) have {key} entries with fields that
                        are not part of the specification: {paste(extra, collapse = ', ')}."))
    }
    missing <- setdiff(required, fields)
    present <- intersect(required, fields)
    with_na <- present[vapply(entries[present], anyNA, logical(1))]
    if (length(missing) > 0) {
      msg_error <- c(msg_error, .msg("- Some subject(s) have {key} entries that are missing
                        the following required fields: {paste(missing, collapse = ', ')}."))
    } else if (length(with_na) > 0) {
      msg_error <- c(msg_error, .msg("- Some subject(s) have {key} entries with NA values in
                        the following required fields: {paste(with_na, collapse = ', ')}."))
    }
  }

  if ("lang_measures" %in% colnames(sad)) {
    measures <- aux_entries("lang_measures")
    if ("rawscore" %in% colnames(measures) && !is.numeric(measures$rawscore)) {
      msg_error <- c(msg_error, .msg("- Some subject(s) have lang_measures entries that have a
                        non-numeric rawscore."))
    }
    if ("language" %in% colnames(measures) &&
        any(!(measures$language %in% c(NA, WORDBANK_ALLOWED_LANGUAGES)))) {
      wrong <- setdiff(measures$language, c(NA, WORDBANK_ALLOWED_LANGUAGES))
      msg_error <- c(msg_error, .msg("- Some subject(s) have lang_measures entries with a language
                        that does not follow the Wordbank specification: {paste(wrong, collapse = ', ')}."))
    }
  }

  # exposures name any language a child hears, so their language is not checked
  if ("lang_exposures" %in% colnames(sad)) {
    exposures <- aux_entries("lang_exposures")
    if ("exposure" %in% colnames(exposures) && !is.numeric(exposures$exposure)) {
      msg_error <- c(msg_error, .msg("- Some subject(s) have lang_exposures entries that have a
                        non-numeric exposure."))
    }
  }

  if ("cdi_items" %in% colnames(sad)) {
    items <- check_cdi_items(df_table)
    msg_error <- c(msg_error, items$errors)
    msg_warning <- c(msg_warning, items$warnings)
  }

  if ("cdi_responses" %in% colnames(sad)) {
    if(!cdi_expected){
      msg_error <- c(msg_error, "No cdi expected, but CDI data found")
    }

    # check for correct format of CDI response columns
    cdi <- aux_entries("cdi_responses")

    if (any(!(cdi$instrument_type %in% c("wg", "ws", "wsshort", "wgshort")))) {
      msg_new <- .msg("- Some subject(s) have CDI responses that have an
                        incorrect instrument_type.")
      msg_error <- c(msg_error, msg_new)
    }
    if (any(!(cdi$measure %in% c("prod", "comp")))) {
      msg_new <- .msg("- Some subject(s) have CDI responses that have an
                        incorrect measure")
      msg_error <- c(msg_error, msg_new)
    }

    if (any(!is.numeric(cdi$age))) {
      msg_new <- .msg("- Some subject(s) have CDI responses that have a
                        non-numeric age.")
      msg_error <- c(msg_error, msg_new)
    }
    if (any(!is.numeric(cdi$rawscore))) {
      msg_new <- .msg("- Some subject(s) have CDI responses that have a
                        non-numeric rawscore.")
      msg_error <- c(msg_error, msg_new)
    } else if (any(cdi$rawscore %% 1 != 0, na.rm = TRUE)) {
      msg_new <- .msg("- Some subject(s) have CDI responses that have a
                        rawscore that is not a whole number.")
      msg_error <- c(msg_error, msg_new)
    }
    if ("percentile" %in% colnames(cdi)){ # separate conditions as & does not short-circut
      if(any(!is.numeric(cdi$percentile))) {
        msg_new <- .msg("- Some subject(s) have CDI responses that have a
                          non-numeric percentile.")
        msg_error <- c(msg_error, msg_new)
      }
    }
    if (any(class(cdi$language) != "character")) {
      msg_new <- .msg("- Some subject(s) have CDI responses that have a
                        non-character language.")
      msg_error <- c(msg_error, msg_new)
    }

    if (any(!(cdi$language %in% WORDBANK_ALLOWED_LANGUAGES))) {
      print(setdiff(cdi$language, WORDBANK_ALLOWED_LANGUAGES))
      msg_new <- .msg("- Some subject(s) have CDI responses that have a language that does not follow the Wordbank specification.")
      msg_error <- c(msg_error, msg_new)
    }

    # only WS short has two forms, A and B. We only know these for some datasets
    if ("short_form_version" %in% colnames(cdi)) {
      version <- cdi$short_form_version
      if (any(!version %in% c(NA, "A", "B"))) {
        msg_error <- c(msg_error, .msg("- Some subject(s) have CDI responses with a
                          short_form_version other than A or B."))
      }
      if (any(!is.na(version) & cdi$instrument_type != "wsshort")) {
        msg_error <- c(msg_error, .msg("- Some subject(s) have CDI responses with a
                          short_form_version on a form other than wsshort."))
      }
    }

    # check for duplicate CDI scores per subject
    cdi_dupes <- cdi %>%
      dplyr::group_by(dplyr::across(dplyr::any_of(c(".subject", "instrument_type", "short_form_version",
                                                     "measure", "age", "language")))) %>%
      dplyr::filter(dplyr::n() > 1)
    if (nrow(cdi_dupes) > 0) {
      dupe_ids <- unique(cdi_dupes$.subject)
      msg_warning[["cdi_collision"]] <- c(msg_warning[["cdi_collision"]],
        .msg("- Duplicate CDI entries found for subject(s): {paste(dupe_ids, collapse=', ')}"))
    }
  }
  list(errors = msg_error, warnings = msg_warning)
}

CDI_STANDARD_FORMS <- c("wg", "ws", "wgshort", "wsshort")

# What cdi_items must look like, checked on the rows unnest_aux() reads from
# them, one per word. Each problem is reported once, with the subjects whose
# rows have it. A word given twice for one form and age is only a warning, like
# a duplicate CDI score: parents can fill in the same form twice within a month.
check_cdi_items <- function(df_table) {
  subjects <- dplyr::select(df_table, dplyr::any_of(c("lab_subject_id", "subject_aux_data")))
  words <- tryCatch(unnest_aux(subjects, "cdi_items"), error = identity)
  if (inherits(words, "error")) {
    return(list(errors = .msg("- Some subject(s) have cdi_items that cannot be read into one row per word: {conditionMessage(words)}")))
  }
  if (nrow(words) == 0) return(list())

  column <- function(name) if (name %in% names(words)) words[[name]] else rep(NA, nrow(words))
  # a missing value is reported as missing instead of wrong
  not_in <- function(values, allowed) !is.na(values) & !values %in% allowed
  instrument <- column("instrument_type")
  standard <- instrument %in% CDI_STANDARD_FORMS
  custom <- instrument %in% "custom"
  version <- column("wordbank_version")
  short_form_version <- column("short_form_version")
  form <- paste(column("lab_subject_id"), instrument, short_form_version, column("language"), column("age"))
  specified <- c(names(subjects), "instrument_type", "short_form_version", "language", "age", "source",
                 "wordbank_version", "item", "wordbank_item_id", "understands", "produces", "raw_value")
  unspecified <- setdiff(names(words), specified)

  problems <- list(
    "without instrument_type, language, age or source" =
      is.na(instrument) | is.na(column("language")) | is.na(column("age")) | is.na(column("source")),
    "with fields that are not part of the specification" = rowSums(!is.na(words[unspecified])) > 0,
    "with an instrument_type other than wg, ws, wgshort, wsshort or custom" =
      not_in(instrument, c(CDI_STANDARD_FORMS, "custom")),
    "with a language that does not follow the Wordbank specification" =
      not_in(column("language"), WORDBANK_ALLOWED_LANGUAGES),
    "with a non-numeric age" = !is.na(column("age")) & !is.numeric(column("age")),
    "with a source other than raw_data or wordbank" = not_in(column("source"), c("raw_data", "wordbank")),
    # only WS short has two forms; a record without one is on an unnamed form, like a CDI score
    "with a short_form_version other than A or B" = not_in(short_form_version, c("A", "B")),
    "with a short_form_version on a form other than wsshort" =
      !instrument %in% "wsshort" & !is.na(short_form_version),
    "on a standard form without a wordbank_version, or with \"current\"" =
      standard & (is.na(version) | version %in% "current"),
    "on a custom list with a wordbank_version" = custom & !is.na(version),
    "with an empty item" = is.na(column("item")) | !nzchar(column("item")),
    "with understands or produces other than true, false or null" =
      rep(!is.logical(column("understands")) | !is.logical(column("produces")), nrow(words)),
    "on a standard form without wordbank_item_id" = standard & is.na(column("wordbank_item_id")),
    "on a custom list with wordbank_item_id" = custom & !is.na(column("wordbank_item_id")),
    "on a standard form with raw_value" = standard & !is.na(column("raw_value"))
  )
  ids <- function(rows) paste(unique(column("lab_subject_id")[rows]), collapse = ", ")
  found <- Filter(any, problems)
  errors <- unlist(lapply(names(found), function(problem) {
    .msg("- Some subject(s) have cdi_items records {problem}: {ids(found[[problem]])}.")
  }))
  twice <- duplicated(paste(form, column("item")))
  warnings <- if (any(twice)) list(cdi_collision = .msg(
    "- Some subject(s) have cdi_items records that list the same item twice for one instrument_type,
     short_form_version, language and age: {ids(twice)}."))
  list(errors = errors, warnings = warnings)
}

# A dataset's cdi_item_map is three string arrays, label, language and item.
# It has to give each label once per language (the ISO 639-2/B code of the
# language the label and its item are in), and map it to an item on a form of
# the dataset's cdi_items in that language
check_cdi_item_map <- function(tb) {
  map <- tryCatch(unnest_aux(tb$datasets, "cdi_item_map"), error = identity)
  if (inherits(map, "error")) {
    return(.msg("Global issue: - cdi_item_map cannot be read into one row per label: {conditionMessage(map)}"))
  }
  if (nrow(map) == 0) return(NULL)
  fields <- c("label", "language", "item")
  if (!all(fields %in% names(map))) {
    return(.msg("Global issue: - cdi_item_map needs the arrays label, language and item"))
  }

  items <- unnest_aux(tb$subjects, "cdi_items")
  labels <- paste0(map$language, ": ", map$label)
  problems <- list(
    "has fields other than label, language and item" = setdiff(names(map), c(names(tb$datasets), fields)),
    "has arrays that are not strings" = names(Filter(Negate(is.character), map[fields])),
    "has empty entries at positions" = which(rowSums(is.na(map[fields]) | map[fields] == "") > 0),
    "gives languages no trial type of the dataset has" =
      setdiff(map$language, tb$trial_types$full_phrase_language),
    "gives these labels more than once" = unique(labels[duplicated(labels)]),
    "maps to items no cdi_items record in that language has" =
      setdiff(paste0(map$language, ": ", map$item),
              paste0(WORDBANK_LANGUAGE_CODES[items$language], ": ", items$item))
  )
  problems <- Filter(length, problems)
  unlist(lapply(names(problems), function(problem) {
    .msg("Global issue: - cdi_item_map {problem}: {paste(problems[[problem]], collapse = ', ')}")
  }))
}

# trial types may not be duplicates that only differ by id
check_trial_types <- function(df_table) {
  if (!"trial_type_id" %in% colnames(df_table)) return(list())

  msg_error <- c()
  if((df_table %>% dplyr::select(-"trial_type_id") %>% dplyr::distinct() %>% nrow()) != (df_table %>% nrow())){
    msg_new <- .msg("- trial types are not unique.")
    msg_error <- c(msg_error, msg_new)
  }
  list(errors = msg_error)
}

# stimuli may not be duplicates that only differ by id, and their images have
# to exist in raw_data
check_stimuli <- function(df_table, dir_csv) {
  msg_error <- c()
  msg_warning <- list()

  if ("stimulus_id" %in% colnames(df_table) &&
      (df_table %>% dplyr::select(-"stimulus_id") %>% dplyr::distinct() %>% nrow()) != (df_table %>% nrow())){
    msg_new <- .msg("- stimulus entries are not unique.")
    msg_error <- c(msg_error, msg_new)
  }

  if (!"stimulus_image_path" %in% colnames(df_table)) return(list(errors = msg_error))

  # check if there are any invalid image file paths (dont exist or wrong filetype)
  to_check <- df_table %>% dplyr::filter(!is.na(.data$stimulus_image_path))

  raw_data_dir <- file.path(dir_csv, '..', "raw_data")
  if (!dir.exists(raw_data_dir)) {
    message(paste0(
      "raw_data directory not found at ", raw_data_dir,
      ". The current setup expects the raw_data folder to live next to the ",
      "processed_data folder. If this is not the case, the image filepath ",
      "checking will not work properly."
    ))
  }
  not_found <- to_check %>% dplyr::filter(
    !file.exists.case.sensitive(file.path(raw_data_dir, .data$stimulus_image_path))
  )

  if(nrow(not_found)){
    missing_files <- paste(not_found$stimulus_image_path, collapse = "\n  ")
    msg_new <- .msg(sprintf("- stimulus filepaths not found:\n  %s", missing_files))
    msg_error <- c(msg_error, msg_new)
  }

  wrong_filetype <- to_check %>% dplyr::filter(
    !grepl("\\.(jpe?g|png)$", .data$stimulus_image_path)
  )

  if(nrow(wrong_filetype)){
    wrong_files <- paste(wrong_filetype$stimulus_image_path, collapse = ", ")
    msg_warning[["stimulus_image_filetype"]] <- .msg("- some stimulus images have an unsupported format (supported: jpg, jpeg, png): {wrong_files}")
  }
  list(errors = msg_error, warnings = msg_warning)
}

# age has to be lab_age converted from lab_age_units
check_administrations <- function(df_table) {
  if (!all(c("lab_age", "lab_age_units", "age") %in% colnames(df_table))) return(list())

  msg_error <- c()

  # in the case of years, we need to differentiate when converting:
  # if all years are given in full numbers, the conversion is not *12, but rather *12 + 6
  years_given_full <- !any(df_table %>%
                             dplyr::filter(.data$lab_age_units == "years",
                                           !is.na(.data$lab_age)) %>%
                             dplyr::mutate(year_is_decimal = .data$lab_age - floor(.data$lab_age) != 0) %>%
                             dplyr::pull("year_is_decimal")
                           )

  converted_ages <- df_table %>%
    dplyr::filter(!is.na(.data$lab_age)) %>%
    dplyr::mutate(converted_age = dplyr::case_when(
      .data$lab_age_units == "months" ~ .data$lab_age,
      .data$lab_age_units == "years" ~ .data$lab_age * 12 + ifelse(years_given_full, 6, 0),
      .data$lab_age_units == "days" ~ .data$lab_age / (365.25 / 12),
      TRUE ~ NA,
      )) %>%
    dplyr::pull("converted_age")

  if(!isTRUE(all.equal(df_table %>% dplyr::filter(!is.na(.data$lab_age)) %>% dplyr::pull("age"), converted_ages))){

    msg_new <- .msg("- some ages do not match the conversion according to lab_age_unit and lab_age.")
    msg_error <- c(msg_error, msg_new)
  }
  list(errors = msg_error)
}

# every trial has to be marked as excluded or not, and only excluded trials
# can have an exclusion reason
check_trials <- function(df_table) {
  msg_error <- c()

  if(any(is.na(df_table$excluded))){
    msg_new <- .msg("- Column 'excluded' contains NA values. All trials must have excluded set to TRUE or FALSE.")
    msg_error <- c(msg_error, msg_new)
  }
  if (!all(c("excluded", "exclusion_reason") %in% colnames(df_table))) {
    return(list(errors = msg_error))
  }

  # check if there are cases where there is an exclusion reason but excluded is
  # false (an NA excluded is reported above)
  if(any(df_table %>% dplyr::mutate(incorrectly_included = !.data$excluded & (!is.na(.data$exclusion_reason) & .data$exclusion_reason != "")) %>% dplyr::pull("incorrectly_included"), na.rm = TRUE)){
    msg_new <- .msg("- some trials have exclusion reasons even though they are marked as included.")
    msg_error <- c(msg_error, msg_new)
  }
  list(errors = msg_error)
}

#' Check if within aoi_timepoints table, there is no duplication in all the administration_ids
#'   associated with each individual trial_id
#'
#' @param df_aoi_timepoints the aoi_timepoints dataframe
#'
#' @return NULL when all the administration_ids are unique within each trial_id;
#'   Otherwise, the error message will be returned.
#'
#' @examples
#' \dontrun{
#' is_valid <- ds.validate_trial_uniqueness_constraint(df_aoi_timepoints = aoi_timepoints)
#' }
#'
#' @noRd
ds.validate_trial_uniqueness_constraint <- function(df_aoi_timepoints) {
  msg_error <- c()

  num_admins_per_trial_id <- stats::aggregate(administration_id  ~ trial_id , df_aoi_timepoints, function(x){length(unique(x))})

  if (any(num_admins_per_trial_id$administration_id != 1)){
    msg_error <- .msg('Multiple administrations detected for the same trial ID. Make sure that trials are split out by subject to allow subject-specific trial exclusion')
  }

  return(msg_error)
}

#' check all csv files against database schema for database import
#'
#' @param dir_csv the folder directory containing all the csv files, the path
#'   should end in "processed_data"
#' @param cdi_expected specifies whether cdi_data is to be expected to be present in the imported data
#' @param file_ext the default is ".csv"
#' @param is_null_field_required by default is set to TRUE which means that
#'   all the columns in the json file are required; when set to FALSE, fields
#'   that are allowed null values are not required
#' @param suppress_warnings character vector of warning IDs to silence.
#'   Currently supported: \code{"cdi_collision"} (a subject with two CDI scores, or
#'   item-level answers for the same word twice, for one form and age) and \code{"stimulus_image_filetype"}
#'   (stimulus images in a format other than jpg/jpeg/png).
#'
#' @return A list with two elements:
#'   \describe{
#'     \item{errors}{Character vector of validation errors (blocking), or NULL if none.}
#'     \item{warnings}{Character vector of validation warnings (suppressible), or NULL if none.
#'       Warnings matching \code{suppress_warnings} are excluded.}
#'   }
#'
#' @examples
#' \dontrun{
#' result <- ds.validate_for_db_import(dir_csv = "./processed_data", cdi_expected = TRUE)
#' result$errors    # blocking issues
#' result$warnings  # warnings that can be opted out of on a case by case basis
#'
#' # suppress known warnings for a specific dataset
#' result <- ds.validate_for_db_import(dir_csv = "./processed_data", cdi_expected = TRUE,
#'                                     suppress_warnings = c("cdi_collision"))
#' }
#'
#' @export
ds.validate_for_db_import <- function(dir_csv, cdi_expected, file_ext = ".csv", is_null_field_required = TRUE, suppress_warnings = c()) {

  if(missing(cdi_expected)){
    stop("Need to specifiy cdi_expected boolean argument to validator")
  }

  # check coding method
  coding_file <- file.path(dir_csv, paste0(table_type = "administrations",
                                           file_ext))
  if (file.exists(coding_file)) {
    coding_table <- utils::read.csv(coding_file)
    coding_methods <- unique(coding_table[, "coding_method"])
  } else {
    stop("Cannot find required administrations file.")
  }

  # fetch the table list based on coding method
  table_list <- ds.list_ds_tables(coding_methods)
  msg_error_all <- c()
  msg_warning_all <- list()

  #######################################################
  # start checking each table format against json
  dict_tables <- list()

  # tables the coding method does not require are checked as well when present
  # (eyetracking requires all of them)
  for (table_type in ds.list_ds_tables("eyetracking")) {
    file_csv <- file.path(dir_csv, paste0(table_type, file_ext))
    if (file.exists(file_csv)) {
      # read in csv file and check if the data is valid
      dict_tables[[table_type]] <- utils::read.csv(file_csv)
      result <- ds.validate_table(dict_tables[[table_type]], table_type, cdi_expected, dir_csv, is_null_field_required)
      msg_warning_all <- c(msg_warning_all, result$warnings)
      if (!is.null(result$errors)) {
        msg_error <- .msg("The processed data file {table_type} failed to pass
                          the validator for database import with these error
                          messages:\n {paste(result$errors, collapse = '\n')}")
        message(msg_error)
        msg_error_all <- c(msg_error_all, msg_error)
      } else {
        print(.msg("The processed data file {table_type} passed the
                   validator!"))
      }
    } else if (ds.is_table_required(table_type, coding_methods)) {
      msg_error_all <- c(msg_error_all, .msg("Cannot find required file: {file_csv}"))
    }
  }

  # Check if any required files are missing before proceeding to cross-table validation
  missing_files <- grepl("Cannot find required file", msg_error_all)
  if (any(missing_files)) {
    msg_error_all <- c(msg_error_all, .msg("Skipping cross-table validation due to missing required files. Please ensure all required files are present for your coding method(s): {paste(coding_methods, collapse = ', ')}. For eyetracking data without raw xy coordinates, consider using 'preprocessed eyetracking' as the coding_method."))
    msg_warning_all <- msg_warning_all[!names(msg_warning_all) %in% suppress_warnings]
    return(list(errors = msg_error_all, warnings = collapse_warnings(msg_warning_all)))
  }

  #######################################################
  # start cross-table validation
  msg_error <- ds.validate_trial_uniqueness_constraint(dict_tables[['aoi_timepoints']])
  message(msg_error)
  msg_error_all <- c(msg_error_all, msg_error)

  # check if
  table_list


  # check if there are any duplicate trial order values within each administration

  if(nrow(dict_tables[['administrations']] %>%
          dplyr::left_join(dict_tables[['aoi_timepoints']], by = "administration_id") %>%
          dplyr::left_join(dict_tables[['trials']], by = "trial_id") %>%
          dplyr::distinct(.data$administration_id, .data$trial_id, .data$trial_order) %>%
          dplyr::group_by(.data$administration_id) %>%
          dplyr::filter(duplicated(.data$trial_order) |
                          duplicated(.data$trial_order, fromLast = TRUE)) %>%
          dplyr::ungroup()) != 0){
    msg_error_all <- c(msg_error_all, .msg("Global issue: - trials order values are not unique within administrations"))
  }

  if("xy_timepoints" %in% table_list){
    if (!("aoi_region_sets" %in% names(dict_tables)) || all(is.na(dict_tables[["trial_types"]]$aoi_region_set_id))) {
      stop("Dataset has xy_timepoints but is missing valid aoi_region_sets data. ",
           "Please provide an aoi_region_sets table and ensure aoi_region_set_id values in trial_types are not all NA.")
    }
  }

  # every foreign key has to point at a row of the table it refers to (a table
  # the dataset does not have counts as empty)
  for (table_type in names(dict_tables)) {
    fields <- ds.get_json_fields(table_type)
    for (key in fields$field_name[fields$field_class == "ForeignKey"]) {
      target <- fields$options$to[fields$field_name == key]
      target_fields <- ds.get_json_fields(target)
      target_id <- target_fields$field_name[target_fields$options$primary_key %in% TRUE]
      dangling <- setdiff(stats::na.omit(dict_tables[[table_type]][[key]]),
                          dict_tables[[target]][[target_id]])
      if (length(dangling) > 0) {
        msg_error_all <- c(msg_error_all, .msg("Global issue: - {table_type}.{key} has values that are not ids in {target}: {paste(utils::head(dangling), collapse = ', ')}"))
      }
    }
  }

  # and every row has to be used by the table that refers to it
  usages <- list(
    c("subjects", "administrations", "subject_id"),
    c("administrations", "aoi_timepoints", "administration_id"),
    c("trial_types", "trials", "trial_type_id"),
    c("trials", "aoi_timepoints", "trial_id"),
    c("stimuli", "trial_types", "stimulus_id"),
    c("aoi_region_sets", "trial_types", "aoi_region_set_id")
  )
  for (usage in usages) {
    if (is.null(dict_tables[[usage[1]]])) next
    used_in <- dict_tables[[usage[2]]]
    if (usage[1] == "stimuli") {
      used_in <- tidyr::pivot_longer(used_in, cols = dplyr::all_of(c("distractor_id", "target_id")),
                                     values_to = "stimulus_id")
    }
    unused <- dplyr::anti_join(dict_tables[[usage[1]]], used_in, by = usage[3])
    if (nrow(unused) != 0) {
      print(unused)
      msg_error_all <- c(msg_error_all, .msg("Global issue: - not all {usage[3]} in {usage[1]} have a match in {usage[2]}"))
    }
  }

  msg_error_all <- c(msg_error_all,
                     check_aoi_consistency(dict_tables),
                     check_cdi_item_map(dict_tables))

  msg_warning_all <- msg_warning_all[!names(msg_warning_all) %in% suppress_warnings]
  return(list(errors = msg_error_all, warnings = collapse_warnings(msg_warning_all)))
}

# When a dataset ships x/y coordinates and AOI regions, its AOIs have to be
# the ones those coordinates imply (as opposed to e.g. mismatching coding provided
# by the lab or an erroneous reimplementation of the aoi computiation)

check_aoi_consistency <- function(tb) {
  # nothing to hold the aoi column against
  if (is.null(tb$xy_timepoints) || is.null(tb$aoi_region_sets)) return(NULL)
  if (all(is.na(tb$trial_types$aoi_region_set_id))) return(NULL)

  joined <- tb$xy_timepoints %>%
    dplyr::inner_join(
      tb$aoi_timepoints %>% dplyr::select(dplyr::all_of(c("trial_id", "administration_id", "t_norm")),
                                          shipped_aoi = "aoi"),
      by = c("trial_id", "administration_id", "t_norm")) %>%
    dplyr::inner_join(tb$trials %>%
                        dplyr::select(dplyr::all_of(c("trial_id", "trial_type_id"))),
                      by = "trial_id") %>%
    dplyr::inner_join(
      tb$trial_types %>%
        dplyr::select(dplyr::all_of(c("trial_type_id", "target_side", "aoi_region_set_id"))),
      by = "trial_type_id") %>%
    dplyr::filter(!is.na(.data$aoi_region_set_id)) %>%
    dplyr::inner_join(tb$aoi_region_sets, by = "aoi_region_set_id") %>%
    dplyr::inner_join(
      tb$administrations %>%
        dplyr::select(dplyr::all_of(c("administration_id", "monitor_size_x", "monitor_size_y"))),
      by = "administration_id")
  if (nrow(joined) == 0) return(NULL)

  # "aoi" is now the aoi as produced by our computation, while shipped_aoi is the one from the csv
  joined <- ds.compute_aois(joined)

  # Writing a coordinate to CSV loses precision, so a samples sitting near the edge
  # can sometimes flip category. Skip samples sitting on an edge for these checks (in case of true mismatches
  # there should always be other violating points).
  EPS <- 1e-6
  on_edge <-
    abs(joined$x - joined$l_x_min) < EPS | abs(joined$x - joined$l_x_max) < EPS |
    abs(joined$y - joined$l_y_min) < EPS | abs(joined$y - joined$l_y_max) < EPS |
    abs(joined$x - joined$r_x_min) < EPS | abs(joined$x - joined$r_x_max) < EPS |
    abs(joined$y - joined$r_y_min) < EPS | abs(joined$y - joined$r_y_max) < EPS

  on_edge[is.na(on_edge)] <- FALSE
  cmp <- joined[!on_edge, ]
  if (nrow(cmp) == 0) return(NULL)

  # future proofing the check: sentinel instead of !=, which would yield NA and then fabricate all-NA rows
  no_value <- "<no aoi>"
  shipped <- dplyr::coalesce(as.character(cmp$shipped_aoi), no_value)
  computed <- dplyr::coalesce(as.character(cmp$aoi), no_value)
  bad <- cmp[shipped != computed, ]
  if (nrow(bad) == 0) return(NULL)

  .msg(paste0(
    "Global issue: aoi_timepoints do not match the AOIs implied by xy_timepoints ",
    "+ aoi_region_sets: {nrow(bad)} of {nrow(cmp)} samples. ",
    "When a dataset has x/y coordinates and AOI regions, the AOIs must be computed ",
    "from them; use ds.compute_aois() rather than a lab-provided aoi column."
  ))
}
