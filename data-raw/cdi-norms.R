# Reads the norm tables in data-raw into one long table: the raw score at each
# percentile, by language, instrument, measure, sex and age in months.
# build-cdi-reference.R writes it to inst/extdata/cdi_norms.csv, and
# tests/testthat/test-cdi-reference.R checks that the shipped copy still
# matches.
#
# WG and WS, in cdi-norms-wordbank
# - the English tables of Wordbank's CDI scoring app (langcog/wordbank-shiny,
#   apps/scoring/norms/percentiles)
# - every percentile from the 1st to the 99th
# - WS past 30 months is extrapolated
#
# WG short and WS short, in cdi-norms-shortform
# - the short-form norms Virginia Marchman shared in peekbank/peekbankr#19
# - every 5th percentile and the 99th
# - WG short is Level I and WS short is Level IIA. The Level IIB tables are kept
#   but not read, as Peekbank does not record which Level II form a lab used.

# one norms file: a row of ages, then one row of scores per percentile
read_norms <- function(path, instrument_type, measure, sex) {
  sheet <- utils::read.csv(path, row.names = 1)
  is_age_row <- rownames(sheet) == "age"

  scores <- sheet[!is_age_row, , drop = FALSE]
  names(scores) <- as.numeric(sheet[is_age_row, ])
  scores$percentile <- as.numeric(rownames(scores))

  scores |>
    tidyr::pivot_longer(!"percentile", names_to = "age", values_to = "score",
                        names_transform = as.numeric) |>
    dplyr::mutate(
      language = "English (American)",
      instrument_type = .env$instrument_type,
      measure = .env$measure,
      sex = .env$sex
    ) |>
    dplyr::select("language", "instrument_type", "measure", "sex",
                  "age", "percentile", "score")
}

read_cdi_norms <- function(data_raw) {
  wordbank <- file.path(data_raw, "cdi-norms-wordbank")
  shortform <- file.path(data_raw, "cdi-norms-shortform")
  sexes <- c(both = "both", girls = "female", boys = "male")

  dplyr::bind_rows(lapply(names(sexes), function(s) dplyr::bind_rows(
    read_norms(file.path(wordbank, paste0("WGcomp_", s, "_nohighcomp_1.csv")), "wg", "comp", sexes[[s]]),
    read_norms(file.path(wordbank, paste0("WGprod_", s, "_1.csv")), "wg", "prod", sexes[[s]]),
    read_norms(file.path(wordbank, paste0("WSprod_", s, "_36_1.csv")), "ws", "prod", sexes[[s]]),
    read_norms(file.path(shortform, paste0("LevelI_comp_", s, "_weighted.csv")), "wgshort", "comp", sexes[[s]]),
    read_norms(file.path(shortform, paste0("LevelI_prod_", s, "_weighted.csv")), "wgshort", "prod", sexes[[s]]),
    read_norms(file.path(shortform, paste0("LevelIIA_prod_", s, "_weighted.csv")), "wsshort", "prod", sexes[[s]])
  ))) |>
    dplyr::arrange(.data$instrument_type, .data$measure, .data$sex, .data$age,
                   .data$percentile)
}
