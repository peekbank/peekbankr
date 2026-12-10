# Reads the norm tables in data-raw into the long table that
# build-cdi-reference.R writes to inst/extdata/cdi_norms.csv.
# tests/testthat/test-cdi-reference.R checks that the shipped copy still
# matches.
#
# Tabel origins:
# - cdi-norms-wordbank: Wordbank's CDI scoring app (langcog/wordbank-shiny,
#   apps/scoring/norms/percentiles)
# - cdi-norms-shortform: Virginia Marchman, in peekbank/peekbankr#19. Its
#   two Level II tables are the parallel WS short forms A (IIA) and B (IIB).

# one norms file: a row of ages, then one row of scores per percentile
read_norms <- function(path, language, instrument_type, measure, sex, short_form_version = NA) {
  sheet <- utils::read.csv(path, row.names = 1)
  is_age_row <- rownames(sheet) == "age"

  scores <- sheet[!is_age_row, , drop = FALSE]
  names(scores) <- as.numeric(sheet[is_age_row, ])
  scores$percentile <- as.numeric(rownames(scores))

  scores |>
    tidyr::pivot_longer(!"percentile", names_to = "age", values_to = "score",
                        names_transform = as.numeric) |>
    dplyr::mutate(
      language = .env$language,
      instrument_type = .env$instrument_type,
      short_form_version = .env$short_form_version,
      measure = .env$measure,
      sex = .env$sex
    ) |>
    dplyr::select("language", "instrument_type", "short_form_version", "measure",
                  "sex", "age", "percentile", "score")
}

read_cdi_norms <- function(data_raw) {
  wordbank <- file.path(data_raw, "cdi-norms-wordbank")
  shortform <- file.path(data_raw, "cdi-norms-shortform")
  english <- "English (American)"
  spanish <- "Spanish (Mexican)"
  sexes <- c(both = "both", girls = "female", boys = "male")

  dplyr::bind_rows(lapply(names(sexes), function(s) dplyr::bind_rows(
    read_norms(file.path(wordbank, paste0("WGcomp_", s, "_nohighcomp_1.csv")), english, "wg", "comp", sexes[[s]]),
    read_norms(file.path(wordbank, paste0("WGprod_", s, "_1.csv")), english, "wg", "prod", sexes[[s]]),
    read_norms(file.path(wordbank, paste0("WSprod_", s, "_36_1.csv")), english, "ws", "prod", sexes[[s]]),
    read_norms(file.path(wordbank, paste0("SWGcomp_1ptile_", s, ".csv")), spanish, "wg", "comp", sexes[[s]]),
    read_norms(file.path(wordbank, paste0("SWGprod_1ptile_", s, ".csv")), spanish, "wg", "prod", sexes[[s]]),
    read_norms(file.path(wordbank, paste0("SWSprod_", s, "_1_36.csv")), spanish, "ws", "prod", sexes[[s]]),
    read_norms(file.path(shortform, paste0("LevelI_comp_", s, "_weighted.csv")), english, "wgshort", "comp", sexes[[s]]),
    read_norms(file.path(shortform, paste0("LevelI_prod_", s, "_weighted.csv")), english, "wgshort", "prod", sexes[[s]]),
    read_norms(file.path(shortform, paste0("LevelIIA_prod_", s, "_weighted.csv")), english, "wsshort", "prod", sexes[[s]], "A"),
    read_norms(file.path(shortform, paste0("LevelIIB_prod_", s, "_weighted.csv")), english, "wsshort", "prod", sexes[[s]], "B")
  ))) |>
    dplyr::arrange(.data$language, .data$instrument_type, .data$short_form_version,
                   .data$measure, .data$sex, .data$age, .data$percentile)
}
