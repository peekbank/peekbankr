# Builds the CDI reference tables shipped in inst/extdata:
#
#   cdi_norms.csv    the raw score at each percentile, by language, instrument (and WS short form),
#                    measure, sex and age in months, from the norm tables in
#                    data-raw (cdi-norms.R contains the information where each comes from)
#   cdi_n_items.csv  the number of words on each CDI form, from Wordbank
#
#   Rscript data-raw/build-cdi-reference.R
#
# needs REDIVIS_API_TOKEN in .Renviron to run

library(dplyr)

source("data-raw/cdi-norms.R")
norms <- read_cdi_norms("data-raw")
utils::write.csv(norms, "inst/extdata/cdi_norms.csv", row.names = FALSE)

forms <- tibble(
  form            = c("WG", "WS", "WG Short", "WS Short"),
  instrument_type = c("wg", "ws", "wgshort", "wsshort")
)

item_counts <- redivis::redivis$organization("datapages")$dataset("wordbank:627v")$query("
  SELECT language, form, COUNT(*) AS n_items
  FROM items:1mzm
  WHERE item_kind = 'word' AND form IN ('WG', 'WS', 'WG Short', 'WS Short')
  GROUP BY language, form
")$to_tibble() %>%
  inner_join(forms, by = "form") %>%
  select("language", "instrument_type", "n_items") %>%
  arrange(.data$language, .data$instrument_type)

utils::write.csv(item_counts, "inst/extdata/cdi_n_items.csv", row.names = FALSE)
cat("wrote", nrow(norms), "norm rows and", nrow(item_counts), "forms\n")
