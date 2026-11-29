# Compares the two versions of the Level II short form, IIA and IIB.
# Run from the peekbankr folder, with peekbank-data-import checked out next to it.
# (kind of a specific setup tbh, but this is just for getting an idea for how we fare with regards to IIA vs. IIB)

devtools::load_all()
source("data-raw/cdi-norms.R")

# 1. How different are the IIA and IIB norm tables?

# Each table gives the number of words a child at each percentile says, at
# each age from 16 to 30 months. These are the tables for both sexes.
folder <- "data-raw/cdi-norms-shortform"
iia <- read_norms(file.path(folder, "LevelIIA_prod_both_weighted.csv"),
                  "English (American)", "wsshort", "prod", "both")
iib <- read_norms(file.path(folder, "LevelIIB_prod_both_weighted.csv"),
                  "English (American)", "wsshort", "prod", "both")

# Put the two tables side by side and compare them cell by cell
both <- merge(iia, iib, by = c("age", "percentile"), suffixes = c("_iia", "_iib"))
words_apart <- abs(both$score_iib - both$score_iia)
summary(words_apart)


# 2. How much would Peekbank's WS short percentiles change with IIB?

# add_cdi_percentiles() scores WS short against IIA, so norm_percentile is the
# IIA percentile
pb <- peekbank("2026.1")
cdi <- unnest_aux(pb$subjects, "cdi_responses")
cdi <- add_cdi_percentiles(cdi)
ws_short <- cdi[cdi$instrument_type == "wsshort", ]

# Look a score up in IIB the same way add_cdi_percentiles() does: fill the
# table in to every percentile from 1 to 99, then take the highest percentile
# whose score the child reaches
iib_percentile <- function(age, score) {
  table <- fill_percentiles(iib[iib$age == age, ])
  reached <- table$percentile[table$score <= score]
  if (length(reached) == 0) {
    return(1)
  }
  max(reached)
}

ws_short$iib_percentile <- NA
for (i in seq_len(nrow(ws_short))) {
  ws_short$iib_percentile[i] <- iib_percentile(ws_short$norm_age[i],
                                               ws_short$rawscore[i])
}
points_apart <- abs(ws_short$iib_percentile - ws_short$norm_percentile)
summary(points_apart)


# 3. Which form did weaver_saffran_2026 use?

weaver <- "../peekbank-data-import/data/weaver_saffran_2026/raw_data/Data"

# The lab's own percentile file names the form
lab <- read.csv(file.path(weaver, "cdi_percentiles.csv"))
table(lab$form_type)

# The words on each form, from Web-CDI's item lists (%5B and %5D are [ and ])
web_cdi <- "https://raw.githubusercontent.com/langcog/web-cdi/master/webcdi/cdi_form_csv/cdi_forms/"
iia_words <- read.csv(paste0(web_cdi, "%5BEnglish_L2A%5D.csv"))$definition
iib_words <- read.csv(paste0(web_cdi, "%5BEnglish_L2B%5D.csv"))$definition

# One row per child, after a first row with the question text. Each says and
# understands column holds the words the parent ticked, separated by commas.
responses <- read.csv(file.path(weaver, "deidentified_CDI_data.csv"))
responses <- responses[-1, ]
word_columns <- grep("says|understands", names(responses))
ticked <- unlist(strsplit(unlist(responses[word_columns]), ","))
ticked <- unique(trimws(ticked))
ticked <- setdiff(ticked, c("", "none"))

# If the lab used IIB, every ticked word is on IIB, and the only ones on IIA
# are the words the two forms share
length(ticked)
sum(ticked %in% iia_words)
sum(ticked %in% iib_words)


# 4. Which datasets do the short-form scores come from?

# WS short is Level II, so these are all the scores the IIA/IIB question
# affects. WG short is Level I, which has only one version.
short_forms <- cdi[cdi$instrument_type %in% c("wgshort", "wsshort"), ]
table(short_forms$dataset_name, short_forms$instrument_type)


# 5. Which form did each WS short dataset use, according to its paper?

# Curated from available info
papers <- tibble::tribble(
  ~dataset_name,             ~form,          ~paperinfo,                                                                        ~source,
  "weaver_saffran_2026",     "IIB",          '"caregivers completed a modified version of the MB-CDI short form level IIB"',  "https://pmc.ncbi.nlm.nih.gov/articles/PMC12988669/",
  "valleau_2018",            "IIA",          '"the CDI (Words and Sentences, Short Form A; Fenson et al., 1993)"',            "https://pmc.ncbi.nlm.nih.gov/articles/PMC6440303/",
  "ferguson_eyetrackingr",   "IIA",          '"Level II (Form A)""',                                                          "https://doi.org/10.1016/j.cognition.2013.12.014",
  "ronfard_2021",            "unknown",      NA,                                                                              NA,
  "bacon_gendercues",        "unknown",      NA,                                                                              NA,
  "mahr_coartic",            "unknown",      NA,                                                                              NA,
  "newman_genderdistractor", "unknown",      NA,                                                                              NA
)

# Count each dataset's WS short scores, then add them up by form
papers$scores <- sapply(papers$dataset_name, function(name) sum(ws_short$dataset_name == name))
papers[c("dataset_name", "form", "scores")]
tapply(papers$scores, papers$form, sum)
