# Add vocabulary norm percentiles to CDI scores

Looks up where each raw score falls in the vocabulary norms for its
language, instrument, measure and age in months. The norms cover:

- English (American)

  - WG and WG short form, comprehension and production, 8 to 18 months

  - WS, production, 16 to 36 months

  - WS short form, production, 16 to 30 months

- Spanish (Mexican)

  - WG, comprehension and production, 8 to 18 months

  - WS, production, 16 to 36 months

## Usage

``` r
add_cdi_percentiles(cdi)
```

## Arguments

- cdi:

  CDI scores, one per row, e.g. from
  `unnest_aux(pb$subjects, "cdi_responses")`. Needs `language`,
  `instrument_type`, `measure`, `age` and `rawscore`; `sex` is used if
  present. The score's age is read from `cdi_age` instead where there is
  one, as
  [`nearest_cdi()`](https://peekbank.github.io/peekbankr/reference/nearest_cdi.md)
  creates that name.

## Value

`cdi` with three columns added:

- `norm_age`: the age in months whose norms were used

- `norm_percentile`: the norm percentile, from 1 to 99

- `norm_percentile_sex`: the same against children of the same sex, `NA`
  for sexes other than female and male

All three are `NA` for forms without norms.

## Details

WG and WS use the norms of Wordbank's CDI scoring app, which give the
score at every percentile from the 1st to the 99th; past 30 months its
WS norms are extrapolated. The short forms use the MB-CDI short-form
norms, which give the score at the 5th, 10th, ..., 95th and 99th
percentile. Their percentiles in between are filled in at even steps,
and below the 5th the step from the 5th to the 10th continues down to
the 1st, as Web-CDI does. WG short uses Level I. Peekbank does not
record which of the two parallel Level II forms a lab used, so WS short
always uses Level IIA.

A score gets the highest percentile it reaches, so a score that several
percentiles share gets the highest of them, and a score below the 1st
gets 1.

Ages are rounded to the nearest month. A score at an age outside the
norms is compared with the norms for the nearest age they cover.

## References

- English (American): Marchman, V. A., Dale, P. S., & Fenson, L. (2023).
  The MacArthur-Bates Communicative Development Inventories: User's
  Guide and Technical Manual (V. A. Marchman, P. S. Dale, & L. Fenson,
  Eds.). Brookes Publishing Co.

- Spanish (Mexican): Jackson-Maldonado, D., Thal, D. J., Marchman, V.
  A., Newton, T., Fenson, L., & Conboy, B. (2003). MacArthur Inventarios
  del Desarrollo de Habilidades Comunicativas: User's Guide and
  Technical Manual. Brookes Publishing Co.

## Examples

``` r
if (FALSE) { # \dontrun{
pb <- peekbank("2026.1")
cdi <- unnest_aux(pb$subjects, "cdi_responses") |>
  add_cdi_percentiles()
} # }
```
