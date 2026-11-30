# Expand one key of a table's aux data into rows

Reads one key from the JSON in a table's `*_aux_data` column and turns
what the key holds into rows:

## Usage

``` r
unnest_aux(df, key)
```

## Arguments

- df:

  A Peekbank table with a `*_aux_data` column, e.g. `pb$subjects`

- key:

  The aux key to expand, e.g. `"cdi_responses"`

## Value

A tibble with the table's columns, without the aux column, followed by
the columns from `key`

## Details

- An array of objects, like `cdi_responses`, gives the rows of each
  object.

- A single object gives its rows.

- A plain value, or an array of them, gives one column named after the
  key, with a row per value.

An object gives one row with a column per key, except that

- a key holding an object gives that object's keys as columns instead of
  a column of its own;

- keys holding arrays give one row per array position, with the object's
  other values repeated on every row. These arrays must be equally long.

A `cdi_items` record shows both:
`{"instrument_type": "wg", "items": {"item": ["baa baa", "dog"]}}` gives
two rows, with the columns `instrument_type` and `item`.

A row of the table whose aux data lacks the key gives no rows. Every
other row's columns repeat on each row its aux data gives. A column from
the aux data with the name of a column of the table is dropped, with a
warning.

## Examples

``` r
if (FALSE) { # \dontrun{
pb <- peekbank("2026.1")
cdi <- unnest_aux(pb$subjects, "cdi_responses")
exposures <- unnest_aux(pb$subjects, "lang_exposures")
words <- unnest_aux(pb$subjects, "cdi_items")
} # }
```
