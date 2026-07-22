# Summarise AUDPC for Experimental Plant Disease Data

Calculates the Area Under the Disease Progress Curve (AUDPC) across
multiple treatments or replicates in a data frame, with options for
plateau removal, time truncation, and control efficacy calculation.

## Usage

``` r
summarise_audpc(
  data,
  time_col,
  disease_col,
  group_cols,
  plateau = FALSE,
  truncate = TRUE,
  standardize = FALSE,
  relative_to = NULL
)
```

## Arguments

- data:

  A data frame containing plant disease progression data.

- time_col:

  A character string specifying the evaluation time column.

- disease_col:

  A character string specifying the disease amount column.

- group_cols:

  A character vector defining experimental units.

- plateau:

  Logical. If `TRUE`, removes data points after disease growth plateaus
  within each group. Defaults to `FALSE`.

- truncate:

  Logical. If `TRUE`, truncates data to the smallest common time frame
  across groups. Defaults to `TRUE`.

- standardize:

  Logical. If `TRUE`, standardizes AUDPC by epidemic duration. Defaults
  to `FALSE`.

- relative_to:

  A character string specifying the control treatment level. If
  provided, calculates relative AUDPC (percentage) and control efficacy
  (percentage). Defaults to `NULL`.

## Value

A data frame with summarized AUDPC metrics per group.
