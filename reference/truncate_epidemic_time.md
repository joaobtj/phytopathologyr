# Truncate to Common Epidemic Time Frame

Truncates the dataset to evaluation times up to the smallest maximum
time observed across all groups after removing plateaus.

## Usage

``` r
truncate_epidemic_time(data, time_col, disease_col, group_cols)
```

## Arguments

- data:

  A data frame containing progression data.

- time_col:

  A character string specifying the evaluation time column.

- disease_col:

  A character string specifying the disease amount column.

- group_cols:

  A character vector defining experimental units.

## Value

A data frame filtered to the common evaluation frame.
