# Remove Plant Disease Plateau

Removes evaluation points from each experimental unit after the plant
disease amount reaches its maximum and stops increasing.

## Usage

``` r
remove_disease_plateau(data, disease_col, group_cols)
```

## Arguments

- data:

  A data frame containing epidemic progression data.

- disease_col:

  A character string specifying the disease amount column.

- group_cols:

  A character vector of column names defining experimental groups.

## Value

A data frame with the plateau phases trimmed.
