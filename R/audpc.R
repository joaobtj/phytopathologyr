#' Area Under the Disease Progress Curve (AUDPC)
#'
#' Calculates the area under the disease progress curve using the trapezoidal
#' method.
#'
#' @param x A numeric vector representing evaluation times (e.g., days after
#'   inoculation).
#' @param y A numeric vector representing plant disease amount (e.g., severity
#'   or incidence) at each time point. Must be the same length as \code{x}.
#' @param standardize A logical value indicating whether the area should be
#'   standardized by the total epidemic duration. Defaults to \code{FALSE}.
#'
#' @return A numeric value representing the AUDPC. If \code{standardize = TRUE},
#'   returns the standardized AUDPC (sAUDPC). Returns \code{NA_real_} if data
#'   points are fewer than 2.
#'
#' @examples
#' days <- c(10, 20, 25, 45, 55, 60)
#' severity <- c(0.22, 0.23, 0.28, 0.36, 0.39, 0.42)
#' audpc(x = days, y = severity)
#' audpc(x = days, y = severity, standardize = TRUE)
#'
#' @export
audpc <- function(x, y, standardize = FALSE) {
  if (length(x) != length(y)) {
    rlang::abort("The vectors `x` and `y` must have the same length.")
  }

  valid_indices <- !is.na(x) & !is.na(y)
  x_valid <- x[valid_indices]
  y_valid <- y[valid_indices]

  n_valid <- length(y_valid)
  if (n_valid < 2) {
    return(NA_real_)
  }

  # Order points chronologically
  ord <- order(x_valid)
  x_valid <- x_valid[ord]
  y_valid <- y_valid[ord]

  # Vectorized trapezoidal integration
  delta_x <- diff(x_valid)
  mean_y <- (y_valid[-n_valid] + y_valid[-1]) / 2
  area <- sum(mean_y * delta_x)

  if (isTRUE(standardize)) {
    time_interval <- max(x_valid) - min(x_valid)
    return(if (time_interval > 0) area / time_interval else NA_real_)
  }

  area
}

#' Remove Plant Disease Plateau
#'
#' Removes evaluation points from each experimental unit after the plant
#' disease amount reaches its maximum and stops increasing.
#'
#' @param data A data frame containing epidemic progression data.
#' @param disease_col A character string specifying the disease amount column.
#' @param group_cols A character vector of column names defining experimental
#'   groups.
#'
#' @return A data frame with the plateau phases trimmed.
#' @export
#' @importFrom dplyr group_by filter ungroup .data
remove_disease_plateau <- function(data, disease_col, group_cols) {
  data |>
    dplyr::group_by(dplyr::pick(dplyr::all_of(group_cols))) |>
    dplyr::filter({
      y <- .data[[disease_col]]
      cum_max <- cummax(y)
      # Retain points up to where maximum is first reached
      seq_along(y) <= match(max(y, na.rm = TRUE), cum_max)
    }) |>
    dplyr::ungroup()
}

#' Truncate to Common Epidemic Time Frame
#'
#' Truncates the dataset to evaluation times up to the smallest maximum time
#' observed across all groups after removing plateaus.
#'
#' @param data A data frame containing progression data.
#' @param time_col A character string specifying the evaluation time column.
#' @param disease_col A character string specifying the disease amount column.
#' @param group_cols A character vector defining experimental units.
#'
#' @return A data frame filtered to the common evaluation frame.
#' @export
#' @importFrom dplyr group_by summarise filter .data
truncate_epidemic_time <- function(data, time_col, disease_col, group_cols) {
  data_no_plateau <- remove_disease_plateau(
    data = data,
    disease_col = disease_col,
    group_cols = group_cols
  )

  max_times <- data_no_plateau |>
    dplyr::group_by(dplyr::pick(dplyr::all_of(group_cols))) |>
    dplyr::summarise(
      max_x = max(.data[[time_col]], na.rm = TRUE),
      .groups = "drop"
    )

  min_max_x <- min(max_times$max_x, na.rm = TRUE)

  data |>
    dplyr::filter(.data[[time_col]] <= min_max_x)
}

#' Summarise AUDPC for Experimental Plant Disease Data
#'
#' Calculates the Area Under the Disease Progress Curve (AUDPC) across multiple
#' treatments or replicates in a data frame, with options for plateau removal,
#' time truncation, and control efficacy calculation.
#'
#' @param data A data frame containing plant disease progression data.
#' @param time_col A character string specifying the evaluation time column.
#' @param disease_col A character string specifying the disease amount column.
#' @param group_cols A character vector defining experimental units.
#' @param plateau Logical. If \code{TRUE}, removes data points after disease
#'   growth plateaus within each group. Defaults to \code{FALSE}.
#' @param truncate Logical. If \code{TRUE}, truncates data to the smallest
#'   common time frame across groups. Defaults to \code{TRUE}.
#' @param standardize Logical. If \code{TRUE}, standardizes AUDPC by epidemic
#'   duration. Defaults to \code{FALSE}.
#' @param relative_to A character string specifying the control treatment
#'   level. If provided, calculates relative AUDPC (percentage) and control efficacy
#'   (percentage). Defaults to \code{NULL}.
#'
#' @return A data frame with summarized AUDPC metrics per group.
#' @export
#' @importFrom dplyr group_by summarise filter mutate if_any all_of .data
summarise_audpc <- function(data,
                            time_col,
                            disease_col,
                            group_cols,
                            plateau = FALSE,
                            truncate = TRUE,
                            standardize = FALSE,
                            relative_to = NULL) {
  if (isTRUE(plateau)) {
    data <- remove_disease_plateau(
      data = data,
      disease_col = disease_col,
      group_cols = group_cols
    )
  }

  if (isTRUE(truncate)) {
    data <- truncate_epidemic_time(
      data = data,
      time_col = time_col,
      disease_col = disease_col,
      group_cols = group_cols
    )
  }

  result <- data |>
    dplyr::group_by(dplyr::pick(dplyr::all_of(group_cols))) |>
    dplyr::summarise(
      audpc = audpc(
        x = .data[[time_col]],
        y = .data[[disease_col]],
        standardize = standardize
      ),
      .groups = "drop"
    )

  if (!is.null(relative_to)) {
    control_data <- result |>
      dplyr::filter(
        dplyr::if_any(dplyr::all_of(group_cols), ~ .x == relative_to)
      )

    if (nrow(control_data) == 0) {
      rlang::warn(
        paste0("Control group '", relative_to, "' not found. Returning absolute AUDPC only.")
      )
    } else {
      mean_control_audpc <- mean(control_data$audpc, na.rm = TRUE)
      result <- result |>
        dplyr::mutate(
          audpc_relative_pct = (.data$audpc / mean_control_audpc) * 100,
          efficacy_pct = 100 - .data$audpc_relative_pct
        )
    }
  }

  result
}
