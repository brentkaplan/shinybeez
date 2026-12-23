#' Demand Curve Fitting
#'
#' Pure functions for fitting demand curves via beezdemand::fit_demand_fixed,
#' with support for grouped and ungrouped data.

box::use(
  beezdemand[fit_demand_fixed],
  dplyr,
  rhino,
)

box::use(
  app / logic / telemetry_schema[scrub_user_strings],
)

#' Map equation UI label to beezdemand equation code
#'
#' @param eq_label Character string from UI selectInput
#' @return Character code for beezdemand ("koff" or "hs")
#' @export
resolve_equation <- function(eq_label) {
  switch(
    eq_label,
    "Exponentiated (with k)" = "koff",
    "Exponential (with k)" = "hs",
    "Simplified (no k)" = "simplified",
    stop("Unknown equation label: ", eq_label)
  )
}

#' Resolve k value from UI input
#'
#' Converts k to numeric if it's a recognized numeric string,
#' otherwise passes through as-is (e.g., "ind", "fit", "range").
#'
#' @param kval Character or numeric k value from UI
#' @param k_values Numeric vector of recognized k values
#' @return Numeric or character k value for fit_demand_fixed
#' @export
resolve_k_value <- function(kval, k_values) {
  if (is.null(kval)) return(NULL)
  if (kval %in% as.character(k_values)) {
    as.numeric(kval)
  } else {
    kval
  }
}

#' Describe a demand fit for telemetry
#'
#' Built once per Calculate click and reused for every telemetry event of that
#' fit (started / completed / failed / timeout / cancelled) and for the error
#' row, so all of them are joinable on an identical parameter set. Carries the
#' data size as counts only, never the data itself.
#'
#' @param spec List with is_grouped, eq, agg, k, constrainq0 (the worker spec)
#' @param data Data frame the fit runs on (must have an `id` column)
#' @return Named list; NULL entries are kept so they serialise as JSON null
#' @export
fit_params <- function(spec, data) {
  list(
    equation = spec$eq,
    k = spec$k,
    aggregation = spec$agg,
    constrainq0 = spec$constrainq0,
    grouped = isTRUE(spec$is_grouped),
    n_rows = nrow(data),
    n_ids = length(unique(data$id))
  )
}

#' Resolve aggregation parameter for fit_demand_fixed
#'
#' @param agg_label Character analysis type from UI
#' @return NULL (for individual) or the aggregation type
#' @export
resolve_aggregation <- function(agg_label) {
  if (is.null(agg_label) || agg_label == "Ind") NULL else agg_label
}

#' Resolve Q0 constraint
#'
#' @param q0_val Numeric Q0 value from UI
#' @param fix_q0 Logical whether to constrain Q0
#' @return NULL or the Q0 value
#' @export
resolve_q0_constraint <- function(q0_val, fix_q0) {
  if (is.null(q0_val) || !fix_q0) NULL else q0_val
}

#' Check a constrained Q0 before fitting
#'
#' Q0 is consumption at zero price, so a constraint must be a positive number. A Q0
#' of 0 (the input's old default) makes koff predict zero everywhere and hs take
#' log10(0); production ran such a fit on 2026-10-06.
#'
#' @param q0_val Numeric Q0 value from UI (NULL or NA when the box is empty)
#' @param fix_q0 Logical whether to constrain Q0
#' @return NULL when the fit can run, otherwise a message for the user
#' @export
q0_constraint_problem <- function(q0_val, fix_q0) {
  if (!isTRUE(fix_q0)) {
    return(NULL)
  }
  ok <- is.numeric(q0_val) && length(q0_val) == 1 && is.finite(q0_val) && q0_val > 0
  if (ok) NULL else "Enter a Q0 greater than 0 to constrain Q0, or untick the Q0 option."
}

# Column names for rounding in results
results_cols_2dp <- c(
  "Q0d", "K", "R2", "Q0se", "AbsSS", "SdRes",
  "Q0Low", "Q0High", "EV", "Omaxd", "Pmaxd", "Omaxa", "Pmaxa"
)
# Significant digits, not decimal places: alpha is often 1e-5 or smaller, which four
# decimal places turned into 0 in the table and its exports.
results_cols_4sig <- c(
  "Alpha", "Alphase", "AlphaLow", "AlphaHigh",
  "alpha_star", "alpha_star_se"
)

# Multi-start diagnostics beezdemand appends after `converged`. Fitting internals: kept on
# the raw output, not shown in the results table or its exports.
results_cols_hidden <- c(
  "converged_strict", "n_starts_tried", "n_starts_converged", "start_source"
)

#' Format fit_demand_fixed output into a clean results data frame
#'
#' @param output List output from fit_demand_fixed (or synthetic grouped list)
#' @return Formatted data frame: 2 decimal places, alpha columns to 4 significant digits
#' @export
format_demand_results <- function(output) {
  output$results |>
    dplyr$select(!(Intensity:Pmaxe), -dplyr$any_of(results_cols_hidden)) |>
    dplyr$mutate(
      dplyr$across(dplyr$any_of(results_cols_2dp), \(x) round(x, 2)),
      dplyr$across(dplyr$any_of(results_cols_4sig), \(x) signif(x, 4))
    )
}

#' Fit demand curves for ungrouped data
#'
#' @param data Data frame with id, x, y columns
#' @param eq Equation code ("koff" or "hs")
#' @param agg Aggregation type (NULL, "Pooled", "Mean")
#' @param k Numeric or character k value
#' @param constrainq0 NULL or numeric Q0 constraint
#' @return List with output (raw fit_demand_fixed result), results (formatted df),
#'   and failed_groups (always empty character vector for ungrouped)
#' @export
fit_demand_ungrouped <- function(data, eq, agg, k, constrainq0 = NULL) {
  output <- fit_demand_fixed(
    data = data,
    equation = eq,
    agg = agg,
    k = k,
    constrainq0 = constrainq0
  )
  list(
    output = output,
    results = format_demand_results(output),
    failed_groups = character(0)
  )
}

#' Fit demand curves for grouped data
#'
#' Fits each group independently and collects failed groups for reporting.
#'
#' @param data Data frame with id, x, y, group columns
#' @param eq Equation code ("koff" or "hs")
#' @param agg Aggregation type (NULL, "Pooled", "Mean")
#' @param k Numeric or character k value
#' @param constrainq0 NULL or numeric Q0 constraint
#' @return List with output (raw fit_demand_fixed result), results (formatted df),
#'   and failed_groups (character vector of group names that failed), or NULL if
#'   all groups fail
#' @export
fit_demand_grouped <- function(data, eq, agg, k, constrainq0 = NULL) {
  if (!"group" %in% colnames(data)) {
    stop("Grouping requested but no 'group' column found in data.")
  }

  all_groups <- sort(unique(as.character(data$group)))

  group_fits <- data |>
    dplyr$group_by(group) |>
    dplyr$group_map(
      ~ {
        fit_result <- tryCatch(
          fit_demand_fixed(
            data = .x,
            equation = eq,
            agg = agg,
            k = k,
            constrainq0 = constrainq0
          ),
          error = function(e) {
            # The label is the user's text and stays out of the log; the interface names the
            # failed groups. The message is interpolated as data, not as a glue template.
            fit_error <- scrub_user_strings(conditionMessage(e))
            rhino$log$warn("A group failed to fit: {fit_error}")
            NULL
          }
        )
        if (!is.null(fit_result)) {
          list(
            group = dplyr$first(.x$group),
            fit_result_1 = fit_result$results,
            fit_result_3 = fit_result$predictions
          )
        }
      },
      .keep = TRUE
    )

  # Filter out NULL results from failed fits
  group_fits <- group_fits[!sapply(group_fits, is.null)]

  # Determine which groups failed
  succeeded_groups <- sapply(group_fits, function(x) as.character(x$group))
  failed_groups <- setdiff(all_groups, succeeded_groups)

  if (length(failed_groups) > 0) {
    rhino$log$warn("{length(failed_groups)} of {length(all_groups)} groups failed to fit")
  }

  if (length(group_fits) == 0) {
    return(NULL)
  }

  output <- list(
    results = dplyr$bind_rows(lapply(group_fits, function(x) {
      cbind(group = x$group, x$fit_result_1)
    })),
    fits = NULL,
    predictions = dplyr$bind_rows(lapply(group_fits, function(x) {
      cbind(group = x$group, x$fit_result_3[[1]])
    }))
  )

  list(
    output = output,
    results = format_demand_results(output),
    failed_groups = failed_groups
  )
}
