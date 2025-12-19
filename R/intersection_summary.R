#' Calculate intersection statistics among binary variables
#'
#' This function computes intersection statistics (observed vs. expected counts,
#' odds ratios, phi coefficients, and significance tests) for all combinations
#' of 2 and more binary variables in a dataset. Variables with fewer than \code{min_prop}
#' proportion of 1s are automatically excluded. Optionally, intersections can be
#' made exclusive so that each row belongs to only one intersection set, starting
#' from the largest combinations (\code{max_comb}) down to smaller ones (\code{min_comb}).
#'
#' @param data A data frame containing binary (0/1) variables.
#' @param min_prop Numeric. Minimum proportion of 1s for a variable to be included (default = 0.05).
#' @param min_comb Integer. Minimum size of combinations to consider (default = 2).
#' @param max_comb Integer. Maximum size of combinations to consider (default = 3).
#' @param fdr Logical. Whether to apply FDR correction to p-values (default = TRUE).
#' @param exclusive Logical. If TRUE, each row belongs to only one intersection, starting from larger combinations (default = FALSE).
#' @param verbose Logical. Whether to display progress messages (default = TRUE).
#'
#' @return A tibble summarizing intersections with key statistics.
#'
#' @import tidyr dplyr purrr tibble scales epitools
#' @export
#'
intersection_summary <- function(data,
                                 min_prop = 0.05,
                                 min_comb = 2,
                                 max_comb = 3,
                                 fdr = TRUE,
                                 exclusive = FALSE,
                                 verbose = TRUE) {

  inform <- function(msg) if (verbose) message(msg)

  # Step 1: Filter binary variables
  if (verbose) inform("Filtering binary variables by proportion...")

  var_summary <- data %>%
    summarise(across(where(~ all(.x %in% c(0, 1, NA))),
                     ~ mean(.x == 1, na.rm = TRUE))) %>%
    pivot_longer(everything(), names_to = "Variable", values_to = "Prop_1") %>%
    mutate(n_1 = round(Prop_1 * nrow(data))) %>%
    filter(Prop_1 >= min_prop)

  if (nrow(var_summary) == 0)
    stop("No binary variables meet the minimum proportion threshold.")

  if (verbose) {
    cat("\n--- Variable Summary ---\n")
    print(var_summary)
    cat("\n")
  }

  conditions <- var_summary$Variable
  data <- data[, conditions, drop = FALSE]

  # Step 2: Generate combinations safely (descending order for exclusivity)
  max_comb <- min(max_comb, length(conditions))
  min_comb <- min(min_comb, length(conditions))
  if (length(conditions) < 2)
    stop("At least two variables are required for intersections.")

  inform(paste0("Generating combinations of size ", min_comb, " to ", max_comb, "..."))

  combos <- purrr::map(min_comb:max_comb, ~ combn(conditions, .x, simplify = FALSE)) %>%
    purrr::flatten()

  # When exclusive, analyze largest combinations first
  if (exclusive) {
    combos <- combos[order(purrr::map_int(combos, length), decreasing = TRUE)]
  }

  inform(paste0("✔ Total combinations to analyze: ", length(combos)))

  # Step 3: Exclusive logic and computation
  assigned_rows <- rep(FALSE, nrow(data))
  results <- list()

  for (vars in combos) {
    # Handle exclusivity priority
    if (exclusive) {
      available <- !assigned_rows
      if (!any(available)) next
      intersection <- available &
        (rowSums(data[available, vars, drop = FALSE] == 1, na.rm = TRUE) == length(vars))
    } else {
      intersection <- rowSums(data[, vars, drop = FALSE] == 1, na.rm = TRUE) == length(vars)
    }

    obs <- sum(intersection)
    if (obs == 0) next  # skip empty intersections

    probs <- colMeans(data[, vars, drop = FALSE])
    exp_n <- prod(probs) * nrow(data)
    deviation <- ifelse(exp_n > 0, ((obs - exp_n) / exp_n) * 100, NA)

    OR <- CI_low <- CI_high <- p_val <- phi <- NA

    # --- 2-variable case ---
    if (length(vars) == 2) {
      tbl <- table(data[[vars[1]]], data[[vars[2]]])
      if (any(tbl == 0)) tbl <- tbl + 0.5

      fisher <- suppressWarnings(fisher.test(tbl))
      p_val <- fisher$p.value

      or_obj <- suppressWarnings(tryCatch(epitools::oddsratio(tbl), error = function(e) NULL))
      if (!is.null(or_obj)) {
        OR <- or_obj$measure[2, 1]
        CI_low <- or_obj$measure[2, 2]
        CI_high <- or_obj$measure[2, 3]
      }

      phi <- suppressWarnings(
        tryCatch({
          sqrt(chisq.test(tbl, correct = FALSE)$statistic / sum(tbl))
        }, error = function(e) NA)
      )

      # --- 3+ variable case ---
    } else {
      combo_df <- data %>%
        mutate(intersect = ifelse(rowSums(select(., all_of(vars))) == length(vars), 1, 0))

      p_val <- suppressWarnings(
        tryCatch(prop.test(sum(combo_df$intersect), nrow(data),
                           p = prod(probs))$p.value, error = function(e) NA)
      )

      phi <- suppressWarnings(
        tryCatch(sqrt((obs - exp_n)^2 / (exp_n * nrow(data))), error = function(e) NA)
      )
    }

    results[[length(results) + 1]] <- tibble(
      Intersection = paste(vars, collapse = " + "),
      n = obs,
      `Expected (n)` = round(exp_n, 2),
      `Deviation (%)` = round(deviation, 2),
      `OR (95% CI)` = ifelse(!is.na(OR),
                             sprintf("%.2f (%.2f–%.2f)", OR, CI_low, CI_high),
                             "N/A"),
      `Phi coefficient` = round(phi, 2),
      `P-value` = p_val
    )

    if (exclusive && obs > 0) assigned_rows[intersection] <- TRUE
  }

  # Step 4: Combine results
  results_df <- bind_rows(results) %>%
    mutate(
      `FDR-adjusted P` = if (fdr) p.adjust(`P-value`, method = "fdr") else NA_real_,
      `n (%)` = paste0(n, " (", round(100 * n / nrow(data), 1), "%)"),
      `P-value` = scales::pvalue(`P-value`),
      `FDR-adjusted P` = if (fdr) scales::pvalue(`FDR-adjusted P`) else NA_character_
    ) %>%
    select(Intersection, `n (%)`, `Expected (n)`, `Deviation (%)`,
           `OR (95% CI)`, `Phi coefficient`, `P-value`, `FDR-adjusted P`) %>%
    filter(`n (%)` != "0 (0%)")

  inform("✔ Intersection analysis complete.")
  return(results_df)
}
