#' Pairwise Co-occurrence Metrics for Binary Variables
#'
#' This function computes observed and expected joint probabilities,
#' the observed-to-expected ratio, and the Jaccard similarity coefficient
#' for all unique pairs of binary (0/1) variables in a data frame.
#'
#' @param data A data frame or tibble with binary (0/1) variables.
#' @return A tibble containing pairwise results with columns:
#'   - Var1, Var2
#'   - Observed (joint probability)
#'   - Expected (joint probability)
#'   - OE_Ratio (observed-to-expected ratio)
#'   - Jaccard (similarity coefficient)
#' @importFrom purrr map_dfr
#' @importFrom tibble tibble
#' @importFrom stats complete.cases
#' @export
#'
#' @examples
#' # Example usage:
#' set.seed(123)
#' df <- data.frame(
#'   HIV = rbinom(100, 1, 0.25),
#'   Malaria = rbinom(100, 1, 0.35),
#'   Anemia = rbinom(100, 1, 0.40)
#' )
#' CleanEasy::pairwise_metrics(df)
#'
pairwise_metrics <- function(data) {
  # Ensure input is a data frame
  if (!is.data.frame(data)) {
    stop("Input must be a data frame or tibble containing binary variables.")
  }

  # Check for binary data (0/1)
  if (!all(data %in% c(0, 1))) {
    warning("Non-binary values detected. Make sure variables are coded as 0/1.")
  }

  # Create all unique variable pairs
  disease_pairs <- combn(names(data), 2, simplify = FALSE)

  # Internal function to compute metrics for each pair
  compute_metrics <- function(pair, data) {
    var1 <- pair[1]
    var2 <- pair[2]

    # Extract columns
    x <- data[[var1]]
    y <- data[[var2]]

    # Remove missing values if any
    valid <- complete.cases(x, y)
    x <- x[valid]
    y <- y[valid]

    # Observed co-occurrence (joint probability)
    obs <- mean(x == 1 & y == 1)

    # Expected co-occurrence under independence
    exp_val <- mean(x) * mean(y)

    # Observed-to-Expected ratio
    oe_ratio <- ifelse(exp_val > 0, obs / exp_val, NA)

    # Jaccard similarity coefficient
    jaccard <- ifelse(sum(x == 1 | y == 1) > 0,
                      sum(x == 1 & y == 1) / sum(x == 1 | y == 1),
                      NA)

    tibble::tibble(
      Var1 = var1,
      Var2 = var2,
      `Observed` = round(obs*nrow(data), 3),
      `Expected` = round(exp_val*nrow(data), 3),
      `Observed (joint probability)` = round(obs, 3),
      `Expected (joint probability)` = round(exp_val, 3),
      OE_Ratio = round(oe_ratio, 2),
      Jaccard = round(jaccard, 2)
    )
  }

  # Apply across all pairs using purrr
  purrr::map_dfr(disease_pairs, compute_metrics, data = data) %>% arrange(desc(Observed))
}
