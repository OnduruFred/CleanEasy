#' Pairwise Co-occurrence Metrics for Binary Variables
#'
#' This function computes observed and expected joint probabilities,
#' the observed-to-expected (O/E) ratio, 95% confidence intervals for the O/E
#' ratio using the exact Garwood-Poisson method via [stats::poisson.test()],
#' a two-sided p-value testing whether O/E differs from 1 (i.e., independence),
#' and the Jaccard similarity coefficient for all unique pairs of binary (0/1)
#' variables in a data frame.
#'
#' @param data A data frame or tibble with binary (0/1) variables.
#' @return A tibble containing pairwise results with columns:
#'   - \code{Var1}, \code{Var2}: Variable names
#'   - \code{Observed}: Raw observed co-occurrence count
#'   - \code{Expected}: Raw expected co-occurrence count (under independence)
#'   - \code{Observed (joint probability)}: Observed joint probability
#'   - \code{Expected (joint probability)}: Expected joint probability
#'   - \code{OE_Ratio}: Observed-to-expected ratio
#'   - \code{OE_CI_Lower}, \code{OE_CI_Upper}: 95% CI for O/E ratio (Garwood exact Poisson method)
#'   - \code{P_Value}: Two-sided p-value from [stats::poisson.test()] testing O/E = 1
#'   - \code{Jaccard}: Jaccard similarity coefficient
#' @importFrom purrr map_dfr
#' @importFrom tibble tibble
#' @importFrom stats complete.cases poisson.test
#' @importFrom dplyr arrange desc
#' @export
#'
#' @examples
#' # Example usage:
#' set.seed(123)
#' df <- data.frame(
#'   HIV      = rbinom(100, 1, 0.25),
#'   Malaria  = rbinom(100, 1, 0.35),
#'   Anemia   = rbinom(100, 1, 0.40)
#' )
#' CleanEasy::pairwise_metrics(df)
#'
pairwise_metrics <- function(data) {
  # --- Input validation -------------------------------------------------------
  if (!is.data.frame(data)) {
    stop("Input must be a data frame or tibble containing binary variables.")
  }
  if (!all(unlist(data) %in% c(0, 1, NA))) {
    warning(
      "Non-binary values detected. Ensure all variables are coded as 0/1."
    )
  }

  # --- All unique variable pairs ----------------------------------------------
  disease_pairs <- combn(names(data), 2, simplify = FALSE)

  # --- Internal per-pair computation ------------------------------------------
  compute_metrics <- function(pair, data) {
    var1 <- pair[1]
    var2 <- pair[2]

    x <- data[[var1]]
    y <- data[[var2]]

    # Drop rows with missing values
    valid <- complete.cases(x, y)
    x <- x[valid]
    y <- y[valid]
    n <- length(x)

    # --- Core counts & probabilities ------------------------------------------
    O <- sum(x == 1 & y == 1)          # raw observed count
    exp_prob <- mean(x) * mean(y)      # expected joint probability
    E <- exp_prob * n                  # raw expected count

    obs_prob <- O / n                  # observed joint probability
    oe_ratio <- ifelse(E > 0, O / E, NA_real_)

    # --- Garwood exact Poisson CI & p-value -----------------------------------
    # poisson.test(O, T) treats T as the "time" (exposure) so the rate = O/T
    # Setting T = E gives rate = O/E, exactly our O/E ratio.
    # The null hypothesis r = 1 tests O/E = 1 (i.e., independence).
    if (!is.na(oe_ratio) && E > 0 && O >= 0) {
      pt <- poisson.test(O, T = E, r = 1, alternative = "two.sided")
      ci_lower <- round(pt$conf.int[1], 3)
      ci_upper <- round(pt$conf.int[2], 3)
      p_value <- dplyr::case_when(
        pt$p.value < 0.001 ~ "<0.001",
        pt$p.value < 0.01 ~ as.character(round(pt$p.value, 3)),
        TRUE ~ as.character(round(pt$p.value, 2))
      )
    } else {
      ci_lower <- NA_real_
      ci_upper <- NA_real_
      p_value <- NA_character_ # <-- match character type
    }

    # --- Jaccard similarity ---------------------------------------------------
    jaccard <- ifelse(
      sum(x == 1 | y == 1) > 0,
      sum(x == 1 & y == 1) / sum(x == 1 | y == 1),
      NA_real_
    )

    # --- Return tibble --------------------------------------------------------
    tibble::tibble(
      Var1 = var1,
      Var2 = var2,
      Observed = O,
      Expected = round(E, 2),
      `Observed (joint probability)` = round(obs_prob, 3),
      `Expected (joint probability)` = round(exp_prob, 3),
      Jaccard = round(jaccard, 2),
      OE_Ratio = round(oe_ratio, 2),
      OE_CI_Lower = ci_lower,
      OE_CI_Upper = ci_upper,
      P_Value = p_value
    )
  }

  # --- Apply across all pairs -------------------------------------------------
  purrr::map_dfr(disease_pairs, compute_metrics, data = data) %>%
    dplyr::arrange(dplyr::desc(Observed))
}
