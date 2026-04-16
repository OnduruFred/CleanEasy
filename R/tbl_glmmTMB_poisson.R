
#' Summarise a glmmTMB Poisson model and adjust for robust SEs using sandwich approach as a gtsummary table
#'
#' Wraps \code{gtsummary::tbl_regression()} and overwrites the estimate,
#' confidence interval, and p-value columns with values computed from a
#' robust (sandwich) variance–covariance matrix. The result shares the
#' same internal structure as a standard \code{tbl_regression()} output,
#' making it directly compatible with \code{gtsummary::tbl_merge()}.
#'
#' @param model      A fitted \code{glmmTMB} object with \code{family = poisson()}.
#' @param vcov_type  Sandwich covariance type passed to
#'                   \code{sandwich::vcovHC()}. Default \code{"HC0"}
#'                   (cluster-robust). Common alternatives: \code{"HC3"}
#'                   (heteroskedasticity-robust), \code{"HC1"}.
#' @param conf_level Confidence level for the CIs. Default \code{0.95}.
#' @param ...        Additional arguments forwarded to
#'                   \code{gtsummary::tbl_regression()} (e.g. \code{include},
#'                   \code{label}, \code{show_single_row}).
#'
#' @return A \code{tbl_regression} object with robust SEs injected into
#'   \code{estimate}, \code{conf.low}, \code{conf.high}, and \code{p.value}.
#'   Ready for \code{tbl_merge()}, \code{as_gt()}, \code{as_kable_extra()},
#'   etc.
#'
#' @details
#' The function:
#' \enumerate{
#'   \item Calls \code{tbl_regression()} to obtain the full gtsummary table
#'         structure (labels, reference rows, factor levels, etc.).
#'   \item Extracts fixed-effect coefficients from the conditional model via
#'         \code{glmmTMB::fixef(model)$cond}.
#'   \item Computes robust SEs with \code{sandwich::vcovHC()}, aligning names
#'         to the coefficient vector (important when dispersion parameters
#'         are present).
#'   \item Overwrites \code{estimate}, \code{conf.low}, \code{conf.high}, and
#'         \code{p.value} in \code{tbl$table_body} for non-reference rows,
#'         leaving reference-level rows (where \code{estimate == 1}) and
#'         random-effect rows untouched.
#'   \item Adds informative column headers and footnotes.
#' }
#'
#' @examples
#' \dontrun{
#' library(glmmTMB)
#' library(gtsummary)
#' library(CleanEasy)
#'
#' m_poisson <- glmmTMB(
#'   outcome ~ age + sex + smoker + (1 | cluster_id),
#'   data   = dat,
#'   family = poisson(link = "log")
#' )
#'
#' # Standalone
#' tbl_glmmTMB_poisson(m_poisson)
#'
#' # Merge with logistic regression
#' m_logistic <- glm(outcome ~ age + sex + smoker, data = dat, family = binomial())
#'
#' tbl_merge(
#'   tbls        = list(tbl_glmmTMB_poisson(m_poisson),
#'                      tbl_regression(m_logistic, exponentiate = TRUE)),
#'   tab_spanner = c("**Poisson — RR**", "**Logistic — OR**")
#' )
#' }
#'
#' @importFrom glmmTMB fixef
#' @importFrom sandwich vcovHC
#' @importFrom stats pnorm qnorm
#' @importFrom gtsummary tbl_regression modify_header modify_footnote
#' @importFrom dplyr mutate
#'
#' @export
tbl_glmmTMB_poisson <- function(
    model,
    vcov_type  = "HC0",
    conf_level = 0.95,
    ...
) {

  # ── 0. Input validation ────────────────────────────────────────────────────
  if (!inherits(model, "glmmTMB")) {
    stop("`model` must be a fitted glmmTMB object.", call. = FALSE)
  }
  if (!identical(family(model)$family, "poisson")) {
    warning(
      "Function designed for Poisson models; family detected: '",
      family(model)$family, "'.", call. = FALSE
    )
  }

  # ── 1. Extract coefficients and robust SEs ─────────────────────────────────
  beta <- glmmTMB::fixef(model)$cond

  vcov_robust <- tryCatch(
    sandwich::vcovHC(model, type = vcov_type),
    error = function(e) stop(
      "sandwich::vcovHC() failed with type = '", vcov_type, "': ",
      conditionMessage(e), call. = FALSE
    )
  )

  se_robust <- sqrt(diag(vcov_robust))
  se_robust <- se_robust[names(beta)]          # align; drops dispersion params

  z_crit  <- stats::qnorm(1 - (1 - conf_level) / 2)
  z_stat  <- beta / se_robust
  p_vals  <- 2 * stats::pnorm(abs(z_stat), lower.tail = FALSE)
  ci_low  <- exp(beta - z_crit * se_robust)
  ci_high <- exp(beta + z_crit * se_robust)
  RR      <- exp(beta)

  # ── 2. Build tbl_regression scaffold (labels, levels, structure) ───────────
  tbl <- gtsummary::tbl_regression(
    model,
    exponentiate = TRUE,
    conf.level   = conf_level,
    ...
  )

  # ── 3. Overwrite estimate / CI / p with robust versions ───────────────────
  # Only rows whose `variable` name is in the coefficient vector are updated.
  # Reference rows (estimate == 1, conf.low == conf.high == 1, p.value == NA)
  # and random-effect summary rows are automatically preserved because their
  # `variable` values are not in `names(RR)`.
  tbl$table_body <- tbl$table_body |>
    dplyr::mutate(
      estimate  = dplyr::if_else(
        variable %in% names(RR),
        RR[variable],
        estimate
      ),
      conf.low  = dplyr::if_else(
        variable %in% names(ci_low),
        ci_low[variable],
        conf.low
      ),
      conf.high = dplyr::if_else(
        variable %in% names(ci_high),
        ci_high[variable],
        conf.high
      ),
      p.value   = dplyr::if_else(
        variable %in% names(p_vals),
        p_vals[variable],
        p.value
      )
    )

  # ── 4. Column headers and footnotes ───────────────────────────────────────
  ci_header <- paste0("**", round(conf_level * 100), "% CI**")

  tbl <- tbl |>
    gtsummary::modify_header(
      estimate  ~ "**RR**",
      p.value   ~ "**p-value**"
    ) |>
    gtsummary::modify_footnote(
      estimate  ~ "Risk Ratio (RR);",
      p.value   ~ paste0("Two-sided Wald p-value based on ",
                         vcov_type, " robust standard errors"),
      conf.low  ~ paste0(round(conf_level * 100), "% CI derived from ",
                         vcov_type, " robust standard errors")
    )

  # ── 5. Attach metadata ────────────────────────────────────────────────────
  attr(tbl, "CleanEasy_type")       <- "glmmTMB_poisson"
  attr(tbl, "CleanEasy_vcov")       <- vcov_type
  attr(tbl, "CleanEasy_conf_level") <- conf_level

  tbl
}

