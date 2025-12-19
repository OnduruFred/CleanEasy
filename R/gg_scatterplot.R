#' Flexible Scatter Plot Wrapper for ggplot2
#'
#' Creates customizable scatter plots with optional features including color mapping,
#' size mapping, correlation testing, and faceting. Designed for exploratory data analysis
#' with sensible defaults and comprehensive customization options.
#'
#' @export
#' @param data Dataset (data frame or tibble) containing the variables to plot.
#' @param x Numeric variable for the x-axis.
#' @param y Numeric variable for the y-axis.
#' @param fill Variable to map to point fill color (optional). Can be numeric or categorical.
#' @param size Variable to map to point size (optional). Should be numeric.
#' @param shape Point shape (numeric code or variable name). Default is 21 (filled circle with border).
#' @param color Point border color. Default is "white".
#' @param alpha Point transparency (0 to 1). Default is 1 (fully opaque).
#' @param size_n Default point size when no size mapping is specified. Default is 3.
#' @param fill_n Default fill color when no fill mapping is specified. Default is "grey35".
#' @param cor_test Logical indicating whether to add Pearson correlation coefficient.
#'                Default is FALSE.
#' @param facet_wrap Logical indicating whether to facet the plot. Default is FALSE.
#' @param wrap_with Variable used for faceting when facet_wrap = TRUE.
#' @param ncol Number of columns in faceted plot. Default is 3.
#' @param scale Scale type for faceted plots ("fixed", "free", "free_x", "free_y").
#'             Default is "free".
#' @param facet_legend Logical indicating whether to show legend in faceted plots.
#'                    Default is FALSE.
#' @param title Plot title. If NULL, generates automatic title from variable names.
#' @param x_lab X-axis label. If NULL, uses variable name.
#' @param y_lab Y-axis label. If NULL, uses variable name.
#' @param ... Additional arguments passed to \code{geom_point()}.
#'
#' @return A ggplot object representing the scatter plot.
#'
#' @examples
#' \dontrun{
#' if (requireNamespace("gapminder", quietly = TRUE)) {
#'   library(gapminder)
#'
#'   # Basic scatter plot
#'   gg_scatter(gapminder, x = gdpPercap, y = lifeExp)
#'
#'   # With fill color mapping
#'   gg_scatter(gapminder, x = gdpPercap, y = lifeExp, fill = continent)
#'
#'   # With size and fill mapping
#'   gg_scatter(gapminder, x = gdpPercap, y = lifeExp,
#'              fill = continent, size = pop)
#'
#'   # With correlation test
#'   gg_scatter(gapminder, x = gdpPercap, y = lifeExp, cor_test = TRUE)
#'
#'   # With faceting and custom title
#'   gg_scatter(gapminder, x = gdpPercap, y = lifeExp, fill = continent,
#'              facet_wrap = TRUE, wrap_with = year, ncol = 4,
#'              title = "Life Expectancy vs GDP by Year")
#' }
#' }
#'
#' @importFrom ggplot2 ggplot aes geom_point theme_minimal labs facet_wrap
#' @importFrom ggplot2 theme element_text
#' @importFrom ggpubr stat_cor
#' @importFrom rlang enquo quo_is_null as_name enexpr
#' @importFrom dplyr pull
#' @importFrom stats as.formula
gg_scatter <- function(data, x, y, fill = NULL, size = NULL, shape = 21,
                       color = "white", alpha = 1, size_n = 3, fill_n = "grey35",
                       cor_test = FALSE, facet_wrap = FALSE, wrap_with = NULL,
                       ncol = 3, scale = "free", facet_legend = FALSE,
                       title = NULL, x_lab = NULL, y_lab = NULL, ...) {

  # Check and load required packages
  required_packages <- c("ggplot2", "ggpubr", "dplyr", "rlang")
  missing_packages <- required_packages[!required_packages %in% installed.packages()[,"Package"]]

  if (length(missing_packages) > 0) {
    message("Installing required packages: ", paste(missing_packages, collapse = ", "))
    install.packages(missing_packages)
  }

  suppressPackageStartupMessages({
    library(ggplot2, quietly = TRUE)
    library(ggpubr, quietly = TRUE)
    library(dplyr, quietly = TRUE)
    library(rlang, quietly = TRUE)
  })

  # Capture expressions
  x_expr <- enquo(x)
  y_expr <- enquo(y)
  fill_expr <- enquo(fill)
  size_expr <- enquo(size)
  wrap_expr <- enquo(wrap_with)

  # Validate inputs
  if (!is.data.frame(data)) {
    stop("data must be a data frame or tibble", call. = FALSE)
  }

  # Check if variables exist in data
  check_variable_exists <- function(var_expr, var_name) {
    var_name <- as_name(var_expr)
    if (!var_name %in% names(data)) {
      stop("Variable '", var_name, "' not found in data", call. = FALSE)
    }
  }

  check_variable_exists(x_expr, "x")
  check_variable_exists(y_expr, "y")
  if (!quo_is_null(fill_expr)) check_variable_exists(fill_expr, "fill")
  if (!quo_is_null(size_expr)) check_variable_exists(size_expr, "size")
  if (facet_wrap && !quo_is_null(wrap_expr)) check_variable_exists(wrap_expr, "wrap_with")

  # Check if x and y are numeric
  if (!is.numeric(pull(data, !!x_expr)) || !is.numeric(pull(data, !!y_expr))) {
    stop("Both x and y must be numeric variables", call. = FALSE)
  }

  # Create base plot with aesthetic mapping
  base_aes <- aes(x = !!x_expr, y = !!y_expr)

  # Add optional aesthetics
  if (!quo_is_null(fill_expr)) {
    base_aes$fill <- enexpr(fill)
  }

  if (!quo_is_null(size_expr)) {
    base_aes$size <- enexpr(size)
  }

  # Build the plot
  gg_plt <- ggplot(data, base_aes) +
    geom_point(
      shape = shape,
      color = color,
      alpha = alpha,
      show.legend = TRUE,
      ...
    ) +
    theme_minimal() +
    labs(
      title = title %||% paste(as_name(x_expr), "vs", as_name(y_expr)),
      x = x_lab %||% as_name(x_expr),
      y = y_lab %||% as_name(y_expr)
    )

  # Handle default aesthetics for non-mapped properties
  if (quo_is_null(fill_expr)) {
    gg_plt <- gg_plt +
      aes(fill = after_scale(fill_n)) %+%
      gg_plt$data
  }

  if (quo_is_null(size_expr)) {
    gg_plt <- gg_plt +
      aes(size = after_scale(size_n)) %+%
      gg_plt$data
  }

  # Add correlation test if requested
  if (cor_test) {
    gg_plt <- gg_plt +
      stat_cor(
        aes(fill = NULL, size = NULL),
        method = "pearson",
        label.sep = "\n",
        size = 3.2,
        show.legend = FALSE
      )
  }

  # Handle faceting
  if (facet_wrap && !quo_is_null(wrap_expr)) {
    facet_formula <- as.formula(paste("~", as_name(wrap_expr)))

    gg_plt <- gg_plt +
      facet_wrap(facet_formula, ncol = ncol, scales = scale)

    if (!facet_legend) {
      gg_plt <- gg_plt +
        theme(legend.position = "none")
    }
  }

  return(gg_plt)
}

# Helper function for NULL coalescing
`%||%` <- function(x, y) if (is.null(x)) y else x
