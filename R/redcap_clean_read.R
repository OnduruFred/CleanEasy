#' Download and Clean REDCap Data with Proper Variable Labels
#'
#' The `redcap_clean_read()` function downloads data from a REDCap project using the API,
#' retrieves human-readable label data, and applies appropriate variable labels from the
#' project metadata. This ensures that the resulting data frame has both the labeled values
#' and proper variable descriptions.
#'
#' @export
#' @param token REDCap API token (character string). Obtain from REDCap project settings.
#' @param uri REDCap API endpoint URL (character string). Typically ends with "/api/".
#'
#' @return A data frame containing the REDCap data with human-readable values and
#'         properly labeled variables using the field labels from REDCap metadata.
#'
#' @examples
#' \dontrun{
#' # Download and clean REDCap data
#' clean_data <- redcap_clean_read(
#'   token = "YOUR_REDCAP_API_TOKEN",
#'   uri = "https://your-redcap-instance.edu/api/"
#' )
#'
#' # View the cleaned data with proper labels
#' head(clean_data)
#' str(clean_data)
#' }
#'
#' @seealso \code{\link[REDCapR]{redcap_read}}, \code{\link[REDCapR]{redcap_metadata_read}},
#'          \code{\link[labelled]{var_label}}
#' @importFrom REDCapR redcap_read
#' @importFrom labelled var_label
#'
redcap_clean_read <- function(token, uri) {
  # Function to safely install and load packages
  ensure_packages <- function(packages) {
    for (pkg in packages) {
      if (!requireNamespace(pkg, quietly = TRUE)) {
        message("Installing package: ", pkg)
        install.packages(pkg)
      }
      suppressPackageStartupMessages(library(pkg, character.only = TRUE))
    }
  }

  # Ensure required packages are available
  ensure_packages(c("REDCapR", "labelled"))

  tryCatch({
    # Download label data (human-readable)
    label_data <- redcap_read_oneshot(
      redcap_uri = uri,
      token = token,
      raw_or_label = "label",
      raw_or_label_headers = "label",
      verbose = FALSE
    )$data

    if (is.null(label_data) || nrow(label_data) == 0) {
      stop("No data returned from REDCap. Check your token and API URL.")
    }

    # Download raw data
    raw_data <- redcap_read_oneshot(
      redcap_uri = uri,
      token = token,
      raw_or_label = "label",
      raw_or_label_headers = "raw",
      verbose = FALSE
    )$data

    # Clean the dataset and variable labels
    # Store original labeled column names before replacement
    original_names <- names(label_data)

    # Replace column names with raw data names
    names(label_data) <- names(raw_data)

    # Set variable labels to the original labeled names
    var_label(label_data) <- original_names

    clean_data <- label_data

    message("Successfully downloaded ", nrow(clean_data), " records with ",
            ncol(clean_data), " variables.")

    return(clean_data)

  }, error = function(e) {
    stop("REDCap data download failed: ", e$message)
  })
}
