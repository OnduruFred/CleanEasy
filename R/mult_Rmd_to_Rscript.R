#' Convert Multiple Rmarkdown Files to R Scripts
#'
#' This function converts one or more Rmarkdown (.Rmd) files into R scripts (.R)
#' and saves them to the specified output directory. The function uses the `here`
#' package for consistent path handling and `knitr::purl()` for conversion.
#'
#' @export
#' @param Rmd_input_folder Character string specifying the input directory
#'        containing Rmarkdown files. Works with `here::here()` for consistent
#'        path handling.
#' @param Rscript_output_folder Character string specifying the output directory
#'        where R scripts will be saved.
#' @param pattern Regular expression pattern for matching Rmarkdown files.
#'        Default is "\\.Rmd$" (files ending with .Rmd).
#' @param documentation Integer controlling documentation level in output.
#'        See `?knitr::purl` for details. Default is 2.
#' @param ... Additional arguments passed to `knitr::purl()`.
#'
#' @return Invisibly returns a character vector of paths to the created R scripts.
#'         Mainly called for its side effects of creating R script files.
#'
#' @examples
#' \dontrun{
#' # Convert all Rmd files in "rmd_files" to R scripts in "r_scripts"
#' mult_Rmd_to_Rscript(
#'   Rmd_input_folder = "rmd_files",
#'   Rscript_output_folder = "r_scripts"
#' )
#'
#' # Convert only files matching a specific pattern
#' mult_Rmd_to_Rscript(
#'   Rmd_input_folder = "analysis",
#'   Rscript_output_folder = "scripts",
#'   pattern = "^analysis_.*\\.Rmd$"
#' )
#' }
#'
#' @seealso \code{\link[knitr]{purl}}, \code{\link[here]{here}},
#'          \code{\link[stringr]{str_replace}}
#' @importFrom knitr purl
#' @importFrom here here
#' @importFrom stringr str_replace
#' @importFrom tools file_path_sans_ext
mult_Rmd_to_Rscript <- function(Rmd_input_folder, Rscript_output_folder,
                                pattern = "\\.Rmd$", documentation = 2, ...) {

  # Check and install required packages
  required_packages <- c("here", "stringr", "knitr")
  missing_packages <- required_packages[!required_packages %in% installed.packages()[,"Package"]]

  if (length(missing_packages) > 0) {
    message("Installing required packages: ", paste(missing_packages, collapse = ", "))
    install.packages(missing_packages)
  }

  # Load required packages
  suppressPackageStartupMessages({
    library(here, quietly = TRUE)
    library(stringr, quietly = TRUE)
    library(knitr, quietly = TRUE)
  })

  # Validate input directories
  if (!dir.exists(here(Rmd_input_folder))) {
    stop("Input directory does not exist: ", here(Rmd_input_folder))
  }

  # Create output directory if it doesn't exist
  if (!dir.exists(here(Rscript_output_folder))) {
    message("Creating output directory: ", here(Rscript_output_folder))
    dir.create(here(Rscript_output_folder), recursive = TRUE, showWarnings = FALSE)
  }

  # Get list of Rmarkdown files
  rmd_files <- list.files(
    path = here(Rmd_input_folder),
    pattern = pattern,
    full.names = FALSE,
    ignore.case = TRUE
  )

  if (length(rmd_files) == 0) {
    warning("No Rmarkdown files found in: ", here(Rmd_input_folder))
    return(invisible(character(0)))
  }

  message("Found ", length(rmd_files), " Rmarkdown file(s) to convert")

  # Initialize vector to store output file paths
  output_files <- character(length(rmd_files))

  # Convert each Rmd file
  for (i in seq_along(rmd_files)) {
    rmd_file <- rmd_files[i]
    r_file <- stringr::str_replace(rmd_file, "\\.Rmd$", ".R")

    input_path <- here(Rmd_input_folder, rmd_file)
    output_path <- here(Rscript_output_folder, r_file)

    tryCatch({
      knitr::purl(
        input = input_path,
        output = output_path,
        documentation = documentation,
        ...
      )

      output_files[i] <- output_path
      message("Converted: ", rmd_file, " -> ", r_file)

    }, error = function(e) {
      warning("Failed to convert ", rmd_file, ": ", e$message)
      output_files[i] <- NA_character_
    })
  }

  # Return paths to successfully created files
  successful_files <- output_files[!is.na(output_files)]

  if (length(successful_files) > 0) {
    message("Successfully converted ", length(successful_files), " file(s)")
  } else {
    warning("No files were successfully converted")
  }

  invisible(successful_files)
}
