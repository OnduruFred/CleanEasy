#' Execute Multiple External R Scripts
#'
#' This function sources and runs one or multiple R scripts from a specified folder
#' in the current R session. It provides robust error handling, logging, and
#' environment management capabilities.
#'
#' @export
#' @param rscript_folder Character string specifying the directory containing
#'        R script files to execute. Works with `here::here()` for consistent
#'        path handling.
#' @param pattern Regular expression pattern for matching R script files.
#'        Default is "\\.R$" (files ending with .R).
#' @param echo Logical indicating whether to echo the script output to console.
#'        Default is `FALSE`.
#' @param verbose Logical indicating whether to display informational messages
#'        about the execution process. Default is `TRUE`.
#' @param stop_on_error Logical indicating whether to stop execution if any
#'        script encounters an error. Default is `FALSE` (continues with next script).
#' @param clean_environment Logical indicating whether to clean the environment
#'        after all scripts have run. Use with caution. Default is `FALSE`.
#' @param ... Additional arguments passed to `source()`.
#'
#' @return Invisibly returns a list containing execution results for each script,
#'         including success status, error messages (if any), and execution time.
#'
#' @examples
#' \dontrun{
#' # Run all R scripts in a folder without echo
#' results <- run_multiple_rscripts("scripts")
#'
#' # Run scripts with echo and stop on error
#' results <- run_multiple_rscripts(
#'   rscript_folder = "analysis_scripts",
#'   echo = TRUE,
#'   stop_on_error = TRUE
#' )
#'
#' # Run only scripts matching a pattern
#' results <- run_multiple_rscripts(
#'   rscript_folder = "scripts",
#'   pattern = "^model_.*\\.R$",
#'   echo = FALSE
#' )
#' }
#'
#' @seealso \code{\link[base]{source}}, \code{\link[here]{here}}
#' @importFrom here here
#' @importFrom tools file_path_sans_ext
run_multiple_rscripts <- function(rscript_folder, pattern = "\\.R$", echo = FALSE,
                                  verbose = TRUE, stop_on_error = FALSE,
                                  clean_environment = FALSE, ...) {

  # Check and install required packages
  if (!requireNamespace("here", quietly = TRUE)) {
    install.packages("here")
  }
  suppressPackageStartupMessages(library(here, quietly = TRUE))

  # Validate input directory
  if (!dir.exists(here(rscript_folder))) {
    stop("Script directory does not exist: ", here(rscript_folder))
  }

  # Get list of R script files
  script_files <- list.files(
    path = here(rscript_folder),
    pattern = pattern,
    full.names = FALSE,
    ignore.case = TRUE
  )

  if (length(script_files) == 0) {
    warning("No R script files found in: ", here(rscript_folder))
    return(invisible(list()))
  }

  if (verbose) {
    message("Found ", length(script_files), " R script(s) to execute")
    message("Scripts: ", paste(script_files, collapse = ", "))
  }

  # Store current environment state for potential restoration
  if (clean_environment) {
    initial_objects <- ls(envir = .GlobalEnv)
  }

  # Initialize results list
  results <- vector("list", length(script_files))
  names(results) <- script_files

  # Execute each script
  for (i in seq_along(script_files)) {
    script_file <- script_files[i]
    script_path <- here(rscript_folder, script_file)

    if (verbose) {
      message("\nExecuting script: ", script_file, " (", i, "/", length(script_files), ")")
    }

    start_time <- Sys.time()

    tryCatch({
      # Execute the script
      source(script_path, echo = echo, ...)

      end_time <- Sys.time()
      execution_time <- as.numeric(difftime(end_time, start_time, units = "secs"))

      results[[script_file]] <- list(
        success = TRUE,
        error_message = NULL,
        execution_time = execution_time,
        timestamp = end_time
      )

      if (verbose) {
        message("✓ Successfully executed: ", script_file,
                " (", round(execution_time, 2), "s)")
      }

    }, error = function(e) {
      end_time <- Sys.time()
      execution_time <- as.numeric(difftime(end_time, start_time, units = "secs"))

      results[[script_file]] <- list(
        success = FALSE,
        error_message = e$message,
        execution_time = execution_time,
        timestamp = end_time
      )

      warning("✗ Failed to execute ", script_file, ": ", e$message)

      if (stop_on_error) {
        stop("Execution stopped due to error in: ", script_file,
             "\nError: ", e$message)
      }
    })
  }

  # Clean environment if requested
  if (clean_environment) {
    if (verbose) message("\nCleaning global environment...")
    current_objects <- ls(envir = .GlobalEnv)
    objects_to_remove <- setdiff(current_objects, initial_objects)
    if (length(objects_to_remove) > 0) {
      rm(list = objects_to_remove, envir = .GlobalEnv)
    }
  }

  # Summary report
  if (verbose) {
    success_count <- sum(sapply(results, function(x) x$success))
    total_time <- sum(sapply(results, function(x) x$execution_time))

    message("\nExecution summary:")
    message("✓ Successful: ", success_count, "/", length(script_files))
    message("✗ Failed: ", length(script_files) - success_count, "/", length(script_files))
    message("⏱ Total execution time: ", round(total_time, 2), " seconds")
  }

  invisible(results)
}
