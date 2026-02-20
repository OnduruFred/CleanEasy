#' Export a List of Data Frames to a Multi-Sheet Excel Workbook
#'
#' @param sheet_list A named list of data frames, where each name becomes a sheet tab.
#' @param file_name A string specifying the output file path/name. Defaults to \code{"workbook export.xlsx"}.
#' @param overwrite Logical. Should an existing file be overwritten? Defaults to \code{TRUE}.
#'
#' @return Invisibly returns the file path. Called for its side effect of writing a file.
#' @export
#'
#' @examples
#' sheet <- list(
#'   "IRIS data" = iris,
#'   "cars data" = cars
#' )
#' exportworkbook(sheet)
#' exportworkbook(sheet, file_name = "my_results.xlsx")
exportworkbook <- function(sheet_list,
                           file_name = "workbook export.xlsx",
                           overwrite = TRUE) {

  # --- Input validation ---
  if (!is.list(sheet_list) || length(sheet_list) == 0) {
    stop("`sheet_list` must be a non-empty named list.")
  }

  if (is.null(names(sheet_list)) || any(names(sheet_list) == "")) {
    stop("All elements of `sheet_list` must be named.")
  }

  if (!all(vapply(sheet_list, is.data.frame, logical(1)))) {
    stop("All elements of `sheet_list` must be data frames.")
  }

  if (!grepl("\\.xlsx$", file_name, ignore.case = TRUE)) {
    warning("`file_name` does not end in '.xlsx'. Adding extension.")
    file_name <- paste0(file_name, ".xlsx")
  }

  # --- Build workbook ---
  wb <- openxlsx::createWorkbook()

  for (i in seq_along(sheet_list)) {
    sheet_name <- names(sheet_list)[i]
    dat        <- sheet_list[[i]]

    openxlsx::addWorksheet(wb, sheetName = sheet_name)
    openxlsx::writeData(wb, sheet = sheet_name, x = dat)
    openxlsx::setColWidths(
      wb,
      sheet  = sheet_name,
      cols   = seq_len(ncol(dat)),
      widths = "auto"
    )
  }

  openxlsx::saveWorkbook(wb, file = file_name, overwrite = overwrite)

  message("Workbook saved to: ", normalizePath(file_name, mustWork = FALSE))
  invisible(file_name)
}
