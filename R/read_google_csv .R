
#' Read Public Google Sheets as a CSV Data Frame
#'
#' @description
#' Reads data from a publicly accessible Google Sheets spreadsheet
#' and returns a data.frame using the CSV export interface.
#'
#' The function supports spreadsheet URLs and spreadsheet IDs,
#' automatic worksheet discovery, worksheet names, worksheet
#' positions, and direct worksheet GID specification.
#'
#' When a worksheet name is provided, leading and trailing
#' whitespace and differences in letter case are handled
#' automatically if an exact match is not found.
#'
#' @param url Character. A Google Sheets URL or spreadsheet ID.
#'
#' @param sheet Character or integer. The worksheet name or
#'   its one-based position in the spreadsheet.
#'   The default is 1, indicating the first worksheet.
#'   Ignored when \code{gid} is explicitly specified.
#'
#' @param gid Character or numeric. The unique worksheet ID
#'   (Google Sheets GID). Default is \code{NULL}.
#'   If specified, automatic worksheet discovery is skipped,
#'   unless \code{info = TRUE}.
#'
#' @param info Logical. If \code{TRUE}, returns a data.frame
#'   containing worksheet positions, names, and GIDs instead
#'   of reading worksheet data. Default is \code{FALSE}.
#'
#' @param header Logical. Indicates whether the first row
#'   contains column names. Default is \code{TRUE}.
#'
#' @param fileEncoding Character. Encoding of the CSV file.
#'   Default is \code{"UTF-8"}.
#'
#' @param check.names Logical. If \code{TRUE}, column names
#'   are converted into syntactically valid R names.
#'   Default is \code{FALSE}, preserving original column names.
#'
#' @param verbose Logical. If \code{TRUE}, displays the
#'   worksheet name, GID, and dimensions of the imported data.
#'   Default is \code{TRUE}.
#'
#' @param ... Additional arguments passed to
#'   \code{utils::read.csv()}, such as \code{na.strings},
#'   \code{colClasses}, \code{skip}, and \code{nrows}.
#'
#' @details
#' The function performs the following operations:
#'
#' \enumerate{
#'   \item Extracts the spreadsheet ID from the supplied URL.
#'   \item Retrieves worksheet metadata when necessary.
#'   \item Searches for the specified worksheet.
#'   \item Resolves the worksheet GID.
#'   \item Constructs a CSV export URL.
#'   \item Imports the CSV data into a data.frame.
#'   \item Displays worksheet information and data dimensions.
#' }
#'
#' Worksheet names are first matched exactly. If no exact
#' match is found, the function removes leading and trailing
#' whitespace and performs case-insensitive matching.
#'
#' If multiple worksheets match the normalized name,
#' the function stops and asks the user to specify a worksheet
#' position or GID.
#'
#' Automatic worksheet discovery requires the
#' \pkg{googlesheets4} package. Direct GID-based importing
#' does not require this package.
#'
#' The spreadsheet must be accessible without authentication,
#' such as a spreadsheet shared with anyone who has the link.
#'
#' This function does not support authenticated CSV export
#' from private Google Sheets.
#'
#' CSV export may not preserve all Google Sheets-specific
#' data types, formulas, formatting, or metadata.
#'
#' @return
#' A \code{data.frame} containing imported worksheet data.
#'
#' If \code{info = TRUE}, returns a data.frame containing:
#'
#' \describe{
#'   \item{index}{One-based worksheet position.}
#'   \item{sheet}{Original worksheet name.}
#'   \item{gid}{Unique worksheet identifier.}
#' }
#'
#' @note
#' The function calls \code{googlesheets4::gs4_deauth()}
#' during automatic worksheet discovery. This changes the
#' authentication state of googlesheets4 in the current
#' R session.
#'
#' For private spreadsheets, use
#' \code{googlesheets4::gs4_auth()} and
#' \code{googlesheets4::read_sheet()} instead.
#'
#' @seealso
#' \code{\link[utils]{read.csv}},
#' \code{googlesheets4::sheet_properties()},
#' \code{googlesheets4::read_sheet()},
#' \code{googlesheets4::gs4_deauth()}
#'
#' @references
#' Google Sheets API Documentation:
#' \url{https://developers.google.com/workspace/sheets/api}
#'
#' googlesheets4 Documentation:
#' \url{https://googlesheets4.tidyverse.org/}
#'
#' @examples
#' \dontrun{
#'
#' # Example Google Sheets: TAM_1500_effect_missing
#' url <- paste0(
#'   "https://docs.google.com/spreadsheets/d/",
#'   "1_qEcOGsEInPNF0RR_50RqvhZ2jd07ba4THnJKFMjKQw",
#'   "/edit?usp=sharing"
#' )
#'
#' # Example 1: Read the first worksheet
#' dat <- read_google_csv(url)
#' head(dat)
#' dim(dat)
#'
#' # Example 2: Display available worksheets
#' read_google_csv(url, info = TRUE)
#'
#' # Example 3: Read by worksheet name
#' dat <- read_google_csv(url, sheet = "Sheet1")
#' str(dat)
#'
#' # Example 4: Read by worksheet position
#' dat <- read_google_csv(url, sheet = 1)
#'
#' # Example 5: Read by worksheet GID
#' # googlesheets4 is not required
#' dat <- read_google_csv(url, gid = 749408551)
#'
#' # Example 6: Case-insensitive worksheet matching
#' dat <- read_google_csv(url, sheet = "sheet1")
#'
#' # Example 7: Worksheet names containing whitespace
#' dat <- read_google_csv(url, sheet = " Sheet1 ")
#'
#' # Example 8: Read a worksheet with a Korean name
#' items <- read_google_csv(url, sheet = "측정도구")
#' head(items)
#'
#' # Example 9: Read a worksheet using its GID
#' items <- read_google_csv(url, gid = 1864148231)
#'
#' # Example 10: Read using only the spreadsheet ID
#' id <- "1_qEcOGsEInPNF0RR_50RqvhZ2jd07ba4THnJKFMjKQw"
#' dat <- read_google_csv(id, sheet = "Sheet1")
#'
#' # Example 11: Handle missing values
#' dat <- read_google_csv(
#'   url,
#'   sheet = "Sheet1",
#'   na.strings = c("", "NA", "NaN", "NULL")
#' )
#'
#' # Example 12: Import all columns as character
#' dat <- read_google_csv(
#'   url,
#'   sheet = "Sheet1",
#'   colClasses = "character"
#' )
#'
#' # Example 13: Read only the first 10 observations
#' dat <- read_google_csv(
#'   url,
#'   sheet = "Sheet1",
#'   nrows = 10
#' )
#'
#' # Example 14: Suppress the import summary
#' dat <- read_google_csv(
#'   url,
#'   sheet = "Sheet1",
#'   verbose = FALSE
#' )
#'
#' # Example 15: Preserve original column names
#' dat <- read_google_csv(
#'   url,
#'   sheet = "Sheet1",
#'   check.names = FALSE
#' )
#'
#' # Example 16: Inspect imported data
#' dat <- read_google_csv(url, sheet = "Sheet1")
#'
#' dim(dat)
#' names(dat)
#' str(dat)
#' summary(dat)
#'
#' # Count missing values
#' colSums(is.na(dat))
#'
#' # Missing value percentage
#' round(colMeans(is.na(dat)) * 100, 2)
#'
#' }
#'
#' @export
read_google_csv <- function(
    url,
    sheet = 1,
    gid = NULL,
    info = FALSE,
    header = TRUE,
    fileEncoding = "UTF-8",
    check.names = FALSE,
    verbose = TRUE,
    ...
) {

  # ---------------------------------
  # 1. Validate input arguments
  # ---------------------------------

  if (!is.character(url) ||
      length(url) != 1L ||
      is.na(url) ||
      !nzchar(trimws(url))) {
    stop(
      "url must be a valid Google Sheets URL or ID.",
      call. = FALSE
    )
  }

  flags <- list(
    info = info,
    header = header,
    check.names = check.names,
    verbose = verbose
  )

  for (nm in names(flags)) {
    x <- flags[[nm]]

    if (!is.logical(x) ||
        length(x) != 1L ||
        is.na(x)) {
      stop(
        nm, " must be TRUE or FALSE.",
        call. = FALSE
      )
    }
  }

  url <- trimws(url)

  # ---------------------------------
  # 2. Extract spreadsheet ID
  # ---------------------------------

  if (grepl("/spreadsheets/d/", url, fixed = TRUE)) {

    id <- sub(
      "^.*/spreadsheets/d/([^/?#]+).*$",
      "\\1",
      url
    )

  } else {
    id <- url
  }

  if (!grepl("^[A-Za-z0-9_-]+$", id)) {
    stop(
      "Invalid Google Sheets spreadsheet ID.",
      call. = FALSE
    )
  }

  base_url <- paste0(
    "https://docs.google.com/spreadsheets/d/",
    id
  )

  sheet_name <- NULL

  # ---------------------------------
  # 3. Retrieve worksheet metadata
  # ---------------------------------

  if (is.null(gid) || info) {

    if (!requireNamespace(
      "googlesheets4",
      quietly = TRUE
    )) {

      stop(
        "Package 'googlesheets4' is required.\n",
        "Install it with:\n",
        "install.packages('googlesheets4')",
        call. = FALSE
      )
    }

    # Disable OAuth authentication
    googlesheets4::gs4_deauth()

    props <- tryCatch(

      googlesheets4::sheet_properties(base_url),

      error = function(e) {
        stop(
          "Unable to retrieve worksheet information.\n",
          "Check the spreadsheet URL and sharing settings.\n",
          conditionMessage(e),
          call. = FALSE
        )
      }
    )

    sheets <- data.frame(
      index = seq_len(nrow(props)),
      sheet = as.character(props$name),
      gid = as.character(props$id),
      stringsAsFactors = FALSE
    )

    # Return worksheet information only
    if (info) {
      return(sheets)
    }

    # ---------------------------------
    # 4. Identify target worksheet
    # ---------------------------------

    if (is.character(sheet) &&
        length(sheet) == 1L &&
        !is.na(sheet)) {

      # Exact matching
      idx <- which(sheets$sheet == sheet)

      # Normalized matching
      if (length(idx) == 0L) {

        idx <- which(
          tolower(trimws(sheets$sheet)) ==
            tolower(trimws(sheet))
        )
      }

    } else if (
      is.numeric(sheet) &&
      length(sheet) == 1L &&
      is.finite(sheet) &&
      sheet >= 1 &&
      sheet == floor(sheet)
    ) {

      # Match by worksheet position
      idx <- which(sheets$index == sheet)

    } else {

      stop(
        "sheet must be a worksheet name ",
        "or a positive integer position.",
        call. = FALSE
      )
    }

    # ---------------------------------
    # 5. Validate worksheet matching
    # ---------------------------------

    if (length(idx) == 0L) {

      print(sheets, row.names = FALSE)

      stop(
        "Worksheet not found: ", sheet,
        call. = FALSE
      )
    }

    if (length(idx) > 1L) {

      print(
        sheets[idx, , drop = FALSE],
        row.names = FALSE
      )

      stop(
        "Multiple worksheets matched.\n",
        "Please specify a worksheet position or GID.",
        call. = FALSE
      )
    }

    gid <- sheets$gid[idx]
    sheet_name <- sheets$sheet[idx]
  }

  # ---------------------------------
  # 6. Validate worksheet GID
  # ---------------------------------

  if (length(gid) != 1L || is.na(gid)) {
    stop(
      "gid must contain one valid worksheet ID.",
      call. = FALSE
    )
  }

  gid <- as.character(gid)

  if (!grepl("^[0-9]+$", gid)) {
    stop(
      "gid must be a non-negative integer.",
      call. = FALSE
    )
  }

  # ---------------------------------
  # 7. Construct CSV export URL
  # ---------------------------------

  csv_url <- paste0(
    base_url,
    "/export?format=csv&gid=",
    gid
  )

  # ---------------------------------
  # 8. Import CSV data
  # ---------------------------------

  dat <- tryCatch(

    utils::read.csv(
      file = csv_url,
      header = header,
      fileEncoding = fileEncoding,
      check.names = check.names,
      ...
    ),

    error = function(e) {

      stop(
        "Failed to import Google Sheets data.\n",
        "Check the sharing settings and worksheet GID.\n",
        conditionMessage(e),
        call. = FALSE
      )
    }
  )

  # ---------------------------------
  # 9. Display import summary
  # ---------------------------------

  if (verbose) {

    cat("\n")
    cat("----------------------------------------\n")
    cat("Google Sheets Import Completed\n")
    cat("----------------------------------------\n")

    if (!is.null(sheet_name)) {
      cat("Sheet Name : ", sheet_name, "\n", sep = "")
    }

    cat("Sheet GID  : ", gid, "\n", sep = "")
    cat("Rows       : ", nrow(dat), "\n", sep = "")
    cat("Columns    : ", ncol(dat), "\n", sep = "")

    cat(
      "Dimensions : ",
      nrow(dat), " x ", ncol(dat),
      "\n",
      sep = ""
    )

    cat("----------------------------------------\n")
  }

  # ---------------------------------
  # 10. Return imported data
  # ---------------------------------

  return(dat)
}
