
#' Read Google Sheets with Interactive Authentication Recovery
#'
#' @description
#' Reads data from public or private Google Sheets using
#' the googlesheets4 package.
#'
#' The function supports automatic worksheet discovery,
#' case-insensitive worksheet matching, whitespace handling,
#' interactive OAuth authentication, and authentication recovery.
#'
#' When an authentication or permission-related error occurs,
#' the function can interactively request new Google OAuth
#' credentials and retry the original operation.
#'
#' @param url Character. A Google Sheets URL or spreadsheet ID.
#'
#' @param sheet Character or integer. Worksheet name or
#'   one-based worksheet position. Default is 1.
#'   Leading and trailing whitespace and differences in
#'   letter case are handled automatically when an exact
#'   worksheet name match is not found.
#'
#' @param auth Character. Authentication mode.
#'   One of \code{"auto"}, \code{"public"}, or
#'   \code{"private"}. Default is \code{"auto"}.
#'
#'   \describe{
#'     \item{auto}{
#'       Attempts unauthenticated access first.
#'       If an authentication or permission error occurs,
#'       interactive OAuth authentication is offered.
#'     }
#'     \item{public}{
#'       Uses unauthenticated access only.
#'       No interactive authentication is performed.
#'     }
#'     \item{private}{
#'       Uses Google OAuth authentication.
#'       Authentication recovery is offered if necessary.
#'     }
#'   }
#'
#' @param email Character or NULL. Google account email
#'   address used for initial private authentication.
#'   Default is \code{NULL}.
#'
#' @param reauth Logical. Whether to offer interactive
#'   reauthentication when an authentication error occurs.
#'   Default is \code{TRUE}.
#'
#' @param max_retry Integer. Maximum number of interactive
#'   authentication recovery attempts. Default is 2.
#'
#' @param info Logical. If \code{TRUE}, returns worksheet
#'   information instead of reading worksheet data.
#'   Default is \code{FALSE}.
#'
#' @param as_df Logical. If \code{TRUE}, converts the
#'   imported tibble into a base R data.frame.
#'   Default is \code{FALSE}.
#'
#' @param verbose Logical. If \code{TRUE}, displays
#'   authentication status, worksheet information, and
#'   dimensions of the imported data. Default is \code{TRUE}.
#'
#' @param ... Additional arguments passed to
#'   \code{googlesheets4::read_sheet()}, including
#'   \code{range}, \code{col_types}, \code{col_names},
#'   \code{na}, \code{skip}, and \code{n_max}.
#'
#' @details
#' This function provides a convenient interface for
#' importing Google Sheets into R.
#'
#' The function performs the following operations:
#'
#' \enumerate{
#'   \item Validates input arguments.
#'   \item Configures the requested authentication mode.
#'   \item Retrieves worksheet metadata.
#'   \item Identifies the requested worksheet.
#'   \item Imports worksheet data.
#'   \item Detects authentication or permission errors.
#'   \item Offers interactive OAuth authentication recovery.
#'   \item Retries the original operation after authentication.
#'   \item Returns the imported data and displays its dimensions.
#' }
#'
#' Worksheet names are matched exactly before normalized
#' matching is attempted. Normalized matching removes
#' leading and trailing whitespace and ignores letter case.
#'
#' If multiple worksheets match the normalized name,
#' the function stops to prevent accidental data selection.
#'
#' Authentication recovery detects common authentication
#' and permission-related errors, including:
#'
#' \itemize{
#'   \item HTTP 401 UNAUTHENTICATED.
#'   \item HTTP 403 PERMISSION_DENIED.
#'   \item Invalid or expired OAuth credentials.
#'   \item OAuth invalid_grant errors.
#'   \item OAuth token refresh failures.
#'   \item Insufficient authentication scopes.
#' }
#'
#' When authentication recovery is accepted, the function
#' calls \code{googlesheets4::gs4_auth()} with
#' \code{email = NA} to request fresh OAuth credentials.
#'
#' Only read-only Google Sheets permissions are requested.
#'
#' Authentication recovery is available only in interactive
#' R sessions. In non-interactive sessions, credentials
#' must be configured before private data access.
#'
#' Reauthentication does not guarantee access when the
#' selected Google account lacks spreadsheet permissions.
#'
#' @return
#' A tibble containing the imported worksheet data.
#'
#' If \code{as_df = TRUE}, returns a base R data.frame.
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
#' The googlesheets4 package must be installed.
#'
#' Authentication functions modify the authentication state
#' of googlesheets4 in the current R session.
#'
#' The authentication recovery process requires a browser
#' and an interactive R session.
#'
#' HTTP 403 errors may also indicate missing spreadsheet
#' permissions, API restrictions, or quota limitations.
#' Reauthentication may not resolve these errors.
#'
#' @seealso
#' \code{googlesheets4::read_sheet()},
#' \code{googlesheets4::sheet_names()},
#' \code{googlesheets4::sheet_properties()},
#' \code{googlesheets4::gs4_auth()},
#' \code{googlesheets4::gs4_deauth()}
#'
#' @references
#' googlesheets4 Documentation:
#' \url{https://googlesheets4.tidyverse.org/}
#'
#' Google OAuth Authentication:
#' \url{https://googlesheets4.tidyverse.org/reference/gs4_auth.html}
#'
#' gargle Authentication:
#' \url{https://gargle.r-lib.org/}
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
#' # Example 1: Automatic authentication mode
#' dat <- read_google_sheet(url)
#' head(dat)
#' dim(dat)
#'
#' # Example 2: Display available worksheets
#' read_google_sheet(url, info = TRUE)
#'
#' # Example 3: Read by worksheet name
#' dat <- read_google_sheet(url, sheet = "Sheet1")
#'
#' # Example 4: Read by worksheet position
#' dat <- read_google_sheet(url, sheet = 1)
#'
#' # Example 5: Case-insensitive worksheet matching
#' dat <- read_google_sheet(url, sheet = "sheet1")
#'
#' # Example 6: Ignore leading and trailing whitespace
#' dat <- read_google_sheet(url, sheet = " Sheet1 ")
#'
#' # Example 7: Read a worksheet with a Korean name
#' items <- read_google_sheet(url, sheet = "측정도구")
#'
#' # Example 8: Read the third worksheet
#' dat2 <- read_google_sheet(url, sheet = "시트2")
#'
#' # Example 9: Public access only
#' dat <- read_google_sheet(
#'   url,
#'   sheet = "Sheet1",
#'   auth = "public"
#' )
#'
#' # Example 10: Google OAuth authentication
#' dat <- read_google_sheet(
#'   url,
#'   sheet = "Sheet1",
#'   auth = "private"
#' )
#'
#' # Example 11: Specify a Google account
#' dat <- read_google_sheet(
#'   url,
#'   auth = "private",
#'   email = "your_email@gmail.com"
#' )
#'
#' # Example 12: Enable authentication recovery
#' dat <- read_google_sheet(
#'   url,
#'   auth = "auto",
#'   reauth = TRUE,
#'   max_retry = 2
#' )
#'
#' # Example 13: Disable interactive recovery
#' dat <- read_google_sheet(
#'   url,
#'   reauth = FALSE
#' )
#'
#' # Example 14: Return a base R data.frame
#' dat <- read_google_sheet(
#'   url,
#'   as_df = TRUE
#' )
#'
#' # Example 15: Read a specific cell range
#' dat <- read_google_sheet(
#'   url,
#'   sheet = "Sheet1",
#'   range = "A1:Y100"
#' )
#'
#' # Example 16: Read only the first 10 observations
#' dat <- read_google_sheet(
#'   url,
#'   n_max = 10
#' )
#'
#' # Example 17: Handle missing values
#' dat <- read_google_sheet(
#'   url,
#'   na = c("", "NA", "NaN", "NULL")
#' )
#'
#' # Example 18: Import all columns as character
#' dat <- read_google_sheet(
#'   url,
#'   col_types = "c"
#' )
#'
#' # Example 19: Suppress the import summary
#' dat <- read_google_sheet(
#'   url,
#'   verbose = FALSE
#' )
#'
#' # Example 20: Use only the spreadsheet ID
#' id <- "1_qEcOGsEInPNF0RR_50RqvhZ2jd07ba4THnJKFMjKQw"
#' dat <- read_google_sheet(id, sheet = 1)
#'
#' # Example 21: Inspect imported data
#' dat <- read_google_sheet(url, sheet = "Sheet1")
#'
#' str(dat)
#' dim(dat)
#' names(dat)
#' summary(dat)
#'
#' # Missing value counts
#' colSums(is.na(dat))
#'
#' # Missing value percentages
#' round(colMeans(is.na(dat)) * 100, 2)

#' #인증 없이 공개 데이터만 불러오기
# dat <- read_google_sheet(
#   url,
#   sheet = "Sheet1",
#   auth = "public"
# )
#'
#' }
#'
#' @export
read_google_sheet <- function(
    url,
    sheet = 1,
    auth = c("auto", "public", "private"),
    email = NULL,
    reauth = TRUE,
    max_retry = 2L,
    info = FALSE,
    as_df = FALSE,
    verbose = TRUE,
    ...
) {

  # =====================================
  # 1. Validate package and arguments
  # =====================================

  if (!requireNamespace(
    "googlesheets4",
    quietly = TRUE
  )) {
    stop(
      "Package 'googlesheets4' is required.\n",
      "install.packages('googlesheets4')",
      call. = FALSE
    )
  }

  auth <- match.arg(auth)

  if (!is.character(url) ||
      length(url) != 1L ||
      is.na(url) ||
      !nzchar(trimws(url))) {
    stop(
      "url must be a valid Google Sheets URL or ID.",
      call. = FALSE
    )
  }

  url <- trimws(url)

  flags <- list(
    reauth = reauth,
    info = info,
    as_df = as_df,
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

  if (!is.numeric(max_retry) ||
      length(max_retry) != 1L ||
      !is.finite(max_retry) ||
      max_retry < 0 ||
      max_retry != floor(max_retry)) {

    stop(
      "max_retry must be a non-negative integer.",
      call. = FALSE
    )
  }

  if (!is.null(email) &&
      (!is.character(email) ||
       length(email) != 1L ||
       is.na(email) ||
       !nzchar(trimws(email)))) {

    stop(
      "email must be NULL or a valid email string.",
      call. = FALSE
    )
  }

  # =====================================
  # 2. Internal message function
  # =====================================

  show_message <- function(...) {

    if (verbose) {
      message(...)
    }
  }

  # =====================================
  # 3. Detect authentication errors
  # =====================================

  is_auth_error <- function(e) {

    # Collect messages from nested conditions
    messages <- character()
    current <- e

    while (inherits(current, "condition")) {

      messages <- c(
        messages,
        conditionMessage(current)
      )

      current <- current$parent
    }

    msg <- paste(messages, collapse = "\n")

    # Check structured HTTP status classes
    if (inherits(e, c("http_401", "http_403"))) {
      return(TRUE)
    }

    # Detect common authentication messages
    patterns <- c(
      "\\b401\\b",
      "\\b403\\b",
      "UNAUTHENTICATED",
      "PERMISSION_DENIED",
      "invalid_grant",
      "invalid credentials",
      "invalid authentication credentials",
      "invalid_token",
      "expired.*token",
      "token.*expired",
      "unable to refresh token",
      "failed to refresh",
      "insufficient authentication scopes",
      "authentication required",
      "not authenticated",
      "login required",
      "does not have permission",
      "access denied"
    )

    any(
      vapply(
        patterns,
        function(p) {
          grepl(
            p,
            msg,
            ignore.case = TRUE,
            perl = TRUE
          )
        },
        logical(1)
      )
    )
  }

  # =====================================
  # 4. Interactive OAuth recovery
  # =====================================

  recover_auth <- function(e, attempt) {

    # Public mode never requests authentication
    if (auth == "public") {
      return(FALSE)
    }

    # Check recovery options
    if (!reauth ||
        attempt > max_retry ||
        !interactive()) {

      return(FALSE)
    }

    cat("\n")
    cat("========================================\n")
    cat(" Google Authentication Error\n")
    cat("========================================\n")

    cat(conditionMessage(e), "\n\n")

    cat(
      "Authentication recovery attempt: ",
      attempt, " / ", max_retry, "\n",
      sep = ""
    )

    cat("\n")
    cat("1. Start new Google OAuth authentication\n")
    cat("2. Cancel and stop\n")
    cat("\n")

    choice <- utils::menu(
      choices = c(
        "Start new Google authentication",
        "Cancel"
      ),
      title = "Select authentication recovery option"
    )

    if (choice != 1L) {
      return(FALSE)
    }

    # Request fresh credentials
    show_message(
      "Starting new Google OAuth authentication..."
    )

    # Reset the active authentication state
    googlesheets4::gs4_deauth()

    # Ignore cached credentials and request a new token
    googlesheets4::gs4_auth(
      email = NA,
      scopes = "spreadsheets.readonly"
    )

    show_message(
      "Google authentication completed."
    )

    return(TRUE)
  }

  # =====================================
  # 5. Initial authentication mode
  # =====================================

  initialize_auth <- function() {

    if (auth %in% c("auto", "public")) {

      googlesheets4::gs4_deauth()

      show_message(
        "Authentication mode: public access"
      )

    } else {

      show_message(
        "Authentication mode: Google OAuth"
      )

      googlesheets4::gs4_auth(
        email = email,
        scopes = "spreadsheets.readonly"
      )
    }

    invisible(TRUE)
  }

  # =====================================
  # 6. Retrieve worksheet metadata
  # =====================================

  get_sheet_info <- function() {

    props <- googlesheets4::sheet_properties(url)

    data.frame(
      index = seq_len(nrow(props)),
      sheet = as.character(props$name),
      gid = as.character(props$id),
      stringsAsFactors = FALSE
    )
  }

  # =====================================
  # 7. Identify target worksheet
  # =====================================

  find_sheet <- function(sheets, sheet) {

    if (is.character(sheet) &&
        length(sheet) == 1L &&
        !is.na(sheet)) {

      # Exact matching
      idx <- which(
        sheets$sheet == sheet
      )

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

      idx <- which(
        sheets$index == sheet
      )

    } else {

      stop(
        "sheet must be a worksheet name ",
        "or a positive integer position.",
        call. = FALSE
      )
    }

    # Worksheet not found
    if (length(idx) == 0L) {

      print(sheets, row.names = FALSE)

      stop(
        "Worksheet not found: ", sheet,
        call. = FALSE
      )
    }

    # Multiple normalized matches
    if (length(idx) > 1L) {

      print(
        sheets[idx, , drop = FALSE],
        row.names = FALSE
      )

      stop(
        "Multiple worksheets matched.\n",
        "Specify an exact name or worksheet position.",
        call. = FALSE
      )
    }

    sheets[idx, , drop = FALSE]
  }

  # =====================================
  # 8. Main data import operation
  # =====================================

  import_data <- function() {

    sheets <- get_sheet_info()

    # Return worksheet information only
    if (info) {
      return(sheets)
    }

    # Identify target worksheet
    selected <- find_sheet(
      sheets,
      sheet
    )

    sheet_name <- selected$sheet[[1L]]
    sheet_gid <- selected$gid[[1L]]

    show_message(
      "Selected worksheet: ",
      sheet_name
    )

    # Import worksheet data
    dat <- googlesheets4::read_sheet(
      ss = url,
      sheet = sheet_name,
      ...
    )

    # Optional conversion to data.frame
    if (as_df) {
      dat <- as.data.frame(dat)
    }

    # Display import summary
    if (verbose) {

      cat("\n")
      cat("========================================\n")
      cat(" Google Sheets Import Completed\n")
      cat("========================================\n")

      cat(
        "Sheet Name : ",
        sheet_name, "\n",
        sep = ""
      )

      cat(
        "Sheet GID  : ",
        sheet_gid, "\n",
        sep = ""
      )

      cat(
        "Rows       : ",
        nrow(dat), "\n",
        sep = ""
      )

      cat(
        "Columns    : ",
        ncol(dat), "\n",
        sep = ""
      )

      cat(
        "Dimensions : ",
        nrow(dat), " x ", ncol(dat),
        "\n",
        sep = ""
      )

      cat(
        "Data Class : ",
        paste(class(dat), collapse = ", "),
        "\n",
        sep = ""
      )

      cat("========================================\n")
    }

    return(dat)
  }

  # =====================================
  # 9. Initialize authentication and
  #    execute import with retry handling
  # =====================================

  attempt <- 0L
  initialized <- FALSE
  pending_error <- NULL

  repeat {

    if (is.null(pending_error)) {

      result <- tryCatch({

        # Initialize authentication only once
        if (!initialized) {

          initialize_auth()
          initialized <- TRUE
        }

        # Execute data import
        import_data()

      }, error = function(e) {
        e
      })

    } else {

      # Handle errors from authentication recovery
      result <- pending_error
      pending_error <- NULL
    }

    # Successful result
    if (!inherits(result, "error")) {
      return(result)
    }

    # Stop immediately for non-authentication errors
    if (!is_auth_error(result)) {
      stop(result)
    }

    # Authentication recovery counter
    attempt <- attempt + 1L

    # Try interactive authentication recovery
    recovered <- tryCatch(

      recover_auth(
        e = result,
        attempt = attempt
      ),

      error = function(e) {
        e
      }
    )

    # Handle authentication recovery errors
    if (inherits(recovered, "error")) {

      if (attempt >= max_retry ||
          !is_auth_error(recovered)) {

        stop(
          "Google authentication recovery failed.\n",
          conditionMessage(recovered),
          call. = FALSE
        )
      }

      pending_error <- recovered
      next
    }

    # Recovery declined or unavailable
    if (!isTRUE(recovered)) {

      stop(
        "Unable to access Google Sheets.\n",
        "Check Google account permissions, ",
        "sharing settings, and authentication.\n",
        conditionMessage(result),
        call. = FALSE
      )
    }

    # Preserve newly authenticated credentials
    initialized <- TRUE

    show_message(
      "Retrying Google Sheets import..."
    )
  }
}
