
#' Replace Multiple Values in a Data Frame
#'
#' @description
#' Replaces multiple values in a data frame according to user-defined
#' replacement rules. This function is useful for data preprocessing,
#' survey response recoding, category consolidation, text standardization,
#' and formatting statistical analysis results.
#'
#' @param data A data.frame or tibble containing values to be replaced.
#' @param changes A vector of alternating original and replacement values,
#'   such as c("old1", "new1", "old2", "new2").
#'   A named vector, such as c(old1 = "new1", old2 = "new2"),
#'   is also supported.
#' @param cols Character vector specifying the columns to be modified.
#'   If NULL, all eligible columns are processed.
#' @param exact Logical. If TRUE, only completely matching values
#'   are replaced. Default is FALSE.
#' @param fixed Logical. If TRUE, patterns are treated as literal
#'   strings rather than regular expressions. Default is FALSE.
#' @param ignore.case Logical. If TRUE, case differences are ignored.
#'   Default is FALSE.
#' @param include_factor Logical. If TRUE, factor columns are also
#'   processed and returned as character vectors when modified.
#'   Default is FALSE.
#' @param check Logical. If TRUE, returns a list containing the
#'   modified data and a summary of replacement counts.
#'   Default is FALSE.
#'
#' @details
#' Replacement rules are applied sequentially in the specified order.
#' Therefore, a value replaced by an earlier rule may be replaced again
#' by a subsequent rule.
#'
#' By default, only character columns are processed.
#' Numeric, logical, and date columns remain unchanged.
#'
#' Missing values can be replaced by specifying NA as the original value.
#' Existing values can also be converted to NA.
#'
#' When exact = TRUE, fixed is ignored because complete string
#' matching is used.
#'
#' @return
#' If check = FALSE, a modified data frame or tibble is returned.
#' If check = TRUE, a list containing:
#' \itemize{
#'   \item data: The modified data.
#'   \item summary: A data frame containing replacement rules,
#'     column names, and the number of changed cells.
#' }
#'
#' @seealso
#' \code{\link{replace_dataframe}},
#' \code{\link[base]{gsub}},
#' \code{\link[base]{match}}
#'
#' @export
#'
#' @examples
#' # Example 1: Create sample survey data
#' dat <- data.frame(
#'   gender = c("Male", "Female", "Male", "Female"),
#'   group = c("A", "B", "A", "B"),
#'   score = c(80, 90, 75, 85),
#'   stringsAsFactors = FALSE
#' )
#'
#' # Example 2: Replace multiple values
#' replace_in_dataframe(
#'   dat,
#'   changes = c("Male", "M", "Female", "F")
#' )
#'
#' # Example 3: Replace values using a named vector
#' replace_in_dataframe(
#'   dat,
#'   changes = c(Male = "M", Female = "F"),
#'   exact = TRUE
#' )
#'
#' # Example 4: Replace values in selected columns
#' replace_in_dataframe(
#'   dat,
#'   changes = c("A", "Experimental", "B", "Control"),
#'   cols = "group",
#'   exact = TRUE
#' )
#'
#' # Example 5: Replace values in multiple columns
#' replace_in_dataframe(
#'   dat,
#'   changes = c("Male", "M", "A", "Experimental"),
#'   cols = c("gender", "group"),
#'   exact = TRUE
#' )
#'
#' # Example 6: Ignore case differences
#' dat2 <- data.frame(
#'   gender = c("male", "Male", "MALE", "Female")
#' )
#'
#' replace_in_dataframe(
#'   dat2,
#'   changes = c("male", "M"),
#'   exact = TRUE,
#'   ignore.case = TRUE
#' )
#'
#' # Example 7: Replace values using regular expressions
#' dat3 <- data.frame(
#'   item = c("Question_01", "Question_02", "Question_03")
#' )
#'
#' replace_in_dataframe(
#'   dat3,
#'   changes = c("^Question_", "Q")
#' )
#'
#' # Example 8: Replace literal special characters
#' dat4 <- data.frame(
#'   value = c("A.B", "A+B", "A-B")
#' )
#'
#' replace_in_dataframe(
#'   dat4,
#'   changes = c(".", "_", "+", "_"),
#'   fixed = TRUE
#' )
#'
#' # Example 9: Replace missing values
#' dat5 <- data.frame(
#'   response = c("Yes", "No", NA, "Unknown")
#' )
#'
#' replace_in_dataframe(
#'   dat5,
#'   changes = c(NA, "Missing"),
#'   exact = TRUE
#' )
#'
#' # Example 10: Convert specific values to NA
#' replace_in_dataframe(
#'   dat5,
#'   changes = c("Unknown", NA),
#'   exact = TRUE
#' )
#'
#' # Example 11: Process factor variables
#' dat6 <- iris
#'
#' head(replace_in_dataframe(
#'   dat6,
#'   changes = c("setosa", "Group1",
#'               "versicolor", "Group2",
#'               "virginica", "Group3"),
#'   cols = "Species",
#'   exact = TRUE,
#'   include_factor = TRUE
#' ))
#'
#' # Example 12: Check replacement results
#' res <- replace_in_dataframe(
#'   dat,
#'   changes = c("Male", "M", "Female", "F"),
#'   exact = TRUE,
#'   check = TRUE
#' )
#'
#' res$data
#' res$summary
#'
#' # Example 13: Empty replacement rules
#' replace_in_dataframe(dat, changes = character(0))
#'
#' # Example 14: Sequential replacement
#' dat7 <- data.frame(x = c("A", "B", "C"))
#'
#' replace_in_dataframe(
#'   dat7,
#'   changes = c("A", "B", "B", "C"),
#'   exact = TRUE
#' )
#'
#' # Example 15: Invalid replacement rules
#' try(replace_in_dataframe(dat, c("A", "B", "C")))
#'
replace_in_dataframe <- function(
    data,
    changes,
    cols = NULL,
    exact = FALSE,
    fixed = FALSE,
    ignore.case = FALSE,
    include_factor = FALSE,
    check = FALSE) {

  # ------------------------------------------
  # 1. Validate input data
  # ------------------------------------------

  if (!is.data.frame(data)) {
    stop("data must be a data.frame or tibble.")
  }

  if (anyDuplicated(names(data))) {
    stop("Column names must be unique.")
  }

  if (!is.atomic(changes) || !is.null(dim(changes))) {
    stop("changes must be an atomic vector.")
  }

  # Validate logical arguments
  logical_args <- list(
    exact = exact,
    fixed = fixed,
    ignore.case = ignore.case,
    include_factor = include_factor,
    check = check
  )

  for (arg in names(logical_args)) {
    value <- logical_args[[arg]]

    if (!is.logical(value) ||
        length(value) != 1L ||
        is.na(value)) {
      stop(arg, " must be TRUE or FALSE.")
    }
  }

  # ------------------------------------------
  # 2. Initialize replacement summary
  # ------------------------------------------

  change_summary <- data.frame(
    rule = integer(0),
    variable = character(0),
    original = character(0),
    replacement = character(0),
    n_changed = integer(0),
    stringsAsFactors = FALSE
  )

  # Return original data when no rules are supplied
  if (length(changes) == 0L) {
    if (check) {
      return(list(
        data = data,
        summary = change_summary
      ))
    }

    return(data)
  }

  # ------------------------------------------
  # 3. Extract replacement rules
  # ------------------------------------------

  if (!is.null(names(changes))) {

    # Named vector: c(old1 = "new1")
    if (anyNA(names(changes)) ||
        any(!nzchar(names(changes)))) {
      stop("All replacement rule names must be non-empty.")
    }

    patterns <- names(changes)
    replacements <- as.character(unname(changes))

  } else {

    # Alternating vector: c("old1", "new1")
    if (length(changes) %% 2L != 0L) {
      stop(
        "changes must contain pairs of original ",
        "and replacement values."
      )
    }

    idx <- seq.int(
      from = 1L,
      to = length(changes),
      by = 2L
    )

    patterns <- as.character(changes[idx])
    replacements <- as.character(changes[idx + 1L])
  }

  # ------------------------------------------
  # 4. Select columns
  # ------------------------------------------

  if (is.null(cols)) {
    cols <- names(data)
  }

  if (!is.character(cols) || anyNA(cols)) {
    stop("cols must be a character vector of column names.")
  }

  missing_cols <- setdiff(cols, names(data))

  if (length(missing_cols) > 0L) {
    stop(
      "Columns not found: ",
      paste(missing_cols, collapse = ", ")
    )
  }

  cols <- unique(cols)

  # Select character and optionally factor columns
  valid_cols <- vapply(
    data[cols],
    function(x) {
      is.null(dim(x)) &&
        (is.character(x) ||
           (include_factor && is.factor(x)))
    },
    logical(1)
  )

  cols <- cols[valid_cols]

  # ------------------------------------------
  # 5. Apply replacement rules sequentially
  # ------------------------------------------

  for (i in seq_along(patterns)) {

    pattern <- patterns[i]
    imp <- replacements[i]

    for (col in cols) {

      # Store original values
      before <- as.character(data[[col]])
      after <- before

      # Case 1: Replace missing values
      if (is.na(pattern)) {

        idx <- is.na(before)
        after[idx] <- imp

        # Case 2: Complete string matching
      } else if (exact) {

        if (ignore.case) {
          idx <- !is.na(before) &
            tolower(before) == tolower(pattern)
        } else {
          idx <- !is.na(before) &
            before == pattern
        }

        after[idx] <- imp

        # Case 3: Partial or regular expression matching
      } else {

        # Escape literal patterns when case-insensitive
        # fixed matching is requested
        if (fixed && ignore.case) {

          escaped <- paste0(
            "\\Q",
            gsub("\\E", "\\E\\\\E\\Q",
                 pattern, fixed = TRUE),
            "\\E"
          )

          search_pattern <- escaped
          use_fixed <- FALSE
          use_perl <- TRUE

        } else {

          search_pattern <- pattern
          use_fixed <- fixed
          use_perl <- FALSE
        }

        if (is.na(imp)) {

          # Convert matching cells to missing values
          idx <- !is.na(before) & grepl(
            pattern = search_pattern,
            x = before,
            fixed = use_fixed,
            ignore.case = ignore.case,
            perl = use_perl
          )

          after[idx] <- NA_character_

        } else {

          # Replace matching text
          after <- gsub(
            pattern = search_pattern,
            replacement = imp,
            x = before,
            fixed = use_fixed,
            ignore.case = ignore.case,
            perl = use_perl
          )
        }
      }

      # --------------------------------------
      # 6. Count changed cells
      # --------------------------------------

      changed <- xor(
        is.na(before),
        is.na(after)
      ) | (
        !is.na(before) &
          !is.na(after) &
          before != after
      )

      n_changed <- sum(changed, na.rm = TRUE)

      # Update only modified columns
      if (n_changed > 0L) {
        data[[col]] <- after
      }

      # Store replacement history
      if (check) {

        change_summary <- rbind(
          change_summary,
          data.frame(
            rule = i,
            variable = col,
            original = pattern,
            replacement = imp,
            n_changed = n_changed,
            stringsAsFactors = FALSE
          )
        )
      }
    }
  }

  # ------------------------------------------
  # 7. Return results
  # ------------------------------------------

  if (check) {
    return(list(
      data = data,
      summary = change_summary
    ))
  }

  return(data)
}
