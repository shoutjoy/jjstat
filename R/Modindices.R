
#' Modification Indices and Model Syntax for lavaan
#'
#' Extracts modification indices from a fitted lavaan model
#' and optionally prints the original model syntax,
#' additional modification syntax, or their combined syntax.
#'
#' @param x A fitted lavaan model object.
#' @param mi.level Numeric. Modification index threshold.
#'   Only modification indices greater than this value
#'   are selected. Default is 10.
#' @param op1 Character vector specifying lavaan operators.
#'   Default is "~~". Use NULL to include all operators.
#' @param syntax Logical. If TRUE, includes additional
#'   model syntax based on modification indices.
#'   Default is FALSE.
#' @param original Logical. If TRUE, includes the original
#'   model syntax. Default is FALSE.
#'
#' @return
#' If both syntax and original are FALSE, returns a data.frame
#' containing filtered modification indices.
#'
#' Otherwise, prints the selected model syntax using cat()
#' and invisibly returns a character string.
#'
#' @details
#' The function supports four output modes:
#' \itemize{
#'   \item syntax = FALSE, original = FALSE:
#'     Modification indices table.
#'   \item syntax = TRUE, original = FALSE:
#'     Additional model syntax only.
#'   \item syntax = FALSE, original = TRUE:
#'     Original model syntax only.
#'   \item syntax = TRUE, original = TRUE:
#'     Combined original and additional model syntax.
#' }
#'
#' Modification indices approximate the expected decrease
#' in model chi-square when a fixed parameter is freely
#' estimated. Model modifications should be theoretically
#' justified.
#'
#' Automatic syntax generation is intended for single-group,
#' single-level lavaan models.
#'
#' @references
#' Rosseel, Y. (2012). lavaan: An R package for structural
#' equation modeling. Journal of Statistical Software,
#' 48(2), 1-36.
#' \doi{10.18637/jss.v048.i02}
#'
#' @seealso
#' \code{\link[lavaan]{modindices}},
#' \code{\link[lavaan]{parTable}},
#' \code{\link[lavaan]{lavInspect}}
#'
#' @export
#'
#' @examples
#' model <- '
#'   visual  =~ x1 + x2 + x3
#'   textual =~ x4 + x5 + x6
#'   speed   =~ x7 + x8 + x9
#' '
#'
#' fit <- lavaan::cfa(
#'   model,
#'   data = lavaan::HolzingerSwineford1939
#' )
#'
#' # Example 1: Modification indices table
#' Modindices(fit)
#'
#' # Example 2: Additional syntax only
#' Modindices(fit, syntax = TRUE)
#'
#' # Example 3: Original syntax only
#' Modindices(fit, original = TRUE)
#'
#' # Example 4: Combined model syntax
#' Modindices(fit, original = TRUE, syntax = TRUE)
#'
#' # Example 5: Modification indices greater than 20
#' Modindices(fit, mi.level = 20, syntax = TRUE)
#'
#' # Example 6: Cross-loading syntax
#' Modindices(fit, op1 = "=~", syntax = TRUE)
#'
#' # Example 7: Multiple operators
#' Modindices(
#'   fit,
#'   op1 = c("~~", "=~"),
#'   original = TRUE,
#'   syntax = TRUE
#' )
#'
#' # Example 8: Save the combined model syntax
#' model_new <- Modindices(
#'   fit,
#'   original = TRUE,
#'   syntax = TRUE
#' )
#'
Modindices <- function(x,
                       mi.level = 10,
                       op1 = "~~",
                       syntax = FALSE,
                       original = FALSE) {

  # --------------------------------------------------
  # 1. Validate input arguments
  # --------------------------------------------------

  if (!inherits(x, "lavaan")) {
    stop("x must be a fitted lavaan model object.")
  }

  if (!is.numeric(mi.level) ||
      length(mi.level) != 1L ||
      !is.finite(mi.level) ||
      mi.level < 0) {
    stop("mi.level must be a non-negative finite number.")
  }

  if (!is.logical(syntax) ||
      length(syntax) != 1L ||
      is.na(syntax)) {
    stop("syntax must be TRUE or FALSE.")
  }

  if (!is.logical(original) ||
      length(original) != 1L ||
      is.na(original)) {
    stop("original must be TRUE or FALSE.")
  }

  if (!is.null(op1) && !is.character(op1)) {
    stop("op1 must be a character vector or NULL.")
  }

  # --------------------------------------------------
  # 2. Extract modification indices when required
  # --------------------------------------------------

  if (syntax || !original) {

    mi_data <- as.data.frame(lavaan::modindices(x))

    # Filter by modification index threshold
    mi_data <- mi_data[
      !is.na(mi_data$mi) & mi_data$mi > mi.level,
      ,
      drop = FALSE
    ]

    # Filter by lavaan operators
    if (!is.null(op1)) {
      mi_data <- mi_data[
        mi_data$op %in% op1,
        ,
        drop = FALSE
      ]
    }

    # Sort modification indices in descending order
    mi_data <- mi_data[
      order(mi_data$mi, decreasing = TRUE),
      ,
      drop = FALSE
    ]

    rownames(mi_data) <- NULL
  }

  # --------------------------------------------------
  # 3. Return the modification indices table
  # --------------------------------------------------

  if (!syntax && !original) {
    return(mi_data)
  }

  # --------------------------------------------------
  # 4. Check model structure
  # --------------------------------------------------

  if (lavaan::lavInspect(x, "ngroups") > 1L ||
      lavaan::lavInspect(x, "nlevels") > 1L) {
    stop(
      "Automatic syntax generation supports ",
      "single-group and single-level models only."
    )
  }

  # Initialize syntax objects
  original_syntax <- ""
  additional_syntax <- ""

  # --------------------------------------------------
  # 5. Retrieve the original model syntax
  # --------------------------------------------------

  if (original) {

    model_call <- x@call$model

    original_syntax <- NULL

    # Retrieve directly supplied character syntax
    if (is.character(model_call)) {
      original_syntax <- model_call
    }

    # Retrieve syntax stored in a model variable
    if (is.null(original_syntax) &&
        is.symbol(model_call)) {

      original_syntax <- tryCatch(
        get(
          as.character(model_call),
          envir = parent.frame(),
          inherits = TRUE
        ),
        error = function(e) NULL
      )
    }

    # Reconstruct syntax from the parameter table
    # if the original syntax cannot be retrieved
    if (!is.character(original_syntax) ||
        length(original_syntax) == 0L ||
        anyNA(original_syntax)) {

      pt <- lavaan::parTable(x)

      # Select user-specified model parameters
      pt <- pt[pt$user == 1L, , drop = FALSE]

      model_lines <- vapply(
        seq_len(nrow(pt)),
        function(i) {

          p <- pt[i, , drop = FALSE]

          # Preserve constraints and defined parameters
          if (p$op %in% c(":=", "==", "<", ">")) {
            return(paste(p$lhs, p$op, p$rhs))
          }

          # Convert intercept notation
          op <- p$op
          rhs <- p$rhs

          if (op == "~1") {
            op <- "~"
            rhs <- "1"
          }

          # Preserve parameter labels and fixed values
          modifiers <- character(0)

          if (p$free == 0L && !is.na(p$ustart)) {
            modifiers <- c(
              modifiers,
              as.character(p$ustart)
            )
          }

          if (!is.na(p$label) && nzchar(p$label)) {
            modifiers <- c(modifiers, p$label)
          }

          if (length(modifiers) > 0L) {
            rhs <- paste(
              paste(modifiers, collapse = "*"),
              rhs,
              sep = "*"
            )
          }

          paste(p$lhs, op, rhs)
        },
        FUN.VALUE = character(1)
      )

      original_syntax <- paste(
        model_lines,
        collapse = "\n"
      )

      warning(
        "Original syntax was reconstructed from ",
        "the parameter table. Review before refitting."
      )
    }

    original_syntax <- trimws(
      paste(original_syntax, collapse = "\n")
    )
  }

  # --------------------------------------------------
  # 6. Generate additional model syntax
  # --------------------------------------------------

  if (syntax) {

    if (nrow(mi_data) > 0L) {

      additional_lines <- ifelse(
        mi_data$op == "~1",
        paste(mi_data$lhs, "~ 1"),
        paste(
          mi_data$lhs,
          mi_data$op,
          mi_data$rhs
        )
      )

      additional_syntax <- paste(
        unique(additional_lines),
        collapse = "\n"
      )

    } else {

      additional_syntax <-
        "# No modification indices above the threshold."

    }
  }

  # --------------------------------------------------
  # 7. Select the output mode
  # --------------------------------------------------

  if (original && syntax) {

    # Original + additional model syntax
    result <- paste(
      "# Original Model Syntax",
      original_syntax,
      "",
      "# Additional Model Syntax",
      additional_syntax,
      sep = "\n"
    )

  } else if (original) {

    # Original model syntax only
    result <- original_syntax

  } else {

    # Additional model syntax only
    result <- additional_syntax

  }

  # --------------------------------------------------
  # 8. Print copyable model syntax
  # --------------------------------------------------

  cat(result, "\n", sep = "")

  # Return the model syntax invisibly
  invisible(result)
}
