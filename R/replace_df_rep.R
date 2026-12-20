#' Replace Multiple Patterns in a Data Frame or Vector
#'
#' @description
#' Replaces multiple patterns in a data frame or vector using
#' either partial matching or exact matching.
#' Exact matching prevents unintended substring replacements
#' and cascading replacements when variable names overlap.
#'
#' @param data A data frame or an atomic vector.
#' @param ... Alternating pairs of patterns and replacement values,
#'   or a single vector containing pattern-replacement pairs.
#' @param detect Logical; if TRUE, uses replace_in_dataframe()
#'   for partial matching in data frames. If FALSE, uses
#'   replace_df(). Ignored when exact = TRUE.
#' @param chr Logical; if TRUE, converts factor variables
#'   to character variables. Default is TRUE.
#' @param exact Logical; if TRUE, replaces only values that
#'   exactly match the entire pattern. If FALSE, performs
#'   the existing partial matching procedure.
#'   Default is FALSE.
#' @param col Character or numeric vector specifying columns
#'   to be modified. If NULL, all columns are considered.
#'   Applicable only to data frames.
#'
#' @details
#' When exact = TRUE, all patterns are matched simultaneously
#'   against the original values using match().
#'   This prevents cascading replacements.
#'   If a pattern is supplied more than once, the first replacement is used.
#'
#' Exact matching is case-sensitive and whitespace-sensitive.
#' Regular expression metacharacters are treated literally.
#'
#' In exact matching mode, numeric and other non-character
#'   columns in a data frame are preserved.
#'   Missing values are not replaced.
#'
#' If chr = FALSE, factor columns retain their factor class.
#'   Factor levels with identical replacement values are merged.
#'
#' @return
#' A data frame or vector containing the replaced values.
#' Original column names and row order are preserved.
#'
#' @seealso
#' \code{\link[base]{match}},
#' \code{\link[base]{gsub}}
#'
#' @export
#'
#' @examples
#' # Example 1: Partial matching
#' x <- c("gender", "child_gender", "age", "parent_age_birth")
#' replace_df_rep(x, "gender", "성별")
#'
#' # Example 2: Exact matching
#' replace_df_rep(
#'   x, "gender", "부모성별",
#'   "child_gender", "자녀성별",
#'   exact = TRUE
#' )
#'
#' # Example 3: Multiple patterns in a single vector
#' changes <- c(
#'   "gender", "부모 성별(gender)",
#'   "age", "부모 연령(age)",
#'   "child_gender", "자녀성별(child_gender)",
#'   "parent_age_birth", "자녀출생시 부모연령(parent_age_birth)"
#' )
#'
#' replace_df_rep(x, changes, exact = TRUE)
#'
#' # Example 4: Data frame replacement
#' dat <- data.frame(
#'   Term = c("gender", "child_gender", "age"),
#'   Level = c("남성", "여성", "20대"),
#'   Freq = c(61, 430, 10)
#' )
#'
#' replace_df_rep(dat, changes, exact = TRUE)
#'
#' # Example 5: Selected column replacement
#' replace_df_rep(
#'   dat, changes,
#'   exact = TRUE,
#'   col = "Term"
#' )
#'
#' # Example 6: Prevent cascading replacements
#' replace_df_rep(
#'   c("A", "B", "C"),
#'   "A", "B", "B", "C",
#'   exact = TRUE
#' )
#'
#' # Example 7: Preserve missing values
#' replace_df_rep(
#'   c("age", NA, "parent_age_birth"),
#'   "age", "부모연령",
#'   exact = TRUE
#' )
#'
#' # Example 8: Preserve factor class
#' x <- factor(c("남", "여", "남", NA))
#' replace_df_rep(
#'   x, "남", "남성", "여", "여성",
#'   exact = TRUE, chr = FALSE
#' )
#'
#' # Example 9: Recode survey response categories
#' x <- c("외벌이", "싱글맘 외벌이", "맞벌이", "한부모")
#' replace_df_rep(
#'   x, "싱글맘 외벌이", "기타",
#'   "한부모", "기타",
#'   exact = TRUE
#' )
#'
#' # Example 10: Replace literal special characters
#' replace_df_rep(
#'   c("a.b", "axb", "a.b.c"),
#'   "a.b", "변경",
#'   exact = TRUE
#' )
replace_df_rep <- function(
    data,
    ...,
    detect = TRUE,
    chr = TRUE,
    exact = FALSE,
    col = NULL
) {


  # 1. Validate logical arguments

  check_logical <- function(x) {
    is.logical(x) && length(x) == 1L && !is.na(x)
  }

  if (!all(vapply(
    list(detect, chr, exact),
    check_logical,
    logical(1)
  ))) {
    stop("detect, chr and exact must be TRUE or FALSE.")
  }


  # 2. Validate input data

  if (!is.data.frame(data) &&
      !(is.atomic(data) && is.null(dim(data)))) {
    stop("data must be a data frame or an atomic vector.")
  }

  # 원래 열 이름 저장
  original_colnames <- colnames(data)


  # 3. Extract pattern-replacement pairs

  args <- list(...)

  changes <- as.character(
    unlist(args, use.names = FALSE)
  )

  # 변경 조건이 없는 경우 원본 반환
  if (length(changes) == 0L) {
    return(data)
  }

  # 패턴과 변경값이 쌍으로 구성되었는지 확인
  if (length(changes) %% 2L != 0L) {
    stop(
      "Arguments should be in pairs of pattern and replacement."
    )
  }

  # 패턴과 변경값 분리
  patterns <- changes[
    seq.int(1L, length(changes), by = 2L)
  ]

  replacements <- changes[
    seq.int(2L, length(changes), by = 2L)
  ]

  if (anyNA(patterns)) {
    stop("Patterns must not contain NA.")
  }

  # match() uses the first occurrence when patterns are duplicated.


  # 4. Internal function for exact matching

  replace_exact <- function(x) {

    # Factor 자료 처리
    if (is.factor(x)) {

      if (chr) {

        x <- as.character(x)

      } else {

        # Factor 수준을 직접 변경하여
        # factor class 및 순서 유지
        old_levels <- levels(x)

        idx <- match(
          old_levels,
          patterns,
          nomatch = 0L
        )

        hit <- !is.na(old_levels) & idx > 0L

        old_levels[hit] <- replacements[idx[hit]]

        levels(x) <- old_levels

        return(x)
      }
    }

    # 숫자형, 날짜형 등은 변경하지 않음
    if (!is.character(x)) {
      return(x)
    }

    # 원본 문자열을 기준으로 모든 패턴을 한 번에 탐색
    idx <- match(
      x,
      patterns,
      nomatch = 0L
    )

    # 결측값을 제외하고 정확히 일치하는 위치 확인
    hit <- !is.na(x) & idx > 0L

    # 정확히 일치하는 위치만 변경
    x[hit] <- replacements[idx[hit]]

    return(x)
  }


  # 5. Data frame processing

  if (is.data.frame(data)) {

    # 변경 대상 열 선택
    if (is.null(col)) {

      selected_cols <- seq_along(data)

    } else if (is.character(col)) {

      if (anyNA(col) || !all(col %in% names(data))) {
        stop("Some selected columns do not exist in data.")
      }

      selected_cols <- match(col, names(data))

    } else if (is.numeric(col)) {

      if (anyNA(col) ||
          any(!is.finite(col)) ||
          any(col < 1L | col > ncol(data)) ||
          any(col != floor(col))) {
        stop("Invalid column indices.")
      }

      selected_cols <- as.integer(col)

    } else {

      stop("col must be NULL, character or numeric.")
    }

    selected_cols <- unique(selected_cols)

    if (length(selected_cols) == 0L) {
      return(data)
    }

    # 선택한 열만 추출
    target_data <- data[, selected_cols, drop = FALSE]

    # Factor를 Character로 변환
    if (chr) {

      target_data[] <- lapply(
        target_data,
        function(x) {
          if (is.factor(x)) {
            as.character(x)
          } else {
            x
          }
        }
      )
    }


    # 5-1. Exact matching

    if (exact) {

      target_data[] <- lapply(
        target_data,
        replace_exact
      )


      # 5-2. Existing partial matching

    } else {

      if (detect) {

        target_data <- replace_in_dataframe(
          target_data,
          changes
        )

      } else {

        for (i in seq_along(patterns)) {

          target_data <- replace_df(
            target_data,
            pattern = patterns[i],
            imp = replacements[i]
          )
        }
      }
    }

    # 변경된 열을 원본 데이터에 삽입
    data[, selected_cols] <- target_data

    # 원래 열 이름 복원
    colnames(data) <- original_colnames


    # 6. Vector processing

  } else {

    if (!is.null(col)) {
      stop("col can only be used with data frames.")
    }

    if (exact) {

      # 정확히 일치하는 문자열만 변경
      data <- replace_exact(data)

    } else {

      # 기존 부분 일치 방식 유지
      for (i in seq_along(patterns)) {

        data <- gsub(
          pattern = patterns[i],
          replacement = replacements[i],
          x = data
        )
      }
    }
  }


  # 7. Return results

  return(data)
}



