#' Frequency Analysis Table with Safe Error Handling
#'
#' Generates a frequency distribution table and an optional bar plot
#' from a vector or a selected column in a data frame.
#'
#' Invalid inputs are handled internally using tryCatch().
#' Instead of entering the debugging mode, the function displays
#' an informative English message and returns NULL invisibly.
#'
#' @param data A data frame or an atomic vector.
#' @param ... Column name, either quoted or unquoted.
#'   Only one variable is supported.
#' @param prop Logical; include percentages in graph labels.
#'   Default is FALSE. The result table always includes percentages.
#' @param plot Logical; display the bar plot. Default is FALSE.
#' @param angle Angle of category axis labels. Default is 0.
#' @param size_text Size of bar labels. Default is 4.
#' @param size_axis Size of axis tick labels. Default is 10.
#' @param vjust Vertical justification of bar labels.
#' @param hjust Horizontal justification of bar labels.
#' @param yadd Additional space above the maximum frequency.
#' @param legend.position Legend position.
#'   An empty string hides the legend.
#' @param reorder Logical; reorder categories by frequency.
#' @param wt Character; name of a frequency weight column.
#'   Weights must be finite, non-negative integers.
#' @param na.rm Logical; remove missing and blank values.
#' @param na_treatment Character; replacement label for missing values.
#' @param remove_rows Integer vector specifying rows to exclude
#'   from the frequency table.
#' @param add_row_sum Logical; append a total row.
#' @param xlab Category axis title.
#' @param flip Logical; create a horizontal bar plot.
#' @param size_axis_title Size of axis titles.
#' @param sort_bar Logical; sort bars by frequency.
#' @param type Output type: "res", "data", "all",
#'   "graph_data", "g", "plot", or "graph".
#'
#' @details
#' The function validates the input data, selected variable,
#' frequency weights, missing values, and output options.
#'
#' Missing values and blank strings are either removed or replaced
#' according to the na.rm argument.
#'
#' Weighted frequencies are calculated directly without expanding
#' the original data frame.
#'
#' Percentages are recalculated after excluding selected rows.
#'
#' @return
#' Depending on the type argument, returns a tibble,
#' a ggplot object, or a list containing the result table,
#' graph data, and plot.
#'
#' If an error occurs, an English diagnostic message is displayed
#' and NULL is returned invisibly.
#'
#' @seealso
#' \code{\link[dplyr]{count}},
#' \code{\link[ggplot2]{ggplot}},
#' \code{\link[base]{tryCatch}}
#'
#' @export
#'
#' @examples
#'
#' # Example 1: Character vector
#' x <- c("A", "B", "A", "C", "B", "A")
#' Freq_table(x)
#'
#' # Example 2: Numeric vector
#' Freq_table(mtcars$cyl, prop = TRUE)
#'
#' # Example 3: Quoted column name
#' Freq_table(mtcars, "cyl")
#'
#' # Example 4: Unquoted column name
#' Freq_table(mtcars, cyl)
#'
#' # Example 5: Factor data
#' x <- factor(c("Male", "Female", "Male"))
#' Freq_table(x)
#'
#' # Example 6: Missing values
#' x <- c("A", "B", NA, "", "A")
#' Freq_table(x, na.rm = TRUE)
#'
#' # Example 7: Include missing values
#' Freq_table(x, na.rm = FALSE,
#'            na_treatment = "No response")
#'
#' # Example 8: Add total frequency
#' Freq_table(x, add_row_sum = TRUE)
#'
#' # Example 9: Weighted frequency
#' df <- data.frame(
#'   gender = c("Male", "Female", "Female"),
#'   weight = c(10, 5, 4)
#' )
#' Freq_table(df, "gender", wt = "weight")
#'
#' # Example 10: Return graph
#' Freq_table(mtcars, "cyl", type = "g")
#'
#' # Example 11: Return all results
#' result <- Freq_table(mtcars, "cyl", type = "all")
#' result$result
#' result$graph_data
#' result$g
#'
#' # Example 12: Horizontal bar plot
#' Freq_table(mtcars, "cyl",
#'            flip = TRUE, prop = TRUE, type = "g")
#'
#' # Example 13: Invalid column name
#' Freq_table(mtcars, "unknown_variable")
#'
#' # Example 14: NULL data
#' Freq_table(NULL)
#'
#' # Example 15: Empty vector
#' Freq_table(character(0))
#'
#' # Example 16: All missing values
#' Freq_table(c(NA, NA, NA))
#'
#' # Example 17: Invalid row index
#' Freq_table(mtcars, "cyl", remove_rows = 100)
#'
#' # Example 18: Invalid output type
#' Freq_table(mtcars, "cyl", type = "unknown")

Freq_table <- function(
    data, ...,
    prop = FALSE,
    plot = FALSE,
    angle = 0,
    size_text = 4,
    size_axis = 10,
    vjust = -0.05,
    hjust = 0.5,
    yadd = 100,
    legend.position = "",
    reorder = FALSE,
    wt = NULL,
    na.rm = TRUE,
    na_treatment = "무응답",
    remove_rows = NULL,
    add_row_sum = FALSE,
    xlab = "Category",
    flip = FALSE,
    size_axis_title = 12,
    sort_bar = TRUE,
    type = "res") {

  # ==================================================
  # 1. 전체 함수에 오류 처리 적용
  # ==================================================

  tryCatch({

    # ------------------------------------------------
    # 2. 입력 데이터 존재 여부 확인
    # ------------------------------------------------

    if (missing(data)) {
      stop("No input data was provided.", call. = FALSE)
    }

    if (is.null(data)) {
      stop(
        "The input data is NULL.",
        call. = FALSE
      )
    }

    if (length(data) == 0L) {
      stop(
        "The input data is empty.",
        call. = FALSE
      )
    }

    # ------------------------------------------------
    # 3. 논리형 옵션 검증
    # ------------------------------------------------

    logical_args <- list(
      prop = prop,
      plot = plot,
      reorder = reorder,
      na.rm = na.rm,
      add_row_sum = add_row_sum,
      flip = flip,
      sort_bar = sort_bar
    )

    for (arg in names(logical_args)) {

      value <- logical_args[[arg]]

      if (!is.logical(value) ||
          length(value) != 1L ||
          is.na(value)) {

        stop(
          sprintf(
            "'%s' must be either TRUE or FALSE.",
            arg
          ),
          call. = FALSE
        )
      }
    }

    # ------------------------------------------------
    # 4. 반환 유형 검증
    # ------------------------------------------------

    valid_types <- c(
      "all", "res", "data",
      "graph_data", "g", "plot", "graph"
    )

    if (!is.character(type) ||
        length(type) != 1L ||
        is.na(type) ||
        !type %in% valid_types) {

      stop(
        paste0(
          "Invalid output type. Available types: ",
          paste(valid_types, collapse = ", "),
          "."
        ),
        call. = FALSE
      )
    }

    # ------------------------------------------------
    # 5. 그래프 수치 옵션 검증
    # ------------------------------------------------

    numeric_args <- list(
      angle = angle,
      size_text = size_text,
      size_axis = size_axis,
      vjust = vjust,
      hjust = hjust,
      yadd = yadd,
      size_axis_title = size_axis_title
    )

    for (arg in names(numeric_args)) {

      value <- numeric_args[[arg]]

      if (!is.numeric(value) ||
          length(value) != 1L ||
          !is.finite(value)) {

        stop(
          sprintf(
            "'%s' must be a finite numeric value.",
            arg
          ),
          call. = FALSE
        )
      }
    }

    if (yadd < 0 ||
        size_text <= 0 ||
        size_axis <= 0 ||
        size_axis_title <= 0) {

      stop(
        "Check the graph size and yadd arguments.",
        call. = FALSE
      )
    }

    # ------------------------------------------------
    # 6. 데이터프레임 및 벡터 처리
    # ------------------------------------------------

    # 변수명을 평가하지 않고 추출
    dots <- rlang::enquos(...)

    if (is.data.frame(data)) {

      if (nrow(data) == 0L) {
        stop(
          "The input data frame contains no rows.",
          call. = FALSE
        )
      }

      if (anyDuplicated(names(data))) {
        stop(
          "The input data contains duplicated column names.",
          call. = FALSE
        )
      }

      # 변수 선택 여부 확인
      if (length(dots) == 0L) {

        stop(
          paste0(
            "No column was selected. ",
            "Use Freq_table(data, 'column_name')."
          ),
          call. = FALSE
        )
      }

      # 다중 변수 입력 방지
      if (length(dots) > 1L) {

        stop(
          paste0(
            "Please select only one column. ",
            "This function performs univariate ",
            "frequency analysis."
          ),
          call. = FALSE
        )
      }

      # 문자형 및 비문자형 변수명 지원
      colname_to_use <- rlang::as_name(dots[[1]])

      # 선택한 변수가 존재하는지 확인
      if (!colname_to_use %in% names(data)) {

        stop(
          paste0(
            "The selected column '",
            colname_to_use,
            "' does not exist in the input data. ",
            "Please check the column name."
          ),
          call. = FALSE
        )
      }

      # 분석 대상 변수 추출
      term <- data[[colname_to_use]]

      # ----------------------------------------------
      # 7. 가중치 처리
      # ----------------------------------------------

      if (is.null(wt)) {

        weights <- rep(1L, nrow(data))

      } else {

        if (!is.character(wt) ||
            length(wt) != 1L ||
            is.na(wt) ||
            !wt %in% names(data)) {

          stop(
            "The specified weight column does not exist.",
            call. = FALSE
          )
        }

        weights <- data[[wt]]

        # 빈도 가중치는 0 이상의 정수만 허용
        if (!is.numeric(weights) ||
            !is.null(dim(weights)) ||
            anyNA(weights) ||
            any(!is.finite(weights)) ||
            any(weights < 0) ||
            any(weights != floor(weights))) {

          stop(
            paste0(
              "Invalid frequency weights. ",
              "Weights must be finite, ",
              "non-negative integers without missing values."
            ),
            call. = FALSE
          )
        }
      }

    } else {

      # 벡터 데이터 검증
      if (!is.atomic(data) ||
          !is.null(dim(data))) {

        stop(
          paste0(
            "Invalid input data type. ",
            "Please provide a vector or a data frame."
          ),
          call. = FALSE
        )
      }

      if (length(dots) > 0L) {

        stop(
          "Column names cannot be used with vector input.",
          call. = FALSE
        )
      }

      if (!is.null(wt)) {

        stop(
          "Weighted analysis requires a data frame.",
          call. = FALSE
        )
      }

      term <- data
      weights <- rep(1L, length(term))
    }

    # ------------------------------------------------
    # 8. 분석 변수의 데이터 유형 검증
    # ------------------------------------------------

    if (!is.atomic(term) ||
        !is.null(dim(term))) {

      stop(
        "The selected variable must be an atomic vector.",
        call. = FALSE
      )
    }

    # Factor의 내부 정수 코드 변환 문제 방지
    term <- as.character(term)

    # 분석용 데이터프레임 구성
    data <- tibble::tibble(
      term = term,
      .weight = weights
    )

    # ------------------------------------------------
    # 9. NA 및 빈 문자열 처리
    # ------------------------------------------------

    missing_idx <- is.na(data$term) |
      trimws(data$term) == ""

    if (na.rm) {

      data <- data[!missing_idx, , drop = FALSE]

    } else {

      if (!is.character(na_treatment) ||
          length(na_treatment) != 1L ||
          is.na(na_treatment) ||
          trimws(na_treatment) == "") {

        stop(
          "'na_treatment' must be a valid character label.",
          call. = FALSE
        )
      }

      data$term[missing_idx] <- na_treatment
    }

    # 가중치가 0인 관측값 제외
    data <- data[data$.weight > 0, , drop = FALSE]

    # 결측값 제거 이후 유효 데이터 확인
    if (nrow(data) == 0L) {

      stop(
        paste0(
          "No valid observations remain after ",
          "processing missing values or weights."
        ),
        call. = FALSE
      )
    }

    # ------------------------------------------------
    # 10. 빈도분석표 생성
    # ------------------------------------------------

    res <- dplyr::count(
      data,
      term,
      wt = .weight,
      name = "Freq"
    )

    total_freq <- sum(res$Freq)

    if (!is.finite(total_freq) ||
        total_freq <= 0) {

      stop(
        "The total frequency must be greater than zero.",
        call. = FALSE
      )
    }

    res[["prop(%)"]] <-
      res$Freq / total_freq * 100

    # ------------------------------------------------
    # 11. 선택된 행 제거 및 비율 재계산
    # ------------------------------------------------

    if (!is.null(remove_rows) &&
        length(remove_rows) > 0L) {

      if (!is.numeric(remove_rows) ||
          anyNA(remove_rows) ||
          any(!is.finite(remove_rows)) ||
          any(remove_rows != floor(remove_rows)) ||
          any(remove_rows < 1) ||
          any(remove_rows > nrow(res))) {

        stop(
          paste0(
            "Invalid row indices in 'remove_rows'. ",
            "Please check the frequency table ",
            "and enter valid row numbers."
          ),
          call. = FALSE
        )
      }

      res <- res[
        -unique(remove_rows),
        ,
        drop = FALSE
      ]

      if (nrow(res) == 0L) {

        stop(
          "All categories were removed from the table.",
          call. = FALSE
        )
      }

      total_freq <- sum(res$Freq)

      res[["prop(%)"]] <-
        res$Freq / total_freq * 100
    }

    # ------------------------------------------------
    # 12. 그래프용 데이터 별도 저장
    # ------------------------------------------------

    graph_data <- res

    # ------------------------------------------------
    # 13. 합계 행 추가
    # ------------------------------------------------

    if (add_row_sum) {

      res <- tibble::add_row(
        res,
        term = "합계",
        Freq = sum(res$Freq),
        `prop(%)` = 100
      )
    }

    # ------------------------------------------------
    # 14. 그래프 레이블 생성
    # ------------------------------------------------

    if (prop) {

      graph_data$LABEL <- paste0(
        graph_data$Freq,
        " (",
        round(graph_data[["prop(%)"]], 2),
        " %)"
      )

    } else {

      graph_data$LABEL <- paste0(
        "n=",
        graph_data$Freq
      )

      graph_data[["prop(%)"]] <- NULL
    }

    # ------------------------------------------------
    # 15. 그래프 범주 정렬
    # ------------------------------------------------

    graph_data$x_var_clean <- factor(
      graph_data$term,
      levels = unique(graph_data$term)
    )

    if (sort_bar || reorder) {

      graph_data$x_var_clean <-
        forcats::fct_reorder(
          graph_data$x_var_clean,
          graph_data$Freq
        )
    }

    # ------------------------------------------------
    # 16. 그래프 생성
    # ------------------------------------------------

    # 그래프가 필요한 경우에만 생성
    g <- NULL

    need_graph <- plot ||
      type %in% c("all", "g", "plot", "graph")

    if (need_graph) {

      upper_limit <- max(graph_data$Freq) + yadd

      if (identical(legend.position, "")) {
        legend.position <- "none"
      }

      g <- ggplot2::ggplot(
        graph_data,
        ggplot2::aes(
          x = x_var_clean,
          y = Freq
        )
      ) +

        ggplot2::geom_col(
          ggplot2::aes(fill = x_var_clean)
        ) +

        ggplot2::ylim(
          0,
          upper_limit
        ) +

        ggplot2::theme_bw() +

        ggplot2::labs(
          x = xlab,
          y = "Frequency"
        ) +

        ggplot2::geom_text(
          ggplot2::aes(label = LABEL),
          vjust = if (flip) 0.5 else vjust,
          hjust = if (flip) hjust else 0.5,
          size = size_text
        ) +

        ggplot2::theme(
          axis.text.x = ggplot2::element_text(
            angle = if (flip) 0 else angle,
            size = size_axis,
            face = "bold"
          ),
          axis.text.y = ggplot2::element_text(
            angle = if (flip) angle else 0,
            size = size_axis,
            face = "bold"
          ),
          axis.title = ggplot2::element_text(
            size = size_axis_title
          ),
          legend.position = legend.position
        )

      # 수평 막대그래프
      if (flip) {

        g <- g + ggplot2::coord_flip()
      }

      # 그래프 출력
      if (plot) {

        print(g)
      }
    }

    # ------------------------------------------------
    # 17. 반환 객체 구성
    # ------------------------------------------------

    res <- tibble::as_tibble(res)

    graph_data <- tibble::as_tibble(graph_data)

    all_results <- list(
      result = res,
      graph_data = graph_data,
      g = g
    )

    # ------------------------------------------------
    # 18. 선택한 유형의 결과 반환
    # ------------------------------------------------

    switch(
      type,
      all = all_results,
      res = res,
      data = res,
      graph_data = graph_data,
      g = g,
      plot = g,
      graph = g
    )

  },

  # ==================================================
  # 19. 오류 발생 시 영어 메시지 출력
  # ==================================================

  error = function(e) {

    message(
      "\n[Freq_table: Input or Processing Error]\n",
      "The frequency analysis could not be completed.\n",
      "Please check your input data and try again.\n",
      "Details: ", conditionMessage(e), "\n",
      "Check the data structure, column names, ",
      "missing values, and function arguments.\n"
    )

    # 오류를 다시 발생시키지 않고 정상 종료
    return(invisible(NULL))
  })

}
