
#' md: Generate Styled Data Tables for Reports
#'
#' This function generates styled tables for reports, supporting different formats and options for enhanced visual presentation.
#'
#' @param data A data frame or tibble to be styled and displayed.
#' @param caption A character string for the table caption. Default is "Table 1. Capiton title input".
#' @param digits An integer indicating the number of decimal places. Default is 3.
#' @param font_size A numeric value specifying the font size. Default is 13.
#' @param full_width Logical, whether the table should use full width. Default is FALSE.
#' @param table A character string specifying the table style. Options are "paper", "classic", "dark", "minimal", and "basic". Default is "paper".
#' @param show A character string specifying the type of display. Options are "data", "lm", or "p_add". Default is "data".
#' @param format The output format of the table. Default is "html".
#' @param row.names Logical or character vector for row names. Default is NA.
#' @param col.names A character vector specifying column names. Default is NA.
#' @param align A character vector specifying column alignment. Default is NULL.
#' @param label A character string for table label. Default is NULL.
#' @param format.args A list of additional arguments passed to `format()`. Default is an empty list.
#' @param escape Logical, whether to escape special characters. Default is TRUE.
#' @param table.attr A character string for additional HTML attributes. Default is an empty string.
#' @param booktabs Logical, whether to use LaTeX booktabs style. Default is FALSE.
#' @param longtable Logical, whether to use LaTeX longtable style. Default is FALSE.
#' @param valign A character string specifying vertical alignment. Default is "t".
#' @param position A character string for table position. Default is "center".
#' @param centering Logical, whether to center align the table. Default is TRUE.
#' @param lightable_options A character string for lightable styling options. Default is "basic".
#' @param html_font A character string specifying the font for HTML output. Default is '"Arial Narrow", arial, helvetica, sans-serif'.
#' @param general_title A character string specifying the title for footnotes. Default is "Note: ".
#' @param number A numeric vector specifying footnote numbering. Default is NULL.
#' @param alphabet A character vector specifying footnote alphabet markers. Default is NULL.
#' @param catout Logical, whether to output significance markers (e.g., **, *). Default is FALSE.
#' @param general A character string specifying a general footnote. Default is NULL.
#' @param pass Logical, whether to process the table styling. If TRUE, returns the original data. Default is FALSE.
#'
#' @param preview Logical, whether to display an HTML preview in the RStudio Viewer
#'   (or the system browser when no Viewer is available).
#'   Defaults to TRUE in an interactive session outside knitr, unless
#'   `options(kableExtra_view_html = FALSE)` is set. In RStudio, the help HTTP
#'   server is started before previewing to prevent invalid port-0 URLs.
#'
#' @return A styled table, returned invisibly after opening a preview. With
#'   `preview = FALSE`, returns the styled table visibly for further processing
#'   or knitting. With `pass = TRUE`, returns the original data unchanged.
#' @export
#'
#' @examples
#' \dontrun{
#'   data <- data.frame(A = c(1.234, 2.345, 3.456), B = c(4.567, 5.678, 6.789))
#'   md(data, caption = "Example Table", table = "classic")
#' }
md <- function(data,
               caption = "Table 1. Capiton title input",
               digits = 3,
               font_size = 13,
               full_width = FALSE,
               table = "paper",
               show = "data",
               format = "html",
               row.names = NA,
               col.names = NA,
               align = NULL,
               label = NULL,
               format.args = list(),
               escape = TRUE,
               table.attr = "",
               booktabs = FALSE,
               longtable = FALSE,
               valign = "t",
               position = "center",
               centering = TRUE,
               lightable_options = "basic",
               html_font = '"Arial Narrow", arial, helvetica, sans-serif',
               general_title = "Note: ",
               number = NULL,
               alphabet = NULL,
               catout = FALSE,
               general = NULL,
               pass = FALSE,
               preview = interactive() && !isTRUE(getOption("knitr.in.progress")) &&
                 isTRUE(getOption("kableExtra_view_html", TRUE))) {

  # library(tidyverse)
  # library(kableExtra)
  # library(broom)
  options(knitr.kable.NA = '')

  if (pass) {
    return(data)
  }

  if (catout) {
    cat(" *** : p < .001, ** : p < .01, * : p < .05")
  }

  show <- match.arg(show, c("data", "lm", "p_add"))
  table <- match.arg(table, c("paper", "classic", "dark", "minimal", "basic"))
  if (!is.logical(preview) || length(preview) != 1L || is.na(preview)) {
    stop("preview must be TRUE or FALSE")
  }

  result <- if (show == "lm") {
    data %>%
      broom::tidy() %>%
      dplyr::mutate(sig = ifelse(p.value < 0.001, "***",
                                 ifelse(p.value < 0.01, "**",
                                        ifelse(p.value < 0.05, "*", "")))) %>%
      kableExtra::kbl(digits = digits, caption = caption) %>%
      kableExtra::kable_classic(full_width = full_width,
                                font_size = font_size,
                                lightable_options = lightable_options)
  } else if (show == "p_add") {
    data %>%
      as.data.frame() %>%
      dplyr::mutate(sig = ifelse(p.value < 0.001, "***",
                                 ifelse(p.value < 0.01, "**",
                                        ifelse(p.value < 0.05, "*", "")))) %>%
      kableExtra::kbl(digits = digits, caption = caption) %>%
      kableExtra::kable_classic(full_width = full_width,
                                font_size = font_size,
                                lightable_options = lightable_options)
  } else if (show == "data") {
    styled_table <- data %>%
      as.data.frame() %>%
      kableExtra::kbl(digits = digits, format = format,
                      caption = caption, row.names = row.names,
                      col.names = col.names, align = align, label = label,
                      format.args = format.args, escape = escape,
                      table.attr = table.attr, booktabs = booktabs,
                      longtable = longtable, valign = valign,
                      centering = centering)

    if (!identical(attr(styled_table, "format"), "html") &&
        !identical(attr(styled_table, "format"), "latex")) {
      styled_table
    } else if (table == "paper") {
      styled_table %>%
        kableExtra::kable_paper(full_width = full_width,
                                font_size = font_size,
                                lightable_options = lightable_options) %>%
        kableExtra::footnote(general = general, general_title = general_title,
                             number = number, alphabet = alphabet)
    } else if (table == "classic") {
      styled_table %>%
        kableExtra::kable_classic(full_width = full_width,
                                  font_size = font_size,
                                  lightable_options = lightable_options) %>%
        kableExtra::footnote(general = general, general_title = general_title,
                             number = number, alphabet = alphabet)
    } else if (table == "dark") {
      styled_table %>%
        kableExtra::kable_material_dark(full_width = full_width,
                                        font_size = font_size,
                                        lightable_options = lightable_options) %>%
        kableExtra::footnote(general = general, general_title = general_title,
                             number = number, alphabet = alphabet)
    } else if (table == "minimal") {
      styled_table %>%
        kableExtra::kable_minimal(full_width = full_width,
                                  font_size = font_size,
                                  lightable_options = lightable_options) %>%
        kableExtra::footnote(general = general)
    } else if (table == "basic") {
      styled_table %>%
        kableExtra::kable_styling(full_width = full_width,
                                  font_size = font_size,
                                  html_font = html_font,
                                  position = position) %>%
        kableExtra::footnote(general = general, general_title = general_title,
                             number = number, alphabet = alphabet)
    }
  }

  if (preview && identical(attr(result, "format"), "html")) {
    # Keep dependencies beside the report for the Viewer and offline use.
    html <- htmltools::HTML(as.character(result))
    html <- htmltools::attachDependencies(html, list(
      rmarkdown::html_dependency_jquery(),
      rmarkdown::html_dependency_bootstrap(theme = "cosmo"),
      kableExtra::html_dependency_kePrint(),
      kableExtra::html_dependency_lightable()
    ))
    viewer <- getOption("viewer")
    if (identical(Sys.getenv("RSTUDIO"), "1")) {
      # RStudio maps local HTML files through the help server. After that
      # server is stopped, its port is 0 and both Viewer and browser are blank.
      port <- tools::startDynamicHelp(start = NA)
      if (length(port) != 1L || is.na(port) || port <= 0L) {
        stop("Cannot start the RStudio Viewer HTTP server. Restart the R session.",
             call. = FALSE)
      }
      if (!is.function(viewer) && requireNamespace("rstudioapi", quietly = TRUE) &&
          rstudioapi::isAvailable()) {
        viewer <- rstudioapi::viewer
      }
      if (!is.function(viewer)) {
        stop("RStudio Viewer is unavailable. Restart the R session.", call. = FALSE)
      }
    }
    if (!is.function(viewer)) viewer <- function(path) {
      path <- normalizePath(path, winslash = "/", mustWork = TRUE)
      url <- paste0(if (.Platform$OS.type == "windows") "file:///" else "file://",
                    gsub("%2F", "/", utils::URLencode(path, reserved = TRUE), fixed = TRUE))
      # Preserve drive separators in Windows file URLs.
      url <- sub("^file:///([A-Za-z])%3A", "file:///\\1:", url)
      utils::browseURL(url)
    }
    htmltools::html_print(html, viewer = viewer)
    return(invisible(result))
  }
  result
}
