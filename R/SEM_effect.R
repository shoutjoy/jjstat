.sem_effect_parameters <- function(model_sem, ci, level, boot.ci.type) {
  if (!is.numeric(level) || length(level) != 1L || is.na(level) ||
      level <= 0 || level >= 1) {
    stop("level must be a number between 0 and 1.", call. = FALSE)
  }
  args <- list(object = model_sem, standardized = TRUE, ci = ci, level = level)
  # lavaan 0.7 uses snake_case; earlier releases use boot.ci.type.
  ci_arg <- if ("boot_ci_type" %in% names(formals(lavaan::parameterEstimates))) {
    "boot_ci_type"
  } else {
    "boot.ci.type"
  }
  args[[ci_arg]] <- boot.ci.type
  do.call(lavaan::parameterEstimates, args)
}


.sem_effect_ci_columns <- function(data, digits = 3, unite = FALSE,
                                   unite_col = NULL) {
  lower <- data$ci.lower
  upper <- data$ci.upper
  missing_ci <- is.na(lower) | is.na(upper)
  data$CI_95 <- sprintf("[%s, %s]", round(lower, digits), round(upper, digits))
  data$CI_95[missing_ci] <- NA_character_
  # Decide before rounding, and independently of the normal-theory p value.
  data$CI_sig <- rep("", nrow(data))
  data$CI_sig[which(lower > 0 | upper < 0)] <- "*"
  data$CI_sig[missing_ci] <- NA_character_
  if (unite && !is.null(unite_col)) {
    if (!unite_col %in% names(data)) stop("Unknown unite_col: ", unite_col)
    data[[unite_col]] <- sprintf("%s%s", round(data[[unite_col]], digits),
                                 ifelse(is.na(data$CI_sig), "", data$CI_sig))
  }
  data[, !names(data) %in% c("ci.lower", "ci.upper", "sig"), drop = FALSE]
}

# Internal helpers shared by the SEM effect summaries.
.sem_effect_boot_parameters <- function(model_sem, level, boot.ci.type) {
  if (!is.numeric(level) || length(level) != 1L || is.na(level) ||
      level <= 0 || level >= 1) {
    stop("level must be a number between 0 and 1.", call. = FALSE)
  }
  options <- lavaan::lavInspect(model_sem, "options")
  if (!identical(options$se, "bootstrap")) {
    stop('boot=TRUE requires a model fitted with se="bootstrap".', call. = FALSE)
  }
  .sem_effect_parameters(model_sem, TRUE, level, boot.ci.type)
}

.sem_effect_boot_table <- function(pe, digits = 3, unite = FALSE) {
  if (!is.numeric(digits) || length(digits) != 1L || is.na(digits) ||
      !is.finite(digits) || digits < 0 || digits != as.integer(digits)) {
    stop("digits must be a non-negative integer.", call. = FALSE)
  }
  defined <- pe$op == ":="
  arrow <- c("~" = " -> ", "=~" = " <- ", "~~" = " ~~ ")
  sep <- unname(arrow[pe$op])
  sep[is.na(sep)] <- " _ "
  effect <- pe$lhs
  paths <- which(!defined)
  effect[paths] <- paste0(pe$rhs[paths], sep[paths], pe$lhs[paths])
  hypothesis <- if ("label" %in% names(pe)) pe$label else rep("", nrow(pe))
  hypothesis[defined] <- pe$rhs[defined]
  intervals <- .sem_effect_ci_columns(pe, digits)
  b <- round(pe$est, digits)
  if (unite) b <- sprintf("%s%s", b, ifelse(is.na(intervals$CI_sig), "", intervals$CI_sig))
  tibble::tibble(Effect = effect, H = hypothesis, B = b,
                 SE = round(pe$se, digits), Beta = round(pe$std.all, digits),
                 CI_95 = intervals$CI_95, CI_sig = intervals$CI_sig)
}

.sem_effect_boot_defined <- function(model_sem, patterns, level, boot.ci.type,
                                     digits, unite) {
  pe <- .sem_effect_boot_parameters(model_sem, level, boot.ci.type)
  keep <- rep(FALSE, nrow(pe))
  for (pattern in patterns) keep <- keep | grepl(pattern, pe$lhs)
  pe <- pe[pe$op == ":=" & keep, , drop = FALSE]
  .sem_effect_boot_table(pe, digits, unite)
}

.sem_effect_boot_paths <- function(model_sem, effect, effect2, level,
                                   boot.ci.type, digits, unite) {
  pe <- .sem_effect_boot_parameters(model_sem, level, boot.ci.type)
  # Keep the requested operator order, including effect2.
  rows <- unlist(lapply(c(effect, effect2), function(op) which(pe$op == op)),
                 use.names = FALSE)
  .sem_effect_boot_table(pe[rows, , drop = FALSE], digits, unite)
}



#' SEM direct effect result
#'
#' @param model_sem  lavaan object
#' @param effect  select op
#' @param effect2  select op 2nd option
#'
#' @param boot If TRUE, return Effect, H, B, SE, Beta, CI_95 and CI_sig using
#'   bootstrap confidence intervals. Requires a fit with se="bootstrap".
#'   This mode always includes H (labels or defined-effect formulas) and ci,
#'   regardless of label or ci. FALSE uses the regular summary; CI output includes CI_95 and CI_sig.
#' @param level Confidence level for intervals; default 0.95.
#' @param boot.ci.type Bootstrap interval type passed to lavaan; default "perc".
#' @param digits Number of decimal places in confidence interval output; default 3.
#' @param unite In bootstrap mode, append CI_sig to B when TRUE.
#' @return repot
#' @export
#'
#' @examples
#' \dontrun{
#'
#'  #library(lavaan) # only needed once per session
#'
#' models1 <- '
#'   # measurement model
#'     ind60 =~ x1 + x2 + x3
#'     dem60 =~ y1 + y2 + y3 + y4
#'     dem65 =~ y5 + y6 + y7 + y8
#'     # regressions
#'     dem60 ~ ind60
#'     dem65 ~ ind60 + dem60
#'       # residual correlations
#'     y1 ~~ y5
#'     y2 ~~ y4 + y6
#'     y3 ~~ y7
#'     y4 ~~ y8
#'     y6 ~~ y8
#' '
#' models2 ='
#'   # measurement model
#'     ind60 =~ x1 + x2 + x3
#'     dem60 =~ y1 + y2 + y3 + y4
#'     dem65 =~ y5 + y6 + y7 + y8
#'      # regressions
#'     dem60 ~ a1*ind60
#'     dem65 ~ a2*ind60 + a3*dem60
#'  #NEw
#'    ie := a1*a3
#'    te := a2 +a1*a3
#' '
#' fits1 <- sem(models1, data=PoliticalDemocracy)
#' fits2 <- sem(models2, data=PoliticalDemocracy)
#' summary(fits1, standardized=TRUE)
#' summary(fits2, standardized=TRUE)
#'
#' parameterEstimates(fits1, ci=F, stand=T)
#' parameterEstimates(fits2, ci=F, stand=T)
#' DE_effect(fits1)
#' DE_effect(fits1, effect="=~")
#' DE_effect(fits1, effect="=~", effect2="~")
#' DE_effect(fits1, effect="~~")
#' DE_effect(fits1, effect=":=")
#'
#' DE_effect(fits2)
#' DE_effect(fits2, effect="=~")
#' DE_effect(fits2, effect="~~")
#' DE_effect(fits2, effect=":=")
#' DE_effect(fits2, effect=":=", effect2="~")
#'  DE_effect(fits)%>% interpretation_de()
#'  # same method
#'  DE_effect(fits)%>% report_sem_de()
#'
#' }
#'
#'


DE_effect <- function(model_sem, effect = "~", effect2= NULL,
  boot = FALSE, level = 0.95, boot.ci.type = "perc", digits = 3, unite = FALSE) {
  if (boot) return(.sem_effect_boot_paths(
    model_sem, effect, effect2, level, boot.ci.type, digits, unite))

library(dplyr)
library(tidyr)

  res0 = parameterEstimates(model_sem, ci=F, stand=T)
  arrow = ifelse(effect=="~"," -> ",

                 ifelse(effect== "=~"," <- ",
                        ifelse (effect== "~~"," ~~ ",
                                ifelse(effect == ":=", ": ","") ) ))
  arrow2 = ifelse(effect2=="~"," -> ",
                  ifelse(effect2== "=~"," <- ",
                         ifelse (effect2=="~~"," ~~ ",
                                 ifelse(effect == ":=", ": ","") ) ))

  # Check if 'label' column exists
  if ("label" %in% colnames(res0)) {

    if(is.null(effect2)){
      res1 = res0 %>%
        dplyr::filter(op %in% c(effect)) %>%
        tidyr::unite(Path, rhs, lhs, sep = arrow) %>%
        dplyr::select(Path, "H" = label, est, "std" = std.all, se, z, pvalue) %>%
        p_mark_sig("pvalue")

      res = res1

    } else {
      res1 = res0 %>%
        dplyr::filter(op %in% c(effect)) %>%
        tidyr::unite(Path, rhs, lhs, sep = arrow) %>%
        dplyr::select(Path, "H" = label, est, "std" = std.all, se, z, pvalue) %>%
        p_mark_sig("pvalue")

      res2 = res0 %>%
        dplyr::filter(op %in% c(effect2)) %>%
        tidyr::unite(Path, rhs, lhs, sep = arrow2) %>%
        dplyr::select(Path, "H" = label, est, "std" = std.all, se, z, pvalue) %>%
        p_mark_sig("pvalue")

      res = dplyr::bind_rows(res1, res2)
    }

  } else {
    if(is.null(effect2)){
      res1 = res0 %>%
        dplyr::filter(op %in% c(effect)) %>%
        tidyr::unite(Path, rhs, lhs, sep = arrow) %>%
        dplyr::select(Path, est, "std" = std.all, se, z, pvalue) %>%
        p_mark_sig("pvalue")
      res = res1

    } else {
      res1 = res0 %>%
        dplyr::filter(op %in% c(effect)) %>%
        tidyr::unite(Path, rhs, lhs, sep = arrow) %>%
        dplyr::select(Path, est, "std" = std.all, se, z, pvalue) %>%
        p_mark_sig("pvalue") %>%
        dplyr::select(-vars)

      res2 = res0 %>%
        dplyr::filter(op %in% c(effect2)) %>%
        tidyr::unite(Path, rhs, lhs, sep = arrow2) %>%
        dplyr::select(Path, est, "std" = std.all, se, z, pvalue) %>%
        p_mark_sig("pvalue")

      res = dplyr::bind_rows(res1, res2)
    }
  }
  return(res)
}







#' SEM direct or indirect  effect result
#'
#' @param model_sem  lavaan object
#' @param effect  select op
#' @param effect2  select op 2nd option
#' @param ci Include CI_95 and CI_sig, omitting ci.lower, ci.upper and sig.
#' @param lower 8th col select
#' @param upper 9th col select
#' @param unite Unite p + sig in legacy mode; append CI_sig to B in bootstrap mode.
#' @param unite_col select "z"
#'
#' @param boot If TRUE, return Effect, H, B, SE, Beta, CI_95 and CI_sig using
#'   bootstrap confidence intervals. Requires a fit with se="bootstrap".
#'   This mode always includes H (labels or defined-effect formulas) and ci,
#'   regardless of label or ci. FALSE uses the regular summary; CI output includes CI_95 and CI_sig.
#' @param level Confidence level for intervals; default 0.95.
#' @param boot.ci.type Bootstrap interval type passed to lavaan; default "perc".
#' @param digits Number of decimal places in confidence interval output; default 3.
#' @return repot
#' @export
#'
#' @examples
#' \dontrun{
#'
#'  #library(lavaan) # only needed once per session
#'
#' models1 <- '
#'   # measurement model
#'     ind60 =~ x1 + x2 + x3
#'     dem60 =~ y1 + y2 + y3 + y4
#'     dem65 =~ y5 + y6 + y7 + y8
#'     # regressions
#'     dem60 ~ ind60
#'     dem65 ~ ind60 + dem60
#'       # residual correlations
#'     y1 ~~ y5
#'     y2 ~~ y4 + y6
#'     y3 ~~ y7
#'     y4 ~~ y8
#'     y6 ~~ y8
#' '
#' models2 ='
#'   # measurement model
#'     ind60 =~ x1 + x2 + x3
#'     dem60 =~ y1 + y2 + y3 + y4
#'     dem65 =~ y5 + y6 + y7 + y8
#'      # regressions
#'     dem60 ~ a1*ind60
#'     dem65 ~ a2*ind60 + a3*dem60
#'  #NEw
#'    ie := a1*a3
#'    te := a2 +a1*a3
#' '
#' fits1 <- sem(models1, data=PoliticalDemocracy)
#' fits2 <- sem(models2, data=PoliticalDemocracy)
#' summary(fits1, standardized=TRUE)
#' summary(fits2, standardized=TRUE)
#'
#' parameterEstimates(fits1, ci=F, stand=T)
#' parameterEstimates(fits2, ci=F, stand=T)
#' sem_effect(fits1)
#' sem_effect(fits1, effect="=~")
#' sem_effect(fits1, effect="=~", effect2="~")
#' sem_effect(fits1, effect="~~")
#' sem_effect(fits1, effect=":=")
#'
#' sem_effect(fits2)
#' sem_effect(fits2, effect="=~")
#' sem_effect(fits2, effect="~~")
#' sem_effect(fits2, effect=":=")
#' sem_effect(fits2, effect=":=", effect2="~")
#'  sem_effect(fits)%>% interpretation_de()
#'  # same method
#'  sem_effect(fits)%>% report_sem_de()
#'
#' }
#'
#'
sem_effect <- function(model_sem, effect = "~", effect2= NULL, ci=FALSE,
                       lower=8, upper=9, unite= FALSE, unite_col="z",
  boot = FALSE, level = 0.95, boot.ci.type = "perc", digits = 3) {
  if (boot) return(.sem_effect_boot_paths(
    model_sem, effect, effect2, level, boot.ci.type, digits, unite))

  library(dplyr)
  library(tidyr)


  res0 = .sem_effect_parameters(model_sem, TRUE, level, boot.ci.type)
  arrow = ifelse(effect=="~"," -> ",
                 ifelse(effect== "=~"," <- ",
                        ifelse (effect== "~~"," ~~ ",
                                ifelse(effect == ":=", ": ","_") ) ))
  arrow2 = ifelse(effect2=="~"," -> ",
                  ifelse(effect2== "=~"," <- ",
                         ifelse (effect2=="~~"," ~~ ",
                                 ifelse(effect == ":=", ": ","_") ) ))

  if(ci){
    make_ci <- function(op, sep) {
      data <- res0 %>%
        dplyr::filter(.data$op == .env$op) %>%
        tidyr::unite(Path, rhs, lhs, sep = sep) %>%
        dplyr::select(Path, dplyr::any_of("label"), est, "std" = std.all,
                      se, z, pvalue, ci.lower, ci.upper)
      if ("label" %in% names(data)) names(data)[names(data) == "label"] <- "H"
      .sem_effect_ci_columns(data, digits, unite, unite_col)
    }
    res <- make_ci(effect, arrow)
    if (!is.null(effect2)) res <- dplyr::bind_rows(res, make_ci(effect2, arrow2))
  }else{

    # Check if 'label' column exists
    if ("label" %in% colnames(res0)) {

      if(is.null(effect2)){
        res1 = res0 %>%
          dplyr::filter(op == effect) %>%
          tidyr::unite(Path, rhs, lhs, sep = arrow) %>%
          dplyr::select(Path, "H" = label, est, "std" = std.all, se, z, pvalue) %>%
          p_mark_sig("pvalue",unite=unite, unite_col= unite_col)

        res = res1

      }else{
        res1 = res0 %>%
          dplyr::filter(op == effect) %>%
          tidyr::unite(Path, rhs, lhs, sep = arrow) %>%
          dplyr::select(Path, "H" = label, est, "std" = std.all, se, z, pvalue) %>%
          p_mark_sig("pvalue",unite=unite, unite_col= unite_col)

        res2 = res0 %>%
          dplyr::filter(op == effect2) %>%
          # filter(op %in% c(effect2) ) %>%
          tidyr::unite(Path, rhs, lhs, sep = arrow2) %>%
          dplyr::select(Path, "H" = label, est, "std" = std.all, se, z, pvalue) %>%
          p_mark_sig("pvalue",unite=unite, unite_col= unite_col)

        res = bind_rows(res1, res2 )
      }


    } else {
      if(is.null(effect2)){
        res1 = res0 %>%
          dplyr::filter(op == effect) %>%
          tidyr::unite(Path, rhs, lhs, sep = arrow) %>%
          dplyr::select(Path,  est, "std" = std.all, se, z, pvalue) %>%
          p_mark_sig("pvalue",unite=unite, unite_col= unite_col)

        res = res1

      }else{
        res1 = res0 %>%
          dplyr::filter(op == effect) %>%
          tidyr::unite(Path, rhs, lhs, sep = arrow) %>%
          dplyr::select(Path, est, "std" = std.all, se, z, pvalue) %>%
          p_mark_sig("pvalue",unite=unite, unite_col= unite_col)
        res2 = res0 %>%
          dplyr::filter(op == effect2) %>%
          tidyr::unite(Path, rhs, lhs, sep = arrow2) %>%
          dplyr::select(Path,  est, "std" = std.all, se, z, pvalue) %>%
          p_mark_sig("pvalue",unite=unite, unite_col= unite_col)

        res = bind_rows(res1, res2 )
      }
    }

  }  #ci false
  return(res)
}

# sem_effect = function(model_sem, effect = "~", effect2= NULL, ci=FALSE){
#   library(dplyr)
#   library(tidyr)
#
#
#   res0 = lavaan::parameterEstimates(model_sem, ci= TRUE, stand=T)
#   arrow = ifelse(effect=="~"," -> ",
#                  ifelse(effect== "=~"," <- ",
#                         ifelse (effect== "~~"," ~~ ",
#                                 ifelse(effect == ":=", ": ","_") ) ))
#   arrow2 = ifelse(effect2=="~"," -> ",
#                   ifelse(effect2== "=~"," <- ",
#                          ifelse (effect2=="~~"," ~~ ",
#                                  ifelse(effect == ":=", ": ","_") ) ))
#
#   if(ci){
#
#     # Check if 'label' column exists
#     if ("label" %in% colnames(res0)) {
#
#       if(is.null(effect2)){
#         res1 = res0 %>%
#           dplyr::filter(op == effect) %>%
#           tidyr::unite(Path, rhs, lhs, sep = arrow) %>%
#           dplyr::select(Path, "H" = label, est, "std" = std.all, se, z, pvalue,
#                         ci.lower, ci.upper) %>%
#           p_mark_sig("pvalue")
#
#         res = res1
#
#       }else{
#         res1 = res0 %>%
#           dplyr::filter(op == effect) %>%
#           tidyr::unite(Path, rhs, lhs, sep = arrow) %>%
#           dplyr::select(Path, "H" = label, est, "std" = std.all, se, z, pvalue,
#                         ci.lower, ci.upper) %>%
#           p_mark_sig("pvalue")
#
#         res2 = res0 %>%
#           dplyr::filter(op == effect2) %>%
#           # filter(op %in% c(effect2) ) %>%
#           tidyr::unite(Path, rhs, lhs, sep = arrow2) %>%
#           dplyr::select(Path, "H" = label, est, "std" = std.all, se, z, pvalue,
#                         ci.lower, ci.upper) %>%
#           p_mark_sig("pvalue")
#
#         res = bind_rows(res1, res2 )
#       }
#
#
#     } else {
#       if(is.null(effect2)){
#         res1 = res0 %>%
#           dplyr::filter(op == effect) %>%
#           tidyr::unite(Path, rhs, lhs, sep = arrow) %>%
#           dplyr::select(Path,  est, "std" = std.all, se, z, pvalue,
#                         ci.lower, ci.upper) %>%
#           p_mark_sig("pvalue")
#
#         res = res1
#
#       }else{
#         res1 = res0 %>%
#           dplyr::filter(op == effect) %>%
#           tidyr::unite(Path, rhs, lhs, sep = arrow) %>%
#           dplyr::select(Path, est, "std" = std.all, se, z, pvalue,
#                         ci.lower, ci.upper) %>%
#           p_mark_sig("pvalue")
#
#         res2 = res0 %>%
#           dplyr::filter(op == effect2) %>%
#           tidyr::unite(Path, rhs, lhs, sep = arrow2) %>%
#           dplyr::select(Path,  est, "std" = std.all, se, z, pvalue,
#                         ci.lower, ci.upper) %>%
#           p_mark_sig("pvalue")
#
#         res = bind_rows(res1, res2 )
#       }
#     }
#
#
#
#   }else{
#
#   # Check if 'label' column exists
#   if ("label" %in% colnames(res0)) {
#
#     if(is.null(effect2)){
#       res1 = res0 %>%
#         dplyr::filter(op == effect) %>%
#            tidyr::unite(Path, rhs, lhs, sep = arrow) %>%
#         dplyr::select(Path, "H" = label, est, "std" = std.all, se, z, pvalue) %>%
#         p_mark_sig("pvalue")
#
#       res = res1
#
#     }else{
#       res1 = res0 %>%
#         dplyr::filter(op == effect) %>%
#        tidyr::unite(Path, rhs, lhs, sep = arrow) %>%
#         dplyr::select(Path, "H" = label, est, "std" = std.all, se, z, pvalue) %>%
#         p_mark_sig("pvalue")
#
#       res2 = res0 %>%
#         dplyr::filter(op == effect2) %>%
#         # filter(op %in% c(effect2) ) %>%
#         tidyr::unite(Path, rhs, lhs, sep = arrow2) %>%
#         dplyr::select(Path, "H" = label, est, "std" = std.all, se, z, pvalue) %>%
#         p_mark_sig("pvalue")
#
#       res = bind_rows(res1, res2 )
#     }
#
#
#   } else {
#     if(is.null(effect2)){
#       res1 = res0 %>%
#         dplyr::filter(op == effect) %>%
#         tidyr::unite(Path, rhs, lhs, sep = arrow) %>%
#         dplyr::select(Path,  est, "std" = std.all, se, z, pvalue) %>%
#         p_mark_sig("pvalue")
#
#       res = res1
#
#     }else{
#       res1 = res0 %>%
#         dplyr::filter(op == effect) %>%
#         tidyr::unite(Path, rhs, lhs, sep = arrow) %>%
#         dplyr::select(Path, est, "std" = std.all, se, z, pvalue) %>%
#         p_mark_sig("pvalue")
#
#       res2 = res0 %>%
#         dplyr::filter(op == effect2) %>%
#         tidyr::unite(Path, rhs, lhs, sep = arrow2) %>%
#         dplyr::select(Path,  est, "std" = std.all, se, z, pvalue) %>%
#         p_mark_sig("pvalue")
#
#       res = bind_rows(res1, res2 )
#     }
#   }
#
#   }  #ci false
#   return(res)
# }





#' SEM indirect effect
#'
#' @param model_sem lavaan objgect
#' @param effect1 "DE"
#' @param effect2 "IE"
#' @param effect3 "TE"
#' @param label label
#' @param ci Include CI_95 and CI_sig, omitting ci.lower, ci.upper and sig.
#'
#' @param boot If TRUE, return Effect, H, B, SE, Beta, CI_95 and CI_sig using
#'   bootstrap confidence intervals. Requires a fit with se="bootstrap".
#'   This mode always includes H (labels or defined-effect formulas) and ci,
#'   regardless of label or ci. FALSE uses the regular summary; CI output includes CI_95 and CI_sig.
#' @param level Confidence level for intervals; default 0.95.
#' @param boot.ci.type Bootstrap interval type passed to lavaan; default "perc".
#' @param digits Number of decimal places in confidence interval output; default 3.
#' @param unite In bootstrap mode, append CI_sig to B when TRUE.
#' @return parameterEstimates()
#' @export
#'
#' @examples
#'
#' \dontrun{

#' #library(lavaan) # only needed once per session
#'
#' models1 <- '
#'   # measurement model
#'     ind60 =~ x1 + x2 + x3
#'     dem60 =~ y1 + y2 + y3 + y4
#'     dem65 =~ y5 + y6 + y7 + y8
#'     # regressions
#'     dem60 ~ ind60
#'     dem65 ~ ind60 + dem60
#'       # residual correlations
#'     y1 ~~ y5
#'     y2 ~~ y4 + y6
#'     y3 ~~ y7
#'     y4 ~~ y8
#'     y6 ~~ y8
#'
#' fits1 <- sem(models1, data=PoliticalDemocracy)
#'
#'
#' models2 ='
#'   # measurement model
#'     ind60 =~ x1 + x2 + x3
#'     dem60 =~ y1 + y2 + y3 + y4
#'     dem65 =~ y5 + y6 + y7 + y8
#'      # regressions
#'     dem60 ~ a1*ind60
#'     dem65 ~ a2*ind60 + a3*dem60
#'  #NEw
#'    ie := a1*a3
#'    te := a2 +a1*a3
#'    diff := a1 - a3
#'
#' fits2 <- sem(models2, data=PoliticalDemocracy)
#'
#' summary(fits1, standardized=TRUE)
#' summary(fits2, standardized=TRUE)
#' fits2 %>% sem_effect_ie()
#' }
#'
sem_effect_ci <- function(model_sem,
                         effect1 ="DE", effect2="IE", effect3="TE",
                         label=FALSE, ci= TRUE,
  boot = FALSE, level = 0.95, boot.ci.type = "perc", digits = 3, unite = FALSE) {
  if (boot) return(.sem_effect_boot_defined(
    model_sem, c(effect1, effect2, effect3), level, boot.ci.type, digits, unite))

  library(dplyr)
  library(tidyr)
  res = .sem_effect_parameters(model_sem, ci, level, boot.ci.type)%>%
    dplyr::filter(op==":=" & (stringr::str_detect(lhs, effect1) | stringr::str_detect(lhs, effect2) |  stringr::str_detect(lhs, effect3)))

  if(ci){
    res <- res %>%
      dplyr::select("Path" = lhs, rhs, est, "std" = std.all,
                    se, z, pvalue, ci.lower, ci.upper) %>%
      .sem_effect_ci_columns(digits) %>%
      dplyr::select(-se, -pvalue)
    res <- Round(res, digits)
  }else{
    res = res%>%
      dplyr::select("Path"=lhs, rhs, est, "std"= std.all, se, z, pvalue)%>%
      p_mark_sig("pvalue")
  }


  if(label){
    res = res
  }else{
    res = res%>% dplyr::select(-rhs)
  }
  return(res)
}


#' SEM indirect effect
#'
#' @param model_sem lavaan objgect
#' @param effect1 "IE"
#' @param effect2 "IE"
#' @param label label
#' @param ci Include CI_95 and CI_sig, omitting ci.lower, ci.upper and sig.
#' @param digits digits=3
#'
#' @param boot If TRUE, return Effect, H, B, SE, Beta, CI_95 and CI_sig using
#'   bootstrap confidence intervals. Requires a fit with se="bootstrap".
#'   This mode always includes H (labels or defined-effect formulas) and ci,
#'   regardless of label or ci. FALSE uses the regular summary; CI output includes CI_95 and CI_sig.
#' @param level Confidence level for intervals; default 0.95.
#' @param boot.ci.type Bootstrap interval type passed to lavaan; default "perc".
#' @param unite In bootstrap mode, append CI_sig to B when TRUE.
#' @return parameterEstimates()
#' @export
#'
#' @examples
#'
#' \dontrun{

#' #library(lavaan) # only needed once per session
#'
#' models1 <- '
#'   # measurement model
#'     ind60 =~ x1 + x2 + x3
#'     dem60 =~ y1 + y2 + y3 + y4
#'     dem65 =~ y5 + y6 + y7 + y8
#'     # regressions
#'     dem60 ~ ind60
#'     dem65 ~ ind60 + dem60
#'       # residual correlations
#'     y1 ~~ y5
#'     y2 ~~ y4 + y6
#'     y3 ~~ y7
#'     y4 ~~ y8
#'     y6 ~~ y8
#'
#' fits1 <- sem(models1, data=PoliticalDemocracy)
#'
#'
#' models2 ='
#'   # measurement model
#'     ind60 =~ x1 + x2 + x3
#'     dem60 =~ y1 + y2 + y3 + y4
#'     dem65 =~ y5 + y6 + y7 + y8
#'      # regressions
#'     dem60 ~ a1*ind60
#'     dem65 ~ a2*ind60 + a3*dem60
#'  #NEw
#'    ie := a1*a3
#'    te := a2 +a1*a3
#'    diff := a1 - a3
#'
#' fits2 <- sem(models2, data=PoliticalDemocracy)
#'
#' summary(fits1, standardized=TRUE)
#' summary(fits2, standardized=TRUE)
#' fits2 %>% sem_effect_ie()
#' }
#'
sem_effect_ind <- function(model_sem,
                         effect1 ="DE",
                         effect2="IE",
                         digits=3,
                         label=FALSE,
                         ci= TRUE,
                          boot = FALSE,
                         level = 0.95,
                         boot.ci.type = "perc",
                         unite = FALSE) {
  if (boot) return(.sem_effect_boot_defined(
    model_sem, c(effect1, effect2), level, boot.ci.type, digits, unite))

  library(dplyr)
  library(tidyr)
  res = .sem_effect_parameters(model_sem, ci, level, boot.ci.type)%>%
    dplyr::filter(op==":=" & (stringr::str_detect(lhs, effect1) |stringr::str_detect(lhs, effect2)))

  if(ci){
    res <- res %>%
      dplyr::select("Path" = lhs, rhs, est, "std" = std.all,
                    se, z, pvalue, ci.lower, ci.upper) %>%
      .sem_effect_ci_columns(digits) %>%
      dplyr::select(-se, -pvalue)
    res <- Round(res, digits)
  }else{
    res = res%>%
      dplyr::select("Path"=lhs, rhs, est, "std"= std.all, se, z, pvalue)%>%
      Round(digits) %>%
      p_mark_sig("pvalue", digits = digits )
  }


  if(label){
    res = res
  }else{
    res = res%>% dplyr::select(-rhs)
  }
  return(res)
}
