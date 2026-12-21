#' SEM indirect effect
#'
#' @param model_sem lavaan objgect
#' @param effect1 "IE"
#' @param effect2 "IE"
#' @param label label
#' @param ci confidence interval
#'
#' @param boot If TRUE, return Effect, H, B, SE, Beta, ci and ci_sig using
#'   bootstrap confidence intervals. Requires a fit with se="bootstrap".
#'   This mode always includes H (labels or defined-effect formulas) and ci,
#'   regardless of label or ci. FALSE preserves the legacy output.
#' @param level Confidence level for bootstrap intervals; default 0.95.
#' @param boot.ci.type Bootstrap interval type passed to lavaan; default "perc".
#' @param digits Number of decimal places in bootstrap output; default 3.
#' @param unite In bootstrap mode, append ci_sig to B when TRUE.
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
#'
#'
#'
#' fits1 <- sem(models1, data=PoliticalDemocracy)
#' fits2 <- sem(models2, data=PoliticalDemocracy)
#' summary(fits1, standardized=TRUE)
#' summary(fits2, standardized=TRUE)
#' fits2 %>% sem_effect_ie()
#' }
#'
sem_effect_ie <- function(model_sem,
                          effect1 = "IE",
                          effect2 = "IE",
                          label = FALSE,
                          ci = TRUE,
  boot = FALSE, level = 0.95, boot.ci.type = "perc", digits = 3, unite = FALSE) {
  if (boot) return(.sem_effect_boot_defined(
    model_sem, c(effect1, effect2), level, boot.ci.type, digits, unite))

  library(dplyr)
  library(tidyr)
  library(stringr)

  res <- parameterEstimates(model_sem, ci = ci, standardized = TRUE) %>%
    filter(op == ":=" & (str_detect(lhs, effect1) | str_detect(lhs, effect2)))

  if (ci) {
    res <- res %>%
      select("Path" = lhs, rhs, est, "std" = std.all, se, z, pvalue, ci.lower, ci.upper) %>%
      mutate(sig = ifelse(pvalue < .001, "***",
                          ifelse(pvalue < .01, "**",
                                 ifelse(pvalue < .05, "*", "")))) %>%
      mutate(z = paste0(round(z, 2), " ", sig)) %>%
      mutate(CI_95 = paste0("[", round(ci.lower, 3), ", ", round(ci.upper, 3), "]")) %>%
      select(-se, -pvalue)
  } else {
    res <- res %>%
      select("Path" = lhs, rhs, est, "std" = std.all, se, z, pvalue)
  }

  if (!label) res <- res %>% select(-rhs)
  return(res)
}




#' SEM indirect effect
#'
#' @param model_sem lavaan objgect
#' @param effect1 "IE"
#' @param effect2 "IE"
#' @param label label
#' @param ci confidence interval
#'
#' @param boot If TRUE, return Effect, H, B, SE, Beta, ci and ci_sig using
#'   bootstrap confidence intervals. Requires a fit with se="bootstrap".
#'   This mode always includes H (labels or defined-effect formulas) and ci,
#'   regardless of label or ci. FALSE preserves the legacy output.
#' @param level Confidence level for bootstrap intervals; default 0.95.
#' @param boot.ci.type Bootstrap interval type passed to lavaan; default "perc".
#' @param digits Number of decimal places in bootstrap output; default 3.
#' @param unite In bootstrap mode, append ci_sig to B when TRUE.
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
#'
#'
#'
#' fits1 <- sem(models1, data=PoliticalDemocracy)
#' fits2 <- sem(models2, data=PoliticalDemocracy)
#' summary(fits1, standardized=TRUE)
#' summary(fits2, standardized=TRUE)
#' fits2 %>% IE_effect()
#' }
#'
IE_effect <- function(model_sem,
                     effect1 = "IE",
                     effect2 = "IE",
                     label = FALSE,
                     ci = TRUE,
  boot = FALSE, level = 0.95, boot.ci.type = "perc", digits = 3, unite = FALSE) {
  if (boot) return(.sem_effect_boot_defined(
    model_sem, c(effect1, effect2), level, boot.ci.type, digits, unite))

  library(dplyr)
  library(tidyr)
  library(stringr)

  res <- parameterEstimates(model_sem, ci = ci, standardized = TRUE) %>%
    filter(op == ":=" & (str_detect(lhs, effect1) | str_detect(lhs, effect2)))

  if (ci) {
    res <- res %>%
      select("Path" = lhs, rhs, est, "std" = std.all, se, z, pvalue, ci.lower, ci.upper) %>%
      mutate(sig = ifelse(pvalue < .001, "***",
                          ifelse(pvalue < .01, "**",
                                 ifelse(pvalue < .05, "*", "")))) %>%
      mutate(z = paste0(round(z, 2), " ", sig)) %>%
      mutate(CI_95 = paste0("[", round(ci.lower, 3), ", ", round(ci.upper, 3), "]")) %>%
      select(-se, -pvalue)
  } else {
    res <- res %>%
      select("Path" = lhs, rhs, est, "std" = std.all, se, z, pvalue)
  }

  if (!label) res <- res %>% select(-rhs)
  return(res)
}



#' Total effect
#'
#' @param model_sem lavaan objgect
#' @param effect1 "IE"
#' @param effect2 "IE"
#' @param label label
#' @param ci confidence interval
#'
#' @param boot If TRUE, return Effect, H, B, SE, Beta, ci and ci_sig using
#'   bootstrap confidence intervals. Requires a fit with se="bootstrap".
#'   This mode always includes H (labels or defined-effect formulas) and ci,
#'   regardless of label or ci. FALSE preserves the legacy output.
#' @param level Confidence level for bootstrap intervals; default 0.95.
#' @param boot.ci.type Bootstrap interval type passed to lavaan; default "perc".
#' @param digits Number of decimal places in bootstrap output; default 3.
#' @param unite In bootstrap mode, append ci_sig to B when TRUE.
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
#'
#'
#'
#' fits1 <- sem(models1, data=PoliticalDemocracy)
#' fits2 <- sem(models2, data=PoliticalDemocracy)
#' summary(fits1, standardized=TRUE)
#' summary(fits2, standardized=TRUE)
#' fits2 %>% TE_effect()
#' }
#'
TE_effect <- function(model_sem, effect1="TE", effect2="te",
                     label=FALSE, ci=F,
  boot = FALSE, level = 0.95, boot.ci.type = "perc", digits = 3, unite = FALSE) {
  if (boot) return(.sem_effect_boot_defined(
    model_sem, c(effect1, effect2), level, boot.ci.type, digits, unite))

  library(dplyr)
  library(tidyr)
  res = parameterEstimates(model_sem, ci=ci, stand=T)%>%
    filter(op == ":=" & (str_detect(lhs, effect1) | str_detect(lhs, effect2)))%>%
    select("가설" = lhs, "Path" = rhs, est, "std"= std.all, se, z, pvalue,
           dplyr::any_of(if (ci) c("ci.lower", "ci.upper") else character()))%>%
    p_mark_sig("pvalue") %>%select(-dplyr::any_of("vars"))

  if (ci) {
    res <- res %>%
      mutate(CI_95p = paste0("[", round(ci.lower, 3), ", ",
                            round(ci.upper, 3), "]"))
  }

  if(label){
    res = res
  }else{
    res = res%>% select(-Path)
  }
  return(res)
}


#' Total effect
#'
#' @param model_sem lavaan objgect
#' @param effect1 "IE"
#' @param effect2 "IE"
#' @param label label
#' @param ci confidence interval
#'
#' @param boot If TRUE, return Effect, H, B, SE, Beta, ci and ci_sig using
#'   bootstrap confidence intervals. Requires a fit with se="bootstrap".
#'   This mode always includes H (labels or defined-effect formulas) and ci,
#'   regardless of label or ci. FALSE preserves the legacy output.
#' @param level Confidence level for bootstrap intervals; default 0.95.
#' @param boot.ci.type Bootstrap interval type passed to lavaan; default "perc".
#' @param digits Number of decimal places in bootstrap output; default 3.
#' @param unite In bootstrap mode, append ci_sig to B when TRUE.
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
#'
#'
#'
#' fits1 <- sem(models1, data=PoliticalDemocracy)
#' fits2 <- sem(models2, data=PoliticalDemocracy)
#' summary(fits1, standardized=TRUE)
#' summary(fits2, standardized=TRUE)
#' fits2 %>% sem_effect_te()
#' }
#'
sem_effect_te <- function(model_sem, effect1="TE", effect2="te",
                     label=FALSE, ci=TRUE,
  boot = FALSE, level = 0.95, boot.ci.type = "perc", digits = 3, unite = FALSE) {
  if (boot) return(.sem_effect_boot_defined(
    model_sem, c(effect1, effect2), level, boot.ci.type, digits, unite))

  library(dplyr)
  library(tidyr)
  res = parameterEstimates(model_sem, ci=ci, stand=T)%>%
    filter(op == ":=" & (str_detect(lhs, effect1) | str_detect(lhs, effect2)))%>%
    select("가설" = lhs, "Path" = rhs, est, "std"= std.all, se, z, pvalue,
           dplyr::any_of(if (ci) c("ci.lower", "ci.upper") else character()))%>%
    p_mark_sig("pvalue") %>%select(-dplyr::any_of("vars"))

  if (ci) {
    res <- res %>%
      mutate(CI_95p = paste0("[", round(ci.lower, 3), ", ",
                            round(ci.upper, 3), "]"))
  }

  if(label){
    res = res
  }else{
    res = res%>% select(-Path)
  }
  return(res)
}



#' Diff effect
#'
#' @param model_sem lavaan objgect
#' @param effect1 "Diff"
#' @param effect2 "diff"
#' @param label label
#' @param ci confidence interval
#'
#' @param boot If TRUE, return Effect, H, B, SE, Beta, ci and ci_sig using
#'   bootstrap confidence intervals. Requires a fit with se="bootstrap".
#'   This mode always includes H (labels or defined-effect formulas) and ci,
#'   regardless of label or ci. FALSE preserves the legacy output.
#' @param level Confidence level for bootstrap intervals; default 0.95.
#' @param boot.ci.type Bootstrap interval type passed to lavaan; default "perc".
#' @param digits Number of decimal places in bootstrap output; default 3.
#' @param unite In bootstrap mode, append ci_sig to B when TRUE.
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
#'    Diff := a1 - a3
#'
#'
#'
#'
#' fits1 <- sem(models1, data=PoliticalDemocracy)
#' fits2 <- sem(models2, data=PoliticalDemocracy)
#' summary(fits1, standardized=TRUE)
#' summary(fits2, standardized=TRUE)
#' fits2 %>% sem_effect_diff()
#' }
sem_effect_diff <- function(model_sem,
                       effect1 ="Diff",
                       effect2 ="diff",
                       label= FALSE,
                       ci= TRUE,
  boot = FALSE, level = 0.95, boot.ci.type = "perc", digits = 3, unite = FALSE) {
  if (boot) return(.sem_effect_boot_defined(
    model_sem, c(effect1, effect2), level, boot.ci.type, digits, unite))

  library(dplyr)
  library(tidyr)
  if(ci){
    res = parameterEstimates(model_sem, ci = ci, stand = T)%>%
      filter(op == ":=" & (str_detect(lhs, effect1) | str_detect(lhs, effect2)))%>%
      select("가설" = lhs,"경로효과차이" = rhs, est, "std" = std.all, se,
             z, pvalue, ci.lower, ci.upper)%>%
      p_mark_sig("pvalue") %>%select(-dplyr::any_of("vars"))%>%
      Round(3)%>%
      unite(z, z, sig, sep=" ")%>%
      unite(CI_95, ci.lower, ci.upper, sep=", ")%>%
      # unite(z, z, sig, sep=" ")%>%
      mutate(CI_95p = paste0("[", CI_95,"]"))%>%select(-CI_95,-se)

  }else{
    res = parameterEstimates(model_sem, ci = ci, stand = T)%>%
      filter(op == ":=" & (str_detect(lhs, effect1) | str_detect(lhs, effect2)))%>%
      select("가설" = lhs,"경로효과차이" = rhs, est, "std"= std.all, se,
             z, pvalue)%>%
      p_mark_sig("pvalue") %>%select(-dplyr::any_of("vars"))
  }

  if(label){
    res = res
  }else{
    res = res%>% select(-경로효과차이)
  }
  return(res)
}



#' Diff effect
#'
#' @param model_sem lavaan objgect
#' @param effect1 "Diff"
#' @param effect2 "diff"
#' @param label label
#' @param ci confidence interval
#'
#' @param boot If TRUE, return Effect, H, B, SE, Beta, ci and ci_sig using
#'   bootstrap confidence intervals. Requires a fit with se="bootstrap".
#'   This mode always includes H (labels or defined-effect formulas) and ci,
#'   regardless of label or ci. FALSE preserves the legacy output.
#' @param level Confidence level for bootstrap intervals; default 0.95.
#' @param boot.ci.type Bootstrap interval type passed to lavaan; default "perc".
#' @param digits Number of decimal places in bootstrap output; default 3.
#' @param unite In bootstrap mode, append ci_sig to B when TRUE.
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
#'    Diff := a1 - a3
#'
#'
#'
#'
#' fits1 <- sem(models1, data=PoliticalDemocracy)
#' fits2 <- sem(models2, data=PoliticalDemocracy)
#' summary(fits1, standardized=TRUE)
#' summary(fits2, standardized=TRUE)
#' fits2 %>% Diff_effect()
#' }
Diff_effect <- function(model_sem,
                       effect1 ="Diff",
                       effect2 ="diff",
                       label= FALSE,
                       ci=FALSE,
  boot = FALSE, level = 0.95, boot.ci.type = "perc", digits = 3, unite = FALSE) {
  if (boot) return(.sem_effect_boot_defined(
    model_sem, c(effect1, effect2), level, boot.ci.type, digits, unite))

  library(dplyr)
  library(tidyr)
  if(ci){
    res = parameterEstimates(model_sem, ci = ci, stand = T)%>%
      filter(op == ":=" & (str_detect(lhs, effect1) | str_detect(lhs, effect2)))%>%
      select("가설" = lhs,"경로효과차이" = rhs, est, "std" = std.all, se,
             z, pvalue, ci.lower, ci.upper)%>%
      p_mark_sig("pvalue") %>%select(-dplyr::any_of("vars"))%>%
      Round(3)%>%
      unite(z, z, sig, sep=" ")%>%
      unite(CI_95, ci.lower, ci.upper, sep=", ")%>%
      # unite(z, z, sig, sep=" ")%>%
      mutate(CI_95p = paste0("[", CI_95,"]"))%>%select(-CI_95,-se)

  }else{
    res = parameterEstimates(model_sem, ci = ci, stand = T)%>%
      filter(op == ":=" & (str_detect(lhs, effect1) | str_detect(lhs, effect2)))%>%
      select("가설" = lhs,"경로효과차이" = rhs, est, "std"= std.all, se,
             z, pvalue)%>%
      p_mark_sig("pvalue") %>%select(-dplyr::any_of("vars"))
  }

  if(label){
    res = res
  }else{
    res = res%>% select(-경로효과차이)
  }
  return(res)
}
