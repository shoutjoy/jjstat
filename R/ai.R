#' AI-assisted analysis and question windows
#'
#' @description Entry points for AI-assisted interpretation with Ollama,
#'   LM Studio, Google AI Studio, Lemonade, and LG EXAONE.
#'
#' @section Chat functions:
#' Use [ollama()], [lmstudio()], [aistudio()], [lemonade()], or [exaone()]
#' with optional analysis data and a question. These functions return the
#' accumulated answer invisibly and can display a live Markdown Viewer.
#' [ai_viewer()] selects the provider through its `provider` argument.
#'
#' @section Provider settings:
#' Use [ollama_setting()], [lmstudio_setting()], [aistudio_setting()],
#' [lemonade_setting()], or [exaone_setting()] to configure a provider.
#' Set `open = FALSE` to apply settings without opening a window.
#' [ai_settings()] returns settings without exposing the API key.
#' [ai_models()] lists models, [ai_load_model()] loads or checks a model,
#' and [ai_test_connection()] sends a short test request.
#'
#' @section Question windows and response control:
#' [ai_window()] opens an independent question window. Provider shortcuts are
#' [ollama_window()], [lmstudio_window()], [aistudio_window()],
#' [lemonade_window()], and [exaone_window()].
#' [ai_stop()] requests cancellation, [ai_continue()] continues the previous
#' response, [ai_last_response()] retrieves received text, and [ai_history()]
#' lists questions saved by the web question window.
#'
#' @section MD Pro Viewer:
#' [ai_md()], [ollama_md()], [lmstudio_md()], [aistudio_md()], and
#' [lemonade_md()] mirror the Web question window into MD Pro Viewer.
#' Data or an explicit prompt starts the first question automatically;
#' use `auto_run = FALSE` for manual execution.
#'
#' @section Package access:
#' Public functions are exported and available through `jjstat::`, for example
#' `jjstat::ai_settings()`. Helpers whose names start with `.ai_` belong to the
#' package namespace and are internal implementation details.
#'
#' @examples
#' ai_settings('lmstudio')
#' ai_last_response()
#' @name ai
#' @aliases jjstat-ai
#' @md
NULL
