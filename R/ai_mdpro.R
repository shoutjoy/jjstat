# MD Pro's deployed insertion bridge trusts this loopback origin on port 8765.
# Keep one relay per R session, with independently scoped question-window paths.
#' Mdpro token
#'
#' @description Internal implementation for the jjstat AI interface.
#' @return An internal helper result, invisibly where applicable.
#' @keywords internal
#' @noRd
.ai_mdpro_token <- function() {
  # Opening a window must not change the reproducibility of the user's analysis.
  had_seed <- exists('.Random.seed', envir = globalenv(), inherits = FALSE)
  if (had_seed) old_seed <- get('.Random.seed', envir = globalenv(), inherits = FALSE)
  on.exit({
    if (had_seed) assign('.Random.seed', old_seed, envir = globalenv())
    else if (exists('.Random.seed', envir = globalenv(), inherits = FALSE)) rm('.Random.seed', envir = globalenv())
  }, add = TRUE)
  random <- paste0(sample(c(letters, LETTERS, 0:9), 48L, replace = TRUE), collapse = '')
  unique <- gsub('[^A-Za-z0-9]', '', basename(tempfile('session')))
  paste0(substr(random, 1L, 32L), substr(paste0(unique, random), 1L, 16L))
}

#' Mdpro http
#'
#' @description Internal implementation for the jjstat AI interface.
#' @return An internal helper result, invisibly where applicable.
#' @keywords internal
#' @noRd
#' @param boot Internal boot argument.
.ai_mdpro_http <- function(boot) {
  if (!requireNamespace('jsonlite', quietly = TRUE)) stop('Install jsonlite to run the MD Pro relay.')
  listener <- tryCatch(serverSocket(8765L), error = function(e) NULL)
  if (is.null(listener)) {
    message <- paste0('MD Pro relay could not use port 8765. Another application may already be using it. ',
      'Close the other local Viewer/server or use the existing AI question window without mdpro=TRUE. ',
      'No existing service was stopped or changed.')
    .ai_json_write(list(error = message), file.path(boot$box, 'server-error.json'))
    stop(message, call. = FALSE)
  }
  on.exit(close(listener), add = TRUE)
  .ai_json_write(list(url = 'http://127.0.0.1:8765'), file.path(boot$box, 'server-ready.json'))
  last_contact <- proc.time()[['elapsed']]
  last_states <- new.env(parent = emptyenv())
  fields <- c('id', 'job_id', 'question', 'markdown', 'provider', 'model', 'running',
              'status', 'finish_reason', 'continued_from', 'sequence')
  reply <- function(con, status, body, type = 'application/json; charset=utf-8') {
    if (!is.raw(body)) body <- charToRaw(enc2utf8(body))
    header <- paste0('HTTP/1.1 ', status, '\r\nContent-Type: ', type,
      '\r\nContent-Length: ', length(body), '\r\nCache-Control: no-store',
      '\r\nConnection: close\r\nX-Content-Type-Options: nosniff',
      '\r\nPermissions-Policy: local-network-access=(self "https://mdproviewer.vercel.app"), local-network=(self "https://mdproviewer.vercel.app"), loopback-network=(self "https://mdproviewer.vercel.app")',
      '\r\nReferrer-Policy: no-referrer\r\n\r\n')
    writeBin(c(charToRaw(header), body), con)
  }
  json <- function(con, value, status = '200 OK') {
    reply(con, status, jsonlite::toJSON(value, auto_unbox = TRUE, null = 'null'))
  }
  repeat {
    if (file.exists(file.path(boot$box, 'quit'))) break
    if (proc.time()[['elapsed']] - last_contact > 300) break
    if (!socketSelect(list(listener), timeout = 0.25)) next
    con <- tryCatch(socketAccept(listener, blocking = TRUE, open = 'r+b', timeout = 2),
                    error = function(e) NULL)
    if (is.null(con)) next
    tryCatch({
      line <- readLines(con, n = 1L, warn = FALSE)
      if (!length(line) || nchar(line, type = 'bytes') > 8192L) stop('Invalid request.')
      headers <- character()
      repeat {
        header <- readLines(con, n = 1L, warn = FALSE)
        if (!length(header) || !nzchar(header)) break
        headers <- c(headers, header)
        if (sum(nchar(headers, type = 'bytes')) > 8192L) stop('Headers too large.')
      }
      host <- grep('^Host:', headers, value = TRUE, ignore.case = TRUE)
      host <- trimws(sub('^[^:]*:', '', host))
      if (length(host) != 1L || !host %in% c('127.0.0.1:8765', 'localhost:8765')) {
        json(con, list(error = 'Host not allowed.'), '403 Forbidden')
        next
      }
      parts <- strsplit(line, ' ', fixed = TRUE)[[1L]]
      if (length(parts) != 3L) stop('Invalid request line.')
      if (parts[1L] != 'GET') {
        json(con, list(error = 'Method not allowed.'), '405 Method Not Allowed')
        next
      }
      path <- sub('[?].*$', '', parts[2L])
      match <- regexec('^/([A-Za-z0-9]{48})/(index[.]html|config[.]js|mdpro[.]js|mdpro[.]css|ui/mdpro[.]js|ui/mdpro[.]css|api/state)$', path)
      matched <- regmatches(path, match)[[1L]]
      if (length(matched) != 3L) {
        json(con, list(error = 'Not found.'), '404 Not Found')
        next
      }
      token <- matched[2L]; route <- matched[3L]
      session <- .ai_json_read(file.path(boot$box, 'sessions', paste0(token, '.json')))
      if (!is.list(session) || !is.character(session$path) || length(session$path) != 1L) {
        json(con, list(error = 'Question window session not found.'), '404 Not Found')
        next
      }
      last_contact <- proc.time()[['elapsed']]
      if (route == 'api/state') {
        previous <- if (exists(token, envir = last_states, inherits = FALSE)) get(token, envir = last_states) else list()
        state <- .ai_json_read(file.path(session$path, 'state.json'), previous)
        if (!is.list(state)) state <- previous
        safe <- state[intersect(names(state), fields)]
        if (file.exists(file.path(session$path, 'job.json')) || file.exists(file.path(session$path, 'working'))) safe$running <- TRUE
        assign(token, safe, envir = last_states)
        # A completed response can otherwise disappear between polling ticks when
        # another question starts. The worker writes these immutable snapshots.
        completed_files <- list.files(session$path,
          pattern = '^mirror-[A-Za-z0-9_-]+[.]json$', full.names = TRUE)
        completed <- lapply(completed_files, function(file) {
          record <- .ai_json_read(file)
          if (!is.list(record)) return(NULL)
          record[intersect(names(record), fields)]
        })
        completed <- Filter(Negate(is.null), completed)
        if (length(completed)) {
          sequence <- vapply(completed, function(record) {
            value <- suppressWarnings(as.numeric(record$sequence))
            if (length(value) == 1L && is.finite(value)) value else Inf
          }, numeric(1))
          completed <- completed[order(sequence)]
        }
        safe$completed <- unname(completed)
        json(con, safe)
      } else if (route == 'config.js') {
        config <- list(question_url = session$question_url, provider = session$provider)
        reply(con, '200 OK', paste0('window.MDPRO_CONFIG=',
          jsonlite::toJSON(config, auto_unbox = TRUE, null = 'null'), ';'),
          'text/javascript; charset=utf-8')
      } else {
        name <- switch(route, 'index.html' = 'mdpro.html',
          'mdpro.js' = 'mdpro.js', 'ui/mdpro.js' = 'mdpro.js',
          'mdpro.css' = 'mdpro.css', 'ui/mdpro.css' = 'mdpro.css')
        source <- file.path(boot$ui, name)
        if (!file.exists(source) || dir.exists(source)) {
          json(con, list(error = 'MD Pro relay UI asset not found.'), '404 Not Found')
        } else {
          type <- switch(tools::file_ext(source), html = 'text/html; charset=utf-8',
            js = 'text/javascript; charset=utf-8', css = 'text/css; charset=utf-8')
          reply(con, '200 OK', readBin(source, 'raw', file.info(source)$size), type)
        }
      }
    }, error = function(e) {
      try(json(con, list(error = conditionMessage(e)), '400 Bad Request'), silent = TRUE)
    }, finally = try(close(con), silent = TRUE))
  }
}

#' Mdpro connect
#'
#' @description Internal implementation for the jjstat AI interface.
#' @return An internal helper result, invisibly where applicable.
#' @keywords internal
#' @noRd
#' @param window_handle Internal window_handle argument.
#' @param provider Internal provider argument.
.ai_mdpro_connect <- function(window_handle, provider) {
  .ai_require()
  provider <- .ai_provider(provider)
  if (!is.list(window_handle) || !is.character(window_handle$path) || length(window_handle$path) != 1L ||
      !dir.exists(window_handle$path) || !is.character(window_handle$url) || length(window_handle$url) != 1L ||
      !grepl('^http://127[.]0[.]0[.]1:[0-9]+/[A-Za-z0-9_-]+/index[.]html$', window_handle$url)) {
    stop('MD Pro streaming needs a local web AI question-window handle.', call. = FALSE)
  }
  st <- .ai_state()
  bridge <- st$mdpro_bridge
  alive <- !is.null(bridge) && !is.null(bridge$process) &&
    isTRUE(tryCatch(bridge$process$is_alive(), error = function(e) FALSE))
  if (!alive) {
    box <- tempfile('jjstat_ai_mdpro_'); dir.create(box)
    dir.create(file.path(box, 'sessions'))
    runtime <- .ai_runtime_info()
    runtime$box <- box; runtime$ui <- .ai_ui_dir(); runtime$role <- '.ai_mdpro_http'
    helper <- file.path(box, 'helper.R')
    writeLines(c("if(.Platform$OS.type=='windows')try(Sys.setlocale('LC_CTYPE','Korean_Korea.utf8'),silent=TRUE)",
      'path<-commandArgs(TRUE)[1L];boot<-readRDS(path);unlink(path)', '.libPaths(boot$libs)',
      "if(!is.null(boot$package)){ns<-asNamespace(boot$package)}else{ns<-new.env(parent=globalenv());if(!is.null(boot$script))source(boot$script,local=ns,encoding='UTF-8')else for(file in list.files(boot$modules,pattern='[.]R$',full.names=TRUE))source(file,local=ns,encoding='UTF-8');ns$.ai_math_assets<-boot$assets}",
      'get(boot$role,envir=ns)(boot)'), helper, useBytes = TRUE)
    bootfile <- file.path(box, 'server.rds')
    saveRDS(runtime, bootfile)
    try(Sys.chmod(bootfile, '0600'), silent = TRUE)
    rscript <- file.path(R.home('bin'), if (.Platform$OS.type == 'windows') 'Rscript.exe' else 'Rscript')
    process <- processx::process$new(rscript, c('--vanilla', helper, bootfile),
      stdout = file.path(box, 'server.out'), stderr = file.path(box, 'server.err'),
      windows_hide_window = TRUE, cleanup = TRUE)
    deadline <- proc.time()[['elapsed']] + 20
    repeat {
      ready <- .ai_json_read(file.path(box, 'server-ready.json'))
      if (!is.null(ready$url) && process$is_alive()) break
      error <- .ai_json_read(file.path(box, 'server-error.json'))
      if (!is.null(error$error) || !process$is_alive() || proc.time()[['elapsed']] > deadline) {
        if (process$is_alive()) process$kill()
        stop(if (!is.null(error$error)) error$error else paste0('MD Pro relay startup failed. Details: ', box), call. = FALSE)
      }
      Sys.sleep(0.025)
    }
    bridge <- list(path = box, process = process, url = ready$url)
    st$mdpro_bridge <- bridge
  }
  token <- .ai_mdpro_token()
  session <- list(path = normalizePath(window_handle$path, winslash = '/', mustWork = TRUE),
                  question_url = window_handle$url, provider = provider)
  session_file <- file.path(bridge$path, 'sessions', paste0(token, '.json'))
  .ai_json_write(session, session_file)
  try(Sys.chmod(session_file, '0600'), silent = TRUE)
  paste0(bridge$url, '/', token, '/index.html')
}

#' Open an AI question window that streams into MD Pro Viewer
#' @param provider AI provider name.
#' @param data Optional analysis data, including piped data.
#' @param ... Options passed to ai_window(), including prompt, model and launch.
#' @return Invisibly, the AI web-window handle with an MD Pro relay URL.
#' @details A local relay uses port 8765, which must be free. Within one R session,
#' all providers share that relay. Each connection opens a new MD Pro document.
#' The MDPro button folds or opens the Viewer without reloading it. The Viewer
#' can be edited while R is idle and is locked during R generation. After Viewer
#' interaction, new R output is appended in a new section. Save Viewer edits
#' using the Viewer's save function; the shell download contains R AI records.
#' Internet access and a running R session are required. Use auto_run=FALSE to
#' wait for the run button, and engine="web" for MD Pro integration.
#' @export
#' @md
#' @family AI assistance
#' @seealso [ai] for the AI interface overview.
ai_md <- function(provider = c('ollama', 'lmstudio', 'aistudio', 'lemonade', 'exaone'), data = NULL, ...) {
  ai_window(provider = match.arg(provider), data = data, mdpro = TRUE, ...)
}

#' @rdname ai_md
#' @export
ollama_md <- function(data = NULL, ...) ai_md('ollama', data = data, ...)

#' @rdname ai_md
#' @export
lmstudio_md <- function(data = NULL, ...) ai_md('lmstudio', data = data, ...)

#' @rdname ai_md
#' @export
aistudio_md <- function(data = NULL, ...) ai_md('aistudio', data = data, ...)

#' @rdname ai_md
#' @export
lemonade_md <- function(data = NULL, ...) ai_md('lemonade', data = data, ...)
