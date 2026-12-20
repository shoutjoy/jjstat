# Development regression test: real R workers/HTTP relay and Edge, mocked AI/Viewer.
# This does not establish real AI-server quality or production Viewer rendering.
if (.Platform$OS.type == 'windows') try(Sys.setlocale('LC_CTYPE', 'Korean_Korea.utf8'), silent = TRUE)
integration <- if (dir.exists('jjstat_integration/R')) normalizePath('jjstat_integration', winslash = '/') else normalizePath('.', winslash = '/')
for (file in list.files(file.path(integration, 'R'), pattern = '[.]R$', full.names = TRUE)) source(file, encoding = 'UTF-8')

verify_mdpro <- function() {
  out <- file.path(integration, 'verification', 'mdpro')
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  script <- file.path(integration, 'tools', 'ai', 'verify_mdpro.cjs')
  mock <- processx::process$new('node', c(script, '--mock'), stdout = '|', stderr = '|', windows_hide_window = TRUE)
  on.exit(if (mock$is_alive()) mock$kill(), add = TRUE)
  port <- character()
  for (i in seq_len(100L)) { mock$poll_io(100); port <- mock$read_output_lines(); if (length(port)) break }
  stopifnot(length(port) == 1L, grepl('^[0-9]+$', port))

  had_seed <- exists('.Random.seed', envir = globalenv(), inherits = FALSE)
  if (had_seed) previous_seed <- .Random.seed
  on.exit({ if (had_seed) assign('.Random.seed', previous_seed, envir = globalenv()) else if (exists('.Random.seed', envir = globalenv())) rm('.Random.seed', envir = globalenv()) }, add = TRUE)
  set.seed(42); seed <- .Random.seed
  one <- .ai_mdpro_token(); two <- .ai_mdpro_token()
  stopifnot(one != two, identical(.Random.seed, seed), nchar(one) == 48L)

  # Wrapper forwarding must preserve missing(prompt), so an empty window does
  # not start an unintended request and named prompts still start normally.
  original_window <- ai_window
  on.exit(assign('ai_window', original_window, envir = globalenv()), add = TRUE)
  assign('ai_window', function(provider, data = NULL, prompt = 'default', mdpro = FALSE, ...) {
    list(provider = provider, data = data, prompt = prompt, missing_prompt = missing(prompt), mdpro = mdpro)
  }, envir = globalenv())
  for (provider in c('ollama', 'lmstudio', 'aistudio', 'lemonade')) {
    alias <- get(paste0(provider, '_md'), envir = globalenv())
    empty <- alias(); stopifnot(empty$provider == provider, is.null(empty$data), empty$missing_prompt, empty$mdpro)
    supplied <- alias(data.frame(x = 1:2), prompt = 'explicit question')
    stopifnot(identical(supplied$data, data.frame(x = 1:2)), !supplied$missing_prompt, supplied$prompt == 'explicit question', supplied$mdpro)
  }
  assign('ai_window', original_window, envir = globalenv())

  state <- .ai_state()
  windows <- list()
  on.exit({
    for (window in windows) try(window$close(), silent = TRUE)
    if (!is.null(state$mdpro_bridge) && state$mdpro_bridge$process$is_alive()) state$mdpro_bridge$process$kill()
    for (workers in state$web_windows) for (worker in workers) if (worker$is_alive()) worker$kill()
  }, add = TRUE)
  cfg <- list(output = out, windows = list())
  providers <- c('lemonade', 'ollama', 'lmstudio', 'aistudio')
  for (provider in providers) {
    base <- paste0('http://127.0.0.1:', port, switch(provider, ollama = '', lmstudio = '/v1', lemonade = '/api/v1', aistudio = '/v1beta'))
    window <- .ai_web_window(provider, model = 'mock', api_key = 'secret-mdpro-fixture', base_url = base,
      launch = FALSE, auto_run = FALSE, history_dir = file.path(out, paste0('history-', provider)), auto_continue = FALSE)
    windows[[provider]] <- window
    shell <- .ai_mdpro_connect(window, provider)
    cfg$windows[[provider]] <- list(provider = provider, url = shell, question_url = window$url, path = window$path)
  }
  stopifnot(length(unique(vapply(cfg$windows, function(x) x$url, character(1)))) == 4L)
  relay_pid <- state$mdpro_bridge$process$get_pid()
  extra <- .ai_mdpro_connect(windows[[1L]], 'lemonade')
  stopifnot(state$mdpro_bridge$process$get_pid() == relay_pid, !extra %in% vapply(cfg$windows, function(x) x$url, character(1)))

  base <- sub('index.html$', '', cfg$windows[[1L]]$url)
  fetch <- function(path, args = character()) processx::run(.ai_curl(), c('-sS', '--max-time', '4', args, paste0(base, path)))$stdout
  stopifnot(grepl('403', fetch('api/state', c('-i', '-H', 'Host: attacker.invalid'))))
  stopifnot(grepl('405', fetch('api/state', c('-i', '-X', 'POST'))))
  stopifnot(grepl('404', fetch('../server.rds', '-i')))
  stopifnot(!grepl('Access-Control-Allow-Origin', fetch('api/state', '-i'), fixed = TRUE))
  policy <- fetch('index.html', '-i')
  stopifnot(grepl('Permissions-Policy:', policy, fixed = TRUE))
  for (feature in c('local-network-access', 'local-network', 'loopback-network')) {
    stopifnot(grepl(paste0(feature, '=(self "https://mdproviewer.vercel.app")'), policy, fixed = TRUE))
  }
  stopifnot(!grepl('secret-mdpro-fixture', fetch('config.js'), fixed = TRUE))

  # Only allowlisted fields can be served, including completed snapshots.
  fake <- tempfile('mdpro-sanitized-'); dir.create(fake)
  .ai_json_write(list(id = 'safe', markdown = 'safe', api_key = 'never-return', html = '<secret>'), file.path(fake, 'state.json'))
  .ai_json_write(list(id = 'late', markdown = 'second', sequence = 2, api_key = 'never-return'), file.path(fake, 'mirror-late.json'))
  .ai_json_write(list(id = 'early', markdown = 'first', sequence = 1, api_key = 'never-return'), file.path(fake, 'mirror-early.json'))
  fake_url <- .ai_mdpro_connect(list(path = fake, url = 'http://127.0.0.1:39000/fixture/index.html'), 'lemonade')
  filtered <- processx::run(.ai_curl(), c('-sS', sub('index.html$', 'api/state', fake_url)))$stdout
  stopifnot(!grepl('never-return|api_key|html', filtered))
  records <- jsonlite::fromJSON(filtered, simplifyVector = FALSE)$completed
  stopifnot(identical(vapply(records, function(x) x$id, character(1)), c('early', 'late')))

  config_file <- file.path(out, 'test-config.json'); .ai_json_write(cfg, config_file)
  browser <- processx::process$new('node', c(script, config_file), stdout = '|', stderr = '|', windows_hide_window = TRUE)
  on.exit(if (browser$is_alive()) browser$kill(), add = TRUE)
  deadline <- Sys.time() + 180
  while (browser$is_alive() && Sys.time() < deadline) Sys.sleep(0.05)
  if (browser$is_alive()) stop('MD Pro browser regression test timed out.')
  cat(browser$read_all_output(), browser$read_all_error())
  stopifnot(browser$get_exit_status() == 0L)

  # A conflicting service must remain alive and must never be silently replaced.
  state$mdpro_bridge$process$kill()
  occupied <- serverSocket(8765L); on.exit(close(occupied), add = TRUE)
  error <- tryCatch({ .ai_mdpro_connect(windows[[1L]], 'lemonade'); '' }, error = conditionMessage)
  stopifnot(grepl('port 8765', error, fixed = TRUE), isOpen(occupied))
  cat('PASS: shared relay, independent session URLs, GET/Host/token boundaries, sanitized ordered backlog, analysis RNG preservation, occupied-port preservation.\n')
}
verify_mdpro()
