# Concurrent request engine with an append-only JSONL cache -----------------

open_cache <- function(path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  e <- new.env()
  e$path <- path
  e$con <- NULL
  e$write <- function(rec) {
    if (is.null(e$con)) e$con <- file(e$path, open = "a", encoding = "UTF-8")
    writeLines(as.character(to_json(rec)), e$con, useBytes = FALSE)
    flush(e$con)
  }
  e$close <- function() { if (!is.null(e$con)) { close(e$con); e$con <- NULL } }
  e
}

read_cache <- function(path) {
  if (!file.exists(path)) return(list())
  lines <- readLines(path, encoding = "UTF-8", warn = FALSE)
  recs <- lapply(lines, safe_from_json)
  recs <- Filter(Negate(is.null), recs)
  if (!length(recs)) return(list())
  # last record per (id, chunk) wins
  key <- vapply(recs, function(r) paste0(r$id, "\r", r$chunk %||% 0), character(1))
  recs[!duplicated(key, fromLast = TRUE)]
}

#' @noRd
#' Run jobs concurrently. Each job is a list with: item_id, run, chunk,
#' text_hash, max_tokens, attempts, make_request(max_tokens) -> list(url, headers, body),
#' and optionally batch_ids + split() returning single jobs.
run_engine <- function(jobs, task, concurrency = 4, host_con = concurrency, max_attempts = 4,
                       verbose = TRUE, label = "llm", wave_size = NULL,
                       rpm = NULL, max_tokens_cap = 16384, keep_raw = "errors",
                       abort_after = 8, monitor_gpu = FALSE) {
  st <- new.env()
  st$n_ok <- 0; st$n_fail <- 0; st$done <- 0; st$retry <- list(); st$fatal <- 0
  st$fatal_msgs <- character(); st$retry_after <- 0; st$last_print <- Sys.time() - 10
  st$gpu <- numeric(); st$last_gpu <- Sys.time() - 60; st$tokens_in <- 0; st$tokens_out <- 0
  st$latency <- numeric(); st$conn_fail <- 0
  total <- sum(vapply(jobs, function(j) length(j$batch_ids %||% 1), numeric(1)))
  if (!length(jobs)) return(list(n_ok = 0, n_fail = 0, gpu = numeric(), seconds = 0))
  concurrency <- max(1L, as.integer(concurrency))
  wave_size <- wave_size %||% max(50L, 10L * concurrency)
  t0 <- Sys.time()

  write_rec <- function(job, id, status, result = NULL, pr = NULL, raw = NULL, latency = NA) {
    keep <- keep_raw == "all" || (keep_raw == "errors" && status != "ok")
    job$cache$write(compact(list(
      id = id, run = job$run, chunk = job$chunk %||% 0L, model = job$model$name, status = status,
      result = result, content = if (keep_raw != "none") pr$content else NULL,
      usage = pr$usage, latency = round(latency, 3), attempts = job$attempts,
      text_hash = if (!is.null(job$text_hash) && id %in% names(job$text_hash)) unname(job$text_hash[id]) else NULL,
      error = pr$error, time = now_iso(), raw = if (keep && !is.null(raw)) substr(raw, 1, 20000) else NULL)))
  }

  tick <- function(n_items, ok) {
    st$done <- st$done + n_items
    if (ok) st$n_ok <- st$n_ok + n_items else st$n_fail <- st$n_fail + n_items
    if (verbose && as.numeric(difftime(Sys.time(), st$last_print, units = "secs")) > 1) {
      extra <- ""
      if (monitor_gpu && as.numeric(difftime(Sys.time(), st$last_gpu, units = "secs")) > 10) {
        u <- gpu_utilization(); st$last_gpu <- Sys.time()
        if (!is.na(u)) st$gpu <- c(st$gpu, u)
      }
      if (length(st$gpu)) extra <- sprintf("| GPU %d%%", round(utils::tail(st$gpu, 1)))
      progress_line(paste0("[", label, "]"), st$done, total, t0, st$n_fail, extra)
      st$last_print <- Sys.time()
    }
  }

  on_result <- function(job, status, text, hdrs, t_start) {
    lat <- as.numeric(difftime(Sys.time(), t_start, units = "secs"))
    pr <- tryCatch(parse_response(job$model, status, text, task, hdrs, job$batch_ids),
                   error = function(e) list(status = "parse_error", retryable = TRUE, error = conditionMessage(e)))
    if (!is.null(pr$usage)) {
      st$tokens_in <- st$tokens_in + (as_num(pr$usage$input) %||% 0)
      st$tokens_out <- st$tokens_out + (as_num(pr$usage$output) %||% 0)
    }
    if (!is.null(pr$retry_after) && is.finite(pr$retry_after)) st$retry_after <- max(st$retry_after, pr$retry_after)
    if (!is.null(job$batch_ids) && identical(pr$status, "ok")) {
      got <- names(pr$items)
      for (id in got) write_rec(job, id, "ok", pr$items[[id]], pr, text, lat)
      tick(length(got), TRUE)
      miss <- setdiff(job$batch_ids, got)
      if (length(miss)) st$retry <- c(st$retry, job$split(miss))
      st$fatal <- 0
      return(invisible())
    }
    if (identical(pr$status, "ok")) {
      write_rec(job, job$item_id, "ok", pr$result, pr, text, lat)
      st$latency <- c(st$latency, lat)
      st$fatal <- 0
      tick(1, TRUE)
      return(invisible())
    }
    if (identical(pr$status, "truncated")) {
      if (job$max_tokens >= max_tokens_cap) pr$retryable <- FALSE
      job$max_tokens <- min(job$max_tokens * 2, max_tokens_cap)
    }
    if (identical(pr$status, "connection_error")) {
      st$conn_fail <- st$conn_fail + 1
      st$fatal_msgs <- c(st$fatal_msgs, paste0("connection_error: ", substr(pr$error %||% "", 1, 200)))
      st$fatal_model <- job$model
    }
    job$attempts <- job$attempts + 1
    if (isTRUE(pr$retryable) && job$attempts < max_attempts) {
      job$last <- list(status = pr$status, error = pr$error, raw = text, pr = pr)
      st$retry <- c(st$retry, list(job))
      return(invisible())
    }
    if (!isTRUE(pr$retryable)) {
      st$fatal <- st$fatal + 1
      st$fatal_msgs <- c(st$fatal_msgs, paste0(pr$status, ": ", substr(pr$error %||% "", 1, 300)))
      st$fatal_model <- job$model
    }
    ids <- job$batch_ids %||% job$item_id
    for (id in ids) write_rec(job, id, pr$status, NULL, pr, text, lat)
    tick(length(ids), FALSE)
  }

  add_job <- function(pool, job) {
    req <- job$make_request(job$max_tokens)
    h <- curl::new_handle(url = req$url)
    curl::handle_setopt(h, copypostfields = enc2utf8(req$body), timeout = job$model$timeout,
                        connecttimeout = 15, nosignal = TRUE)
    curl::handle_setheaders(h, .list = as.list(req$headers))
    t_start <- Sys.time()
    curl::multi_add(h, pool = pool,
      done = function(res) {
        tryCatch({
          txt <- rawToChar(res$content); Encoding(txt) <- "UTF-8"
          hdrs <- tryCatch(curl::parse_headers_list(res$headers), error = function(e) NULL)
          on_result(job, res$status_code, txt, hdrs, t_start)
        }, error = function(e) warning("result handler error: ", conditionMessage(e), call. = FALSE))
      },
      fail = function(msg) {
        tryCatch(on_result(job, 0L, msg, NULL, t_start),
                 error = function(e) warning("failure handler error: ", conditionMessage(e), call. = FALSE))
      })
  }

  pending <- jobs
  round <- 0
  aborted <- FALSE
  while (length(pending) && !aborted) {
    round <- round + 1
    if (round > 1) {
      delay <- min(60, max(st$retry_after, 2^(round - 1)))
      lc_msg(sprintf("\n[%s] retrying %d request(s) in %ss", label, length(pending), delay), verbose = verbose)
      Sys.sleep(delay)
      st$retry_after <- 0
    }
    st$retry <- list()
    idx <- split(seq_along(pending), ceiling(seq_along(pending) / wave_size))
    for (w in idx) {
      wave_t0 <- Sys.time()
      pool <- curl::new_pool(total_con = concurrency, host_con = max(1L, as.integer(host_con)), multiplex = FALSE)
      for (j in pending[w]) add_job(pool, j)
      curl::multi_run(pool = pool)
      if (st$n_ok == 0 && (st$fatal >= min(abort_after, length(jobs)) || st$conn_fail >= min(abort_after, length(jobs)))) {
        st$fatal <- max(st$fatal, st$conn_fail)
        aborted <- TRUE
        break
      }
      if (!is.null(rpm) && is.finite(rpm)) {
        need <- length(w) / rpm * 60
        el <- as.numeric(difftime(Sys.time(), wave_t0, units = "secs"))
        if (el < need) Sys.sleep(need - el)
      }
    }
    pending <- st$retry
    if (round >= max_attempts + 1) break
  }
  # anything still pending has exhausted its attempts
  for (job in pending) {
    ids <- job$batch_ids %||% job$item_id
    for (id in ids) write_rec(job, id, job$last$status %||% "failed", NULL, job$last$pr, job$last$raw)
    st$n_fail <- st$n_fail + length(ids)
  }
  for (cc in unique(lapply(jobs, function(j) j$cache))) cc$close()
  if (verbose) { progress_line(paste0("[", label, "]"), st$done, total, t0, st$n_fail); cat("\n", file = stderr()) }
  if (aborted) {
    msgs <- unique(st$fatal_msgs)
    stopf(paste0("Stopped model '%s': the first %d requests all failed without a successful response.\n",
                 "First error(s):\n  %s\n%s"),
          label, st$fatal, paste(utils::head(msgs, 3), collapse = "\n  "), abort_hint(msgs, st$fatal_model))
  }
  list(n_ok = st$n_ok, n_fail = st$n_fail, gpu = st$gpu,
       seconds = as.numeric(difftime(Sys.time(), t0, units = "secs")),
       tokens_in = st$tokens_in, tokens_out = st$tokens_out,
       median_latency = if (length(st$latency)) stats::median(st$latency) else NA)
}

abort_hint <- function(msgs, model) {
  m <- tolower(paste(msgs, collapse = " "))
  if (grepl("connection_error", m))
    return(sprintf("Hint: nothing answered at %s. Is the server running and the port right?", model$chat_url))
  if (grepl("not_found", m)) return("Hint: the model id may be wrong. See list_server_models().")
  if (grepl("auth", m)) return("Hint: check the API key.")
  if (grepl("too_long", m)) return("Hint: input exceeds the context window; use long_text = 'chunk' or load a longer context.")
  if (grepl("no_vision", m)) return("Hint: this model does not accept images.")
  if (grepl("schema|response_format|json", m))
    return("Hint: the server may not support this structured-output mode; try llm_model(..., structured = 'json_object') or 'prompt'.")
  ""
}
