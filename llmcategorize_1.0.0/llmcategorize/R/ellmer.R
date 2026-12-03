# ellmer backend: any provider ellmer supports (Azure, Bedrock, Vertex, Databricks, ...)
#
# Sampling settings (temperature, seed) are configured on the ellmer chat
# itself, e.g. ellmer::chat_azure_openai(..., params = ellmer::params(temperature = 0.7)).

ellmer_row_to_list <- function(res, i) {
  row <- res[i, , drop = FALSE]
  js <- jsonlite::toJSON(row, dataframe = "rows", auto_unbox = TRUE, na = "null", null = "null")
  out <- jsonlite::fromJSON(js, simplifyVector = FALSE)
  if (is.list(out) && length(out) == 1 && is.null(names(out))) out <- out[[1]]
  out
}

run_ellmer_jobs <- function(jobs, task, concurrency = 8, verbose = TRUE, wave_size = 200) {
  if (!length(jobs)) return(list(n_ok = 0, n_fail = 0, seconds = 0, gpu = numeric()))
  if (!requireNamespace("ellmer", quietly = TRUE)) stopf("The ellmer package is needed for provider = 'ellmer'.")
  m <- jobs[[1]]$model
  t0 <- Sys.time(); n_ok <- 0; n_fail <- 0
  type <- ellmer::type_from_schema(text = as.character(to_json(jobs[[1]]$schema)))
  for (rr in split(jobs, vapply(jobs, function(j) j$run, 1))) {
    waves <- split(rr, ceiling(seq_along(rr) / wave_size))
    for (w in waves) {
      chat <- if (is.function(m$chat)) m$chat() else m$chat$clone()
      chat$set_system_prompt(w[[1]]$system)
      prompts <- lapply(w, function(j) {
        if (length(j$images)) c(list(j$msg), lapply(j$images, ellmer::content_image_file)) else j$msg
      })
      res <- tryCatch(
        ellmer::parallel_chat_structured(chat, prompts, type = type, max_active = concurrency,
                                         rpm = m$rpm %||% 500, on_error = "continue"),
        error = function(e) tryCatch(
          ellmer::parallel_chat_structured(chat, prompts, type = type, max_active = concurrency),
          error = function(e2) e2))
      for (k in seq_along(w)) {
        j <- w[[k]]
        rec <- list(id = j$item_id, run = j$run, chunk = j$chunk, model = m$name, time = now_iso(),
                    text_hash = unname(j$text_hash[j$item_id]), attempts = 1)
        if (inherits(res, "error")) {
          rec$status <- "ellmer_error"; rec$error <- conditionMessage(res)
        } else {
          p <- tryCatch(ellmer_row_to_list(res, k), error = function(e) NULL)
          nr <- if (is.null(p)) list(ok = FALSE, error = "no structured result") else normalize_result(p, task)
          if (isTRUE(nr$ok)) { rec$status <- "ok"; rec$result <- nr$result } else { rec$status <- "invalid_output"; rec$error <- nr$error }
        }
        j$cache$write(compact(rec))
        if (identical(rec$status, "ok")) n_ok <- n_ok + 1 else n_fail <- n_fail + 1
      }
      if (verbose) progress_line(paste0("[", m$name, "]"), n_ok + n_fail, length(jobs), t0, n_fail)
    }
  }
  for (cc in unique(lapply(jobs, function(j) j$cache))) cc$close()
  if (verbose) cat("\n", file = stderr())
  list(n_ok = n_ok, n_fail = n_fail, seconds = as.numeric(difftime(Sys.time(), t0, units = "secs")), gpu = numeric())
}
