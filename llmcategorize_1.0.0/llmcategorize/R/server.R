# Server detection, model metadata, LM Studio management, capability checks --

http_call <- function(url, body = NULL, headers = c(), timeout = 5) {
  h <- curl::new_handle()
  curl::handle_setopt(h, timeout = timeout, connecttimeout = min(timeout, 3), nosignal = TRUE)
  if (!is.null(body)) {
    curl::handle_setopt(h, copypostfields = enc2utf8(if (is.character(body)) body else as.character(to_json(body))))
    headers <- c(headers, `Content-Type` = "application/json; charset=utf-8")
  }
  if (length(headers)) curl::handle_setheaders(h, .list = as.list(headers))
  r <- tryCatch(curl::curl_fetch_memory(url, handle = h), error = function(e) NULL)
  if (is.null(r)) return(list(status = 0L, text = "", json = NULL))
  txt <- rawToChar(r$content); Encoding(txt) <- "UTF-8"
  list(status = r$status_code, text = txt, json = safe_from_json(txt))
}

auth_headers <- function(api_key) {
  if (!is.null(api_key) && nzchar(api_key)) c(Authorization = paste("Bearer", api_key)) else c()
}

empty_models_df <- function() {
  data.frame(id = character(), type = character(), loaded = logical(), vision = logical(),
             context_length = numeric(), max_context_length = numeric(), parallel = numeric(),
             size_gb = numeric(), params = character(), instance_id = character(),
             stringsAsFactors = FALSE)
}

#' Detect what kind of LLM server is running at an address
#'
#' Probes LM Studio (native v1 and v0 REST APIs), Ollama, llama.cpp server,
#' vLLM and generic OpenAI-compatible servers. Returns the server type and a
#' table of models with what the server reports about them (loaded, vision,
#' context length, parallel slots, size).
#' @param x An [llm_model()] or a URL. Default: LM Studio on this computer.
#' @param api_key Optional bearer token (LM Studio API tokens, vLLM keys).
#' @param timeout Seconds to wait for each probe.
#' @export
detect_server <- function(x = "http://localhost:1234", api_key = NULL, timeout = 3) {
  if (inherits(x, "llm_model")) {
    root <- x$root_url; api_key <- x$api_key; prov <- x$provider
  } else {
    prov <- guess_provider(x); root <- normalize_urls(x, prov)$root
  }
  out <- list(type = prov, root = root, reachable = NA, version = NULL, slots = NA_real_,
              models = empty_models_df())
  if (prov %in% c("openai", "anthropic", "gemini", "openrouter", "ellmer")) return(out)
  hd <- auth_headers(api_key)

  r <- http_call(paste0(root, "/api/v1/models"), headers = hd, timeout = timeout)
  if (r$status == 200 && is.list(r$json$models)) {
    out$type <- "lmstudio"; out$api <- "v1"; out$reachable <- TRUE
    rows <- lapply(r$json$models, function(m) {
      li <- m$loaded_instances %||% list()
      cfg <- if (length(li)) li[[1]]$config %||% list() else list()
      data.frame(id = m$key %||% NA_character_, type = m$type %||% NA_character_,
                 loaded = length(li) > 0, vision = isTRUE(m$capabilities$vision),
                 context_length = as_num(cfg$context_length), max_context_length = as_num(m$max_context_length),
                 parallel = as_num(cfg$parallel), size_gb = as_num(m$size_bytes) / 1e9,
                 params = as_cell(m$params_string), instance_id = if (length(li)) as_cell(li[[1]]$id) else NA_character_,
                 stringsAsFactors = FALSE)
    })
    if (length(rows)) out$models <- do.call(rbind, rows)
    v <- lms_version(); if (!is.null(v)) out$version <- v
    return(out)
  }
  r <- http_call(paste0(root, "/api/v0/models"), headers = hd, timeout = timeout)
  if (r$status == 200 && is.list(r$json$data)) {
    out$type <- "lmstudio"; out$api <- "v0"; out$reachable <- TRUE
    rows <- lapply(r$json$data, function(m) {
      data.frame(id = m$id, type = m$type %||% NA_character_, loaded = identical(m$state, "loaded"),
                 vision = identical(m$type, "vlm"), context_length = as_num(m$loaded_context_length),
                 max_context_length = as_num(m$max_context_length), parallel = NA_real_, size_gb = NA_real_,
                 params = NA_character_, instance_id = m$id, stringsAsFactors = FALSE)
    })
    if (length(rows)) out$models <- do.call(rbind, rows)
    return(out)
  }
  r <- http_call(paste0(root, "/api/version"), headers = hd, timeout = timeout)
  if (r$status == 200 && !is.null(r$json$version)) {
    out$type <- "ollama"; out$version <- r$json$version; out$reachable <- TRUE
    tags <- http_call(paste0(root, "/api/tags"), headers = hd, timeout = timeout)$json$models %||% list()
    ps <- http_call(paste0(root, "/api/ps"), headers = hd, timeout = timeout)$json$models %||% list()
    loaded <- vapply(ps, function(m) m$name %||% "", character(1))
    rows <- lapply(tags, function(m) data.frame(
      id = m$name, type = "llm", loaded = m$name %in% loaded, vision = NA, context_length = NA_real_,
      max_context_length = NA_real_, parallel = NA_real_, size_gb = as_num(m$size) / 1e9,
      params = as_cell(m$details$parameter_size), instance_id = m$name, stringsAsFactors = FALSE))
    if (length(rows)) out$models <- do.call(rbind, rows)
    return(out)
  }
  r <- http_call(paste0(root, "/props"), headers = hd, timeout = timeout)
  if (r$status == 200 && !is.null(r$json$total_slots %||% r$json$default_generation_settings)) {
    out$type <- "llamacpp"; out$reachable <- TRUE
    out$slots <- as_num(r$json$total_slots)
    out$version <- as_cell(r$json$build_info)
    id <- as_cell(r$json$model_alias %||% basename(r$json$model_path %||% "model"))
    out$models <- data.frame(id = id, type = "llm", loaded = TRUE, vision = isTRUE(r$json$modalities$vision),
                             context_length = as_num(r$json$default_generation_settings$n_ctx),
                             max_context_length = NA_real_, parallel = out$slots, size_gb = NA_real_,
                             params = NA_character_, instance_id = id, stringsAsFactors = FALSE)
    return(out)
  }
  r <- http_call(paste0(root, "/version"), headers = hd, timeout = timeout)
  if (r$status == 200 && !is.null(r$json$version)) { out$type <- "vllm"; out$version <- r$json$version }
  r <- http_call(paste0(root, "/v1/models"), headers = hd, timeout = timeout)
  if (r$status == 200 && is.list(r$json$data)) {
    out$reachable <- TRUE
    if (out$type %in% c("auto", "openai_compatible", "lmstudio", "ollama", "llamacpp")) out$type <- out$type
    ids <- vapply(r$json$data, function(m) m$id %||% NA_character_, character(1))
    mx <- vapply(r$json$data, function(m) as_num(m$max_model_len), numeric(1))
    out$models <- data.frame(id = ids, type = "llm", loaded = TRUE, vision = NA, context_length = mx,
                             max_context_length = mx, parallel = NA_real_, size_gb = NA_real_,
                             params = NA_character_, instance_id = ids, stringsAsFactors = FALSE)
    return(out)
  }
  out$reachable <- FALSE
  out
}

#' List models a local server knows about
#' @inheritParams detect_server
#' @export
list_server_models <- function(x = "http://localhost:1234", api_key = NULL) detect_server(x, api_key)$models

# LM Studio CLI --------------------------------------------------------------

lms_path <- function() {
  p <- Sys.which("lms")
  if (nzchar(p)) return(unname(p))
  win <- .Platform$OS.type == "windows"
  home <- Sys.getenv(if (win) "USERPROFILE" else "HOME")
  cand <- file.path(home, ".lmstudio", "bin", if (win) "lms.exe" else "lms")
  if (file.exists(cand)) cand else ""
}

#' LM Studio command-line helpers
#'
#' Thin wrappers around LM Studio's `lms` CLI (installed with LM Studio).
#' `lms_load()` sets GPU offload, context length and parallel request slots;
#' [llm_categorize()] uses it when `manage_models` is on.
#' @param model Model key (see `lms_ls()`).
#' @param gpu GPU offload: `"max"`, `"off"`, or a fraction 0-1.
#' @param context_length Context window (tokens), shared by parallel slots.
#' @param parallel Max concurrent predictions (LM Studio 0.4+).
#' @param ttl Seconds of inactivity before LM Studio unloads the model.
#' @param identifier Name to give the loaded instance.
#' @param estimate_only Only print a memory estimate.
#' @param verbose Print progress and messages.
#' @name lms
#' @export
lms_available <- function() nzchar(lms_path())

#' @rdname lms
#' @export
lms_version <- function() {
  p <- lms_path(); if (!nzchar(p)) return(NULL)
  out <- run_cmd(p, "version", timeout = 10)
  if (is.null(out)) NULL else paste(out, collapse = " ")
}

lms_json <- function(args) {
  p <- lms_path(); if (!nzchar(p)) return(NULL)
  out <- run_cmd(p, args, timeout = 30)
  if (is.null(out)) return(NULL)
  tryCatch(jsonlite::fromJSON(paste(out, collapse = "\n"), simplifyVector = TRUE), error = function(e) NULL)
}

#' @rdname lms
#' @export
lms_ps <- function() lms_json(c("ps", "--json"))

#' @rdname lms
#' @export
lms_ls <- function() lms_json(c("ls", "--json"))

#' @rdname lms
#' @export
lms_load <- function(model, gpu = "max", context_length = NULL, parallel = NULL, ttl = NULL,
                     identifier = NULL, estimate_only = FALSE, verbose = TRUE) {
  p <- lms_path()
  if (!nzchar(p)) stopf("LM Studio's `lms` CLI was not found. Open LM Studio once, or add ~/.lmstudio/bin to PATH.")
  args <- c("load", shQuote(model), "--gpu", as.character(gpu))
  if (!is.null(context_length)) args <- c(args, "--context-length", as.integer(context_length))
  if (!is.null(parallel)) args <- c(args, "--parallel", as.integer(parallel))
  if (!is.null(ttl)) args <- c(args, "--ttl", as.integer(ttl))
  if (!is.null(identifier)) args <- c(args, "--identifier", shQuote(identifier))
  if (estimate_only) args <- c(args, "--estimate-only") else args <- c(args, "-y")
  lc_msg("$ lms ", paste(args, collapse = " "), verbose = verbose)
  out <- suppressWarnings(system2(p, args, stdout = TRUE, stderr = TRUE, timeout = 900))
  status <- attr(out, "status") %||% 0
  if (status != 0) stopf("lms load failed:\n%s", paste(utils::tail(out, 10), collapse = "\n"))
  invisible(out)
}

#' @rdname lms
#' @export
lms_unload <- function(model = NULL, verbose = TRUE) {
  p <- lms_path(); if (!nzchar(p)) return(invisible(NULL))
  args <- if (is.null(model)) c("unload", "--all") else c("unload", shQuote(model))
  lc_msg("$ lms ", paste(args, collapse = " "), verbose = verbose)
  invisible(suppressWarnings(system2(p, args, stdout = TRUE, stderr = TRUE, timeout = 120)))
}

# Load via the REST API when the CLI is unavailable (LM Studio 0.4+).
lmstudio_rest_load <- function(m, context_length = NULL) {
  body <- compact(list(model = m$model, context_length = context_length, echo_load_config = TRUE))
  r <- http_call(paste0(m$root_url, "/api/v1/models/load"), body = body, headers = auth_headers(m$api_key), timeout = 900)
  if (r$status != 200) stopf("LM Studio REST load failed (%s): %s", r$status, substr(r$text, 1, 300))
  invisible(r$json)
}

# Capability checks ----------------------------------------------------------

.probe_png <- list(
  red = "iVBORw0KGgoAAAANSUhEUgAAAGAAAABgCAIAAABt+uBvAAAAjklEQVR42u3QMQ0AAAgDsCmZf1GIwQEnV5MqaKblEAWCBAkSJEiQIEEIEiRIkCBBggQhSJAgQYIECRKEIEGCBAkSJEiQIAQJEiRIkCBBghAkSJAgQYIECUKQIEGCBAkSJEgQggQJEiRIkCBBCBIkSJAgQYIEIUiQIEGCBAkSJAhBggQJEiRIkCAECRL0ZwExxmJK9neM1AAAAABJRU5ErkJggg==",
  blue = "iVBORw0KGgoAAAANSUhEUgAAAGAAAABgCAIAAABt+uBvAAAAj0lEQVR42u3QMQ0AAAgDsClBCf5VIAYHnFxNqqCpHg5RIEiQIEGCBAkShCBBggQJEiRIEIIECRIkSJAgQQgSJEiQIEGCBAlCkCBBggQJEiQIQYIECRIkSJAgBAkSJEiQIEGCBCFIkCBBggQJEoQgQYIECRIkSBCCBAkSJEiQIEGCECRIkCBBggQJQpAgQX8WpHSahvNDgd4AAAAASUVORK5CYII="
)

probe_request <- function(m, mode, system, user, schema, images = character(), logprobs = FALSE) {
  m2 <- m; m2$resolved$structured <- mode; m2$resolved$logprobs <- logprobs
  mt <- 400
  for (attempt in 1:5) {
    req <- build_request(m2, system, user, schema, max_tokens = mt, temperature = 0, seed = 1, images = images)
    r <- http_call(req$url, body = req$body, headers = req$headers, timeout = min(m$timeout, 180))
    fin <- r$json$choices[[1]]$finish_reason %||% r$json$stop_reason %||% ""
    if (r$status == 200 && fin %in% c("length", "max_tokens") && mt < 6400) { mt <- mt * 4; next }
    if (!(r$status %in% c(408, 429, 500, 502, 503, 504, 529))) break
    Sys.sleep(min(10, 2^(attempt - 1)))
  }
  list(status = r$status, text = r$text, json = r$json)
}

probe_answer <- function(m, r, allowed) {
  if (r$status != 200) return(NA_character_)
  t <- list(type = "single", codebook = data.frame(label = allowed, code = NA, stringsAsFactors = FALSE),
            unclear = FALSE, unclear_label = "Unclear", evidence = FALSE)
  pr <- tryCatch(parse_response(m, 200, r$text, structure(t, class = "llm_task")), error = function(e) NULL)
  if (is.null(pr) || !identical(pr$status, "ok")) return(NA_character_)
  pr$result$label
}

#' Check what a model can do before a run
#'
#' Combines server metadata (LM Studio capabilities, Ollama `/api/show`,
#' llama.cpp `/props`) with small live probes: which structured-output mode
#' works, whether log-probabilities are returned, and whether the model really
#' reads images (two tiny colored images it must name correctly).
#' @param model An [llm_model()].
#' @param vision Require image input: `TRUE` stops with an explanation if the
#'   model can't read images; `"check"` reports without stopping.
#' @param probe Run live probes (otherwise metadata only).
#' @param verbose Print progress and messages.
#' @return The model, with `$resolved` filled in (invisibly), after printing a summary.
#' @export
check_model <- function(model, vision = FALSE, probe = TRUE, verbose = TRUE) {
  m <- model
  assert_endpoint_allowed(m)
  key <- hash_obj(list(m$provider, m$chat_url, m$model, m$structured, m$logprobs, vision, probe))
  cached <- .lc_env$caps[[key]]
  if (!is.null(cached)) { m$resolved <- cached; return(invisible(m)) }
  res <- list(model = m$model)

  if (m$provider == "ellmer") {
    res$structured <- "ellmer"; res$logprobs <- FALSE; res$vision <- if (isTRUE(vision)) TRUE else NA
    m$resolved <- res
    return(invisible(m))
  }
  srv <- if (m$provider %in% .local_providers || m$provider == "openai_compatible") detect_server(m) else NULL
  if (!is.null(srv) && identical(srv$reachable, FALSE))
    stopf("No LLM server answered at %s (model '%s'). Start the server (LM Studio: Developer tab > Start server) or fix base_url.",
          m$root_url, m$name)
  res$server_type <- srv$type %||% m$provider
  mrow <- NULL
  if (!is.null(srv) && nrow(srv$models)) {
    mods <- srv$models
    if (is.null(m$model)) {
      ld <- mods[mods$loaded & mods$type %in% c("llm", "vlm", NA), , drop = FALSE]
      if (!nrow(ld)) stopf("No model is loaded on %s and llm_model(model = ...) was not given. Loaded models: none. Available: %s",
                           m$root_url, paste(utils::head(mods$id, 10), collapse = ", "))
      m$model <- ld$instance_id[1] %||% ld$id[1]
      res$model <- m$model
      lc_msg("Using loaded model '", m$model, "' for ", m$name, ".", verbose = verbose)
    }
    hit <- mods[mods$id == m$model | mods$instance_id %in% m$model, , drop = FALSE]
    if (nrow(hit)) mrow <- hit[1, ]
  }
  if (!is.null(mrow)) {
    res$loaded <- mrow$loaded; res$size_gb <- mrow$size_gb; res$params <- mrow$params
    res$context_length <- mrow$context_length %||% NA
    res$max_context_length <- mrow$max_context_length
    res$parallel <- mrow$parallel
    res$vision_meta <- mrow$vision
  }
  if (identical(res$server_type, "ollama") && !is.null(m$model)) {
    sh <- http_call(paste0(m$root_url, "/api/show"), body = list(model = m$model), timeout = 10)$json
    if (!is.null(sh)) {
      res$vision_meta <- "vision" %in% unlist(sh$capabilities)
      arch <- sh$model_info[["general.architecture"]]
      if (!is.null(arch)) res$max_context_length <- as_num(sh$model_info[[paste0(arch, ".context_length")]])
    }
  }
  if (identical(res$server_type, "llamacpp")) res$parallel <- srv$slots
  res$context_length <- m$context_length %||% res$context_length %||% res$max_context_length %||% NA

  sys <- "You answer questions. Reply only with JSON matching the schema {\"label\": one of the allowed answers}."
  sch <- list(type = "object", properties = list(label = list(type = "string", enum = list("yes", "no"))),
              required = list("label"), additionalProperties = FALSE)
  if (probe && m$structured == "auto") {
    modes <- if (m$provider == "anthropic") c("json_schema", "tool", "prompt") else c("json_schema", "json_object", "tool", "prompt")
    res$structured <- NA_character_
    for (md in modes) {
      r <- probe_request(m, md, paste(sys, if (md %in% c("json_object", "prompt")) to_json(sch) else ""),
                         "Is ice colder than boiling water? Answer yes or no.", sch)
      a <- probe_answer(m, r, c("yes", "no"))
      if (!is.na(a)) { res$structured <- md; break }
      if (r$status %in% c(401, 403, 404)) stopf("Model '%s' check failed (HTTP %s): %s", m$name, r$status, substr(r$text, 1, 300))
      if (r$status == 0) stopf("Model '%s' did not respond at %s.", m$name, m$chat_url)
    }
    if (is.na(res$structured)) stopf("Model '%s' did not return usable JSON in any structured-output mode.", m$name)
  } else res$structured <- if (m$structured == "auto") "json_schema" else m$structured

  if (probe && (identical(m$logprobs, "auto") || isTRUE(m$logprobs)) &&
      !(m$provider %in% c("anthropic")) && !is_openai_reasoning_model(m)) {
    r <- probe_request(m, res$structured, sys, "Is ice colder than boiling water?", sch, logprobs = TRUE)
    has <- r$status == 200 && length(r$json$choices[[1]]$logprobs$content) > 0
    res$logprobs <- has
    if (isTRUE(m$logprobs) && !has)
      lc_msg("Note: ", m$name, " did not return log-probabilities; probability-based options will fall back to self-reported confidence.", verbose = verbose)
  } else res$logprobs <- FALSE

  if (!isFALSE(vision)) {
    if (probe) {
      dir <- tempfile("probe"); dir.create(dir)
      ok <- vapply(names(.probe_png), function(col) {
        f <- file.path(dir, paste0(col, ".png"))
        writeBin(jsonlite::base64_dec(.probe_png[[col]]), f)
        allowed <- c("red", "green", "blue", "yellow", "black", "white")
        sch2 <- sch; sch2$properties$label$enum <- as.list(allowed)
        r <- probe_request(m, res$structured, paste("You describe images.", if (res$structured %in% c("json_object", "prompt")) to_json(sch2) else ""),
                           "What single color fills this image? Answer with one color name.", sch2, images = f)
        identical(probe_answer(m, r, allowed), col)
      }, logical(1))
      res$vision <- all(ok)
      res$vision_source <- "probe"
    } else {
      res$vision <- isTRUE(res$vision_meta); res$vision_source <- "metadata"
    }
    if (isTRUE(vision) && !isTRUE(res$vision)) {
      meta <- if (is.null(res$vision_meta) || is.na(res$vision_meta)) "the server does not report vision support"
              else if (isTRUE(res$vision_meta)) "the server lists it as vision-capable" else "the server lists it as text-only"
      stopf(paste0("Model '%s' can't be used for image input: %s, and it %s the image test.\n",
                   "Use a vision model (e.g. Qwen-VL, Gemma 3/4, Llama 3.2 Vision, GPT-4o, Claude), or read the files with ocr = \"tesseract\"."),
            m$name, meta, if (probe) "failed" else "was not given")
    }
  }
  .lc_env$caps[[key]] <- res
  m$resolved <- res
  if (verbose) {
    lc_msg(sprintf("Checked %s: structured=%s, logprobs=%s%s, context=%s%s", m$name, res$structured,
                   format(res$logprobs), if (!is.null(res$vision)) paste0(", vision=", res$vision) else "",
                   format(res$context_length), if (!is.null(res$parallel) && !is.na(res$parallel)) paste0(", parallel slots=", res$parallel) else ""))
  }
  invisible(m)
}

#' Check that local OCR is available
#' @param lang Tesseract language code(s), e.g. `"eng"`.
#' @param stop_on_fail Stop with an explanation (otherwise return `FALSE`).
#' @export
check_ocr <- function(lang = "eng", stop_on_fail = TRUE) {
  msg <- NULL
  if (!requireNamespace("tesseract", quietly = TRUE)) msg <- "the R package 'tesseract' is not installed (install.packages('tesseract'))"
  else if (!all(strsplit(lang, "\\+")[[1]] %in% tesseract::tesseract_info()$available))
    msg <- sprintf("tesseract language data '%s' is missing (tesseract::tesseract_download('%s'))", lang, lang)
  if (!is.null(msg)) { if (stop_on_fail) stopf("OCR is not available: %s.", msg); return(FALSE) }
  TRUE
}
