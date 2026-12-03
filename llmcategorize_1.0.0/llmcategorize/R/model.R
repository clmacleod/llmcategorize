# Model / endpoint configuration ----------------------------------------------

.provider_defaults <- list(
  lmstudio          = list(base = "http://localhost:1234",  key_env = "LMSTUDIO_API_KEY"),
  ollama            = list(base = "http://localhost:11434", key_env = "OLLAMA_API_KEY"),
  llamacpp          = list(base = "http://localhost:8080",  key_env = "LLAMACPP_API_KEY"),
  vllm              = list(base = "http://localhost:8000",  key_env = "VLLM_API_KEY"),
  openai            = list(base = "https://api.openai.com", key_env = "OPENAI_API_KEY"),
  anthropic         = list(base = "https://api.anthropic.com", key_env = "ANTHROPIC_API_KEY"),
  gemini            = list(base = "https://generativelanguage.googleapis.com/v1beta/openai",
                           key_env = c("GEMINI_API_KEY", "GOOGLE_API_KEY")),
  openrouter        = list(base = "https://openrouter.ai/api", key_env = "OPENROUTER_API_KEY"),
  openai_compatible = list(base = NULL, key_env = "OPENAI_API_KEY"),
  ellmer            = list(base = NULL, key_env = NULL)
)

.local_providers <- c("lmstudio", "ollama", "llamacpp", "vllm")

#' Describe one model endpoint
#'
#' Creates a model specification used by [llm_categorize()],
#' [llm_discover_themes()] and the helper functions. Nothing is contacted until
#' the model is used (or [check_model()] is called).
#'
#' @param model Model identifier as the server knows it (e.g. `"gemma-3-12b-it"`,
#'   `"qwen2.5:14b"`, `"gpt-4o-mini"`, `"claude-sonnet-5-5"`). For LM Studio,
#'   `NULL` uses the currently loaded model.
#' @param provider One of `"auto"`, `"lmstudio"`, `"ollama"`, `"llamacpp"`,
#'   `"vllm"`, `"openai"`, `"anthropic"`, `"gemini"`, `"openrouter"`,
#'   `"openai_compatible"` or `"ellmer"`. `"auto"` guesses from `base_url`
#'   (port 1234 = LM Studio, 11434 = Ollama, ...) and defaults to LM Studio.
#' @param base_url Server address. Accepts the root (`http://localhost:1234`),
#'   the `/v1` URL, or the full `/v1/chat/completions` URL.
#' @param api_key API key. Defaults to the provider's usual environment
#'   variable (e.g. `OPENAI_API_KEY`). Never written to disk by this package.
#' @param temperature,top_p,seed Sampling settings. `NULL` lets
#'   [llm_categorize()] choose (0 for single runs, 0.7 when repeating runs).
#' @param max_tokens Output token budget per request. Raised automatically if a
#'   response is cut off.
#' @param structured How to force structured output: `"auto"` (probe and pick
#'   the best the server supports), `"json_schema"`, `"json_object"`,
#'   `"tool"` (forced function/tool call) or `"prompt"` (schema in the prompt,
#'   JSON parsed from the reply).
#' @param logprobs Request token log-probabilities (used for probability-based
#'   confidence and aggregation). `"auto"` turns it on if a probe succeeds.
#' @param top_logprobs Number of alternative tokens to return with log-probabilities.
#' @param concurrency Requests in flight for this model: `"auto"` (from
#'   hardware/server detection), `"tune"` (benchmark), or a number.
#' @param rpm Optional requests-per-minute cap (cloud rate limits).
#' @param timeout Seconds before a single request is abandoned.
#' @param headers Extra HTTP headers (e.g. `list("api-key" = ...)` for Azure).
#' @param params Extra fields merged into every request body (e.g.
#'   `list(ttl = 600)` for LM Studio JIT loading, `list(reasoning_effort = "low")`).
#' @param name Short label used in output columns. Defaults to the model id.
#' @param weight Vote weight in weighted aggregation.
#' @param n_runs Optional per-model override of the number of repeated runs.
#' @param allow_remote Privacy guard. `FALSE` (default) only allows this
#'   computer (localhost); `"lan"` also allows private network addresses
#'   (e.g. a lab server at 192.168.x.x); `TRUE` allows any endpoint, including
#'   cloud APIs. Set globally with `options(llmcategorize.allow_remote = ...)`.
#' @param chat For `provider = "ellmer"`: an ellmer Chat object or a function
#'   returning one (e.g. `function() ellmer::chat_azure_openai(...)`).
#' @param api_version Anthropic API version header. The newest version
#'   (`"2026-10-21"`, default) does not accept `temperature`; use
#'   `"2023-06-01"` if you need temperature control for repeated runs.
#' @param context_length Override the context window used for long-text
#'   chunking (otherwise read from the server when possible).
#' @param lms_load Optional list of LM Studio load settings used when the
#'   package loads this model itself, e.g. `list(gpu = "max", context_length = 16384, parallel = 8)`.
#' @return An object of class `llm_model`.
#' @export
llm_model <- function(model = NULL,
                      provider = "auto",
                      base_url = NULL,
                      api_key = NULL,
                      temperature = NULL,
                      top_p = NULL,
                      seed = NULL,
                      max_tokens = 1024,
                      structured = c("auto", "json_schema", "json_object", "tool", "prompt"),
                      logprobs = FALSE,
                      top_logprobs = 5,
                      concurrency = "auto",
                      rpm = NULL,
                      timeout = 600,
                      headers = list(),
                      params = list(),
                      name = NULL,
                      weight = 1,
                      n_runs = NULL,
                      allow_remote = getOption("llmcategorize.allow_remote", FALSE),
                      chat = NULL,
                      api_version = NULL,
                      context_length = NULL,
                      lms_load = list()) {
  structured <- match.arg(structured)
  if (!is.null(chat)) provider <- "ellmer"
  provider <- match.arg(provider, c("auto", names(.provider_defaults)))
  if (provider == "auto") provider <- guess_provider(base_url)
  defaults <- .provider_defaults[[provider]]

  if (provider == "ellmer") {
    if (is.null(chat)) stopf("provider = 'ellmer' needs `chat` (an ellmer Chat object or a function returning one).")
    if (!requireNamespace("ellmer", quietly = TRUE)) stopf("The ellmer package is not installed.")
    base_url <- base_url %||% ellmer_base_url(chat)
  }
  base_url <- base_url %||% defaults$base
  if (is.null(base_url) && provider != "ellmer")
    stopf("`base_url` is required for provider '%s'.", provider)

  urls <- normalize_urls(base_url, provider)

  if (is.null(api_key) && length(defaults$key_env)) {
    for (ev in defaults$key_env) {
      v <- Sys.getenv(ev, "")
      if (nzchar(v)) { api_key <- v; break }
    }
  }
  if (provider %in% c("openai", "anthropic", "gemini", "openrouter") && is.null(api_key))
    stopf("No API key for provider '%s'. Set %s or pass api_key.", provider,
          paste(defaults$key_env, collapse = " or "))

  if (provider == "anthropic") api_version <- api_version %||% "2026-10-21"

  m <- structure(list(
    model = model,
    provider = provider,
    base_url = base_url,
    root_url = urls$root,
    chat_url = urls$chat,
    api_key = api_key,
    temperature = temperature,
    top_p = top_p,
    seed = seed,
    max_tokens = max_tokens,
    structured = structured,
    logprobs = logprobs,
    top_logprobs = top_logprobs,
    concurrency = concurrency,
    rpm = rpm,
    timeout = timeout,
    headers = headers,
    params = params,
    name = name %||% (model %||% provider),
    weight = weight,
    n_runs = n_runs,
    allow_remote = allow_remote,
    chat = chat,
    api_version = api_version,
    context_length = context_length,
    lms_load = lms_load,
    resolved = list()   # filled by preflight: structured mode, vision, context, etc.
  ), class = "llm_model")

  assert_endpoint_allowed(m)
  if (provider == "anthropic" && !is.null(seed))
    lc_note_once(paste0("anthropic_seed_", m$name),
                 "Note: the Anthropic API has no seed parameter; `seed` is ignored for ", m$name, ".")
  m
}

#' @export
print.llm_model <- function(x, ...) {
  cat("<llm_model>", x$name, "\n")
  cat("  provider:", x$provider, "\n")
  cat("  endpoint:", x$chat_url %||% "(ellmer)", "\n")
  cat("  model:   ", x$model %||% "(server default / loaded model)", "\n")
  cat("  locality:", endpoint_locality(x$root_url), " (allow_remote = ", format(x$allow_remote), ")\n", sep = "")
  if (length(x$resolved)) {
    r <- x$resolved
    cat("  checked: structured =", r$structured %||% "?", "| vision =", format(r$vision %||% NA),
        "| logprobs =", format(r$logprobs %||% NA), "| context =", r$context_length %||% "?", "\n")
  }
  invisible(x)
}

guess_provider <- function(base_url) {
  if (is.null(base_url)) return("lmstudio")
  u <- tolower(base_url)
  if (grepl("api\\.openai\\.com", u)) return("openai")
  if (grepl("api\\.anthropic\\.com", u)) return("anthropic")
  if (grepl("generativelanguage\\.googleapis\\.com", u)) return("gemini")
  if (grepl("openrouter\\.ai", u)) return("openrouter")
  port <- regmatches(u, regexpr(":[0-9]+", sub("^[a-z]+://", "", u)))
  port <- if (length(port)) sub(":", "", port) else ""
  switch(port, "1234" = "lmstudio", "11434" = "ollama", "8080" = "llamacpp",
         "8000" = "vllm", "openai_compatible")
}

normalize_urls <- function(base_url, provider) {
  if (is.null(base_url)) return(list(root = NULL, chat = NULL))
  u <- sub("/+$", "", base_url)
  if (provider == "anthropic") {
    root <- sub("/v1/messages$|/v1$", "", u)
    return(list(root = root, chat = paste0(root, "/v1/messages")))
  }
  if (grepl("/chat/completions$", u)) {
    chat <- u
    root <- sub("/v1/chat/completions$|/chat/completions$", "", u)
  } else if (grepl("/v1$", u)) {
    chat <- paste0(u, "/chat/completions")
    root <- sub("/v1$", "", u)
  } else if (provider == "gemini" || grepl("/openai$", u)) {
    chat <- paste0(u, "/chat/completions")
    root <- u
  } else {
    chat <- paste0(u, "/v1/chat/completions")
    root <- u
  }
  list(root = root, chat = chat)
}

url_host <- function(url) {
  if (is.null(url)) return("")
  h <- sub("^[a-zA-Z]+://", "", url)
  h <- sub("/.*$", "", h)
  h <- sub("^.*@", "", h)
  if (grepl("^\\[", h)) return(sub("^\\[([^]]+)\\].*$", "\\1", h))
  sub(":[0-9]+$", "", tolower(h))
}

endpoint_locality <- function(url) {
  h <- url_host(url)
  if (!nzchar(h)) return("unknown")
  if (h %in% c("localhost", "127.0.0.1", "::1", "0.0.0.0") || grepl("\\.localhost$", h) ||
      grepl("^127\\.", h)) return("local")
  if (grepl("^10\\.", h) || grepl("^192\\.168\\.", h) || grepl("^169\\.254\\.", h) ||
      grepl("^172\\.(1[6-9]|2[0-9]|3[01])\\.", h) || grepl("^f[cd][0-9a-f]{2}:", h) ||
      grepl("\\.(local|lan|internal|home\\.arpa)$", h) || !grepl("\\.", h)) return("lan")
  "remote"
}

assert_endpoint_allowed <- function(m, allow_override = NULL) {
  allow <- allow_override %||% m$allow_remote
  loc <- endpoint_locality(m$root_url)
  ok <- switch(loc,
               local = TRUE,
               lan = isTRUE(allow) || identical(allow, "lan"),
               remote = isTRUE(allow),
               unknown = isTRUE(allow))
  if (!ok) {
    stopf(paste0(
      "Blocked: model '%s' points to a %s endpoint (%s), and allow_remote = %s.\n",
      "This guard keeps sensitive text (e.g. PHI) on this computer. If sending this data off ",
      "this machine is permitted, use llm_model(..., allow_remote = %s) or ",
      "options(llmcategorize.allow_remote = %s)."),
      m$name, if (loc == "lan") "local-network" else "non-local", m$root_url %||% "unknown",
      format(allow), if (loc == "lan") "\"lan\"" else "TRUE", if (loc == "lan") "\"lan\"" else "TRUE")
  }
  invisible(TRUE)
}

is_openai_reasoning_model <- function(m) {
  m$provider %in% c("openai", "openai_compatible", "openrouter") && !is.null(m$model) &&
    grepl("^(openai/)?(o[1-9]|gpt-5)", m$model)
}

# Stable identity of a model configuration (no API key) for cache keys.
model_fingerprint <- function(m, temperature, seed) {
  list(provider = m$provider, url = m$chat_url, model = m$model %||% m$resolved$model,
       temperature = temperature, top_p = m$top_p, seed = seed,
       structured = m$resolved$structured %||% m$structured,
       logprobs = isTRUE(m$resolved$logprobs), params = m$params,
       api_version = m$api_version)
}

ellmer_base_url <- function(chat) {
  ch <- if (is.function(chat)) tryCatch(chat(), error = function(e) NULL) else chat
  if (is.null(ch)) return(NULL)
  tryCatch({
    p <- ch$get_provider()
    u <- tryCatch(p@base_url, error = function(e) NULL)
    if (is.character(u)) u else NULL
  }, error = function(e) NULL)
}

as_model_list <- function(models) {
  if (inherits(models, "llm_model")) models <- list(models)
  if (is.character(models)) models <- lapply(models, function(x) llm_model(model = x))
  if (!is.list(models) || !length(models) || !all(vapply(models, inherits, logical(1), "llm_model")))
    stopf("`models` must be an llm_model() or a list of them.")
  nm <- make.unique(vapply(models, function(m) m$name, character(1)), sep = "_")
  for (i in seq_along(models)) models[[i]]$name <- nm[i]
  names(models) <- nm
  models
}
