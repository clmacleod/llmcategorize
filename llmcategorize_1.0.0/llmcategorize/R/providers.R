# Request building and response parsing per provider ------------------------

image_payload <- function(path) {
  ext <- tolower(tools::file_ext(path))
  mime <- switch(ext, png = "image/png", jpg = "image/jpeg", jpeg = "image/jpeg",
                 gif = "image/gif", webp = "image/webp", NA_character_)
  if (is.na(mime)) {
    if (requireNamespace("magick", quietly = TRUE)) {
      tmp <- tempfile(fileext = ".png")
      magick::image_write(magick::image_read(path), tmp, format = "png")
      path <- tmp; mime <- "image/png"
    } else stopf("Image type .%s can't be sent to a model; convert to PNG/JPEG or install magick.", ext)
  }
  list(mime = mime, b64 = jsonlite::base64_enc(readBin(path, "raw", file.info(path)$size)))
}

structured_mode <- function(model) {
  mode <- model$resolved$structured %||% model$structured
  if (identical(mode, "auto")) mode <- "json_schema"
  if (model$provider == "anthropic" && mode == "json_object") mode <- "prompt"
  mode
}

use_logprobs <- function(model) {
  if (model$provider %in% c("anthropic", "ellmer") || is_openai_reasoning_model(model)) return(FALSE)
  if (!is.null(model$resolved$logprobs)) return(isTRUE(model$resolved$logprobs))
  isTRUE(model$logprobs)
}

#' @noRd
build_request <- function(model, system, user_text, schema, max_tokens, temperature, seed,
                          example_msgs = list(), images = character()) {
  mode <- structured_mode(model)
  imgs <- lapply(images, image_payload)
  if (model$provider == "anthropic") {
    content <- if (length(imgs)) {
      c(lapply(imgs, function(im) list(type = "image", source = list(type = "base64", media_type = im$mime, data = im$b64))),
        list(list(type = "text", text = user_text)))
    } else user_text
    body <- list(model = model$model, max_tokens = as.integer(max_tokens), system = system,
                 messages = c(example_msgs, list(list(role = "user", content = content))))
    if (!is.null(temperature)) {
      if (model$api_version < "2026-10-21") body$temperature <- temperature
      else lc_note_once(paste0("anth_temp_", model$name),
                        "Note: Anthropic API version ", model$api_version, " does not accept temperature; ",
                        "it is not sent for ", model$name, ". Use api_version = \"2023-06-01\" to control it.")
    }
    if (mode == "json_schema") body$output_config <- list(format = list(type = "json_schema", schema = schema))
    if (mode == "tool") {
      body$tools <- list(list(name = "record_result", description = "Record the coding result.",
                              input_schema = schema, strict = TRUE))
      body$tool_choice <- list(type = "tool", name = "record_result")
    }
    headers <- c(`Content-Type` = "application/json; charset=utf-8",
                 `x-api-key` = model$api_key %||% "", `anthropic-version` = model$api_version)
  } else {
    content <- if (length(imgs)) {
      c(list(list(type = "text", text = user_text)),
        lapply(imgs, function(im) list(type = "image_url", image_url = list(url = paste0("data:", im$mime, ";base64,", im$b64)))))
    } else user_text
    body <- list(model = model$model %||% model$resolved$model %||% "local-model",
                 messages = c(list(list(role = "system", content = system)), example_msgs,
                              list(list(role = "user", content = content))),
                 stream = FALSE)
    reasoning_m <- is_openai_reasoning_model(model)
    if (reasoning_m) {
      body$max_completion_tokens <- as.integer(max_tokens)
      if (!is.null(temperature) && temperature != 1)
        lc_note_once(paste0("oai_temp_", model$name), "Note: ", model$model,
                     " is an OpenAI reasoning model; temperature/top_p are not sent.")
    } else {
      body$max_tokens <- as.integer(max_tokens)
      if (!is.null(temperature)) body$temperature <- temperature
      if (!is.null(model$top_p)) body$top_p <- model$top_p
    }
    if (!is.null(seed)) body$seed <- as.integer(seed)
    if (mode == "json_schema")
      body$response_format <- list(type = "json_schema",
                                   json_schema = list(name = "coding_result", strict = TRUE, schema = schema))
    if (mode == "json_object") body$response_format <- list(type = "json_object")
    if (mode == "tool") {
      body$tools <- list(list(type = "function", `function` = list(
        name = "record_result", description = "Record the coding result.", parameters = schema, strict = TRUE)))
      body$tool_choice <- list(type = "function", `function` = list(name = "record_result"))
    }
    if (use_logprobs(model)) { body$logprobs <- TRUE; body$top_logprobs <- as.integer(model$top_logprobs) }
    headers <- c(`Content-Type` = "application/json; charset=utf-8")
    if (!is.null(model$api_key) && nzchar(model$api_key)) headers["Authorization"] <- paste("Bearer", model$api_key)
  }
  if (length(model$params)) body <- utils::modifyList(body, model$params)
  if (length(model$headers)) headers[names(model$headers)] <- unlist(model$headers)
  list(url = model$chat_url, headers = headers, body = as.character(to_json(body)))
}

# Response parsing -----------------------------------------------------------

strip_reasoning_text <- function(x) {
  if (is.null(x)) return(x)
  x <- gsub("(?s)<think>.*?</think>", "", x, perl = TRUE)
  x <- gsub("(?s)<\\|channel\\|>analysis.*?<\\|end\\|>", "", x, perl = TRUE)
  trimws(x)
}

extract_json <- function(x) {
  if (is.null(x) || !nzchar(x)) return(NULL)
  j <- safe_from_json(x)
  if (!is.null(j)) return(j)
  y <- gsub("(?s)^.*?```(?:json)?\\s*", "", x, perl = TRUE)
  y <- gsub("(?s)```.*$", "", y, perl = TRUE)
  j <- safe_from_json(y)
  if (!is.null(j)) return(j)
  s <- regexpr("\\{", x); e <- max(gregexpr("\\}", x)[[1]])
  if (s > 0 && e > s) return(safe_from_json(substr(x, s, e)))
  NULL
}

http_status_class <- function(status, text) {
  t <- tolower(substr(text %||% "", 1, 2000))
  if (status == 0) return(list(status = "connection_error", retryable = TRUE))
  if (status %in% c(408, 409, 425, 429, 500, 502, 503, 504, 529)) return(list(status = paste0("http_", status), retryable = TRUE))
  if (status == 400 && grepl("context|too many tokens|n_ctx|maximum.*length|exceeds", t))
    return(list(status = "too_long", retryable = FALSE))
  if (status == 400 && grepl("image|vision|multimodal|mmproj", t))
    return(list(status = "no_vision", retryable = FALSE))
  if (status %in% c(401, 403)) return(list(status = "auth_error", retryable = FALSE))
  if (status == 404) return(list(status = "not_found", retryable = FALSE))
  list(status = paste0("http_", status), retryable = FALSE)
}

canon_label <- function(x, allowed, codes = NULL) {
  if (is.null(x) || length(x) == 0) return(NA_character_)
  x <- trimws(as.character(x[[1]]))
  if (x %in% allowed) return(x)
  hit <- allowed[tolower(allowed) == tolower(x)]
  if (length(hit) == 1) return(hit)
  if (!is.null(codes)) {
    hit <- which(!is.na(codes) & codes == x)
    if (length(hit) == 1) return(allowed[hit])
  }
  hit <- allowed[tolower(gsub("[^[:alnum:]]", "", allowed)) == tolower(gsub("[^[:alnum:]]", "", x))]
  if (length(hit) == 1) return(hit)
  NA_character_
}

# Turn a parsed JSON answer into a normalized result list.
normalize_result <- function(p, task) {
  if (!is.list(p)) return(list(ok = FALSE, error = "answer is not a JSON object"))
  if (identical(task$type, "raw")) return(list(ok = TRUE, result = list(raw = p)))
  r <- list(reasoning = as_cell(p$reasoning), evidence = as_cell(p$evidence))
  conf <- as_num(p$confidence)
  if (!is.na(conf) && conf > 1 && conf <= 100) conf <- conf / 100
  r$confidence <- if (!is.na(conf)) max(0, min(1, conf)) else NA_real_
  if (task$type == "single") {
    r$label <- canon_label(p$label %||% p$category, task_labels(task), c(task$codebook$code, NA))
    if (is.na(r$label)) return(list(ok = FALSE, error = paste0("label not in codebook: ", as_cell(p$label %||% p$category))))
  } else if (task$type == "ordinal") {
    r$rating <- canon_label(p$rating %||% p$label, task_labels(task))
    if (is.na(r$rating)) return(list(ok = FALSE, error = paste0("rating not on scale: ", as_cell(p$rating))))
  } else if (task$type == "multi") {
    labs <- p$labels
    if (!is.list(labs)) return(list(ok = FALSE, error = "missing `labels` object"))
    keys <- task$codebook$key
    by_label <- stats::setNames(keys, tolower(task$codebook$label))
    nm <- names(labs)
    nm2 <- ifelse(nm %in% keys, nm, by_label[tolower(nm)])
    names(labs) <- nm2
    pres <- stats::setNames(rep(NA, length(keys)), keys)
    evid <- stats::setNames(rep(NA_character_, length(keys)), keys)
    for (k in intersect(keys, names(labs))) {
      v <- labs[[k]]
      if (is.list(v)) { pres[k] <- as_bool(v$present); evid[k] <- as_cell(v$evidence) } else pres[k] <- as_bool(v)
    }
    if (all(is.na(pres))) return(list(ok = FALSE, error = "no category judgements returned"))
    r$labels <- as.list(pres); r$label_evidence <- as.list(evid)
  } else if (task$type == "extract") {
    r$fields <- p[intersect(names(task$fields), names(p))]
    missing <- setdiff(names(task$fields), names(p))
    if (length(missing) == length(task$fields)) return(list(ok = FALSE, error = "no fields returned"))
  }
  list(ok = TRUE, result = r)
}

# Log-probability helpers (OpenAI-format logprobs) ---------------------------

lp_tokens <- function(lp) {
  if (is.null(lp) || !length(lp)) return(NULL)
  toks <- vapply(lp, function(x) as.character(x$token %||% ""), character(1))
  lps <- vapply(lp, function(x) as_num(x$logprob), numeric(1))
  starts <- cumsum(c(1, nchar(toks, type = "chars")))[seq_along(toks)]
  list(toks = toks, lps = lps, starts = starts, full = paste0(toks, collapse = ""), raw = lp)
}

lp_value_info <- function(L, key, value, candidates) {
  if (is.null(L) || is.na(value)) return(NULL)
  m <- regexpr(paste0("\"", key, "\"\\s*:\\s*\""), L$full)
  if (m < 0) return(NULL)
  vstart <- m + attr(m, "match.length")
  vend <- vstart + nchar(value) - 1
  tend <- L$starts + nchar(L$toks) - 1
  idx <- which(L$starts <= vend & tend >= vstart)
  if (!length(idx)) return(NULL)
  joint <- exp(sum(L$lps[idx]))
  first <- idx[1]
  off <- vstart - L$starts[first]
  tops <- L$raw[[first]]$top_logprobs
  dist <- stats::setNames(rep(0, length(candidates)), candidates)
  if (length(tops)) {
    for (t in tops) {
      tail <- substring(as.character(t$token %||% ""), off + 1)
      if (!nzchar(tail)) next
      hit <- candidates[startsWith(tolower(candidates), tolower(tail))]
      if (length(hit)) dist[hit] <- dist[hit] + exp(as_num(t$logprob)) / length(hit)
    }
  }
  if (sum(dist) > 0) dist <- dist / sum(dist) else dist <- NULL
  list(prob = joint, dist = dist)
}

lp_bool_probs <- function(L, keys, nested = FALSE) {
  out <- stats::setNames(rep(NA_real_, length(keys)), keys)
  if (is.null(L)) return(out)
  tend <- L$starts + nchar(L$toks) - 1
  for (k in keys) {
    pat <- if (nested) paste0("\"", k, "\"\\s*:\\s*\\{\\s*\"present\"\\s*:\\s*") else paste0("\"", k, "\"\\s*:\\s*")
    m <- regexpr(pat, L$full)
    if (m < 0) next
    pos <- m + attr(m, "match.length")
    i <- which(L$starts <= pos & tend >= pos)[1]
    if (is.na(i)) next
    off <- pos - L$starts[i]
    pt <- 0; pf <- 0
    for (t in L$raw[[i]]$top_logprobs) {
      tail <- tolower(trimws(substring(as.character(t$token %||% ""), off + 1)))
      p <- exp(as_num(t$logprob))
      if (startsWith("true", tail) && nzchar(tail)) pt <- pt + p
      if (startsWith("false", tail) && nzchar(tail)) pf <- pf + p
    }
    if (pt + pf > 0) out[k] <- pt / (pt + pf)
  }
  out
}

#' @noRd
parse_response <- function(model, status, text, task, headers = NULL, batch_ids = NULL) {
  out <- list(status = "ok", retryable = FALSE, result = NULL, content = NULL, usage = NULL,
              error = NULL, retry_after = NULL, items = NULL)
  if (!is.null(headers)) {
    ra <- headers[["retry-after"]]
    if (!is.null(ra)) out$retry_after <- suppressWarnings(as.numeric(ra))
  }
  if (status != 200) {
    cl <- http_status_class(status, text)
    out$status <- cl$status; out$retryable <- cl$retryable
    out$error <- substr(text %||% "", 1, 500)
    return(out)
  }
  j <- safe_from_json(text)
  if (is.null(j)) { out$status <- "parse_error"; out$retryable <- TRUE; out$error <- "response is not JSON"; return(out) }
  if (!is.null(j$error)) {
    out$status <- "api_error"; out$error <- as_cell(j$error$message %||% j$error)
    out$retryable <- grepl("overload|rate|timeout|busy|try again", tolower(out$error))
    return(out)
  }
  finish <- NULL; lp <- NULL
  if (model$provider == "anthropic") {
    blocks <- j$content %||% list()
    tool <- Filter(function(b) identical(b$type, "tool_use"), blocks)
    txt <- Filter(function(b) identical(b$type, "text"), blocks)
    parsed <- if (length(tool)) tool[[1]]$input else NULL
    content <- if (length(txt)) paste(vapply(txt, function(b) b$text %||% "", character(1)), collapse = "") else
      as.character(to_json(parsed))
    finish <- j$stop_reason
    if (identical(finish, "refusal")) { out$status <- "refused"; out$error <- "model refused"; return(out) }
    out$usage <- list(input = j$usage$input_tokens %||% NA, output = j$usage$output_tokens %||% NA)
  } else {
    ch <- j$choices[[1]] %||% list()
    msg <- ch$message %||% list()
    if (!is.null(msg$refusal) && nzchar(as_cell(msg$refusal))) {
      out$status <- "refused"; out$error <- as_cell(msg$refusal); return(out)
    }
    parsed <- NULL
    if (length(msg$tool_calls)) {
      args <- msg$tool_calls[[1]]$`function`$arguments
      parsed <- if (is.character(args)) safe_from_json(args) else args
    }
    content <- msg$content %||% if (!is.null(parsed)) as.character(to_json(parsed)) else ""
    if (is.list(content)) content <- paste(vapply(content, function(b) b$text %||% "", character(1)), collapse = "")
    finish <- ch$finish_reason
    lp <- ch$logprobs$content
    out$usage <- list(input = j$usage$prompt_tokens %||% NA, output = j$usage$completion_tokens %||% NA)
  }
  out$content <- content
  if (identical(finish, "length") || identical(finish, "max_tokens")) {
    out$status <- "truncated"; out$retryable <- TRUE; out$error <- "output hit max_tokens"; return(out)
  }
  if (is.null(parsed)) parsed <- extract_json(strip_reasoning_text(content))
  if (is.null(parsed)) {
    out$status <- "parse_error"; out$retryable <- TRUE
    out$error <- paste0("could not parse JSON from: ", substr(content, 1, 200)); return(out)
  }
  L <- if (length(lp)) lp_tokens(lp) else NULL

  if (!is.null(batch_ids)) {
    res <- parsed$results
    if (!is.list(res)) { out$status <- "invalid_output"; out$retryable <- TRUE; out$error <- "missing `results` array"; return(out) }
    items <- list()
    for (r in res) {
      id <- as_cell(r$id)
      if (is.na(id) || !(id %in% batch_ids) || !is.null(items[[id]])) next
      nr <- normalize_result(r, task)
      if (isTRUE(nr$ok)) items[[id]] <- nr$result
    }
    out$items <- items
    return(out)
  }

  nr <- normalize_result(parsed, task)
  if (!isTRUE(nr$ok)) { out$status <- "invalid_output"; out$retryable <- TRUE; out$error <- nr$error; return(out) }
  r <- nr$result
  if (!is.null(L)) {
    if (task$type == "single") {
      info <- lp_value_info(L, "label", r$label, task_labels(task))
      r$label_prob <- info$prob %||% NA_real_
      r$label_dist <- if (!is.null(info$dist)) as.list(info$dist) else NULL
    } else if (task$type == "ordinal") {
      info <- lp_value_info(L, "rating", r$rating, task_labels(task))
      r$label_prob <- info$prob %||% NA_real_
      r$label_dist <- if (!is.null(info$dist)) as.list(info$dist) else NULL
    } else if (task$type == "multi") {
      r$label_probs <- as.list(lp_bool_probs(L, task$codebook$key, nested = isTRUE(task$evidence)))
    }
  }
  out$result <- r
  out
}
