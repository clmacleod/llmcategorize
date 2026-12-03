# Main entry point -------------------------------------------------------------

#' Categorize, rate, multi-label code or extract fields from text with one or more LLMs
#'
#' @param data A data frame (one row per case), a character vector of texts,
#'   a folder path (one file per case; read with [read_documents()]), or the
#'   output of [read_documents()].
#' @param task An [llm_task()] / codebook, or simply a character vector of
#'   categories (single-label).
#' @param models One [llm_model()] or a list of them (ensemble).
#' @param text Column(s) holding the text. Several columns are shown to the
#'   model as labeled fields.
#' @param id Column with unique case ids (default: row numbers).
#' @param n_runs Repeated runs per model (self-consistency). Each run gets a
#'   different seed; when several runs are requested and no temperature is
#'   set, temperature 0.7 is used so runs can differ.
#' @param temperature Overrides every model's temperature.
#' @param seed Base seed (run r uses seed + r - 1).
#' @param aggregate How runs are combined (single-label): `"majority"`
#'   (plurality vote), `"weighted"` (model weights), `"confidence"`
#'   (self-reported confidence-weighted vote), `"logprob"` (token-probability
#'   weighted vote, falls back to confidence), `"mean_prob"` (average
#'   per-category probability distributions), `"unanimous"` (label only when
#'   all runs agree), `"threshold"` (label only when vote share >=
#'   `min_agreement`). Multi-label uses the mean of present/absent votes (or
#'   probabilities for `"mean_prob"`/`"logprob"`).
#' @param tie_break For tied votes: `"confidence"` (higher summed confidence),
#'   `"unclear"` (return the unclear label), `"first"` (codebook order) or `"random"`.
#' @param min_agreement Vote share needed when `aggregate = "threshold"`.
#' @param review_threshold Items with vote share below this (or ties,
#'   unclear answers, validation mismatches) get `needs_review = TRUE`.
#' @param unclear_votes Whether "Unclear" answers `"count"` as votes or are `"ignore"`d.
#' @param multi_threshold Share of runs that must mark a category present.
#' @param ordinal_method `"median"`, `"mean"` or `"majority"` for ordinal tasks.
#' @param array_method For extracted lists: `"majority"`, `"union"` or `"intersection"`.
#' @param validators One or a list of [validate_lookup()] / [validate_rule()].
#' @param on_mismatch What to do with items that fail validation: `"flag"`,
#'   `"retry"` (re-ask with new seeds), `"retry_with_hint"` (re-ask with the
#'   validator's hint added to the prompt) or `"override"` (replace the label
#'   with the validator's expected category; marked in `label_source`).
#' @param max_validation_retries Retry rounds for `"retry"` options.
#' @param validate_level Validate the `"consensus"` label, or each `"run"`
#'   (invalid runs are dropped from the vote).
#' @param items_per_request Items per request. 1 (default) is most accurate;
#'   larger values batch items (ids are verified; missing items are retried singly).
#' @param include_id Show the case id to the model.
#' @param long_text Inputs longer than the context budget: `"chunk"` (split,
#'   code each part, combine with `chunk_aggregate`), `"truncate"`, `"error"`,
#'   or `"none"` (send anyway).
#' @param max_input_tokens Token budget per request (`"auto"` = from the
#'   model's context window).
#' @param chunk_overlap Approximate tokens of overlap between chunks.
#' @param chunk_aggregate `"auto"` (single: most confident non-unclear chunk;
#'   multi: present in any chunk; ordinal: highest; extract: union/first), or `"majority"`.
#' @param empty_text `"skip"` empty/missing texts (not sent; `empty = TRUE`) or `"send"` them.
#' @param na_strings Extra strings to treat as empty (e.g. `c("N/A", "none")`).
#' @param concurrency Requests in flight per model: `NULL` (use each model's
#'   setting, default `"auto"` = hardware-based), `"tune"` (benchmark), or a number.
#' @param schedule `"sequential"` (one model at a time; frees GPU memory
#'   between models), `"concurrent"` (all models at once), or `"auto"`
#'   (concurrent when all models are remote or fit in GPU memory together).
#' @param manage_models LM Studio only: `"auto"` loads models that are not
#'   loaded (with hardware-based GPU offload, context and parallel slots) and
#'   unloads them afterwards when running several models; `"yes"` also
#'   reloads loaded models that have fewer parallel slots than recommended;
#'   `"no"` never touches models.
#' @param preflight Check models first (server reachable, structured-output
#'   mode, log-probs, vision when images are present).
#' @param max_attempts Attempts per request (timeouts, rate limits, invalid JSON).
#' @param output_dir Folder for the cache and results.
#' @param run_name Prefix for result files (default: timestamp).
#' @param resume Reuse cached responses for unchanged items/prompts/models.
#' @param keep_raw Store raw model output for `"errors"`, `"all"`, or `"none"`.
#' @param include_run_columns Add one label column per model x run to `$data`.
#' @param col_prefix Prefix for result columns added to `$data`.
#' @param monitor_gpu Sample NVIDIA GPU utilization during the run.
#' @param allow_remote Override every model's privacy setting (see [llm_model()]).
#' @param save Write result files to `output_dir`.
#' @param verbose Print progress and messages.
#' @param dry_run Build prompts and the plan, print them, and stop without calling any model.
#' @return An `llm_result`: `$data` (input + results, original order),
#'   `$consensus`, `$runs` (every model x run answer), `$agreement`,
#'   `$manifest` (everything needed to describe/reproduce the run), `$task`.
#' @export
llm_categorize <- function(data, task, models = llm_model(), text = NULL, id = NULL,
                           n_runs = 1, temperature = NULL, seed = 1,
                           aggregate = c("majority", "weighted", "confidence", "logprob", "mean_prob", "unanimous", "threshold"),
                           tie_break = c("confidence", "unclear", "first", "random"),
                           min_agreement = 0.5, review_threshold = 0.75,
                           unclear_votes = c("count", "ignore"), multi_threshold = 0.5,
                           ordinal_method = c("median", "mean", "majority"),
                           array_method = c("majority", "union", "intersection"),
                           validators = NULL,
                           on_mismatch = c("flag", "retry", "retry_with_hint", "override"),
                           max_validation_retries = 2, validate_level = c("consensus", "run"),
                           items_per_request = 1, include_id = FALSE,
                           long_text = c("chunk", "truncate", "error", "none"),
                           max_input_tokens = "auto", chunk_overlap = 100, chunk_aggregate = "auto",
                           empty_text = c("skip", "send"), na_strings = character(),
                           concurrency = NULL, schedule = c("auto", "sequential", "concurrent"),
                           manage_models = c("auto", "yes", "no"), preflight = TRUE, max_attempts = 4,
                           output_dir = "llm_output", run_name = NULL, resume = TRUE,
                           keep_raw = c("errors", "all", "none"), include_run_columns = FALSE,
                           col_prefix = "llm_", monitor_gpu = TRUE, allow_remote = NULL,
                           save = TRUE, dry_run = FALSE, verbose = TRUE) {
  aggregate <- match.arg(aggregate); tie_break <- match.arg(tie_break)
  unclear_votes <- match.arg(unclear_votes); ordinal_method <- match.arg(ordinal_method)
  array_method <- match.arg(array_method); on_mismatch <- match.arg(on_mismatch)
  validate_level <- match.arg(validate_level); long_text <- match.arg(long_text)
  empty_text <- match.arg(empty_text); schedule <- match.arg(schedule)
  manage_models <- match.arg(manage_models); keep_raw <- match.arg(keep_raw)
  t_start <- Sys.time()
  call_args <- as.list(match.call())[-1]

  if (!inherits(task, "llm_task")) task <- llm_task(categories = task)
  prep <- prepare_input(data, text, id, na_strings, empty_text, verbose)
  models <- as_model_list(models)
  for (i in seq_along(models)) {
    if (!is.null(allow_remote)) models[[i]]$allow_remote <- allow_remote
    assert_endpoint_allowed(models[[i]])
  }
  needs_vision <- !is.null(prep$images) && any(lengths(prep$images) > 0)
  if (needs_vision) lc_msg(sprintf("%d item(s) include images: checking that every model accepts image input.",
                                   sum(lengths(prep$images) > 0)), verbose = verbose)

  # 1. Preflight ---------------------------------------------------------------
  for (i in seq_along(models)) {
    m <- models[[i]]
    models[[i]] <- if (preflight) check_model(m, vision = needs_vision, verbose = verbose) else {
      m$resolved$structured <- if (m$structured == "auto") "json_schema" else m$structured
      m$resolved$logprobs <- isTRUE(m$logprobs); m
    }
  }

  # 2. Throughput settings --------------------------------------------------------
  hw <- detect_hardware()
  item_tok <- est_tokens(vapply(seq_len(nrow(prep$df)), function(i) format_item_text(row_list(prep$df, i), prep$text_cols, task), character(1)))
  q95 <- if (length(item_tok)) as.numeric(stats::quantile(item_tok[!prep$empty], 0.95, na.rm = TRUE)) else 500
  if (!is.finite(q95)) q95 <- 500
  out_tok <- expected_output_tokens(task)
  recs <- list(); conc <- list(); nr <- list(); temps <- list()
  for (nm in names(models)) {
    m <- models[[nm]]
    sys_tok <- est_tokens(build_system_prompt(task, prep$text_cols, structured_mode(m), items_per_request > 1))
    recs[[nm]] <- recommend_settings(m, tokens_per_request = sys_tok + q95 + out_tok, hardware = hw)
    cs <- concurrency %||% m$concurrency
    models[[nm]]$concurrency <- cs
    conc[[nm]] <- if (is.numeric(cs)) as.integer(cs) else recs[[nm]]$concurrency
    nr[[nm]] <- m$n_runs %||% n_runs
    t <- temperature %||% m$temperature
    if (is.null(t)) t <- if (nr[[nm]] > 1) 0.7 else 0
    if (nr[[nm]] > 1 && t == 0)
      warnf("Model '%s': %d runs at temperature 0 will be nearly identical. Use temperature > 0 for meaningful repeats.", nm, nr[[nm]])
    temps[[nm]] <- t
    if (verbose) {
      lc_msg(sprintf("Model %s: concurrency %d%s, %d run(s), temperature %s.", nm, conc[[nm]],
                     if (identical(cs, "tune")) " (will tune)" else if (!is.numeric(cs)) " (auto)" else "", nr[[nm]], t))
      for (n in recs[[nm]]$notes) lc_msg("  - ", n)
    }
  }
  local_gpu <- vapply(models, function(m) m$provider %in% .local_providers && endpoint_locality(m$root_url) == "local", logical(1))
  if (schedule == "auto") {
    need <- sum(vapply(names(models)[local_gpu], function(nm) recs[[nm]]$model_gb + recs[[nm]]$kv_gb, numeric(1)))
    schedule <- if (length(models) == 1 || !any(local_gpu) ||
                    (hw$usable_gpu_mem_gb > 0 && need <= 0.9 * hw$usable_gpu_mem_gb)) "concurrent" else "sequential"
    if (length(models) > 1) lc_msg("Schedule: ", schedule,
                                   if (schedule == "sequential") " (local models would not all fit in GPU memory at once)" else "", verbose = verbose)
  }

  # 3. Plan, execute ---------------------------------------------------------------
  ctx <- list(task = task, prep = prep, items_per_request = items_per_request, include_id = include_id,
              long_text = long_text, max_input_tokens = max_input_tokens, chunk_overlap = chunk_overlap,
              output_dir = output_dir, resume = resume, keep_raw = keep_raw, max_attempts = max_attempts,
              monitor_gpu = monitor_gpu && hw$backend == "cuda", verbose = verbose, seed = seed)
  run_specs <- lapply(names(models), function(nm) list(model = nm, runs = seq_len(nr[[nm]]), temperature = temps[[nm]]))
  names(run_specs) <- names(models)

  if (dry_run) return(invisible(dry_run_report(models, run_specs, ctx, recs, conc, schedule)))

  exec <- execute_runs(models, run_specs, ctx, conc, recs, schedule, manage_models, hint = NULL, ids = NULL)
  models <- exec$models
  runs <- exec$runs

  # 4. Validate runs, aggregate, validate consensus -----------------------------------
  ids_all <- prep$ids
  if (!is.null(validators) && validate_level == "run" && nrow(runs)) {
    runs$valid <- NA
    okr <- which(runs$status == "ok")
    vv <- lapply(okr, function(i) run_validators(validators, row_list(prep$df, match(runs$id[i], ids_all)), result_from_run(runs[i, ], task), task))
    runs$valid[okr] <- vapply(vv, function(v) v$ok, logical(1))
  }
  agg_args <- list(task = task, method = aggregate, tie_break = tie_break, min_agreement = min_agreement,
                   review_threshold = review_threshold, unclear_votes = unclear_votes,
                   multi_threshold = multi_threshold, ordinal_method = ordinal_method,
                   array_method = array_method, seed = seed)
  cons <- do.call(aggregate_runs, c(list(runs = runs, ids = ids_all), agg_args))
  cons$empty <- prep$empty
  cons$needs_review[prep$empty] <- FALSE
  answer_col <- if (task$type == "single") "label" else if (task$type == "ordinal") "rating" else NULL

  if (!is.null(validators)) {
    vres <- validate_consensus(cons, prep, validators, task)
    cons <- cbind(cons, vres)
    if (!is.null(answer_col)) cons[[paste0(answer_col, "_initial")]] <- cons[[answer_col]]
    cons$label_source <- ifelse(is.na(cons[[answer_col %||% "n_valid"]]), NA, "llm")
    mism <- cons$id[cons$validation_ok %in% FALSE & !cons$empty]
    if (on_mismatch %in% c("retry", "retry_with_hint") && length(mism)) {
      for (attempt in seq_len(max_validation_retries)) {
        if (!length(mism)) break
        lc_msg(sprintf("Validation: re-asking %d mismatched item(s) (round %d%s).", length(mism), attempt,
                       if (on_mismatch == "retry_with_hint") ", with hints" else ""), verbose = verbose)
        hints <- if (on_mismatch == "retry_with_hint") stats::setNames(cons$validation_hint[match(mism, cons$id)], mism) else NULL
        rs <- lapply(run_specs, function(s) { s$runs <- 100L * attempt + s$runs; s })
        ex2 <- execute_runs(models, rs, ctx, conc, recs, schedule, manage_models = "no", hint = hints, ids = mism)
        rr <- ex2$runs
        rr$phase <- paste0("validation_retry_", attempt)
        runs$phase <- runs$phase %||% "main"
        runs <- rbind_fill(runs, rr)
        c2 <- do.call(aggregate_runs, c(list(runs = rr, ids = mism), agg_args))
        c2$empty <- FALSE
        v2 <- validate_consensus(c2, prep, validators, task)
        c2 <- cbind(c2, v2)
        mi <- match(mism, cons$id)
        for (cn in intersect(names(c2), names(cons))) if (cn != "id") cons[[cn]][mi] <- c2[[cn]]
        cons$label_source[mi] <- "llm_retry"
        mism <- c2$id[c2$validation_ok %in% FALSE]
      }
    }
    if (on_mismatch == "override" && length(mism) && !is.null(answer_col)) {
      mi <- match(mism, cons$id)
      exps <- strsplit(cons$validation_expected[mi], "; ", fixed = TRUE)
      one <- lengths(exps) == 1 & !is.na(cons$validation_expected[mi])
      cons[[answer_col]][mi[one]] <- vapply(exps[one], `[`, "", 1)
      cons$label_source[mi[one]] <- "validator"
      if (n <- sum(!one)) lc_msg(sprintf("Override: %d mismatched item(s) had no single expected category and were flagged instead.", n), verbose = verbose)
    }
    cons$needs_review <- cons$needs_review | (cons$validation_ok %in% FALSE & !(cons$label_source %in% "validator"))
    cons$validation_hint <- NULL
  }

  # 5. Assemble ----------------------------------------------------------------------
  res <- structure(list(task = task, consensus = cons, runs = runs, models = models), class = "llm_result")
  res$agreement <- if (length(models) * max(unlist(nr)) > 1 && task$type != "extract")
    tryCatch(llm_agreement(res), error = function(e) NULL) else NULL
  res$data <- assemble_data(prep, cons, runs, task, col_prefix, include_run_columns)
  res$manifest <- build_manifest(models, task, prep, run_specs, exec, recs, conc, hw, schedule, call_args, t_start)
  if (save) {
    run_name <- run_name %||% paste0("run_", format(t_start, "%Y%m%d_%H%M%S"))
    res$files <- write_results(res, output_dir, run_name, verbose = verbose)
  }
  if (verbose) print(res)
  invisible(res)
}

# Internals --------------------------------------------------------------------

row_list <- function(df, i) {
  lapply(df, function(col) if (is.list(col)) col[[i]] else col[i])
}

rbind_fill <- function(a, b) {
  for (n in setdiff(names(b), names(a))) a[[n]] <- rep(NA, nrow(a))
  for (n in setdiff(names(a), names(b))) b[[n]] <- rep(NA, nrow(b))
  rbind(a, b[, names(a), drop = FALSE])
}

expected_output_tokens <- function(task) {
  base <- if (task$reasoning != "none") 160 else 20
  base + switch(task$type, single = 40, ordinal = 40, multi = 12 * nrow(task$codebook),
                extract = 40 * length(task$fields)) + if (isTRUE(task$evidence)) 60 else 0
}

prepare_input <- function(data, text, id, na_strings, empty_text, verbose) {
  if (is.character(data) && !is.data.frame(data) && length(data) >= 1 && !any(grepl("\n", data)) &&
      all(file.exists(data))) {
    data <- read_documents(data, verbose = verbose)
  }
  if (is.character(data) && !is.data.frame(data)) {
    data <- data.frame(id = names(data) %||% as.character(seq_along(data)), text = unname(data), stringsAsFactors = FALSE)
    text <- text %||% "text"; id <- id %||% "id"
  }
  if (inherits(data, "llm_documents")) { text <- text %||% "text"; id <- id %||% "id" }
  if (!is.data.frame(data)) stopf("`data` must be a data frame, a character vector, or a folder path.")
  df <- data
  class(df) <- "data.frame"
  if (is.null(text)) {
    chr <- setdiff(names(df)[vapply(df, is.character, logical(1))], id)
    if (length(chr) == 1) { text <- chr; lc_msg("Using column '", text, "' as the text.", verbose = verbose) }
    else stopf("Say which column(s) hold the text with `text = `. Character columns: %s", paste(chr, collapse = ", "))
  }
  miss <- setdiff(text, names(df))
  if (length(miss)) stopf("Text column(s) not found: %s", paste(miss, collapse = ", "))
  ids <- if (is.null(id)) as.character(seq_len(nrow(df))) else {
    if (!id %in% names(df)) stopf("id column '%s' not found.", id)
    as.character(df[[id]])
  }
  if (anyNA(ids)) stopf("The id column has missing values.")
  if (anyDuplicated(ids)) stopf("Ids must be unique; duplicated: %s", paste(utils::head(unique(ids[duplicated(ids)]), 5), collapse = ", "))
  images <- if ("images" %in% names(df) && is.list(df$images)) df$images else NULL
  blank <- Reduce(`&`, lapply(text, function(c) {
    v <- as.character(df[[c]])
    is.na(v) | !nzchar(trimws(v)) | trimws(v) %in% na_strings
  }))
  if (!is.null(images)) blank <- blank & lengths(images) == 0
  empty <- if (empty_text == "skip") blank else rep(FALSE, length(blank))
  if (any(empty)) lc_msg(sprintf("%d empty item(s) will be skipped (empty = TRUE in the results).", sum(empty)), verbose = verbose)
  list(df = df, text_cols = text, ids = ids, images = images, empty = empty, id_col = id)
}

split_text <- function(x, max_chars, overlap_chars = 0) {
  if (nchar(x) <= max_chars) return(x)
  paras <- strsplit(x, "\n\\s*\n")[[1]]
  pieces <- unlist(lapply(paras, function(p) {
    if (nchar(p) <= max_chars) return(p)
    s <- strsplit(p, "(?<=[.!?])\\s+", perl = TRUE)[[1]]
    unlist(lapply(s, function(z) if (nchar(z) <= max_chars) z else
      substring(z, seq(1, nchar(z), max_chars), pmin(seq(1, nchar(z), max_chars) + max_chars - 1, nchar(z)))))
  }))
  chunks <- character(); cur <- ""
  for (p in pieces) {
    cand <- if (nzchar(cur)) paste(cur, p, sep = "\n\n") else p
    if (nchar(cand) > max_chars && nzchar(cur)) { chunks <- c(chunks, cur); cur <- p } else cur <- cand
  }
  if (nzchar(cur)) chunks <- c(chunks, cur)
  if (overlap_chars > 0 && length(chunks) > 1) {
    for (k in length(chunks):2) {
      prev <- chunks[k - 1]
      chunks[k] <- paste0("...", substr(prev, max(1, nchar(prev) - overlap_chars + 1), nchar(prev)), "\n\n", chunks[k])
    }
  }
  chunks
}

input_budget <- function(m, sys_text, ctx) {
  if (is.numeric(ctx$max_input_tokens)) return(ctx$max_input_tokens)
  r <- m$resolved
  cl <- m$context_length %||% r$context_length %||% NA
  if (is.na(cl)) cl <- if (endpoint_locality(m$root_url) == "local") 8192 else 128000
  if (identical(r$server_type, "llamacpp") && !is.na(r$parallel %||% NA) && r$parallel > 1) cl <- cl / r$parallel
  max(512, cl - est_tokens(sys_text) - m$max_tokens - 256)
}

# Build the units (item x chunk) for one model.
make_units <- function(m, ctx, hint = NULL, ids = NULL) {
  task <- ctx$task; prep <- ctx$prep
  sel <- which(!prep$empty)
  if (!is.null(ids)) sel <- intersect(sel, match(ids, prep$ids))
  sys <- build_system_prompt(task, prep$text_cols, structured_mode(m), FALSE)
  budget <- input_budget(m, sys, ctx)
  max_chars <- floor(budget * 3.5)
  too_long <- character()
  units <- list()
  for (i in sel) {
    id <- prep$ids[i]
    row <- row_list(prep$df, i)
    h <- if (!is.null(hint)) hint[[id]] else NULL
    msg <- build_user_message(row, prep$text_cols, task, id, ctx$include_id, h)
    imgs <- if (!is.null(prep$images)) prep$images[[i]] else character()
    if (est_tokens(msg) > budget && ctx$long_text != "none") {
      if (ctx$long_text == "error") { too_long <- c(too_long, id); next }
      full <- format_item_text(row, prep$text_cols, task)
      parts <- if (ctx$long_text == "truncate") substr(full, 1, max_chars) else
        split_text(full, max_chars, floor(ctx$chunk_overlap * 3.5))
      for (k in seq_along(parts)) {
        pm <- build_user_message(list(.text = parts[k]), ".text", task, id, ctx$include_id, h)
        if (length(parts) > 1) pm <- paste0(pm, sprintf("\n(This is part %d of %d of a longer item; judge only what this part shows.)", k, length(parts)))
        units[[length(units) + 1]] <- list(id = id, chunk = if (length(parts) > 1) k else 0L, msg = pm,
                                           images = if (k == 1) imgs else character(), row = row)
      }
    } else units[[length(units) + 1]] <- list(id = id, chunk = 0L, msg = msg, images = imgs, row = row)
  }
  if (length(too_long)) stopf("%d item(s) exceed the input budget (~%d tokens), e.g. %s. Use long_text = 'chunk' or 'truncate'.",
                              length(too_long), budget, paste(utils::head(too_long, 3), collapse = ", "))
  n_chunked <- length(unique(vapply(Filter(function(u) u$chunk > 0, units), function(u) u$id, "")))
  if (n_chunked) lc_msg(sprintf("%s: %d long item(s) split into chunks (budget ~%d tokens).", m$name, n_chunked, budget), verbose = ctx$verbose)
  for (k in seq_along(units)) units[[k]]$hash <- hash_str(paste0(units[[k]]$msg, "|", paste(units[[k]]$images, collapse = ",")))
  list(units = units, sys = sys, budget = budget)
}

run_key_for <- function(m, ctx, plan_sys, run, temperature, seed) {
  hash_obj(list(model_fingerprint(m, temperature, seed), plan_sys, task_schema(ctx$task),
                example_messages(ctx$task, ctx$prep$text_cols), ctx$items_per_request, run))
}

plan_model_runs <- function(m, spec, ctx, hint = NULL, ids = NULL) {
  task <- ctx$task
  U <- make_units(m, ctx, hint, ids)
  sys_b <- build_system_prompt(task, ctx$prep$text_cols, structured_mode(m), TRUE)
  schema1 <- task_schema(task, FALSE); schemaB <- task_schema(task, TRUE)
  exm <- example_messages(task, ctx$prep$text_cols)
  out <- list()
  for (r in spec$runs) {
    sd <- if (m$provider == "anthropic") NULL else (m$seed %||% ctx$seed) + r - 1
    key <- run_key_for(m, ctx, U$sys, r, spec$temperature, sd)
    path <- file.path(ctx$output_dir, "cache", sprintf("%s__r%d__%s.jsonl", slugify(m$name, 30), r, substr(key, 1, 12)))
    if (!ctx$resume && file.exists(path)) unlink(path)
    done <- character()
    if (ctx$resume && file.exists(path)) {
      cr <- read_cache(path)
      okr <- Filter(function(x) identical(x$status, "ok"), cr)
      done <- vapply(okr, function(x) paste0(x$id, "\r", x$chunk %||% 0, "\r", x$text_hash %||% ""), character(1))
    }
    ukeys <- vapply(U$units, function(u) paste0(u$id, "\r", u$chunk, "\r", u$hash), character(1))
    todo <- U$units[!(ukeys %in% done)]
    cache <- open_cache(path)
    temp <- spec$temperature
    single_job <- function(u) {
      force(u)
      list(item_id = u$id, run = r, chunk = u$chunk, text_hash = stats::setNames(u$hash, u$id),
           max_tokens = m$max_tokens, attempts = 0, model = m, cache = cache,
           system = U$sys, schema = schema1, msg = u$msg, images = u$images,
           make_request = function(mt) build_request(m, U$sys, u$msg, schema1, mt, temp, sd, exm, u$images))
    }
    jobs <- list()
    if (ctx$items_per_request > 1 && m$provider != "ellmer") {
      batchable <- Filter(function(u) u$chunk == 0 && !length(u$images), todo)
      rest <- Filter(function(u) !(u$chunk == 0 && !length(u$images)), todo)
      groups <- split(batchable, ceiling(seq_along(batchable) / ctx$items_per_request))
      for (g in groups) {
        local({
          gg <- g
          bids <- vapply(gg, function(u) u$id, "")
          rows <- do.call(rbind, lapply(gg, function(u) as.data.frame(u$row[ctx$prep$text_cols], stringsAsFactors = FALSE)))
          bmsg <- build_batch_message(rows, bids, ctx$prep$text_cols, task)
          jobs[[length(jobs) + 1]] <<- list(
            item_id = bids[1], batch_ids = bids, run = r, chunk = 0L,
            text_hash = stats::setNames(vapply(gg, function(u) u$hash, ""), bids),
            max_tokens = m$max_tokens * length(bids), attempts = 0, model = m, cache = cache,
            make_request = function(mt) build_request(m, sys_b, bmsg, schemaB, mt, temp, sd, list(), character()),
            split = function(miss) lapply(Filter(function(u) u$id %in% miss, gg), single_job))
        })
      }
      jobs <- c(jobs, lapply(rest, single_job))
    } else jobs <- lapply(todo, single_job)
    out[[as.character(r)]] <- list(run = r, path = path, key = key, jobs = jobs, temperature = temp, seed = sd,
                                   n_units = length(U$units), n_cached = length(U$units) - length(todo))
  }
  list(units = U, runs = out)
}

maybe_manage <- function(m, rec, manage, n_local_lms, verbose) {
  can <- m$provider == "lmstudio" && endpoint_locality(m$root_url) == "local" && lms_available() && !is.null(m$model)
  if (!can || manage == "no") return(list(model = m, loaded_by_us = FALSE))
  args <- utils::modifyList(list(gpu = rec$gpu, context_length = rec$context_length, parallel = rec$parallel), m$lms_load)
  loaded <- isTRUE(m$resolved$loaded)
  slots <- m$resolved$parallel %||% NA
  do_load <- !loaded || (manage == "yes" && !is.na(slots) && slots < args$parallel)
  if (!do_load) return(list(model = m, loaded_by_us = FALSE))
  if (loaded) lms_unload(m$model, verbose = verbose)
  lms_load(m$model, gpu = args$gpu, context_length = args$context_length, parallel = args$parallel, verbose = verbose)
  m$resolved$loaded <- TRUE; m$resolved$parallel <- args$parallel; m$resolved$context_length <- args$context_length
  list(model = m, loaded_by_us = TRUE, parallel = args$parallel)
}

execute_runs <- function(models, run_specs, ctx, conc, recs, schedule, manage_models, hint = NULL, ids = NULL) {
  task <- ctx$task
  n_local_lms <- sum(vapply(models, function(m) m$provider == "lmstudio", logical(1)))
  stats_list <- list(); plans <- list()
  run_one_model <- function(nm) {
    m <- models[[nm]]
    mg <- maybe_manage(m, recs[[nm]], manage_models, n_local_lms, ctx$verbose)
    m <- mg$model; models[[nm]] <<- m
    k <- if (!is.null(mg$parallel)) mg$parallel else conc[[nm]]
    p <- plan_model_runs(m, run_specs[[nm]], ctx, hint, ids)
    plans[[nm]] <<- p
    jobs <- unlist(lapply(p$runs, function(x) x$jobs), recursive = FALSE)
    cached <- sum(vapply(p$runs, function(x) x$n_cached, numeric(1)))
    if (cached && ctx$verbose) lc_msg(sprintf("%s: %d response(s) reused from cache.", nm, cached))
    spec_c <- m$concurrency
    if (m$provider == "ellmer") {
      st <- run_ellmer_jobs(jobs, task, concurrency = k, verbose = ctx$verbose)
      st$concurrency <- k
      stats_list[[nm]] <<- st
      return(invisible())
    }
    if (identical(spec_c, "tune") && length(jobs) >= 12 && is.null(ids)) {
      lc_msg("Tuning concurrency for ", nm, " ...", verbose = ctx$verbose)
      tn <- tune_concurrency_internal(function(idx, kk) {
        t0 <- Sys.time()
        run_engine(jobs[idx], task, concurrency = kk, verbose = FALSE, max_attempts = ctx$max_attempts, keep_raw = ctx$keep_raw)
        as.numeric(difftime(Sys.time(), t0, units = "secs"))
      }, length(jobs), levels = unique(pmin(c(1, 2, 4, 8, 16, 32), max(1, recs[[nm]]$parallel * 2))),
      verbose = ctx$verbose, label = nm)
      k <- tn$best
      jobs <- if (tn$used < length(jobs)) jobs[(tn$used + 1):length(jobs)] else list()
      lc_msg(sprintf("  -> using concurrency %d for %s", k, nm), verbose = ctx$verbose)
      stats_list[[paste0(nm, "_tuning")]] <<- tn$table
    }
    st <- run_engine(jobs, task, concurrency = k, max_attempts = ctx$max_attempts, verbose = ctx$verbose,
                     label = nm, rpm = m$rpm, keep_raw = ctx$keep_raw, monitor_gpu = ctx$monitor_gpu)
    st$concurrency <- k
    stats_list[[nm]] <<- st
    if (mg$loaded_by_us && schedule == "sequential" && n_local_lms > 1) lms_unload(m$model, verbose = ctx$verbose)
  }
  if (schedule == "sequential" || length(models) == 1) {
    for (nm in names(models)) run_one_model(nm)
  } else {
    all_jobs <- list(); hosts <- c(); ks <- c()
    for (nm in names(models)) {
      mg <- maybe_manage(models[[nm]], recs[[nm]], manage_models, n_local_lms, ctx$verbose)
      models[[nm]] <- mg$model
      p <- plan_model_runs(models[[nm]], run_specs[[nm]], ctx, hint, ids)
      plans[[nm]] <- p
      mj <- unlist(lapply(p$runs, function(x) x$jobs), recursive = FALSE)
      if (models[[nm]]$provider == "ellmer") {
        stats_list[[nm]] <- run_ellmer_jobs(mj, task, concurrency = conc[[nm]], verbose = ctx$verbose)
        next
      }
      all_jobs <- c(all_jobs, mj)
      hosts <- c(hosts, url_host(models[[nm]]$root_url)); ks <- c(ks, mg$parallel %||% conc[[nm]])
    }
    host_con <- if (length(ks)) max(tapply(ks, hosts, sum)) else 1
    st <- run_engine(all_jobs, task, concurrency = max(1, sum(ks)), host_con = host_con, max_attempts = ctx$max_attempts,
                     verbose = ctx$verbose, label = "all models", keep_raw = ctx$keep_raw, monitor_gpu = ctx$monitor_gpu)
    st$concurrency <- sum(ks)
    stats_list[["all_models"]] <- st
  }
  runs <- collect_runs(models, plans, task)
  list(models = models, runs = runs, stats = stats_list, plans = lapply(plans, function(p)
    lapply(p$runs, function(x) list(run = x$run, path = x$path, key = x$key, temperature = x$temperature,
                                    seed = x$seed, n_units = x$n_units, n_cached = x$n_cached))))
}

record_to_row <- function(rec, task, model, run, weight) {
  r <- rec$result %||% list()
  row <- list(id = as.character(rec$id), chunk = as.integer(rec$chunk %||% 0), model = model, run = as.integer(run),
              status = rec$status %||% "missing", weight = weight,
              confidence = as_num(r$confidence), reasoning = as_cell(r$reasoning), evidence = as_cell(r$evidence),
              latency = as_num(rec$latency), attempts = as_num(rec$attempts),
              tokens_in = as_num(rec$usage$input), tokens_out = as_num(rec$usage$output),
              error = as_cell(rec$error))
  if (task$type == "single") { row$label <- as_cell(r$label); row$label_prob <- as_num(r$label_prob); row$label_dist <- if (!is.null(r$label_dist)) as.character(to_json(r$label_dist)) else NA_character_ }
  if (task$type == "ordinal") { row$rating <- as_cell(r$rating); row$label_prob <- as_num(r$label_prob) }
  if (task$type == "multi") for (k in task$codebook$key) {
    row[[paste0("lab__", k)]] <- if (!is.null(r$labels[[k]])) as.logical(r$labels[[k]]) else NA
    row[[paste0("prob__", k)]] <- if (!is.null(r$label_probs[[k]])) as_num(r$label_probs[[k]]) else NA_real_
  }
  if (task$type == "extract") for (f in names(task$fields)) {
    v <- r$fields[[f]]
    row[[paste0("fld__", f)]] <- if (is.null(v)) NA_character_ else if (task$fields[[f]]$type == "array") as.character(to_json(as.list(unlist(v)))) else as_cell(v)
  }
  row
}

collect_runs <- function(models, plans, task) {
  rows <- list()
  for (nm in names(plans)) {
    p <- plans[[nm]]
    ukeys <- vapply(p$units$units, function(u) paste0(u$id, "\r", u$chunk, "\r", u$hash), character(1))
    uid <- vapply(p$units$units, function(u) u$id, ""); uch <- vapply(p$units$units, function(u) as.integer(u$chunk), 1L)
    for (x in p$runs) {
      recs <- read_cache(x$path)
      rk <- vapply(recs, function(r) paste0(r$id, "\r", r$chunk %||% 0, "\r", r$text_hash %||% ""), character(1))
      recs <- recs[rk %in% ukeys]
      got <- vapply(recs, function(r) paste0(r$id, "\r", r$chunk %||% 0), "")
      for (rec in recs) rows[[length(rows) + 1]] <- record_to_row(rec, task, nm, x$run, models[[nm]]$weight)
      missing <- which(!(paste0(uid, "\r", uch) %in% got))
      for (i in missing) rows[[length(rows) + 1]] <- record_to_row(list(id = uid[i], chunk = uch[i], status = "not_run"),
                                                                     task, nm, x$run, models[[nm]]$weight)
    }
  }
  if (!length(rows)) return(empty_runs(task))
  cols <- names(rows[[1]])
  df <- as.data.frame(stats::setNames(lapply(cols, function(cn) unlist(lapply(rows, function(r) r[[cn]] %||% NA))), cols),
                      stringsAsFactors = FALSE)
  collapse_chunks(df, task)
}

empty_runs <- function(task) {
  r <- record_to_row(list(id = "x", status = "x"), task, "x", 1L, 1)
  df <- as.data.frame(lapply(r, function(v) v[0]), stringsAsFactors = FALSE)
  df
}

validate_consensus <- function(cons, prep, validators, task) {
  v <- lapply(seq_len(nrow(cons)), function(i) {
    if (isTRUE(cons$empty[i])) return(list(ok = NA, message = "empty", expected = NA_character_, hint = ""))
    run_validators(validators, row_list(prep$df, match(cons$id[i], prep$ids)), result_from_consensus(as.list(cons[i, ]), task), task)
  })
  data.frame(validation_ok = vapply(v, function(x) x$ok, logical(1)),
             validation_message = vapply(v, function(x) x$message %||% NA_character_, character(1)),
             validation_expected = vapply(v, function(x) x$expected %||% NA_character_, character(1)),
             validation_hint = vapply(v, function(x) x$hint %||% "", character(1)),
             stringsAsFactors = FALSE)
}

assemble_data <- function(prep, cons, runs, task, prefix, include_run_columns) {
  df <- prep$df
  if (is.null(prep$id_col)) df$.id <- prep$ids
  add <- cons[match(prep$ids, cons$id), setdiff(names(cons), "id"), drop = FALSE]
  names(add) <- paste0(prefix, names(add))
  out <- cbind(df, add)
  if (include_run_columns && nrow(runs)) {
    col <- switch(task$type, single = "label", ordinal = "rating", multi = NULL, extract = NULL)
    if (!is.null(col)) {
      for (k in unique(paste(runs$model, runs$run, sep = "__r"))) {
        r <- runs[paste(runs$model, runs$run, sep = "__r") == k, , drop = FALSE]
        out[[paste0(prefix, col, "__", slugify(k, 60))]] <- r[[col]][match(prep$ids, r$id)]
      }
    }
  }
  rownames(out) <- NULL
  out
}

build_manifest <- function(models, task, prep, run_specs, exec, recs, conc, hw, schedule, call_args, t_start) {
  strip_model <- function(m) {
    m$api_key <- if (!is.null(m$api_key)) "<redacted>" else NULL
    m$chat <- if (!is.null(m$chat)) "<ellmer chat>" else NULL
    m$headers <- if (length(m$headers)) stats::setNames(as.list(rep("<redacted>", length(m$headers))), names(m$headers)) else list()
    unclass(m)
  }
  settings <- lapply(call_args[setdiff(names(call_args), c("data", "task", "models", "validators"))],
                     function(a) tryCatch(eval(a, parent.frame(3)), error = function(e) deparse(a)))
  list(package = paste("llmcategorize", tryCatch(as.character(utils::packageVersion("llmcategorize")), error = function(e) "dev")),
       r_version = R.version.string, started = format(t_start), finished = format(Sys.time()),
       seconds = round(as.numeric(difftime(Sys.time(), t_start, units = "secs")), 1),
       n_items = length(prep$ids), n_empty = sum(prep$empty), text_columns = prep$text_cols,
       hardware = unclass(hw), schedule = schedule,
       models = lapply(models, strip_model),
       recommendations = recs, concurrency = conc,
       task = list(type = task$type, codebook = task$codebook, levels = task$levels, fields = task$fields,
                   schema = task_schema(task),
                   system_prompts = lapply(models, function(m) build_system_prompt(task, prep$text_cols, structured_mode(m)))),
       runs = exec$plans, run_stats = lapply(exec$stats, function(s) if (is.list(s)) s[setdiff(names(s), "gpu")] else s),
       gpu_utilization = lapply(exec$stats, function(s) if (is.list(s) && length(s$gpu)) summary(s$gpu) else NULL),
       settings = settings)
}

dry_run_report <- function(models, run_specs, ctx, recs, conc, schedule) {
  m <- models[[1]]
  U <- make_units(m, ctx)
  cat("==== DRY RUN (no requests sent) ====\n")
  cat("Schedule:", schedule, "\n")
  for (nm in names(models)) cat(sprintf("  %s: %d run(s), concurrency %d, temperature %s, structured = %s\n", nm,
                                        length(run_specs[[nm]]$runs), conc[[nm]], run_specs[[nm]]$temperature, structured_mode(models[[nm]])))
  cat("Items to send:", length(unique(vapply(U$units, function(u) u$id, ""))), "| units incl. chunks:", length(U$units),
      "| total requests:", length(U$units) * sum(vapply(run_specs, function(s) length(s$runs), 1)), "\n")
  tok <- est_tokens(U$sys) + mean(est_tokens(vapply(U$units, function(u) u$msg, "")))
  cat(sprintf("Approx. input tokens per request: %.0f\n", tok))
  cat("\n---- SYSTEM PROMPT (", m$name, ") ----\n", U$sys, "\n", sep = "")
  if (length(U$units)) cat("\n---- FIRST USER MESSAGE ----\n", U$units[[1]]$msg, "\n", sep = "")
  cat("\n---- SCHEMA ----\n", to_json(task_schema(ctx$task), pretty = TRUE), "\n", sep = "")
  invisible(list(system_prompt = U$sys, first_message = if (length(U$units)) U$units[[1]]$msg, schema = task_schema(ctx$task),
                 n_units = length(U$units), recommendations = recs))
}
