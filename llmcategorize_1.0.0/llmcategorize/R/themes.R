# Inductive theme discovery and thematic analysis ------------------------------

raw_task <- function() structure(list(type = "raw", codebook = data.frame(label = character()), unclear = FALSE), class = "llm_task")

# Run a set of free-form structured requests through the engine; returns parsed JSON by id.
run_raw_requests <- function(m, reqs, cache_path, concurrency, verbose, label, max_attempts = 4, resume = TRUE) {
  if (!resume && file.exists(cache_path)) unlink(cache_path)
  cached <- if (file.exists(cache_path)) read_cache(cache_path) else list()
  hashes <- vapply(reqs, function(r) hash_str(paste(r$system, r$user, to_json(r$schema))), "")
  done <- vapply(Filter(function(x) identical(x$status, "ok"), cached), function(x) paste0(x$id, "\r", x$text_hash %||% ""), "")
  cache <- open_cache(cache_path)
  jobs <- list()
  for (i in seq_along(reqs)) {
    if (paste0(reqs[[i]]$id, "\r", hashes[i]) %in% done) next
    local({
      r <- reqs[[i]]; h <- hashes[i]
      jobs[[length(jobs) + 1]] <<- list(item_id = r$id, run = 1L, chunk = 0L, text_hash = stats::setNames(h, r$id),
        max_tokens = r$max_tokens %||% 4096, attempts = 0, model = m, cache = cache,
        make_request = function(mt) build_request(m, r$system, r$user, r$schema, mt, r$temperature, r$seed))
    })
  }
  if (length(jobs)) run_engine(jobs, raw_task(), concurrency = concurrency, verbose = verbose, label = label,
                               max_attempts = max_attempts, max_tokens_cap = 32768)
  recs <- read_cache(cache_path)
  out <- list()
  for (i in seq_along(reqs)) {
    hit <- Filter(function(x) identical(x$id, reqs[[i]]$id) && identical(x$text_hash, hashes[i]) && identical(x$status, "ok"), recs)
    out[[reqs[[i]]$id]] <- if (length(hit)) hit[[1]]$result$raw else NULL
  }
  out
}

granularity_text <- function(g) switch(g,
  broad = "broad, high-level themes (a short list of big buckets)",
  medium = "moderately specific themes",
  fine = "specific, fine-grained themes")

#' Discover themes in text when the categories are not known in advance
#'
#' Inductive thematic analysis in four steps:
#' 1. **Map**: responses are shuffled and split into chunks that fit the
#'    model's context; each chunk is read independently and the model proposes
#'    themes, each with a definition and the ids of responses that express it.
#'    This is repeated `n_passes` times with different shuffles, so themes do
#'    not depend on which responses happened to be read together or first.
#' 2. **Ground**: cited ids are checked against the chunk; candidates with no
#'    real supporting responses are dropped (`require_evidence`).
#' 3. **Merge**: near-duplicate candidates are merged into a final codebook,
#'    by the LLM (`"llm"`), by embedding similarity clustering
#'    (`"embedding"`), or both (cluster first, then LLM-consolidate).
#' 4. **Report**: each theme gets inclusion/exclusion criteria, its supporting
#'    responses, how many passes found it (stability), and a saturation curve
#'    showing whether new chunks were still producing new themes.
#'
#' The result is an editable codebook: review it with [write_codebook()] /
#' [read_codebook()], then apply it to every response with [llm_categorize()]
#' (multi-label), or do both steps with [llm_thematic_analysis()].
#'
#' @inheritParams llm_categorize
#' @param model The model used for discovery.
#' @param research_question What the analysis is about (strongly recommended).
#' @param context Who wrote the texts and in what situation.
#' @param n_passes Independent passes over (shuffled) data.
#' @param chunk_tokens Approximate tokens of responses per request (`"auto"`
#'   from the model's context window).
#' @param max_items Optional cap on responses used for discovery (random
#'   sample; stratified by `strata` if given). All responses are still coded
#'   when the codebook is applied.
#' @param strata Column to stratify the sample by (e.g. year, site).
#' @param max_themes Maximum themes in the final codebook.
#' @param granularity `"broad"`, `"medium"` or `"fine"` themes.
#' @param valence Split themes by direction of opinion (positive/negative).
#' @param require_evidence Drop candidate themes that cite no real response ids.
#' @param min_support Minimum number of distinct supporting responses for a final theme.
#' @param merge `"llm"`, `"embedding"` or `"both"`.
#' @param embedding_model Embedding model id on the same server (needed for
#'   `"embedding"`/`"both"`), e.g. `"text-embedding-nomic-embed-text-v1.5"`.
#' @param similarity_threshold Cosine similarity at which candidates are clustered together.
#' @param temperature Sampling temperature for the map step (diversity across passes).
#' @param verbose Print progress and messages.
#' @return An `llm_codebook` (a multi-label [llm_task()] with extra
#'   `$themes`, `$candidates`, `$dropped`, `$saturation` tables).
#' @export
llm_discover_themes <- function(data, text = NULL, id = NULL, model = llm_model(),
                                research_question = NULL, context = NULL,
                                n_passes = 3, chunk_tokens = "auto", max_items = NULL, strata = NULL,
                                max_themes = 12, granularity = c("broad", "medium", "fine"), valence = FALSE,
                                require_evidence = TRUE, min_support = 2,
                                merge = c("llm", "embedding", "both"), embedding_model = NULL,
                                similarity_threshold = 0.85, temperature = 0.7, seed = 1,
                                concurrency = NULL, output_dir = "llm_output", resume = TRUE,
                                na_strings = c("NA", "N/A", "n/a", "na", "none", "None", "-", "."),
                                verbose = TRUE) {
  granularity <- match.arg(granularity); merge <- match.arg(merge)
  if (merge != "llm" && is.null(embedding_model)) stopf("merge = '%s' needs `embedding_model`.", merge)
  pseudo <- llm_task(categories = c("a", "b"))
  prep <- prepare_input(data, text, id, na_strings, "skip", verbose)
  m <- as_model_list(model)[[1]]
  assert_endpoint_allowed(m)
  m <- check_model(m, verbose = verbose)
  sel <- which(!prep$empty)
  ids <- prep$ids[sel]
  texts <- vapply(sel, function(i) format_item_text(row_list(prep$df, i), prep$text_cols, pseudo), "")
  if (length(ids) < 5) stopf("Theme discovery needs at least 5 non-empty responses (found %d).", length(ids))
  if (!is.null(max_items) && length(ids) > max_items) {
    set.seed(seed)
    keep <- if (!is.null(strata)) {
      g <- as.character(prep$df[[strata]][sel])
      unlist(lapply(split(seq_along(ids), g), function(ix) ix[sample.int(length(ix), max(1, round(max_items * length(ix) / length(ids))))]))
    } else sample.int(length(ids), max_items)
    ids <- ids[keep]; texts <- texts[keep]
    lc_msg(sprintf("Using a sample of %d responses for discovery.", length(ids)), verbose = verbose)
  }
  ctx_len <- m$context_length %||% m$resolved$context_length %||% NA
  if (is.na(ctx_len)) ctx_len <- if (endpoint_locality(m$root_url) == "local") 8192 else 64000
  if (identical(chunk_tokens, "auto")) chunk_tokens <- max(800, min(8000, floor(ctx_len * 0.55) - 1200))
  per_item_cap <- max(200, floor(chunk_tokens / 4))
  texts_c <- vapply(texts, function(t) if (est_tokens(t) > per_item_cap) paste0(substr(t, 1, per_item_cap * 3.5), " [...]") else t, "")
  conc <- if (is.numeric(concurrency)) concurrency else recommend_settings(m, chunk_tokens + 2500)$concurrency

  q <- c()
  if (!is.null(research_question)) q <- c(q, paste0("RESEARCH QUESTION: ", research_question))
  if (!is.null(context)) q <- c(q, paste0("CONTEXT: ", context))
  sys_map <- paste0(
    "You are an experienced qualitative researcher doing inductive thematic analysis.\n",
    if (length(q)) paste0(paste(q, collapse = "\n"), "\n") else "",
    "\nRead every response below. Identify the main themes: ideas, opinions, experiences or concerns expressed by more than one respondent.\n",
    "Guidelines:\n",
    "- Aim for ", granularity_text(granularity), " that overlap as little as possible.\n",
    "- Name each theme in at most 6 words and give a one-sentence definition precise enough for another coder to apply.\n",
    if (valence) "- When respondents differ in direction (praise vs. criticism), make separate themes and set valence.\n" else "",
    "- For each theme list the ids of 2 to 5 responses that clearly express it, using only ids shown below.\n",
    "- Do not create themes for blank, off-topic or non-answers.\n",
    "- Return at most ", max(4, max_themes), " themes.")
  item_props <- list(name = list(type = "string"), definition = list(type = "string"))
  if (valence) item_props$valence <- list(type = "string", enum = list("positive", "negative", "neutral", "mixed"))
  item_props$example_ids <- list(type = "array", items = list(type = "string"))
  schema_map <- list(type = "object", properties = list(themes = list(type = "array", items = list(
    type = "object", properties = item_props, required = as.list(names(item_props)), additionalProperties = FALSE))),
    required = list("themes"), additionalProperties = FALSE)
  if (structured_mode(m) %in% c("json_object", "prompt")) sys_map <- paste0(sys_map, "\n\nReply with only JSON matching this schema:\n", to_json(schema_map))

  # 1. map ----------------------------------------------------------------------
  reqs <- list(); chunk_map <- list()
  for (p in seq_len(n_passes)) {
    set.seed(seed + p - 1)
    ord <- sample.int(length(ids))
    tok <- est_tokens(texts_c[ord]) + 4
    grp <- (cumsum(tok) - 1) %/% chunk_tokens
    for (g in unique(grp)) {
      ix <- ord[grp == g]
      short <- paste0("R", seq_along(ix))
      key <- sprintf("p%dc%d", p, length(chunk_map) + 1)
      chunk_map[[key]] <- list(pass = p, short = short, ids = ids[ix])
      user <- paste0("RESPONSES (", length(ix), "):\n\n", paste(sprintf("[%s] %s", short, texts_c[ix]), collapse = "\n\n"))
      reqs[[length(reqs) + 1]] <- list(id = key, system = sys_map, user = user, schema = schema_map,
                                       temperature = temperature, seed = seed + length(reqs), max_tokens = 3000)
    }
  }
  lc_msg(sprintf("Discovery: %d passes x ~%d chunks (%d requests) over %d responses.", n_passes,
                 round(length(reqs) / n_passes), length(reqs), length(ids)), verbose = verbose)
  tag <- substr(hash_obj(list(ids, texts_c, sys_map, m$model, temperature, seed, chunk_tokens)), 1, 10)
  cache_dir <- file.path(output_dir, "cache")
  maps <- run_raw_requests(m, reqs, file.path(cache_dir, paste0("themes_map_", tag, ".jsonl")), conc, verbose, "discover")

  # 2. ground -------------------------------------------------------------------
  cand <- list()
  for (key in names(chunk_map)) {
    mp <- maps[[key]]; cm <- chunk_map[[key]]
    if (is.null(mp) || !is.list(mp$themes)) next
    for (th in mp$themes) {
      sid <- trimws(gsub("[\\[\\]]", "", as.character(unlist(th$example_ids))))
      real <- unique(cm$ids[match(sid, cm$short)]); real <- real[!is.na(real)]
      cand[[length(cand) + 1]] <- data.frame(pass = cm$pass, chunk = key, name = as_cell(th$name),
                                             definition = as_cell(th$definition), valence = as_cell(th$valence),
                                             n_examples = length(real), example_ids = paste(real, collapse = "|"),
                                             cited = length(sid), stringsAsFactors = FALSE)
    }
  }
  if (!length(cand)) stopf("No candidate themes were returned. Check the model with check_model().")
  cand <- do.call(rbind, cand)
  cand$cand_id <- paste0("C", seq_len(nrow(cand)))
  n_ungrounded <- sum(cand$n_examples == 0)
  if (require_evidence && n_ungrounded) {
    lc_msg(sprintf("Dropped %d candidate theme(s) that cited no real responses.", n_ungrounded), verbose = verbose)
    cand_used <- cand[cand$n_examples > 0, , drop = FALSE]
  } else cand_used <- cand
  lc_msg(sprintf("%d candidate themes from %d passes; merging (%s).", nrow(cand_used), n_passes, merge), verbose = verbose)

  # 3. merge --------------------------------------------------------------------
  units <- data.frame(unit_id = cand_used$cand_id, name = cand_used$name, definition = cand_used$definition,
                      members = cand_used$cand_id, stringsAsFactors = FALSE)
  if (merge %in% c("embedding", "both")) {
    units <- embed_cluster(m, units, embedding_model, similarity_threshold,
                           if (merge == "embedding") max_themes else NULL, verbose)
  }
  if (merge %in% c("llm", "both")) {
    final <- llm_merge(m, units, max_themes, valence, q, ctx_len, cache_dir, tag, seed, verbose)
  } else {
    final <- data.frame(name = units$name, definition = units$definition, include = NA_character_,
                        exclude = NA_character_, members = units$members, stringsAsFactors = FALSE)
  }

  # 4. support, stability, saturation -------------------------------------------
  cand$final_theme <- NA_character_
  for (i in seq_len(nrow(final))) {
    mem <- strsplit(final$members[i], "|", fixed = TRUE)[[1]]
    cand$final_theme[cand$cand_id %in% mem & is.na(cand$final_theme)] <- final$name[i]
  }
  final$n_candidates <- vapply(final$name, function(n) sum(cand$final_theme %in% n), 0)
  final$passes_found <- vapply(final$name, function(n) length(unique(cand$pass[cand$final_theme %in% n])), 0)
  final$stability <- final$passes_found / n_passes
  sup <- lapply(final$name, function(n) unique(unlist(strsplit(cand$example_ids[cand$final_theme %in% n], "|", fixed = TRUE))))
  sup <- lapply(sup, function(s) s[nzchar(s)])
  final$n_support <- lengths(sup)
  final$support_ids <- vapply(sup, paste, "", collapse = "|")
  final$examples <- vapply(sup, function(s) {
    if (!length(s)) return(NA_character_)
    tx <- texts[match(utils::head(s, 3), ids)]
    paste(sprintf("\"%s\"", substr(gsub("\\s+", " ", tx), 1, 220)), collapse = " || ")
  }, "")
  dropped <- final[final$n_support < min_support, , drop = FALSE]
  final <- final[final$n_support >= min_support, , drop = FALSE]
  if (nrow(dropped)) lc_msg(sprintf("Dropped %d theme(s) with fewer than %d supporting responses: %s", nrow(dropped), min_support,
                                    paste(dropped$name, collapse = "; ")), verbose = verbose)
  if (!nrow(final)) stopf("No theme had enough support (min_support = %d).", min_support)
  final <- final[order(-final$n_support), , drop = FALSE]
  sat_order <- unique(cand$chunk)
  seen <- character()
  sat <- do.call(rbind, lapply(seq_along(sat_order), function(s) {
    th <- unique(stats::na.omit(cand$final_theme[cand$chunk == sat_order[s]]))
    new <- setdiff(th, seen); seen <<- c(seen, new)
    data.frame(step = s, chunk = sat_order[s], pass = cand$pass[cand$chunk == sat_order[s]][1],
               new_themes = length(new), cumulative = length(seen))
  }))
  unassigned <- sum(is.na(cand$final_theme) & cand$n_examples > 0)

  cb <- llm_task(categories = data.frame(label = final$name, description = final$definition, include = final$include,
                                         exclude = final$exclude, examples = final$examples, stringsAsFactors = FALSE),
                 type = "multi", context = paste(q, collapse = "\n") %||% NULL, confidence = FALSE,
                 name = "discovered_themes")
  if (!length(q)) cb$context <- NULL
  cb$themes <- data.frame(theme = final$name, definition = final$definition, include = final$include, exclude = final$exclude,
                          n_support = final$n_support, n_candidates = final$n_candidates, passes_found = final$passes_found,
                          stability = round(final$stability, 2), examples = final$examples, support_ids = final$support_ids,
                          stringsAsFactors = FALSE)
  cb$candidates <- cand
  cb$dropped <- dropped
  cb$saturation <- sat
  cb$discovery <- list(model = m$name, n_responses = length(ids), n_passes = n_passes, chunk_tokens = chunk_tokens,
                       merge = merge, max_themes = max_themes, granularity = granularity, valence = valence,
                       n_candidates = nrow(cand), n_ungrounded = n_ungrounded, unassigned_candidates = unassigned,
                       system_prompt = sys_map)
  class(cb) <- c("llm_codebook", class(cb))
  if (verbose) print(cb)
  cb
}

#' @export
print.llm_codebook <- function(x, ...) {
  d <- x$discovery
  cat(sprintf("<llm_codebook> %d themes from %d responses (%d passes, %d candidates, merge = %s)\n",
              nrow(x$themes), d$n_responses, d$n_passes, d$n_candidates, d$merge))
  for (i in seq_len(nrow(x$themes))) {
    t <- x$themes[i, ]
    cat(sprintf("  %2d. %s  [support %d, found in %d/%d passes]\n      %s\n", i, t$theme, t$n_support, t$passes_found,
                d$n_passes, substr(t$definition %||% "", 1, 160)))
  }
  sat <- x$saturation
  if (nrow(sat) > 2) {
    last <- utils::tail(sat, max(2, ceiling(nrow(sat) / 3)))
    cat(sprintf("Saturation: last %d chunks added %d new theme(s)%s\n", nrow(last), sum(last$new_themes),
                if (sum(last$new_themes) == 0) " (themes look saturated)" else " (consider more passes or data)"))
  }
  invisible(x)
}

llm_merge <- function(m, units, max_themes, valence, q, ctx_len, cache_dir, tag, seed, verbose) {
  schema <- list(type = "object", properties = list(
    themes = list(type = "array", items = list(type = "object", properties = list(
      name = list(type = "string"), definition = list(type = "string"),
      include = list(type = "string"), exclude = list(type = "string"),
      candidate_ids = list(type = "array", items = list(type = "string"))),
      required = list("name", "definition", "include", "exclude", "candidate_ids"), additionalProperties = FALSE)),
    discarded_ids = list(type = "array", items = list(type = "string"))),
    required = list("themes", "discarded_ids"), additionalProperties = FALSE)
  sys <- function(k) paste0(
    "You are consolidating an inductive thematic analysis. Independent passes over the data produced the candidate themes below; many are duplicates or near-duplicates.\n",
    if (length(q)) paste0(paste(q, collapse = "\n"), "\n") else "",
    "Produce a codebook of at most ", k, " distinct themes that together cover the substantive candidates.\n",
    "- Merge candidates that describe the same idea; keep genuinely different ideas separate.\n",
    if (valence) "- Keep positive and negative views of the same topic as separate themes.\n" else "",
    "- For each theme give a short name (at most 6 words), a definition, inclusion criteria (what counts), exclusion criteria (what does not, and how it differs from the closest other theme), and the ids of ALL candidates merged into it.\n",
    "- Every candidate id must appear in exactly one theme's candidate_ids, or in discarded_ids if it is not a substantive theme.",
    if (structured_mode(m) %in% c("json_object", "prompt")) paste0("\n\nReply with only JSON matching this schema:\n", to_json(schema)) else "")
  fmt <- function(u) paste(sprintf("%s: %s - %s", u$unit_id, u$name, u$definition), collapse = "\n")
  budget <- max(1500, floor(ctx_len * 0.5))
  level <- 0
  while (TRUE) {
    level <- level + 1
    groups <- list(); cur <- c(); tok <- 0
    for (i in seq_len(nrow(units))) {
      t <- est_tokens(paste(units$name[i], units$definition[i])) + 8
      if (tok + t > budget && length(cur)) { groups[[length(groups) + 1]] <- cur; cur <- c(); tok <- 0 }
      cur <- c(cur, i); tok <- tok + t
    }
    if (length(cur)) groups[[length(groups) + 1]] <- cur
    final_level <- length(groups) == 1
    k <- if (final_level) max_themes else max_themes * 2
    reqs <- lapply(seq_along(groups), function(g) list(
      id = sprintf("merge_l%d_g%d", level, g), system = sys(k),
      user = paste0("CANDIDATE THEMES (", length(groups[[g]]), "):\n", fmt(units[groups[[g]], , drop = FALSE])),
      schema = schema, temperature = 0, seed = seed, max_tokens = 6000))
    out <- run_raw_requests(m, reqs, file.path(cache_dir, paste0("themes_merge_", tag, ".jsonl")), 4, verbose, "merge")
    new_units <- list()
    for (g in seq_along(groups)) {
      res <- out[[reqs[[g]]$id]]
      gu <- units[groups[[g]], , drop = FALSE]
      if (is.null(res) || !is.list(res$themes)) { new_units[[length(new_units) + 1]] <- gu; next }
      used <- character()
      for (th in res$themes) {
        cids <- intersect(trimws(as.character(unlist(th$candidate_ids))), gu$unit_id)
        cids <- setdiff(cids, used); used <- c(used, cids)
        mem <- paste(unlist(strsplit(gu$members[gu$unit_id %in% cids], "|", fixed = TRUE)), collapse = "|")
        if (!nzchar(mem)) next
        new_units[[length(new_units) + 1]] <- data.frame(unit_id = NA_character_, name = as_cell(th$name),
          definition = as_cell(th$definition), include = as_cell(th$include), exclude = as_cell(th$exclude),
          members = mem, stringsAsFactors = FALSE)
      }
    }
    nu <- do.call(rbind, lapply(new_units, function(d) { for (c in c("include", "exclude")) if (is.null(d[[c]])) d[[c]] <- NA_character_; d[, c("unit_id", "name", "definition", "include", "exclude", "members")] }))
    nu$unit_id <- paste0("T", seq_len(nrow(nu)))
    if (final_level || nrow(nu) >= nrow(units)) {
      return(nu[, c("name", "definition", "include", "exclude", "members")])
    }
    units <- nu
  }
}

embed_texts <- function(m, model_id, texts, batch = 64) {
  url <- sub("/chat/completions$", "/embeddings", m$chat_url)
  hd <- auth_headers(m$api_key)
  out <- list()
  for (s in seq(1, length(texts), by = batch)) {
    part <- texts[s:min(length(texts), s + batch - 1)]
    r <- http_call(url, body = list(model = model_id, input = as.list(part)), headers = hd, timeout = 300)
    if (r$status != 200) stopf("Embedding request failed (%s): %s", r$status, substr(r$text, 1, 300))
    out <- c(out, lapply(r$json$data, function(d) as.numeric(unlist(d$embedding))))
  }
  do.call(rbind, out)
}

embed_cluster <- function(m, units, embedding_model, threshold, k_max, verbose) {
  E <- embed_texts(m, embedding_model, paste0(units$name, ": ", units$definition))
  E <- E / sqrt(rowSums(E^2))
  S <- E %*% t(E)
  if (nrow(units) < 2) return(units)
  hc <- stats::hclust(stats::as.dist(1 - S), method = "average")
  cl <- stats::cutree(hc, h = 1 - threshold)
  if (!is.null(k_max) && max(cl) > k_max) cl <- stats::cutree(hc, k = k_max)
  lc_msg(sprintf("Embedding clustering: %d candidates -> %d clusters.", nrow(units), max(cl)), verbose = verbose)
  do.call(rbind, lapply(sort(unique(cl)), function(c) {
    ix <- which(cl == c)
    med <- ix[which.max(rowSums(S[ix, ix, drop = FALSE]))]
    data.frame(unit_id = paste0("K", c), name = units$name[med], definition = units$definition[med],
               members = paste(units$members[ix], collapse = "|"), stringsAsFactors = FALSE)
  }))
}

#' Discover themes, (optionally) review them, and code every response
#'
#' A one-call version of the workflow: [llm_discover_themes()] -> human
#' review -> [llm_categorize()] with the codebook as a multi-label task and
#' repeated runs -> theme prevalence table. Returns per-response theme
#' proportions (share of runs that applied each theme, like the old
#' "averaged tags") and present/absent calls.
#'
#' @inheritParams llm_categorize
#' @param models Model(s) used to apply the codebook.
#' @param discovery_model Model used for discovery (default: first of `models`).
#' @param codebook Skip discovery and use this codebook (an `llm_task`, or a
#'   path to a codebook file).
#' @param review `"none"`, `"interactive"` (print and ask before coding), or
#'   `"file"` (write the codebook for editing and stop; rerun with
#'   `codebook = <path>`).
#' @param refine `"suggest"`: after coding, run discovery on responses no
#'   theme fits and return suggested additional themes.
#' @param separate When several text columns are given, analyse each column
#'   separately (one result per column) instead of combining them.
#' @param verbose Print progress and messages.
#' @param discover_args List of extra arguments for [llm_discover_themes()].
#' @param ... Passed to [llm_categorize()].
#' @export
llm_thematic_analysis <- function(data, text = NULL, id = NULL, models = llm_model(), discovery_model = NULL,
                                  codebook = NULL, review = c("none", "interactive", "file"),
                                  n_runs = 5, temperature = 0.7, refine = c("none", "suggest"),
                                  separate = TRUE, output_dir = "llm_output", discover_args = list(),
                                  verbose = TRUE, ...) {
  review <- match.arg(review); refine <- match.arg(refine)
  if (length(text) > 1 && separate) {
    out <- lapply(text, function(tc) {
      lc_msg("\n=== ", tc, " ===", verbose = verbose)
      llm_thematic_analysis(data, tc, id, models, discovery_model, codebook, review, n_runs, temperature, refine,
                            separate, file.path(output_dir, slugify(tc)), discover_args, verbose, ...)
    })
    names(out) <- text
    class(out) <- "llm_thematic_list"
    return(out)
  }
  models <- as_model_list(models)
  dm <- discovery_model %||% models[[1]]
  if (is.character(codebook)) codebook <- read_codebook(codebook, type = "multi")
  if (is.null(codebook)) {
    codebook <- do.call(llm_discover_themes, c(list(data = data, text = text, id = id, model = dm,
                                                    output_dir = output_dir, verbose = verbose), discover_args))
  }
  if (codebook$type != "multi") codebook$type <- "multi"
  if (is.null(codebook$codebook$key)) codebook$codebook$key <- slugify(codebook$codebook$label)
  cb_path <- file.path(output_dir, paste0(slugify(paste(text, collapse = "_")), "_codebook.xlsx"))
  if (review == "file") {
    dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
    write_codebook(codebook, cb_path)
    lc_msg("Codebook written to ", cb_path, ". Edit it (rename, merge, delete or add themes), then rerun with codebook = \"", cb_path, "\".", verbose = TRUE)
    return(invisible(structure(list(codebook = codebook, codebook_file = cb_path, result = NULL), class = "llm_thematic")))
  }
  if (review == "interactive" && interactive()) {
    print(codebook)
    ans <- tolower(substr(readline("Apply this codebook to all responses? [y]es / [e]dit in a file and stop / [n]o: "), 1, 1))
    if (ans == "e") {
      dir.create(output_dir, recursive = TRUE, showWarnings = FALSE); write_codebook(codebook, cb_path)
      lc_msg("Codebook written to ", cb_path, ". Rerun with codebook = \"", cb_path, "\" after editing.")
      return(invisible(structure(list(codebook = codebook, codebook_file = cb_path, result = NULL), class = "llm_thematic")))
    }
    if (ans == "n") return(invisible(structure(list(codebook = codebook, result = NULL), class = "llm_thematic")))
  }
  cat_args <- utils::modifyList(list(na_strings = c("NA", "N/A", "n/a", "na", "none", "None", "-", ".")), list(...))
  res <- do.call(llm_categorize, c(list(data = data, task = codebook, models = models, text = text, id = id,
                                        n_runs = n_runs, temperature = temperature, output_dir = output_dir,
                                        verbose = verbose), cat_args))
  cons <- res$consensus[!res$consensus$empty, , drop = FALSE]
  keys <- codebook$codebook$key
  prev <- data.frame(theme = codebook$codebook$label,
                     n_present = vapply(keys, function(k) sum(cons[[k]], na.rm = TRUE), 0),
                     pct_present = vapply(keys, function(k) round(100 * mean(cons[[k]], na.rm = TRUE), 1), 0),
                     mean_proportion = vapply(keys, function(k) round(mean(cons[[paste0("prop_", k)]], na.rm = TRUE), 3), 0),
                     stringsAsFactors = FALSE, row.names = NULL)
  if (!is.null(res$agreement$per_category)) prev$alpha_between_models <- round(res$agreement$per_category$alpha, 3)
  prev <- prev[order(-prev$n_present), , drop = FALSE]
  out <- structure(list(codebook = codebook, result = res, prevalence = prev,
                        uncoded = cons$id[cons$uncoded %in% TRUE]), class = "llm_thematic")
  if (refine == "suggest" && length(out$uncoded) >= 8) {
    lc_msg(sprintf("Looking for themes among %d uncoded responses...", length(out$uncoded)), verbose = verbose)
    sub <- res$data[res$consensus$uncoded %in% TRUE, , drop = FALSE]
    out$suggested <- tryCatch(do.call(llm_discover_themes, c(list(data = sub, text = text, id = id %||% ".id", model = dm,
                                                                   max_themes = 5, min_support = 2, output_dir = output_dir,
                                                                   verbose = FALSE), discover_args))$themes,
                              error = function(e) NULL)
  }
  if (verbose) print(out)
  write_results(out, output_dir, paste0(slugify(paste(text, collapse = "_")), "_thematic"), formats = c("csv", "xlsx", "rds"), verbose = FALSE)
  invisible(out)
}

#' @export
print.llm_thematic <- function(x, ...) {
  if (is.null(x$result)) { print(x$codebook); return(invisible(x)) }
  cat("\n<llm_thematic>", nrow(x$codebook$codebook), "themes applied to", sum(!x$result$consensus$empty), "responses\n")
  print(x$prevalence, row.names = FALSE)
  cat("Uncoded responses:", length(x$uncoded), "\n")
  if (!is.null(x$suggested) && nrow(x$suggested)) {
    cat("Suggested additional themes (from uncoded responses):\n")
    for (i in seq_len(nrow(x$suggested))) cat("  -", x$suggested$theme[i], ":", substr(x$suggested$definition[i], 1, 120), "\n")
  }
  invisible(x)
}

#' Combine codebooks (e.g. add suggested themes)
#' @param ... `llm_task`/`llm_codebook` objects or codebook data frames.
#' @export
combine_codebooks <- function(...) {
  parts <- list(...)
  dfs <- lapply(parts, function(p) if (inherits(p, "llm_task")) p$codebook else parse_categories(p))
  cb <- do.call(rbind, lapply(dfs, function(d) d[, c("code", "label", "description", "include", "exclude", "examples")]))
  cb <- cb[!duplicated(tolower(cb$label)), , drop = FALSE]
  first <- Filter(function(p) inherits(p, "llm_task"), parts)
  base <- if (length(first)) first[[1]] else llm_task(categories = cb$label, type = "multi")
  llm_task(categories = cb, type = base$type, context = base$context, instructions = base$instructions,
           reasoning = base$reasoning, confidence = base$confidence, evidence = base$evidence)
}
