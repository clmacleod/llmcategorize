# Combine runs (models x repeats) into one consensus per item ---------------

split_key <- function(k) {
  p <- strsplit(k, "\001", fixed = TRUE)
  list(id = vapply(p, `[`, "", 1), label = vapply(p, function(x) if (length(x) > 1) x[2] else NA_character_, ""))
}

valid_rows <- function(runs) {
  ok <- runs$status == "ok"
  if (!is.null(runs$valid)) ok <- ok & !(runs$valid %in% FALSE)
  ok
}

#' @noRd
aggregate_runs <- function(runs, ids, task, method = "majority", tie_break = "confidence",
                           min_agreement = 0.5, review_threshold = 0.75, unclear_votes = "count",
                           multi_threshold = 0.5, ordinal_method = "median", array_method = "majority",
                           seed = 1) {
  base <- data.frame(id = ids, stringsAsFactors = FALSE)
  n_tot <- tabulate(match(runs$id, ids), length(ids))
  n_fail <- tabulate(match(runs$id[runs$status != "ok"], ids), length(ids))
  base$n_runs <- n_tot
  base$n_failed <- n_fail
  out <- switch(task$type,
    single = agg_single(runs, ids, task, method, tie_break, min_agreement, review_threshold, unclear_votes, seed),
    ordinal = agg_ordinal(runs, ids, task, ordinal_method, review_threshold),
    multi = agg_multi(runs, ids, task, method, multi_threshold, review_threshold),
    extract = agg_extract(runs, ids, task, array_method, review_threshold))
  cbind(base, out[, setdiff(names(out), "id"), drop = FALSE])
}

agg_single <- function(runs, ids, task, method, tie_break, min_agreement, review_threshold, unclear_votes, seed) {
  ul <- if (task$unclear) task$unclear_label else NA_character_
  labs <- task_labels(task)
  R <- runs[valid_rows(runs) & !is.na(runs$label), , drop = FALSE]
  n_unclear <- tabulate(match(R$id[!is.na(ul) & R$label %in% ul], ids), length(ids))
  V <- if (unclear_votes == "ignore" && !is.na(ul)) R[R$label != ul, , drop = FALSE] else R
  conf <- ifelse(is.na(V$confidence), 0.5, V$confidence)
  wt <- V$weight %||% rep(1, nrow(V))
  w <- switch(method,
    weighted = wt,
    confidence = conf * wt,
    logprob = ifelse(!is.na(V$label_prob), V$label_prob, conf) * wt,
    rep(1, nrow(V)))
  if (method == "mean_prob" && nrow(V)) {
    # expand per-run probability distributions (fallback: one-hot on the label)
    rows <- lapply(seq_len(nrow(V)), function(i) {
      d <- if (!is.na(V$label_dist[i])) safe_from_json(V$label_dist[i]) else NULL
      if (is.null(d) || !length(d)) d <- stats::setNames(list(1), V$label[i])
      data.frame(id = V$id[i], label = names(d), p = as.numeric(unlist(d)) * wt[i], stringsAsFactors = FALSE)
    })
    E <- do.call(rbind, rows)
    sc <- rowsum(E$p, paste(E$id, E$label, sep = "\001"))
    score_key <- rownames(sc); score <- sc[, 1]
  } else {
    sc <- if (nrow(V)) rowsum(w, paste(V$id, V$label, sep = "\001")) else matrix(numeric(), 0, 1)
    score_key <- rownames(sc); score <- sc[, 1]
  }
  key_all <- paste(V$id, V$label, sep = "\001")
  cnt <- tabulate(match(key_all, score_key), length(score_key))
  tb_raw <- if (nrow(V)) rowsum(conf, key_all) else matrix(numeric(), 0, 1)
  tb <- tb_raw[match(score_key, rownames(tb_raw)), 1]
  tb[is.na(tb)] <- 0
  if (is.null(score_key)) score_key <- character()
  kk <- split_key(score_key)
  S <- data.frame(id = kk$id, label = kk$label, score = score, votes = cnt, tb = tb,
                  rank = match(kk$label, labs), stringsAsFactors = FALSE)
  S$rnd <- if (tie_break == "random") { set.seed(seed); stats::runif(nrow(S)) } else rep(0, nrow(S))
  ord <- if (tie_break == "confidence") order(S$id, -S$score, -S$tb, S$rank) else
         if (tie_break == "random") order(S$id, -S$score, S$rnd) else order(S$id, -S$score, S$rank)
  S <- S[ord, , drop = FALSE]
  first <- !duplicated(S$id)
  W <- S[first, , drop = FALSE]
  S2 <- S[!first, , drop = FALSE]; S2 <- S2[!duplicated(S2$id), , drop = FALSE]
  n_valid <- tabulate(match(V$id, ids), length(ids))
  out <- data.frame(id = ids, stringsAsFactors = FALSE)
  m <- match(ids, W$id); m2 <- match(ids, S2$id)
  out$label <- W$label[m]
  out$votes <- ifelse(is.na(m), 0L, W$votes[m])
  out$n_valid <- n_valid
  out$vote_share <- ifelse(n_valid > 0, out$votes / n_valid, NA_real_)
  tot_score <- tapply(S$score, S$id, sum)
  out$weighted_share <- ifelse(is.na(m), NA_real_, W$score[m] / as.numeric(tot_score[ids]))
  out$runner_up <- S2$label[m2]
  out$runner_up_share <- ifelse(is.na(m2), 0, S2$votes[m2] / pmax(n_valid, 1))
  out$tie <- !is.na(m2) & !is.na(m) & abs(W$score[m] - ifelse(is.na(m2), -Inf, S2$score[m2])) < 1e-9
  if (tie_break == "unclear") out$label[out$tie] <- if (!is.na(ul)) ul else NA_character_
  if (method == "unanimous") out$label[!(out$vote_share %in% 1)] <- NA_character_
  if (method == "threshold") out$label[is.na(out$vote_share) | out$vote_share < min_agreement] <- NA_character_
  out$n_unclear <- n_unclear
  # confidence / probability of runs that voted for the final label
  win_key <- paste(out$id, out$label, sep = "\001")
  rk <- paste(R$id, R$label, sep = "\001")
  out$mean_confidence <- as.numeric(tapply(R$confidence, rk, mean, na.rm = TRUE)[win_key])
  out$mean_label_prob <- if (!is.null(R$label_prob)) as.numeric(tapply(R$label_prob, rk, mean, na.rm = TRUE)[win_key]) else NA_real_
  out$mean_confidence[is.nan(out$mean_confidence)] <- NA; out$mean_label_prob[is.nan(out$mean_label_prob)] <- NA
  # normalized vote entropy (0 = full agreement)
  ent <- tapply(S$votes, S$id, function(v) { p <- v / sum(v); if (length(p) < 2) 0 else -sum(p * log(p)) / log(length(labs)) })
  out$vote_entropy <- as.numeric(ent[ids]); out$vote_entropy[is.na(out$vote_entropy)] <- NA
  # representative reasoning / evidence: most confident run with the final label
  Rw <- R[rk %in% win_key, , drop = FALSE]
  if (nrow(Rw)) {
    Rw <- Rw[order(Rw$id, -ifelse(is.na(Rw$confidence), 0, Rw$confidence)), , drop = FALSE]
    Rw <- Rw[!duplicated(Rw$id), , drop = FALSE]
    mm <- match(ids, Rw$id)
    out$reasoning <- Rw$reasoning[mm]
    out$evidence <- if (!is.null(Rw$evidence)) Rw$evidence[mm] else NA_character_
  } else { out$reasoning <- NA_character_; out$evidence <- NA_character_ }
  if (any(!is.na(task$codebook$code))) out$code <- task$codebook$code[match(out$label, task$codebook$label)]
  out$needs_review <- is.na(out$label) | out$n_valid == 0 | out$vote_share < review_threshold | out$tie |
    (!is.na(ul) & out$label %in% ul)
  out$needs_review[is.na(out$needs_review)] <- TRUE
  out
}

agg_ordinal <- function(runs, ids, task, method, review_threshold) {
  lv <- task$levels$value
  ul <- if (task$unclear) task$unclear_label else NA_character_
  R <- runs[valid_rows(runs) & !is.na(runs$rating), , drop = FALSE]
  R$pos <- match(R$rating, lv)
  n_unclear <- tabulate(match(R$id[is.na(R$pos)], ids), length(ids))
  N <- R[!is.na(R$pos), , drop = FALSE]
  sp <- split(N$pos, factor(N$id, levels = ids))
  pick <- vapply(sp, function(p) {
    if (!length(p)) return(NA_real_)
    switch(method,
      mean = round(mean(p)),
      majority = { t <- table(p); md <- as.numeric(names(t)[t == max(t)]); sort(md)[ceiling(length(md) / 2)] },
      sort(p)[ceiling(length(p) / 2)])
  }, numeric(1))
  out <- data.frame(id = ids, stringsAsFactors = FALSE)
  out$rating <- lv[pick]
  out$rating_mean <- vapply(sp, function(p) if (length(p)) mean(p) else NA_real_, numeric(1))
  out$rating_sd <- vapply(sp, function(p) if (length(p) > 1) stats::sd(p) else NA_real_, numeric(1))
  out$n_valid <- lengths(sp)
  out$vote_share <- mapply(function(p, k) if (length(p)) mean(p == k) else NA_real_, sp, pick)
  out$n_unclear <- n_unclear
  if (!is.na(ul)) out$rating[is.na(out$rating) & out$n_unclear > 0] <- ul
  rk <- paste(R$id, R$rating, sep = "\001")
  out$mean_confidence <- as.numeric(tapply(R$confidence, rk, mean, na.rm = TRUE)[paste(out$id, out$rating, sep = "\001")])
  out$needs_review <- is.na(out$rating) | is.na(out$vote_share) | out$vote_share < review_threshold |
    (!is.na(ul) & out$rating %in% ul)
  out
}

agg_multi <- function(runs, ids, task, method, threshold, review_threshold) {
  keys <- task$codebook$key
  R <- runs[valid_rows(runs), , drop = FALSE]
  wt <- if (method == "weighted") (R$weight %||% rep(1, nrow(R))) else rep(1, nrow(R))
  out <- data.frame(id = ids, stringsAsFactors = FALSE)
  out$n_valid <- tabulate(match(R$id, ids), length(ids))
  amb <- rep(FALSE, length(ids)); present_labels <- vector("list", length(ids))
  for (j in seq_along(keys)) {
    k <- keys[j]
    v <- as.numeric(R[[paste0("lab__", k)]])
    if (method %in% c("mean_prob", "logprob") && !is.null(R[[paste0("prob__", k)]])) {
      pv <- R[[paste0("prob__", k)]]
      v <- ifelse(is.na(pv), v, pv)
    }
    have <- !is.na(v)
    s <- matrix(0, length(ids), 2, dimnames = list(ids, NULL))
    if (nrow(R)) {
      s0 <- rowsum(cbind(ifelse(have, v * wt, 0), ifelse(have, wt, 0)), R$id)
      s[rownames(s0), ] <- s0
    }
    prop <- ifelse(s[, 2] > 0, s[, 1] / s[, 2], NA_real_)
    out[[paste0("prop_", k)]] <- prop
    out[[k]] <- prop >= threshold
    amb <- amb | (!is.na(prop) & prop > (1 - review_threshold) & prop < review_threshold)
  }
  pres <- as.matrix(out[, keys, drop = FALSE])
  out$n_labels <- rowSums(pres, na.rm = TRUE)
  out$labels <- apply(pres, 1, function(r) paste(task$codebook$label[which(r)], collapse = "; "))
  out$uncoded <- out$n_valid > 0 & out$n_labels == 0
  out$needs_review <- out$n_valid == 0 | amb
  out
}

agg_extract <- function(runs, ids, task, array_method, review_threshold) {
  R <- runs[valid_rows(runs), , drop = FALSE]
  out <- data.frame(id = ids, stringsAsFactors = FALSE)
  out$n_valid <- tabulate(match(R$id, ids), length(ids))
  agree_all <- matrix(NA_real_, length(ids), length(task$fields))
  for (j in seq_along(task$fields)) {
    nm <- names(task$fields)[j]; f <- task$fields[[nm]]
    col <- R[[paste0("fld__", nm)]]
    sp <- split(col, factor(R$id, levels = ids))
    if (f$type == "array") {
      res <- lapply(sp, function(vals) {
        arrs <- lapply(vals, function(v) { a <- safe_from_json(v); if (is.null(a)) character() else trimws(as.character(unlist(a))) })
        arrs <- arrs[!vapply(vals, is.na, logical(1))]
        if (!length(arrs)) return(list(v = NA_character_, a = NA_real_))
        norm <- lapply(arrs, function(a) unique(tolower(a)))
        allv <- unlist(norm)
        keep <- switch(array_method,
          union = unique(allv),
          intersection = Reduce(intersect, norm),
          names(which(table(allv) >= length(arrs) / 2)))
        disp <- unique(unlist(arrs))[match(keep, tolower(unique(unlist(arrs))))]
        a <- mean(vapply(norm, function(x) setequal(x, keep), logical(1)))
        list(v = paste(disp, collapse = "; "), a = a)
      })
    } else {
      res <- lapply(sp, function(vals) {
        vals <- vals[!is.na(vals)]
        if (!length(vals)) return(list(v = NA_character_, a = NA_real_))
        n <- tolower(trimws(vals)); t <- table(n); best <- names(t)[which.max(t)]
        list(v = vals[match(best, n)], a = max(t) / length(n))
      })
    }
    out[[nm]] <- vapply(res, function(r) r$v, character(1))
    out[[paste0("agree_", nm)]] <- vapply(res, function(r) r$a, numeric(1))
    agree_all[, j] <- out[[paste0("agree_", nm)]]
  }
  out$mean_field_agreement <- rowMeans(agree_all, na.rm = TRUE)
  out$mean_field_agreement[is.nan(out$mean_field_agreement)] <- NA
  out$needs_review <- out$n_valid == 0 | is.na(out$mean_field_agreement) | out$mean_field_agreement < review_threshold
  out
}

# Collapse chunk-level runs of long documents to one row per item/model/run.
collapse_chunks <- function(runs, task, how = "auto") {
  if (!nrow(runs) || all(runs$chunk %in% c(0, 1))) return(runs)
  if (how == "auto") how <- switch(task$type, single = "max_confidence", ordinal = "max", multi = "any", extract = "first")
  key <- paste(runs$id, runs$model, runs$run, sep = "\001")
  groups <- split(seq_len(nrow(runs)), key)
  rows <- lapply(groups, function(ix) {
    g <- runs[ix, , drop = FALSE]
    okg <- g[g$status == "ok", , drop = FALSE]
    if (!nrow(okg)) return(g[1, , drop = FALSE])
    if (task$type == "single") {
      ul <- task$unclear_label
      cand <- okg[!(okg$label %in% ul), , drop = FALSE]
      if (!nrow(cand)) cand <- okg
      if (how == "majority") {
        t <- table(cand$label); best <- names(t)[which.max(t)]
        r <- cand[cand$label == best, , drop = FALSE]; r <- r[which.max(ifelse(is.na(r$confidence), 0, r$confidence)), ]
      } else r <- cand[which.max(ifelse(is.na(cand$confidence), 0, cand$confidence)), , drop = FALSE]
    } else if (task$type == "ordinal") {
      pos <- match(okg$rating, task$levels$value)
      r <- okg[if (all(is.na(pos))) 1 else which.max(ifelse(is.na(pos), -Inf, pos)), , drop = FALSE]
    } else if (task$type == "multi") {
      r <- okg[1, , drop = FALSE]
      for (k in task$codebook$key) {
        lc <- paste0("lab__", k); pc <- paste0("prob__", k)
        r[[lc]] <- if (how == "majority") mean(okg[[lc]], na.rm = TRUE) >= 0.5 else any(okg[[lc]] %in% TRUE)
        if (!is.null(okg[[pc]])) r[[pc]] <- suppressWarnings(max(okg[[pc]], na.rm = TRUE))
      }
    } else {
      r <- okg[1, , drop = FALSE]
      for (nm in names(task$fields)) {
        fc <- paste0("fld__", nm)
        if (task$fields[[nm]]$type == "array") {
          vals <- unique(unlist(lapply(okg[[fc]], function(v) unlist(safe_from_json(v)))))
          r[[fc]] <- as.character(to_json(as.list(vals)))
        } else { v <- okg[[fc]][!is.na(okg[[fc]])]; r[[fc]] <- if (length(v)) v[1] else NA_character_ }
      }
    }
    r$chunk <- 0L
    r
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}
