# Agreement statistics and evaluation against human labels -------------------

#' Krippendorff's alpha
#'
#' @param ratings Matrix or data frame, items in rows and raters (models or
#'   runs) in columns; `NA` for missing ratings.
#' @param level `"nominal"`, `"ordinal"`, `"interval"` or `"ratio"`. Ordinal,
#'   interval and ratio need numeric (or orderable) values.
#' @return Alpha (1 = perfect agreement, 0 = chance level).
#' @export
kripp_alpha <- function(ratings, level = c("nominal", "ordinal", "interval", "ratio")) {
  level <- match.arg(level)
  M <- as.matrix(ratings)
  vals <- sort(unique(stats::na.omit(as.vector(M))))
  if (length(vals) < 2) return(if (length(vals) == 1) 1 else NA_real_)
  idx <- matrix(match(M, vals), nrow(M))
  K <- length(vals)
  o <- matrix(0, K, K)
  for (u in seq_len(nrow(idx))) {
    v <- idx[u, ]; v <- v[!is.na(v)]
    m <- length(v)
    if (m < 2) next
    t <- tabulate(v, K)
    o <- o + (outer(t, t) - diag(t)) / (m - 1)
  }
  nc <- rowSums(o); n <- sum(nc)
  if (n <= 1) return(NA_real_)
  num <- suppressWarnings(as.numeric(vals))
  d2 <- switch(level,
    nominal = 1 - diag(K),
    interval = outer(num, num, function(a, b) (a - b)^2),
    ratio = outer(num, num, function(a, b) ifelse(a + b == 0, 0, ((a - b) / (a + b))^2)),
    ordinal = {
      cs <- cumsum(nc)
      outer(seq_len(K), seq_len(K), function(c, k) {
        lo <- pmin(c, k); hi <- pmax(c, k)
        (cs[hi] - c(0, cs)[lo] - (nc[c] + nc[k]) / 2)^2
      })
    })
  Do <- sum(o * d2) / n
  De <- sum(outer(nc, nc) * d2) / (n * (n - 1))
  if (De == 0) return(1)
  1 - Do / De
}

#' Fleiss' kappa
#' @param counts Items x categories matrix of rating counts (each row sums to
#'   the same number of raters), or an items x raters matrix of labels
#'   (`raw = TRUE`, complete rows only are used).
#' @param raw `counts` holds raw labels (items x raters) rather than counts.
#' @export
fleiss_kappa <- function(counts, raw = FALSE) {
  if (raw) {
    M <- as.matrix(counts); M <- M[stats::complete.cases(M), , drop = FALSE]
    if (nrow(M) < 2) return(NA_real_)
    lv <- sort(unique(as.vector(M)))
    counts <- t(apply(M, 1, function(r) tabulate(match(r, lv), length(lv))))
  }
  counts <- as.matrix(counts)
  n <- rowSums(counts)
  if (length(unique(n)) != 1 || n[1] < 2) return(NA_real_)
  n <- n[1]; N <- nrow(counts)
  pj <- colSums(counts) / (N * n)
  Pi <- (rowSums(counts^2) - n) / (n * (n - 1))
  Pbar <- mean(Pi); Pe <- sum(pj^2)
  if (Pe == 1) return(1)
  (Pbar - Pe) / (1 - Pe)
}

#' Cohen's kappa (optionally weighted) between two raters
#' @param a,b Label vectors.
#' @param weights `"none"`, `"linear"` or `"quadratic"` (ordinal data; give `levels`).
#' @param levels Category order (needed for weighted kappa).
#' @export
cohen_kappa <- function(a, b, weights = c("none", "linear", "quadratic"), levels = NULL) {
  weights <- match.arg(weights)
  ok <- !is.na(a) & !is.na(b); a <- a[ok]; b <- b[ok]
  if (!length(a)) return(NA_real_)
  lv <- levels %||% sort(unique(c(a, b)))
  K <- length(lv)
  tab <- table(factor(a, lv), factor(b, lv))
  p <- tab / sum(tab)
  W <- switch(weights,
    none = diag(K),
    linear = 1 - abs(outer(seq_len(K), seq_len(K), "-")) / max(1, K - 1),
    quadratic = 1 - (outer(seq_len(K), seq_len(K), "-") / max(1, K - 1))^2)
  po <- sum(W * p); pe <- sum(W * outer(rowSums(p), colSums(p)))
  if (pe == 1) return(1)
  (po - pe) / (1 - pe)
}

rater_matrix <- function(runs, ids, value_col, level = c("model", "run")) {
  level <- match.arg(level)
  R <- runs[valid_rows(runs) & !is.na(runs[[value_col]]), , drop = FALSE]
  if (level == "run") {
    R$rater <- paste0(R$model, "#r", R$run)
    vals <- R[[value_col]]
  } else {
    # each model's modal answer across its runs
    key <- paste(R$id, R$model, sep = "\001")
    md <- tapply(R[[value_col]], key, function(v) { t <- table(v); names(t)[which.max(t)] })
    kk <- split_key(names(md))
    R <- data.frame(id = kk$id, rater = kk$label, stringsAsFactors = FALSE)
    vals <- as.character(md)
  }
  raters <- sort(unique(R$rater))
  M <- matrix(NA_character_, length(ids), length(raters), dimnames = list(ids, raters))
  M[cbind(match(R$id, ids), match(R$rater, raters))] <- as.character(vals)
  M
}

#' Agreement between models and between repeated runs
#'
#' @param x An `llm_result` from [llm_categorize()].
#' @param level Raters are `"model"` (each model's modal answer across its
#'   runs) or `"run"` (every model x run separately).
#' @return A list with `overall` (Krippendorff's alpha, Fleiss' kappa on
#'   complete items, mean pairwise percent agreement), `pairwise` (Cohen's
#'   kappa between raters), `within_model` (alpha across each model's repeated
#'   runs = self-consistency) and, for multi-label tasks, `per_category`.
#' @export
llm_agreement <- function(x, level = c("model", "run")) {
  level <- match.arg(level)
  runs <- x$runs; task <- x$task; ids <- x$consensus$id
  one <- function(col, lvl_type, lv = NULL) {
    M <- rater_matrix(runs, ids, col, level)
    if (ncol(M) < 2) return(list(alpha = NA, fleiss = NA, pct_agree = NA, n_raters = ncol(M), pairwise = NULL))
    Mn <- if (lvl_type != "nominal" && !is.null(lv)) matrix(match(M, lv), nrow(M), dimnames = dimnames(M)) else M
    pw <- matrix(NA_real_, ncol(M), ncol(M), dimnames = list(colnames(M), colnames(M)))
    pa <- c()
    for (i in seq_len(ncol(M))) for (j in seq_len(ncol(M))) if (i < j) {
      k <- cohen_kappa(M[, i], M[, j], if (lvl_type == "ordinal") "quadratic" else "none", lv)
      pw[i, j] <- pw[j, i] <- k
      ok <- !is.na(M[, i]) & !is.na(M[, j]); pa <- c(pa, mean(M[ok, i] == M[ok, j]))
    }
    list(alpha = kripp_alpha(Mn, lvl_type), fleiss = fleiss_kappa(M, raw = TRUE),
         pct_agree = mean(pa, na.rm = TRUE), n_raters = ncol(M), pairwise = pw)
  }
  out <- list(level = level)
  if (task$type %in% c("single", "ordinal")) {
    col <- if (task$type == "single") "label" else "rating"
    lt <- if (task$type == "single") "nominal" else "ordinal"
    lv <- if (task$type == "ordinal") task$levels$value else NULL
    o <- one(col, lt, lv)
    out$overall <- data.frame(alpha = o$alpha, fleiss_kappa = o$fleiss, pct_agreement = o$pct_agree, raters = o$n_raters)
    out$pairwise <- o$pairwise
    wm <- lapply(split(runs, runs$model), function(r) {
      if (length(unique(r$run)) < 2) return(NULL)
      M <- rater_matrix(r, ids, col, "run")
      Mn <- if (!is.null(lv)) matrix(match(M, lv), nrow(M)) else M
      data.frame(model = r$model[1], runs = ncol(M), alpha = kripp_alpha(Mn, lt))
    })
    wm <- do.call(rbind, wm)
    out$within_model <- wm
  } else if (task$type == "multi") {
    pc <- lapply(task$codebook$key, function(k) {
      o <- one(paste0("lab__", k), "nominal")
      data.frame(category = task$codebook$label[task$codebook$key == k], alpha = o$alpha, pct_agreement = o$pct_agree)
    })
    out$per_category <- do.call(rbind, pc)
    out$overall <- data.frame(mean_alpha = mean(out$per_category$alpha, na.rm = TRUE),
                              mean_pct_agreement = mean(out$per_category$pct_agreement, na.rm = TRUE))
  } else {
    out$per_field <- data.frame(field = names(task$fields),
                                mean_agreement = vapply(names(task$fields), function(n) mean(x$consensus[[paste0("agree_", n)]], na.rm = TRUE), numeric(1)))
  }
  class(out) <- "llm_agreement"
  out
}

#' @export
print.llm_agreement <- function(x, ...) {
  cat("<llm_agreement> raters =", x$level, "\n")
  if (!is.null(x$overall)) print(x$overall, row.names = FALSE, digits = 3)
  if (!is.null(x$within_model)) { cat("Self-consistency across repeated runs:\n"); print(x$within_model, row.names = FALSE, digits = 3) }
  if (!is.null(x$per_category)) { cat("Per category:\n"); print(x$per_category, row.names = FALSE, digits = 3) }
  if (!is.null(x$per_field)) print(x$per_field, row.names = FALSE, digits = 3)
  invisible(x)
}

# Evaluation -----------------------------------------------------------------

class_metrics <- function(pred, gold, labels = NULL) {
  ok <- !is.na(gold)
  pred <- pred[ok]; gold <- gold[ok]
  covered <- !is.na(pred)
  lv <- labels %||% sort(unique(c(gold, pred[covered])))
  cm <- table(predicted = factor(pred[covered], lv), gold = factor(gold[covered], lv))
  tp <- diag(cm); fp <- rowSums(cm) - tp; fn <- colSums(cm) - tp
  prec <- ifelse(tp + fp > 0, tp / (tp + fp), NA); rec <- ifelse(tp + fn > 0, tp / (tp + fn), NA)
  f1 <- ifelse(!is.na(prec) & !is.na(rec) & prec + rec > 0, 2 * prec * rec / (prec + rec), 0)
  support <- colSums(cm)
  per <- data.frame(label = lv, precision = prec, recall = rec, f1 = f1, support = as.integer(support), row.names = NULL)
  list(summary = data.frame(n = length(gold), coverage = mean(covered),
                            accuracy = if (any(covered)) mean(pred[covered] == gold[covered]) else NA,
                            macro_f1 = mean(f1[support > 0]), weighted_f1 = sum(f1 * support) / max(1, sum(support)),
                            kappa = cohen_kappa(pred[covered], gold[covered], levels = lv)),
       per_class = per, confusion = cm)
}

#' Evaluate results against human (gold-standard) labels
#'
#' @param x An `llm_result`.
#' @param gold A data frame with an id column and the true answer, or a named
#'   vector (names = ids). For multi-label tasks give either one column per
#'   category (0/1 or TRUE/FALSE, named by label or key) or one column of
#'   `;`-separated labels.
#' @param id,label Column names in `gold`.
#' @param by Evaluate the `"consensus"`, each `"model"` (modal answer across
#'   its runs), and/or each `"run"`.
#' @export
llm_evaluate <- function(x, gold, id = "id", label = NULL, by = c("consensus", "model")) {
  task <- x$task; ids <- x$consensus$id
  if (is.atomic(gold) && !is.null(names(gold))) gold <- data.frame(id = names(gold), label = unname(gold), stringsAsFactors = FALSE)
  gold <- as.data.frame(gold, stringsAsFactors = FALSE)
  gid <- as.character(gold[[id]])
  m <- match(ids, gid)
  out <- list()
  if (task$type %in% c("single", "ordinal")) {
    label <- label %||% intersect(c("label", "gold", "rating", "category"), names(gold))[1]
    g <- as.character(gold[[label]])[m]
    lv <- task_labels(task)
    col <- if (task$type == "single") "label" else "rating"
    preds <- list()
    if ("consensus" %in% by) preds$consensus <- x$consensus[[col]]
    if (any(c("model", "run") %in% by)) {
      for (lvl in intersect(c("model", "run"), by)) {
        M <- rater_matrix(x$runs, ids, col, lvl)
        for (j in colnames(M)) preds[[paste0(lvl, ":", j)]] <- M[, j]
      }
    }
    res <- lapply(preds, function(p) class_metrics(p, g, lv))
    out$summary <- do.call(rbind, lapply(names(res), function(n) cbind(rater = n, res[[n]]$summary)))
    if (task$type == "ordinal") {
      out$summary$within_one <- vapply(preds, function(p) { a <- match(p, lv); b <- match(g, lv); ok <- !is.na(a) & !is.na(b); mean(abs(a[ok] - b[ok]) <= 1) }, numeric(1))
      out$summary$mae <- vapply(preds, function(p) { a <- match(p, lv); b <- match(g, lv); ok <- !is.na(a) & !is.na(b); mean(abs(a[ok] - b[ok])) }, numeric(1))
      out$summary$quadratic_kappa <- vapply(preds, function(p) cohen_kappa(p, g, "quadratic", task$levels$value), numeric(1))
    }
    out$per_class <- res[[1]]$per_class
    out$confusion <- res[[1]]$confusion
    if (!is.null(x$consensus$vote_share)) {
      bins <- cut(x$consensus$vote_share, c(-Inf, 0.5, 0.75, 0.999, Inf), labels = c("<=50%", "50-75%", "75-99%", "100%"))
      okk <- !is.na(g) & !is.na(x$consensus[[col]])
      out$by_agreement <- do.call(rbind, lapply(split(which(okk), bins[okk]), function(ix)
        data.frame(n = length(ix), accuracy = if (length(ix)) mean(x$consensus[[col]][ix] == g[ix]) else NA)))
      out$by_agreement <- cbind(vote_share = rownames(out$by_agreement), out$by_agreement); rownames(out$by_agreement) <- NULL
    }
  } else if (task$type == "multi") {
    keys <- task$codebook$key; labs <- task$codebook$label
    G <- matrix(NA, length(ids), length(keys), dimnames = list(ids, keys))
    if (!is.null(label) && label %in% names(gold)) {
      sets <- strsplit(as.character(gold[[label]])[m], ";")
      for (j in seq_along(keys)) G[, j] <- vapply(sets, function(s) if (all(is.na(s))) NA else labs[j] %in% trimws(s), logical(1))
    } else {
      for (j in seq_along(keys)) {
        cc <- intersect(c(keys[j], labs[j]), names(gold))[1]
        if (!is.na(cc)) G[, j] <- as.logical(as.numeric(as.logical(gold[[cc]][m]) | gold[[cc]][m] %in% c(1, "1")))
      }
    }
    P <- as.matrix(x$consensus[, keys, drop = FALSE])
    per <- do.call(rbind, lapply(seq_along(keys), function(j) {
      ok <- !is.na(G[, j]) & !is.na(P[, j]); p <- P[ok, j]; g <- G[ok, j]
      tp <- sum(p & g); fp <- sum(p & !g); fn <- sum(!p & g)
      pr <- if (tp + fp) tp / (tp + fp) else NA; rc <- if (tp + fn) tp / (tp + fn) else NA
      data.frame(category = labs[j], precision = pr, recall = rc,
                 f1 = if (!is.na(pr) && !is.na(rc) && pr + rc > 0) 2 * pr * rc / (pr + rc) else 0,
                 kappa = cohen_kappa(as.character(p), as.character(g)), support = sum(g))
    }))
    ok <- stats::complete.cases(G) & stats::complete.cases(P)
    tp <- sum(P[ok, ] & G[ok, ]); fp <- sum(P[ok, ] & !G[ok, ]); fn <- sum(!P[ok, ] & G[ok, ])
    out$per_category <- per
    out$summary <- data.frame(n = sum(ok), macro_f1 = mean(per$f1), micro_f1 = if (tp) 2 * tp / (2 * tp + fp + fn) else 0,
                              exact_match = mean(apply(P[ok, , drop = FALSE] == G[ok, , drop = FALSE], 1, all)))
  } else {
    out$per_field <- do.call(rbind, lapply(names(task$fields), function(f) {
      g <- tolower(trimws(as.character(gold[[f]])[m])); p <- tolower(trimws(as.character(x$consensus[[f]])))
      ok <- !is.na(g); data.frame(field = f, n = sum(ok), exact_match = mean(p[ok] == g[ok], na.rm = TRUE))
    }))
  }
  class(out) <- "llm_evaluation"
  out
}

#' @export
print.llm_evaluation <- function(x, ...) {
  cat("<llm_evaluation>\n")
  for (n in intersect(c("summary", "per_class", "per_category", "per_field", "by_agreement"), names(x))) {
    cat("\n", n, ":\n", sep = ""); print(x[[n]], row.names = FALSE, digits = 3)
  }
  invisible(x)
}

#' Model weights for weighted voting, from an evaluation
#'
#' Converts each model's accuracy on gold-standard items into a log-odds vote
#' weight (better models count more). Use with `llm_model(weight = ...)` and
#' `llm_categorize(aggregate = "weighted")`.
#' @param evaluation Output of `llm_evaluate(..., by = "model")`.
#' @export
model_weights <- function(evaluation) {
  s <- evaluation$summary
  s <- s[grepl("^model:", s$rater), , drop = FALSE]
  acc <- pmin(pmax(s$accuracy, 0.01), 0.99)
  k <- max(2, nrow(evaluation$per_class %||% data.frame()))
  w <- log(acc / (1 - acc)) + log(k - 1)
  stats::setNames(pmax(w, 0.05), sub("^model:", "", s$rater))
}
