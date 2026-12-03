# Result object methods and file output ---------------------------------------

#' @export
print.llm_result <- function(x, ...) {
  cons <- x$consensus; runs <- x$runs; task <- x$task
  cat("\n<llm_result>", task$type, "task |", nrow(cons), "items |", length(x$models), "model(s) |",
      if (nrow(runs)) length(unique(paste(runs$model, runs$run))) else 0, "model-run(s)\n")
  if (nrow(runs)) {
    st <- table(runs$status)
    cat("Responses:", paste(sprintf("%s %d", names(st), st), collapse = ", "), "\n")
  }
  if (any(cons$empty)) cat("Empty items skipped:", sum(cons$empty), "\n")
  col <- switch(task$type, single = "label", ordinal = "rating", NULL)
  if (!is.null(col)) {
    tb <- sort(table(cons[[col]], useNA = "ifany"), decreasing = TRUE)
    cat("Distribution:\n"); print(utils::head(tb, 15))
    if (!is.null(cons$vote_share) && any(cons$n_runs > 1))
      cat(sprintf("Mean vote share: %.2f | unanimous: %.0f%%\n", mean(cons$vote_share, na.rm = TRUE),
                  100 * mean(cons$vote_share == 1, na.rm = TRUE)))
  } else if (task$type == "multi") {
    keys <- task$codebook$key
    prev <- vapply(keys, function(k) mean(cons[[k]], na.rm = TRUE), numeric(1))
    cat("Prevalence (share of items):\n")
    print(stats::setNames(round(prev, 3), task$codebook$label))
    cat(sprintf("Uncoded (no category): %d\n", sum(cons$uncoded, na.rm = TRUE)))
  }
  if (!is.null(x$agreement$overall)) {
    cat("Agreement between models:\n"); print(x$agreement$overall, row.names = FALSE, digits = 3)
  }
  if (!is.null(cons$validation_ok))
    cat(sprintf("Validation: %d ok, %d mismatch, %d not checkable\n", sum(cons$validation_ok %in% TRUE),
                sum(cons$validation_ok %in% FALSE), sum(is.na(cons$validation_ok) & !cons$empty)))
  cat("Needs review:", sum(cons$needs_review, na.rm = TRUE), "\n")
  if (!is.null(x$files)) cat("Saved:", x$files[["consensus_csv"]] %||% x$files[[1]], "\n")
  invisible(x)
}

#' @export
summary.llm_result <- function(object, ...) {
  s <- list(task = object$task$type, n = nrow(object$consensus),
            status = table(object$runs$status), agreement = object$agreement,
            needs_review = sum(object$consensus$needs_review, na.rm = TRUE),
            seconds = object$manifest$seconds, run_stats = object$manifest$run_stats)
  class(s) <- "summary.llm_result"
  s
}

#' @export
print.summary.llm_result <- function(x, ...) {
  cat("Task:", x$task, "| items:", x$n, "| needs review:", x$needs_review, "| time:", fmt_secs(x$seconds %||% NA), "\n")
  print(x$status)
  for (nm in names(x$run_stats)) {
    s <- x$run_stats[[nm]]
    if (is.list(s) && !is.null(s$n_ok))
      cat(sprintf("  %s: %d ok, %d failed, %.0fs, concurrency %s, median latency %.1fs, tokens in/out %s/%s\n", nm,
                  as.integer(s$n_ok), as.integer(s$n_fail), s$seconds, s$concurrency %||% "?", s$median_latency %||% NA,
                  format(s$tokens_in %||% NA, big.mark = ","), format(s$tokens_out %||% NA, big.mark = ",")))
  }
  if (!is.null(x$agreement)) print(x$agreement)
  invisible(x)
}

#' @export
as.data.frame.llm_result <- function(x, ...) x$data

flatten_for_csv <- function(df) {
  for (n in names(df)) if (is.list(df[[n]])) df[[n]] <- vapply(df[[n]], function(v) paste(unlist(v), collapse = "; "), character(1))
  df
}

#' Write results to files
#'
#' Writes `<run_name>_data.csv` (input + results), `_consensus.csv`,
#' `_runs.csv` (every model x run answer), `_manifest.json` (models, prompts,
#' schema, settings, hardware, timing), `_result.rds` (the full object), and
#' optionally an `.xlsx` workbook with all tables.
#' @param x An `llm_result` or `llm_thematic` object.
#' @param dir Output folder.
#' @param run_name File name prefix.
#' @param verbose Print progress and messages.
#' @param formats Any of `"csv"`, `"rds"`, `"json"`, `"xlsx"`.
#' @export
write_results <- function(x, dir = "llm_output", run_name = "results", formats = c("csv", "rds", "json"), verbose = TRUE) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  f <- function(suffix) file.path(dir, paste0(run_name, suffix))
  files <- c()
  res <- if (inherits(x, "llm_thematic")) x$result else x
  if ("csv" %in% formats) {
    utils::write.csv(flatten_for_csv(res$data), files["data_csv"] <- f("_data.csv"), row.names = FALSE, na = "")
    utils::write.csv(flatten_for_csv(res$consensus), files["consensus_csv"] <- f("_consensus.csv"), row.names = FALSE, na = "")
    utils::write.csv(flatten_for_csv(res$runs), files["runs_csv"] <- f("_runs.csv"), row.names = FALSE, na = "")
    if (inherits(x, "llm_thematic")) utils::write.csv(x$codebook$themes %||% x$codebook$codebook, files["themes_csv"] <- f("_themes.csv"), row.names = FALSE, na = "")
  }
  if ("json" %in% formats && !is.null(res$manifest))
    writeLines(to_json(res$manifest, pretty = TRUE), files["manifest_json"] <- f("_manifest.json"))
  if ("rds" %in% formats) saveRDS(x, files["rds"] <- f("_result.rds"))
  if ("xlsx" %in% formats) {
    sheets <- list(data = flatten_for_csv(res$data), consensus = flatten_for_csv(res$consensus), runs = flatten_for_csv(res$runs))
    if (inherits(x, "llm_thematic")) sheets <- c(list(themes = x$codebook$themes %||% x$codebook$codebook,
                                                      candidates = x$codebook$candidates, prevalence = x$prevalence), sheets)
    sheets <- Filter(function(s) is.data.frame(s) && ncol(s) > 0, sheets)
    if (!is.null(res$agreement$overall)) sheets$agreement <- res$agreement$overall
    if (requireNamespace("writexl", quietly = TRUE)) writexl::write_xlsx(sheets, files["xlsx"] <- f(".xlsx"))
    else if (requireNamespace("openxlsx", quietly = TRUE)) openxlsx::write.xlsx(sheets, files["xlsx"] <- f(".xlsx"), overwrite = TRUE)
  }
  invisible(files)
}

#' Read the cached responses of a previous run (for audits or recovery)
#' @param output_dir The run's output folder.
#' @return A data frame with one row per cached response.
#' @export
read_llm_cache <- function(output_dir = "llm_output") {
  files <- list.files(file.path(output_dir, "cache"), pattern = "\\.jsonl$", full.names = TRUE)
  rows <- lapply(files, function(p) {
    recs <- read_cache(p)
    if (!length(recs)) return(NULL)
    data.frame(file = basename(p), id = vapply(recs, function(r) as_cell(r$id), ""),
               chunk = vapply(recs, function(r) as.numeric(r$chunk %||% 0), 0),
               model = vapply(recs, function(r) as_cell(r$model), ""), run = vapply(recs, function(r) as.numeric(r$run %||% NA), 0),
               status = vapply(recs, function(r) as_cell(r$status), ""), time = vapply(recs, function(r) as_cell(r$time), ""),
               result = vapply(recs, function(r) as.character(to_json(r$result)), ""),
               error = vapply(recs, function(r) as_cell(r$error), ""), stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}
