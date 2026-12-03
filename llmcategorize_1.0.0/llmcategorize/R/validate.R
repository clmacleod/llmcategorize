# Validators: check results against reference fields or custom rules --------

#' Validate labels against a reference column (lookup mapping)
#'
#' Generalizes the old "production country" check: each category lists the
#' reference values that imply it. A result is valid when its label is one of
#' the categories implied by the item's reference value(s). Items whose
#' reference value is missing or not in the mapping are left unvalidated
#' (`NA`) by default instead of crashing or being flagged.
#'
#' @param column Column in the data holding the reference value(s).
#' @param mapping Named list: category label -> accepted reference values,
#'   e.g. `list(Hollywood = c("US", "USA"), European = c("FR", "DE"))`.
#' @param delimiter Separator for multi-valued references (e.g. `"|#|"`).
#'   `NULL` means one value per cell.
#' @param ignore_case Compare case-insensitively.
#' @param unmapped What to do when no reference value is in the mapping:
#'   `"pass"` (leave unvalidated) or `"flag"` (count as a mismatch).
#' @param name Name used in messages.
#' @export
validate_lookup <- function(column, mapping, delimiter = NULL, ignore_case = TRUE,
                            unmapped = c("pass", "flag"), name = NULL) {
  unmapped <- match.arg(unmapped)
  norm <- function(x) { x <- trimws(as.character(x)); if (ignore_case) tolower(x) else x }
  map_norm <- lapply(mapping, norm)
  fn <- function(row, result, task) {
    ref <- row[[column]]
    if (is.null(ref) || length(ref) == 0 || is.na(ref[[1]]) || !nzchar(trimws(ref[[1]])))
      return(list(ok = NA, message = "no reference value"))
    vals <- as.character(ref[[1]])
    if (!is.null(delimiter)) vals <- strsplit(vals, delimiter, fixed = TRUE)[[1]]
    vals <- vals[nzchar(trimws(vals))]
    expected <- names(mapping)[vapply(map_norm, function(v) any(norm(vals) %in% v), logical(1))]
    if (!length(expected))
      return(list(ok = if (unmapped == "pass") NA else FALSE,
                  message = sprintf("reference value(s) '%s' not in mapping", paste(vals, collapse = ", "))))
    pred <- result$label %||% result$rating
    ok <- !is.null(pred) && !is.na(pred) && norm(pred) %in% norm(expected)
    list(ok = ok,
         message = if (ok) "matches reference" else sprintf("'%s' but %s = '%s' suggests %s", pred %||% NA, column,
                                                             paste(vals, collapse = ", "), paste(expected, collapse = " or ")),
         expected = expected,
         hint = sprintf("The reference field '%s' for this item is '%s', which the codebook associates with: %s.",
                        column, paste(vals, collapse = ", "), paste(expected, collapse = " or ")))
  }
  structure(list(fn = fn, name = name %||% paste0("lookup:", column)), class = "llm_validator")
}

#' Validate results with any R function
#'
#' @param fun `function(row, result)` where `row` is a one-row list of the
#'   item's data and `result` the parsed answer (`label`, `rating`, `labels`,
#'   `fields`, `confidence`, ...). Return `TRUE`/`FALSE`/`NA`, or a list with
#'   `ok`, `message`, optional `hint` (used by `on_mismatch = "retry_with_hint"`)
#'   and `expected` (used by `on_mismatch = "override"`).
#' @param name Name used in messages.
#' @examples
#' # flag "Not stigmatizing" when a slur list matches
#' v <- validate_rule(function(row, result) {
#'   if (grepl("\\bjunkie\\b", row$text, ignore.case = TRUE)) result$label != "Not stigmatizing" else NA
#' }, name = "slur check")
#' @export
validate_rule <- function(fun, name = "rule") {
  fn <- function(row, result, task) {
    r <- fun(row, result)
    if (is.list(r)) return(r)
    list(ok = as.logical(r), message = if (isFALSE(as.logical(r))) paste(name, "failed") else NA_character_)
  }
  structure(list(fn = fn, name = name), class = "llm_validator")
}

run_validators <- function(validators, row, result, task) {
  if (inherits(validators, "llm_validator")) validators <- list(validators)
  res <- lapply(validators, function(v) {
    r <- tryCatch(v$fn(row, result, task), error = function(e) list(ok = NA, message = paste("validator error:", conditionMessage(e))))
    r$name <- v$name
    r
  })
  oks <- vapply(res, function(r) if (is.null(r$ok) || length(r$ok) == 0) NA else as.logical(r$ok[[1]]), logical(1))
  ok <- if (all(is.na(oks))) NA else all(oks, na.rm = TRUE)
  bad <- res[oks %in% FALSE]
  exp <- unique(unlist(lapply(bad, function(r) r$expected)))
  list(ok = ok,
       message = paste(stats::na.omit(vapply(res, function(r) if (is.null(r$message)) NA_character_ else paste0(r$name, ": ", r$message), character(1))), collapse = " | "),
       expected = if (length(exp)) paste(exp, collapse = "; ") else NA_character_,
       expected_vec = exp,
       hint = paste(unlist(lapply(bad, function(r) r$hint)), collapse = " "))
}

result_from_consensus <- function(crow, task) {
  r <- list(label = crow$label, rating = crow$rating, confidence = crow$mean_confidence)
  if (task$type == "multi") r$labels <- unlist(crow[task$codebook$key])
  if (task$type == "extract") r$fields <- crow[names(task$fields)]
  r
}

result_from_run <- function(rrow, task) {
  r <- list(label = rrow$label, rating = rrow$rating, confidence = rrow$confidence)
  if (task$type == "multi") r$labels <- unlist(rrow[paste0("lab__", task$codebook$key)])
  if (task$type == "extract") r$fields <- rrow[paste0("fld__", names(task$fields))]
  r
}
