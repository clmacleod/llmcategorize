# Internal helpers ------------------------------------------------------------

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

.lc_env <- new.env(parent = emptyenv())   # session cache (hardware, capabilities, notes)

lc_msg <- function(..., verbose = TRUE) {
  if (isTRUE(verbose)) message(...)
  invisible(NULL)
}

# Show a note only once per session (e.g. "temperature dropped for this model").
lc_note_once <- function(key, ..., verbose = TRUE) {
  seen <- .lc_env$notes %||% character()
  if (key %in% seen) return(invisible(FALSE))
  .lc_env$notes <- c(seen, key)
  lc_msg(..., verbose = verbose)
  invisible(TRUE)
}

compact <- function(x) x[!vapply(x, is.null, logical(1))]

to_json <- function(x, pretty = FALSE) {
  jsonlite::toJSON(x, auto_unbox = TRUE, null = "null", na = "null",
                   digits = NA, pretty = pretty)
}

from_json <- function(x) jsonlite::fromJSON(x, simplifyVector = FALSE)

safe_from_json <- function(x) tryCatch(from_json(x), error = function(e) NULL)

hash_str <- function(x) {
  vapply(as.character(x), function(s) digest::digest(s, algo = "xxhash64", serialize = FALSE),
         character(1), USE.NAMES = FALSE)
}

hash_obj <- function(x) digest::digest(x, algo = "xxhash64")

now_iso <- function() format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")

slugify <- function(x, max_len = 40) {
  s <- tolower(iconv(as.character(x), to = "ASCII//TRANSLIT", sub = ""))
  s[is.na(s)] <- ""
  s <- gsub("[^a-z0-9]+", "_", s)
  s <- gsub("^_+|_+$", "", s)
  s <- substr(s, 1, max_len)
  s[s == ""] <- "x"
  s[grepl("^[0-9]", s)] <- paste0("c_", s[grepl("^[0-9]", s)])
  make.unique(s, sep = "_")
}

# Rough token estimate (no tokenizer dependency). ~3.5 characters per token is
# conservative for English; CJK text uses more tokens per character.
est_tokens <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  n <- nchar(x, type = "chars")
  cjk <- nchar(gsub("[^\u3040-\u30ff\u3400-\u9fff\uac00-\ud7af]", "", x))
  ceiling((n - cjk) / 3.5 + cjk * 1.2)
}

fmt_secs <- function(s) {
  if (!is.finite(s) || s < 0) return("--")
  s <- round(s)
  if (s < 60) return(paste0(s, "s"))
  if (s < 3600) return(sprintf("%dm%02ds", s %/% 60, s %% 60))
  sprintf("%dh%02dm", s %/% 3600, (s %% 3600) %/% 60)
}

is_true <- function(x) isTRUE(x) || identical(x, "yes") || identical(x, "true")

# Run a system command safely; returns character output or NULL.
run_cmd <- function(cmd, args = character(), timeout = 10) {
  path <- if (file.exists(cmd)) cmd else Sys.which(cmd)
  if (!nzchar(path)) return(NULL)
  out <- tryCatch(
    suppressWarnings(system2(path, args, stdout = TRUE, stderr = FALSE, timeout = timeout)),
    error = function(e) NULL
  )
  if (!is.null(attr(out, "status")) && attr(out, "status") != 0) return(NULL)
  out
}

# Coerce a JSON-ish value to a single string for tabular storage.
as_cell <- function(x) {
  if (is.null(x) || length(x) == 0) return(NA_character_)
  if (is.list(x) || length(x) > 1) return(as.character(to_json(x)))
  as.character(x)
}

as_num <- function(x) {
  if (is.null(x) || length(x) == 0) return(NA_real_)
  suppressWarnings(as.numeric(x[[1]]))
}

as_bool <- function(x) {
  if (is.null(x) || length(x) == 0) return(NA)
  x <- x[[1]]
  if (is.logical(x)) return(x)
  if (is.numeric(x)) return(x != 0)
  tolower(trimws(as.character(x))) %in% c("true", "yes", "1", "y", "present")
}

stopf <- function(...) stop(sprintf(...), call. = FALSE)
warnf <- function(...) warning(sprintf(...), call. = FALSE)

# Simple progress line (single line, overwritten).
progress_line <- function(label, done, total, t0, fails = 0, extra = "") {
  el <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  rate <- if (el > 0) done / el else 0
  eta <- if (rate > 0) (total - done) / rate else NA
  cat(sprintf("\r%s %d/%d (%3.0f%%) | %.2f items/s | ETA %s | failed %d %s   ",
              label, done, total, 100 * done / max(total, 1), rate, fmt_secs(eta), fails, extra),
      file = stderr())
}
