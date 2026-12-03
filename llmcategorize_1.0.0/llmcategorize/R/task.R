# Task / codebook definition, schemas and prompts ---------------------------

#' Define a coding task (codebook)
#'
#' @param categories Categories, themes or labels. Accepts: an unnamed
#'   character vector of labels; a named vector where names are labels and
#'   values are definitions (`c(Stigma = "Language that ...")`); a named vector
#'   whose names are numeric codes and values are labels
#'   (`c("1" = "Hollywood", "2" = "Bollywood")`, codes are kept); or a codebook
#'   data frame with columns `label` and optionally `code`, `description`,
#'   `include`, `exclude`, `examples`.
#' @param type `"single"` (exactly one category per item), `"multi"` (each
#'   category judged present/absent independently), `"ordinal"` (a rating on an
#'   ordered scale given in `levels`), or `"extract"` (structured fields given
#'   in `fields`).
#' @param descriptions,include,exclude Optional named lists (label -> text)
#'   with definitions, inclusion and exclusion criteria.
#' @param examples Optional few-shot examples: a data frame with a `text`
#'   column (or the same text columns you classify) plus `label` (single),
#'   `labels` (multi; character vector list or `;`-separated string), `rating`
#'   (ordinal), or one column per field (extract). Optional `reasoning`.
#' @param examples_as Put examples in the system prompt (`"system"`) or as
#'   prior user/assistant turns (`"messages"`).
#' @param instructions Role / domain instructions that open the system prompt.
#' @param context Study context (who wrote the text, why, etc.).
#' @param unclear Allow an explicit "Unclear" answer (single-label and
#'   ordinal). Unclear is kept separate from failures.
#' @param unclear_label Label used for unclear answers.
#' @param reasoning Where the model writes its reasoning: `"before"` the
#'   answer (recommended), `"after"`, or `"none"`.
#' @param confidence Ask for a self-reported 0-1 confidence.
#' @param evidence Ask for verbatim supporting quotes.
#' @param levels Ordinal scale: an ordered character vector, or a named vector
#'   (names = level values, values = descriptions).
#' @param fields Extraction fields: a named list where each element is a list
#'   with `type` (`"string"`, `"number"`, `"integer"`, `"boolean"`, `"array"`,
#'   `"enum"`), `description`, and `values` for enums / `items` for arrays.
#' @param variable_descriptions Named list describing input columns.
#' @param system_prompt Replace the generated system prompt entirely.
#' @param user_template Replace the generated user message. Placeholders:
#'   `{{TEXT}}` (formatted item), `{{ID}}`, and `{{column_name}}` for any
#'   input column.
#' @param numeric_bounds Put `minimum`/`maximum` keywords in the schema
#'   (some APIs, e.g. Anthropic, reject them; default keeps ranges in text).
#' @param name Short name for the task (used in printing).
#' @return An `llm_task` object.
#' @export
llm_task <- function(categories = NULL,
                     type = c("single", "multi", "ordinal", "extract"),
                     descriptions = NULL,
                     include = NULL,
                     exclude = NULL,
                     examples = NULL,
                     examples_as = c("system", "messages"),
                     instructions = NULL,
                     context = NULL,
                     unclear = TRUE,
                     unclear_label = "Unclear",
                     reasoning = c("before", "after", "none"),
                     confidence = TRUE,
                     evidence = FALSE,
                     levels = NULL,
                     fields = NULL,
                     variable_descriptions = NULL,
                     system_prompt = NULL,
                     user_template = NULL,
                     numeric_bounds = FALSE,
                     name = NULL) {
  type <- match.arg(type)
  reasoning <- match.arg(reasoning)
  examples_as <- match.arg(examples_as)

  cb <- parse_categories(categories, descriptions, include, exclude)
  if (type %in% c("single", "multi") && nrow(cb) < 1)
    stopf("Task type '%s' needs `categories`.", type)
  if (type == "single" && nrow(cb) < 2) stopf("Single-label tasks need at least two categories.")
  if (type == "ordinal") {
    if (is.null(levels)) stopf("Ordinal tasks need `levels`.")
    lv_names <- if (!is.null(names(levels))) names(levels) else as.character(levels)
    lv_desc <- if (!is.null(names(levels))) unname(as.character(levels)) else rep("", length(levels))
    levels <- data.frame(value = lv_names, description = lv_desc, stringsAsFactors = FALSE)
  }
  if (type == "extract") {
    if (is.null(fields) || is.null(names(fields))) stopf("Extraction tasks need a named list of `fields`.")
    fields <- lapply(fields, normalize_field)
  }
  if (type == "multi") cb$key <- slugify(cb$label)
  if (unclear && type == "single" && unclear_label %in% cb$label) unclear <- FALSE

  structure(list(
    type = type, codebook = cb, examples = examples, examples_as = examples_as,
    instructions = instructions, context = context, unclear = isTRUE(unclear) && type %in% c("single", "ordinal"),
    unclear_label = unclear_label, reasoning = reasoning, confidence = confidence,
    evidence = evidence, levels = levels, fields = fields,
    variable_descriptions = variable_descriptions, system_prompt = system_prompt,
    user_template = user_template, numeric_bounds = numeric_bounds,
    name = name %||% paste0(type, "_task")
  ), class = "llm_task")
}

#' @export
print.llm_task <- function(x, ...) {
  cat("<llm_task>", x$name, "| type:", x$type, "\n")
  if (nrow(x$codebook)) {
    for (i in seq_len(nrow(x$codebook))) {
      d <- x$codebook$description[i]
      cat(sprintf("  %s%s%s\n", if (!is.na(x$codebook$code[i])) paste0("[", x$codebook$code[i], "] ") else "",
                  x$codebook$label[i], if (nzchar(d %||% "")) paste0(" - ", substr(d, 1, 80)) else ""))
    }
  }
  if (!is.null(x$levels)) cat("  levels:", paste(x$levels$value, collapse = " < "), "\n")
  if (!is.null(x$fields)) cat("  fields:", paste(names(x$fields), collapse = ", "), "\n")
  cat("  reasoning:", x$reasoning, "| confidence:", x$confidence, "| evidence:", x$evidence,
      "| unclear:", x$unclear, "\n")
  invisible(x)
}

parse_categories <- function(categories, descriptions = NULL, include = NULL, exclude = NULL) {
  empty <- data.frame(code = character(), label = character(), description = character(),
                      include = character(), exclude = character(), examples = character(),
                      stringsAsFactors = FALSE)
  if (is.null(categories)) return(empty)
  if (is.data.frame(categories)) {
    df <- categories
    names(df) <- tolower(names(df))
    lab_col <- intersect(c("label", "category", "theme", "name"), names(df))[1]
    if (is.na(lab_col)) stopf("Codebook data frame needs a `label` column.")
    get <- function(cols) { c <- intersect(cols, names(df))[1]; if (is.na(c)) rep(NA_character_, nrow(df)) else as.character(df[[c]]) }
    cb <- data.frame(code = get("code"), label = as.character(df[[lab_col]]),
                     description = get(c("description", "definition")),
                     include = get(c("include", "inclusion")), exclude = get(c("exclude", "exclusion")),
                     examples = get(c("examples", "example")), stringsAsFactors = FALSE)
  } else {
    categories <- unlist(categories)
    nms <- names(categories)
    if (!is.null(nms) && all(grepl("^[0-9]+$", nms))) {
      cb <- data.frame(code = nms, label = unname(as.character(categories)), stringsAsFactors = FALSE)
      cb$description <- NA_character_
    } else if (!is.null(nms) && all(nzchar(nms))) {
      cb <- data.frame(code = NA_character_, label = nms, description = unname(as.character(categories)),
                       stringsAsFactors = FALSE)
    } else {
      cb <- data.frame(code = NA_character_, label = as.character(categories),
                       description = NA_character_, stringsAsFactors = FALSE)
    }
    cb$include <- NA_character_; cb$exclude <- NA_character_; cb$examples <- NA_character_
  }
  fill <- function(col, lst) {
    if (is.null(lst)) return(cb[[col]])
    v <- cb[[col]]
    hit <- cb$label %in% names(lst)
    v[hit] <- vapply(cb$label[hit], function(l) paste(lst[[l]], collapse = " "), character(1))
    v
  }
  cb$description <- fill("description", descriptions)
  cb$include <- fill("include", include)
  cb$exclude <- fill("exclude", exclude)
  if (anyDuplicated(cb$label)) stopf("Duplicate category labels: %s", paste(unique(cb$label[duplicated(cb$label)]), collapse = ", "))
  cb[is.na(cb$label) | !nzchar(trimws(cb$label)), "label"] <- NA
  cb <- cb[!is.na(cb$label), , drop = FALSE]
  rownames(cb) <- NULL
  cb
}

normalize_field <- function(f) {
  if (is.character(f)) f <- list(type = f)
  f$type <- f$type %||% "string"
  f$description <- f$description %||% ""
  if (f$type == "enum" && is.null(f$values)) stopf("Enum fields need `values`.")
  if (f$type == "array") f$items <- f$items %||% "string"
  f
}

# Allowed answers for single/ordinal tasks.
task_labels <- function(task) {
  if (task$type == "single") {
    labs <- task$codebook$label
  } else if (task$type == "ordinal") {
    labs <- task$levels$value
  } else return(character())
  if (task$unclear) labs <- c(labs, task$unclear_label)
  labs
}

# JSON schema --------------------------------------------------------------

field_schema <- function(f, numeric_bounds = FALSE) {
  out <- switch(f$type,
    enum = list(type = "string", enum = as.list(as.character(f$values))),
    array = list(type = "array", items = if (is.list(f$items)) f$items else list(type = f$items)),
    list(type = f$type)
  )
  if (nzchar(f$description)) out$description <- f$description
  if (numeric_bounds && f$type %in% c("number", "integer")) {
    if (!is.null(f$minimum)) out$minimum <- f$minimum
    if (!is.null(f$maximum)) out$maximum <- f$maximum
  }
  out
}

item_schema <- function(task) {
  props <- list()
  reason_desc <- "Brief reasoning that cites specific content from the item."
  if (task$reasoning == "before")
    props$reasoning <- list(type = "string", description = paste(reason_desc, "Write this before deciding."))
  if (task$type %in% c("single", "ordinal")) {
    key <- if (task$type == "single") "label" else "rating"
    desc <- if (task$type == "single") "The single best category." else "The rating on the scale."
    props[[key]] <- list(type = "string", enum = as.list(task_labels(task)), description = desc)
  } else if (task$type == "multi") {
    lp <- list()
    for (i in seq_len(nrow(task$codebook))) {
      d <- paste0("Does '", task$codebook$label[i], "' apply to this item?")
      lp[[task$codebook$key[i]]] <- if (isTRUE(task$evidence)) {
        list(type = "object", description = d,
             properties = list(present = list(type = "boolean"),
                               evidence = list(type = "string", description = "Verbatim quote, or '' if absent.")),
             required = list("present", "evidence"), additionalProperties = FALSE)
      } else list(type = "boolean", description = d)
    }
    props$labels <- list(type = "object", properties = lp, required = as.list(names(lp)),
                         additionalProperties = FALSE)
  } else if (task$type == "extract") {
    for (nm in names(task$fields)) props[[nm]] <- field_schema(task$fields[[nm]], task$numeric_bounds)
  }
  if (task$reasoning == "after")
    props$reasoning <- list(type = "string", description = reason_desc)
  if (isTRUE(task$evidence) && task$type %in% c("single", "ordinal"))
    props$evidence <- list(type = "string", description = "Short verbatim quote(s) supporting the answer, or ''.")
  if (isTRUE(task$confidence) && task$type != "extract") {
    props$confidence <- list(type = "number", description = "Probability from 0 to 1 that the answer is correct.")
    if (task$numeric_bounds) { props$confidence$minimum <- 0; props$confidence$maximum <- 1 }
  }
  list(type = "object", properties = props, required = as.list(names(props)), additionalProperties = FALSE)
}

task_schema <- function(task, batch = FALSE) {
  s <- item_schema(task)
  if (!batch) return(s)
  s$properties <- c(list(id = list(type = "string", description = "The item id exactly as given.")), s$properties)
  s$required <- c(list("id"), s$required)
  list(type = "object",
       properties = list(results = list(type = "array", items = s)),
       required = list("results"), additionalProperties = FALSE)
}

# Prompts ------------------------------------------------------------------

build_system_prompt <- function(task, text_cols = NULL, structured = "json_schema", batch = FALSE) {
  if (!is.null(task$system_prompt)) {
    sp <- task$system_prompt
  } else {
    role <- task$instructions %||%
      "You are a careful, consistent research coder. You apply a fixed codebook to text exactly as defined."
    parts <- c(role)
    if (!is.null(task$context)) parts <- c(parts, paste0("\nSTUDY CONTEXT:\n", task$context))
    goal <- switch(task$type,
      single = "TASK: Assign exactly ONE category from the list below to each item.",
      multi = "TASK: For EACH category below, decide independently whether it applies to the item. Any number of categories, including none, can apply.",
      ordinal = "TASK: Rate each item on the ordered scale below.",
      extract = "TASK: Extract the requested fields from each item.")
    parts <- c(parts, paste0("\n", goal))
    cb <- task$codebook
    if (nrow(cb)) {
      lines <- character()
      for (i in seq_len(nrow(cb))) {
        l <- sprintf("%d. %s", i, cb$label[i])
        if (!is.na(cb$description[i]) && nzchar(cb$description[i])) l <- paste0(l, " - ", cb$description[i])
        if (!is.na(cb$include[i]) && nzchar(cb$include[i])) l <- paste0(l, "\n   Include: ", cb$include[i])
        if (!is.na(cb$exclude[i]) && nzchar(cb$exclude[i])) l <- paste0(l, "\n   Exclude: ", cb$exclude[i])
        lines <- c(lines, l)
      }
      parts <- c(parts, paste0("\n", if (task$type == "multi") "CATEGORIES (judge each one):" else "CATEGORIES:"),
                 paste(lines, collapse = "\n"))
    }
    if (!is.null(task$levels)) {
      lv <- task$levels
      parts <- c(parts, "\nSCALE (lowest to highest):",
                 paste(sprintf("- %s%s", lv$value, ifelse(nzchar(lv$description), paste0(": ", lv$description), "")),
                       collapse = "\n"))
    }
    if (!is.null(task$fields)) {
      parts <- c(parts, "\nFIELDS:", paste(vapply(names(task$fields), function(n) {
        f <- task$fields[[n]]
        sprintf("- %s (%s)%s", n, f$type, if (nzchar(f$description)) paste0(": ", f$description) else "")
      }, character(1)), collapse = "\n"))
    }
    vd <- task$variable_descriptions
    if (!is.null(vd) && length(text_cols) > 1) {
      vd <- vd[intersect(names(vd), text_cols)]
      if (length(vd))
        parts <- c(parts, "\nINPUT FIELDS:", paste(sprintf("- %s: %s", names(vd), unlist(vd)), collapse = "\n"))
    }
    rules <- c("Base every decision only on the content of the item. Do not invent facts.")
    if (task$unclear) rules <- c(rules, sprintf("If the item does not contain enough information to decide, answer \"%s\".", task$unclear_label))
    if (task$reasoning == "before") rules <- c(rules, "Write your reasoning first, then give your answer.")
    if (isTRUE(task$evidence)) rules <- c(rules, "Evidence must be quoted verbatim from the item.")
    if (isTRUE(task$confidence) && task$type != "extract")
      rules <- c(rules, "Confidence is your probability (0 to 1) that the answer is correct; use the full range honestly.")
    if (batch) rules <- c(rules, "You will receive several items; return one result per item, using each item's id exactly.")
    parts <- c(parts, "\nRULES:", paste0("- ", rules, collapse = "\n"))
    sp <- paste(parts, collapse = "\n")
  }
  ex <- format_examples_system(task, text_cols)
  if (nzchar(ex)) sp <- paste0(sp, "\n\nEXAMPLES:\n", ex)
  if (structured %in% c("json_object", "prompt")) {
    sp <- paste0(sp, "\n\nRespond with ONLY a JSON object (no prose, no code fences) that matches this JSON schema:\n",
                 to_json(task_schema(task, batch)))
  }
  sp
}

format_item_text <- function(row, text_cols, task) {
  if (length(text_cols) == 1) {
    v <- row[[text_cols]]
    return(if (is.na(v)) "[missing]" else as.character(v))
  }
  vals <- vapply(text_cols, function(c) { v <- row[[c]]; if (is.null(v) || is.na(v)) "[missing]" else as.character(v) }, character(1))
  paste(sprintf("%s: %s", text_cols, vals), collapse = "\n")
}

build_user_message <- function(row, text_cols, task, id = NULL, include_id = FALSE, hint = NULL) {
  txt <- format_item_text(row, text_cols, task)
  if (!is.null(task$user_template)) {
    out <- task$user_template
    out <- gsub("{{TEXT}}", txt, out, fixed = TRUE)
    out <- gsub("{{ID}}", id %||% "", out, fixed = TRUE)
    for (c in names(row)) {
      ph <- paste0("{{", c, "}}")
      if (grepl(ph, out, fixed = TRUE)) out <- gsub(ph, as.character(row[[c]]), out, fixed = TRUE)
    }
  } else {
    noun <- if (task$type == "extract") "Extract the fields from this item." else
      if (task$type == "ordinal") "Rate this item." else "Code this item."
    out <- paste0(noun, if (include_id && !is.null(id)) paste0("\nItem id: ", id) else "",
                  "\n<item>\n", txt, "\n</item>")
  }
  if (!is.null(hint) && nzchar(hint))
    out <- paste0(out, "\n\nNote for a second look: ", hint, "\nReconsider carefully and answer again.")
  out
}

build_batch_message <- function(rows, ids, text_cols, task) {
  items <- vapply(seq_along(ids), function(i) {
    sprintf("<item id=\"%s\">\n%s\n</item>", ids[i], format_item_text(rows[i, , drop = FALSE], text_cols, task))
  }, character(1))
  paste0("Code each of the following ", length(ids), " items and return a result for every id.\n\n",
         paste(items, collapse = "\n\n"))
}

example_answer <- function(task, ex) {
  out <- list()
  if (task$reasoning == "before") out$reasoning <- as.character(ex$reasoning %||% "See the text.")
  if (task$type == "single") out$label <- as.character(ex$label)
  if (task$type == "ordinal") out$rating <- as.character(ex$rating)
  if (task$type == "multi") {
    labs <- ex$labels
    if (is.list(labs)) labs <- unlist(labs)
    if (length(labs) == 1 && grepl(";", labs)) labs <- trimws(strsplit(labs, ";")[[1]])
    out$labels <- stats::setNames(lapply(task$codebook$label, function(l) {
      p <- l %in% labs
      if (isTRUE(task$evidence)) list(present = p, evidence = "") else p
    }), task$codebook$key)
  }
  if (task$type == "extract") for (nm in names(task$fields)) out[[nm]] <- ex[[nm]]
  if (task$reasoning == "after") out$reasoning <- as.character(ex$reasoning %||% "See the text.")
  if (isTRUE(task$evidence) && task$type %in% c("single", "ordinal")) out$evidence <- ""
  if (isTRUE(task$confidence) && task$type != "extract") out$confidence <- 1
  out
}

example_rows <- function(task, text_cols) {
  ex <- task$examples
  if (is.null(ex) || !nrow(ex)) return(NULL)
  ex <- as.data.frame(ex, stringsAsFactors = FALSE)
  if (!all(text_cols %in% names(ex))) {
    if (!"text" %in% names(ex)) stopf("Examples need a `text` column or the columns: %s", paste(text_cols, collapse = ", "))
    ex_cols <- "text"
  } else ex_cols <- text_cols
  list(df = ex, cols = ex_cols)
}

format_examples_system <- function(task, text_cols) {
  er <- example_rows(task, text_cols)
  if (is.null(er) || task$examples_as != "system") return("")
  out <- vapply(seq_len(nrow(er$df)), function(i) {
    row <- er$df[i, , drop = FALSE]
    ans <- example_answer(task, as.list(row))
    sprintf("Example %d:\n<item>\n%s\n</item>\nAnswer: %s", i, format_item_text(row, er$cols, task), to_json(ans))
  }, character(1))
  paste(out, collapse = "\n\n")
}

example_messages <- function(task, text_cols) {
  er <- example_rows(task, text_cols)
  if (is.null(er) || task$examples_as != "messages") return(list())
  msgs <- list()
  for (i in seq_len(nrow(er$df))) {
    row <- er$df[i, , drop = FALSE]
    msgs[[length(msgs) + 1]] <- list(role = "user", content = build_user_message(row, er$cols, task))
    msgs[[length(msgs) + 1]] <- list(role = "assistant", content = as.character(to_json(example_answer(task, as.list(row)))))
  }
  msgs
}

# Codebook import / export -------------------------------------------------

#' Write a codebook to a file for review or editing
#'
#' `.xlsx` (sheets `codebook` and `settings`), `.csv` (codebook table only) or
#' `.json` (complete task). Edit the file and read it back with
#' [read_codebook()].
#' @param task An `llm_task` or `llm_codebook`.
#' @param path Output file path.
#' @export
write_codebook <- function(task, path) {
  cb <- task$codebook[, c("code", "label", "description", "include", "exclude", "examples")]
  ext <- tolower(tools::file_ext(path))
  settings <- data.frame(
    setting = c("type", "unclear", "unclear_label", "reasoning", "confidence", "evidence", "instructions", "context", "name"),
    value = c(task$type, task$unclear, task$unclear_label, task$reasoning, task$confidence, task$evidence,
              task$instructions %||% "", task$context %||% "", task$name), stringsAsFactors = FALSE)
  if (ext == "json") {
    writeLines(to_json(unclass(task[setdiff(names(task), c("examples"))]), pretty = TRUE), path)
  } else if (ext == "csv") {
    utils::write.csv(cb, path, row.names = FALSE, na = "")
  } else if (ext == "xlsx") {
    sheets <- list(codebook = cb, settings = settings)
    if (!is.null(task$themes)) sheets$theme_support <- task$themes
    if (requireNamespace("writexl", quietly = TRUE)) writexl::write_xlsx(sheets, path)
    else if (requireNamespace("openxlsx", quietly = TRUE)) openxlsx::write.xlsx(sheets, path, overwrite = TRUE)
    else stopf("Install writexl or openxlsx to write .xlsx, or use .csv / .json.")
  } else stopf("Unsupported codebook format: %s", ext)
  invisible(path)
}

#' Read a codebook written by [write_codebook()] (or made by hand)
#' @param path `.xlsx`, `.csv` or `.json` file.
#' @param type Task type if not stored in the file (default `"single"` for csv).
#' @param ... Other [llm_task()] arguments to override.
#' @export
read_codebook <- function(path, type = NULL, ...) {
  ext <- tolower(tools::file_ext(path))
  settings <- list()
  if (ext == "json") {
    j <- jsonlite::fromJSON(path, simplifyVector = TRUE)
    cb <- as.data.frame(j$codebook, stringsAsFactors = FALSE)
    settings <- j[setdiff(names(j), "codebook")]
  } else if (ext == "csv") {
    cb <- utils::read.csv(path, stringsAsFactors = FALSE, na.strings = c("", "NA"))
  } else if (ext == "xlsx") {
    if (!requireNamespace("openxlsx", quietly = TRUE)) stopf("Install openxlsx to read .xlsx codebooks.")
    cb <- openxlsx::read.xlsx(path, sheet = "codebook")
    st <- tryCatch(openxlsx::read.xlsx(path, sheet = "settings"), error = function(e) NULL)
    if (!is.null(st)) settings <- stats::setNames(as.list(st$value), st$setting)
  } else stopf("Unsupported codebook format: %s", ext)
  args <- list(...)
  lgl <- function(x, d) if (is.null(x) || is.na(x)) d else as.logical(x)
  chr <- function(x) if (is.null(x) || is.na(x) || !nzchar(x)) NULL else as.character(x)
  base <- list(categories = cb,
               type = type %||% chr(settings$type) %||% "single",
               unclear = lgl(settings$unclear, TRUE),
               unclear_label = chr(settings$unclear_label) %||% "Unclear",
               reasoning = chr(settings$reasoning) %||% "before",
               confidence = lgl(settings$confidence, TRUE),
               evidence = lgl(settings$evidence, FALSE),
               instructions = chr(settings$instructions),
               context = chr(settings$context),
               name = chr(settings$name))
  do.call(llm_task, utils::modifyList(base, args))
}
