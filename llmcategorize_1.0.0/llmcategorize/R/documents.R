# Reading folders of documents (one file = one case) --------------------------

.text_exts <- c("txt", "text", "md", "markdown", "rst", "log", "csv", "tsv", "json", "jsonl",
                "html", "htm", "xml", "docx", "odt", "rtf", "doc", "pdf")
.image_exts <- c("png", "jpg", "jpeg", "tif", "tiff", "bmp", "gif", "webp")

#' Read a folder (or vector) of files into a data frame, one row per file
#'
#' Supported: plain text (`.txt`, `.md`, `.csv`, `.tsv`, `.log`, `.json`),
#' web (`.html`, `.xml`), Word (`.docx`, legacy `.doc` via readtext),
#' OpenDocument (`.odt`), `.rtf`, PDF, and images. Pages or images without
#' extractable text are handled by `ocr`.
#'
#' @param path A directory, or a character vector of file paths.
#' @param pattern Optional regular expression filter on file names.
#' @param recursive Search sub-folders.
#' @param extensions File extensions to include.
#' @param id_from How to build each row's id: `"relative_path"` (path inside
#'   the folder, without extension), `"stem"` (file name without extension), or
#'   `"basename"` (file name).
#' @param ocr What to do with scanned PDF pages and image files:
#'   `"auto"` (tesseract if installed, otherwise flag them), `"tesseract"`
#'   (local OCR; error if unavailable), `"vision"` (attach page images so a
#'   vision model reads them; checked before the run), or `"off"`.
#' @param attach_images Also attach images of every PDF page and image file
#'   (for vision models), in addition to any extracted text.
#' @param ocr_lang Tesseract language(s), e.g. `"eng"` or `"eng+spa"`.
#' @param pdf_min_chars A PDF page with fewer extracted characters is treated
#'   as scanned.
#' @param dpi Resolution for rendering PDF pages to images.
#' @param max_pages Maximum pages read per PDF.
#' @param max_images Maximum images attached per file.
#' @param reader `"builtin"` readers, or `"readtext"` for everything it supports.
#' @param encoding Encoding for plain-text files (falls back to latin1 when
#'   the file is not valid UTF-8).
#' @param verbose Print progress and messages.
#' @return A data frame with `id`, `file`, `ext`, `text`, `n_chars`, `n_pages`,
#'   `method`, `needs_ocr`, `images` (list of image paths) and `error`.
#' @export
read_documents <- function(path, pattern = NULL, recursive = TRUE,
                           extensions = c(.text_exts, .image_exts),
                           id_from = c("relative_path", "stem", "basename"),
                           ocr = c("auto", "off", "tesseract", "vision"),
                           attach_images = FALSE, ocr_lang = "eng", pdf_min_chars = 40,
                           dpi = 150, max_pages = Inf, max_images = 10,
                           reader = c("builtin", "readtext"), encoding = "UTF-8", verbose = TRUE) {
  id_from <- match.arg(id_from); ocr <- match.arg(ocr); reader <- match.arg(reader)
  if (length(path) == 1 && dir.exists(path)) {
    root <- normalizePath(path)
    files <- list.files(root, pattern = pattern, recursive = recursive, full.names = TRUE, no.. = TRUE)
  } else {
    root <- NULL
    files <- path[file.exists(path)]
    if (length(files) < length(path)) warnf("%d path(s) not found and skipped.", length(path) - length(files))
  }
  files <- files[!dir.exists(files)]
  files <- files[tolower(tools::file_ext(files)) %in% extensions]
  files <- files[!grepl("^~\\$|^\\.", basename(files))]
  if (!length(files)) stopf("No readable files found in %s.", paste(path, collapse = ", "))
  if (ocr == "tesseract") check_ocr(ocr_lang)
  use_tess <- ocr == "tesseract" || (ocr == "auto" && check_ocr(ocr_lang, stop_on_fail = FALSE))
  img_dir <- file.path(tempdir(), paste0("llmcat_pages_", substr(hash_obj(files), 1, 8)))

  rows <- lapply(seq_along(files), function(i) {
    f <- files[i]
    if (verbose && length(files) > 20 && i %% 50 == 0) lc_msg(sprintf("  read %d/%d files", i, length(files)))
    r <- tryCatch(read_one_file(f, reader, encoding, ocr, use_tess, attach_images, ocr_lang, pdf_min_chars,
                                dpi, max_pages, max_images, img_dir),
                  error = function(e) list(text = NA_character_, method = "error", n_pages = NA, needs_ocr = FALSE,
                                           images = character(), error = conditionMessage(e)))
    r$file <- f
    r
  })
  rel <- if (!is.null(root)) substring(normalizePath(files), nchar(root) + 2) else basename(files)
  ids <- switch(id_from,
                relative_path = sub("\\.[^.]+$", "", rel),
                stem = sub("\\.[^.]+$", "", basename(files)),
                basename = basename(files))
  ids <- make.unique(gsub("\\\\", "/", ids), sep = "_dup")
  out <- data.frame(id = ids, file = files, ext = tolower(tools::file_ext(files)),
                    text = vapply(rows, function(r) r$text %||% NA_character_, character(1)),
                    stringsAsFactors = FALSE)
  out$n_chars <- nchar(ifelse(is.na(out$text), "", out$text))
  out$n_pages <- vapply(rows, function(r) as.numeric(r$n_pages %||% NA), numeric(1))
  out$method <- vapply(rows, function(r) r$method %||% NA_character_, character(1))
  out$needs_ocr <- vapply(rows, function(r) isTRUE(r$needs_ocr), logical(1))
  out$images <- lapply(rows, function(r) r$images %||% character())
  out$error <- vapply(rows, function(r) r$error %||% NA_character_, character(1))
  n_err <- sum(!is.na(out$error)); n_ocr <- sum(out$needs_ocr)
  lc_msg(sprintf("Read %d file(s)%s%s.", nrow(out),
                 if (n_err) sprintf("; %d could not be read (see $error)", n_err) else "",
                 if (n_ocr) sprintf("; %d contain pages without text (set ocr = 'tesseract' or 'vision')", n_ocr) else ""),
         verbose = verbose)
  class(out) <- c("llm_documents", class(out))
  out
}

read_text_file <- function(f, encoding = "UTF-8") {
  raw <- readBin(f, "raw", file.info(f)$size)
  if (length(raw) >= 3 && all(raw[1:3] == as.raw(c(0xEF, 0xBB, 0xBF)))) raw <- raw[-(1:3)]
  txt <- rawToChar(raw)
  if (identical(toupper(encoding), "UTF-8")) {
    Encoding(txt) <- "UTF-8"
    if (!validUTF8(txt)) txt <- iconv(txt, from = "latin1", to = "UTF-8")
  } else txt <- iconv(txt, from = encoding, to = "UTF-8")
  gsub("\r\n?", "\n", txt)
}

strip_markup <- function(x) {
  x <- gsub("(?s)<(script|style)[^>]*>.*?</\\1>", " ", x, perl = TRUE, ignore.case = TRUE)
  x <- gsub("<br\\s*/?>|</p>|</div>|</li>|</h[1-6]>|</tr>", "\n", x, ignore.case = TRUE)
  x <- gsub("<[^>]+>", "", x)
  ents <- c("&amp;" = "&", "&lt;" = "<", "&gt;" = ">", "&quot;" = "\"", "&#39;" = "'", "&apos;" = "'", "&nbsp;" = " ")
  for (e in names(ents)) x <- gsub(e, ents[[e]], x, fixed = TRUE)
  x <- gsub("[ \t]+", " ", x)
  trimws(gsub("\n\\s*\n+", "\n\n", x))
}

zip_xml_text <- function(f, member, para_tag) {
  td <- tempfile("unz"); dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)
  utils::unzip(f, files = member, exdir = td)
  x <- read_text_file(file.path(td, member))
  x <- gsub(paste0("</", para_tag, ">"), "\n", x, fixed = TRUE)
  x <- gsub("<w:tab/>|<text:tab/>", "\t", x)
  x <- gsub("<w:br/>|<text:line-break/>", "\n", x)
  strip_markup(x)
}

strip_rtf <- function(x) {
  x <- gsub("\\\\par[d]?\\b ?", "\n", x)
  x <- gsub("\\\\'([0-9a-fA-F]{2})", "", x)
  x <- gsub("\\{\\\\\\*[^{}]*\\}", "", x)
  x <- gsub("\\{\\\\(fonttbl|colortbl|stylesheet|info)[^{}]*(\\{[^{}]*\\}[^{}]*)*\\}", "", x)
  x <- gsub("\\\\[a-zA-Z]+-?[0-9]* ?", "", x)
  x <- gsub("[{}]", "", x)
  trimws(gsub("\n\\s*\n+", "\n\n", x))
}

read_one_file <- function(f, reader, encoding, ocr, use_tess, attach_images, ocr_lang,
                          pdf_min_chars, dpi, max_pages, max_images, img_dir) {
  ext <- tolower(tools::file_ext(f))
  out <- list(text = NA_character_, method = ext, n_pages = 1, needs_ocr = FALSE, images = character(), error = NULL)
  if (reader == "readtext" && ext %in% .text_exts && ext != "pdf") {
    if (!requireNamespace("readtext", quietly = TRUE)) stopf("reader = 'readtext' needs the readtext package.")
    out$text <- readtext::readtext(f)$text; out$method <- "readtext"
    return(out)
  }
  if (ext %in% c("txt", "text", "md", "markdown", "rst", "log", "csv", "tsv", "jsonl")) {
    out$text <- read_text_file(f, encoding); out$method <- "text"
  } else if (ext == "json") {
    txt <- read_text_file(f, encoding)
    j <- safe_from_json(txt)
    key <- if (is.list(j)) intersect(c("text", "content", "body", "note", "response"), names(j))[1] else NA
    out$text <- if (!is.na(key) && is.character(j[[key]])) paste(j[[key]], collapse = "\n") else txt
    out$method <- if (!is.na(key)) paste0("json:", key) else "json"
  } else if (ext %in% c("html", "htm", "xml")) {
    txt <- read_text_file(f, encoding)
    if (requireNamespace("xml2", quietly = TRUE) && ext != "xml") {
      doc <- tryCatch(xml2::read_html(txt), error = function(e) NULL)
      if (!is.null(doc)) {
        xml2::xml_remove(xml2::xml_find_all(doc, "//script|//style"))
        out$text <- trimws(xml2::xml_text(doc)); out$method <- "xml2"
        return(out)
      }
    }
    out$text <- strip_markup(txt); out$method <- "markup"
  } else if (ext == "docx") {
    if (requireNamespace("officer", quietly = TRUE)) {
      s <- officer::docx_summary(officer::read_docx(f))
      s <- s[!is.na(s$text) & nzchar(s$text), , drop = FALSE]
      out$text <- paste(s$text, collapse = "\n"); out$method <- "officer"
    } else {
      out$text <- zip_xml_text(f, "word/document.xml", "w:p"); out$method <- "docx_xml"
    }
  } else if (ext == "odt") {
    out$text <- zip_xml_text(f, "content.xml", "text:p"); out$method <- "odt_xml"
  } else if (ext == "rtf") {
    if (requireNamespace("striprtf", quietly = TRUE)) {
      out$text <- paste(striprtf::read_rtf(f), collapse = "\n"); out$method <- "striprtf"
    } else { out$text <- strip_rtf(read_text_file(f, "latin1")); out$method <- "rtf_basic" }
  } else if (ext == "doc") {
    if (!requireNamespace("readtext", quietly = TRUE))
      stopf("Legacy .doc needs the readtext package (with antiword), or convert the file to .docx.")
    out$text <- readtext::readtext(f)$text; out$method <- "readtext"
  } else if (ext == "pdf") {
    return(read_pdf(f, ocr, use_tess, attach_images, ocr_lang, pdf_min_chars, dpi, max_pages, max_images, img_dir))
  } else if (ext %in% .image_exts) {
    out$method <- "image"
    if (use_tess && ocr != "vision") {
      out$text <- trimws(tesseract::ocr(f, engine = tesseract::tesseract(ocr_lang))); out$method <- "ocr_tesseract"
    }
    if (ocr == "vision" || attach_images) out$images <- f
    if (is.na(out$text) && !length(out$images)) { out$needs_ocr <- TRUE; out$error <- "image needs ocr = 'tesseract' or 'vision'" }
  }
  out
}

read_pdf <- function(f, ocr, use_tess, attach_images, ocr_lang, pdf_min_chars, dpi, max_pages, max_images, img_dir) {
  if (!requireNamespace("pdftools", quietly = TRUE)) stopf("Reading PDFs needs the pdftools package.")
  pages <- pdftools::pdf_text(f)
  if (length(pages) > max_pages) pages <- pages[seq_len(max_pages)]
  empty <- which(nchar(trimws(pages)) < pdf_min_chars)
  method <- "pdf_text"; images <- character(); needs <- FALSE
  if (length(empty)) {
    if (use_tess && ocr != "vision") {
      ot <- pdftools::pdf_ocr_text(f, pages = empty, dpi = max(dpi, 200), language = ocr_lang)
      pages[empty] <- ot; method <- if (length(empty) == length(pages)) "ocr_tesseract" else "pdf_text+ocr"
    } else if (ocr == "vision") {
      images <- render_pdf_pages(f, empty, dpi, img_dir)
      method <- if (length(empty) == length(pages)) "vision_pages" else "pdf_text+vision_pages"
    } else needs <- TRUE
  }
  if (attach_images) images <- unique(c(images, render_pdf_pages(f, seq_along(pages), dpi, img_dir)))
  if (length(images) > max_images) {
    warnf("%s: %d page images; only the first %d are attached (max_images).", basename(f), length(images), max_images)
    images <- images[seq_len(max_images)]
  }
  txt <- paste(trimws(pages), collapse = "\n\n")
  list(text = if (nzchar(trimws(txt))) txt else NA_character_, method = method, n_pages = length(pages),
       needs_ocr = needs, images = images, error = NULL)
}

render_pdf_pages <- function(f, pages, dpi, img_dir) {
  dir.create(img_dir, showWarnings = FALSE, recursive = TRUE)
  stem <- paste0(substr(hash_str(normalizePath(f)), 1, 10), "_p")
  fn <- file.path(img_dir, sprintf("%s%03d.png", stem, pages))
  todo <- !file.exists(fn)
  if (any(todo)) pdftools::pdf_convert(f, format = "png", pages = pages[todo], dpi = dpi, filenames = fn[todo], verbose = FALSE)
  fn
}
