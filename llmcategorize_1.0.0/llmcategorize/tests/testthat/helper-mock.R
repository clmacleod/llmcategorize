mock_script <- function() {
  p <- system.file("mock", "mock_server.py", package = "llmcategorize")
  if (!nzchar(p)) p <- normalizePath(file.path("..", "..", "inst", "mock", "mock_server.py"), mustWork = FALSE)
  p
}
start_mock <- function(port, slots = 4, delay = 0.03) {
  if (!nzchar(Sys.which("python3"))) testthat::skip("python3 not available for the mock server")
  pid <- system(sprintf("python3 -I %s %d %d %s > /dev/null 2>&1 & echo $!", shQuote(mock_script()), port, slots, delay), intern = TRUE)
  for (i in 1:50) { ok <- tryCatch({ curl::curl_fetch_memory(sprintf("http://127.0.0.1:%d/v1/models", port)); TRUE }, error = function(e) FALSE); if (ok) break; Sys.sleep(0.1) }
  withr::defer(tools::pskill(as.integer(pid)), testthat::teardown_env())
  sprintf("http://127.0.0.1:%d", port)
}
if (!exists(".mock_url")) .mock_url <- start_mock(18411)
mock_stats <- function(url = .mock_url) jsonlite::fromJSON(rawToChar(curl::curl_fetch_memory(paste0(url, "/stats"))$content))
mock_reset <- function(url = .mock_url) { h <- curl::new_handle(); curl::handle_setopt(h, copypostfields = "{}"); curl::curl_fetch_memory(paste0(url, "/reset"), handle = h) }
mm <- function(model, ...) llm_model(model, base_url = .mock_url, ...)
quiet <- function(expr) suppressMessages(suppressWarnings(expr))
tmpout <- function() tempfile("llmout")
films <- data.frame(
  id = as.character(1:12),
  text = rep(c("A Hollywood blockbuster made by US studios", "A European art film shot in France",
               "An Asian drama produced in Japan", "Something else entirely"), 3),
  country = rep(c("US", "FR", "JP", "BR"), 3), stringsAsFactors = FALSE)
cats <- c("Hollywood", "European", "Asian", "Other")
