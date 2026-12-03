test_that("results come back in input order with correct ids, and concurrency is honoured", {
  mock_reset()
  out <- tmpout()
  res <- quiet(llm_categorize(films, cats, models = mm("mock-a", concurrency = 3), text = "text", id = "id",
                              output_dir = out, verbose = FALSE))
  expect_equal(res$data$id, films$id)
  r1 <- res$runs[res$runs$model == "mock-a", ]
  expect_equal(res$data$llm_label, r1$label[match(films$id, r1$id)])
  st <- mock_stats()
  expect_lte(st$max_in_flight, 3); expect_gte(st$max_in_flight, 2)
  expect_true(all(file.exists(res$files)))
  # resume: nothing re-sent
  mock_reset()
  res2 <- quiet(llm_categorize(films, cats, models = mm("mock-a", concurrency = 3), text = "text", id = "id",
                               output_dir = out, verbose = FALSE, preflight = FALSE))
  expect_equal(mock_stats()$requests, 0)
  expect_equal(res2$data$llm_label, res$data$llm_label)
  # changed codebook -> new cache key -> re-sent
  res3 <- quiet(llm_categorize(films, llm_task(cats, context = "changed"), models = mm("mock-a"), text = "text",
                               id = "id", output_dir = out, verbose = FALSE, preflight = FALSE))
  expect_equal(mock_stats()$requests, 12)
})

test_that("repeated runs use different seeds and failures never vote", {
  mock_reset()
  d <- films; d$text[4] <- "FAILME please"
  res <- quiet(llm_categorize(d, cats, models = list(mm("mock-a"), mm("mock-b"), mm("dropper")), n_runs = 2,
                              text = "text", id = "id", output_dir = tmpout(), verbose = FALSE, max_attempts = 2))
  seeds <- unique(res$manifest$runs$`mock-a`$`1`$seed, res$manifest$runs$`mock-a`$`2`$seed)
  expect_equal(c(res$manifest$runs$`mock-a`$`1`$seed, res$manifest$runs$`mock-a`$`2`$seed), c(1, 2))
  expect_equal(res$manifest$runs$`mock-a`$`1`$temperature, 0.7)
  f <- res$runs[res$runs$id == "4" & res$runs$model == "dropper", ]
  expect_true(all(f$status == "invalid_output"))
  c4 <- res$consensus[res$consensus$id == "4", ]
  expect_equal(c4$n_failed, 2); expect_equal(c4$n_valid, 4)
  expect_true(all(res$consensus$n_runs == 6))
  expect_false(is.null(res$agreement$overall$alpha))
})

test_that("a dead server fails fast with a clear message (no infinite loop)", {
  t0 <- Sys.time()
  expect_error(llm_categorize(films, cats, models = llm_model("x", base_url = "http://127.0.0.1:18999"),
                              text = "text", output_dir = tmpout(), verbose = FALSE), "No LLM server answered")
  expect_error(quiet(llm_categorize(films, cats, models = llm_model("x", base_url = "http://127.0.0.1:18999"),
                                    text = "text", output_dir = tmpout(), verbose = FALSE, preflight = FALSE,
                                    max_attempts = 2)), "nothing answered")
  expect_lt(as.numeric(difftime(Sys.time(), t0, units = "secs")), 30)
})

test_that("rate limits, truncation, <think> output and schema fallback are handled", {
  r <- quiet(llm_categorize(films[1:4, ], cats, models = mm("flaky"), text = "text", output_dir = tmpout(), verbose = FALSE))
  expect_true(all(r$runs$status == "ok")); expect_true(all(r$runs$attempts >= 1))
  r <- quiet(llm_categorize(films[1:4, ], cats, models = mm("trunc", max_tokens = 600), text = "text", output_dir = tmpout(), verbose = FALSE))
  expect_true(all(r$runs$status == "ok"))
  r <- quiet(llm_categorize(films[1:4, ], cats, models = mm("thinker"), text = "text", output_dir = tmpout(), verbose = FALSE))
  expect_true(all(r$runs$status == "ok"))
  m <- quiet(check_model(mm("noschema"), verbose = FALSE))
  expect_equal(m$resolved$structured, "json_object")
  r <- quiet(llm_categorize(films[1:4, ], cats, models = mm("noschema"), text = "text", output_dir = tmpout(), verbose = FALSE))
  expect_true(all(r$runs$status == "ok"))
  r <- quiet(llm_categorize(films[1:4, ], cats, models = mm("mock-a", structured = "tool"), text = "text", output_dir = tmpout(), verbose = FALSE))
  expect_true(all(r$runs$status == "ok"))
  r <- quiet(llm_categorize(films[1:4, ], cats, models = mm("error500"), text = "text", output_dir = tmpout(),
                            verbose = FALSE, preflight = FALSE, max_attempts = 2))
  expect_true(all(r$runs$status == "http_500"))
})

test_that("log-probabilities feed probability-based aggregation", {
  r <- quiet(llm_categorize(films, cats, models = list(mm("mock-a", logprobs = TRUE), mm("mock-b", logprobs = TRUE)),
                            text = "text", output_dir = tmpout(), verbose = FALSE, aggregate = "mean_prob"))
  expect_true(all(r$runs$label_prob > 0.6 & r$runs$label_prob <= 0.7 + 1e-9))
  expect_true(all(!is.na(r$runs$label_dist)))
  expect_true(all(r$consensus$label %in% c(cats, "Unclear")))
  for (a in c("logprob", "confidence", "weighted", "unanimous", "threshold")) {
    r2 <- quiet(llm_categorize(films, cats, models = list(mm("mock-a", logprobs = TRUE), mm("mock-b", logprobs = TRUE)),
                               text = "text", output_dir = tmpout(), verbose = FALSE, aggregate = a, preflight = FALSE))
    expect_equal(nrow(r2$consensus), 12)
  }
})

test_that("validation: unmapped values don't crash; retry, hint and override work", {
  v <- validate_lookup("country", list(Hollywood = "US", European = c("FR", "DE"), Asian = c("JP", "KR")))
  r <- quiet(llm_categorize(films, cats, models = mm("mock-c"), text = "text", output_dir = tmpout(), verbose = FALSE, validators = v))
  expect_true(all(is.na(r$consensus$validation_ok[films$country == "BR"])))
  for (mode in c("retry", "retry_with_hint")) {
    r2 <- quiet(llm_categorize(films, cats, models = list(mm("mock-a"), mm("mock-c")), text = "text", output_dir = tmpout(),
                               verbose = FALSE, validators = v, on_mismatch = mode, max_validation_retries = 1))
    expect_true("phase" %in% names(r2$runs))
    if (any(r$consensus$validation_ok %in% FALSE)) expect_true(any(grepl("retry", r2$runs$phase)))
  }
  r3 <- quiet(llm_categorize(films, cats, models = mm("mock-c"), text = "text", output_dir = tmpout(), verbose = FALSE,
                             validators = v, on_mismatch = "override"))
  ov <- r3$consensus$label_source %in% "validator"
  expect_true(all(r3$consensus$label[ov] == c(US = "Hollywood", FR = "European", JP = "Asian")[films$country[ov]]))
  r4 <- quiet(llm_categorize(films, cats, models = list(mm("mock-a"), mm("mock-b")), text = "text", output_dir = tmpout(),
                             verbose = FALSE, validators = v, validate_level = "run"))
  expect_true("valid" %in% names(r4$runs))
  rule <- validate_rule(function(row, result) result$label != "Other", name = "no other")
  r5 <- quiet(llm_categorize(films, cats, models = mm("mock-a"), text = "text", output_dir = tmpout(), verbose = FALSE, validators = rule))
  expect_true(all(r5$consensus$validation_ok[r5$consensus$label == "Other"] %in% FALSE))
})

test_that("multi-label, ordinal and extraction tasks work", {
  fb <- data.frame(id = 1:8, text = c("The instructor was engaging", "The session was too long", "More practice please",
                                      "Food was cold", "Engaging instructor but too long", "hands-on practice was great",
                                      "Parking was hard", "Instructor engaging, more practice"), stringsAsFactors = FALSE)
  th <- llm_task(c("Engaging instructors", "Session too long", "Want more practice"), type = "multi", evidence = TRUE)
  r <- quiet(llm_categorize(fb, th, models = list(mm("mock-a"), mm("mock-b")), n_runs = 2, text = "text", id = "id",
                            output_dir = tmpout(), verbose = FALSE))
  expect_true(all(c("prop_engaging_instructors", "engaging_instructors", "labels", "uncoded") %in% names(r$consensus)))
  expect_true(r$consensus$engaging_instructors[1])
  expect_false(is.null(r$agreement$per_category))
  sev <- llm_task(type = "ordinal", levels = c("0" = "none", "1" = "mild", "2" = "moderate", "3" = "severe"))
  r2 <- quiet(llm_categorize(fb, sev, models = list(mm("mock-a"), mm("mock-b")), text = "text", id = "id", output_dir = tmpout(), verbose = FALSE))
  expect_true(all(r2$consensus$rating %in% c("0", "1", "2", "3", "Unclear")))
  ex <- llm_task(type = "extract", fields = list(topics = list(type = "array", description = "topics mentioned"),
                                                 sentiment = list(type = "enum", values = c("positive", "negative", "mixed"))))
  r3 <- quiet(llm_categorize(fb, ex, models = list(mm("mock-a"), mm("mock-b")), text = "text", id = "id", output_dir = tmpout(), verbose = FALSE))
  expect_true(all(c("topics", "sentiment", "agree_sentiment") %in% names(r3$consensus)))
})

test_that("batching verifies ids and retries missing items singly", {
  r <- quiet(llm_categorize(films, cats, models = mm("dropper"), text = "text", id = "id", items_per_request = 4,
                            output_dir = tmpout(), verbose = FALSE))
  expect_true(all(r$runs$status == "ok"))
  expect_equal(sort(r$runs$id), sort(films$id))
})

test_that("long texts are chunked and recombined; empty texts are skipped", {
  long <- paste(rep("The film was produced in Japan by an Asian studio. ", 120), collapse = "\n\n")
  d <- data.frame(id = c("a", "b", "c"), text = c(long, "A European art film", NA), stringsAsFactors = FALSE)
  r <- quiet(llm_categorize(d, cats, models = mm("mock-a"), text = "text", id = "id", output_dir = tmpout(),
                            verbose = FALSE, max_input_tokens = 300))
  expect_equal(nrow(r$runs), 2)
  expect_equal(r$runs$chunk, c(0, 0))
  expect_true(r$consensus$empty[3]); expect_true(is.na(r$consensus$label[3]))
  expect_error(quiet(llm_categorize(d, cats, models = mm("mock-a"), text = "text", id = "id", output_dir = tmpout(),
                                    verbose = FALSE, max_input_tokens = 300, long_text = "error")), "exceed")
})

test_that("schedules, dry run, evaluation and run columns", {
  for (s in c("sequential", "concurrent")) {
    r <- quiet(llm_categorize(films, cats, models = list(mm("mock-a"), mm("mock-b")), text = "text", id = "id",
                              schedule = s, output_dir = tmpout(), verbose = FALSE, include_run_columns = TRUE))
    expect_equal(nrow(r$consensus), 12)
    expect_true(any(grepl("^llm_label__mock", names(r$data))))
  }
  mock_reset()
  dr <- capture.output(x <- quiet(llm_categorize(films, cats, models = mm("mock-a"), text = "text", dry_run = TRUE, verbose = FALSE)))
  expect_true(any(grepl("DRY RUN", dr))); expect_lte(mock_stats()$requests, 1)
  gold <- data.frame(id = films$id, label = rep(c("Hollywood", "European", "Asian", "Other"), 3))
  r <- quiet(llm_categorize(films, cats, models = list(mm("mock-a"), mm("mock-b"), mm("mock-c")), text = "text", id = "id",
                            output_dir = tmpout(), verbose = FALSE))
  ev <- llm_evaluate(r, gold, by = c("consensus", "model"))
  expect_true(all(c("accuracy", "macro_f1", "kappa") %in% names(ev$summary)))
  expect_equal(nrow(ev$summary), 4)
  w <- model_weights(ev)
  expect_equal(length(w), 3)
})

test_that("concurrency tuning picks the server's slot count", {
  url <- start_mock(18412, slots = 4, delay = 0.15)
  d <- data.frame(id = 1:80, text = paste("item", 1:80))
  r <- quiet(llm_categorize(d, cats, models = llm_model("mock-a", base_url = url, concurrency = "tune"), text = "text",
                            id = "id", output_dir = tmpout(), verbose = FALSE))
  k <- r$manifest$run_stats$`mock-a`$concurrency
  expect_true(k %in% c(4, 8))
  expect_equal(sum(r$runs$status == "ok"), 80)
})
