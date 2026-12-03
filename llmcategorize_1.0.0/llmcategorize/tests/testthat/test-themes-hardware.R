feedback <- data.frame(id = paste0("s", 1:40), text = rep(c(
  "The instructor was engaging and clear", "Honestly the session was too long", "I want more practice time",
  "Food was cold and parking was awful", "Engaging instructor, but it ran long", "More hands-on practice please",
  "NA", "Great instructor, very engaging", "Too long, could be half the time", "Need more practice cases"), 4),
  stringsAsFactors = FALSE)
test_that("theme discovery grounds, merges and reports themes", {
  cb <- quiet(llm_discover_themes(feedback, text = "text", id = "id", model = mm("mock-a"), n_passes = 3,
                                  chunk_tokens = 120, output_dir = tmpout(), verbose = FALSE))
  expect_s3_class(cb, "llm_codebook")
  expect_true(all(c("Engaging instructors", "Session too long", "Want more practice") %in% cb$themes$theme))
  expect_false("Hallucinated theme" %in% cb$themes$theme)
  expect_true(cb$discovery$n_ungrounded > 0)
  expect_true(all(cb$themes$passes_found >= 1)); expect_true(nrow(cb$saturation) > 1)
  for (mg in c("embedding", "both")) {
    cb2 <- quiet(llm_discover_themes(feedback, text = "text", id = "id", model = mm("mock-a"), n_passes = 2, chunk_tokens = 120,
                                     merge = mg, embedding_model = "mock-embed", output_dir = tmpout(), verbose = FALSE))
    expect_gte(nrow(cb2$themes), 3)
  }
})
test_that("thematic analysis end to end, with file review", {
  out <- tmpout()
  ta <- quiet(llm_thematic_analysis(feedback, text = "text", id = "id", models = list(mm("mock-a"), mm("mock-b")),
                                    n_runs = 2, output_dir = out, verbose = FALSE, discover_args = list(chunk_tokens = 120)))
  expect_s3_class(ta, "llm_thematic")
  expect_true(all(c("theme", "n_present", "pct_present", "mean_proportion") %in% names(ta$prevalence)))
  expect_true(sum(ta$result$consensus$empty) == 4)
  rv <- quiet(llm_thematic_analysis(feedback, text = "text", id = "id", models = mm("mock-a"), review = "file",
                                    output_dir = out, verbose = FALSE, discover_args = list(chunk_tokens = 120)))
  expect_true(file.exists(rv$codebook_file))
  cb <- read_codebook(rv$codebook_file, type = "multi")
  ta2 <- quiet(llm_thematic_analysis(feedback, text = "text", id = "id", models = mm("mock-a"), codebook = rv$codebook_file,
                                     n_runs = 1, output_dir = out, verbose = FALSE))
  expect_equal(nrow(ta2$prevalence), nrow(cb$codebook))
})
test_that("hardware detection and recommendations return sane values", {
  hw <- detect_hardware(refresh = TRUE)
  expect_s3_class(hw, "llm_hardware"); expect_true(hw$ram_gb > 0)
  m <- quiet(check_model(mm("mock-a"), verbose = FALSE))
  rec <- recommend_settings(m, 2000, hw)
  expect_true(rec$concurrency >= 1)
  fake <- hw; fake$backend <- "cuda"; fake$usable_gpu_mem_gb <- 24
  m2 <- m; m2$resolved$loaded <- FALSE; m2$resolved$parallel <- NA
  rec2 <- recommend_settings(m2, 2000, fake)
  expect_true(rec2$fits_in_gpu); expect_gte(rec2$parallel, 4); expect_match(rec2$lms_command, "--parallel")
  fake$usable_gpu_mem_gb <- 3
  rec3 <- recommend_settings(m2, 2000, fake)
  expect_false(rec3$fits_in_gpu); expect_equal(rec3$parallel, 1)
})
