# Hardware detection and throughput settings -----------------------------------

#' Detect this computer's CPU, RAM and GPU(s)
#'
#' Uses `nvidia-smi` (NVIDIA), `rocm-smi` (AMD on Linux), `sysctl` (macOS /
#' Apple Silicon unified memory) and PowerShell CIM queries (Windows). Results
#' are cached for the session; use `refresh = TRUE` to re-detect.
#' @param refresh Re-run detection instead of using the cached result.
#' @return A list of class `llm_hardware`.
#' @export
detect_hardware <- function(refresh = FALSE) {
  if (!refresh && !is.null(.lc_env$hardware)) return(.lc_env$hardware)
  si <- Sys.info()
  os <- si[["sysname"]]
  hw <- list(os = os, os_release = si[["release"]], arch = si[["machine"]],
             cpu = NA_character_, cores_logical = parallel_cores(TRUE), cores_physical = parallel_cores(FALSE),
             ram_gb = NA_real_, ram_free_gb = NA_real_, gpus = empty_gpu_df(),
             apple_silicon = FALSE, backend = "cpu", usable_gpu_mem_gb = 0)
  if (os == "Linux") {
    mi <- tryCatch(readLines("/proc/meminfo", n = 5), error = function(e) character())
    getkb <- function(k) { l <- grep(paste0("^", k, ":"), mi, value = TRUE); if (length(l)) as.numeric(gsub("[^0-9]", "", l)) / 1024^2 else NA }
    hw$ram_gb <- getkb("MemTotal"); hw$ram_free_gb <- getkb("MemAvailable")
    ci <- tryCatch(readLines("/proc/cpuinfo", n = 30), error = function(e) character())
    mn <- grep("^model name", ci, value = TRUE)
    if (length(mn)) hw$cpu <- trimws(sub("^[^:]*:", "", mn[1]))
  } else if (os == "Darwin") {
    hw$ram_gb <- as_num(run_cmd("sysctl", c("-n", "hw.memsize"))) / 1024^3
    hw$cpu <- paste(run_cmd("sysctl", c("-n", "machdep.cpu.brand_string")) %||% NA, collapse = " ")
    hw$apple_silicon <- identical(si[["machine"]], "arm64")
  } else if (os == "Windows") {
    ps <- function(cmd) run_cmd("powershell", c("-NoProfile", "-Command", shQuote(cmd)), timeout = 20)
    hw$ram_gb <- as_num(ps("(Get-CimInstance Win32_ComputerSystem).TotalPhysicalMemory")) / 1024^3
    hw$ram_free_gb <- as_num(ps("(Get-CimInstance Win32_OperatingSystem).FreePhysicalMemory")) / 1024^2
    hw$cpu <- paste(ps("(Get-CimInstance Win32_Processor).Name") %||% NA, collapse = " ")
  }

  nv <- run_cmd("nvidia-smi", c("--query-gpu=index,name,memory.total,memory.free,driver_version",
                                "--format=csv,noheader,nounits"), timeout = 15)
  if (length(nv)) {
    parts <- strsplit(nv, ",\\s*")
    hw$gpus <- do.call(rbind, lapply(parts, function(p) data.frame(
      vendor = "NVIDIA", name = p[2], vram_total_gb = as.numeric(p[3]) / 1024,
      vram_free_gb = as.numeric(p[4]) / 1024, driver = p[5], stringsAsFactors = FALSE)))
    hw$backend <- "cuda"
  } else if (os == "Linux") {
    rj <- run_cmd("rocm-smi", c("--showmeminfo", "vram", "--showproductname", "--json"), timeout = 15)
    j <- if (length(rj)) safe_from_json(paste(rj, collapse = "")) else NULL
    if (length(j)) {
      hw$gpus <- do.call(rbind, lapply(names(j), function(card) {
        c0 <- j[[card]]
        tot <- as_num(c0[["VRAM Total Memory (B)"]]) / 1024^3
        used <- as_num(c0[["VRAM Total Used Memory (B)"]]) / 1024^3
        data.frame(vendor = "AMD", name = as_cell(c0[["Card series"]] %||% c0[["Card Series"]] %||% card),
                   vram_total_gb = tot, vram_free_gb = tot - used, driver = NA_character_, stringsAsFactors = FALSE)
      }))
      hw$backend <- "rocm"
    }
  }
  if (hw$apple_silicon) {
    wired <- as_num(run_cmd("sysctl", c("-n", "iogpu.wired_limit_mb")))
    frac <- if (!is.na(hw$ram_gb) && hw$ram_gb > 36) 0.75 else 0.67
    usable <- if (!is.na(wired) && wired > 0) wired / 1024 else hw$ram_gb * frac
    hw$gpus <- data.frame(vendor = "Apple", name = hw$cpu, vram_total_gb = usable, vram_free_gb = usable,
                          driver = NA_character_, stringsAsFactors = FALSE)
    hw$backend <- "metal"
  }
  if (!nrow(hw$gpus) && os == "Windows") {
    vc <- run_cmd("powershell", c("-NoProfile", "-Command",
                  shQuote("Get-CimInstance Win32_VideoController | Select-Object Name,AdapterRAM | ConvertTo-Json")), timeout = 20)
    j <- if (length(vc)) safe_from_json(paste(vc, collapse = "")) else NULL
    if (!is.null(j)) {
      if (!is.null(j$Name)) j <- list(j)
      hw$gpus <- do.call(rbind, lapply(j, function(g) data.frame(
        vendor = if (grepl("AMD|Radeon", g$Name)) "AMD" else if (grepl("Intel", g$Name)) "Intel" else "Other",
        name = g$Name, vram_total_gb = as_num(g$AdapterRAM) / 1024^3, vram_free_gb = NA_real_,
        driver = NA_character_, stringsAsFactors = FALSE)))
      hw$backend <- "vulkan"
      hw$note <- "Windows reports at most 4 GB for non-NVIDIA GPUs; VRAM figures may be underestimates."
    }
  }
  if (nrow(hw$gpus)) {
    free <- hw$gpus$vram_free_gb
    hw$usable_gpu_mem_gb <- sum(ifelse(is.na(free), hw$gpus$vram_total_gb, free), na.rm = TRUE)
    hw$total_gpu_mem_gb <- sum(hw$gpus$vram_total_gb, na.rm = TRUE)
  }
  class(hw) <- "llm_hardware"
  .lc_env$hardware <- hw
  hw
}

empty_gpu_df <- function() data.frame(vendor = character(), name = character(), vram_total_gb = numeric(),
                                      vram_free_gb = numeric(), driver = character(), stringsAsFactors = FALSE)

parallel_cores <- function(logical) tryCatch(parallel::detectCores(logical = logical), error = function(e) NA_integer_)

#' @export
print.llm_hardware <- function(x, ...) {
  cat("<llm_hardware>\n")
  cat(sprintf("  OS: %s %s (%s)\n", x$os, x$os_release, x$arch))
  cat(sprintf("  CPU: %s | cores: %s physical / %s logical\n", x$cpu, x$cores_physical, x$cores_logical))
  cat(sprintf("  RAM: %.1f GB%s\n", x$ram_gb, if (!is.na(x$ram_free_gb)) sprintf(" (%.1f GB available)", x$ram_free_gb) else ""))
  if (nrow(x$gpus)) {
    for (i in seq_len(nrow(x$gpus))) {
      g <- x$gpus[i, ]
      cat(sprintf("  GPU %d: %s %s | %.1f GB%s\n", i, g$vendor, g$name, g$vram_total_gb,
                  if (!is.na(g$vram_free_gb)) sprintf(" (%.1f GB free)", g$vram_free_gb) else ""))
    }
    cat(sprintf("  Backend: %s | memory usable for models: ~%.1f GB\n", x$backend, x$usable_gpu_mem_gb))
  } else cat("  GPU: none detected (CPU inference)\n")
  if (!is.null(x$note)) cat("  Note:", x$note, "\n")
  invisible(x)
}

#' Current GPU utilization (NVIDIA only), in percent
#' @export
gpu_utilization <- function() {
  out <- run_cmd("nvidia-smi", c("--query-gpu=utilization.gpu", "--format=csv,noheader,nounits"), timeout = 5)
  if (is.null(out)) return(NA_real_)
  mean(suppressWarnings(as.numeric(out)), na.rm = TRUE)
}

# Parameter count (billions) from metadata or the model name.
model_params_b <- function(params = NA, name = NULL, size_gb = NA) {
  p <- if (length(params) && !is.null(params[[1]])) suppressWarnings(as.numeric(sub("[Bb]$", "", as.character(params[[1]])))) else NA_real_
  if (!is.na(p)) return(p)
  if (!is.null(name)) {
    m <- regmatches(tolower(name), regexpr("[0-9]+(\\.[0-9]+)?b", tolower(name)))
    if (length(m)) return(as.numeric(sub("b$", "", m)))
  }
  if (length(size_gb) && !is.na(size_gb)) return(size_gb / 0.6)
  NA_real_
}

#' Recommend throughput settings for a model on this hardware
#'
#' Estimates how many requests to keep in flight, how much context each needs,
#' and whether several models can share the GPU at once. When the model is
#' already loaded, the server's own parallel-slot setting is used. Use
#' [tune_concurrency()] to measure instead of estimate.
#' @param model An [llm_model()] (ideally after [check_model()]).
#' @param tokens_per_request Expected prompt + output tokens per request.
#' @param hardware Output of [detect_hardware()].
#' @return A list with `concurrency`, `parallel`, `context_length`, `gpu`,
#'   `fits_in_gpu`, `model_gb`, `notes`, and a suggested `lms_command`.
#' @export
recommend_settings <- function(model, tokens_per_request = 2048, hardware = detect_hardware()) {
  r <- model$resolved
  notes <- character()
  if (model$provider %in% c("openai", "anthropic", "gemini", "openrouter", "ellmer") ||
      endpoint_locality(model$root_url) == "remote") {
    k <- if (!is.null(model$rpm)) max(1, min(16, ceiling(model$rpm / 60 * 5))) else 8
    return(list(concurrency = k, parallel = NA, context_length = NA, gpu = NA, fits_in_gpu = NA, model_gb = 0,
                kv_gb = 0, local = FALSE, notes = "Cloud/remote endpoint: concurrency limited by rate limits, not this computer.",
                lms_command = NULL))
  }
  if (endpoint_locality(model$root_url) == "lan")
    notes <- c(notes, "Server is on another machine; local hardware detection does not describe it. Consider concurrency = 'tune'.")
  server <- r$server_type %||% model$provider
  params_b <- model_params_b(r$params, model$model, r$size_gb %||% NA)
  size_gb <- r$size_gb %||% NA
  if (is.na(size_gb) && !is.na(params_b)) size_gb <- params_b * 0.6
  if (is.na(size_gb)) { size_gb <- 6; notes <- c(notes, "Model size unknown; assuming ~6 GB.") }
  if (is.na(params_b)) params_b <- size_gb / 0.6
  kv_mb_tok <- min(0.4, max(0.08, 0.06 + 0.0045 * params_b))
  ctx_slot <- max(2048, ceiling(tokens_per_request * 1.25 / 1024) * 1024)
  cap <- switch(hardware$backend, cuda = 16, metal = 8, rocm = 8, vulkan = 4, 2)
  if (server == "vllm") cap <- 64
  usable <- hardware$usable_gpu_mem_gb
  already <- isTRUE(r$loaded)
  overhead <- 1 + 0.05 * size_gb
  if (usable <= 0) {
    k <- 2; fits <- FALSE; gpu <- "off"
    notes <- c(notes, "No GPU detected: inference runs on CPU, where parallel requests add little.")
  } else {
    avail <- if (already) usable + size_gb else usable
    free_for_kv <- avail - size_gb - overhead
    fits <- free_for_kv > (ctx_slot * kv_mb_tok / 1024)
    if (!fits) {
      k <- 1; gpu <- round(max(0.1, min(1, (avail - overhead) / size_gb)), 2)
      notes <- c(notes, sprintf("Model (~%.1f GB) does not fit fully in GPU memory (~%.1f GB); partial offload (gpu = %s). A smaller quantization would be much faster.",
                                size_gb, avail, gpu))
    } else {
      k <- floor(free_for_kv / (ctx_slot * kv_mb_tok / 1024))
      k <- max(1, min(cap, k)); gpu <- "max"
    }
  }
  if (!is.null(r$parallel) && !is.na(r$parallel) && already) {
    if (r$parallel < k)
      notes <- c(notes, sprintf("Loaded with %d parallel slot(s); memory suggests %d would fit. Reload with more slots for higher throughput (manage_models = 'yes' does this).",
                                as.integer(r$parallel), k))
    k_use <- r$parallel
  } else k_use <- k
  ctx_total <- ctx_slot * k
  if (!is.na(r$max_context_length %||% NA)) ctx_total <- min(ctx_total, r$max_context_length * max(1, k))
  if (server == "ollama") notes <- c(notes, sprintf("Ollama: set OLLAMA_NUM_PARALLEL=%d (and OLLAMA_CONTEXT_LENGTH=%d) before starting the server for this throughput.", k, ctx_slot))
  if (server == "llamacpp") notes <- c(notes, sprintf("llama.cpp server: start with --parallel %d --ctx-size %d to match.", k, ctx_total))
  cmd <- if (server == "lmstudio") sprintf("lms load %s --gpu %s --context-length %d --parallel %d -y",
                                           model$model %||% "<model>", gpu, as.integer(ctx_total), as.integer(k)) else NULL
  list(concurrency = as.integer(max(1, k_use)), parallel = as.integer(k), context_length = as.integer(ctx_total),
       context_per_slot = as.integer(ctx_slot), gpu = gpu, fits_in_gpu = fits, model_gb = size_gb,
       kv_gb = k * ctx_slot * kv_mb_tok / 1024, local = TRUE, notes = notes, lms_command = cmd)
}

#' Measure the best concurrency for a model
#'
#' Sends small batches of real requests at increasing concurrency and keeps the
#' smallest level that reaches ~92% of the best throughput. Used by
#' [llm_categorize()] when `concurrency = "tune"`; results from tuning are
#' real classifications and are kept in the cache.
#' @param run_fn A function(items, k) that runs `items` at concurrency `k`
#'   and returns elapsed seconds (supplied internally).
#' @param levels Concurrency levels to try.
#' @param items_per_level Items per level (default `2 * k`, at least 6).
#' @noRd
tune_concurrency_internal <- function(run_fn, n_items, levels = c(1, 2, 4, 8, 16), verbose = TRUE, label = "") {
  used <- 0; res <- data.frame(k = integer(), items = integer(), seconds = numeric(), rate = numeric())
  for (k in levels) {
    n <- max(6, 2 * k)
    if (used + n > n_items) break
    idx <- seq.int(used + 1, used + n)
    secs <- run_fn(idx, k)
    used <- used + n
    rate <- n / max(secs, 1e-6)
    res <- rbind(res, data.frame(k = k, items = n, seconds = secs, rate = rate))
    lc_msg(sprintf("  [tune %s] concurrency %2d: %.2f items/s", label, k, rate), verbose = verbose)
    if (nrow(res) >= 2 && rate < 1.08 * max(res$rate[-nrow(res)])) break
  }
  if (!nrow(res)) return(list(best = 1, table = res, used = used))
  best <- res$k[which(res$rate >= 0.92 * max(res$rate))[1]]
  list(best = best, table = res, used = used)
}
