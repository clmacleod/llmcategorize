# llmcategorize

Classify, rate, multi-label code, or extract fields from text using one or more LLMs, on your own machine (LM Studio, Ollama, llama.cpp, vLLM) or in the cloud (OpenAI, Anthropic, Gemini, OpenRouter, or anything [ellmer](https://ellmer.tidyverse.org) supports). It also discovers themes when you don't know the categories yet.

What it does:
- **Inputs:** data frame columns, character vectors, or folders of documents: txt, md, csv, json, html, docx, odt, rtf, PDF and images, with OCR or vision models as switches.
- **Hardware tuning:** detects your hardware and sets concurrency to match. It sends parallel requests so LM Studio 0.4+ can batch them on the GPU, can load and unload LM Studio models itself, and can benchmark the best concurrency.
- **Resumable runs:** every response is cached as it arrives, so an interrupted run picks up where it stopped.
- **Ensembles:** several models and/or repeated runs are combined into a consensus label, with vote share, agreement statistics (Krippendorff's α, Fleiss' κ, Cohen's κ) and a `needs_review` flag.
- **Validation:** results can be checked against reference fields or your own rules. Mismatches can be flagged, re-asked, re-asked with a hint, or overridden.
- **Evaluation:** scores results against human labels (accuracy, per-class F1, κ, confusion matrix, accuracy by agreement level).
- **Privacy guard:** nothing leaves your computer unless you explicitly allow it.

## Install

```r
install.packages("llmcategorize_1.0.0.tar.gz", repos = NULL, type = "source")
# required: curl, jsonlite, digest
# optional: pdftools (PDF), officer/xml2/striprtf (Word/HTML/RTF), tesseract (OCR), ellmer, writexl/openxlsx
```

Without installing, you can also load it from the source folder: `for (f in list.files("llmcategorize/R", full.names = TRUE)) source(f)`.

## Quick start (LM Studio)

```r
library(llmcategorize)
res <- llm_categorize(tweets, task = c("Stigmatizing", "Not stigmatizing"), text = "tweet", id = "tweet_id")
res$data        # your data + llm_label, llm_vote_share, llm_needs_review, ...
```

With no model given, it uses whatever model is loaded in LM Studio at `localhost:1234`. Use `dry_run = TRUE` to see the exact prompts, schema and request count without sending anything.

## Hardware and throughput

```r
detect_hardware()                     # CPU, RAM, NVIDIA/AMD VRAM, Apple unified memory
m <- check_model(llm_model("qwen3-14b"))   # structured mode, logprobs, vision, context, slots
recommend_settings(m, tokens_per_request = 2500)
#> concurrency, parallel slots, context length, gpu offload, fits_in_gpu, and an `lms load ...` command
```

In `llm_categorize()`:

- **`concurrency`**:
  - `"auto"` (default): uses the server's slot count when the model is loaded, otherwise a memory-based estimate.
  - `"tune"`: benchmarks 1/2/4/8/... requests at a time on real items, keeps the results, and uses the smallest level within 8% of the best throughput.
  - a number: fixed.
- **`manage_models`** (LM Studio, needs the `lms` CLI that ships with it):
  - `"auto"`: loads models that aren't loaded yet, with recommended GPU offload, context and `--parallel` slots, and unloads them between models.
  - `"yes"`: also reloads already-loaded models that have too few slots.
  - `"no"`: never touches your models.
- **`schedule`**:
  - `"sequential"`: one model at a time, so each gets the whole GPU.
  - `"concurrent"`: all models at once.
  - `"auto"`: concurrent when the models fit in memory together or all are remote.
- Throughput tips:
  - Keep `items_per_request = 1` and let concurrency do the batching. The server batches on the GPU, and items don't influence each other.
  - GPU utilization is sampled during runs on NVIDIA cards and stored in `res$manifest$gpu_utilization`.
  - The system prompt is identical across requests, so the server's prompt cache is reused.

## Model sources

```r
llm_model("gemma-3-12b-it")                                        # LM Studio (default)
llm_model("qwen2.5:14b", provider = "ollama")                      # Ollama
llm_model("my-model", base_url = "http://localhost:8080")          # llama.cpp server
llm_model("meta-llama/Llama-3.1-8B-Instruct", base_url = "http://gpu-box.lan:8000", allow_remote = "lan")  # vLLM on a lab server
llm_model("gpt-4o-mini", provider = "openai", allow_remote = TRUE)
llm_model("claude-sonnet-5-5", provider = "anthropic", allow_remote = TRUE)
llm_model("gemini-2.5-flash", provider = "gemini", allow_remote = TRUE)
llm_model(chat = function() ellmer::chat_azure_openai(...), allow_remote = TRUE)   # any ellmer provider
```

- **Privacy:** `allow_remote = FALSE` (the default) allows only this computer. `"lan"` adds private-network servers, and `TRUE` allows the cloud. Set it for the whole session with `options(llmcategorize.allow_remote = ...)`.
- **`structured`**: `"auto"` probes and picks the first mode that works: `json_schema`, then `json_object`, then a forced tool call, then the schema in the prompt.
- **`logprobs = TRUE`**: requests token probabilities for confidence and probability-weighted votes. On LM Studio's chat-completions endpoint they may come back empty; llama.cpp server, vLLM and OpenAI chat models return them.
- **Anthropic:** API version `2026-10-21` (the default) does not accept `temperature`. Pass `api_version = "2023-06-01"` if you need temperature control.
- **OpenAI reasoning models** (o-series, GPT-5): `max_completion_tokens` is used automatically, and temperature is not sent.

## Inputs

```r
llm_categorize(df, task, text = c("title", "overview", "production_countries"), id = "id")  # several columns, shown as labeled fields
llm_categorize("notes/", task)                                         # one file = one case
docs <- read_documents("notes/", ocr = "tesseract")                    # scanned PDFs/images through local OCR
docs <- read_documents("scans/", ocr = "vision", attach_images = TRUE) # page images go to a vision model
llm_categorize(docs, task, models = llm_model("qwen2.5-vl-7b"))        # checked first: the run stops if the model can't read images
```

Image input is confirmed two ways before any data is sent: the server's own report (LM Studio `capabilities.vision`, Ollama `capabilities`, llama.cpp `modalities`) and a live test where the model must name the colors of two tiny images. OCR availability is checked with `check_ocr()`. Long texts are split into chunks (`long_text = "chunk"`) and recombined; nothing is silently truncated.

## Task types and codebooks

```r
# single label, with definitions, criteria, few-shot examples, evidence quotes
stigma <- llm_task(
  c("Stigmatizing", "Not stigmatizing", "Counter-stigma"),
  descriptions = list(Stigmatizing = "Portrays people who use drugs as dangerous, weak, or to blame"),
  exclude = list(Stigmatizing = "Clinical descriptions of substance use without judgement"),
  examples = data.frame(text = c("junkies ruin everything", "naloxone saves lives"),
                        label = c("Stigmatizing", "Counter-stigma")),
  context = "Tweets about opioids, 2022-2024", evidence = TRUE)

llm_task(c("Pain", "Anxiety", "Sleep"), type = "multi")                    # any number apply
llm_task(type = "ordinal", levels = c("0" = "none", "1" = "mild", "2" = "moderate", "3" = "severe"))
llm_task(type = "extract", fields = list(
  medications = list(type = "array", description = "Medication names"),
  smoking = list(type = "enum", values = c("current", "former", "never", "not stated"))))

write_codebook(stigma, "codebook.xlsx")   # edit in Excel...
stigma <- read_codebook("codebook.xlsx")  # ...and read it back
```

By default the model writes its reasoning before its answer (`reasoning = "before"`), and can answer "Unclear", which is kept separate from failures. Failures are never filled with a default category.

## Ensembles and consensus

```r
res <- llm_categorize(tweets, stigma, text = "tweet", id = "id",
  models = list(llm_model("gemma-3-12b-it"), llm_model("qwen3-14b"), llm_model("llama-3.1-8b-instruct")),
  n_runs = 3,                 # each run gets its own seed; temperature defaults to 0.7 when repeating
  aggregate = "confidence")   # majority | weighted | confidence | logprob | mean_prob | unanimous | threshold
res$consensus   # label, vote_share, weighted_share, runner_up, tie, n_valid, n_failed, n_unclear, needs_review ...
res$runs        # every model x run answer, with reasoning, confidence, latency, tokens
llm_agreement(res)            # between models; llm_agreement(res, "run") for every run
```

## Validation

```r
v <- validate_lookup("production_countries",
                     mapping = list(Hollywood = c("US", "USA"), European = c("FR", "GB", "DE", "IT", "ES")),
                     delimiter = "|#|")       # unmapped values are left unvalidated (no crash)
rule <- validate_rule(function(row, result) !(result$label == "Not stigmatizing" && grepl("junkie", row$tweet)))
llm_categorize(..., validators = list(v, rule),
               on_mismatch = "retry_with_hint",   # flag | retry | retry_with_hint | override
               validate_level = "consensus")      # or "run": invalid runs are dropped from the vote
```

The results include `validation_ok`, `validation_message`, `label_initial` and `label_source` (`llm`, `llm_retry` or `validator`).

## Evaluation against human labels

```r
ev <- llm_evaluate(res, gold = coded_subset, id = "id", label = "human_label", by = c("consensus", "model"))
ev$summary; ev$per_class; ev$confusion; ev$by_agreement
w <- model_weights(ev)   # log-odds weights; use with llm_model(weight = ...) and aggregate = "weighted"
```

## Theme discovery (when you don't know the categories)

```r
cb <- llm_discover_themes(feedback, text = "comment", id = "id",
  research_question = "What do clinical students value or want changed in the training?",
  context = "Open-ended feedback after an interprofessional simulation",
  n_passes = 3, max_themes = 10, valence = TRUE)
cb$themes        # definition, include/exclude, supporting responses, stability across passes
cb$saturation    # were later chunks still producing new themes?
ta <- llm_thematic_analysis(feedback, text = c("liked", "improve"), id = "id",
                            models = list(llm_model("gemma-3-12b-it"), llm_model("qwen3-14b")),
                            n_runs = 5, review = "file", refine = "suggest")
```

How discovery works:
1. **Read in shuffled chunks.** Responses are shuffled into chunks that fit the context window, and each chunk is read independently, `n_passes` times.
2. **Propose themes with evidence.** For each theme the model gives a definition and the ids of responses that express it. Themes whose ids don't exist are dropped.
3. **Merge.** Near-duplicates are combined by the LLM, by embedding clustering, or both.
4. **Review.** You review the codebook. With `review = "file"`, it is written to `.xlsx` and the run stops so you can edit it.
5. **Code every response.** The codebook is applied as a multi-label task with repeated runs. `prop_<theme>` is the share of runs that applied each theme, which replaces your averaged 0/1 tags.
6. **Suggest more.** Optionally, responses no theme fits are mined for more themes (`refine = "suggest"`).

## Outputs and reproducibility

Everything goes to `output_dir`:
- `cache/*.jsonl` holds every response, written as it arrives.
- `<run>_data.csv`, `_consensus.csv` and `_runs.csv` hold the results.
- `_manifest.json` records the models (keys redacted), prompts, schema, settings, hardware, timing, tokens and GPU use.
- `_result.rds` is the full result object.

Re-running with the same inputs reuses the cache. Changing the prompt, codebook, model or temperature produces fresh calls automatically.

## Switch reference

| Setting | Choices |
|---|---|
| `concurrency` | `"auto"`, `"tune"`, number |
| `schedule` | `"auto"`, `"sequential"`, `"concurrent"` |
| `manage_models` | `"auto"`, `"yes"`, `"no"` |
| `structured` (model) | `"auto"`, `"json_schema"`, `"json_object"`, `"tool"`, `"prompt"` |
| `allow_remote` (model) | `FALSE`, `"lan"`, `TRUE` |
| `type` (task) | `"single"`, `"multi"`, `"ordinal"`, `"extract"` |
| `reasoning` (task) | `"before"`, `"after"`, `"none"` |
| `examples_as` (task) | `"system"`, `"messages"` |
| `aggregate` | `"majority"`, `"weighted"`, `"confidence"`, `"logprob"`, `"mean_prob"`, `"unanimous"`, `"threshold"` |
| `tie_break` | `"confidence"`, `"unclear"`, `"first"`, `"random"` |
| `unclear_votes` | `"count"`, `"ignore"` |
| `ordinal_method` / `array_method` | `"median"`, `"mean"`, `"majority"` / `"majority"`, `"union"`, `"intersection"` |
| `on_mismatch` | `"flag"`, `"retry"`, `"retry_with_hint"`, `"override"` |
| `validate_level` | `"consensus"`, `"run"` |
| `long_text` / `chunk_aggregate` | `"chunk"`, `"truncate"`, `"error"`, `"none"` / `"auto"`, `"majority"` |
| `empty_text` | `"skip"`, `"send"` |
| `items_per_request` | 1 (default) or larger batches, with ids verified |
| `ocr` (documents) | `"auto"`, `"off"`, `"tesseract"`, `"vision"`; plus `attach_images` |
| `reader` (documents) | `"builtin"`, `"readtext"` |
| `merge` (themes) | `"llm"`, `"embedding"`, `"both"` |
| `review` (thematic) | `"none"`, `"interactive"`, `"file"` |
| `keep_raw` | `"errors"`, `"all"`, `"none"` |

## Mapping from the old functions

| Old | New |
|---|---|
| `variables`, `categories` | `text =`, `task =` (or `llm_task(categories)`) |
| `api_url`, `api_key`, `api_type`, `model` | `llm_model(model, provider, base_url, api_key)` |
| `discrete = FALSE` | `llm_task(type = "multi")` (judges each category yes/no with evidence) |
| `category_descriptions`, `variable_descriptions` | `llm_task(descriptions =, variable_descriptions =)` |
| `output_fields` | `llm_task(type = "extract", fields =)` |
| `batch_size` | `concurrency` (parallel single-item requests); `items_per_request` if you really want batches |
| `save_interval`, `resume` | automatic per-response cache, `resume = TRUE` |
| `fill_missing`, `default_category` | removed on purpose: failures stay `NA` with a status and never vote |
| `models`, `n_runs`, `aggregation` | `models = list(...)`, `n_runs`, `aggregate` |
| `validation_mapping`, `validation_lookup_var`, `validation_delimiter` | `validators = validate_lookup(column, mapping, delimiter)` |
| `llm_thematic_analysis(theme_sims_n, iter_sims_n)` | `llm_thematic_analysis(discover_args = list(n_passes = ...), n_runs = ...)` |

## Testing without a GPU

`inst/mock/mock_server.py` is a fake LM Studio server: parallel slots, model metadata, vision, logprobs, embeddings, rate limits and truncation. The test suite runs against it. You can also point the package at it to try things out: `python3 mock_server.py 18300`, then `llm_model("mock-a", base_url = "http://127.0.0.1:18300")`.
