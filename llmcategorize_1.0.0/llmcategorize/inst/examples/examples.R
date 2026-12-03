# Worked examples for llmcategorize ------------------------------------------
library(llmcategorize)

# 0. What am I running on? -----------------------------------------------------
detect_hardware()
detect_server("http://localhost:1234")$models          # what LM Studio has / has loaded

# 1. Your movie workflow, rebuilt -------------------------------------------------
category_nums <- c("1" = "Hollywood (United States)", "2" = "Bollywood and Indian Cinema (India)",
                   "3" = "Chinese Cinema (e.g., China, Hong Kong, Taiwan)",
                   "4" = "European Cinema (Western and Central Europe e.g., France, UK, Germany, Italy, Spain, etc.)",
                   "5" = "Japanese Cinema (Japan)", "6" = "Korean Cinema (South Korea)",
                   "7" = "African Cinema (Nollywood and Beyond)", "8" = "Latin American Cinema (e.g., Mexico, Brazil, Argentina, etc.)",
                   "9" = "Southeast Asian Cinema (e.g., Philippines, Thailand, Indonesia, etc.)",
                   "10" = "Middle Eastern Cinema (e.g., Turkey, Iran, Israel, etc.)",
                   "11" = "Soviet and Russian Cinema (Former USSR & Eastern Bloc)")
movie_task <- llm_task(category_nums,
  variable_descriptions = list(primaryTitle = "Promotional title", original_title = "Title in the original language",
                               overview = "Plot summary", origin_country = "Primary country of origin (ISO codes)",
                               original_language = "Original language (ISO code)",
                               production_countries = "Production countries (ISO codes, |#|-separated)",
                               production_companies = "Producing studios", spoken_languages = "Languages spoken"),
  context = "Film metadata from IMDb/TMDB. Production countries and language are the strongest evidence.")
# Fewer, relevant columns beat 27 columns of mixed noise (votes, popularity, revenue...).
movie_cols <- c("primaryTitle", "original_title", "overview", "origin_country", "original_language",
                "production_countries", "production_companies", "spoken_languages")
country_check <- validate_lookup("production_countries", delimiter = "|#|", mapping = list(
  "Hollywood (United States)" = c("US"),
  "Japanese Cinema (Japan)" = "JP", "Korean Cinema (South Korea)" = "KR",
  "Bollywood and Indian Cinema (India)" = "IN"))
# res <- llm_categorize(movies, movie_task, text = movie_cols, id = "id.x",
#   models = list(llm_model("gemma-3-12b-it"), llm_model("qwen3-14b"), llm_model("llama-3.1-8b-instruct")),
#   validators = country_check, on_mismatch = "retry_with_hint",
#   concurrency = "tune", output_dir = "output")
# res$data$llm_code   # the numeric codes are kept

# 2. Clinical notes in a folder (stays on this computer) -------------------------
# notes <- read_documents("clinical_notes/", ocr = "tesseract")      # scanned faxes -> local OCR
# sdoh <- llm_task(type = "multi", evidence = TRUE,
#   c("Housing instability" = "Homelessness, eviction, unsafe or unstable housing",
#     "Food insecurity" = "Not enough food, skipping meals for cost",
#     "Transportation barrier" = "Missed care because of transport",
#     "Financial strain" = "Cannot afford medications, bills, care"),
#   context = "Outpatient primary-care notes. Mark a category only if the note documents it for the patient.")
# res <- llm_categorize(notes, sdoh, models = llm_model("qwen3-14b"), n_runs = 3, long_text = "chunk")
# extraction instead of categories:
# meds <- llm_task(type = "extract", fields = list(
#   medications = list(type = "array", description = "Medication names as written"),
#   smoking_status = list(type = "enum", values = c("current", "former", "never", "not documented"))))

# 3. Stigma in tweets, checked against a hand-coded subset ---------------------------
# stigma <- llm_task(c("Stigmatizing", "Not stigmatizing", "Counter-stigma"),
#   descriptions = list(Stigmatizing = "Portrays people who use drugs as dangerous, weak, morally failing or to blame",
#                       `Counter-stigma` = "Challenges stigma, humanizes, or promotes harm reduction"),
#   examples = read.csv("stigma_examples.csv"),     # text,label,reasoning
#   evidence = TRUE)
# res <- llm_categorize(tweets, stigma, text = "tweet", id = "tweet_id",
#   models = list(llm_model("gemma-3-12b-it"), llm_model("qwen3-14b"), llm_model("mistral-small-3.2")),
#   n_runs = 3, aggregate = "confidence")
# ev <- llm_evaluate(res, gold = hand_coded, id = "tweet_id", label = "human_label", by = c("consensus", "model"))
# ev$by_agreement          # how much more accurate are unanimous items?
# llm_agreement(res)       # Krippendorff's alpha between models; self-consistency within each model
# severity: llm_task(type = "ordinal", levels = c("0" = "none", "1" = "implicit", "2" = "explicit", "3" = "dehumanizing"))

# 4. Open-ended feedback: discover themes, review, code ------------------------------
# ta <- llm_thematic_analysis(qual_info, text = c("PCSSU_learn_apply_labs", "PCSSU_feedback_labs"), id = "uniqname",
#   models = list(llm_model("gemma-3-12b-it"), llm_model("qwen3-14b")),
#   discover_args = list(research_question = "What did clinical students learn, and what would improve the interprofessional training?",
#                        context = "Post-survey after an interprofessional simulation for medical, nursing and PA students",
#                        n_passes = 5, valence = TRUE, max_themes = 10),
#   n_runs = 5, review = "file", output_dir = "qualitative/2026")
# ...edit qualitative/2026/<column>/<column>_codebook.xlsx, then:
# ta <- llm_thematic_analysis(qual_info, text = "PCSSU_feedback_labs", id = "uniqname", codebook = "<path to edited codebook>",
#   models = list(llm_model("gemma-3-12b-it"), llm_model("qwen3-14b")), n_runs = 5, refine = "suggest")
# ta$prevalence; ta$result$data  # prop_<theme> = share of runs that applied each theme
