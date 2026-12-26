library(googlesheets4)
library(tidyverse)
library(ellmer)

document_name <- "pressrelease_50_Government_launches__1.5_million_AI_programme_for_.txt"
document <- readr::read_file(document_name)
codebook <- readr::read_file("GOVUK_Codebook_Compact_v3.md")


prompt <- paste(
  "You are conducting qualitative coding of UK government press releases about AI.",
  "Apply the following codebook:",
  codebook,
  "",
  "Read the entire document and identify all relevant sentences.",
  "Extract each selected sentence verbatim, without paraphrasing.",
  "Assign all applicable codes: Promise, Risk, Requirements.",
  "For each assigned code, generate a concise interpretative label.",
  "Labels may be noun phrases or verb phrases.",
  "Return one row per sentence-code combination.",
  "Do not return irrelevant sentences.",
  sep = "\n"
)

chat <- chat_openrouter(
  model = "openai/gpt-4.1-mini",
  system_prompt = prompt
)

coding_schema <- type_array(
  type_object(
    Fragment = type_string(),
    Code = type_enum(c("Promise", "Risk", "Requirements")),
    Label = type_string()
  )
)

ai_coding <- chat$chat_structured(
  document,
  type = coding_schema
) |>
  as_tibble()

# View(ai_coding)

# just checking if the model returned a sentence that is not exact match in our document
ai_coding |>
  mutate(
    exact_match = str_detect(document, fixed(Fragment))
  ) |>
  filter(!exact_match)




gs4_deauth()
url <- "https://docs.google.com/spreadsheets/d/1af64vMl0nxqYCWocmtkgm7q8UKxgpegLQky5EK1F00M/edit"
coding <- read_sheet(
  ss = url,
  sheet = "Manual codification"
)
human_coding <- coding |>
  filter(Document == "pressrelease_50_Government_launches__1.5_million_AI_programme_for_.txt", !is.na(Fragment)) |>
  select(Fragment, Code, Label)



selection <- bind_rows(
  ai_coding |> distinct(Fragment) |> mutate(AI = TRUE),
  human_coding |> distinct(Fragment) |> mutate(Human = TRUE)
) |>
  group_by(Fragment) |>
  summarise(
    AI = any(AI %in% TRUE),
    Human = any(Human %in% TRUE),
    .groups = "drop"
  ) |>
  mutate(
    Agreement = case_when(
      AI & Human ~ "Both",
      AI ~ "AI only",
      TRUE ~ "Human only"
    )
  )

selection |> count(Agreement)
# View(selection)

codes <- ai_coding |>
  full_join(
    human_coding,
    by = c("Fragment", "Code"),
    suffix = c("_ai", "_human")
  ) |>
  semi_join(
    selection |> filter(Agreement == "Both"),
    by = "Fragment"
  ) |>
  mutate(
    Agreement = case_when(
      !is.na(Label_ai) & !is.na(Label_human) ~ "Both",
      !is.na(Label_human) ~ "Human only",
      TRUE ~ "AI only"
    )
  )

codes |> count(Agreement)
# View(codes)






gs4_auth()

# Prepare AI coding results
ai_to_save <- ai_coding |>
  mutate(
    Document = document_name,
    Coder = "openai/gpt-4.1-mini",
    Codebook = "v3"
  ) |>
  select(Document, Fragment, Code, Label, Coder, Codebook)

# Append results to Google Sheets
sheet_append(
  ss = url,
  sheet = "Manual codification",
  data = ai_to_save
)
