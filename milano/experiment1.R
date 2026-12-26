library(tidyverse)
library(ellmer)
library(googlesheets4)
library(usethis)
library(purrr)

# lets read our data

gs4_deauth()
url <- "https://docs.google.com/spreadsheets/d/1af64vMl0nxqYCWocmtkgm7q8UKxgpegLQky5EK1F00M/edit"
coding <- read_sheet(
  ss = url,
  sheet = "Manual codification",
  col_types = "cccc"
)

# create a fragment list, and a human_coding ground truth

fragments <- coding |>
  filter(!is.na(Fragment), !is.na(Code)) |>
  distinct(Fragment) |>
  mutate(id = row_number(), .before = 1)

human_coding <- coding |>
  inner_join(fragments, by = "Fragment") |>
  filter(Code %in% c("Promise", "Risk", "Requirements")) |>
  distinct(id, Code) |>
  mutate(value = 1L) |>
  pivot_wider(
    names_from = Code,
    values_from = value,
    values_fill = 0L
  ) |>
  complete(id = fragments$id, fill = list(Promise = 0L, Risk = 0L, Requirements = 0L)) |>
  select(id, Promise, Risk, Requirements)

# setup LLM

chat <- chat_openrouter( model = "nvidia/nemotron-3.5-lightning:free" )
chat <- chat_openrouter( model = "openrouter/free" )
chat <- chat_openrouter( model = "openai/gpt-4.1-mini" )

# setup codebook, prompt y estructura de respuesta

codebook <- readr::read_file("GOVUK_Codebook_Compact_v3.md")

prompt <- paste(
  "You are coding fragments from UK government press releases about AI.",
  "Apply the following codebook consistently:",
  codebook,
  "Code the provided fragment using all applicable categories.",
  "Do not introduce new codes or labels.",
  sep = "\n\n"
)

coding_schema <- type_object(
  Promise = type_boolean(),
  Risk = type_boolean(),
  Requirements = type_boolean()
)

# function to code

code_fragment <- function(id, fragment) {
  session <- chat$clone()$set_turns(list())
  result <- session$chat_structured(
    fragment,
    type = coding_schema
  )
  tibble(
    id = id,
    Promise = as.integer(result$Promise),
    Risk = as.integer(result$Risk),
    Requirements = as.integer(result$Requirements)
  )
}

# lets code!

ai_test <- purrr::map2_dfr(
  fragments$id[4:15],
  fragments$Fragment[4:15],
  code_fragment,
  .progress = TRUE
)

ai_test

# lets evaluate!

ai_test |>
  inner_join(human_coding, by = "id") |>
  nrow()

ai_test |>
  left_join(human_coding, by = "id", suffix = c("_ai", "_human")) |>
  left_join(fragments, by = "id") |>
  select(id, Fragment, everything())

ai_test |>
  inner_join(human_coding, by = "id", suffix = c("_ai", "_human")) |>
  summarise(
    Promise = mean(Promise_ai == Promise_human) * 100,
    Risk = mean(Risk_ai == Risk_human) * 100,
    Requirements = mean(Requirements_ai == Requirements_human) * 100
  )

ai_test |>
  inner_join(human_coding, by = "id", suffix = c("_ai", "_human")) |>
  filter(
    Promise_ai != Promise_human |
      Risk_ai != Risk_human |
      Requirements_ai != Requirements_human
  ) |>
  left_join(fragments, by = "id") |>
  select(id, Fragment, everything())

