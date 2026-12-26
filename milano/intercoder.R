library(tidyverse)
library(googlesheets4)

# Read Google Sheet
gs4_deauth()

url <- "https://docs.google.com/spreadsheets/d/1af64vMl0nxqYCWocmtkgm7q8UKxgpegLQky5EK1F00M/edit"

coding <- read_sheet(
  ss = url,
  sheet = "Gaston"
) |>
  filter(!is.na(Fragment), !is.na(Code))

coding |>
  count(Coder, Codebook)

# Comparison settings
# we'll Keep only documents coded by both
coder_1 <- "Gaston"
coder_2 <- "openai/gpt-4.1-mini"
codebook_version <- "v3"

data <- coding |>
  filter(
    Coder %in% c(coder_1, coder_2),
    Codebook == codebook_version
  )

shared_documents <- data |>
  distinct(Document, Coder) |>
  count(Document) |>
  filter(n == 2) |>
  pull(Document)

data <- data |>
  filter(Document %in% shared_documents)

data |> count(Document, Coder)

# Fragment selection
selection <- data |>
  distinct(Document, Fragment, Coder) |>
  mutate(selected = TRUE) |>
  pivot_wider(
    names_from = Coder,
    values_from = selected,
    values_fill = FALSE
  ) |>
  mutate(
    Agreement = case_when(
      .data[[coder_1]] & .data[[coder_2]] ~ "Both",
      .data[[coder_1]] ~ "Coder 1 only",
      TRUE ~ "Coder 2 only"
    )
  )

selection |>
  count(Agreement)

# View(selection)

selection |>
  summarise(
    Selection_agreement = mean(Agreement == "Both") * 100
  )


# Code assignment
codes <- data |>
  semi_join(
    selection |> filter(Agreement == "Both"),
    by = c("Document", "Fragment")
  ) |>
  distinct(Document, Fragment, Coder, Code) |>
  mutate(value = 1L) |>
  pivot_wider(
    names_from = Code,
    values_from = value,
    values_fill = 0L
  ) |>
  complete(
    nesting(Document, Fragment),
    Coder = c(coder_1, coder_2),
    fill = list(Promise = 0L, Risk = 0L, Requirements = 0L)
  )

agreement <- codes |>
  pivot_longer(
    cols = any_of(c("Promise", "Risk", "Requirements")),
    names_to = "Code",
    values_to = "Value"
  ) |>
  pivot_wider(
    names_from = Coder,
    values_from = Value
  ) |>
  group_by(Code) |>
  summarise(
    Agreement = mean(
      .data[[coder_1]] == .data[[coder_2]]
    ) * 100,
    .groups = "drop"
  )

agreement




# Interpretative labeling
labels <- data |>
  group_by(Document, Fragment, Code, Coder) |>
  summarise(
    Label = paste(unique(na.omit(Label)), collapse = "; "),
    .groups = "drop"
  ) |>
  pivot_wider(
    names_from = Coder,
    values_from = Label
  ) |>
  filter(
    !is.na(.data[[coder_1]]),
    !is.na(.data[[coder_2]])
  )

labels

# View(labels)