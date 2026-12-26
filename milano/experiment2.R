human_labels <- coding |>
  inner_join(fragments, by = "Fragment") |>
  filter(Code %in% c("Promise", "Risk", "Requirements"),
         !is.na(Label)) |>
  group_by(id, Code) |>
  summarise(
    Label_human = paste(unique(Label), collapse = "; "),
    .groups = "drop"
  )

glimpse(human_labels)

label_input <- human_labels |>
  select(id, Code) |>
  left_join(fragments, by = "id")

label_input

label_schema <- type_object(
  Label = type_string()
)

label_fragment <- function(id, Code, Fragment) {
  
  session <- chat$clone()
  session$set_turns(list())
  
  result <- session$chat_structured(
    paste(
      "Assign a short interpretative label to the fragment.",
      "Code:", Code,
      "Fragment:", Fragment,
      "The label must specify the meaning expressed within the given code.",
      "Generate a concise interpretative label that captures the specific meaning of the fragment within the given code.",
      "Use a noun phrase or a verb phrase, as appropriate.",
      "Do not repeat the code name unless necessary.",
      sep = "\n"
    ),
    type = label_schema
  )
  
  tibble(id, Code, Label_ai = result$Label)
}

chat <- chat_openrouter(
  model = "openai/gpt-4.1-mini",
  system_prompt = "You are assisting with qualitative analysis of textual data."
)

ai_labels <- purrr::pmap_dfr(
  label_input[3:15, ],
  label_fragment,
  .progress = TRUE
)

ai_labels

label_comparison <- ai_labels |>
  left_join(human_labels, by = c("id", "Code")) |>
  left_join(fragments, by = "id") |>
  select(id, Fragment, Code, Label_human, Label_ai)

label_comparison |> View()

