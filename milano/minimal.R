library(tidyverse)
library(httr2)
library(rvest)

response <- request("https://www.gov.uk/api/search.json") |>
  req_url_query(
    q = "artificial intelligence",
    filter_content_store_document_type = "press_release",
    filter_public_timestamp = "from:2024-01-01,to:2026-09-30",
    count = 100,
    fields = "title,description,link,public_timestamp"
  ) |>
  req_perform() |>
  resp_body_json(simplifyVector = TRUE)

documents <- response$results |>
  as_tibble() |>
  mutate(
    url = paste0("https://www.gov.uk", link),
    date = as.Date(substr(public_timestamp, 1, 10))
  )

glimpse(documents)

scrape_govuk_text <- function(url) {
  read_html(url) |>
    html_elements("main .govspeak") |>
    html_text2() |>
    paste(collapse = "\n\n")
}

corpus <- documents |>
  slice_head(n = 10) |>
  mutate(
    text = map_chr(
      url,
      function(x) {
        Sys.sleep(0.2)
        print(x)
        scrape_govuk_text(x)
      }
    )
  )

corpus[1,'text']
