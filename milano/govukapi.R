install.packages(c("tidyverse", "httr2", "rvest", "httpuv"))

library(tidyverse)
library(httr2)
library(rvest)

api <- "https://www.gov.uk/api/search.json"

request_govuk <- request(api) |>
  req_url_query(
    q = "artificial intelligence",
    filter_content_store_document_type = "press_release",
    filter_public_timestamp = "from:2024-01-01,to:2026-09-30",
    count = 20,
    fields = "title,description,link,public_timestamp"
  )

request_govuk |>
  req_dry_run()

response <- request_govuk |>
  req_perform()
resp_status(response)

data <- response |>
  resp_body_json(simplifyVector = TRUE)

names(data)
data$total
head(data$results)

documents <- data$results |>
  as_tibble()

documents <- documents |>
  mutate(
    url = paste0("https://www.gov.uk", link),
    date = as.Date(substr(public_timestamp, 1, 10))
  )

documents <- documents |>
  select(title, description, date, url)

documents

example_url <- documents$url[1]

example_url

page <- read_html(example_url)

page |>
  html_element("h1") |>
  html_text2()

page |>
  html_elements("main .govspeak") |>
  html_text2()

text <- page |>
  html_elements("main .govspeak") |>
  html_text2() |>
  paste(collapse = "\n\n")

text

scrape_govuk_text <- function(url) {
  
  page <- read_html(url)
  
  page |>
    html_elements("main .govspeak") |>
    html_text2() |>
    paste(collapse = "\n\n")
}

scrape_govuk_text(documents$url[1])

corpus <- documents |>
  slice_head(n = 10)

corpus <- corpus |>
  mutate(
    text = map_chr(
      url,
      function(x) {
        Sys.sleep(0.2)
        print('.')
        scrape_govuk_text(x)
      }
    )
  )

corpus |>
  select(title, date, text)

corpus <- corpus |>
  mutate(
    text = str_squish(text)
  )

corpus <- corpus |>
  mutate(
    words = str_count(text, "\\S+")
  )

corpus |>
  select(title, date, words) |>
  arrange(desc(words))
