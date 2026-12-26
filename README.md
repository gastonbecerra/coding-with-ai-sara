# Coding with AI — SARA Winter School

Workshop materials for two hands-on sessions on building a text corpus and using large language models for qualitative coding in R.

## Presentation

[Open the SARA Winter School presentation](https://docs.google.com/presentation/d/1gNLoBU06A3cNN8LfM2KlWS8ALWBvRJUUT8_DCZZ77Y0/edit?usp=sharing)

## Tutorials

1. **Working with APIs and Web Scraping in R** — [R Markdown](SARA_API_Web_Scraping.Rmd) · [HTML](SARA_API_Web_Scraping.html)
2. **Using LLMs for Qualitative Coding in R** — [R Markdown](SARA_LLM_Qualitative_Coding.Rmd) · [HTML](SARA_LLM_Qualitative_Coding.html)

Download the HTML files and open them in a browser, or render the R Markdown files locally. The tutorials can also be followed using RStudio in [Posit Cloud](https://posit.cloud/).

## Workshop materials

- [Corpus: 20 GOV.UK press releases](https://drive.google.com/drive/u/0/folders/1nBwk1fHib9pWPVSTClYk1f1ZVsYgXJSD)
- [Codebook](https://docs.google.com/document/d/1rYvWtwihmcZ4B4I96pQbOqYNeYoE-HR0/edit?rtpof=true#heading=h.nw3ntioxtzdb)
- [Coding database](https://docs.google.com/spreadsheets/d/1WM1uwYrDUvOtUHUTvBc1NOHxVWfqe7FZD5Gox07bUWw/edit) — use the `SARA` tab.

## API keys for model tests

The optional [`llm_pruebas.R`](llm_pruebas.R) script reads API keys from a local `.env` file. Copy [`.env.example`](.env.example) to `.env` and add your own keys locally. The script includes paid models; review the active models before running it.

Never commit or share `.env`. It is excluded by `.gitignore`. The tutorial itself asks for the workshop key interactively and does not require this file.

The `milano/` directory contains the earlier workshop materials used as a reference.
