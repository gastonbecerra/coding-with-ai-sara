# Comparación de modelos para el taller SARA
#
# Las claves se leen de .env. Este archivo contiene todo lo demás.
# Se realizan llamadas reales: GPT-4.1 mini y Nemotron sin :free son pagos.
#
# install.packages(c("dplyr", "purrr", "tibble", "googlesheets4", "httr2", "jsonlite"))

library(dplyr)
library(purrr)
library(tibble)
library(googlesheets4)
library(httr2)
library(jsonlite)

readRenviron(".env")

# ---- Modelos ----
# Cambiar TRUE por FALSE para excluir una fila.
modelos <- tibble::tribble(
  ~activo, ~proveedor,   ~modelo,
  TRUE,    "openrouter", "openai/gpt-4.1-mini",
  TRUE,    "openrouter", "openrouter/free",
  TRUE,    "freeai",     "auto/chat:free",
  TRUE,    "openrouter", "nvidia/nemotron-3.5-lightning",
  TRUE,    "openrouter", "nvidia/nemotron-3.5-lightning:free",
  TRUE,    "freeai",     "cheaperinference/nemotron-3.5-lightning-free"
)

repeticiones <- 1L
espera_segundos <- 1

# ---- Materiales del taller ----
# pr1.txt: documento del corpus SARA.
documento_url <- "https://drive.google.com/uc?export=download&id=1B__6PUPF50dkMKWo7uHa-8V35-vK4iTo"
codebook_url <- "https://docs.google.com/document/d/1rYvWtwihmcZ4B4I96pQbOqYNeYoE-HR0/export?format=txt"
sheet_url <- "https://docs.google.com/spreadsheets/d/1WM1uwYrDUvOtUHUTvBc1NOHxVWfqe7FZD5Gox07bUWw/edit"

documento <- paste(readLines(documento_url, encoding = "UTF-8", warn = FALSE),
                   collapse = "\n")
codebook <- paste(readLines(codebook_url, encoding = "UTF-8", warn = FALSE),
                  collapse = "\n")

# SARA todavía está vacía: usamos las anotaciones existentes en Sample.
googlesheets4::gs4_deauth()
humano <- googlesheets4::read_sheet(sheet_url, sheet = "Sample") |>
  dplyr::filter(
    Document == "pr1.txt", Coder == "Gaston", Codebook == "v3",
    !is.na(Fragment), Code %in% c("Promise", "Risk", "Requirements")
  )

fragmentos <- humano |> dplyr::distinct(Fragment)
pares <- humano |> dplyr::distinct(Fragment, Code)
humano

# ---- Formatos de respuesta: los mismos tres experimentos del tutorial ----
tipos <- list(
  seleccion = list(
    type = "object",
    properties = list(fragments = list(type = "array", items = list(type = "string"))),
    required = list("fragments"), additionalProperties = FALSE
  ),
  codigos = list(
    type = "object",
    properties = list(Promise = list(type = "boolean"),
                      Risk = list(type = "boolean"),
                      Requirements = list(type = "boolean")),
    required = list("Promise", "Risk", "Requirements"), additionalProperties = FALSE
  ),
  etiqueta = list(
    type = "object", properties = list(Label = list(type = "string")),
    required = list("Label"), additionalProperties = FALSE
  )
)

instruccion <- paste(
  "You assist with qualitative coding of UK government press releases.",
  "Apply this codebook:", codebook, sep = "\n\n"
)

endpoints <- c(
  openrouter = "https://openrouter.ai/api/v1/chat/completions",
  freeai = "https://www.freeai.com/api/v1/chat/completions"
)
claves <- c(
  openrouter = Sys.getenv("OPENROUTER_API_KEY"),
  freeai = Sys.getenv("FREEAI_API_KEY")
)

probar <- function(proveedor, modelo, repeticion, prueba, prompt,
                   fragmento = NA_character_, codigo = NA_character_) {
  message(proveedor, " | ", modelo, " | ", prueba, " | ", repeticion)
  inicio <- Sys.time()

  tryCatch({
    cuerpo <- list(
      model = modelo,
      messages = list(
        list(role = "system", content = instruccion),
        list(role = "user", content = prompt)
      ),
      response_format = list(
        type = "json_schema",
        json_schema = list(name = prueba, strict = TRUE, schema = tipos[[prueba]])
      )
    )
    datos <- httr2::request(endpoints[[proveedor]]) |>
      httr2::req_auth_bearer_token(claves[[proveedor]]) |>
      httr2::req_body_json(cuerpo, auto_unbox = TRUE) |>
      httr2::req_timeout(120) |>
      httr2::req_perform() |>
      httr2::resp_body_json(simplifyVector = FALSE)

    respuesta <- jsonlite::fromJSON(datos$choices[[1]]$message$content,
                                    simplifyVector = FALSE)
    valido <- switch(
      prueba,
      seleccion = identical(names(respuesta), "fragments") &&
        is.list(respuesta$fragments) &&
        all(vapply(respuesta$fragments, is.character, logical(1))),
      codigos = setequal(names(respuesta), c("Promise", "Risk", "Requirements")) &&
        all(vapply(respuesta, is.logical, logical(1))),
      etiqueta = identical(names(respuesta), "Label") && is.character(respuesta$Label)
    )
    modelo_reportado <- datos$model
    if (is.null(modelo_reportado)) modelo_reportado <- NA_character_

    tibble::tibble(
      proveedor, modelo_solicitado = modelo, modelo_reportado, repeticion,
      prueba, Fragment = fragmento, Code = codigo,
      segundos = round(as.numeric(difftime(Sys.time(), inicio, units = "secs")), 2),
      formato_valido = valido, respuesta = list(respuesta), error = NA_character_
    )
  }, error = function(e) {
    detalle <- conditionMessage(e)
    for (clave in Sys.getenv(c("OPENROUTER_API_KEY", "FREEAI_API_KEY"))) {
      if (nzchar(clave)) detalle <- gsub(clave, "[REDACTED]", detalle, fixed = TRUE)
    }
    tibble::tibble(
      proveedor, modelo_solicitado = modelo, modelo_reportado = NA_character_,
      repeticion, prueba, Fragment = fragmento, Code = codigo,
      segundos = round(as.numeric(difftime(Sys.time(), inicio, units = "secs")), 2),
      formato_valido = FALSE, respuesta = list(NULL), error = detalle
    )
  })
}

# ---- Ejecutar ----
# Por modelo: 1 selección + 1 solicitud por fragmento + 1 por par fragmento/código.
resultados <- list()
archivo_resultados <- paste0("llm_resultados_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".rds")

for (i in which(modelos$activo)) {
  proveedor <- modelos$proveedor[i]
  modelo <- modelos$modelo[i]

  for (repeticion in seq_len(repeticiones)) {
    prompt <- paste(
      "Select five relevant complete sentences from this document.",
      "Copy them verbatim. Do not assign codes or labels.",
      documento, sep = "\n\n"
    )
    resultados[[length(resultados) + 1L]] <- probar(
      proveedor, modelo, repeticion, "seleccion", prompt
    )
    saveRDS(dplyr::bind_rows(resultados), archivo_resultados)
    Sys.sleep(espera_segundos)

    for (fragmento in fragmentos$Fragment) {
      prompt <- paste(
        "Apply all relevant codebook categories to this sentence.",
        "Use false for every category if none applies.",
        fragmento, sep = "\n\n"
      )
      resultados[[length(resultados) + 1L]] <- probar(
        proveedor, modelo, repeticion, "codigos", prompt, fragmento
      )
      saveRDS(dplyr::bind_rows(resultados), archivo_resultados)
      Sys.sleep(espera_segundos)
    }

    for (j in seq_len(nrow(pares))) {
      prompt <- paste(
        "Write one concise interpretative label for this sentence and code.",
        "Capture the specific meaning within the code, grounded in the text.",
        paste("Code:", pares$Code[j]),
        paste("Sentence:", pares$Fragment[j]), sep = "\n"
      )
      resultados[[length(resultados) + 1L]] <- probar(
        proveedor, modelo, repeticion, "etiqueta", prompt,
        pares$Fragment[j], pares$Code[j]
      )
      saveRDS(dplyr::bind_rows(resultados), archivo_resultados)
      Sys.sleep(espera_segundos)
    }
  }
}

resultados <- dplyr::bind_rows(resultados)
resumen <- resultados |>
  dplyr::group_by(proveedor, modelo_solicitado) |>
  dplyr::summarise(
    solicitudes = dplyr::n(),
    respuestas = sum(is.na(error)),
    formato_correcto = sum(formato_valido),
    mediana_segundos = median(segundos[is.na(error)]),
    .groups = "drop"
  )
print(resumen, n = Inf, width = Inf)

# ---- Comparaciones con las anotaciones humanas ----
seleccion <- resultados |>
  dplyr::filter(prueba == "seleccion", is.na(error), formato_valido) |>
  dplyr::mutate(
    Fragmentos_AI = purrr::map(respuesta, ~ unique(unlist(.x$fragments))),
    Compartidos = purrr::map(Fragmentos_AI, ~ intersect(.x, fragmentos$Fragment)),
    Coincidencias_documento = purrr::map_int(Fragmentos_AI, function(x) {
      sum(vapply(x, function(y) grepl(y, documento, fixed = TRUE), logical(1)))
    }),
    Acuerdo = purrr::map_dbl(Fragmentos_AI, function(x) {
      length(intersect(x, fragmentos$Fragment)) /
        length(union(x, fragmentos$Fragment)) * 100
    })
  )

codigos_humanos <- humano |>
  dplyr::distinct(Fragment, Code) |>
  dplyr::group_by(Fragment) |>
  dplyr::summarise(Codes_Human = list(sort(unique(Code))), .groups = "drop")

codigos <- resultados |>
  dplyr::filter(prueba == "codigos", is.na(error), formato_valido) |>
  dplyr::mutate(
    Codes_AI = purrr::map(respuesta, function(x) {
      names(x)[vapply(x, isTRUE, logical(1))]
    })
  ) |>
  dplyr::left_join(codigos_humanos, by = "Fragment") |>
  dplyr::mutate(Acuerdo = purrr::map2_lgl(Codes_Human, Codes_AI, setequal))

etiquetas <- resultados |>
  dplyr::filter(prueba == "etiqueta", is.na(error), formato_valido) |>
  dplyr::mutate(Label_AI = purrr::map_chr(respuesta, "Label")) |>
  dplyr::left_join(
    humano |> dplyr::select(Fragment, Code, Label),
    by = c("Fragment", "Code")
  )

seleccion
codigos
etiquetas
# View(resultados); View(seleccion); View(codigos); View(etiquetas)
