# ==============================================================================
# SCRIPT AUXILIAR (UNA SOLA VEZ): MAPEO Y MIGRACIÓN EXCEL_MULC -> API_BCRA_MULC
# ==============================================================================
# 1) Descarga /balance y /mercado para dos meses de control (2026-08 y 2026-09)
#    y cruza automáticamente los valores exactos (a 4 decimales) contra cada
#    JSON de tu base actual (detectando también posibles signos invertidos).
# 2) Genera "mapeo_bcra_mulc.csv" para que revises y valides las coincidencias.
# 3) Si ponés APLICAR_CAMBIOS <- TRUE, inyecta metadatos$parametros_api en cada
#    JSON y actualiza metodo_etl en catalogo.json.
# ==============================================================================

library(httr2)
library(dplyr)
library(purrr)
library(jsonlite)
library(stringr)

BASE_URL <- "https://api.bcra.gob.ar/indicadorescambiarios/v1"
PERIODOS_CONTROL <- c("202608", "202609")  # 202610 todavía viene en 0 en la API
CAT_PATH <- "catalogo.json"
SALIDA_CSV <- "mapeo_bcra_mulc.csv"
APLICAR_CAMBIOS <- FALSE   # Cambiar a TRUE recién después de revisar el CSV

# Aplanar árbol recursivo (clave "descripción" con tilde)
aplanar_nodos_bcra <- function(nodos) {
  if (is.null(nodos) || length(nodos) == 0) {
    return(tibble(codigo = integer(), descripcion = character(), monto = numeric()))
  }
  map_dfr(nodos, function(nodo) {
    fila <- tibble(
      codigo = as.integer(nodo$codigo),
      descripcion = as.character(nodo[["descripción"]]),
      monto = as.numeric(nodo$monto)
    )
    hijos <- if (!is.null(nodo$hijos) && length(nodo$hijos) > 0) {
      aplanar_nodos_bcra(nodo$hijos)
    } else {
      NULL
    }
    bind_rows(fila, hijos)
  })
}

descargar_control <- function(endpoint, periodo) {
  resp <- request(paste0(BASE_URL, "/", endpoint)) %>%
    req_url_query(periodo = periodo) %>%
    req_headers(`Accept-Encoding` = "gzip") %>%
    req_timeout(60) %>%
    req_perform()

  datos <- resp_body_json(resp, simplifyVector = FALSE)
  fecha_mes <- paste0(substr(periodo, 1, 4), "-", substr(periodo, 5, 6), "-01")
  df <- aplanar_nodos_bcra(datos$rubros) %>%
    transmute(endpoint = endpoint, fecha = fecha_mes, codigo, descripcion, monto)

  if (nrow(df) > 0 && all(is.na(df$monto) | df$monto == 0)) {
    warning("ATENCIÓN: ", endpoint, " periodo ", periodo, " vino todo en 0 (posiblemente no publicado).")
  }
  df
}

# 1. Descargar meses testigo de ambos endpoints
message("Descargando meses testigo de la API BCRA...")
api_bal <- map_dfr(PERIODOS_CONTROL, ~ { Sys.sleep(0.3); descargar_control("balance", .x) })
api_mer <- map_dfr(PERIODOS_CONTROL, ~ { Sys.sleep(0.3); descargar_control("mercado", .x) })

# También bajamos el catálogo maestro de conceptos como referencia
conceptos_raw <- request(paste0(BASE_URL, "/concepto")) %>%
  req_headers(`Accept-Encoding` = "gzip") %>%
  req_timeout(60) %>%
  req_perform() %>%
  resp_body_json(simplifyVector = FALSE)

# 2. Leer catalogo.json y buscar coincidencias para cada serie EXCEL_MULC
catalogo <- fromJSON(CAT_PATH)
cat_mulc <- catalogo %>% filter(metodo_etl == "EXCEL_MULC")

if (nrow(cat_mulc) == 0) {
  stop("No se encontraron series con metodo_etl == 'EXCEL_MULC' en ", CAT_PATH)
}

fechas_ctrl <- paste0(substr(PERIODOS_CONTROL, 1, 4), "-", substr(PERIODOS_CONTROL, 5, 6), "-01")

resultados <- map_dfr(seq_len(nrow(cat_mulc)), function(i) {
  serie_id <- cat_mulc$serie_id[i]
  tema <- basename(dirname(cat_mulc$raw_url[i]))
  path_archivo <- file.path(tema, paste0(serie_id, ".json"))

  if (!file.exists(path_archivo)) {
    return(tibble(
      serie_id = serie_id, path_archivo = path_archivo, estado = "NO_EXISTE_JSON",
      endpoint = NA_character_, id_original = NA_character_, titulo_json = NA_character_,
      codigo_concepto = NA_integer_, descripcion_api = NA_character_,
      invertir_signo = FALSE, n_matches = 0L
    ))
  }

  js <- fromJSON(path_archivo)
  ep <- if (str_detect(serie_id, "^MULC_MercCamb")) "mercado" else "balance"
  api_ep <- if (ep == "mercado") api_mer else api_bal

  obs_ctrl <- js$observaciones %>%
    filter(realtime_end == "9999-12-31", fecha %in% fechas_ctrl) %>%
    select(fecha, valor_json = valor)

  # Evaluar cada código candidato: coincidencia exacta en TODOS los meses testigo
  cand_pos <- api_ep %>%
    inner_join(obs_ctrl, by = "fecha") %>%
    group_by(codigo, descripcion) %>%
    summarise(
      n_meses = n(),
      ok_pos = all(round(monto, 4) == round(valor_json, 4)),
      ok_neg = all(round(-monto, 4) == round(valor_json, 4)),
      .groups = "drop"
    ) %>%
    filter(n_meses == nrow(obs_ctrl), ok_pos | ok_neg)

  estado <- case_when(
    nrow(cand_pos) == 1 ~ "MATCH_UNICO",
    nrow(cand_pos) == 0 ~ "SIN_MATCH",
    TRUE ~ "AMBIGUO"
  )

  tibble(
    serie_id = serie_id,
    path_archivo = path_archivo,
    estado = estado,
    endpoint = ep,
    id_original = as.character(js$metadatos$id_original),
    titulo_json = as.character(js$metadatos$titulo),
    codigo_concepto = if (nrow(cand_pos) >= 1) cand_pos$codigo[1] else NA_integer_,
    descripcion_api = if (nrow(cand_pos) >= 1) cand_pos$descripcion[1] else NA_character_,
    invertir_signo = if (nrow(cand_pos) >= 1) (!cand_pos$ok_pos[1] && cand_pos$ok_neg[1]) else FALSE,
    n_matches = nrow(cand_pos)
  )
})

write.csv(resultados, SALIDA_CSV, row.names = FALSE, fileEncoding = "UTF-8")
message("CSV de control guardado en: ", SALIDA_CSV)
print(table(resultados$estado))

# 3. Aplicar cambios (solo cuando APLICAR_CAMBIOS <- TRUE)
if (isTRUE(APLICAR_CAMBIOS)) {
  if (any(resultados$estado != "MATCH_UNICO")) {
    stop("Hay filas SIN_MATCH o AMBIGUO en ", SALIDA_CSV, ". Corregilas antes de aplicar cambios.")
  }

  for (i in seq_len(nrow(resultados))) {
    r <- resultados[i, ]
    js <- fromJSON(r$path_archivo)
    js$metadatos$fuente_formato <- "API"
    js$metadatos$url_original <- paste0(BASE_URL, "/", r$endpoint)
    js$metadatos$parametros_api <- list(
      endpoint = r$endpoint,
      codigo_concepto = as.integer(r$codigo_concepto),
      invertir_signo = isTRUE(r$invertir_signo)
    )
    write_json(js, r$path_archivo, pretty = TRUE, auto_unbox = TRUE)
  }

  catalogo <- catalogo %>%
    mutate(metodo_etl = if_else(metodo_etl == "EXCEL_MULC", "API_BCRA_MULC", metodo_etl))
  write_json(catalogo, CAT_PATH, pretty = TRUE, auto_unbox = TRUE)
  message("✓ Migración aplicada a ", nrow(resultados), " series y ", CAT_PATH)
} else {
  message("Modo simulación (APLICAR_CAMBIOS = FALSE). Revisá ", SALIDA_CSV,
          " y luego cambiá APLICAR_CAMBIOS <- TRUE para actualizar los JSON y catalogo.json.")
}
