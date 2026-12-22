# ==============================================================================
# SCRIPT DE ACTUALIZACIÓN: MULC (API BCRA Indicadores Cambiarios v1)
# ==============================================================================
# Reemplaza la descarga del Excel anexo-estadistico-mercado-cambios-balance-cambiario.xlsx
# por los endpoints /balance y /mercado de la API oficial del BCRA.
#
# Ventana móvil: 3 meses cerrados (hasta el mes calendario anterior al actual).
# Incluye filtro de seguridad para ignorar períodos que la API devuelva todo en 0
# (meses aún no cargados por el BCRA).
# ==============================================================================

Sys.setenv(TZ = "America/Argentina/Buenos_Aires")

library(httr2)
library(dplyr)
library(purrr)
library(jsonlite)
library(lubridate)

if (file.exists("scripts/funciones_base.R")) {
  source("scripts/funciones_base.R")
}

message("Iniciando actualización semanal MULC (API BCRA v1): ", Sys.time())

# ------------------------------------------------------------------------------
# 0. Configuración y funciones auxiliares
# ------------------------------------------------------------------------------
BASE_URL <- "https://api.bcra.gob.ar/indicadorescambiarios/v1"
VENTANA_MESES <- 3L
PAUSA_SEG <- 0.4

# Aplana el árbol recursivo de rubros/hijos devuelto por /balance y /mercado.
# Nota: en estos endpoints la clave de texto lleva tilde ("descripción").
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

# Descarga un período mensual YYYYMM con reintentos ante mantenimiento (HTTP 503).
descargar_periodo_bcra <- function(endpoint, periodo, max_intentos = 3L) {
  url <- paste0(BASE_URL, "/", endpoint)
  vacio <- tibble(
    fecha = as.Date(character()),
    codigo = integer(),
    descripcion = character(),
    valor = numeric()
  )

  for (intento in seq_len(max_intentos)) {
    resp <- request(url) %>%
      req_url_query(periodo = periodo) %>%
      req_headers(`Accept-Encoding` = "gzip") %>%
      req_timeout(60) %>%
      req_error(is_error = \(r) FALSE) %>%
      req_perform()

    status <- resp_status(resp)

    if (status == 200) {
      datos <- resp_body_json(resp, simplifyVector = FALSE)
      if (is.null(datos$rubros) || length(datos$rubros) == 0) {
        return(vacio)
      }
      fecha_mes <- as.Date(paste0(periodo, "01"), format = "%Y%m%d")
      df <- aplanar_nodos_bcra(datos$rubros) %>%
        transmute(fecha = fecha_mes, codigo, descripcion, valor = monto)

      # Protección: el BCRA devuelve la estructura completa con todos los montos en 0
      # cuando un período todavía no está publicado en la API.
      if (nrow(df) == 0 || all(is.na(df$valor) | df$valor == 0)) {
        message("  Período ", periodo, " en ", endpoint, " devuelto todo en 0 (no publicado aún). Ignorado.")
        return(vacio)
      }
      return(df)
    }

    if (status == 503 && intento < max_intentos) {
      retry_hdr <- resp_header(resp, "Retry-After")
      espera <- suppressWarnings(as.numeric(retry_hdr))
      if (is.na(espera) || espera <= 0) espera <- 30
      message("Mantenimiento BCRA (503) en ", endpoint, " ", periodo,
              ". Reintentando en ", espera, "s (intento ", intento, "/", max_intentos, ")...")
      Sys.sleep(espera)
      next
    }

    stop(
      "Error API BCRA (HTTP ", status, ") en ", endpoint,
      " periodo ", periodo, ": ", resp_body_string(resp)
    )
  }
}

# Descarga una secuencia de meses YYYYMM en una única tabla por endpoint.
descargar_ventana_bcra <- function(endpoint, periodos, pausa_seg = PAUSA_SEG) {
  map_dfr(seq_along(periodos), function(k) {
    p <- periodos[k]
    message("  Descargando ", endpoint, " - periodo ", p, "...")
    df <- descargar_periodo_bcra(endpoint, p)
    if (k < length(periodos) && pausa_seg > 0) Sys.sleep(pausa_seg)
    df
  })
}

# ------------------------------------------------------------------------------
# 1. Validar Catálogo
# ------------------------------------------------------------------------------
cat_path <- "catalogo.json"
catalogo_completo <- fromJSON(cat_path)

catalogo_MULC <- catalogo_completo %>%
  filter(metodo_etl == "API_BCRA_MULC")

if (nrow(catalogo_MULC) == 0) {
  message("No hay series configuradas para API_BCRA_MULC. Finalizando.")
  quit(save = "no")
}

# ------------------------------------------------------------------------------
# 2. Descargar ventana móvil de 3 meses (una vez por endpoint)
# ------------------------------------------------------------------------------
fecha_fin <- floor_date(Sys.Date(), "month") - months(1)
fecha_ini <- fecha_fin - months(VENTANA_MESES - 1L)
periodos_upd <- format(seq(fecha_ini, fecha_fin, by = "month"), "%Y%m")

message("Ventana de consulta: ", paste(periodos_upd, collapse = ", "))

df_balance <- descargar_ventana_bcra("balance", periodos_upd)
df_mercado <- descargar_ventana_bcra("mercado", periodos_upd)

hoy <- as.character(Sys.Date())
actualizadas_count <- 0L

# ------------------------------------------------------------------------------
# 3. Bucle ALFRED para cruzar datos por serie
# ------------------------------------------------------------------------------
for (i in seq_len(nrow(catalogo_MULC))) {
  serie_id <- catalogo_MULC$serie_id[i]
  tema <- basename(dirname(catalogo_MULC$raw_url[i]))
  path_archivo <- file.path(tema, paste0(serie_id, ".json"))

  if (!file.exists(path_archivo)) {
    warning("Archivo no encontrado: ", path_archivo)
    next
  }

  base_actual <- fromJSON(path_archivo)
  params <- base_actual$metadatos$parametros_api

  if (is.null(params) || is.null(params$endpoint) || is.null(params$codigo_concepto)) {
    warning("Faltan metadatos$parametros_api en: ", serie_id, ". Saltando.")
    next
  }

  tabla_fuente <- switch(
    params$endpoint,
    "balance" = df_balance,
    "mercado" = df_mercado,
    stop("Endpoint no soportado en ", serie_id, ": ", params$endpoint)
  )

  codigo_obj <- as.integer(params$codigo_concepto)
  invertir <- isTRUE(params$invertir_signo)

  nuevo_df <- tabla_fuente %>%
    filter(codigo == codigo_obj, !is.na(valor)) %>%
    mutate(valor = if (invertir) -valor else valor) %>%
    select(fecha, valor) %>%
    distinct(fecha, .keep_all = TRUE) %>%
    arrange(fecha)

  if (nrow(nuevo_df) == 0) {
    message("- Sin datos en la ventana para: ", serie_id, " (codigo ", codigo_obj, ")")
    next
  }

  # Separar historia y vigencia
  obs_viejas <- base_actual$observaciones %>%
    mutate(fecha = as.Date(fecha))
  obs_vigentes <- obs_viejas %>% filter(realtime_end == "9999-12-31")
  obs_historicas <- obs_viejas %>% filter(realtime_end != "9999-12-31")

  # Cruzar datos contra vigentes (left_join preserva toda la historia previa)
  actualizadas <- nuevo_df %>%
    left_join(obs_vigentes, by = "fecha", suffix = c("_nuevo", "_viejo")) %>%
    mutate(
      status = case_when(
        is.na(valor_viejo) ~ "NUEVO",
        round(valor_nuevo, 4) != round(valor_viejo, 4) ~ "REVISADO",
        TRUE ~ "SIN_CAMBIOS"
      )
    )

  fechas_revisadas <- actualizadas$fecha[actualizadas$status == "REVISADO"]
  nuevas_inserciones <- actualizadas %>%
    filter(status %in% c("NUEVO", "REVISADO")) %>%
    select(fecha, valor = valor_nuevo) %>%
    mutate(realtime_start = hoy, realtime_end = "9999-12-31")

  # Solo reescribir JSON si hubo observaciones nuevas o revisadas
  if (nrow(nuevas_inserciones) == 0) {
    message("= Sin cambios: ", serie_id)
    next
  }

  obs_vigentes_que_cambiaron <- obs_vigentes %>%
    filter(fecha %in% fechas_revisadas) %>%
    mutate(realtime_end = hoy)

  obs_vigentes_sin_cambio <- obs_vigentes %>%
    filter(!fecha %in% fechas_revisadas)

  obs_consolidadas <- bind_rows(
    obs_historicas,
    obs_vigentes_que_cambiaron,
    obs_vigentes_sin_cambio,
    nuevas_inserciones
  ) %>%
    arrange(fecha, realtime_start)

  base_actual$metadatos$ultima_actualizacion <- paste0(hoy, "T12:00:00Z")
  base_actual$observaciones <- obs_consolidadas

  write_json(base_actual, path_archivo, pretty = TRUE, auto_unbox = TRUE, digits = NA)
  actualizadas_count <- actualizadas_count + 1L

  n_new <- sum(actualizadas$status == "NUEVO")
  n_rev <- sum(actualizadas$status == "REVISADO")
  message("✓ Actualizada: ", serie_id, " (", n_new, " nuevas, ", n_rev, " revisadas)")
}

message("Finalizado. Series modificadas: ", actualizadas_count, " / ", nrow(catalogo_MULC))
