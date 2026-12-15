# 01. Recoleccion de datos (necesita internet). Se puede correr varias veces:
# lo que ya esta guardado en data/raw/ no se vuelve a pedir ni se edita.
# Abrir desde la carpeta EDAED_G09:  source("R/01_recolectar.R")
library(httr2)
library(jsonlite)

stopifnot(file.exists("data/enlaces.csv"))
for (d in c("listas", "track", "features", "deezer", "musicbrainz"))
  dir.create(file.path("data/raw", d), recursive = TRUE, showWarnings = FALSE)

pedir <- function(url, por_segundo = 3, ...) {
  request(url) |>
    req_url_query(...) |>
    req_user_agent("EDAED-G09/1.0 (trabajo academico UNAL)") |>
    req_throttle(rate = por_segundo) |>
    req_retry(max_tries = 4, is_transient = \(r) resp_status(r) %in% c(429, 500, 502, 503)) |>
    req_error(is_error = \(r) resp_status(r) >= 400 && resp_status(r) != 404) |>
    req_perform() |>
    resp_body_string()
}
guardar <- function(texto, ruta) writeLines(enc2utf8(texto), ruta, useBytes = TRUE)
leer <- function(ruta) fromJSON(ruta, simplifyVector = FALSE)

# ---- 1. Canciones de cada lista (pagina publica de insercion de Spotify) ----
enlaces <- read.csv("data/enlaces.csv")
buscar <- function(x, nombre) {
  if (!is.list(x)) return(NULL)
  if (!is.null(x[[nombre]])) return(x[[nombre]])
  for (hijo in x) { r <- buscar(hijo, nombre); if (!is.null(r)) return(r) }
  NULL
}
for (i in seq_len(nrow(enlaces))) {
  ruta <- file.path("data/raw/listas", paste0(enlaces$codigo[i], ".json"))
  if (file.exists(ruta)) next
  html <- pedir(paste0("https://open.spotify.com/embed/playlist/", enlaces$playlist_id[i]), 1)
  bloque <- regmatches(html, regexpr('(?s)<script id="__NEXT_DATA__"[^>]*>.*?</script>', html, perl = TRUE))
  lista <- if (length(bloque)) buscar(fromJSON(sub("</script>$", "", sub("^<script[^>]*>", "", bloque)),
                                               simplifyVector = FALSE), "trackList")
  if (is.null(lista)) { message("REVISAR (no se pudo leer): ", enlaces$codigo[i]); next }
  # Solo se guardan las canciones (sin nombre del dueno de la lista)
  guardar(toJSON(list(codigo = enlaces$codigo[i], fecha_extraccion = as.character(Sys.Date()),
                      trackList = lista), auto_unbox = TRUE, null = "null"), ruta)
}

canciones <- do.call(rbind, lapply(list.files("data/raw/listas", full.names = TRUE), function(f) {
  x <- leer(f)
  uri <- vapply(x$trackList, \(t) as.character(t$uri), "")
  uri <- head(uri[grepl("^spotify:track:", uri)], 50)   # 50 primeras, en orden
  data.frame(codigo = x$codigo, posicion = seq_along(uri),
             spotify_id = sub("spotify:track:", "", uri), fecha_extraccion = x$fecha_extraccion)
}))
write.csv(canciones, "data/canciones_ids.csv", row.names = FALSE)
conteo <- table(factor(canciones$codigo, levels = enlaces$codigo))
print(conteo)
if (any(conteo < 30)) message("OJO, menos de 30 canciones: ", paste(names(conteo)[conteo < 30], collapse = ", "))
ids <- unique(canciones$spotify_id)

# ---- 2. ReccoBeats: metadatos y rasgos de audio (lotes de 40) ----
lotes <- split(ids, ceiling(seq_along(ids) / 40))
for (tipo in c("track", "features")) {
  base <- paste0("https://api.reccobeats.com/v1/", if (tipo == "track") "track" else "audio-features")
  hechos <- unlist(lapply(list.files(file.path("data/raw", tipo), full.names = TRUE),
                          \(f) leer(f)$pedidos))
  faltan <- setdiff(ids, hechos)
  for (lote in split(faltan, ceiling(seq_along(faltan) / 40))) {
    resp <- pedir(base, 2, ids = paste(lote, collapse = ","))
    ruta <- file.path("data/raw", tipo, paste0(lote[1], ".json"))
    guardar(paste0('{"pedidos":', toJSON(lote), ',"respuesta":', resp, "}"), ruta)
  }
  message("ReccoBeats ", tipo, " listo")
}
meta <- unlist(lapply(list.files("data/raw/track", full.names = TRUE),
                      \(f) leer(f)$respuesta$content), recursive = FALSE)
id_de <- function(href) sub(".*/", "", href)

# ---- 3. Deezer: popularidad, fecha, explicito (por ISRC) ----
for (i in seq_along(meta)) {
  t <- meta[[i]]
  ruta <- file.path("data/raw/deezer", paste0(id_de(t$href), ".json"))
  if (file.exists(ruta) || is.null(t$isrc)) next
  resp <- pedir(paste0("https://api.deezer.com/track/isrc:", t$isrc), 8)
  if (grepl('"code":4[,}]', resp)) { Sys.sleep(5); next }   # limite de cupo: se reintenta al volver a correr
  guardar(resp, ruta)
  if (i %% 100 == 0) message("Deezer ", i, "/", length(meta))
}

# ---- 4. MusicBrainz: pais y generos del artista principal (1 por segundo) ----
artistas <- unique(do.call(rbind, lapply(meta, \(t)
  data.frame(id = t$artists[[1]]$id, nombre = t$artists[[1]]$name))))
for (i in seq_len(nrow(artistas))) {
  ruta <- file.path("data/raw/musicbrainz", paste0(artistas$id[i], ".json"))
  if (file.exists(ruta)) next
  resp <- tryCatch(pedir("https://musicbrainz.org/ws/2/artist", 0.9,
                         query = paste0('artist:"', gsub('"', "", artistas$nombre[i]), '"'),
                         limit = 1, fmt = "json"), error = \(e) NULL)
  if (!is.null(resp)) guardar(resp, ruta)
  if (i %% 50 == 0) message("MusicBrainz ", i, "/", nrow(artistas))
}

# ---- 5. Plantilla para codificar el idioma A MANO ----
if (!file.exists("data/idioma_para_llenar.csv")) {
  plantilla <- do.call(rbind, lapply(meta, \(t) data.frame(
    spotify_id = id_de(t$href), artista = t$artists[[1]]$name, titulo = t$trackTitle, idioma = "")))
  plantilla <- plantilla[!duplicated(plantilla$spotify_id), ]
  write.csv2(plantilla[order(plantilla$artista), ], "data/idioma_para_llenar.csv",
             row.names = FALSE, fileEncoding = "UTF-8")
}
message("LISTO. Comprima la carpeta data/ y enviela. Canciones: ", nrow(canciones),
        " | unicas: ", length(ids), " | en ReccoBeats: ", length(meta))
