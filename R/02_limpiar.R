# 02. Limpieza y union (sin internet). Lee data/raw/ y crea canciones y personas.
library(jsonlite)
set.seed(2026)
dir.create("data/limpio", showWarnings = FALSE)
leer <- function(f) fromJSON(f, simplifyVector = FALSE)
val <- function(x) if (is.null(x)) NA else x
rasgos <- c("acousticness","danceability","energy","instrumentalness","liveness",
            "loudness","speechiness","tempo","valence")
id_de <- function(href) sub(".*/", "", href)
contenido <- function(carpeta) unlist(lapply(list.files(carpeta, full.names = TRUE),
                                      \(f) leer(f)$respuesta$content), recursive = FALSE)

listas <- do.call(rbind, lapply(list.files("data/raw/listas", full.names = TRUE), function(f) {
  x <- leer(f)
  uri <- vapply(x$trackList, \(t) as.character(t$uri), "")
  uri <- head(uri[grepl("^spotify:track:", uri)], 50)
  data.frame(codigo = x$codigo, posicion = seq_along(uri),
             spotify_id = sub("spotify:track:", "", uri), fecha_extraccion = x$fecha_extraccion)
}))

meta <- do.call(rbind, lapply(contenido("data/raw/track"), \(t) data.frame(
  spotify_id = id_de(t$href), titulo = t$trackTitle,
  artista = t$artists[[1]]$name, artista_id = t$artists[[1]]$id)))
audio <- do.call(rbind, lapply(contenido("data/raw/features"), \(t) data.frame(
  spotify_id = id_de(t$href), as.data.frame(lapply(setNames(rasgos, rasgos), \(r) val(t[[r]]))))))
deezer <- do.call(rbind, lapply(list.files("data/raw/deezer", full.names = TRUE), function(f) {
  d <- leer(f); if (!is.null(d$error)) return(NULL)
  data.frame(spotify_id = sub(".json$", "", basename(f)), popularidad = val(d$rank),
             lanzamiento = val(d$release_date), explicito = val(d$explicit_lyrics))
}))
mb <- do.call(rbind, lapply(list.files("data/raw/musicbrainz", full.names = TRUE), function(f) {
  a <- leer(f)$artists
  if (!length(a)) return(NULL)
  a <- a[[1]]; tags <- a$tags
  genero <- if (length(tags)) tags[[which.max(vapply(tags, \(t) as.numeric(t$count), 0))]]$name else NA
  data.frame(artista_id = sub(".json$", "", basename(f)), pais = val(a$country), genero = genero)
}))

unico <- function(d, k) d[!duplicated(d[[k]]), ]
canciones <- merge(listas, unico(meta, "spotify_id"), by = "spotify_id", all.x = TRUE)
canciones <- merge(canciones, unico(audio, "spotify_id"), by = "spotify_id", all.x = TRUE)
canciones <- merge(canciones, unico(deezer, "spotify_id"), by = "spotify_id", all.x = TRUE)
canciones <- merge(canciones, unico(mb, "artista_id"), by = "artista_id", all.x = TRUE)

# Idioma: propuesta con IA revisada a mano (acepta ; o , como separador)
canciones$idioma <- NA
if (file.exists("data/idioma_para_llenar.csv")) {
  sep <- if (grepl(";", readLines("data/idioma_para_llenar.csv", 1, warn = FALSE))) ";" else ","
  id <- read.csv("data/idioma_para_llenar.csv", sep = sep)
  i <- tolower(trimws(iconv(id$idioma, "", "ASCII//TRANSLIT", sub = "")))
  i[i == ""] <- NA
  canciones$idioma <- i[match(canciones$spotify_id, id$spotify_id)]
}
canciones$antiguedad <- as.numeric(substr(canciones$fecha_extraccion, 1, 4)) -
  suppressWarnings(as.numeric(substr(canciones$lanzamiento, 1, 4)))
canciones$antiguedad[canciones$antiguedad > 120] <- NA
canciones <- canciones[order(canciones$codigo, canciones$posicion), ]

# ---- Personas ----
# Diversidad con rarefaccion: promedio de 500 submuestras de 30 canciones
rarefaccion <- function(x, medida, k = 30) {
  if (all(is.na(x))) return(NA)
  mean(replicate(500, medida(x[sample.int(length(x), min(k, length(x)))])))
}
shannon <- function(g) { p <- table(g[!is.na(g)]); p <- p / sum(p); -sum(p * log(p)) }
media <- function(x) if (all(is.na(x))) NA else mean(x, na.rm = TRUE)
personas <- do.call(rbind, lapply(split(canciones, canciones$codigo), function(p) {
  est <- unlist(lapply(setNames(rasgos, rasgos), \(r) c(
    media = media(p[[r]]), mediana = median(p[[r]], na.rm = TRUE),
    de = sd(p[[r]], na.rm = TRUE), ric = IQR(p[[r]], na.rm = TRUE))))
  idiomas <- sapply(c("espanol","ingles","otro"), \(l) {
    x <- p$idioma[!is.na(p$idioma)]; if (!length(x)) return(NA)
    if (l == "otro") mean(!x %in% c("espanol","ingles")) else mean(x == l) })
  names(idiomas) <- paste0("prop_", names(idiomas))
  data.frame(codigo = p$codigo[1], n_canciones = nrow(p), t(est), t(idiomas),
             popularidad = media(p$popularidad), antiguedad = media(p$antiguedad),
             prop_explicitas = media(as.numeric(p$explicito)),
             artistas_distintos = rarefaccion(p$artista, \(a) length(unique(a))),
             shannon_generos = rarefaccion(p$genero, shannon))
}))

# ---- Encuesta ----
e <- read.csv("data/encuesta_original.csv", check.names = FALSE)
n <- names(e); col <- function(patron) trimws(e[[grep(patron, n)[1]]])
si <- function(x) factor(ifelse(grepl("^si", tolower(x)), "Sí", "No"), c("No","Sí"))
niveles <- c("Primaria","Bachillerato","Tecnico","Pregrado","Posgrado")
encuesta <- data.frame(
  codigo = col("^Codigo"), edad = as.numeric(col("^Edad")),
  sexo = ifelse(grepl("^Fem", col("^Sexo")), "Mujer", "Hombre"),
  estrato = factor(col("^Estrato"), 1:6, ordered = TRUE),
  educacion = factor(col("^Nivel educativo$"), niveles, ordered = TRUE),
  educacion_padres = factor(col("Padres"), niveles, ordered = TRUE),
  ocupacion = ifelse(grepl("^Estu", col("^Ocupa")), "Estudia", "Trabaja"),
  ingreso = factor(gsub("\\s+", " ", col("^Ingreso")),
                   c("- 1 SMMLV","1 - 2 SMMLV","2 - 4 SMMLV","4 - 6 SMMLV"),
                   c("<1","1-2","2-4","4-6"), ordered = TRUE),
  zona = col("^Zona"), municipio = col("^Municipio"),
  transporte_publico = si(col("transporte")),
  cuenta = ifelse(grepl("premium", tolower(col("Uso de spotify"))), "Premium", "Gratuita"),
  horas = factor(ifelse(grepl("^Menos", col("^Horas")), "<1",
                 ifelse(grepl("^(Mas|3)", col("^Horas")), ">3", "1-3")),
                 c("<1","1-3",">3"), ordered = TRUE),
  instrumento = si(col("instrumentos")), origen_lista = "spotify")
base <- merge(encuesta, personas, by = "codigo", all.x = TRUE)

write.csv(canciones, "data/limpio/canciones.csv", row.names = FALSE)
saveRDS(canciones, "data/limpio/canciones.rds")
saveRDS(base, "data/limpio/personas.rds")
write.csv(base, "data/limpio/personas.csv", row.names = FALSE)
message("Personas con datos: ", sum(!is.na(base$n_canciones)), " de ", nrow(base))
