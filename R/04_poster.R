# 04. Poster 90 x 120 cm (sin internet). Todas las cifras salen de data/limpio/.
library(ggplot2); library(grid)

# ===== COMPLETAR =====
integrantes   <- "Sofía Graciano Leon · Rossy Clarivel Uribe Guevara · Luisa Fernanda Serna Restrepo · Oky Ruiz De La Rosa"
reclutamiento <- "entre amigos, conocidos y familiares, lo que concentra la muestra en jóvenes de nuestro entorno, sobre todo del área de Medellín."
n_unal        <- "10 (máximo permitido)"
repositorio   <- "https://github.com/OkyRuiz/EDAED_09"
# =====================

canciones <- readRDS("data/limpio/canciones.rds")
base <- readRDS("data/limpio/personas.rds")
p <- base[!is.na(base$n_canciones), ]
icc <- read.csv("out/tablas/icc.csv")
dir.create("out", showWarnings = FALSE)
verde <- "#127A3A"; gris <- "grey35"
num <- function(x, d = 2) formatC(x, format = "f", digits = d, decimal.mark = ",")
rho <- function(x, y) { t <- suppressWarnings(cor.test(as.numeric(x), y, method = "spearman"))
  c(r = unname(t$estimate), p = t$p.value) }
txt_rho <- function(x, y) { r <- rho(x, y); paste0("rho = ", num(r[1]), ", p = ", num(r[2])) }
tema <- theme_minimal(base_size = 24) + theme(panel.grid.minor = element_blank(),
  strip.text = element_text(face = "bold"), legend.position = "none", plot.margin = margin(5, 15, 5, 5))
largo <- function(cols, nombres) do.call(rbind, Map(\(col, nom) cbind(p, metrica = nom, valor = p[[col]]), cols, nombres))
caja <- function(d, x) ggplot(d, aes(.data[[x]], valor)) + geom_boxplot(outlier.shape = NA, colour = gris) +
  geom_jitter(width = .12, height = 0, size = 4, colour = verde, alpha = .8) + labs(x = NULL, y = NULL) + tema

# Figura 1: variabilidad
f1 <- ggplot(icc, aes(icc, reorder(rasgo, icc), fill = rasgo == "Valencia")) + geom_col() +
  geom_text(aes(label = paste0(round(100 * icc), " %")), hjust = -.15, size = 8) +
  scale_fill_manual(values = c("grey70", verde)) + scale_x_continuous(limits = c(0, .68), labels = \(x) paste0(100 * x, " %")) +
  labs(x = "Parte de la variación que es entre personas (ICC)", y = NULL) + tema
v <- icc[icc$rasgo == "Valencia", ]
# Figura 2: edad
d2 <- largo(c("energy.media", "danceability.media"), c("Energía", "Bailabilidad"))
f2 <- ggplot(d2, aes(edad, valor)) + geom_point(size = 4, colour = verde, alpha = .8) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE, colour = gris) + facet_wrap(~metrica) +
  labs(x = "Edad (años)", y = "Media por persona") + tema
# Figura 3: ocupacion e instrumento
d3 <- rbind(data.frame(metrica = "Valencia según ocupación", grupo = p$ocupacion, valor = p$valence.media),
            data.frame(metrica = "Instrumentalidad según toca instrumento",
                       grupo = ifelse(p$instrumento == "Sí", "Toca", "No toca"), valor = p$instrumentalness.media))
f3 <- caja(d3, "grupo") + facet_wrap(~metrica, scales = "free")
med <- function(x, g) tapply(x, g, median)
m_ins <- med(p$instrumentalness.media, p$instrumento); n_tr <- sum(p$ocupacion == "Trabaja")
# Figura 4: educacion de los padres
d4 <- largo(c("acousticness.media", "instrumentalness.media"), c("Acusticidad", "Instrumentalidad"))
d4$padres <- factor(d4$educacion_padres, levels(p$educacion_padres), c("Prim.", "Bach.", "Técn.", "Preg.", "Posg."))
f4 <- caja(d4, "padres") + facet_wrap(~metrica, scales = "free_y") + labs(x = "Nivel educativo de la madre o el padre")
# Figura 5: horas de escucha
d5 <- largo(c("energy.media", "acousticness.media"), c("Energía", "Acusticidad"))
f5 <- caja(d5, "horas") + facet_wrap(~metrica) + labs(x = "Horas diarias de música")
# Figura 6: ACP
rasgos <- c("acousticness","danceability","energy","instrumentalness","liveness","loudness","speechiness","tempo","valence")
es <- c("Acústica","Bailable","Energía","Instrumental","En vivo","Volumen","Habla","Tempo","Valencia")
acp <- prcomp(p[, paste0(rasgos, ".media")], scale. = TRUE)
ve <- round(100 * acp$sdev^2 / sum(acp$sdev^2))
pts <- data.frame(acp$x[, 1:2], codigo = sub("G09-", "", p$codigo))
atip <- pts$codigo[which.max(sqrt(pts$PC1^2 + pts$PC2^2))]
fl <- data.frame(x = acp$rotation[, 1] * 5, y = acp$rotation[, 2] * 5, rasgo = es)
f6 <- ggplot(pts, aes(PC1, PC2)) + geom_point(size = 4, colour = ifelse(pts$codigo == atip, "#C2410C", verde)) +
  geom_segment(data = fl, aes(0, 0, xend = x, yend = y), inherit.aes = FALSE, colour = "grey60", arrow = arrow(length = unit(4, "mm"))) +
  geom_text(data = fl, aes(x * 1.17, y * 1.17, label = rasgo), inherit.aes = FALSE, size = 7, colour = gris) +
  geom_text(data = pts[pts$codigo == atip, ], aes(label = codigo), vjust = -1, size = 9, fontface = "bold", colour = "#C2410C") +
  scale_x_continuous(expand = expansion(.1)) +
  labs(x = paste0("Componente 1 (", ve[1], " %)"), y = paste0("Componente 2 (", ve[2], " %)")) + tema
a <- p[p$codigo == paste0("G09-", atip), ]

# ===== Composicion (guias: Medina Dominguez; Guardiola) =====
cairo_pdf("out/poster_G09.pdf", width = 90 / 2.54, height = 120 / 2.54, family = "sans")
grid.newpage()
palabras <- 0
texto <- function(s, x, y, tam = 26, ancho = NULL, col = "grey10", neg = FALSE, just = c("left", "top"), cuenta = TRUE) {
  if (cuenta) palabras <<- palabras + length(strsplit(trimws(s), "\\s+")[[1]])
  if (!is.null(ancho)) s <- paste(unlist(lapply(strsplit(s, "\n")[[1]], \(l) paste(strwrap(l, ancho), collapse = "\n"))), collapse = "\n")
  grid.text(s, x, y, just = just, gp = gpar(fontsize = tam, col = col, fontface = if (neg) "bold" else "plain", lineheight = 1.08)) }
marco <- function(x, y, w, h) grid.rect(x, y, w, h, just = c("left", "top"), gp = gpar(fill = NA, col = "grey70", lwd = 2))
bloque <- function(titulo, x, y, w, h) { marco(x, y, w, h)
  grid.rect(x, y, w, .018, just = c("left", "top"), gp = gpar(fill = verde, col = NA))
  texto(titulo, x + .008, y - .009, 34, col = "white", neg = TRUE, just = c("left", "center")) }

# Titulo y autores
grid.rect(0, 1, 1, .058, just = c("left", "top"), gp = gpar(fill = "#0B3D1F", col = NA))
texto("Una misma persona escucha de todo: la valencia varía más\ndentro de cada lista que entre personas", .5, .995, 66,
      col = "white", neg = TRUE, just = c("center", "top"))
texto(integrantes, .5, .938, 28, neg = TRUE, just = c("center", "top"))
texto("Grupo G09 · Estadística Descriptiva y Análisis Exploratorio de Datos · Universidad Nacional de Colombia, Sede Medellín · 2026-2",
      .5, .925, 23, just = c("center", "top"))

# Introduccion y muestra
bloque("Introducción y objetivos", .03, .911, .46, .12); bloque("Participantes", .51, .911, .46, .12)
texto(paste("¿Qué características sonoras distinguen a las personas según su perfil socioeconómico?",
  "1. ¿La energía y la bailabilidad disminuyen con la edad?", "2. ¿La valencia difiere entre quienes estudian y quienes trabajan?",
  "3. ¿La educación de los padres se asocia con más acusticidad e instrumentalidad?",
  "4. ¿Quienes tocan un instrumento prefieren canciones más instrumentales?",
  "5. ¿La valencia varía más dentro de cada persona o entre personas?", sep = "\n"), .037, .887, 25, ancho = 84)
idi <- round(100 * colMeans(p[, c("prop_espanol", "prop_ingles", "prop_otro")], na.rm = TRUE))
texto(paste0(nrow(p), " personas de ", min(p$edad), " a ", max(p$edad), " años (mediana ", median(p$edad), "); ",
  sum(p$ocupacion == "Estudia"), " estudian y ", n_tr, " trabajan. ", nrow(canciones), " canciones de sus «Me gusta» de Spotify (",
  min(p$n_canciones), " a ", max(p$n_canciones), " por persona); no hubo listas declaradas.\nIdioma medio por lista: ",
  idi[2], " % inglés, ", idi[1], " % español, ", idi[3], " % otro o instrumental.\nReclutamiento: ", reclutamiento,
  " Estudiantes de la UNAL: ", n_unal, ". Muestra no aleatoria."), .517, .887, 25, ancho = 84)

# Metodologia
bloque("Metodología", .03, .784, .94, .07)
pct <- function(x) paste0(round(100 * mean(!is.na(x))), " %")
pasos <- c("Listas de Spotify\n(solo el ID de\ncada canción) [1]",
  paste0("ReccoBeats [2]\nrasgos de audio\ncompletos: ", pct(canciones$energy)),
  paste0("Deezer [3]\npopularidad y fecha\ncompletos: ", pct(canciones$popularidad)),
  paste0("MusicBrainz [4]\ngénero y país\ncompletos: ", pct(canciones$genero)),
  "Resumen por persona\n+ encuesta\n(análisis en R [5])")
for (i in seq_along(pasos)) { x <- .042 + (i - 1) * .188
  grid.roundrect(x, .761, .164, .042, just = c("left", "top"), gp = gpar(fill = "#E8F5EC", col = verde, lwd = 3))
  texto(pasos[i], x + .082, .74, 22, just = c("center", "center"))
  if (i < 5) grid.lines(c(x + .166, x + .186), c(.74, .74), arrow = arrow(length = unit(5, "mm"), type = "closed"), gp = gpar(fill = verde, col = verde, lwd = 4)) }

# Resultados
panel <- function(g, titulo, nota, col, fila) {
  x <- c(.03, .51)[col]; y <- c(.705, .535, .365)[fila]
  marco(x, y, .46, .164)
  texto(titulo, x + .007, y - .004, 30, col = verde, neg = TRUE)
  print(g, vp = viewport(x + .004, y - .019, .452, .112, just = c("left", "top")))
  texto(nota, x + .007, y - .134, 23, ancho = 92) }
panel(f1, "1. Las listas son variadas por dentro", paste0("Valencia: desviación dentro de cada persona ", num(v$de_intra), " y entre personas ",
  num(v$de_entre), "; el ", round(100 * v$icc), " % de la variación es entre personas. Fiabilidad de la media con 30 canciones: ", num(v$fiab_30), "."), 1, 1)
panel(f2, "2. Con la edad, la energía baja un poco", paste0("Energía: ", txt_rho(p$edad, p$energy.media), ". Bailabilidad: ",
  txt_rho(p$edad, p$danceability.media), ". La tendencia no es concluyente y hay pocas edades distintas."), 2, 1)
panel(f3, "3. Ocupación e instrumento: grupos pequeños", paste0("Solo ", n_tr, " personas trabajan: no permite concluir sobre la valencia. Mediana de instrumentalidad: ",
  num(m_ins["Sí"], 3), " si toca y ", num(m_ins["No"], 3), " si no; no aparece la preferencia esperada."), 1, 2)
panel(f4, "4. Educación de los padres: sin patrón claro", paste0("Acusticidad: ", txt_rho(p$educacion_padres, p$acousticness.media), ". Instrumentalidad: ",
  txt_rho(p$educacion_padres, p$instrumentalness.media), ". Algunas categorías tienen muy pocas personas."), 2, 2)
panel(f5, "5. Más horas de música, menos acusticidad", paste0("Acusticidad: ", txt_rho(p$horas, p$acousticness.media), ". Energía: ",
  txt_rho(p$horas, p$energy.media), ". Exploratorio; no indica causa."), 1, 3)
panel(f6, paste0("6. ", atip, " se aparta del patrón general"), paste0("Análisis de componentes principales. ", atip, " (", a$edad, " años) no toca instrumento, escucha menos de 1 hora al día y oye ambiental y bandas sonoras: acusticidad ", num(a$acousticness.media), " e instrumentalidad ", num(a$instrumentalness.media), " (medianas: ",
  num(median(p$acousticness.media)), " y ", num(median(p$instrumentalness.media)), ")."), 2, 3)

# Cierre
bloque("Conclusiones", .03, .192, .32, .155); bloque("Limitaciones y futuro", .36, .192, .3, .155); bloque("Glosario", .67, .192, .3, .082)
texto(paste("• Cada lista es más variada por dentro que la diferencia entre las medias de las personas.",
  "• Edad y educación de los padres no muestran diferencias concluyentes; la ocupación no se puede comparar.",
  "• Más horas de escucha se asocian con listas menos acústicas.",
  paste0("• Fuera de las preguntas: a mayor estrato, canciones menos populares (", txt_rho(p$estrato, p$popularidad), ")."), sep = "\n"), .037, .168, 25, ancho = 56)
texto(paste("• Muestra pequeña, joven y no aleatoria.", "• Muchas comparaciones: algunas pueden deberse al azar.",
  "• Rasgos de ReccoBeats, no de Spotify; hay datos faltantes.", "• Edad y ocupación pueden confundir relaciones.",
  "Pregunta abierta: ¿cambia la energía según la actividad que acompaña la música?", sep = "\n"), .367, .168, 25, ancho = 52)
texto(paste("Valencia: qué tan positiva suena una canción.", "Acusticidad: probabilidad de que sea acústica.",
  "Instrumentalidad: probabilidad de no tener voz.", "ICC: parte de la variación que es entre personas.",
  "rho: asociación de Spearman, de -1 a 1.", "p: compatibilidad con no haber asociación.", sep = "\n"), .677, .17, 20)
bloque("Referencias", .67, .105, .3, .068)
texto(paste("1. Spotify for Developers (developer.spotify.com)", "2. ReccoBeats (reccobeats.com)", "3. Deezer for Developers (developers.deezer.com)",
  "4. MusicBrainz (musicbrainz.org)", "5. R Core Team (r-project.org)", sep = "\n"), .677, .082, 18, cuenta = FALSE)

# Informacion adicional
texto(paste0("Código: ", repositorio, " · Datos: en la entrega"), .03, .026, 24)
texto("Rasgos de audio: ReccoBeats. Uso de IA declarado en el README.", .03, .014, 20)
if (grepl("^http", repositorio) && requireNamespace("qrcode", quietly = TRUE)) {
  pushViewport(viewport(.955, .019, width = unit(3.2, "cm"), height = unit(3.2, "cm")))
  plot_qr <- qrcode::qr_code(repositorio)
  grid.raster(ifelse(as.matrix(plot_qr), 0, 1), interpolate = FALSE); popViewport() }
invisible(dev.off())
message("Poster en out/poster_G09.pdf | palabras aproximadas (sin figuras): ", palabras)
