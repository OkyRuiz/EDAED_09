# 03. Analisis (sin internet). Genera out/figuras y out/tablas.
library(ggplot2)
for (d in c("out/figuras","out/tablas")) dir.create(d, recursive = TRUE, showWarnings = FALSE)
canciones <- readRDS("data/limpio/canciones.rds")
base <- readRDS("data/limpio/personas.rds")
p <- base[!is.na(base$n_canciones), ]
rasgos <- c("acousticness","danceability","energy","instrumentalness","liveness",
            "loudness","speechiness","tempo","valence")
es <- c("Acusticidad","Bailabilidad","Energía","Instrumentalidad","En vivo",
        "Volumen (dB)","Habla","Tempo (BPM)","Valencia")
names(es) <- rasgos
tabla <- function(d, nombre) { write.csv(d, file.path("out/tablas", paste0(nombre, ".csv")), row.names = FALSE)
  cat("\n=== ", nombre, " ===\n"); print(d, row.names = FALSE) }
figura <- function(g, nombre, w = 9, h = 6) ggsave(file.path("out/figuras", paste0(nombre, ".png")),
                                                  g + theme_minimal(base_size = 15), width = w, height = h, dpi = 300, bg = "white")
asim <- function(x) { x <- x[!is.na(x)]; mean((x - mean(x))^3) / sd(x)^3 }

# 1. Calidad
tabla(data.frame(fuente = c("ReccoBeats (audio)","Deezer","MusicBrainz (género)","Idioma (IA + revisión)"),
  pct_completo = round(100 * c(mean(!is.na(canciones$energy)), mean(!is.na(canciones$popularidad)),
                               mean(!is.na(canciones$genero)), mean(!is.na(canciones$idioma))), 1)), "completitud")
rep <- tapply(canciones$codigo, canciones$spotify_id, \(x) length(unique(x)))
tabla(data.frame(filas = nrow(canciones), unicas = length(rep), en_2_o_mas_personas = sum(rep > 1)), "repetidas")

# 2. Univariada
tabla(do.call(rbind, lapply(rasgos, \(r) { x <- canciones[[r]]
  data.frame(rasgo = es[r], n = sum(!is.na(x)), media = mean(x, na.rm = TRUE), mediana = median(x, na.rm = TRUE),
             de = sd(x, na.rm = TRUE), ric = IQR(x, na.rm = TRUE), asimetria = asim(x),
             atipicos = length(boxplot.stats(x)$out)) })), "univariada_audio")
largo <- do.call(rbind, lapply(rasgos, \(r) data.frame(rasgo = unname(es[r]), valor = canciones[[r]])))
figura(ggplot(largo, aes(valor)) + geom_histogram(bins = 30, fill = "#1DB954") + facet_wrap(~rasgo, scales = "free") +
  labs(x = NULL, y = "Canciones"), "hist_audio", 12, 9)
figura(ggplot(largo, aes(x = "", y = valor)) + geom_boxplot(fill = "#1DB954") + facet_wrap(~rasgo, scales = "free") +
  labs(x = NULL, y = NULL), "cajas_audio", 12, 9)
vars <- c("sexo","estrato","educacion","educacion_padres","ocupacion","ingreso","zona","municipio",
          "transporte_publico","cuenta","horas","instrumento")
frec <- do.call(rbind, lapply(vars, \(v) { t <- table(as.character(base[[v]]), useNA = "ifany")
  data.frame(variable = v, categoria = names(t), n = as.vector(t), pct = round(100 * as.vector(t) / nrow(base), 1)) }))
frec$categoria[is.na(frec$categoria)] <- "Sin respuesta"
tabla(frec, "frecuencias")
figura(ggplot(frec[frec$variable != "municipio", ], aes(n, categoria)) + geom_col(fill = "#1DB954") +
  facet_wrap(~variable, scales = "free_y") + labs(x = "Personas", y = NULL), "barras_encuesta", 13, 9)

tabla(as.data.frame(table(cuenta = base$cuenta, estrato = base$estrato)), "contingencia_cuenta_estrato")

# 3. Variabilidad dentro y entre personas
icc <- do.call(rbind, lapply(rasgos, function(r) {
  d <- canciones[!is.na(canciones[[r]]), ]; g <- factor(d$codigo)
  a <- anova(lm(d[[r]] ~ g)); ni <- as.vector(table(g))
  n0 <- (sum(ni) - sum(ni^2) / sum(ni)) / (length(ni) - 1)
  msb <- a[1, "Mean Sq"]; msw <- a[2, "Mean Sq"]
  i <- max(0, (msb - msw) / (msb + (n0 - 1) * msw))
  sb <- function(k) k * i / (1 + (k - 1) * i)
  data.frame(rasgo = es[r], de_intra = sqrt(msw), de_entre = sd(tapply(d[[r]], g, mean)),
             icc = i, fiab_30 = sb(30), fiab_50 = sb(50)) }))
tabla(icc, "icc")
figura(ggplot(icc, aes(icc, reorder(rasgo, icc))) + geom_col(fill = "#1DB954") +
  labs(x = "Correlación intraclase (ICC)", y = NULL), "icc")
con50 <- names(which(table(canciones$codigo) == 50))
tabla(do.call(rbind, lapply(rasgos, \(r) {
  m <- sapply(con50, \(k) { x <- canciones[[r]][canciones$codigo == k]
    c(mean(x[1:30], na.rm = TRUE), mean(x, na.rm = TRUE)) })
  data.frame(rasgo = es[r], personas = ncol(m), correlacion = cor(m[1, ], m[2, ]),
             dif_abs_media = mean(abs(m[1, ] - m[2, ]))) })), "primeras30_vs_50")

# 4. Bivariadas (nivel persona)
rho <- function(x, y) { ok <- !is.na(x) & !is.na(y)
  t <- suppressWarnings(cor.test(as.numeric(x[ok]), y[ok], method = "spearman"))
  data.frame(rho = unname(t$estimate), p = t$p.value, n = sum(ok)) }
tabla(do.call(rbind, lapply(c("edad","estrato","educacion_padres","ingreso","educacion","horas"), \(v)
  do.call(rbind, lapply(c(rasgos, "popularidad","antiguedad","prop_explicitas","artistas_distintos","shannon_generos"), \(r) {
    y <- if (r %in% rasgos) p[[paste0(r, ".media")]] else p[[r]]
    cbind(variable = v, metrica = r, rho(p[[v]], y)) })))), "spearman")
por_grupo <- function(v, r) do.call(rbind, lapply(split(p[[paste0(r, ".media")]], p[[v]]), \(x)
  data.frame(n = length(x), media = mean(x), mediana = median(x), ric = IQR(x)))) |>
  (\(d) cbind(variable = v, rasgo = es[r], grupo = rownames(d), d))()
tabla(do.call(rbind, lapply(c("ocupacion","instrumento","transporte_publico","sexo","zona","cuenta"), \(v)
  do.call(rbind, lapply(rasgos, \(r) por_grupo(v, r))))), "por_grupo")

disp <- function(r) figura(ggplot(p, aes(edad, .data[[paste0(r, ".media")]])) + geom_point(size = 3, color = "#1DB954") +
  geom_smooth(method = "lm", se = FALSE, color = "grey40") + labs(x = "Edad", y = paste(es[r], "media")), paste0("edad_", r))
disp("energy"); disp("danceability")
caja <- function(v, r, etiqueta) figura(ggplot(p, aes(.data[[v]], .data[[paste0(r, ".media")]])) +
  geom_boxplot(outlier.shape = NA) + geom_jitter(width = 0.1, size = 2.5, color = "#1DB954") +
  labs(x = etiqueta, y = paste(es[r], "media")), paste0(v, "_", r))
caja("ocupacion", "valence", "Ocupación")
caja("educacion_padres", "acousticness", "Nivel educativo de los padres")
caja("educacion_padres", "instrumentalness", "Nivel educativo de los padres")
caja("instrumento", "instrumentalness", "¿Toca un instrumento?")
caja("transporte_publico", "energy", "¿Usa transporte público?")

# 5. Multivariada: ACP y cluster sobre las medias por persona
m <- as.matrix(p[, paste0(rasgos, ".media")]); rownames(m) <- p$codigo; colnames(m) <- es
acp <- prcomp(m, scale. = TRUE)
grupos <- cutree(hclust(dist(scale(m)), method = "ward.D2"), 3)
var_exp <- round(100 * acp$sdev^2 / sum(acp$sdev^2), 1)
pts <- data.frame(acp$x[, 1:2], codigo = p$codigo, grupo = factor(grupos))
fl <- data.frame(acp$rotation[, 1:2] * 3.5, rasgo = es)
figura(ggplot(pts, aes(PC1, PC2)) + geom_point(aes(color = grupo), size = 3) +
  geom_text(aes(label = sub("G09-", "", codigo)), vjust = -0.8, size = 3) +
  geom_segment(data = fl, aes(x = 0, y = 0, xend = PC1, yend = PC2), arrow = arrow(length = unit(2, "mm")), color = "grey50") +
  geom_text(data = fl, aes(PC1 * 1.15, PC2 * 1.15, label = rasgo), color = "grey30") +
  labs(x = paste0("Componente 1 (", var_exp[1], "%)"), y = paste0("Componente 2 (", var_exp[2], "%)")), "acp", 11, 8)
tabla(data.frame(rasgo = es, acp$rotation[, 1:3]), "acp_cargas")
tabla(aggregate(as.data.frame(m), list(grupo = grupos), mean), "cluster_perfiles")
dist_c <- sqrt(rowSums(scale(m)^2))
tabla(head(data.frame(codigo = p$codigo, distancia = dist_c)[order(-dist_c), ], 3), "personas_atipicas")
message("LISTO: revisar out/")
