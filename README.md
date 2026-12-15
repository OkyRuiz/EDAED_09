# EDAED_G09 - ¿Cómo me caracteriza mi música preferida?

## Cómo reproducir
Abrir esta carpeta en Positron o RStudio. Paquetes: `install.packages(c("httr2","jsonlite","ggplot2"))`

| Guion | Qué hace | Internet |
|---|---|---|
| R/01_recolectar.R | Lee las listas y consulta las APIs; guarda data/raw/ | Sí (no hace falta repetirlo) |
| R/02_limpiar.R | Une y limpia: data/limpio/ | No |
| R/03_analisis.R | Tablas y figuras: out/ | No |
| R/04_poster.R | Póster 90 x 120 cm: out/poster_G09.pdf | No |

Para reproducir las cifras del póster: correr 02, 03 y 04 en ese orden.

## Fuentes
- Spotify: solo el identificador de cada canción, leído de la página pública de inserción de cada lista (no es la API oficial).
- ReccoBeats: rasgos de audio. Deezer: popularidad (rank), fecha y contenido explícito. MusicBrainz: género y país del artista.
- Idioma: propuesta hecha con IA; el grupo revisó las 29 canciones clasificadas como "otro" y fijó el idioma de 27. Dos (Dead Can Dance) siguen como "otro" sin idioma verificado. El resto no se revisó una por una (data/idioma_para_llenar.csv).

## Declaración de uso de IA
Se usó Claude (Anthropic) para planear el trabajo, escribir y depurar el código en R, hacer el análisis y redactar un primer borrador del póster.
Verificado manualmente por el grupo: el idioma de las canciones clasificadas como "otro".

Repositorio del código: https://github.com/OkyRuiz/EDAED_09

## Datos
Por privacidad de los participantes, los datos no están en este repositorio; van en la entrega EDAED_G09.zip, que incluye data/raw y permite reproducir todo.
