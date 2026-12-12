#ORDENAMOS LOS DATOS PARA QUE SEAN PROCESABLES CON MAYOR FACILIDAD
library(tidyverse)
library(tidytext)
library(topicmodels)
library(stopwords)

carpeta_txt <- "C:/Users/usuario/Desktop/capitulo/textos"

archivos_txt <- list.files(
  path = carpeta_txt,
  pattern = "\\.txt$",
  full.names = TRUE
)

corpus_tbl <- tibble(
  id = as.character(tools::file_path_sans_ext(basename(archivos_txt))),
  texto = map_chr(archivos_txt, ~ read_file(.x, locale = locale(encoding = "UTF-8")))
)
base_datos <- read_csv(
  "C:/Users/usuario/Desktop/capitulo/bases/base-de-datos-captulo-maestria-LIMPIA.csv",
  locale = locale(encoding = "UTF-8")
)

# Revisá primero los nombres de columna con names(base_datos)
base_datos <- base_datos |>
  mutate(id = as.character(Numero))

corpus_meta <- corpus_tbl |>
  left_join(base_datos, by = "id") |>
  filter(!is.na("Autor 1"))
stop_es <- tibble(word = stopwords("es"))

tidy_corpus <- corpus_meta |>
  unnest_tokens(word, texto) |>
  filter(str_detect(word, "^[a-záéíóúüñ]+$")) |>
  anti_join(stop_es, by = "word")
# 1. Frecuencia absoluta y proporción por autor
freq_autor <- tidy_corpus |>
  count(`Autor 1`, word, sort = TRUE) |>
  group_by(`Autor 1`) |>
  mutate(proporcion = n / sum(n)) |>
  ungroup()

top_autor <- freq_autor |>
  group_by(`Autor 1`) |>
  slice_max(n, n = 10, with_ties = FALSE) |>
  ungroup()

ggplot(
  top_autor,
  aes(x = n, y = reorder_within(word, n, `Autor 1`), fill = `Autor 1`)
) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~ `Autor 1`, scales = "free") +
  scale_y_reordered() +
  labs(
    title = "Palabras más frecuentes por autor",
    x = "Frecuencia (n)",
    y = NULL
  ) +
  theme_minimal()

# 2. Términos distintivos (TF-IDF) por autor
tfidf_autor <- tidy_corpus |>
  count(`Autor 1`, word) |>
  bind_tf_idf(word, `Autor 1`, n) |>
  group_by(`Autor 1`) |>
  slice_max(tf_idf, n = 8, with_ties = FALSE) |>
  ungroup()
tfidf_autor <- tidy_corpus |>
  filter(!is.na(`Autor 1`), !is.na(word)) |>
  count(`Autor 1`, word, name = "n") |>
  filter(n > 0) |>
  bind_tf_idf(term = word, document =`Autor 1`, n = n) |>
  group_by(`Autor 1`) |>
  slice_max(tf_idf, n = 8, with_ties = FALSE) |>
  ungroup()
tfidf_autor <- tidy_corpus |>
  filter(!is.na(tfidf_autor <- tidy_corpus |>
  filter(!is.na(`Autor 1`)) |>
  count(`Autor 1`, word, name = "n") |>   
  bind_tf_idf(term = word, document =`Autor 1`, n = n) |>
  group_by(`Autor 1`) |>
  slice_max(tf_idf, n = 8, with_ties = FALSE) |>
  ungroup)) |>
  count(`Autor 1`, word, name = "n") |>   
  bind_tf_idf(term = word, document = `Autor 1`, n = n) |>
  group_by(`Autor 1`) |>
  slice_max(tf_idf, n = 8, with_ties = FALSE) |>
  ungroup()
tfidf_autor <- tidy_corpus |>
  filter(!is.na(tfidf_autor <- tidy_corpus |>
  filter(!is.na(`Autor 1`)) |>
  count(`Autor 1`, word, name = "n") |>   
  bind_tf_idf(term = word, document = `Autor 1`, n = n) |>
  group_by(`Autor 1`) |>
  slice_max(tf_idf, n = 8, with_ties = FALSE) |>
  ungroup())) |>
  count(`Autor 1`, word, name = "n") |>   
  bind_tf_idf(term = word, document = `Autor 1`, n = n) |>
  group_by(`Autor 1`) |>
  slice_max(tf_idf, n = 8, with_ties = FALSE) |>
  ungroup()
names(tidy_corpus)
library(tidyverse)
library(tidytext)

tfidf_autor <- tidy_corpus |>
  filter(!is.na(`Autor 1`), !is.na(word)) |>
  count(`Autor 1`, word, name = "n") |>
  filter(n > 0) |>
  bind_tf_idf(term = word, document = `Autor 1`, n = n) |>
  group_by(`Autor 1`) |>
  slice_max(tf_idf, n = 8, with_ties = FALSE) |>
  ungroup()
ggplot(
  tfidf_autor,
  aes(x = tf_idf, y = reorder_within(word, tf_idf, `Autor 1`), fill = `Autor 1`)
) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~ `Autor 1`, scales = "free") +
  scale_y_reordered() +
  labs(
    title = "Términos más distintivos (TF-IDF) por Autor 1",
    x = "TF-IDF",
    y = NULL
  ) +
  theme_minimal()
autores_con_datos <- tfidf_autor |>
  count(`Autor 1`) |>
  filter(n >= 5) |>
  pull(`Autor 1`)

tfidf_plot <- tfidf_autor |>
  filter(`Autor 1` %in% autores_con_datos)

ggplot(
  tfidf_plot,
  aes(x = tf_idf, y = reorder_within(word, tf_idf, `Autor 1`), fill = `Autor 1`)
) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~ `Autor 1`, scales = "free") +
  scale_y_reordered() +
  labs(
    title = "Términos más distintivos (TF-IDF) por Autor 1",
    x = "TF-IDF",
    y = NULL
  ) +
  theme_minimal()
nrow(tidy_corpus)
sum(!is.na(tidy_corpus$`Autor 1`))
nrow(tfidf_autor)
tfidf_autor <- tidy_corpus |>
  filter(!is.na(`Autor 1`), str_trim(`Autor 1`) != "", !is.na(word)) |>
  count(`Autor 1`, word, name = "n") |>
  filter(n > 0) |>
  bind_tf_idf(term = word, document = `Autor 1`, n = n) |>
  group_by(`Autor 1`) |>
  slice_max(tf_idf, n = 8, with_ties = FALSE) |>
  ungroup()

nrow(tfidf_autor)

if (nrow(tfidf_autor) > 0) {
  ggplot(
    tfidf_autor,
    aes(x = tf_idf, y = reorder_within(word, tf_idf, `Autor 1`), fill = `Autor 1`)
  ) +
    geom_col(show.legend = FALSE) +
    facet_wrap(~ `Autor 1`, scales = "free") +
    scale_y_reordered() +
    labs(
      title = "Términos más distintivos (TF-IDF) por Autor 1",
      x = "TF-IDF",
      y = NULL
    ) +
    theme_minimal()
} else {
  message("tfidf_autor tiene 0 filas: revisá el cruce de id entre corpus_tbl y base_datos.")
}

head(corpus_tbl$id, 10)
head(base_datos$id, 10)
head(base_datos$Numero, 10)

# Ver cuántos id coinciden exactamente hoy
intersect(corpus_tbl$id, base_datos$id) |> length()
ibrary(tidyverse)
library(tidytext)
library(topicmodels)
library(stopwords)

corpus_tbl <- corpus_tbl |>
  mutate(clave = str_extract(tolower(str_trim(as.character(id))), "\\d+"))

base_datos <- base_datos |>
  mutate(clave = str_extract(str_trim(as.character(Numero)), "\\d+"))

# Comprobar coincidencias (debe ser mayor que 0)
intersect(corpus_tbl$clave, base_datos$clave) |> length()
stop_es <- tibble(word = stopwords("es"))

tidy_corpus <- corpus_tbl |>
  left_join(base_datos, by = "clave") |>
  filter(!is.na(`Autor 1`), str_trim(`Autor 1`) != "") |>
  unnest_tokens(word, texto) |>
  filter(str_detect(word, "^[a-záéíóúüñ]+$")) |>
  anti_join(stop_es, by = "word")

# Verificar cuántas filas con autor válido quedaron
nrow(tidy_corpus)

# TF-IDF por Autor 1
tfidf_autor <- tidy_corpus |>
  count(`Autor 1`, word, name = "n") |>
  filter(n > 0) |>
  bind_tf_idf(term = word, document = `Autor 1`, n = n) |>
  group_by(`Autor 1`) |>
  slice_max(tf_idf, n = 8, with_ties = FALSE) |>
  ungroup()

nrow(tfidf_autor)
ggplot(
  tfidf_autor,
  aes(x = tf_idf, y = reorder_within(word, tf_idf, `Autor 1`), fill = `Autor 1`)
) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~ `Autor 1`, scales = "free") +
  scale_y_reordered() +
  labs(
    title = "Términos más distintivos (TF-IDF) por Autor 1",
    x = "TF-IDF",
    y = NULL
  ) +
  theme_minimal()
g <- ggplot(
  tfidf_plot,
  aes(x = tf_idf, y = word_limpia, fill = autor_corto)
) +
  geom_col(show.legend = FALSE, width = 0.7) +
  facet_wrap(~ autor_corto, scales = "free", ncol = 2) +
  scale_y_reordered() +
  scale_x_continuous(breaks = scales::breaks_pretty(n = 3)) +
  labs(
    title = "Términos más distintivos (TF-IDF) por autor",
    subtitle = "Top 5 términos por TF-IDF",
    x = "TF-IDF",
    y = NULL
  ) +
  theme_minimal(base_size = 11) +
  theme(
    strip.text = element_text(size = 9, face = "bold"),
    axis.text.y = element_text(size = 8.5),
    axis.text.x = element_text(size = 7.5),
    panel.spacing = unit(1, "lines"),
    plot.title = element_text(face = "bold")
  )

print(g)
library(tidyverse)
library(tidytext)

# Tomamos, por ejemplo, los primeros 6 autores con datos
autores_grupo1 <- tfidf_autor |>
  distinct(`Autor 1`) |>
  slice_head(n = 6) |>
  pull(`Autor 1`)

tfidf_plot <- tfidf_autor |>
  filter(`Autor 1` %in% autores_grupo1) |>
  group_by(`Autor 1`) |>
  slice_max(tf_idf, n = 5, with_ties = FALSE) |>
  ungroup() |>
  mutate(
    # Recorta nombres de autor muy largos en el título de cada panel
    autor_corto = str_trunc(`Autor 1`, width = 22),
    word_limpia = reorder_within(word, tf_idf, autor_corto)
  )
g <- ggplot(
  tfidf_plot,
  aes(x = tf_idf, y = word_limpia, fill = autor_corto)
) +
  geom_col(show.legend = FALSE, width = 0.7) +
  facet_wrap(~ autor_corto, scales = "free", ncol = 2) +
  scale_y_reordered() +
  scale_x_continuous(breaks = scales::breaks_pretty(n = 3)) +
  labs(
    title = "Términos más distintivos (TF-IDF) por autor",
    subtitle = "Top 5 términos por TF-IDF",
    x = "TF-IDF",
    y = NULL
  ) +
  theme_minimal(base_size = 11) +
  theme(
    strip.text = element_text(size = 9, face = "bold"),
    axis.text.y = element_text(size = 8.5),
    axis.text.x = element_text(size = 7.5),
    panel.spacing = unit(1, "lines"),
    plot.title = element_text(face = "bold")
  )

print(g)
ggsave(
  filename = "tfidf_por_autor.png",
  plot = g,
  width = 10,
  height = 8,
  dpi = 300
)
library(tidyverse)
library(tidytext)

# 1. Filtrar excluyendo el registro 59
tidy_sin_59 <- tidy_corpus |>
  filter(
    clave != "59",
    as.character(Numero) != "59",
    !is.na(`Autor 1`),
    str_trim(`Autor 1`) != "",
    !is.na(word)
  )

# 2. Calcular TF-IDF por Autor 1 (top 5 términos por autor para mayor legibilidad)
tfidf_autor <- tidy_sin_59 |>
  count(`Autor 1`, word, name = "n") |>
  filter(n > 0) |>
  bind_tf_idf(term = word, document = `Autor 1`, n = n) |>
  group_by(`Autor 1`) |>
  slice_max(tf_idf, n = 5, with_ties = FALSE) |>
  ungroup() |>
  mutate(
    autor_corto = str_trunc(as.character(`Autor 1`), width = 24),
    word_limpia = reorder_within(word, tf_idf, autor_corto)
  )

# Verificar cuántos autores únicos quedaron (deberían ser ~32)
n_distinct(tfidf_autor$`Autor 1`)
library(tidyverse)
library(tidytext)

tidy_sin_59 <- tidy_corpus |>
  filter(
    clave != "59",
    as.character(Numero) != "59",
    !is.na(`Autor 1`),
    str_trim(`Autor 1`) != "",
    !is.na(word)
  )

tfidf_autor <- tidy_sin_59 |>
  count(`Autor 1`, word, name = "n") |>
  filter(n > 0) |>
  bind_tf_idf(term = word, document = `Autor 1`, n = n) |>
  group_by(`Autor 1`) |>
  slice_max(tf_idf, n = 5, with_ties = FALSE) |>
  ungroup() |>
  mutate(
    autor_corto = str_trunc(as.character(`Autor 1`), width = 24),
    word_limpia = reorder_within(word, tf_idf, autor_corto)
  )

# Confirmar que son 30 autores
n_distinct(tfidf_autor$`Autor 1`)
todos_autores <- sort(unique(tfidf_autor$`Autor 1`))

# 30 autores / 6 por tanda = 5 grupos exactos de 6
tandas_autores <- split(todos_autores, ceiling(seq_along(todos_autores) / 6))

for (i in seq_along(tandas_autores)) {
  autores_actuales <- tandas_autores[[i]]
  
  datos_tanda <- tfidf_autor |>
    filter(`Autor 1` %in% autores_actuales)
  
  g <- ggplot(
    datos_tanda,
    aes(x = tf_idf, y = word_limpia, fill = autor_corto)
  ) +
    geom_col(show.legend = FALSE, width = 0.7) +
    facet_wrap(~ autor_corto, scales = "free", ncol = 2) +
    scale_y_reordered() +
    scale_x_continuous(breaks = scales::breaks_pretty(n = 3)) +
    labs(
      title = paste0("Términos más distintivos (TF-IDF) — Grupo ", i, " de ", length(tandas_autores)),
      subtitle = "30 autores (sin N° 59) | 6 autores por gráfico | Top 5 términos",
      x = "TF-IDF",
      y = NULL
    ) +
    theme_minimal(base_size = 11) +
    theme(
      strip.text = element_text(size = 9.5, face = "bold"),
      axis.text.y = element_text(size = 9),
      axis.text.x = element_text(size = 7.5),
      panel.spacing = unit(1.1, "lines"),
      plot.title = element_text(face = "bold")
    )
  
  print(g)
  
  ggsave(
    filename = paste0("tfidf_tanda_", i, ".png"),
    plot = g,
    width = 10,
    height = 8,
    dpi = 300
  )
}
list.files(pattern = "^tfidf_tanda_.*\\.png$")

library(tidyverse)
library(tidytext)

# Carpeta para guardar los 30 gráficos individuales
carpeta_autores <- file.path(getwd(), "tfidf_por_autor_individual")
dir.create(carpeta_autores, showWarnings = FALSE)

# Calcular TF-IDF para los 30 autores (sin el N° 59)
tfidf_30 <- tidy_sin_59 |>
  count(`Autor 1`, word, name = "n") |>
  filter(n > 0) |>
  bind_tf_idf(term = word, document = `Autor 1`, n = n)

autores_30 <- sort(unique(tfidf_30$`Autor 1`))
length(autores_30) # Confirmar que son 30

for (autor_actual in autores_30) {
  datos_autor <- tfidf_30 |>
    filter(`Autor 1` == autor_actual) |>
    slice_max(tf_idf, n = 10, with_ties = FALSE)
  
  # Nombre de archivo seguro (sin espacios, tildes raras ni símbolos)
  nombre_limpio <- autor_actual |>
    stringi::stri_trans_general("Latin-ASCII") |>
    str_to_lower() |>
    str_replace_all("[^a-z0-9]+", "_") |>
    str_remove_all("^_|_$")
  
  g_autor <- ggplot(
    datos_autor,
    aes(x = tf_idf, y = fct_reorder(word, tf_idf))
  ) +
    geom_col(fill = "#2b5c8f", width = 0.68) +
    scale_x_continuous(breaks = scales::breaks_pretty(n = 4)) +
    labs(
      title = paste("Términos distintivos (TF-IDF):", autor_actual),
      subtitle = "Top 10 términos | Corpus sin N° 59",
      x = "TF-IDF",
      y = NULL
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold", size = 13),
      axis.text.y = element_text(size = 10),
      axis.text.x = element_text(size = 9)
    )
  
  ggsave(
    filename = file.path(carpeta_autores, paste0("tfidf_", nombre_limpio, ".png")),
    plot = g_autor,
    width = 8,
    height = 5.5,
    dpi = 300
  )
}

# Ver cuántos PNG se crearon (deberían ser 30)
length(list.files(carpeta_autores, pattern = "\\.png$"))
#ahora que ya se tiene el indice tif-idf por autores, de forma individial y en grupo se pasara al analisis temático
#para esto se instala el paquete topicmodels
install.packages("topicmodels")
library(topicmodels)

# 1. Preparar conteos por documento (clave) y palabra (excluyendo N° 59)
conteos_doc <- tidy_sin_59 |>
  count(clave, word, name = "n") |>
  filter(n > 0)

# 2. Convertir a DocumentTermMatrix
dtm_corpus <- conteos_doc |>
  cast_dtm(document = clave, term = word, value = n)

# Verificar dimensiones (documentos x términos)
dim(dtm_corpus)
set.seed(1234)
lda_directo <- LDA(dtm_corpus, k = 4, control = list(seed = 1234))

# 2. Top 8 términos por tema (beta) 
beta_directo <- tidy(lda_directo, matrix = "beta") |>
  group_by(topic) |>
  slice_max(beta, n = 8, with_ties = FALSE) |>
  ungroup() |>
  mutate(
    tema_label = paste("Tema", topic),
    term_orden = reorder_within(term, beta, tema_label)
  )

ggplot(
  beta_directo,
  aes(x = beta, y = term_orden, fill = tema_label)
) +
  geom_col(show.legend = FALSE, width = 0.7) +
  facet_wrap(~ tema_label, scales = "free", ncol = 2) +
  scale_y_reordered() +
  scale_x_continuous(breaks = scales::breaks_pretty(n = 3)) +
  labs(
    title = "LDA directo (vocabulario completo): términos más probables",
    subtitle = "58 documentos | 32.662 términos | k = 4",
    x = "Beta",
    y = NULL
  ) +
  theme_minimal(base_size = 11) +
  theme(
    strip.text = element_text(face = "bold"),
    panel.spacing = unit(1, "lines")
  )
frec_por_doc <- conteos_doc |>
  group_by(word) |>
  summarise(n_docs = n_distinct(clave), .groups = "drop")

palabras_estables <- frec_por_doc |>
  filter(n_docs >= 2) |>
  pull(word)

dtm_filtrada <- conteos_doc |>
  filter(word %in% palabras_estables) |>
  cast_dtm(document = clave, term = word, value = n)

# Ver cuánto se reduce el vocabulario
dim(dtm_filtrada)
set.seed(1234)
lda_filtrado <- LDA(dtm_filtrada, k = 4, control = list(seed = 1234))

# 3. Top 8 términos por tema (beta) — prueba filtrada
beta_filtrado <- tidy(lda_filtrado, matrix = "beta") |>
  group_by(topic) |>
  slice_max(beta, n = 8, with_ties = FALSE) |>
  ungroup() |>
  mutate(
    tema_label = paste("Tema", topic),
    term_orden = reorder_within(term, beta, tema_label)
  )

ggplot(
  beta_filtrado,
  aes(x = beta, y = term_orden, fill = tema_label)
) +
  geom_col(show.legend = FALSE, width = 0.7) +
  facet_wrap(~ tema_label, scales = "free", ncol = 2) +
  scale_y_reordered() +
  scale_x_continuous(breaks = scales::breaks_pretty(n = 3)) +
  labs(
    title = "LDA filtrado (términos en >= 2 docs): términos más probables",
    subtitle = paste0("58 documentos | ", nTerms(dtm_filtrada), " términos | k = 4"),
    x = "Beta",
    y = NULL
  ) +
  theme_minimal(base_size = 11) +
  theme(
    strip.text = element_text(face = "bold"),
    panel.spacing = unit(1, "lines")
  )
# Ver dimensiones (documentos x términos)
dim(dtm_filtrada)

# Ajustar LDA sobre dtm_filtrada con el mismo k y semilla
set.seed(1234)
lda_filtrado <- LDA(dtm_filtrada, k = 4, control = list(seed = 1234))

# Top 8 términos por tema (beta) — prueba filtrada
beta_filtrado <- tidy(lda_filtrado, matrix = "beta") |>
  group_by(topic) |>
  slice_max(beta, n = 8, with_ties = FALSE) |>
  ungroup() |>
  mutate(
    tema_label = paste("Tema", topic),
    term_orden = reorder_within(term, beta, tema_label)
  )

ggplot(
  beta_filtrado,
  aes(x = beta, y = term_orden, fill = tema_label)
) +
  geom_col(show.legend = FALSE, width = 0.7) +
  facet_wrap(~ tema_label, scales = "free", ncol = 2) +
  scale_y_reordered() +
  scale_x_continuous(breaks = scales::breaks_pretty(n = 3)) +
  labs(
    title = "LDA filtrado (términos en >= 2 docs): términos más probables",
    subtitle = paste0("58 documentos | ", ncol(dtm_filtrada), " términos | k = 4"),
    x = "Beta",
    y = NULL
  ) +
  theme_minimal(base_size = 11) +
  theme(
    strip.text = element_text(face = "bold"),
    panel.spacing = unit(1, "lines")
  )
datos_contraste_plot <- contraste_autores |>
  mutate(
    autor_corto = str_trunc(as.character(`Autor 1`), 26),
    autor_orden = fct_reorder(autor_corto, gamma_fil),
    estado_tema = if_else(mismo_tema, "Mismo tema", "Cambió de tema")
  ) |>
  pivot_longer(
    cols = c(gamma_dir, gamma_fil),
    names_to = "modelo",
    values_to = "gamma"
  ) |>
  mutate(
    modelo_label = if_else(
      modelo == "gamma_dir",
      "Directo (todo el vocabulario)",
      "Filtrado (>= 2 documentos)"
    )
  )

g_contraste_autor <- ggplot(
  datos_contraste_plot,
  aes(x = gamma, y = autor_orden)
) +
  geom_line(aes(group = autor_orden), color = "gray65", linewidth = 0.8) +
  geom_point(aes(color = modelo_label, shape = estado_tema), size = 2.8) +
  scale_color_manual(
    values = c(
      "Directo (todo el vocabulario)" = "#d95f02",
      "Filtrado (>= 2 documentos)" = "#1b9e77"
    ),
    name = "Modelo LDA"
  ) +
  scale_shape_manual(
    values = c("Mismo tema" = 16, "Cambió de tema" = 17),
    name = "Tema dominante"
  ) +
  labs(
    title = "Comparación de peso temático (gamma) por Autor 1",
    subtitle = "30 autores (sin N° 59) | Directo vs. Filtrado (>= 2 documentos)",
    x = "Gamma promedio del tema dominante",
    y = NULL
  ) +
  theme_minimal(base_size = 11) +
  theme(
    axis.text.y = element_text(size = 8.5),
    legend.position = "bottom",
    legend.box = "vertical",
    plot.title = element_text(face = "bold")
  )

print(g_contraste_autor)

ggsave(
  filename = "comparacion_lda_autores.png",
  plot = g_contraste_autor,
  width = 9.5,
  height = 8.5,
  dpi = 300
)
beta_plot <- bind_rows(
  tidy(lda_directo, matrix = "beta") |>
    group_by(topic) |>
    slice_max(beta, n = 6, with_ties = FALSE) |>
    mutate(modelo = "Directo") |>
    ungroup(),
  tidy(lda_filtrado, matrix = "beta") |>
    group_by(topic) |>
    slice_max(beta, n = 6, with_ties = FALSE) |>
    mutate(modelo = "Filtrado (>=2 docs)") |>
    ungroup()
) |>
  mutate(
    panel_id = paste0("Tema ", topic, " — ", modelo),
    term_orden = reorder_within(term, beta, panel_id)
  )

g_beta_comp <- ggplot(
  beta_plot,
  aes(x = beta, y = term_orden, fill = modelo)
) +
  geom_col(show.legend = FALSE, width = 0.7) +
  facet_wrap(~ panel_id, scales = "free", ncol = 2) +
  scale_y_reordered() +
  scale_x_continuous(breaks = scales::breaks_pretty(n = 3)) +
  labs(
    title = "Comparación de términos más probables (beta): Directo vs. Filtrado",
    subtitle = "Top 6 términos por tema y modelo (k = 4, sin N° 59)",
    x = "Beta",
    y = NULL
  ) +
  theme_minimal(base_size = 10.5) +
  theme(
    strip.text = element_text(face = "bold", size = 9),
    axis.text.y = element_text(size = 8.5),
    axis.text.x = element_text(size = 7.5),
    panel.spacing = unit(0.9, "lines"),
    plot.title = element_text(face = "bold")
  )

print(g_beta_comp)

ggsave(
  filename = "comparacion_lda_beta.png",
  plot = g_beta_comp,
  width = 10,
  height = 9,
  dpi = 300
)
beta_plot_ajustado <- bind_rows(
  tidy(lda_directo, matrix = "beta") |>
    group_by(topic) |>
    slice_max(beta, n = 5, with_ties = FALSE) |>
    mutate(modelo = "Directo") |>
    ungroup(),
  tidy(lda_filtrado, matrix = "beta") |>
    group_by(topic) |>
    slice_max(beta, n = 5, with_ties = FALSE) |>
    mutate(modelo = "Filtrado (>=2 docs)") |>
    ungroup()
) |>
  mutate(
    # Ordenamos por modelo y tema para comparar filas o columnas con claridad
    panel_id = paste0(modelo, " | Tema ", topic),
    term_orden = reorder_within(term, beta, panel_id)
  )

g_beta_ajustado <- ggplot(
  beta_plot_ajustado,
  aes(x = beta, y = term_orden, fill = modelo)
) +
  geom_col(show.legend = FALSE, width = 0.68) +
  facet_wrap(~ panel_id, scales = "free", ncol = 4) +
  scale_y_reordered() +
  scale_x_continuous(
    breaks = scales::breaks_pretty(n = 2),
    labels = scales::label_number(accuracy = 0.001)
  ) +
  labs(
    title = "Términos más probables (beta) por tema: Directo vs. Filtrado",
    subtitle = "Top 5 términos por panel | k = 4 | 30 autores (sin N° 59)",
    x = "Beta",
    y = NULL
  ) +
  theme_minimal(base_size = 10) +
  theme(
    strip.text = element_text(face = "bold", size = 8.5),
    axis.text.y = element_text(size = 8.5),
    axis.text.x = element_text(size = 7),
    panel.spacing.x = unit(1.2, "lines"),
    panel.spacing.y = unit(1.1, "lines"),
    plot.title = element_text(face = "bold", size = 12)
  )

print(g_beta_ajustado)

ggsave(
  filename = "comparacion_lda_beta_ajustado.png",
  plot = g_beta_ajustado,
  width = 13,
  height = 6.5,
  dpi = 300
)
meta_docs <- tidy_sin_59 |>
  distinct(clave, Numero, `Autor 1`, Editorial, mes_y_año_de_la_revista)

# 1. Matriz de gamma promedio por Autor 1 y tema (modelo filtrado)
gamma_autores_long <- tidy(lda_filtrado, matrix = "gamma") |>
  left_join(meta_docs, by = c("document" = "clave")) |>
  filter(!is.na(`Autor 1`), str_trim(`Autor 1`) != "") |>
  group_by(`Autor 1`, topic) |>
  summarise(gamma_medio = mean(gamma, na.rm = TRUE), .groups = "drop")

# 2. Pasar a formato ancho para calcular similitud entre autores
gamma_mat <- gamma_autores_long |>
  pivot_wider(
    names_from = topic,
    values_from = gamma_medio,
    names_prefix = "Tema_",
    values_fill = 0
  ) |>
  column_to_rownames("Autor 1")

# Ordenar autores según similitud de perfil temático (clustering jerárquico)
dist_autores <- dist(gamma_mat, method = "euclidean")
hc_autores <- hclust(dist_autores, method = "ward.D2")
orden_autores <- hc_autores$labels[hc_autores$order]

# 3. Preparar tabla ordenada para graficar el contraste entre los 30 autores
gamma_contraste_plot <- gamma_autores_long |>
  mutate(
    autor_corto = str_trunc(as.character(`Autor 1`), 28),
    autor_orden = factor(
      `Autor 1`,
      levels = orden_autores,
      labels = str_trunc(orden_autores, 28)
    ),
    tema_label = paste("Tema", topic)
  )

g_contraste_entre_autores <- ggplot(
  gamma_contraste_plot,
  aes(x = tema_label, y = autor_orden, fill = gamma_medio)
) +
  geom_tile(color = "white", linewidth = 0.6) +
  geom_text(
    aes(label = sprintf("%.2f", gamma_medio)),
    size = 2.6,
    color = if_else(gamma_contraste_plot$gamma_medio > 0.45, "white", "gray15")
  ) +
  scale_fill_gradient(
    low = "#f2f6fa",
    high = "#1b4f72",
    limits = c(0, 1),
    name = "Gamma\npromedio"
  ) +
  labs(
    title = "Contraste temático entre los 30 autores (LDA filtrado, k = 4)",
    subtitle = "Autores ordenados por similitud en su distribución de temas | Sin N° 59",
    x = "Tema",
    y = NULL
  ) +
  theme_minimal(base_size = 10.5) +
  theme(
    axis.text.x = element_text(face = "bold", size = 9.5),
    axis.text.y = element_text(size = 8.5),
    panel.grid = element_blank(),
    plot.title = element_text(face = "bold", size = 12)
  )

print(g_contraste_entre_autores)

ggsave(
  filename = "contraste_30_autores_lda.png",
  plot = g_contraste_entre_autores,
  width = 8.5,
  height = 9.5,
  dpi = 300
)
library(tidyverse)
library(tidytext)

# 1. Detectar automáticamente la columna del título de la revista en tidy_sin_59
cols_disponibles <- names(tidy_sin_59)
candidatas_rev <- cols_disponibles[
  str_detect(
    stringi::stri_trans_general(tolower(cols_disponibles), "Latin-ASCII"),
    "titu|revist|publicacion"
  )
]

# Priorizar `Tìtulos` si existe, o usar la primera candidata encontrada
col_revista <- if ("Tìtulos" %in% cols_disponibles) {
  "Tìtulos"
} else if (length(candidatas_rev) > 0) {
  candidatas_rev[1]
} else {
  stop("No se encontró columna de título de revista. Revisá names(tidy_sin_59).")
}

cat("Usando columna de revista:", col_revista, "\n")

# 2. Preparar tabla limpia por revista (excluyendo N° 59)
tidy_revista <- tidy_sin_59 |>
  mutate(revista = str_squish(as.character(.data[[col_revista]]))) |>
  filter(!is.na(revista), revista != "", revista != "NA")

# Ver cuántas revistas únicas hay y cuántos documentos por revista
tidy_revista |>
  distinct(clave, revista) |>
  count(revista, sort = TRUE, name = "n_documentos") |>
  print(n = Inf)

# 3. Calcular TF-IDF por título de revista
tfidf_revista <- tidy_revista |>
  count(revista, word, name = "n") |>
  filter(n > 0) |>
  bind_tf_idf(term = word, document = revista, n = n)
carpeta_revistas <- file.path(getwd(), "tfidf_por_revista")
dir.create(carpeta_revistas, showWarnings = FALSE)

revistas_unicas <- sort(unique(tfidf_revista$revista))
tandas_revistas <- split(revistas_unicas, ceiling(seq_along(revistas_unicas) / 6))

for (i in seq_along(tandas_revistas)) {
  rev_actuales <- tandas_revistas[[i]]
  
  datos_rev <- tfidf_revista |>
    filter(revista %in% rev_actuales) |>
    group_by(revista) |>
    slice_max(tf_idf, n = 6, with_ties = FALSE) |>
    ungroup() |>
    mutate(
      revista_corta = str_trunc(revista, width = 32),
      word_orden = reorder_within(word, tf_idf, revista_corta)
    )
  
  g_rev <- ggplot(
    datos_rev,
    aes(x = tf_idf, y = word_orden, fill = revista_corta)
  ) +
    geom_col(show.legend = FALSE, width = 0.7) +
    facet_wrap(~ revista_corta, scales = "free", ncol = 2) +
    scale_y_reordered() +
    scale_x_continuous(
      breaks = scales::breaks_pretty(n = 3),
      labels = scales::label_number(accuracy = 0.0001)
    ) +
    labs(
      title = paste0("Términos distintivos (TF-IDF) por revista — Grupo ", i, " de ", length(tandas_revistas)),
      subtitle = "Top 6 términos por título de revista | Sin N° 59",
      x = "TF-IDF",
      y = NULL
    ) +
    theme_minimal(base_size = 10.5) +
    theme(
      strip.text = element_text(face = "bold", size = 9),
      axis.text.y = element_text(size = 8.5),
      axis.text.x = element_text(size = 7.5),
      panel.spacing = unit(1.1, "lines"),
      plot.title = element_text(face = "bold")
    )
  
  print(g_rev)
  
  ggsave(
    filename = file.path(textos, paste0("tfidf_revista_grupo_", i, ".png")),
    plot = g_rev,
    width = 11,
    height = 8,
    dpi = 300
  )
}
setwd()
getwd()
setwd("C:/Users/usuario/Desktop/capitulo/textos")
library(tidyverse)
library(tidytext)

# 1. Detectar automáticamente la columna del título de la revista en tidy_sin_59
cols_disponibles <- names(tidy_sin_59)
candidatas_rev <- cols_disponibles[
  str_detect(
    stringi::stri_trans_general(tolower(cols_disponibles), "Latin-ASCII"),
    "titu|revist|publicacion"
  )
]

# Priorizar `Tìtulos` si existe, o usar la primera candidata encontrada
col_revista <- if ("Tìtulos" %in% cols_disponibles) {
  "Tìtulos"
} else if (length(candidatas_rev) > 0) {
  candidatas_rev[1]
} else {
  stop("No se encontró columna de título de revista. Revisá names(tidy_sin_59).")
}

cat("Usando columna de revista:", col_revista, "\n")

# 2. Preparar tabla limpia por revista (excluyendo N° 59)
tidy_revista <- tidy_sin_59 |>
  mutate(revista = str_squish(as.character(.data[[col_revista]]))) |>
  filter(!is.na(revista), revista != "", revista != "NA")

# Ver cuántas revistas únicas hay y cuántos documentos por revista
tidy_revista |>
  distinct(clave, revista) |>
  count(revista, sort = TRUE, name = "n_documentos") |>
  print(n = Inf)

# 3. Calcular TF-IDF por título de revista
tfidf_revista <- tidy_revista |>
  count(revista, word, name = "n") |>
  filter(n > 0) |>
  bind_tf_idf(term = word, document = revista, n = n)
carpeta_revistas <- file.path(getwd(), "tfidf_por_revista")
dir.create(carpeta_revistas, showWarnings = FALSE)

revistas_unicas <- sort(unique(tfidf_revista$revista))
tandas_revistas <- split(revistas_unicas, ceiling(seq_along(revistas_unicas) / 6))

for (i in seq_along(tandas_revistas)) {
  rev_actuales <- tandas_revistas[[i]]
  
  datos_rev <- tfidf_revista |>
    filter(revista %in% rev_actuales) |>
    group_by(revista) |>
    slice_max(tf_idf, n = 6, with_ties = FALSE) |>
    ungroup() |>
    mutate(
      revista_corta = str_trunc(revista, width = 32),
      word_orden = reorder_within(word, tf_idf, revista_corta)
    )
  
  g_rev <- ggplot(
    datos_rev,
    aes(x = tf_idf, y = word_orden, fill = revista_corta)
  ) +
    geom_col(show.legend = FALSE, width = 0.7) +
    facet_wrap(~ revista_corta, scales = "free", ncol = 2) +
    scale_y_reordered() +
    scale_x_continuous(
      breaks = scales::breaks_pretty(n = 3),
      labels = scales::label_number(accuracy = 0.0001)
    ) +
    labs(
      title = paste0("Términos distintivos (TF-IDF) por revista — Grupo ", i, " de ", length(tandas_revistas)),
      subtitle = "Top 6 términos por título de revista | Sin N° 59",
      x = "TF-IDF",
      y = NULL
    ) +
    theme_minimal(base_size = 10.5) +
    theme(
      strip.text = element_text(face = "bold", size = 9),
      axis.text.y = element_text(size = 8.5),
      axis.text.x = element_text(size = 7.5),
      panel.spacing = unit(1.1, "lines"),
      plot.title = element_text(face = "bold")
    )
  
  print(g_rev)
  
  ggsave(
    filename = file.path(carpeta_revistas, paste0("tfidf_revista_grupo_", i, ".png")),
    plot = g_rev,
    width = 11,
    height = 8,
    dpi = 300
  )
}
meta_revistas <- tidy_revista |>
  distinct(clave, revista)

gamma_revista_long <- tidy(lda_filtrado, matrix = "gamma") |>
  left_join(meta_revistas, by = c("document" = "clave")) |>
  filter(!is.na(revista), revista != "") |>
  group_by(revista, topic) |>
  summarise(gamma_medio = mean(gamma, na.rm = TRUE), .groups = "drop")

# Matriz ancha para agrupar revistas por similitud temática
gamma_rev_mat <- gamma_revista_long |>
  pivot_wider(
    names_from = topic,
    values_from = gamma_medio,
    names_prefix = "Tema_",
    values_fill = 0
  ) |>
  column_to_rownames("revista")

# Si hay al menos 2 revistas, ordenamos por clustering jerárquico; si hay 1, dejamos tal cual
if (nrow(gamma_rev_mat) >= 2) {
  hc_rev <- hclust(dist(gamma_rev_mat, method = "euclidean"), method = "ward.D2")
  orden_rev <- hc_rev$labels[hc_rev$order]
} else {
  orden_rev <- rownames(gamma_rev_mat)
}

gamma_rev_plot <- gamma_revista_long |>
  mutate(
    revista_orden = factor(
      revista,
      levels = orden_rev,
      labels = str_trunc(orden_rev, width = 36)
    ),
    tema_label = paste("Tema", topic)
  )

g_contraste_revistas <- ggplot(
  gamma_rev_plot,
  aes(x = tema_label, y = revista_orden, fill = gamma_medio)
) +
  geom_tile(color = "white", linewidth = 0.6) +
  geom_text(
    aes(label = sprintf("%.2f", gamma_medio)),
    size = 3,
    color = if_else(gamma_rev_plot$gamma_medio > 0.45, "white", "gray15")
  ) +
  scale_fill_gradient(
    low = "#f2f6fa",
    high = "#08519c",
    limits = c(0, 1),
    name = "Gamma\npromedio"
  ) +
  labs(
    title = "Contraste temático (LDA) entre títulos de revista",
    subtitle = "Peso promedio de cada tema por revista (ordenadas por similitud) | Sin N° 59",
    x = "Tema",
    y = NULL
  ) +
  theme_minimal(base_size = 11) +
  theme(
    axis.text.x = element_text(face = "bold", size = 10),
    axis.text.y = element_text(size = 9),
    panel.grid = element_blank(),
    plot.title = element_text(face = "bold")
  )

print(g_contraste_revistas)

ggsave(
  filename = "contraste_tematico_revistas.png",
  plot = g_contraste_revistas,
  width = 9.5,
  height = max(5.5, length(orden_rev) * 0.42 + 2),
  dpi = 300
)
