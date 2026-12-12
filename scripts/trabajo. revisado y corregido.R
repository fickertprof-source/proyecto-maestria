# ==============================================================================
# 0. PAQUETES (instalar solo si falta alguno)
# ==============================================================================
paquetes_req <- c("tidyverse", "tidytext", "topicmodels", "stopwords", "scales")
faltantes <- paquetes_req[!paquetes_req %in% rownames(installed.packages())]
if (length(faltantes) > 0) install.packages(faltantes)

library(tidyverse)
library(tidytext)
library(topicmodels)
library(stopwords)
library(scales)

# Función auxiliar segura para limpiar nombres de archivo sin depender de stringi
limpiar_nombre_archivo <- function(x) {
  x_ascii <- if (requireNamespace("stringi", quietly = TRUE)) {
    stringi::stri_trans_general(x, "Latin-ASCII")
  } else {
    iconv(x, from = "UTF-8", to = "ASCII//TRANSLIT", sub = "")
  }
  x_ascii |>
    str_to_lower() |>
    str_replace_all("[^a-z0-9]+", "_") |>
    str_remove_all("^_|_$")
}

# ==============================================================================
# 1. CARGA Y LIMPIEZA DEL CORPUS (EXCLUYENDO N° 59)
# ==============================================================================
carpeta_txt  <- "C:/Users/usuario/Desktop/capitulo/textos"
ruta_csv     <- "C:/Users/usuario/Desktop/capitulo/bases/base-de-datos-captulo-maestria-LIMPIA.csv"
carpeta_base <- "C:/Users/usuario/Desktop/capitulo/textos"

dir.create(carpeta_base, showWarnings = FALSE, recursive = TRUE)
setwd(carpeta_base)

archivos_txt <- list.files(
  path = carpeta_txt,
  pattern = "\\.txt$",
  full.names = TRUE
)

if (length(archivos_txt) == 0) {
  stop("No se encontraron archivos .txt en carpeta_txt: ", carpeta_txt)
}

corpus_tbl <- tibble(
  archivo = basename(archivos_txt),
  id_raw = tools::file_path_sans_ext(basename(archivos_txt)),
  clave = str_extract(tolower(str_trim(as.character(tools::file_path_sans_ext(basename(archivos_txt))))), "\\d+"),
  texto = map_chr(archivos_txt, ~ read_file(.x, locale = locale(encoding = "UTF-8")))
)

base_datos <- read_csv(
  ruta_csv,
  locale = locale(encoding = "UTF-8"),
  show_col_types = FALSE
) |>
  mutate(
    clave = str_extract(str_trim(as.character(Numero)), "\\d+")
  )

# Detectar columna de título de revista si existe
cols_bd <- names(base_datos)
col_revista <- if ("Tìtulos" %in% cols_bd) {
  "Tìtulos"
} else {
  cand <- cols_bd[str_detect(tolower(iconv(cols_bd, to = "ASCII//TRANSLIT", sub = "")), "titu|revist|publicacion")]
  if (length(cand) > 0) cand[1] else NA_character_
}

stop_es <- tibble(word = stopwords("es"))

# Unir, excluir registro 59 y tokenizar
tidy_sin_59 <- corpus_tbl |>
  left_join(base_datos, by = "clave") |>
  filter(
    !is.na(clave),
    clave != "59",
    is.na(Numero) | as.character(Numero) != "59",
    !is.na(`Autor 1`),
    str_trim(as.character(`Autor 1`)) != ""
  ) |>
  unnest_tokens(word, texto) |>
  filter(str_detect(word, "^[a-záéíóúüñ]+$")) |>
  anti_join(stop_es, by = "word") |>
  filter(!is.na(word), word != "")

cat("Documentos únicos (clave) en tidy_sin_59:", n_distinct(tidy_sin_59$clave), "\n")
cat("Autores únicos (`Autor 1`) en tidy_sin_59:", n_distinct(tidy_sin_59$`Autor 1`), "\n")

# ==============================================================================
# 2. TF-IDF INDIVIDUAL PARA CADA UNO DE LOS 30 AUTORES
# ==============================================================================
carpeta_autores <- file.path(getwd(), "tfidf_por_autor_individual")
dir.create(carpeta_autores, showWarnings = FALSE)

tfidf_30 <- tidy_sin_59 |>
  count(`Autor 1`, word, name = "n") |>
  filter(n > 0) |>
  bind_tf_idf(term = word, document = `Autor 1`, n = n)

autores_30 <- sort(unique(tfidf_30$`Autor 1`))
cat("Total de autores con TF-IDF:", length(autores_30), "\n")

for (autor_actual in autores_30) {
  datos_autor <- tfidf_30 |>
    filter(`Autor 1` == autor_actual) |>
    slice_max(tf_idf, n = 10, with_ties = FALSE)
  
  nombre_limpio <- limpiar_nombre_archivo(autor_actual)
  
  g_autor <- ggplot(
    datos_autor,
    aes(x = tf_idf, y = fct_reorder(word, tf_idf))
  ) +
    geom_col(fill = "#2b5c8f", width = 0.68) +
    scale_x_continuous(breaks = breaks_pretty(n = 4)) +
    labs(
      title = paste("Términos distintivos (TF-IDF):", autor_actual),
      subtitle = "Top 10 términos | Sin N° 59",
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

# ==============================================================================
# 3. LDA DIRECTO VS. LDA FILTRADO (>= 2 DOCUMENTOS) Y CONTRASTE ENTRE AUTORES
# ==============================================================================
conteos_doc <- tidy_sin_59 |>
  count(clave, word, name = "n") |>
  filter(n > 0)

dtm_corpus <- conteos_doc |>
  cast_dtm(document = clave, term = word, value = n)

palabras_estables <- conteos_doc |>
  group_by(word) |>
  summarise(n_docs = n_distinct(clave), .groups = "drop") |>
  filter(n_docs >= 2) |>
  pull(word)

dtm_filtrada <- conteos_doc |>
  filter(word %in% palabras_estables) |>
  cast_dtm(document = clave, term = word, value = n)

cat("DTM directo:", nrow(dtm_corpus), "docs x", ncol(dtm_corpus), "términos\n")
cat("DTM filtrado:", nrow(dtm_filtrada), "docs x", ncol(dtm_filtrada), "términos\n")

set.seed(1234)
lda_directo <- LDA(dtm_corpus, k = 4, control = list(seed = 1234))

set.seed(1234)
lda_filtrado <- LDA(dtm_filtrada, k = 4, control = list(seed = 1234))

# Gráfico ajustado de beta (Directo vs. Filtrado)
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
    breaks = breaks_pretty(n = 2),
    labels = label_number(accuracy = 0.001)
  ) +
  labs(
    title = "Términos más probables (beta) por tema: Directo vs. Filtrado",
    subtitle = "Top 5 términos por panel | k = 4 | Sin N° 59",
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

ggsave(
  filename = file.path(getwd(), "comparacion_lda_beta_ajustado.png"),
  plot = g_beta_ajustado,
  width = 13,
  height = 6.5,
  dpi = 300
)

# Contraste entre autores por perfil temático (gamma del modelo filtrado)
meta_docs <- tidy_sin_59 |>
  distinct(clave, Numero, `Autor 1`)

gamma_autores_long <- tidy(lda_filtrado, matrix = "gamma") |>
  left_join(meta_docs, by = c("document" = "clave")) |>
  filter(!is.na(`Autor 1`), str_trim(as.character(`Autor 1`)) != "") |>
  group_by(`Autor 1`, topic) |>
  summarise(gamma_medio = mean(gamma, na.rm = TRUE), .groups = "drop")

gamma_mat <- gamma_autores_long |>
  pivot_wider(
    names_from = topic,
    values_from = gamma_medio,
    names_prefix = "Tema_",
    values_fill = 0
  ) |>
  column_to_rownames("Autor 1")

orden_autores <- if (nrow(gamma_mat) >= 2) {
  hc <- hclust(dist(gamma_mat, method = "euclidean"), method = "ward.D2")
  hc$labels[hc$order]
} else {
  rownames(gamma_mat)
}

gamma_contraste_plot <- gamma_autores_long |>
  mutate(
    autor_orden = factor(
      `Autor 1`,
      levels = orden_autores,
      labels = str_trunc(orden_autores, 28)
    ),
    tema_label = paste("Tema", topic),
    texto_color = if_else(gamma_medio > 0.45, "white", "gray15")
  )

g_contraste_entre_autores <- ggplot(
  gamma_contraste_plot,
  aes(x = tema_label, y = autor_orden, fill = gamma_medio)
) +
  geom_tile(color = "white", linewidth = 0.6) +
  geom_text(aes(label = sprintf("%.2f", gamma_medio), color = texto_color), size = 2.6, show.legend = FALSE) +
  scale_color_identity() +
  scale_fill_gradient(
    low = "#f2f6fa",
    high = "#1b4f72",
    limits = c(0, 1),
    name = "Gamma\npromedio"
  ) +
  labs(
    title = "Contraste temático entre autores (LDA filtrado, k = 4)",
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

ggsave(
  filename = file.path(getwd(), "contraste_30_autores_lda.png"),
  plot = g_contraste_entre_autores,
  width = 8.5,
  height = 9.5,
  dpi = 300
)

# ==============================================================================
# 4. TF-IDF Y CONTRASTE TEMÁTICO POR TÍTULO DE REVISTA
# ==============================================================================
if (!is.na(col_revista)) {
  tidy_revista <- tidy_sin_59 |>
    mutate(revista = str_squish(as.character(.data[[col_revista]]))) |>
    filter(!is.na(revista), revista != "", revista != "NA")
  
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
        breaks = breaks_pretty(n = 3),
        labels = label_number(accuracy = 0.0001)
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
  
  gamma_rev_mat <- gamma_revista_long |>
    pivot_wider(
      names_from = topic,
      values_from = gamma_medio,
      names_prefix = "Tema_",
      values_fill = 0
    ) |>
    column_to_rownames("revista")
  
  orden_rev <- if (nrow(gamma_rev_mat) >= 2) {
    hc_r <- hclust(dist(gamma_rev_mat, method = "euclidean"), method = "ward.D2")
    hc_r$labels[hc_r$order]
  } else {
    rownames(gamma_rev_mat)
  }
  
  gamma_rev_plot <- gamma_revista_long |>
    mutate(
      revista_orden = factor(
        revista,
        levels = orden_rev,
        labels = str_trunc(orden_rev, width = 36)
      ),
      tema_label = paste("Tema", topic),
      texto_color = if_else(gamma_medio > 0.45, "white", "gray15")
    )
  
  g_contraste_revistas <- ggplot(
    gamma_rev_plot,
    aes(x = tema_label, y = revista_orden, fill = gamma_medio)
  ) +
    geom_tile(color = "white", linewidth = 0.6) +
    geom_text(aes(label = sprintf("%.2f", gamma_medio), color = texto_color), size = 3, show.legend = FALSE) +
    scale_color_identity() +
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
  
  ggsave(
    filename = file.path(getwd(), "contraste_tematico_revistas.png"),
    plot = g_contraste_revistas,
    width = 9.5,
    height = max(5.5, length(orden_rev) * 0.42 + 2),
    dpi = 300
  )
}

# ==============================================================================
# 5. LDA ORDENADO POR NÚMERO DE FASCÍCULO (SIN N° 59)
# ==============================================================================
docs_fasciculos <- tidy_sin_59 |>
  distinct(clave, Numero, .keep_all = TRUE) |>
  mutate(
    fasciculo_num = suppressWarnings(as.numeric(str_extract(as.character(Numero), "\\d+"))),
    fasciculo_num = if_else(
      is.na(fasciculo_num),
      suppressWarnings(as.numeric(str_extract(as.character(clave), "\\d+"))),
      fasciculo_num
    )
  ) |>
  filter(is.na(fasciculo_num) | fasciculo_num != 59) |>
  arrange(fasciculo_num, clave) |>
  mutate(orden_secuencia = row_number())

claves_ord <- docs_fasciculos$clave

conteos_fasc <- conteos_doc |>
  filter(clave %in% claves_ord)

palabras_estables_fasc <- conteos_fasc |>
  group_by(word) |>
  summarise(n_docs = n_distinct(clave), .groups = "drop") |>
  filter(n_docs >= 2) |>
  pull(word)

dtm_fasc <- conteos_fasc |>
  filter(word %in% palabras_estables_fasc) |>
  cast_dtm(document = clave, term = word, value = n)

filas_ord <- docs_fasciculos$clave[docs_fasciculos$clave %in% rownames(dtm_fasc)]
dtm_fasc <- dtm_fasc[filas_ord, ]

set.seed(1234)
lda_fasc <- LDA(dtm_fasc, k = 4, control = list(seed = 1234))

docs_en_modelo <- docs_fasciculos |>
  filter(clave %in% filas_ord) |>
  arrange(fasciculo_num, clave) |>
  mutate(
    pos = row_number(),
    etiqueta_x = if_else(!is.na(fasciculo_num), as.character(fasciculo_num), clave)
  )

gamma_fasc <- tidy(lda_fasc, matrix = "gamma") |>
  inner_join(
    docs_en_modelo |> select(clave, pos, fasciculo_num, etiqueta_x),
    by = c("document" = "clave")
  ) |>
  arrange(pos, topic) |>
  mutate(
    eje_fasciculo = factor(pos, levels = docs_en_modelo$pos, labels = docs_en_modelo$etiqueta_x),
    tema_label = paste("Tema", topic)
  )

g_fasc_secuencia <- ggplot(
  gamma_fasc,
  aes(x = eje_fasciculo, y = gamma, color = tema_label, group = tema_label)
) +
  geom_line(linewidth = 0.85, alpha = 0.9) +
  geom_point(size = 2) +
  facet_wrap(~ tema_label, ncol = 1, scales = "free_y") +
  labs(
    title = "Distribución temática (LDA gamma) en orden de fascículo",
    subtitle = "Secuencia numérica de publicación | Sin N° 59 | k = 4",
    x = "Número de fascículo",
    y = "Proporción del tema (gamma)"
  ) +
  theme_minimal(base_size = 10.5) +
  theme(
    axis.text.x = element_text(angle = 60, hjust = 1, size = 8),
    strip.text = element_text(face = "bold"),
    legend.position = "none",
    plot.title = element_text(face = "bold")
  )

ggsave(
  filename = file.path(getwd(), "lda_orden_fasciculos.png"),
  plot = g_fasc_secuencia,
  width = 12,
  height = 8.5,
  dpi = 300
)

resumen_fasciculos <- gamma_fasc |>
  group_by(pos, fasciculo_num, document) |>
  slice_max(gamma, n = 1, with_ties = FALSE) |>
  ungroup() |>
  arrange(pos) |>
  select(
    orden = pos,
    fasciculo_num,
    clave = document,
    tema_dominante = topic,
    gamma_max = gamma
  ) |>
  mutate(gamma_max = round(gamma_max, 3))

print(resumen_fasciculos, n = 60, width = Inf)
==============================================================================
  # LDA ORDENADO POR NÚMERO DE FASCÍCULO (SIN N° 59)
  # ==============================================================================
docs_fasciculos <- tidy_sin_59 |>
  distinct(clave, Numero, .keep_all = TRUE) |>
  mutate(
    fasciculo_num = suppressWarnings(as.numeric(str_extract(as.character(Numero), "\\d+"))),
    fasciculo_num = if_else(
      is.na(fasciculo_num),
      suppressWarnings(as.numeric(str_extract(as.character(clave), "\\d+"))),
      fasciculo_num
    )
  ) |>
  filter(is.na(fasciculo_num) | fasciculo_num != 59) |>
  arrange(fasciculo_num, clave) |>
  mutate(orden_secuencia = row_number())

claves_ord <- docs_fasciculos$clave

conteos_fasc <- conteos_doc |>
  filter(clave %in% claves_ord)

palabras_estables_fasc <- conteos_fasc |>
  group_by(word) |>
  summarise(n_docs = n_distinct(clave), .groups = "drop") |>
  filter(n_docs >= 2) |>
  pull(word)

dtm_fasc <- conteos_fasc |>
  filter(word %in% palabras_estables_fasc) |>
  cast_dtm(document = clave, term = word, value = n)

filas_ord <- docs_fasciculos$clave[docs_fasciculos$clave %in% rownames(dtm_fasc)]
dtm_fasc <- dtm_fasc[filas_ord, ]

set.seed(1234)
lda_fasc <- LDA(dtm_fasc, k = 4, control = list(seed = 1234))

docs_en_modelo <- docs_fasciculos |>
  filter(clave %in% filas_ord) |>
  arrange(fasciculo_num, clave) |>
  mutate(
    pos = row_number(),
    etiqueta_x = if_else(!is.na(fasciculo_num), as.character(fasciculo_num), clave)
  )

gamma_fasc <- tidy(lda_fasc, matrix = "gamma") |>
  inner_join(
    docs_en_modelo |> select(clave, pos, fasciculo_num, etiqueta_x),
    by = c("document" = "clave")
  ) |>
  arrange(pos, topic) |>
  mutate(
    eje_fasciculo = factor(pos, levels = docs_en_modelo$pos, labels = docs_en_modelo$etiqueta_x),
    tema_label = paste("Tema", topic)
  )

g_fasc_secuencia <- ggplot(
  gamma_fasc,
  aes(x = eje_fasciculo, y = gamma, color = tema_label, group = tema_label)
) +
  geom_line(linewidth = 0.85, alpha = 0.9) +
  geom_point(size = 2) +
  facet_wrap(~ tema_label, ncol = 1, scales = "free_y") +
  labs(
    title = "Distribución temática (LDA gamma) en orden de fascículo",
    subtitle = "Secuencia numérica de publicación | Sin N° 59 | k = 4",
    x = "Número de fascículo",
    y = "Proporción del tema (gamma)"
  ) +
  theme_minimal(base_size = 10.5) +
  theme(
    axis.text.x = element_text(angle = 60, hjust = 1, size = 8),
    strip.text = element_text(face = "bold"),
    legend.position = "none",
    plot.title = element_text(face = "bold")
  )

ggsave(
  filename = file.path(getwd(), "lda_orden_fasciculos.png"),
  plot = g_fasc_secuencia,
  width = 12,
  height = 8.5,
  dpi = 300
)

resumen_fasciculos <- gamma_fasc |>
  group_by(pos, fasciculo_num, document) |>
  slice_max(gamma, n = 1, with_ties = FALSE) |>
  ungroup() |>
  arrange(pos) |>
  select(
    orden = pos,
    fasciculo_num,
    clave = document,
    tema_dominante = topic,
    gamma_max = gamma
  ) |>
  mutate(gamma_max = round(gamma_max, 3))

print(resumen_fasciculos, n = 60, width = Inf)
