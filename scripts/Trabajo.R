rm(list=ls())
getwd()
setwd("C:\\Users\\usuario\\Desktop\\capitulo\\textos")
list.files
list.files()
library(tidytext)
library(tidyverse)
library(dplyr, stringr)
#Se buscara realizar datos ordenados de los diferentes números de la revista, ya que se establece que es una buena práctica para trabajar
numeros_revista <- list.files(pattern = "\\.txt$", full.names = TRUE)

originales_revistas <- tibble(archivo = numeros_revista) %>%
  mutate(documento = tools::file_path_sans_ext(basename(archivo)),
         text = map(archivo, read_lines)) %>%
  select(documento, text) %>%
  unnest(text) %>%
  group_by(documento) %>%
  mutate(linenumber = row_number()) %>%
  ungroup()

originales_revistas
library(tidytext)

tidy_revistas <- originales_revistas %>%
  unnest_tokens(word, text)

tidy_revistas        
tidy_revistas %>%
  count(word, sort= TRUE)
#A continuación se han de graficar las palabras frecuentes, sin eliminar ninguna, ya que estas afectan al estilo, luego se utilizara la función storpwords
library(ggplot2)
tidy_revistas %>%
  count(word, sort= TRUE) %>%
  filter (n > 100) %>%
  mutate(word= reorder(word,n)) %>%
  ggplot(aes(n, word)) + 
  geom_col()+ 
  labs(x= "frecuencia", y = NULL, title ="Palabras frecuentes en las revistas")
library(dplyr)
library(tidytext)
library(stopwords)
library(ggplot2)

# 1. Con todas las palabras (sin filtrar)
revistas_con <- originales_revistas %>%
  unnest_tokens(word, text)

# 2. Sin palabras vacías
stop_es <- tibble(word = stopwords("es", source = "snowball"))

revistas_sin <- revistas_con %>%
  anti_join(stop_es, by = "word")

# 3. Las 15 más frecuentes de cada versión
comparacion <- bind_rows(
  revistas_con %>% count(word, sort = TRUE) %>% slice_head(n = 15) %>% mutate(version = "Con palabras vacías"),
  revistas_sin %>% count(word, sort = TRUE) %>% slice_head(n = 15) %>% mutate(version = "Sin palabras vacías")
)

# 4. Gráfico lado a lado
ggplot(comparacion, aes(n, reorder_within(word, n, version))) +
  geom_col() +
  scale_y_reordered() +
  facet_wrap(~version, scales = "free") +
  labs(x = "Frecuencia", y = NULL)
ggsave("media/Comparación de frecuencia con y sin palabras vacias.png")
#Cambios en el corpus al tener en cuentoa o alquitar las palabras vacias
nrow(revistas_con)   # total de palabras
nrow(revistas_sin)   # palabras que quedan
1 - nrow(revistas_sin) / nrow(revistas_con)   # proporción que eran palabras vacías
#a continuación se busca realizar lo mismo, pero separandolo por números de revistas
library(scales)

numero_ref <- "numero 1"   # <- el número contra el que comparás

# aviso esperado: se eliminan filas con valores faltantes
ggplot(frecuencias, aes(x = proporcion, y = .data[[numero_ref]],
                        color = abs(.data[[numero_ref]] - proporcion))) +
  geom_abline(color = "gray40", lty = 2) +
  geom_jitter(alpha = 0.1, size = 2.5, width = 0.3, height = 0.3) +
  geom_text(aes(label = word), check_overlap = TRUE, vjust = 1.5) +
  scale_x_log10(labels = percent_format()) +
  scale_y_log10(labels = percent_format()) +
  scale_color_gradient(limits = c(0, 0.001),
                       low = "darkslategray4", high = "gray75") +
  facet_wrap(~numero, ncol = 2) +
  theme(legend.position = "none") +
  labs(y = numero_ref, x = NULL)
names(Frecuencia)
rlang::last_trace()
numero_ref <- "numero 1"  

ggplot(frecuencias, aes(x = proporcion, y = .data[[numero_ref]],
                        color = abs(.data[[numero_ref]] - proporcion))) +
  geom_abline(color = "gray40", lty = 2) +
  geom_jitter(alpha = 0.1, size = 2.5, width = 0.3, height = 0.3) +
  geom_text(aes(label = word), check_overlap = TRUE, vjust = 1.5) +
  scale_x_log10(labels = percent_format()) +
  scale_y_log10(labels = percent_format()) +
  scale_color_gradient(limits = c(0, 0.001),
                       low = "darkslategray4", high = "gray75") +
  facet_wrap(~documento, ncol = 2) +
  theme(legend.position = "none") +
  labs(y = numero_ref, x = NULL)
# comparar solo algunos números
frecuencias_sel <- frecuencias %>%
  filter(documento %in% c("numero 2", "numero 3", "numero 4"))   # <- tus nombres reales

# o conservar solo las palabras que aparecen en el número de referencia
frecuencias_sel <- frecuencias %>%
  filter(!is.na(.data[[numero_ref]]), !is.na(proporcion))
library(dplyr); library(tidyr); library(stringr)
library(ggplot2); library(scales)

numero_ref <- "numero 1"   # <- copialo de unique(revistas_sin$documento)

frecuencias <- revistas_sin %>%
  filter(documento %in% c("numero 1", "numero 2", "numero 3"))
  mutate(word = str_extract(word, "[\\p{L}]+")) %>%
  filter(!is.na(word)) %>%
  count(documento, word) %>%
  group_by(documento) %>%
  mutate(proporcion = n / sum(n)) %>%
  select(-n) %>%
  pivot_wider(names_from = documento, values_from = proporcion) %>%
  pivot_longer(cols = -c(word, all_of(numero_ref)),
               names_to = "documento", values_to = "proporcion") %>%
  drop_na(proporcion, all_of(numero_ref))   # saca las palabras que no están en ambos

grafico_comp <- ggplot(frecuencias,
                       aes(x = proporcion, y = .data[[numero_ref]],
                           color = abs(.data[[numero_ref]] - proporcion))) +
  geom_abline(color = "gray40", lty = 2) +
  geom_jitter(alpha = 0.1, size = 2.5, width = 0.3, height = 0.3) +
  geom_text(aes(label = word), check_overlap = TRUE, vjust = 1.5) +
  scale_x_log10(labels = percent_format()) +
  scale_y_log10(labels = percent_format()) +
  scale_color_gradient(limits = c(0, 0.001),
                       low = "darkslategray4", high = "gray75") +
  facet_wrap(~documento, ncol = 2) +
  theme(legend.position = "none") +
  labs(y = numero_ref, x = NULL)

grafico_comp

ggsave("media/comparacion_numeros.png", plot = grafico_comp,
       width = 9, height = 6)
