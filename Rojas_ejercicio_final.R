# --------------------------------------------
# Script de análisis de corpus (PORTABLE)
# Lee todos los .txt ubicados en la MISMA carpeta
# donde está este script (.R), sin importar desde dónde lo ejecutes.
# --------------------------------------------

# install.packages(c("tidyverse", "tidytext", "readr", "stringr", "wordcloud", "stopwords"))

library(tidyverse)
library(tidytext)
library(readr)
library(stringr)
library(wordcloud)
library(stopwords)

# 1. Detectar la carpeta del script ------------------------

get_script_dir <- function() {
  # a) Cuando se corre con Rscript desde consola
  args <- commandArgs(trailingOnly = FALSE)
  file_arg <- "--file="
  path_idx <- grep(file_arg, args)
  if (length(path_idx) > 0) {
    script_path <- normalizePath(sub(file_arg, "", args[path_idx]))
    return(dirname(script_path))
  }
  
  # b) Cuando se corre desde RStudio (Source / Run)
  if (requireNamespace("rstudioapi", quietly = TRUE) &&
      rstudioapi::isAvailable()) {
    doc_path <- rstudioapi::getActiveDocumentContext()$path
    if (nzchar(doc_path)) {              # asegura que el archivo esté guardado
      return(dirname(normalizePath(doc_path)))
    }
  }
  
  # c) Fallback: usar el working directory actual
  return(normalizePath(getwd()))
}

script_dir <- get_script_dir()
cat("Carpeta del script:\n", script_dir, "\n")

# 2. Leer todos los .txt en la carpeta del script ----------

archivos <- list.files(
  path = script_dir,
  pattern = "\\.txt$",
  full.names = TRUE
)

if (length(archivos) == 0) {
  stop("No se encontraron archivos .txt en la carpeta del script.")
}

corpus <- purrr::map_df(archivos, ~{
  tibble(
    archivo = basename(.x),
    texto   = read_file(.x)
  )
})

# 3. Tokenizar con tidytext --------------------------------

tokens <- corpus %>%
  unnest_tokens(palabra, texto) %>%
  mutate(palabra = str_to_lower(palabra)) %>%
  filter(!str_detect(palabra, "^[0-9]+$"))

# 4. Eliminar stopwords en español -------------------------

stop_es <- tibble(
  palabra = stopwords::stopwords("es")
)

tokens_limpios <- tokens %>%
  anti_join(stop_es, by = "palabra")

# 5. Frecuencia de palabras -------------------------------

frecuencias <- tokens_limpios %>%
  count(palabra, sort = TRUE)

print(head(frecuencias, 20))

# 6. Gráfico de barras de frecuencia ----------------------

top_n_palabras <- 20

frecuencias %>%
  slice_max(n, n = top_n_palabras) %>%
  mutate(palabra = fct_reorder(palabra, n)) %>%
  ggplot(aes(x = palabra, y = n)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(
    title = "Palabras más frecuentes en el corpus",
    x = "Palabra",
    y = "Frecuencia"
  ) +
  theme_minimal()

# 7. Nube de palabras -------------------------------------

set.seed(123)

frecuencias %>%
  with(
    wordcloud(
      words = palabra,
      freq  = n,
      min.freq   = 10,
      max.words  = 100,
      random.order = FALSE,
      colors = brewer.pal(8, "Dark2")
    )
  )

