# === 0. Instalar y cargar librerías necesarias ===
if (!requireNamespace("readr",   quietly = TRUE)) install.packages("readr")
if (!requireNamespace("dplyr",   quietly = TRUE)) install.packages("dplyr")
if (!requireNamespace("ggplot2", quietly = TRUE)) install.packages("ggplot2")

library(readr)
library(dplyr)
library(ggplot2)

# === 1. Función para leer archivos .xvg limpiando encabezados ===
read_xvg <- function(path) {
  lines      <- read_lines(path)
  data_lines <- lines[!grepl("^\\s*[@#]", lines)]
  read_table(paste(data_lines, collapse = "\n"),
             col_names = c("time", "temperature"))
}

# === 2. Leer datos del caso 298K - 500 ps ===
temp_500 <- read_xvg("temp_298K_500ps.xvg")

# === 3. Submuestreo: tomar 1 de cada 10 datos ===
df500 <- temp_500[seq(1, nrow(temp_500), by = 10), ]

# === 4. Estadísticas ===
stats500 <- df500 %>%
  summarize(
    mean_T = mean(temperature, na.rm = TRUE),
    sd_T   = sd(temperature, na.rm = TRUE)
  )

# === 5. Gráfica: Temperatura vs. Tiempo con suavizado ===
p_time_500 <- ggplot(df500, aes(x = time, y = temperature)) +
  geom_line(color = "steelblue", size = 0.6, alpha = 0.6) +
  geom_smooth(color = "darkred", se = FALSE, size = 0.8, method = "loess") +
  geom_hline(yintercept = stats500$mean_T,
             linetype = "dashed", color = "red", size = 0.8) +
  annotate(
    "label",
    x = max(df500$time),
    y = stats500$mean_T,
    label = sprintf("M: %.1f K\nSD: %.1f K", stats500$mean_T, stats500$sd_T),
    hjust = 1.1, vjust = 0.5,
    fill = "white",
    fontface = "bold"
  ) +
  labs(
    title = "298K – 500 ps: Temperatura vs. Tiempo",
    x     = "Tiempo (ps)",
    y     = "Temperatura (K)"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"))

# === 6. Histograma de temperaturas con curva de densidad ===
p_hist_500 <- ggplot(df500, aes(x = temperature)) +
  geom_histogram(
    aes(y = ..density..),
    fill = "steelblue",
    color = "black",
    bins = 50,
    alpha = 0.7
  ) +
  geom_density(color = "darkred", size = 1) +
  geom_vline(
    xintercept = stats500$mean_T,
    color = "red",
    linetype = "dashed",
    size = 0.8
  ) +
  annotate(
    "label",
    x = stats500$mean_T,
    y = Inf,
    label = sprintf("Media: %.1f K", stats500$mean_T),
    vjust = 2,
    hjust = 0.5,
    fill  = "white",
    fontface = "bold"
  ) +
  labs(
    title = "Distribución de Temperaturas – 298K (500 ps)",
    x     = "Temperatura (K)",
    y     = "Densidad"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"))

# === 7. Mostrar ambas gráficas ===
print(p_time_500)
print(p_hist_500)
