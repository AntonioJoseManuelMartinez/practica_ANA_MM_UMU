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

# === 2. Leer y preparar los datos para los dos casos ===
temp_298K_2 <- read_xvg(
  "temp_298K.xvg"
) %>% mutate(case = "298K")

temp_400K_2 <- read_xvg(
  "temp_400K.xvg"
) %>% mutate(case = "400K")

# === 3. Combinar datos ===
temp_df <- bind_rows(temp_298K_2, temp_400K_2)

# === 4. Calcular media y desviación estándar por caso ===
summary_temp <- temp_df %>%
  group_by(case) %>%
  summarize(
    mean_T = mean(temperature, na.rm = TRUE),
    sd_T   = sd(   temperature, na.rm = TRUE),
    .groups = "drop"
  )

# === 5. Preparar posiciones para las etiquetas (extremo derecho) ===
label_pos <- temp_df %>%
  group_by(case) %>%
  summarize(x = max(time), .groups = "drop") %>%
  left_join(summary_temp, by = "case")

# === 6. Gráfica con líneas y viñetas blancas de media±SD ===
p_temp <- ggplot(temp_df, aes(x = time, y = temperature, color = case)) +
  geom_line(size = 0.8) +
  # Líneas horizontales de media
  geom_hline(
    data = summary_temp,
    aes(yintercept = mean_T, color = case),
    linetype = "dashed", size = 0.6,
    inherit.aes = FALSE
  ) +
  # Viñetas con media y SD
  geom_label(
    data = label_pos,
    aes(
      x = x, 
      y = mean_T, 
      label = sprintf("M: %.1f K\nSD: %.1f K", mean_T, sd_T),
      color = case
    ),
    fill = "white",
    size = 3.5,
    fontface = "bold",
    hjust = -0.1,
    vjust = 0.5,
    inherit.aes = FALSE
  ) +
  # Expansión del eje x para que no queden cortadas las viñetas
  scale_x_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(
    title = "Temperatura vs. Tiempo",
    x     = "Tiempo (ps)",
    y     = "Temperatura (K)",
    color = "Condición"
  ) +
  theme_minimal() +
  theme(
    plot.title      = element_text(hjust = 0.5, size = 14, face = "bold"),
    legend.position = "bottom"
  ) +
  guides(color = guide_legend(
    override.aes = list(
      linetype = 1,
      shape    = NA,
      size     = 0.8
    )
  ))

# === 7. Mostrar gráfica ===
print(p_temp)
