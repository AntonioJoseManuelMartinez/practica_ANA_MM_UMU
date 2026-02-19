# === 1. Cargar librerías ===
library(ggplot2)
library(dplyr)
library(readr)

# === 2. Función para leer datos eliminando encabezados ===
leer_datos <- function(archivo) {
  lineas <- read_lines(archivo)
  datos_limpios <- lineas[!grepl("^[@#]", lineas)]
  tabla <- read_table2(paste(datos_limpios, collapse = "\n"),
                       col_names = c("Tiempo", "Angulo"))
  return(tabla)
}

# === 3. Leer archivos de ángulo ===
datos_NCAC <- leer_datos("angaver_400K-N-CA-C_ASN3.xvg")
datos_CBCGCD <- leer_datos("angaver_400K-CA-CB-CG_ASN3.xvg")

# === 4. Rango Y común (ajustable a tu gusto) ===
min_y <- floor(min(c(datos_NCAC$Angulo, datos_CBCGCD$Angulo), na.rm = TRUE) / 5) * 5
max_y <- ceiling(max(c(datos_NCAC$Angulo, datos_CBCGCD$Angulo), na.rm = TRUE) / 5) * 5

# === 5. Función para estadística descriptiva ===
stats_label <- function(x) {
  media <- mean(x, na.rm = TRUE)
  desv <- sd(x, na.rm = TRUE)
  sprintf("Media: %.2f°\nSD: %.2f°", media, desv)
}

# === 6. Función para añadir líneas horizontales de media y SD ===
lineas_media_sd <- function(media, sd) {
  list(
    geom_hline(yintercept = media, linetype = "solid", color = "gray40", size = 0.6),
    geom_hline(yintercept = media + sd, linetype = "dashed", color = "gray60", size = 0.5),
    geom_hline(yintercept = media - sd, linetype = "dashed", color = "gray60", size = 0.5)
  )
}

# === 7. Gráfico para N-CA-C (ASN3) ===
media_ncac <- mean(datos_NCAC$Angulo, na.rm = TRUE)
sd_ncac <- sd(datos_NCAC$Angulo, na.rm = TRUE)

p1 <- ggplot(datos_NCAC, aes(x = Tiempo, y = Angulo)) +
  geom_smooth(se = FALSE, method = "loess", span = 0.01, size = 1, color = "darkgreen") +
  lineas_media_sd(media_ncac, sd_ncac) +
  scale_y_continuous(limits = c(min_y, max_y), breaks = seq(min_y, max_y, by = 2)) +
  labs(title = "Ángulo N-CA-C a 400K (ASN3) en función del tiempo",
       x = "Tiempo (ps)",
       y = "Ángulo (°)") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5)) +
  geom_label(aes(x = max(Tiempo) * 0.8, y = max_y - 2,
                 label = stats_label(Angulo)),
             fill = "white", color = "darkgreen", size = 4,
             fontface = "bold", hjust = 0, vjust = 1)

# === 8. Gráfico para CA-CB-CG (ASN3) ===
media_cbcgcd <- mean(datos_CBCGCD$Angulo, na.rm = TRUE)
sd_cbcgcd <- sd(datos_CBCGCD$Angulo, na.rm = TRUE)

p2 <- ggplot(datos_CBCGCD, aes(x = Tiempo, y = Angulo)) +
  geom_smooth(se = FALSE, method = "loess", span = 0.01, size = 1, color = "steelblue") +
  lineas_media_sd(media_cbcgcd, sd_cbcgcd) +
  scale_y_continuous(limits = c(min_y, max_y), breaks = seq(min_y, max_y, by = 2)) +
  labs(title = "Ángulo CA-CB-CG a 400K (ASN3) en función del tiempo",
       x = "Tiempo (ps)",
       y = "Ángulo (°)") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5)) +
  geom_label(aes(x = max(Tiempo) * 0.8, y = max_y - 2,
                 label = stats_label(Angulo)),
             fill = "white", color = "steelblue", size = 4,
             fontface = "bold", hjust = 0, vjust = 1)

# === 9. Mostrar gráficos ===
print(p1)
print(p2)








