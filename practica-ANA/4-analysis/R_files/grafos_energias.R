# === 0. Instalar y cargar librerías necesarias ===
if (!requireNamespace("readr", quietly = TRUE)) install.packages("readr")
if (!requireNamespace("dplyr", quietly = TRUE)) install.packages("dplyr")
if (!requireNamespace("ggplot2", quietly = TRUE)) install.packages("ggplot2")

library(readr)
library(dplyr)
library(ggplot2)

# === 1. Función para leer archivos .xvg ===
read_xvg <- function(path) {
  lines      <- read_lines(path)
  data_lines <- lines[!grepl("^\\s*[@#]", lines)]
  read_table(paste(data_lines, collapse = "\n"),
              col_names = c("time", "energy"))
}

# === 2. Leer y preparar los datos para los dos casos ===
## 298K, 2 ps
kin_298K_2 <- read_xvg(
  "energy_kin_298K.xvg"
) %>% mutate(case = "298K - 2ps")

tot_298K_2 <- read_xvg(
  "energy_tot_298K.xvg"
) %>% mutate(case = "298K - 2ps")

## 400K, 2 ps
kin_400K_2 <- read_xvg(
  "energy_kin_400K.xvg"
) %>% mutate(case = "400K - 2ps")

tot_400K_2 <- read_xvg(
  "energy_tot_400K.xvg"
) %>% mutate(case = "400K - 2ps")

# === 3. Unir los datos ===
kinetic_df <- bind_rows(kin_298K_2, kin_400K_2)
total_df   <- bind_rows(tot_298K_2, tot_400K_2)

# === 4. Calcular la media por caso ===
mean_kin <- kinetic_df %>%
  group_by(case) %>%
  summarize(mean_energy = mean(energy, na.rm = TRUE))

mean_tot <- total_df %>%
  group_by(case) %>%
  summarize(mean_energy = mean(energy, na.rm = TRUE))

# === 5. Gráfica comparativa de energía cinética ===
p_kin <- ggplot(kinetic_df, aes(x = time, y = energy, color = case)) +
  geom_line(size = 0.8) +
  # líneas horizontales de la media
  geom_hline(data = mean_kin,
             aes(yintercept = mean_energy, color = case),
             linetype = "dashed", size = 0.6) +
  labs(
    title    = "Energía Cinética vs. Tiempo",
    x        = "Tiempo (ps)",
    y        = "Energía Cinética (kJ/mol)",
    color    = "Condición"
  ) +
  theme_minimal() +
  theme(
    plot.title    = element_text(hjust = 0.5, size = 14, face = "bold"),
    plot.subtitle = element_text(hjust = 0.5, size = 12)
  )

# === 6. Gráfica comparativa de energía total ===
p_tot <- ggplot(total_df, aes(x = time, y = energy, color = case)) +
  geom_line(size = 0.8) +
  # líneas horizontales de la media
  geom_hline(data = mean_tot,
             aes(yintercept = mean_energy, color = case),
             linetype = "dashed", size = 0.6) +
  labs(
    title    = "Energía Total vs. Tiempo",
    x        = "Tiempo (ps)",
    y        = "Energía Total (kJ/mol)",
    color    = "Condición"
  ) +
  theme_minimal() +
  theme(
    plot.title    = element_text(hjust = 0.5, size = 14, face = "bold"),
    plot.subtitle = element_text(hjust = 0.5, size = 12)
  )

# === 7. Mostrar gráficas ===
print(p_kin)
print(p_tot)
