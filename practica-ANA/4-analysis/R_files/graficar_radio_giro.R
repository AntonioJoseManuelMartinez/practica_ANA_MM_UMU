library(tidyverse)

# Leer el archivo como tabla sin cabeceras
datos <- read_table("gyrate_400K.xvg", col_names = FALSE)

# Asignar nombres significativos
colnames(datos) <- c("Tiempo", "Rg_total", "Rg_x", "Rg_y", "Rg_z")

# Graficar Rg total vs tiempo
ggplot(datos, aes(x = Tiempo, y = Rg_total)) +
  geom_line(color = "blue") +
  labs(title = "Evolución del Radio de Giro a 400K",
       x = "Tiempo (ps)",
       y = "Radio de Giro Total (nm)") +
  theme_minimal()


datos_largo <- datos %>%
  pivot_longer(cols = starts_with("Rg_"), names_to = "Componente", values_to = "Valor")

min_y <- floor(min(datos_largo$Valor) * 1000) / 1000
max_y <- ceiling(max(datos_largo$Valor) * 1000) / 1000

ggplot(datos_largo, aes(x = Tiempo, y = Valor, color = Componente)) +
  geom_line() +
  scale_y_continuous(breaks = seq(min_y, max_y, by = 0.01)) +
  labs(title = "Componentes del Radio de Giro a 400K",
       x = "Tiempo (ps)",
       y = "Radio de Giro (nm)") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))



