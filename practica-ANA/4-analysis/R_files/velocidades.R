library(tidyverse)

# 1) Leer el fichero (no tiene # ni @, así que es lectura directa)
df <- read_table2(
  "veloc_400K.xvg",
  col_names = FALSE
)

# 2) Poner nombres de columnas (1 + 5*4 = 21)
colnames(df) <- c(
  "t",
  "vx1","vy1","vz1","v1",
  "vx2","vy2","vz2","v2",
  "vx3","vy3","vz3","v3",
  "vx4","vy4","vz4","v4",
  "vx5","vy5","vz5","v5"
)

# 3) Quedarnos solo con el módulo de la velocidad de cada átomo
v_long <- df %>%
  select(t, v1, v2, v3, v4, v5) %>%
  pivot_longer(cols = starts_with("v"),
               names_to = "atom",
               values_to = "vel") %>%
  mutate(
    atom = recode(atom,
                  "v1" = "Cα ALA-2",
                  "v2" = "Cβ ALA-2",
                  "v3" = "Cα ASN-3",
                  "v4" = "Cβ ASN-3",
                  "v5" = "Cα ALA-4")
  )

# 4) Gráfico similar al tuyo (LOESS para suavizar)
p <- ggplot(v_long, aes(x = t, y = vel, color = atom)) +
  geom_smooth(se = FALSE, method = "loess", span = 0.25, linewidth = 1.1) +
  labs(
    title = "Evolución temporal de la velocidad 400K",
    x = "Tiempo (ps)",
    y = "Velocidad (nm/ps)",
    color = "Átomo"
  ) +
  theme_minimal(base_size = 14) +
  theme(plot.title = element_text(hjust = 0.5))

print(p)

# 5) Guardar PNG para Word
ggsave("Velocidad_400K_5atomos.png", p, width = 9, height = 5, dpi = 300)
