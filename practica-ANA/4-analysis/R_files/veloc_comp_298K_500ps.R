# Velocidades (componentes) — 298K, 500 ps

library(tidyverse)

file <- "veloc_298K_500ps.xvg"
atom_pos  <- 9                 
atom_name <- "Cα ALA-2"        

raw <- read.table(file, header = FALSE, comment.char = "@", stringsAsFactors = FALSE)

vx_col <- 2 + (atom_pos - 1) * 4
vy_col <- vx_col + 1
vz_col <- vx_col + 2

df <- tibble(
  t  = raw[[1]],
  vx = raw[[vx_col]],
  vy = raw[[vy_col]],
  vz = raw[[vz_col]]
)

df_long <- df %>%
  pivot_longer(cols = c(vx, vy, vz),
               names_to = "Componente",
               values_to = "Velocidad") %>%
  mutate(Componente = recode(Componente,
                             vx = "X",
                             vy = "Y",
                             vz = "Z"))

stats <- df_long %>%
  group_by(Componente) %>%
  summarise(media = mean(Velocidad, na.rm = TRUE), .groups = "drop")

p <- ggplot(df_long, aes(x = Velocidad, fill = Componente, color = Componente)) +
  geom_histogram(aes(y = after_stat(density)),
                 bins = 60, alpha = 0.55) +
  geom_density(linewidth = 1) +
  geom_vline(data = stats, aes(xintercept = media, color = Componente),
             linetype = "dashed", linewidth = 1) +
  facet_wrap(~Componente, nrow = 1, scales = "free") +
  scale_fill_manual(values = c("X" = "#E74C3C",   
                               "Y" = "#2ECC71",   
                               "Z" = "#3498DB")) +
  scale_color_manual(values = c("X" = "#C0392B",
                                "Y" = "#27AE60",
                                "Z" = "#2980B9")) +
  labs(
    title = paste0("Componentes X, Y y Z de velocidad de ", atom_name, " (298 K, 500 ps)"),
    x = "Velocidad (nm/ps)",
    y = "Densidad"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    strip.text = element_text(face = "bold"),
    legend.position = "none"
  ) +
  geom_text(
    data = stats,
    aes(x = media, y = Inf,
        label = paste0("Media: ", sprintf("%.3f", media)),
        color = Componente),
    vjust = 1.5, hjust = -0.1, inherit.aes = FALSE
  )

ggsave("velocidad_componentes_298K_500ps.png", p, width = 10, height = 4.5, dpi = 300)
print(p)