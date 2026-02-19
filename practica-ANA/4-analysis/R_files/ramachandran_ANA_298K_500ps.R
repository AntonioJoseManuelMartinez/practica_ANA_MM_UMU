library(tidyverse)

leer_res <- function(file, residuo) {
  read_table2(file, col_names = c("frame","phi","psi"),
              col_types = cols(frame = col_double(),
                               phi = col_double(),
                               psi = col_double())) %>%
    mutate(Residuo = residuo)
}

d_ala2 <- leer_res("ala-2_298K_500ps.dat", "ALA-2")
d_asn3 <- leer_res("asn-3_298K_500ps.dat", "ASN-3")
d_ala4 <- leer_res("ala-4_298K_500ps.dat", "ALA-4")

d <- bind_rows(d_ala2, d_asn3, d_ala4)

p <- ggplot(d, aes(x = phi, y = psi, color = Residuo)) +
  geom_point(alpha = 0.35, size = 1.1) +
  # Contornos de densidad (sobre todos los puntos)
  stat_density_2d(aes(fill = after_stat(level)),
                  geom = "polygon",
                  alpha = 0.18,
                  color = "grey30",
                  contour = TRUE,
                  inherit.aes = TRUE,
                  show.legend = FALSE) +
  coord_fixed(xlim = c(-180, 180), ylim = c(-180, 180)) +
  scale_x_continuous(breaks = seq(-180, 180, 60)) +
  scale_y_continuous(breaks = seq(-180, 180, 60)) +
  labs(
    title = "Mapa de Ramachandran para el tripéptido ANA (298 K, 500 ps)",
    x = expression(phi~"(°)"),
    y = expression(psi~"(°)"),
    color = "Residuo"
  ) +
  theme_minimal(base_size = 14) +
  theme(plot.title = element_text(hjust = 0.5))

ggsave("Ramachandran_ANA_298K_500ps.png", p, width = 8, height = 6, dpi = 300)
print(p)
