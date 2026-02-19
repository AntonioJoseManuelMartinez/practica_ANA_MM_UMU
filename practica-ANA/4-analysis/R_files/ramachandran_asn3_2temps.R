library(tidyverse)

leer_asn3 <- function(file, temp_label) {
  read_table2(
    file,
    col_names = c("frame", "phi", "psi")
  ) %>%
    mutate(temp = temp_label)
}

d298 <- leer_asn3("asn-3_298K.dat", "298K")
d400 <- leer_asn3("asn-3_400K.dat", "400K")

d <- bind_rows(d298, d400)

p <- ggplot(d, aes(x = phi, y = psi, color = temp)) +
  geom_point(size = 1.5, alpha = 0.6) +
  coord_fixed(xlim = c(-180, 180), ylim = c(-180, 180)) +
  labs(
    title = "Ramachandran para ASN-3",
    x = expression(phi~"(°)"),
    y = expression(psi~"(°)"),
    color = "Temperatura"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(hjust = 0.5),
    legend.position = "top"
  )

ggsave("Ramachandran_ASN3_298_400.png", p, width = 6, height = 6, dpi = 300)
print(p)
