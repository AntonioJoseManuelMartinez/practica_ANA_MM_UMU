library(tidyverse)

leer_res <- function(file, residuo) {
  read_table2(file, col_names = c("frame","phi","psi"),
              col_types = cols(frame = col_double(),
                               phi = col_double(),
                               psi = col_double())) %>%
    mutate(Residuo = residuo)
}

d <- bind_rows(
  leer_res("ala-2_298K_500ps.dat", "ALA-2"),
  leer_res("asn-3_298K_500ps.dat", "ASN-3"),
  leer_res("ala-4_298K_500ps.dat", "ALA-4")
)

clasificar_region <- function(phi, psi) {
  case_when(
    phi >= -70  & phi <= -30  & psi >= -60 & psi <= -10  ~ "Hélice alfa",
    phi >= -150 & phi <= -90  & psi >=  90 & psi <= 150  ~ "Hoja beta",
    TRUE ~ "Otras"
  )
}

tabla_freq <- d %>%
  mutate(Región = clasificar_region(phi, psi)) %>%
  count(Residuo, Región, name = "Frecuencia") %>%
  arrange(Residuo, desc(Frecuencia))

print(tabla_freq)

# Si quieres además porcentaje por residuo:
tabla_pct <- tabla_freq %>%
  group_by(Residuo) %>%
  mutate(Porcentaje = 100 * Frecuencia / sum(Frecuencia)) %>%
  ungroup()

print(tabla_pct)

# Exportar a CSV si te interesa
write.csv(tabla_freq, "frecuencias_ramachandran_ANA_298K_500ps.csv", row.names = FALSE)
write.csv(tabla_pct,  "porcentajes_ramachandran_ANA_298K_500ps.csv", row.names = FALSE)