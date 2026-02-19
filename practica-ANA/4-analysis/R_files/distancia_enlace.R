library(ggplot2)
library(dplyr)
library(readr)
library(stringr)

leer_xvg <- function(fichero) {
  lineas <- read_lines(fichero)
  lineas <- lineas[!str_detect(lineas, "^\\s*[@#]")]
  read_table2(
    paste(lineas, collapse = "\n"),
    col_names = c("Tiempo_ps", "Dist_nm"),
    col_types = cols(.default = col_double())
  )
}

plot_distancia <- function(fichero, titulo, salida_png, color_linea) {
  
  df <- leer_xvg(fichero)
  
  media <- mean(df$Dist_nm)
  sdv   <- sd(df$Dist_nm)
  
  x_box <- max(df$Tiempo_ps) * 0.65
  y_box <- max(df$Dist_nm)
  
  p <- ggplot(df, aes(x = Tiempo_ps, y = Dist_nm)) +
    
    # Señal real (fina y transparente)
    geom_line(color = color_linea, linewidth = 0.3, alpha = 0.3) +
    
    # Suavizado ligero (LOESS suave)
    geom_smooth(se = FALSE,
                method = "loess",
                span = 0.12,   
                linewidth = 1,
                color = color_linea) +
    
    # Media y SD
    geom_hline(yintercept = media, color = "black", linewidth = 0.7) +
    geom_hline(yintercept = media + sdv, linetype = "dashed", color = "grey40") +
    geom_hline(yintercept = media - sdv, linetype = "dashed", color = "grey40") +
    
    # Caja informativa
    geom_label(
      aes(x = x_box, y = y_box,
          label = sprintf("Media: %.5f nm\nSD: %.5f nm", media, sdv)),
      inherit.aes = FALSE,
      hjust = 0, vjust = 1,
      size = 4,
      fill = "white"
    ) +
    
    labs(
      title = titulo,
      x = "Tiempo (ps)",
      y = "Distancia (nm)"
    ) +
    theme_minimal(base_size = 14) +
    theme(plot.title = element_text(hjust = 0.5))
  
  ggsave(salida_png, p, width = 9, height = 5, dpi = 300)
  p
}

# ----- Generar gráficos -----

plot_distancia("dist_298K-C-N-ALA2-ASN3.xvg",
               "Distancia C–N (ALA2–ASN3) a 298 K",
               "Dist_298K_C-N_ALA2-ASN3.png",
               "steelblue")

plot_distancia("dist_298K-CA-CB-ASN3.xvg",
               "Distancia Cα–Cβ (ASN3) a 298 K",
               "Dist_298K_CA-CB_ASN3.png",
               "darkgreen")

plot_distancia("dist_400K_C-N_ALA2-ASN3.xvg",
               "Distancia C–N (ALA2–ASN3) a 400 K",
               "Dist_400K_C-N_ALA2-ASN3.png",
               "firebrick")

plot_distancia("dist_400K-CA-CB-ASN3.xvg",
               "Distancia Cα–Cβ (ASN3) a 400 K",
               "Dist_400K_CA-CB_ASN3.png",
               "purple")
