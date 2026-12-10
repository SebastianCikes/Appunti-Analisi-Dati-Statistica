library(ggplot2)

# Parametri del test
df_val <- 9
alpha <- 0.05
soglia_critica <- qchisq(1 - alpha, df = df_val) # ~ 16.919
chi_oss <- 16.875

# Griglia asse x
x_seq <- seq(0, 25, length.out = 1000)
df_curva <- data.frame(
  x = x_seq,
  densita = dchisq(x_seq, df = df_val)
)

# Area di rifiuto (coda destra > soglia critica)
x_crit <- seq(soglia_critica, 25, length.out = 200)
df_crit <- data.frame(
  x = c(soglia_critica, x_crit, 25),
  densita = c(0, dchisq(x_crit, df = df_val), 0)
)

p_chi_test <- ggplot(df_curva, aes(x = x, y = densita)) +
  # Area di rigetto (variabilità eccessiva)
  geom_polygon(data = df_crit, aes(x = x, y = densita), fill = "#F8766D", alpha = 0.45) +
  # Curva Chi-quadro (nu = 9)
  geom_line(color = "#00BA38", linewidth = 1.2) +
  # Linea media teorica (E[chi^2] = 9)
  geom_vline(xintercept = df_val, linetype = "dashed", color = "gray40", linewidth = 0.8) +
  # Linea soglia critica
  geom_vline(xintercept = soglia_critica, linetype = "dotted", color = "#C0392B", linewidth = 0.9) +
  # Linea del valore campionario osservato
  geom_vline(xintercept = chi_oss, linetype = "solid", color = "#2980B9", linewidth = 1) +
  # Annotazioni
  annotate("text", x = df_val - 0.3, y = 0.05, 
           label = expression(paste("Atteso: ", mu == 9)), hjust = 1, size = 3.3) +
  annotate("text", x = soglia_critica + 0.3, y = 0.04, 
           label = expression(paste("Soglia di allarme ", chi[crit]^2 == 16.92)), 
           color = "#C0392B", hjust = 0, size = 3.2, fontface = "bold") +
  annotate("text", x = chi_oss - 0.4, y = 0.1, 
           label = expression(paste("Campione: ", chi[oss]^2 == 16.88)), 
           color = "#2980B9", hjust = 1, size = 3.2, fontface = "bold") +
  scale_x_continuous(breaks = seq(0, 25, 5)) +
  scale_y_continuous(limits = c(0, 0.12), breaks = seq(0, 0.12, 0.03)) +
  labs(
    title = expression(paste("Controllo di conformità della varianza con ", chi^2, "(9)")),
    subtitle = "Verifica se la dispersione del processo supera la tolleranza ammessa",
    x = expression(paste("Valore statistico ", chi^2)),
    y = expression(paste("Densità ", italic(f)(x)))
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 12),
    axis.title = element_text(size = 10),
    panel.grid.minor = element_blank()
  )

print(p_chi_test)
#ggsave("test_chiquadro_varianza.png", plot = p_chi_test, width = 7, height = 4.2, dpi = 300)