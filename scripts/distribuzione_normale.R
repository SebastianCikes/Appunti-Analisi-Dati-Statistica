library(ggplot2)

# Parametri della distribuzione N(mu, sigma^2)
mu_val <- 20
sigma_val <- 0.05

# Limiti di specifica per il calcolo dell'area di conformità
x1 <- 19.95
x2 <- 20.08

# Griglia di punti per la curva continua
x_seq <- seq(mu_val - 4 * sigma_val, mu_val + 4 * sigma_val, length.out = 1000)
df_curva <- data.frame(
  x = x_seq,
  densita = dnorm(x_seq, mean = mu_val, sd = sigma_val)
)

# Punti per l'area sottesa conforme [x1, x2]
x_sub <- seq(x1, x2, length.out = 500)
df_area <- data.frame(
  x = c(x1, x_sub, x2),
  densita = c(0, dnorm(x_sub, mean = mu_val, sd = sigma_val), 0)
)

p_norm <- ggplot(df_curva, aes(x = x, y = densita)) +
  # Area sottesa evidenziata (tolleranza conforme)
  geom_polygon(data = df_area, aes(x = x, y = densita), fill = "#00BFC4", alpha = 0.35) +
  # Curva di densità normale
  geom_line(color = "#00BFC4", linewidth = 1.2) +
  # Linea della media
  geom_vline(xintercept = mu_val, linetype = "dashed", color = "gray30", linewidth = 0.8) +
  # Linee dei limiti di specifica
  geom_vline(xintercept = c(x1, x2), linetype = "dotted", color = "#F8766D", linewidth = 0.8) +
  # Annotazioni
  annotate("text", x = mu_val, y = 3.5, 
           label = "Area = P(19.95 <= X <= 20.08) = 78.65%", fontface = "bold", size = 3.4) +
  annotate("text", x = mu_val + 0.003, y = 8.2, 
           label = expression(mu == 20), hjust = 0, fontface = "bold") +
  annotate("text", x = x1 - 0.003, y = 1.5, 
           label = expression(z[1] == -1.00), hjust = 1, size = 3.2, color = "#C0392B") +
  annotate("text", x = x2 + 0.003, y = 1.5, 
           label = expression(z[2] == +1.60), hjust = 0, size = 3.2, color = "#C0392B") +
  scale_x_continuous(breaks = seq(19.80, 20.20, 0.05)) +
  scale_y_continuous(limits = c(0, 9), breaks = seq(0, 8, 2)) +
  labs(
    title = expression(paste("Distribuzione Normale ", italic(N)(20, 0.05^2))),
    subtitle = expression(paste("Quote conformi nell'intervallo [19.95, 20.08] con ", sigma == 0.05, " mm")),
    x = "Diametro spina x [mm]",
    y = expression(paste("Densità di probabilità ", italic(f)(x)))
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 12),
    axis.title = element_text(size = 10),
    panel.grid.minor = element_blank()
  )

print(p_norm)
#ggsave("distribuzione_normale.png", plot = p_norm, width = 7, height = 4.2, dpi = 300)