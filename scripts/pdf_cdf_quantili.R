library(ggplot2)

mu <- 20
sigma <- 0.05

# Griglia asse x
x_seq <- seq(mu - 3.5 * sigma, mu + 3.5 * sigma, length.out = 1000)
df_curva <- data.frame(x = x_seq, y = dnorm(x_seq, mean = mu, sd = sigma))

# Soglie dell'esempio
soglia_bassa <- 19.95
soglia_alta <- 20.082

# Poligoni per coda bassa (< 19.95) e coda alta (> 20.082)
df_bassa <- data.frame(
  x = c(min(x_seq), seq(min(x_seq), soglia_bassa, length.out = 300), soglia_bassa),
  y = c(0, dnorm(seq(min(x_seq), soglia_bassa, length.out = 300), mu, sigma), 0)
)

df_alta <- data.frame(
  x = c(soglia_alta, seq(soglia_alta, max(x_seq), length.out = 300), max(x_seq)),
  y = c(0, dnorm(seq(soglia_alta, max(x_seq), length.out = 300), mu, sigma), 0)
)

p_cq <- ggplot(df_curva, aes(x = x, y = y)) +
  # Area coda bassa
  geom_polygon(data = df_bassa, aes(x = x, y = y), fill = "#00BFC4", alpha = 0.40) +
  # Area coda alta
  geom_polygon(data = df_alta, aes(x = x, y = y), fill = "#F8766D", alpha = 0.45) +
  # Profilo PDF f(x)
  geom_line(color = "black", linewidth = 1.1) +
  # Linee soglie
  geom_vline(xintercept = soglia_bassa, linetype = "dashed", color = "#007F82", linewidth = 0.8) +
  geom_vline(xintercept = soglia_alta, linetype = "dashed", color = "#C0392B", linewidth = 0.8) +
  # Annotazioni
  annotate("text", x = 19.91, y = 2.0, 
           label = "CDF Coda Bassa\nP(X <= 19.95) = 15.9%", 
           color = "#007F82", fontface = "bold", size = 3.2, hjust = 1) +
  annotate("text", x = 20.09, y = 2.0, 
           label = "CDF Coda Alta\nP(X > 20.082) = 5.0%", 
           color = "#C0392B", fontface = "bold", size = 3.2, hjust = 0) +
  annotate("text", x = soglia_alta, y = 6.5, 
           label = expression(paste("Quantile coda alta: ", x[alpha] == 20.082)), 
           color = "#C0392B", hjust = 0.2, size = 3.3, fontface = "bold") +
  annotate("text", x = mu, y = 8.3, 
           label = expression(paste("Curva: PDF ", italic(f)(x), " con ", mu == 20)), 
           color = "black", size = 3.5, fontface = "italic") +
  scale_x_continuous(breaks = seq(19.85, 20.15, 0.05)) +
  scale_y_continuous(limits = c(0, 9), breaks = seq(0, 8, 2)) +
  labs(
    title = expression(paste("Interpretazione grafica: PDF, CDF e Quantili su ", italic(N)(20, 0.05^2))),
    subtitle = "Coda bassa (sottoquota a sinistra) e Coda alta (sovraquota a destra)",
    x = "Diametro x [mm]",
    y = expression(paste("Densità ", italic(f)(x)))
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 12),
    axis.title = element_text(size = 10),
    panel.grid.minor = element_blank()
  )

print(p_cq)
#ggsave("pdf_cdf_quantili.png", plot = p_cq, width = 7, height = 4.2, dpi = 300)