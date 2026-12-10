library(ggplot2)

# Parametri
p_val <- 0.20
k_vals <- 0:11  # k = 0, 1, 2, ... numero di fallimenti

# In R, dgeom calcola nativamente P(X) con X = numero di fallimenti prima del successo
prob <- dgeom(k_vals, prob = p_val)
df <- data.frame(k = factor(k_vals), prob = prob)

p_geom <- ggplot(df, aes(x = k, y = prob)) +
  geom_col(fill = "#619CFF", width = 0.55, alpha = 0.85, color = "black") +
  geom_text(aes(label = sprintf("%.3f", prob)), vjust = -0.6, size = 3.2, fontface = "bold") +
  scale_y_continuous(limits = c(0, 0.25), breaks = seq(0, 0.25, 0.05)) +
  labs(
    title = expression(paste("Distribuzione Geometrica ", italic(G)(p == 0.20))),
    subtitle = expression(paste("Numero di fallimenti k prima del primo successo")),
    x = "Numero di fallimenti precedenti (x)",
    y = "Probabilità P(X)"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 12),
    axis.title = element_text(size = 10),
    panel.grid.minor = element_blank()
  )

print(p_geom)
#ggsave("distribuzione_geometrica.png", plot = p_geom, width = 7, height = 4.2, dpi = 300)