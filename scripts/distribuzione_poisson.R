library(ggplot2)

# Parametro lambda (tasso medio di accadimento)
lambda_val <- 3
k_vals <- 0:10

# Calcolo delle probabilità discrete P(X)
prob <- dpois(k_vals, lambda = lambda_val)
df <- data.frame(k = factor(k_vals), prob = prob)

p_pois <- ggplot(df, aes(x = k, y = prob)) +
  geom_col(fill = "#00BA38", width = 0.55, alpha = 0.85, color = "black") +
  geom_text(aes(label = sprintf("%.3f", prob)), vjust = -0.6, size = 3.2, fontface = "bold") +
  scale_y_continuous(limits = c(0, 0.30), breaks = seq(0, 0.30, 0.05)) +
  labs(
    title = expression(paste("Distribuzione di Poisson ", italic(P)(lambda == 3))),
    subtitle = "Probabilità del numero di eventi rari x su un intervallo fisso",
    x = "Numero di accadimenti x (difetti)",
    y = "Probabilità P(X)"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 12),
    axis.title = element_text(size = 10),
    panel.grid.minor = element_blank()
  )

print(p_pois)
#ggsave("distribuzione_poisson.png", plot = p_pois, width = 7, height = 4.2, dpi = 300)