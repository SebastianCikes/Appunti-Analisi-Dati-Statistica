library(ggplot2)

# Parametri della binomiale
n <- 10
p <- 0.05
k_vals <- 0:n

# Calcolo delle probabilità discrete P(X)
prob <- dbinom(k_vals, size = n, prob = p)
df <- data.frame(k = factor(k_vals), prob = prob)

p_bin <- ggplot(df, aes(x = k, y = prob)) +
  geom_col(fill = "#00BFC4", width = 0.55, alpha = 0.85, color = "black") +
  geom_text(aes(label = sprintf("%.3f", prob)), vjust = -0.6, size = 3.2, fontface = "bold") +
  scale_y_continuous(limits = c(0, 0.7), breaks = seq(0, 0.7, 0.1)) +
  labs(
    title = expression(paste("Distribuzione Binomiale ", italic(B)(10, 0.05))),
    subtitle = "Probabilità del numero di pezzi difettosi su un campione n = 10",
    x = "Numero di successi k (pezzi difettosi)",
    y = "Probabilità P(X)"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 12),
    axis.title = element_text(size = 10),
    panel.grid.minor = element_blank()
  )

print(p_bin)
#ggsave("distribuzione_binomiale.png", plot = p_bin, width = 7, height = 4.2, dpi = 300)