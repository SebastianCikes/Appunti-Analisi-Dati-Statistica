library(ggplot2)

# Intervallo asse x
x_vals <- seq(-3.5, 3.5, length.out = 1000)

# Calcolo densità Normale N(0, 1)
pdf_norm <- dnorm(x_vals, mean = 0, sd = 1)

# Calcolo densità Uniforme U(-sqrt(3), sqrt(3)) -> var = (2*sqrt(3))^2 / 12 = 1
a <- -sqrt(3)
b <- sqrt(3)
pdf_unif <- dunif(x_vals, min = a, max = b)

df <- data.frame(
  x = rep(x_vals, 2),
  densita = c(pdf_norm, pdf_unif),
  distribuzione = rep(c("Normale N(0, 1)", "Uniforme U(-1.73, 1.73)"), each = length(x_vals))
)

p <- ggplot(df, aes(x = x, y = densita, color = distribuzione, fill = distribuzione)) +
  geom_area(alpha = 0.25, position = "identity", linewidth = 1) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray30", linewidth = 0.8) +
  annotate("text", x = 0.1, y = 0.42, label = expression(mu == 0), hjust = 0, fontface = "bold") +
  annotate("text", x = 2.2, y = 0.25, label = expression(paste(sigma^2 == 1)), 
           color = "black", size = 3.6, fontface = "italic") +
  scale_color_manual(values = c("#00BFC4", "#F8766D")) +
  scale_fill_manual(values = c("#00BFC4", "#F8766D")) +
  labs(
    title = expression(paste("Popolazioni con identica media (", mu == 0, ") e varianza (", sigma^2 == 1, ")")),
    subtitle = "Forme di distribuzione differenti a parità di parametri sintetici",
    x = "x",
    y = "Densità di probabilità f(x)",
    color = "Distribuzione:",
    fill = "Distribuzione:"
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    plot.title = element_text(face = "bold", size = 12),
    axis.title = element_text(size = 10)
  )

print(p)
#ggsave("stessa_media_varianza.png", plot = p, width = 7, height = 4.2, dpi = 300)