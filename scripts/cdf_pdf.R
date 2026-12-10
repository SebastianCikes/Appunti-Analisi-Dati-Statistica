library(ggplot2)
library(patchwork) # Per affiancare i grafici: install.packages("patchwork") se non presente

# 1. Simulazione dati: 100 provini con rottura attorno a 340 MPa (sd ~ 45)
set.seed(42)
carico_rottura <- rnorm(100, mean = 340, sd = 45)
df <- data.frame(carico = carico_rottura)

# 2. Grafico PDF (Istogramma + Densità empirica)
p_pdf <- ggplot(df, aes(x = carico)) +
  geom_histogram(aes(y = after_stat(density)), bins = 15, fill = "#00BFC4", alpha = 0.4, color = "white") +
  geom_density(color = "#00BFC4", linewidth = 1.2) +
  geom_vline(xintercept = c(300, 350), linetype = "dashed", color = "gray40") +
  labs(
    title = "PDF (Densità di probabilità)",
    subtitle = "Frequenza locale dei cedimenti",
    x = "Carico di rottura [MPa]",
    y = "Densità f(x)"
  ) +
  theme_minimal()

# 3. Grafico CDF (Funzione empirica a gradini)
p_cdf <- ggplot(df, aes(x = carico)) +
  stat_ecdf(geom = "step", color = "#F8766D", linewidth = 1.2) +
  # Punti di controllo dell'esempio
  geom_point(aes(x = 300, y = mean(carico <= 300)), color = "black", size = 2.5) +
  geom_point(aes(x = 350, y = mean(carico <= 350)), color = "black", size = 2.5) +
  annotate("text", x = 300, y = mean(df$carico <= 300) + 0.06, 
           label = paste0("F(300) = ", round(mean(df$carico <= 300), 2)), fontface = "bold") +
  annotate("text", x = 350, y = mean(df$carico <= 350) + 0.06, 
           label = paste0("F(350) = ", round(mean(df$carico <= 350), 2)), fontface = "bold") +
  labs(
    title = "CDF (Probabilità cumulata)",
    subtitle = "Quota di provini rotti fino alla soglia x0",
    x = "Carico di rottura [MPa]",
    y = "Probabilità cumulata F(x)"
  ) +
  scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.25)) +
  theme_minimal()

# Visualizzazione combinata
p_pdf + p_cdf