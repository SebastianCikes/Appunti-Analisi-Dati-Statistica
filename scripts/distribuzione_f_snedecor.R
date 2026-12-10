library(ggplot2)

# Gradi di libertà numeratore (df1) e denominatore (df2)
df1 <- 10
df2 <- 15
alpha <- 0.05

# Soglia critica F per alfa = 0.05
f_critico <- qf(1 - alpha, df1 = df1, df2 = df2) # ~ 2.5437
f_oss <- 2.50

# Griglia asse x
x_seq <- seq(0.01, 5, length.out = 1000)
df_curva <- data.frame(
  x = x_seq,
  densita = df(x_seq, df1 = df1, df2 = df2)
)

# Area critica di rifiuto (coda destra > f_critico)
x_crit <- seq(f_critico, 5, length.out = 200)
df_crit <- data.frame(
  x = c(f_critico, x_crit, 5),
  densita = c(0, df(x_crit, df1 = df1, df2 = df2), 0)
)

p_f <- ggplot(df_curva, aes(x = x, y = densita)) +
  # Area critica (rifiuto omogeneità varianze)
  geom_polygon(data = df_crit, aes(x = x, y = densita), fill = "#F8766D", alpha = 0.45) +
  # Curva F di Snedecor
  geom_line(color = "#00BFC4", linewidth = 1.2) +
  # Valore atteso teorico
  geom_vline(xintercept = df2 / (df2 - 2), linetype = "dashed", color = "gray40", linewidth = 0.8) +
  # Soglia critica
  geom_vline(xintercept = f_critico, linetype = "dotted", color = "#C0392B", linewidth = 0.9) +
  # Valore osservato sul campione
  geom_vline(xintercept = f_oss, linetype = "solid", color = "#2980B9", linewidth = 1) +
  # Annotazioni
  annotate("text", x = df2 / (df2 - 2) - 0.08, y = 0.1, 
           label = expression(paste("Atteso: ", mu == 1.15)), hjust = 1, size = 3.3) +
  annotate("text", x = f_critico + 0.1, y = 0.20, 
           label = expression(paste("Soglia critica ", F[crit] == 2.54)), 
           color = "#C0392B", hjust = 0, size = 3.2, fontface = "bold") +
  annotate("text", x = f_oss - 0.08, y = 0.65, 
           label = expression(paste("Campione: ", F[oss] == 2.50)), 
           color = "#2980B9", hjust = 1, size = 3.2, fontface = "bold") +
  scale_x_continuous(breaks = seq(0, 5, 0.5)) +
  scale_y_continuous(limits = c(0, 0.85), breaks = seq(0, 0.85, 0.1)) +
  labs(
    title = expression(paste("Distribuzione ", italic(F), " di Snedecor ", italic(F)(10, 15))),
    subtitle = "Confronto tra due var. camp. per verificare l'omogeneità della precisione",
    x = expression(paste("Rapporto di varianze ", italic(F) == S[1]^2 / S[2]^2)),
    y = expression(paste("Densità di probabilità ", italic(f)(x)))
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 12),
    axis.title = element_text(size = 10),
    panel.grid.minor = element_blank()
  )

print(p_f)
#ggsave("distribuzione_f_snedecor.png", plot = p_f, width = 7, height = 4.2, dpi = 300)