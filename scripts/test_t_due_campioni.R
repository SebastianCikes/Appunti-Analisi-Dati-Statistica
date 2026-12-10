library(ggplot2)

nu <- 28           # Gradi di libertà (n1 + n2 - 2)
alpha <- 0.05
t_crit <- qt(alpha / 2, df = nu, lower.tail = FALSE) # ~ 2.048

# Griglia asse x
x_seq <- seq(-4.5, 4.5, length.out = 1000)
df_curva <- data.frame(
  x = x_seq,
  densita = dt(x_seq, df = nu)
)

# Poligoni per le code di rifiuto
df_crit_dx <- data.frame(
  x = c(t_crit, seq(t_crit, 4.5, length.out = 200), 4.5),
  y = c(0, dt(seq(t_crit, 4.5, length.out = 200), df = nu), 0)
)

df_crit_sx <- data.frame(
  x = c(-4.5, seq(-4.5, -t_crit, length.out = 200), -t_crit),
  y = c(0, dt(seq(-4.5, -t_crit, length.out = 200), df = nu), 0)
)

p_t_test <- ggplot(df_curva, aes(x = x, y = densita)) +
  # Aree di rifiuto H0 (code bilaterali)
  geom_polygon(data = df_crit_dx, aes(x = x, y = y), fill = "#F8766D", alpha = 0.5) +
  geom_polygon(data = df_crit_sx, aes(x = x, y = y), fill = "#F8766D", alpha = 0.5) +
  # Profilo della distribuzione t
  geom_line(color = "#00BFC4", linewidth = 1.2) +
  # Linee soglia critica
  geom_vline(xintercept = c(-t_crit, t_crit), linetype = "dashed", color = "#C0392B", linewidth = 0.8) +
  # Statistica osservata (-4.11)
  geom_vline(xintercept = -4.11, color = "black", linewidth = 1) +
  # Annotazioni testuali pulite
  annotate("text", x = 0, y = 0.1, label = "Regione di Accettazione H0\n(1 - alpha = 0.95)",
           color = "#007F82", fontface = "bold", size = 3.6, hjust = 0.5) +
  annotate("text", x = t_crit + 0.1, y = 0.1, label = expression(paste(alpha/2 == 0.025)),
           color = "#C0392B", hjust = 0, size = 3.2, fontface = "bold") +
  annotate("text", x = -t_crit - 0.1, y = 0.1, label = expression(paste(alpha/2 == 0.025)),
           color = "#C0392B", hjust = 1, size = 3.2, fontface = "bold") +
  annotate("text", x = t_crit + 0.1, y = 0.32, label = expression(paste("Soglia +", t[crit] == 2.05)),
           color = "#C0392B", hjust = 0, size = 3.2) +
  annotate("text", x = -4., y = 0.20, label = expression(paste("Campione: ", t[0] == -4.11)),
           color = "black", hjust = 0, size = 3.2, fontface = "bold") +
  scale_x_continuous(breaks = seq(-4, 4, 1)) +
  scale_y_continuous(limits = c(0, 0.42), breaks = seq(0, 0.4, 0.1)) +
  labs(
    title = expression(paste("Test ", italic(t), " di Student bilaterale con ", nu == 28, " gradi di libertà")),
    subtitle = expression(paste("Regioni critiche di rifiuto (|", t[0], "| > ", t[alpha/2], ") con ", alpha == 0.05)),
    x = "Statistica di test t",
    y = expression(paste("Densità ", italic(f)(t)))
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 12),
    axis.title = element_text(size = 10),
    panel.grid.minor = element_blank()
  )

print(p_t_test)
#ggsave("test_t_due_campioni.png", plot = p_t_test, width = 7, height = 4.2, dpi = 300)
