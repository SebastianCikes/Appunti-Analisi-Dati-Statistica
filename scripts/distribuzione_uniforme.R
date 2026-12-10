library(ggplot2)

# Parametri della distribuzione uniforme U(a, b)
a <- 198
b <- 202
h <- 1 / (b - a) # altezza della densità f(x) = 0.25

# Intervallo per l'area di calcolo probabilità [x1, x2]
x1 <- 199
x2 <- 201

# Segmenti del profilo della PDF
df_line <- data.frame(
  x = c(196, a, a, b, b, 204),
  y = c(0, 0, h, h, 0, 0)
)

# Area sottesa P(199 <= X <= 201)
df_area <- data.frame(
  x = c(x1, x1, x2, x2),
  y = c(0, h, h, 0)
)

p_unif <- ggplot() +
  # Area di probabilità (rettangolo ombreggiato)
  geom_polygon(data = df_area, aes(x = x, y = y), fill = "#00BFC4", alpha = 0.35) +
  # Contorno della funzione di densità
  geom_path(data = df_line, aes(x = x, y = y), color = "#00BFC4", linewidth = 1.2) +
  # Linea della media
  geom_vline(xintercept = (a + b) / 2, linetype = "dashed", color = "gray30", linewidth = 0.8) +
  # Annotazioni
  annotate("text", x = (a + b) / 2, y = 0.12, 
           label = "Area = P(199 <= X <= 201) = 0.50", fontface = "bold", size = 3.5) +
  annotate("text", x = (a + b) / 2 + 0.1, y = 0.27, 
           label = expression(mu == 200), hjust = 0, fontface = "bold") +
  annotate("text", x = 197.5, y = h, 
           label = expression(paste(f(x) == frac(1, b-a), " = 0.25")), hjust = 1, size = 3.3) +
  scale_x_continuous(breaks = seq(196, 204, 1)) +
  scale_y_continuous(limits = c(0, 0.32), breaks = seq(0, 0.30, 0.05)) +
  labs(
    title = expression(paste("Distribuzione Uniforme Continua ", italic(U)(198, 202))),
    subtitle = expression(paste("PDF costante con altezza ", f(x) == 0.25, " e supporto [198, 202]")),
    x = "Lunghezza del pezzo x [mm]",
    y = "Densità f(x) [1/mm]"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 12),
    axis.title = element_text(size = 10),
    panel.grid.minor = element_blank()
  )

print(p_unif)
#ggsave("distribuzione_uniforme.png", plot = p_unif, width = 7, height = 4.2, dpi = 300)