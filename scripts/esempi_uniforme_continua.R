library(ggplot2)

a <- 198.0
b <- 202.0

# Griglia per il profilo a gradino della PDF uniforme
df_unif <- data.frame(
  x = c(197.0, a, a, b, b, 203.0),
  y = c(0, 0, 1 / (b - a), 1 / (b - a), 0, 0)
)

# ----------------------------------------------------
# 1. dunif (fig_es_dunif.png)
# ----------------------------------------------------
p1 <- ggplot() +
  geom_line(data = df_unif, aes(x = x, y = y), color = "#1f77b4", linewidth = 1.1) +
  # Punto interno x = 200.0
  geom_segment(aes(x = 200.0, y = 0, xend = 200.0, yend = 0.25), linetype = "dashed", color = "#d62728") +
  geom_point(aes(x = 200.0, y = 0.25), color = "#d62728", size = 2.8) +
  annotate("text", x = 200.05, y = 0.26, label = "f(200.0) == 0.25", 
           parse = TRUE, hjust = 0, color = "#d62728", size = 3.6) +
  # Punto esterno x = 202.5
  geom_point(aes(x = 202.5, y = 0), color = "gray40", size = 2.8) +
  annotate("text", x = 202.5, y = 0.03, label = "f(202.5) == 0", 
           parse = TRUE, hjust = 0.5, color = "gray40", size = 3.6) +
  scale_y_continuous(limits = c(0, 0.32), breaks = seq(0, 0.3, 0.05)) +
  labs(title = expression(paste("Densità uniforme costante su supporto compatto [198, 202] mm")),
       x = "Lunghezza pezzo x [mm]", y = "Densità f(x) [1/mm]") +
  theme_minimal()

ggsave("fig_es_dunif.png", plot = p1, width = 7, height = 4.2, dpi = 300)

# ----------------------------------------------------
# 2. punif (fig_es_punif.png)
# ----------------------------------------------------
lsl <- 199.0
usl <- 201.2
h <- 1 / (b - a)

df_scarto <- data.frame(x = c(a, lsl, lsl, a), y = c(0, 0, h, h))
df_conf   <- data.frame(x = c(lsl, usl, usl, lsl), y = c(0, 0, h, h))
df_rifil  <- data.frame(x = c(usl, b, b, usl), y = c(0, 0, h, h))

p2 <- ggplot() +
  geom_polygon(data = df_conf, aes(x = x, y = y), fill = "#2ca02c", alpha = 0.3) +
  geom_polygon(data = df_scarto, aes(x = x, y = y), fill = "#d62728", alpha = 0.45) +
  geom_polygon(data = df_rifil, aes(x = x, y = y), fill = "#ff7f0e", alpha = 0.45) +
  geom_line(data = df_unif, aes(x = x, y = y), color = "#1f77b4", linewidth = 1.1) +
  geom_vline(xintercept = c(lsl, usl), linetype = "dashed", color = "gray30") +
  annotate("text", x = 198.5, y = 0.12, label = "Scarto\n25.0%", color = "#d62728", fontface = "bold", size = 3.3) +
  annotate("text", x = 200.1, y = 0.12, label = "Conformi\n55.0%", color = "#2ca02c", fontface = "bold", size = 3.6) +
  annotate("text", x = 201.6, y = 0.12, label = "Rifilatura\n20.0%", color = "#ff7f0e", fontface = "bold", size = 3.3) +
  scale_y_continuous(limits = c(0, 0.32), breaks = seq(0, 0.3, 0.05)) +
  labs(title = "Bilancio spezzoni: LSL = 199.0 mm, USL = 201.2 mm",
       x = "Lunghezza pezzo x [mm]", y = "Densità f(x) [1/mm]") +
  theme_minimal()

ggsave("fig_es_punif.png", plot = p2, width = 7, height = 4.2, dpi = 300)

# ----------------------------------------------------
# 3. qunif (fig_es_qunif.png)
# ----------------------------------------------------
q_low <- qunif(0.10, min = a, max = b, lower.tail = TRUE)
q_upp <- qunif(0.05, min = a, max = b, lower.tail = FALSE)

df_qlow <- data.frame(x = c(a, q_low, q_low, a), y = c(0, 0, h, h))
df_qupp <- data.frame(x = c(q_upp, b, b, q_upp), y = c(0, 0, h, h))

p3 <- ggplot() +
  geom_polygon(data = df_qlow, aes(x = x, y = y), fill = "#d62728", alpha = 0.45) +
  geom_polygon(data = df_qupp, aes(x = x, y = y), fill = "#d62728", alpha = 0.45) +
  geom_line(data = df_unif, aes(x = x, y = y), color = "#1f77b4", linewidth = 1.1) +
  geom_vline(xintercept = c(q_low, q_upp), linetype = "dashed", color = "#d62728") +
  #scale_x_continuous(breaks = c(198.0, round(q_low, 2), 200.0, round(q_upp, 2), 202.0)) +
  scale_y_continuous(limits = c(0, 0.32), breaks = seq(0, 0.3, 0.05)) +
  annotate("text", x = 198.2, y = 0.12, label = "10%\n198.4 mm", color = "#d62728", fontface = "bold", size = 3.2) +
  annotate("text", x = 201.9, y = 0.12, label = "5%\n201.8 mm", color = "#d62728", fontface = "bold", size = 3.2) +
  annotate("text", x = 200.1, y = 0.12, label = "Finestra libera: 85%\nAmpiezza = 3.40 mm", 
           color = "#2ca02c", fontface = "bold", size = 3.5) +
  labs(title = "Quote limite per sensore a fotocellula: quantili 10% e 95%",
       x = "Lunghezza pezzo x [mm]", y = "Densità f(x) [1/mm]") +
  theme_minimal()

ggsave("fig_es_qunif.png", plot = p3, width = 7, height = 4.2, dpi = 300)

# ----------------------------------------------------
# 4. runif (fig_es_runif.png)
# ----------------------------------------------------
set.seed(42)
n_tagli <- 1000
campione_unif <- data.frame(val = runif(n_tagli, min = a, max = b))

p4 <- ggplot(campione_unif, aes(x = val)) +
  geom_histogram(aes(y = after_stat(density)), bins = 20, 
                 fill = "#1f77b4", color = "white", alpha = 0.4) +
  geom_line(data = df_unif, aes(x = x, y = y), color = "#d62728", linewidth = 1.1) +
  scale_y_continuous(limits = c(0, 0.35)) +
  labs(title = "Simulazione Monte Carlo: runif(1000, 198, 202)",
       x = "Lunghezza misurata x [mm]", y = "Densità di frequenza") +
  theme_minimal()

ggsave("fig_es_runif.png", plot = p4, width = 7, height = 4.2, dpi = 300)