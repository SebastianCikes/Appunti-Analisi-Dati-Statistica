library(ggplot2)

mu <- 20.00
sigma <- 0.05
x_seq <- seq(mu - 4 * sigma, mu + 4 * sigma, length.out = 1000)
df_norm <- data.frame(x = x_seq, y = dnorm(x_seq, mean = mu, sd = sigma))

# ----------------------------------------------------
# 1. dnorm: confronto quote 20.00 mm vs 20.08 mm
# ----------------------------------------------------
y1 <- dnorm(20.00, mu, sigma)
y2 <- dnorm(20.08, mu, sigma)

p1 <- ggplot(df_norm, aes(x = x, y = y)) +
  geom_line(color = "#1f77b4", linewidth = 1) +
  # Punto nominale x1 = 20.00
  geom_segment(aes(x = 20.00, y = 0, xend = 20.00, yend = y1), linetype = "dashed", color = "#d62728") +
  geom_point(aes(x = 20.00, y = y1), color = "#d62728", size = 2.5) +
  annotate("text", x = 20.005, y = y1 + 0.2, label = paste0("f(20.00) == ", round(y1, 2)), 
           parse = TRUE, hjust = 0, color = "#d62728", size = 3.6) +
  # Punto scostato x2 = 20.08
  geom_segment(aes(x = 20.08, y = 0, xend = 20.08, yend = y2), linetype = "dashed", color = "#ff7f0e") +
  geom_point(aes(x = 20.08, y = y2), color = "#ff7f0e", size = 2.5) +
  annotate("text", x = 20.085, y = y2 + 0.1, label = paste0("f(20.08) == ", round(y2, 2)), 
           parse = TRUE, hjust = 0, color = "#ff7f0e", size = 3.6) +
  labs(title = expression(paste("Confronto verosimiglianza: ", f(20.00) / f(20.08) %~~% 3.60)),
       x = "Diametro x [mm]", y = "Densità f(x) [1/mm]") +
  theme_minimal()

ggsave("fig_es_dnorm.png", plot = p1, width = 7, height = 4.2, dpi = 300)

# ----------------------------------------------------
# 2. pnorm: bilancio scarto (<19.90), conformi e rilavorabili (>20.08)
# ----------------------------------------------------
df_scarto <- subset(df_norm, x <= 19.90)
df_rilav  <- subset(df_norm, x >= 20.08)
df_conf   <- subset(df_norm, x >= 19.90 & x <= 20.08)

p2 <- ggplot(df_norm, aes(x = x, y = y)) +
  geom_area(data = df_conf, fill = "#2ca02c", alpha = 0.25) +
  geom_area(data = df_scarto, fill = "#d62728", alpha = 0.45) +
  geom_area(data = df_rilav, fill = "#ff7f0e", alpha = 0.45) +
  geom_line(color = "#1f77b4", linewidth = 1) +
  geom_vline(xintercept = c(19.90, 20.08), linetype = "dashed", color = "gray30") +
  annotate("text", x = 19.86, y = 2.0, label = "Scarto\n2.28%", color = "#d62728", fontface = "bold", size = 3.3) +
  annotate("text", x = 20.00, y = 3.5, label = "Conformi\n92.24%", color = "#2ca02c", fontface = "bold", size = 3.6) +
  annotate("text", x = 20.12, y = 2.0, label = "Rilavorabili\n5.48%", color = "#ff7f0e", fontface = "bold", size = 3.3) +
  labs(title = "Bilancio lotti: LSL = 19.90 mm, USL = 20.08 mm",
       x = "Diametro x [mm]", y = "Densità f(x) [1/mm]") +
  theme_minimal()

ggsave("fig_es_pnorm.png", plot = p2, width = 7, height = 4.2, dpi = 300)

# ----------------------------------------------------
# 3. qnorm: fasce di scarto simmetriche (0.5% inf, 0.5% sup)
# ----------------------------------------------------
q_low <- qnorm(0.005, mean = mu, sd = sigma, lower.tail = TRUE)
q_upp <- qnorm(0.005, mean = mu, sd = sigma, lower.tail = FALSE)

df_qlow <- subset(df_norm, x <= q_low)
df_qupp <- subset(df_norm, x >= q_upp)

p3 <- ggplot(df_norm, aes(x = x, y = y)) +
  geom_area(data = df_qlow, fill = "#d62728", alpha = 0.45) +
  geom_area(data = df_qupp, fill = "#d62728", alpha = 0.45) +
  geom_line(color = "#1f77b4", linewidth = 1) +
  geom_vline(xintercept = c(q_low, q_upp), linetype = "dashed", color = "#d62728") +
  scale_x_continuous(breaks = c(19.871, round(q_low, 3), 20.00, round(q_upp, 3), 20.129)) +
  annotate("text", x = 19.84, y = 1.8, label = "0.5%\n19.871 mm", color = "#d62728", fontface = "bold", size = 3.2) +
  annotate("text", x = 20.16, y = 1.8, label = "0.5%\n20.129 mm", color = "#d62728", fontface = "bold", size = 3.2) +
  annotate("text", x = 20.00, y = 2.5, label = "Banda conforme: 99.0%\nAmpiezza = 0.258 mm", 
           color = "#2ca02c", fontface = "bold", size = 3.5) +
  labs(title = "Limiti bilaterali da capitolato: scarto totale 1.0%",
       x = "Diametro x [mm]", y = "Densità f(x) [1/mm]") +
  theme_minimal()

ggsave("fig_es_qnorm.png", plot = p3, width = 7, height = 4.2, dpi = 300)

# ----------------------------------------------------
# 4. rnorm: campionamento Monte Carlo con limiti Cp e Cpk
# ----------------------------------------------------
set.seed(42)
n_pezzi <- 1000
campione <- data.frame(val = rnorm(n_pezzi, mean = mu, sd = sigma))
lsl <- 19.85
usl <- 20.15

p4 <- ggplot(campione, aes(x = val)) +
  geom_histogram(aes(y = after_stat(density)), bins = 35, 
                 fill = "#1f77b4", color = "white", alpha = 0.35) +
  geom_line(data = df_norm, aes(x = x, y = y), color = "#d62728", linewidth = 1.1) +
  geom_vline(xintercept = c(lsl, usl), linetype = "dashed", color = "black", linewidth = 0.9) +
  annotate("text", x = lsl - 0.02, y = 6.5, label = "LSL = 19.85", angle = 90, vjust = 1.2, fontface = "bold") +
  annotate("text", x = usl + 0.025, y = 6.5, label = "USL = 20.15", angle = 90, vjust = -0.5, fontface = "bold") +
  labs(title = "Simulazione Process Capability (n = 1000): Cp ≈ 1.00",
       x = "Diametro misurato x [mm]", y = "Densità di frequenza") +
  theme_minimal()

ggsave("fig_es_rnorm.png", plot = p4, width = 7, height = 4.2, dpi = 300)