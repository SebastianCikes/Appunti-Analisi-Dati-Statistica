library(ggplot2)

nu <- 9
x_seq <- seq(0.01, 28, length.out = 1000)
df_chi <- data.frame(x = x_seq, y = dchisq(x_seq, df = nu))

# ----------------------------------------------------
# 1. dchisq: moda, media e soglia allarme (fig_es_dchisq.png)
# ----------------------------------------------------
x_moda <- nu - 2
x_mean <- nu
x_al   <- 16.88

y_moda <- dchisq(x_moda, df = nu)
y_mean <- dchisq(x_mean, df = nu)
y_al   <- dchisq(x_al, df = nu)

p1 <- ggplot(df_chi, aes(x = x, y = y)) +
  geom_line(color = "#1f77b4", linewidth = 1.1) +
  # Moda (x = 7)
  geom_segment(aes(x = x_moda, y = 0, xend = x_moda, yend = y_moda), linetype = "dashed", color = "#2ca02c") +
  geom_point(aes(x = x_moda, y = y_moda), color = "#2ca02c", size = 2.5) +
  annotate("text", x = x_moda, y = y_moda + 0.007, label = "Moda == 7", parse = TRUE, color = "#2ca02c", size = 3.4) +
  # Valore atteso (x = 9)
  geom_segment(aes(x = x_mean, y = 0, xend = x_mean, yend = y_mean), linetype = "dashed", color = "#ff7f0e") +
  geom_point(aes(x = x_mean, y = y_mean), color = "#ff7f0e", size = 2.5) +
  annotate("text", x = x_mean + 0.5, y = y_mean + 0.012, label = "Media == 9", parse = TRUE, color = "#ff7f0e", size = 3.4) +
  # Soglia allarme (x = 16.88)
  geom_segment(aes(x = x_al, y = 0, xend = x_al, yend = y_al), linetype = "dashed", color = "#d62728") +
  geom_point(aes(x = x_al, y = y_al), color = "#d62728", size = 2.5) +
  annotate("text", x = x_al + 0.5, y = y_al + 0.017, label = "Allarme == 16.88", parse = TRUE, color = "#d62728", size = 3.4) +
  labs(title = "Densità asimmetrica Chi-quadro: dchisq(x, df = 9)",
       x = expression(chi^2), y = expression(paste("Densità ", f(chi^2)))) +
  theme_minimal()

ggsave("fig_es_dchisq.png", plot = p1, width = 7, height = 4.2, dpi = 300)

# ----------------------------------------------------
# 2. pchisq: p-value coda destra a 16.875 (fig_es_pchisq.png)
# ----------------------------------------------------
chi_oss <- 16.875
df_shade_chi <- subset(df_chi, x >= chi_oss)

p2 <- ggplot(df_chi, aes(x = x, y = y)) +
  geom_area(data = df_shade_chi, fill = "#d62728", alpha = 0.45) +
  geom_line(color = "#1f77b4", linewidth = 1.1) +
  geom_vline(xintercept = chi_oss, linetype = "dashed", color = "#d62728", linewidth = 0.8) +
  scale_x_continuous(breaks = c(0, 5, 9, round(chi_oss, 2), 20, 25)) +
  annotate("text", x = 22, y = 0.025, 
           label = "p-value usura\nP(chi^2 > 16.88) == 5.06%", 
           color = "#d62728", fontface = "bold", size = 3.4) +
  labs(title = expression(paste("Calcolo del p-value usura utensile: ", pchisq(16.88, df = 9, lower.tail == F))),
       x = expression(chi^2), y = expression(paste("Densità ", f(chi^2)))) +
  theme_minimal()

ggsave("fig_es_pchisq.png", plot = p2, width = 7, height = 4.2, dpi = 300)

# ----------------------------------------------------
# 3. qchisq: soglie bilaterali alpha = 0.05 (fig_es_qchisq.png)
# ----------------------------------------------------
alpha <- 0.05
q_low <- qchisq(alpha / 2, df = nu, lower.tail = TRUE)
q_upp <- qchisq(alpha / 2, df = nu, lower.tail = FALSE)

df_tail_low <- subset(df_chi, x <= q_low)
df_tail_upp <- subset(df_chi, x >= q_upp)
df_conf_chi <- subset(df_chi, x >= q_low & x <= q_upp)

p3 <- ggplot(df_chi, aes(x = x, y = y)) +
  geom_area(data = df_conf_chi, fill = "#2ca02c", alpha = 0.25) +
  geom_area(data = df_tail_low, fill = "#d62728", alpha = 0.45) +
  geom_area(data = df_tail_upp, fill = "#d62728", alpha = 0.45) +
  geom_line(color = "#1f77b4", linewidth = 1.1) +
  geom_vline(xintercept = c(q_low, q_upp), linetype = "dashed", color = "#d62728", linewidth = 0.8) +
  scale_x_continuous(breaks = c(0, round(q_low, 2), 9, round(q_upp, 2), 25)) +
  annotate("text", x = 6.2, y = 0.04, label = "Blocco sensore\n2.5% (chi^2 < 2.70)", color = "#d62728", fontface = "bold", size = 3.0) +
  annotate("text", x = 23, y = 0.025, label = "Usura tagliente\n2.5% (chi^2 > 19.02)", color = "#d62728", fontface = "bold", size = 3.0) +
  annotate("text", x = 10, y = 0.02, label = "Fascia conforme: 95%", color = "#2ca02c", fontface = "bold", size = 3.6) +
  labs(title = expression(paste("Limiti carta di controllo dispersione al 95%: quantili su ", chi^2, "(9)")),
       x = expression(chi^2), y = expression(paste("Densità ", f(chi^2)))) +
  theme_minimal()

ggsave("fig_es_qchisq.png", plot = p3, width = 7, height = 4.2, dpi = 300)

# ----------------------------------------------------
# 4. rchisq: campionamento Monte Carlo (fig_es_rchisq.png)
# ----------------------------------------------------
set.seed(42)
campione_chi <- data.frame(val = rchisq(1000, df = nu))

p4 <- ggplot(campione_chi, aes(x = val)) +
  geom_histogram(aes(y = after_stat(density)), bins = 35, 
                 fill = "#1f77b4", color = "white", alpha = 0.35) +
  geom_line(data = df_chi, aes(x = x, y = y), color = "#d62728", linewidth = 1.1) +
  geom_vline(xintercept = c(q_low, q_upp), linetype = "dashed", color = "black", linewidth = 0.9) +
  annotate("text", x = q_low - 1.5, y = 0.09, label = "Limite inf = 2.70", angle = 90, vjust = 1.2, fontface = "bold") +
  annotate("text", x = q_upp + 1.5, y = 0.09, label = "Limite sup = 19.02", angle = 90, vjust = -0.4, fontface = "bold") +
  labs(title = expression(paste("Simulazione Monte Carlo: rchisq(1000, df = 9)")),
       x = expression(paste("Valore campionario ", chi^2)), y = "Densità di frequenza") +
  theme_minimal()

ggsave("fig_es_rchisq.png", plot = p4, width = 7, height = 4.2, dpi = 300)