library(ggplot2)

nu1 <- 10
nu2 <- 15
x_seq <- seq(0.01, 4.5, length.out = 1000)
df_f <- data.frame(x = x_seq, y = df(x_seq, df1 = nu1, df2 = nu2))

# ----------------------------------------------------
# 1. df: densita' a F = 1.00, E[F] = 1.154 e F = 2.50 (fig_es_df.png)
# ----------------------------------------------------
f1 <- 1.00
f2 <- nu2 / (nu2 - 2)
f3 <- 2.50

y1 <- df(f1, df1 = nu1, df2 = nu2)
y2 <- df(f2, df1 = nu1, df2 = nu2)
y3 <- df(f3, df1 = nu1, df2 = nu2)

p1 <- ggplot(df_f, aes(x = x, y = y)) +
  geom_line(color = "#1f77b4", linewidth = 1.1) +
  # Rapporto unitario F = 1.00
  geom_segment(aes(x = f1, y = 0, xend = f1, yend = y1), linetype = "dashed", color = "#2ca02c") +
  geom_point(aes(x = f1, y = y1), color = "#2ca02c", size = 2.5) +
  annotate("text", x = f1 - 0.08, y = y1 + 0.03, label = "F == 1.00", parse = TRUE, hjust = 1, color = "#2ca02c", size = 3.4) +
  # Valore atteso E[F] = 1.154
  geom_segment(aes(x = f2, y = 0, xend = f2, yend = y2), linetype = "dashed", color = "#ff7f0e") +
  geom_point(aes(x = f2, y = y2), color = "#ff7f0e", size = 2.5) +
  annotate("text", x = f2 + 0.08, y = y2 + 0.03, label = "E(F) == 1.154", parse = TRUE, hjust = 0, color = "#ff7f0e", size = 3.4) +
  # Valore osservato F = 2.50
  geom_segment(aes(x = f3, y = 0, xend = f3, yend = y3), linetype = "dashed", color = "#d62728") +
  geom_point(aes(x = f3, y = y3), color = "#d62728", size = 2.5) +
  annotate("text", x = f3 + 0.08, y = y3 + 0.04, label = "F[oss] == 2.50", parse = TRUE, hjust = 0, color = "#d62728", size = 3.4) +
  scale_y_continuous(limits = c(0, 0.85)) +
  labs(title = "Densità F di Snedecor: df(x, df1 = 10, df2 = 15)",
       x = "Rapporto di varianze F", y = "Densità f(F)") +
  theme_minimal()

ggsave("fig_es_df.png", plot = p1, width = 7, height = 4.2, dpi = 300)

# ----------------------------------------------------
# 2. pf: p-value coda destra a F_oss = 2.50 (fig_es_pf.png)
# ----------------------------------------------------
f_oss <- 2.50
df_shade_pf <- subset(df_f, x >= f_oss)

p2 <- ggplot(df_f, aes(x = x, y = y)) +
  geom_area(data = df_shade_pf, fill = "#d62728", alpha = 0.45) +
  geom_line(color = "#1f77b4", linewidth = 1.1) +
  geom_vline(xintercept = f_oss, linetype = "dashed", color = "#d62728", linewidth = 0.8) +
  scale_x_continuous(breaks = c(0, 1, 2, 2.50, 3, 4)) +
  annotate("text", x = 3.25, y = 0.14, 
           label = "p-value unilaterale\nP(F > 2.50) = 5.31%", 
           color = "#d62728", fontface = "bold", size = 3.4) +
  labs(title = expression(paste("Test omogeneità varianze: ", pf(2.50, df1 = 10, df2 = 15, lower.tail == F))),
       x = "Rapporto di varianze F", y = "Densità f(F)") +
  theme_minimal()

ggsave("fig_es_pf.png", plot = p2, width = 7, height = 4.2, dpi = 300)

# ----------------------------------------------------
# 3. qf: soglia critica unilaterale e quantili bilaterali (fig_es_qf.png)
# ----------------------------------------------------
f_crit_uni <- qf(0.05, df1 = nu1, df2 = nu2, lower.tail = FALSE)
f_q_inf    <- qf(0.025, df1 = nu1, df2 = nu2, lower.tail = TRUE)
f_q_sup    <- qf(0.025, df1 = nu1, df2 = nu2, lower.tail = FALSE)

df_tail_uni <- subset(df_f, x >= f_crit_uni)

p3 <- ggplot(df_f, aes(x = x, y = y)) +
  geom_area(data = df_tail_uni, fill = "#d62728", alpha = 0.40) +
  geom_line(color = "#1f77b4", linewidth = 1.1) +
  geom_vline(xintercept = f_crit_uni, linetype = "dashed", color = "#d62728", linewidth = 0.9) +
  geom_vline(xintercept = c(f_q_inf, f_q_sup), linetype = "dotted", color = "#2ca02c", linewidth = 0.9) +
  scale_x_continuous(breaks = c(0, round(f_q_inf, 2), 1, round(f_crit_uni, 2), round(f_q_sup, 2), 4)) +
  annotate("text", x = 2.1, y = 0.55, label = "Coda critica 5%\nF_crit = 2.544", color = "#d62728", fontface = "bold", size = 3.2) +
  annotate("text", x = 0.1, y = 0.55, label = "q_2.5%\n0.284", color = "#2ca02c", fontface = "bold", size = 3.0) +
  annotate("text", x = 3.3, y = 0.3, label = "q_97.5%\n3.060", color = "#2ca02c", fontface = "bold", size = 3.0) +
  labs(title = "Soglia critica unilaterale (5%) e quantili bilaterali su F(10, 15)",
       x = "Rapporto di varianze F", y = "Densità f(F)") +
  theme_minimal()

ggsave("fig_es_qf.png", plot = p3, width = 7, height = 4.2, dpi = 300)

# ----------------------------------------------------
# 4. rf: simulazione Monte Carlo (fig_es_rf.png)
# ----------------------------------------------------
set.seed(42)
campione_f <- data.frame(val = rf(1000, df1 = nu1, df2 = nu2))

p4 <- ggplot(campione_f, aes(x = val)) +
  geom_histogram(aes(y = after_stat(density)), bins = 35, 
                 fill = "#1f77b4", color = "white", alpha = 0.35) +
  geom_line(data = df_f, aes(x = x, y = y), color = "#d62728", linewidth = 1.1) +
  geom_vline(xintercept = f_crit_uni, linetype = "dashed", color = "black", linewidth = 0.9) +
  annotate("text", x = f_crit_uni + 0.2, y = 0.55, label = "Soglia critica = 2.544", angle = 90, vjust = -0.3, fontface = "bold") +
  scale_x_continuous(limits = c(0, 4.5)) +
  labs(title = "Simulazione Monte Carlo: rf(1000, df1 = 10, df2 = 15)",
       x = "Rapporto di varianze simulato F", y = "Densità di frequenza") +
  theme_minimal()

ggsave("fig_es_rf.png", plot = p4, width = 7, height = 4.2, dpi = 300)