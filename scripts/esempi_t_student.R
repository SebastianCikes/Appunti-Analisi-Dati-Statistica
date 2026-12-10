library(ggplot2)

df_val <- 8
t_seq  <- seq(-4.5, 4.5, length.out = 1000)
df_t   <- data.frame(
  t      = t_seq, 
  y_t    = dt(t_seq, df = df_val),
  y_norm = dnorm(t_seq, mean = 0, sd = 1)
)

# ----------------------------------------------------
# 1. dt: confronto densita' t(8) vs N(0,1) (fig_es_dt.png)
# ----------------------------------------------------
t_point <- 2.10
y_t_pt  <- dt(t_point, df = df_val)
y_n_pt  <- dnorm(t_point, mean = 0, sd = 1)

p1 <- ggplot(df_t, aes(x = t)) +
  geom_line(aes(y = y_t, color = "t(8)"), linewidth = 1.1) +
  geom_line(aes(y = y_norm, color = "N(0,1)"), linewidth = 0.9, linetype = "dashed") +
  # Evidenziazione del punto t = 2.10
  geom_point(aes(x = t_point, y = y_t_pt), color = "#d62728", size = 2.5) +
  geom_point(aes(x = t_point, y = y_n_pt), color = "gray30", size = 2.5) +
  annotate("text", x = t_point + 0.15, y = y_t_pt + 0.03, 
           label = paste0("f_t(2.10) == ", round(y_t_pt, 4)), parse = TRUE, color = "#d62728", hjust = 0, size = 3.3) +
  annotate("text", x = t_point - 1.7, y = y_n_pt - 0.02, 
           label = paste0("phi(2.10) == ", round(y_n_pt, 4)), parse = TRUE, color = "gray30", hjust = 0, size = 3.3) +
  scale_color_manual(name = "Distribuzione", values = c("t(8)" = "#1f77b4", "N(0,1)" = "gray40")) +
  labs(title = "Confronto code pesanti: dt(2.10, df=8) vs dnorm(2.10)",
       x = "Variabile t", y = "Densità f(t)") +
  theme_minimal() +
  theme(legend.position = c(0.85, 0.8))

ggsave("fig_es_dt.png", plot = p1, width = 7, height = 4.2, dpi = 300)

# ----------------------------------------------------
# 2. pt: area del p-value unilaterale a sinistra (fig_es_pt.png)
# ----------------------------------------------------
t_oss <- -2.10
df_shade_pt <- subset(df_t, t <= t_oss)

p2 <- ggplot(df_t, aes(x = t, y = y_t)) +
  geom_area(data = df_shade_pt, fill = "#d62728", alpha = 0.45) +
  geom_line(color = "#1f77b4", linewidth = 1.1) +
  geom_vline(xintercept = t_oss, linetype = "dashed", color = "#d62728", linewidth = 0.8) +
  annotate("text", x = -3.5, y = 0.10, 
           label = paste0("p-value unilaterale\nP(T <= -2.10) == 3.45%"), 
           color = "#d62728", fontface = "bold", size = 3.4) +
  scale_x_continuous(breaks = c(-4, -3, round(t_oss, 2), -1, 0, 1, 2, 3, 4)) +
  labs(title = expression(paste("Calcolo del p-value: ", pt(-2.10, df = 8, lower.tail == T))),
       x = "Statistica t", y = "Densità f(t)") +
  theme_minimal()

ggsave("fig_es_pt.png", plot = p2, width = 7, height = 4.2, dpi = 300)

# ----------------------------------------------------
# 3. qt: soglie critiche bilaterali per alpha = 0.05 (fig_es_qt.png)
# ----------------------------------------------------
alpha <- 0.05
t_crit <- qt(alpha / 2, df = df_val, lower.tail = FALSE)
df_tail_sx <- subset(df_t, t <= -t_crit)
df_tail_dx <- subset(df_t, t >= t_crit)
df_conf_t  <- subset(df_t, t >= -t_crit & t <= t_crit)

p3 <- ggplot(df_t, aes(x = t, y = y_t)) +
  geom_area(data = df_conf_t, fill = "#2ca02c", alpha = 0.25) +
  geom_area(data = df_tail_sx, fill = "#d62728", alpha = 0.45) +
  geom_area(data = df_tail_dx, fill = "#d62728", alpha = 0.45) +
  geom_line(color = "#1f77b4", linewidth = 1.1) +
  geom_vline(xintercept = c(-t_crit, t_crit), linetype = "dashed", color = "#d62728", linewidth = 0.8) +
  scale_x_continuous(breaks = c(-4, round(-t_crit, 2), 0, round(t_crit, 2), 4)) +
  annotate("text", x = -3.1, y = 0.08, label = "Rifiuto 2.5%\nt < -2.306", color = "#d62728", fontface = "bold", size = 3.1) +
  annotate("text", x = 3.1, y = 0.08, label = "Rifiuto 2.5%\nt > 2.306", color = "#d62728", fontface = "bold", size = 3.1) +
  annotate("text", x = 0, y = 0.05, label = "Regione di accettazione: 95%", color = "#2ca02c", fontface = "bold", size = 3.6) +
  labs(title = "Soglie critiche bilaterali su t(8) per livello di significatività alpha = 0.05",
       x = "Variabile t", y = "Densità f(t)") +
  theme_minimal()

ggsave("fig_es_qt.png", plot = p3, width = 7, height = 4.2, dpi = 300)

# ----------------------------------------------------
# 4. rt: simulazione Monte Carlo con soglie critiche (fig_es_rt.png)
# ----------------------------------------------------
set.seed(42)
campione_t <- data.frame(val = rt(1000, df = df_val))

p4 <- ggplot(campione_t, aes(x = val)) +
  geom_histogram(aes(y = after_stat(density)), bins = 35, 
                 fill = "#1f77b4", color = "white", alpha = 0.35) +
  geom_line(data = df_t, aes(x = t, y = y_t), color = "#d62728", linewidth = 1.1) +
  geom_vline(xintercept = c(-t_crit, t_crit), linetype = "dashed", color = "black", linewidth = 0.9) +
  annotate("text", x = -t_crit - 0.5, y = 0.32, label = "t_crit = -2.306", angle = 90, vjust = 1.2, fontface = "bold") +
  annotate("text", x = t_crit + 0.5, y = 0.32, label = "t_crit = +2.306", angle = 90, vjust = -0.4, fontface = "bold") +
  scale_y_continuous(limits = c(0, 0.42)) +
  labs(title = "Simulazione Monte Carlo: rt(1000, df = 8) sotto H0",
       x = "Valore t simulato", y = "Densità di frequenza") +
  theme_minimal()

ggsave("fig_es_rt.png", plot = p4, width = 7, height = 4.2, dpi = 300)