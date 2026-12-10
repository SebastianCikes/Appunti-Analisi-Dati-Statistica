library(ggplot2)

n_camp <- 10
p_dif  <- 0.05
x_vals <- 0:6
df_bin <- data.frame(
  x   = x_vals,
  pmf = dbinom(x_vals, size = n_camp, prob = p_dif),
  cdf = pbinom(x_vals, size = n_camp, prob = p_dif)
)

# ----------------------------------------------------
# 1. dbinom: probabilita' puntuali X = 0, 1, 2 (fig_es_dbinom.png)
# ----------------------------------------------------
df_bin$evidenza <- ifelse(df_bin$x <= 2, "Punti valutati (x = 0, 1, 2)", "Altri esiti")

p1 <- ggplot(df_bin, aes(x = factor(x), y = pmf, fill = evidenza)) +
  geom_col(width = 0.55, alpha = 0.85) +
  geom_text(data = subset(df_bin, x <= 2), 
            aes(label = paste0(round(pmf * 100, 2), "%")), 
            vjust = -0.5, fontface = "bold", size = 3.5) +
  scale_fill_manual(values = c("Punti valutati (x = 0, 1, 2)" = "#1f77b4", "Altri esiti" = "gray75")) +
  scale_y_continuous(limits = c(0, 0.68)) +
  labs(title = "Funzione di massa di probabilità: dbinom(x, size = 10, prob = 0.05)",
       x = "Numero pezzi difettosi x", y = "Probabilità P(X = x)", fill = NULL) +
  theme_minimal() +
  theme(legend.position = c(0.78, 0.82))

ggsave("fig_es_dbinom.png", plot = p1, width = 7, height = 4.2, dpi = 300)

# ----------------------------------------------------
# 2. pbinom: accettazione (X <= 1) vs rigetto (X >= 2) (fig_es_pbinom.png)
# ----------------------------------------------------
df_bin$esito <- ifelse(df_bin$x <= 1, "Accettazione (X <= 1): 91.39%", "Rigetto lotto (X >= 2): 8.61%")

p2 <- ggplot(df_bin, aes(x = factor(x), y = pmf, fill = esito)) +
  geom_col(width = 0.55, alpha = 0.85) +
  geom_vline(xintercept = 2.5, linetype = "dashed", color = "#d62728", linewidth = 0.9) +
  scale_fill_manual(values = c("Accettazione (X <= 1): 91.39%" = "#2ca02c", 
                               "Rigetto lotto (X >= 2): 8.61%" = "#d62728")) +
  scale_y_continuous(limits = c(0, 0.68)) +
  labs(title = "Piano di campionamento con soglia c = 1: pbinom(1, 10, 0.05)",
       x = "Numero pezzi difettosi x", y = "Probabilità P(X = x)", fill = "Esito collaudo") +
  theme_minimal() +
  theme(legend.position = c(0.72, 0.78))

ggsave("fig_es_pbinom.png", plot = p2, width = 7, height = 4.2, dpi = 300)

# ----------------------------------------------------
# 3. qbinom: CDF a gradini e soglia 95% (fig_es_qbinom.png)
# ----------------------------------------------------
p3 <- ggplot(df_bin, aes(x = x, y = cdf)) +
  geom_step(color = "#1f77b4", linewidth = 1) +
  geom_point(color = "#1f77b4", size = 2.8) +
  geom_hline(yintercept = 0.95, linetype = "dashed", color = "#d62728", linewidth = 0.8) +
  geom_point(aes(x = 2, y = pbinom(2, 10, 0.05)), color = "#d62728", size = 3.5) +
  annotate("text", x = 3.8, y = 0.92, label = "Target confidenza = 95%", color = "#d62728", fontface = "bold", size = 3.4) +
  annotate("text", x = 1, y = 1.02, label = "Quantile x = 2 (CDF = 98.85%)", hjust = 0, color = "#d62728", size = 3.3) +
  scale_x_continuous(breaks = x_vals) +
  scale_y_continuous(limits = c(0.5, 1.03), breaks = seq(0.5, 1.0, 0.1)) +
  labs(title = "Individuazione soglia discreta al 95%: qbinom(0.95, 10, 0.05) = 2",
       x = "Numero pezzi difettosi x", y = "Probabilità cumulata F(x) = P(X <= x)") +
  theme_minimal()

ggsave("fig_es_qbinom.png", plot = p3, width = 7, height = 4.2, dpi = 300)

# ----------------------------------------------------
# 4. rbinom: confronto frequenze simulate vs teoriche (fig_es_rbinom.png)
# ----------------------------------------------------
set.seed(42)
sim_bin <- rbinom(1000, size = n_camp, prob = p_dif)
freq_emp <- sapply(x_vals, function(k) mean(sim_bin == k))

df_comp <- rbind(
  data.frame(x = factor(x_vals), prob = df_bin$pmf, Tipo = "Teorica B(10, 0.05)"),
  data.frame(x = factor(x_vals), prob = freq_emp,   Tipo = "Simulata (N = 1000)")
)

p4 <- ggplot(df_comp, aes(x = x, y = prob, fill = Tipo)) +
  geom_col(position = position_dodge(width = 0.7), width = 0.6, alpha = 0.85) +
  scale_fill_manual(values = c("Teorica B(10, 0.05)" = "#d62728", "Simulata (N = 1000)" = "#1f77b4")) +
  scale_y_continuous(limits = c(0, 0.68)) +
  labs(title = "Simulazione Monte Carlo: rbinom(1000, size = 10, prob = 0.05)",
       x = "Numero pezzi difettosi x", y = "Frequenza relativa / Probabilità", fill = NULL) +
  theme_minimal() +
  theme(legend.position = c(0.78, 0.82))

ggsave("fig_es_rbinom.png", plot = p4, width = 7, height = 4.2, dpi = 300)