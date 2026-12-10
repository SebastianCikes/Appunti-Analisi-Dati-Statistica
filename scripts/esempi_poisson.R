library(ggplot2)

lambda_val <- 3
x_vals <- 0:10
df_pois <- data.frame(
  x   = x_vals,
  pmf = dpois(x_vals, lambda = lambda_val),
  cdf = ppois(x_vals, lambda = lambda_val)
)

# ----------------------------------------------------
# 1. dpois: probabilita' puntuali X = 0, 2, 3 (fig_es_dpois.png)
# ----------------------------------------------------
df_pois$evidenza <- ifelse(df_pois$x %in% c(0, 2, 3), "Punti valutati (x = 0, 2, 3)", "Altri esiti")

p1 <- ggplot(df_pois, aes(x = factor(x), y = pmf, fill = evidenza)) +
  geom_col(width = 0.58, alpha = 0.85) +
  geom_text(data = subset(df_pois, x %in% c(0, 2, 3)), 
            aes(label = paste0(round(pmf * 100, 2), "%")), 
            vjust = -0.5, fontface = "bold", size = 3.4) +
  scale_fill_manual(values = c("Punti valutati (x = 0, 2, 3)" = "#1f77b4", "Altri esiti" = "gray75")) +
  scale_y_continuous(limits = c(0, 0.27)) +
  labs(title = "Funzione di massa di probabilità: dpois(x, lambda = 3)",
       x = "Numero di micro-difetti x", y = "Probabilità P(X = x)", fill = NULL) +
  theme_minimal() +
  theme(legend.position = c(0.76, 0.82))

ggsave("fig_es_dpois.png", plot = p1, width = 7, height = 4.2, dpi = 300)

# ----------------------------------------------------
# 2. ppois: classi qualitative (fig_es_ppois.png)
# ----------------------------------------------------
df_pois$classe <- ifelse(df_pois$x <= 2, "1a Scelta (X <= 2): 42.32%",
                  ifelse(df_pois$x <= 5, "2a Scelta (3..5): 49.29%", "Rilavorazione (X >= 6): 8.39%"))

df_pois$classe <- factor(df_pois$classe, levels = c(
  "1a Scelta (X <= 2): 42.32%", 
  "2a Scelta (3..5): 49.29%", 
  "Rilavorazione (X >= 6): 8.39%"
))

p2 <- ggplot(df_pois, aes(x = factor(x), y = pmf, fill = classe)) +
  geom_col(width = 0.58, alpha = 0.85) +
  scale_fill_manual(values = c(
    "1a Scelta (X <= 2): 42.32%"    = "#2ca02c", 
    "2a Scelta (3..5): 49.29%"      = "#ff7f0e",
    "Rilavorazione (X >= 6): 8.39%" = "#d62728"
  )) +
  scale_y_continuous(limits = c(0, 0.27)) +
  labs(title = "Classificazione qualitativa su P(3): ppois(x, lambda = 3)",
       x = "Numero di micro-difetti x", y = "Probabilità P(X = x)", fill = "Destinazione lastra") +
  theme_minimal() +
  theme(legend.position = c(0.74, 0.78))

ggsave("fig_es_ppois.png", plot = p2, width = 7, height = 4.2, dpi = 300)

# ----------------------------------------------------
# 3. qpois: soglie di preallarme (95%) e fermo (99%) (fig_es_qpois.png)
# ----------------------------------------------------
p3 <- ggplot(df_pois, aes(x = x, y = cdf)) +
  geom_step(color = "#1f77b4", linewidth = 1) +
  geom_point(color = "#1f77b4", size = 2.6) +
  geom_hline(yintercept = 0.95, linetype = "dashed", color = "#ff7f0e", linewidth = 0.8) +
  geom_hline(yintercept = 0.99, linetype = "dashed", color = "#d62728", linewidth = 0.8) +
  geom_point(aes(x = 6, y = ppois(6, 3)), color = "#ff7f0e", size = 3.5) +
  geom_point(aes(x = 8, y = ppois(8, 3)), color = "#d62728", size = 3.5) +
  annotate("text", x = 0.2, y = 0.9, label = "Target 95% -> Soglia x = 6 (96.65%)", hjust = 0, color = "#ff7f0e", fontface = "bold", size = 3.2) +
  annotate("text", x = 0.2, y = 1.05, label = "Target 99% -> Soglia x = 8 (99.62%)", hjust = 0, color = "#d62728", fontface = "bold", size = 3.2) +
  scale_x_continuous(breaks = x_vals) +
  scale_y_continuous(limits = c(0, 1.05), breaks = seq(0, 1.0, 0.2)) +
  labs(title = "Soglie di allarme ugelli: qpois(0.95, 3) = 6 e qpois(0.99, 3) = 8",
       x = "Numero di micro-difetti x", y = "Probabilità cumulata F(x) = P(X <= x)") +
  theme_minimal()

ggsave("fig_es_qpois.png", plot = p3, width = 7, height = 4.2, dpi = 300)

# ----------------------------------------------------
# 4. rpois: simulazione annuale vs teorica (fig_es_rpois.png)
# ----------------------------------------------------
set.seed(42)
sim_pois <- rpois(365, lambda = lambda_val)
freq_emp <- sapply(x_vals, function(k) mean(sim_pois == k))

df_comp <- rbind(
  data.frame(x = factor(x_vals), prob = df_pois$pmf, Tipo = "Teorica P(lambda = 3)"),
  data.frame(x = factor(x_vals), prob = freq_emp,    Tipo = "Simulata (N = 365)")
)

p4 <- ggplot(df_comp, aes(x = x, y = prob, fill = Tipo)) +
  geom_col(position = position_dodge(width = 0.72), width = 0.62, alpha = 0.85) +
  scale_fill_manual(values = c("Teorica P(lambda = 3)" = "#d62728", "Simulata (N = 365)" = "#1f77b4")) +
  scale_y_continuous(limits = c(0, 0.27)) +
  labs(title = "Simulazione annuale: rpois(365, lambda = 3)",
       x = "Numero di micro-difetti x", y = "Frequenza relativa / Probabilità", fill = NULL) +
  theme_minimal() +
  theme(legend.position = c(0.76, 0.82))

ggsave("fig_es_rpois.png", plot = p4, width = 7, height = 4.2, dpi = 300)