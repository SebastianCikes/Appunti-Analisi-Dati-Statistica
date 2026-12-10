library(ggplot2)

p_val  <- 0.20
x_vals <- 0:16
df_geom <- data.frame(
  x   = x_vals,
  pmf = dgeom(x_vals, prob = p_val),
  cdf = pgeom(x_vals, prob = p_val)
)

# ----------------------------------------------------
# 1. dgeom: probabilita' puntuali X = 0, 2, 4 (fig_es_dgeom.png)
# ----------------------------------------------------
df_geom$evidenza <- ifelse(df_geom$x %in% c(0, 2, 4), "Punti valutati (x = 0, 2, 4)", "Altri esiti")

p1 <- ggplot(df_geom, aes(x = factor(x), y = pmf, fill = evidenza)) +
  geom_col(width = 0.62, alpha = 0.85) +
  geom_text(data = subset(df_geom, x %in% c(0, 2, 4)), 
            aes(label = paste0(round(pmf * 100, 2), "%")), 
            vjust = -0.5, fontface = "bold", size = 3.2) +
  scale_fill_manual(values = c("Punti valutati (x = 0, 2, 4)" = "#1f77b4", "Altri esiti" = "gray75")) +
  scale_y_continuous(limits = c(0, 0.24)) +
  labs(title = "Funzione di massa di probabilità: dgeom(x, prob = 0.20)",
       x = "Numero pezzi conformi prima dello scarto x", y = "Probabilità P(X = x)", fill = NULL) +
  theme_minimal() +
  theme(legend.position = c(0.75, 0.82))

ggsave("fig_es_dgeom.png", plot = p1, width = 7, height = 4.2, dpi = 300)

# ----------------------------------------------------
# 2. pgeom: coda inferiore (X <= 3) e coda superiore (X >= 9) (fig_es_pgeom.png)
# ----------------------------------------------------
df_geom$fascia <- ifelse(df_geom$x <= 3, "Entro 3 conformi (X <= 3): 59.04%",
                  ifelse(df_geom$x <= 8, "Fascia intermedia (4..8): 27.54%", "Oltre 8 conformi (X > 8): 13.42%"))

df_geom$fascia <- factor(df_geom$fascia, levels = c(
  "Entro 3 conformi (X <= 3): 59.04%", 
  "Fascia intermedia (4..8): 27.54%", 
  "Oltre 8 conformi (X > 8): 13.42%"
))

p2 <- ggplot(df_geom, aes(x = factor(x), y = pmf, fill = fascia)) +
  geom_col(width = 0.62, alpha = 0.85) +
  scale_fill_manual(values = c(
    "Entro 3 conformi (X <= 3): 59.04%" = "#2ca02c", 
    "Fascia intermedia (4..8): 27.54%"  = "gray75",
    "Oltre 8 conformi (X > 8): 13.42%"  = "#d62728"
  )) +
  scale_y_continuous(limits = c(0, 0.24)) +
  labs(title = "Finestre di intercettazione su G(0.20): pgeom(x, prob = 0.20)",
       x = "Numero pezzi conformi prima dello scarto x", y = "Probabilità P(X = x)", fill = "Regione operativa") +
  theme_minimal() +
  theme(legend.position = c(0.72, 0.78))

ggsave("fig_es_pgeom.png", plot = p2, width = 7, height = 4.2, dpi = 300)

# ----------------------------------------------------
# 3. qgeom: soglie di preallarme (90%) e arresto (99%) (fig_es_qgeom.png)
# ----------------------------------------------------
x_q <- 0:22
df_q <- data.frame(x = x_q, cdf = pgeom(x_q, prob = p_val))

p3 <- ggplot(df_q, aes(x = x, y = cdf)) +
  geom_step(color = "#1f77b4", linewidth = 1) +
  geom_point(color = "#1f77b4", size = 2.3) +
  geom_hline(yintercept = 0.90, linetype = "dashed", color = "#ff7f0e", linewidth = 0.8) +
  geom_hline(yintercept = 0.99, linetype = "dashed", color = "#d62728", linewidth = 0.8) +
  geom_point(aes(x = 10, y = pgeom(10, 0.20)), color = "#ff7f0e", size = 3.5) +
  geom_point(aes(x = 20, y = pgeom(20, 0.20)), color = "#d62728", size = 3.5) +
  annotate("text", x = 11, y = 0.85, label = "Target 90% -> Preallarme x = 10 (91.41%)", hjust = 0, color = "#ff7f0e", fontface = "bold", size = 3.2) +
  annotate("text", x = 0.5, y = 1.05, label = "Target 99% -> Arresto sonda x = 20 (99.08%)", hjust = 0, color = "#d62728", fontface = "bold", size = 3.2) +
  scale_x_continuous(breaks = seq(0, 22, by = 2)) +
  scale_y_continuous(limits = c(0.15, 1.05), breaks = seq(0.2, 1.0, 0.2)) +
  labs(title = "Soglie diagnostica sonda: qgeom(0.90, 0.20) = 10 e qgeom(0.99, 0.20) = 20",
       x = "Numero pezzi conformi prima dello scarto x", y = "Probabilità cumulata F(x) = P(X <= x)") +
  theme_minimal()

ggsave("fig_es_qgeom.png", plot = p3, width = 7, height = 4.2, dpi = 300)

# ----------------------------------------------------
# 4. rgeom: simulazione Monte Carlo vs teorica (fig_es_rgeom.png)
# ----------------------------------------------------
set.seed(42)
sim_geom <- rgeom(1000, prob = p_val)
freq_emp <- sapply(x_vals, function(k) mean(sim_geom == k))

df_comp <- rbind(
  data.frame(x = factor(x_vals), prob = df_geom$pmf, Tipo = "Teorica G(p_s = 0.20)"),
  data.frame(x = factor(x_vals), prob = freq_emp,    Tipo = "Simulata (N = 1000)")
)

p4 <- ggplot(df_comp, aes(x = x, y = prob, fill = Tipo)) +
  geom_col(position = position_dodge(width = 0.72), width = 0.62, alpha = 0.85) +
  scale_fill_manual(values = c("Teorica G(p_s = 0.20)" = "#d62728", "Simulata (N = 1000)" = "#1f77b4")) +
  scale_y_continuous(limits = c(0, 0.24)) +
  labs(title = "Simulazione Monte Carlo: rgeom(1000, prob = 0.20)",
       x = "Numero pezzi conformi prima dello scarto x", y = "Frequenza relativa / Probabilità", fill = NULL) +
  theme_minimal() +
  theme(legend.position = c(0.75, 0.82))

ggsave("fig_es_rgeom.png", plot = p4, width = 7, height = 4.2, dpi = 300)