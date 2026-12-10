library(ggplot2)

mola_A <- c(1.62, 1.58, 1.65, 1.60, 1.64, 1.59, 1.63, 1.61, 1.66, 1.57, 1.62, 1.61)
mola_B <- c(1.52, 1.68, 1.45, 1.71, 1.49, 1.64, 1.55, 1.69, 1.48, 1.62, 1.51, 1.66)

df_ra <- data.frame(
  Mola = factor(rep(c("Mola A (Standard)", "Mola B (Nuova Mescola)"), each = 12)),
  Ra   = c(mola_A, mola_B)
)

p <- ggplot(df_ra, aes(x = Mola, y = Ra, fill = Mola)) +
  geom_boxplot(width = 0.35, alpha = 0.35, outlier.shape = NA) +
  geom_jitter(width = 0.08, size = 2.4, aes(color = Mola)) +
  stat_summary(fun = mean, geom = "point", shape = 18, size = 4, color = "black") +
  annotate("text", x = 1.5, y = 1.73,
           label = "var.test: p = 0.0003 (Eteroschedasticità)\nWelch t-test: t = 1.158, df = 12.9, p = 0.268",
           fontface = "bold", size = 3.4, color = "gray20") +
  scale_fill_manual(values = c("#1f77b4", "#d62728")) +
  scale_color_manual(values = c("#1f77b4", "#d62728")) +
  scale_y_continuous(limits = c(1.42, 1.76)) +
  labs(title = "Confronto rugosità Ra: verifica omoschedasticità e test t di Welch",
       subtitle = "Il rombo nero indica la media campionaria di ciascun gruppo",
       x = NULL, y = expression(paste("Rugosità superficiale ", R[a], " [", mu, "m]"))) +
  theme_minimal() +
  theme(legend.position = "none")

ggsave("fig_es_ttest_omoschedasticita.png", plot = p, width = 7, height = 4.2, dpi = 300)