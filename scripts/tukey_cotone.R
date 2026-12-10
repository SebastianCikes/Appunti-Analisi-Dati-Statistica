library(tidyverse)

# Calcolo del test di Tukey al 95% di confidenza
tk <- TukeyHSD(aov(Strength ~ Cotton, data = df), conf.level = 0.95)
print(tk)

# Estrazione dei risultati per il grafico con ggplot2
tk_df <- as.data.frame(tk$Cotton) %>%
rownames_to_column(var = "coppia")

p1 <- tk_df %>%
ggplot(aes(x = coppia, y = diff)) +
geom_hline(yintercept = 0, color = "red", linetype = "dashed") +
geom_point(size = 2.5) +
geom_errorbar(aes(ymin = lwr, ymax = upr), width = 0.2) +
coord_flip() +
labs(
x = "Coppia di trattamenti (% cotone)",
y = "Differenza tra le medie (N)",
title = "Tukey plot, intervallo di confidenza al 95%"
)

ggsave("tukey_cotone.png", plot = p1, width = 7, height = 4.2, dpi = 300)