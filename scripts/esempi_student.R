library(tidyverse)
library(adas.utils)
library(outliers)

set.seed(42)

# Genero due campioni (n = 30 per avere almeno 5 osservazioni per classe nel Chi-quadro)
# Inserisco un outlier (22) in c1 per testare la pulizia delle anomalie
c1 <- c(rnorm(29, mean = 10.0, sd = 1.1), 22)
c2 <- rnorm(30, mean = 11.2, sd = 1.8)

# 1. VISUALIZZAZIONE INIZIALE (Boxplot)
p1 <- tibble(c1 = c1, c2 = c2) %>%
pivot_longer(c1:c2, names_to = "campione", values_to = "valore") %>%
ggplot(aes(x = campione, y = valore, fill = campione)) +
geom_boxplot() +
geom_point(color = "red") +
labs(title = "Confronto iniziale e individuazione grafica outlier")

ggsave("fig_es_student_outlier.png", plot = p1, width = 7, height = 4.2, dpi = 300)

# 2. INDIVIDUAZIONE E RIMOZIONE OUTLIER (Chauvenet e Grubbs)
chauvenet <- function(x, threshold = 0.5, na_omit = TRUE) {
	if (na_omit) x <- na.omit(x)
	z <- abs(x - mean(x)) / sd(x)
	s0 <- max(z)
	i0 <- which.max(z)
	Ps <- 2 * pnorm(s0, lower.tail = FALSE) # Probabilità bilaterale
	freq <- Ps * length(x)
	list(index = i0, value = x[i0], freq = freq, reject = freq < threshold)
}

chauvenet(c1) # Se reject == TRUE, scarto il punto
grubbs.test(c1, type = 10, two.sided = TRUE) # Verifica formale: p-value < 0.05 -> scarto

# Rimuovo l'outlier individuato in c1 e ricontrollo
c1 <- c1[-which.max(abs(c1 - mean(c1)))]
grubbs.test(c1, type = 10, two.sided = TRUE) # Ora p-value > 0.05 (nessun outlier)
grubbs.test(c2, type = 10, two.sided = TRUE) # p-value > 0.05

# 3. VERIFICA DI NORMALITÀ (su entrambi i campioni)
df_tidy <- tibble(
  campione = c(rep("c1", length(c1)), rep("c2", length(c2))),
  valore = c(c1, c2)
)

# 3a. Q-Q plot
p2 <- df_tidy %>%
  ggplot(aes(sample = valore, color = campione)) +
  geom_qq() +
  geom_qq_line() +
  labs(x = "Quantili teorici", y = "Quantili reali")

# 3b. Istogramma + PDF normale sovrapposta (esempio su c1)
p3 <- tibble(x = c1) %>%
  ggplot(aes(x = x)) +
  geom_histogram(
    aes(y = after_stat(density)),
    bins = nclass.Sturges(c1),
    fill = "gray70",
    color = "black"
  ) +
  geom_function(fun = dnorm, args = list(mean = mean(c1), sd = sd(c1)), color = "red")

# 3c. Test di Shapiro-Wilk
shapiro.test(c1) # p-value > 0.05 -> non rifiuto H0 (normale)
shapiro.test(c2) # p-value > 0.05 -> non rifiuto H0 (normale)

ggsave("fig_es_student_qq.png", plot = p2, width = 7, height = 4.2, dpi = 300)
ggsave("fig_es_student_istogramma.png", plot = p3, width = 7, height = 4.2, dpi = 300)

# 4. TEST DI OMOSCHEDASTICITÀ (Test F)
vt <- var.test(c1, c2)
vt # Se p-value < 0.05 -> eteroschedasticità (si userà Welch)

# 5. TEST T DI STUDENT / WELCH
t.test(c1, c2, var.equal = (vt$p.value > 0.05), conf.level = 0.95)