library(tidyverse)
set.seed(42)

# 1. Campione normale pulito (n = 100)
x_pulito <- rnorm(100, mean = 10, sd = 2)
test_1   <- shapiro.test(x_pulito)

# 2. Campione grande (n = 2000) con 1 solo outlier
x_outlier <- c(rnorm(1999, mean = 10, sd = 2), 25)
test_2    <- shapiro.test(x_outlier)

cat("Campione pulito  -> W =", round(test_1$statistic, 4), "| p-value =", round(test_1$p.value, 4), "\n")
cat("Campione outlier -> W =", round(test_2$statistic, 4), "| p-value =", format.pval(test_2$p.value), "\n")

# Q-Q plot per discriminare l'effetto del singolo outlier
p1 <- tibble(x = x_outlier) %>%
  ggplot(aes(sample = x)) +
  geom_qq() +
  geom_qq_line(color = "red") +
  labs(x = "Quantili teorici", y = "Quantili reali")

ggsave("shapiro.png", plot = p1, width = 7, height = 4.2, dpi = 300)
