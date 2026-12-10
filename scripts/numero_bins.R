library(tidyverse)
library(patchwork)

set.seed(42)
n <- 2000

# Campione bimodale (due picchi vicini) per evidenziare la differenza di risoluzione
df <- tibble(
  x = c(rnorm(n / 2, mean = 8, sd = 1.2), rnorm(n / 2, mean = 12, sd = 1.2))
)

p_sturges <- ggplot(df, aes(x = x)) +
  geom_histogram(
    aes(y = after_stat(density)),
    bins = nclass.Sturges(df$x),
    fill = "steelblue", color = "white") +
  labs(title = paste("Sturges (bins =",nclass.Sturges(df$x), ")"))

p_scott <- ggplot(df, aes(x = x)) +
  geom_histogram(aes(y = after_stat(density)), bins = nclass.scott(df$x),
                 fill = "tomato", color = "white") +
  labs(title = paste("Scott (bins =", nclass.scott(df$x), ")"))

p1 <- p_sturges + p_scott

ggsave("numero_bins.png", plot = p1, width = 7, height = 4.2, dpi = 300)
