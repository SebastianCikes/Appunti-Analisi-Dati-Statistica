library(tidyverse)

set.seed(0)

p1 <- tibble(						   # Tabella di Tidyverse
  d1=c(rnorm(10, 3, 0.5), 5),
  d2=c(rnorm(10, 4.8, 0.8), 5)
) %>%
  pivot_longer(d1:d2) %>% 	   # Modifico la tabella in modo "tidy"
  ggplot(aes(x=name, y=value)) + # Creo un grafico base
  geom_boxplot() +			   # Aggiungo la geometrica box-plot
  labs(y="valore", x="campione")

ggsave("boxplot.png", plot = p1, width = 7, height = 4.2, dpi = 300)
