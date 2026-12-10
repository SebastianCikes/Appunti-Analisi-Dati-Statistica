library(tidyverse)
set.seed(0)
N <- 3000

p1 <- tibble(
  c=rnorm(N, 10, 3)
) %>%
  ggplot(aes(x=c)) +
  geom_histogram(aes(y=after_stat(density)), bins=nclass.Sturges(c)) +
  geom_function(fun=dnorm, args=list(mean=mean(c), sd=sd(c)), color = 'red')

ggsave("istogramma.png", plot = p1, width = 7, height = 4.2, dpi = 300)
