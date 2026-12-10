library(tidyverse)

p1 <- expand_grid(
n=c(3:10, 12, 15, 20),
alpha=c(0.005, 0.01, 0.05, 0.1),
delta = seq(0, 4, 0.05),
) %>%
mutate(
power = power.t.test(n=n, delta=delta, sig.level=alpha)$power,
n=factor(n)
) %>%
ggplot(aes(x=delta, y=power, color=n)) +
geom_line() +
facet_wrap(~alpha) +
geom_hline(yintercept=0.9, linetype=2) +
labs(
  y = "Potenza del test",
  x = expression(delta == (mu[1] - mu[2]) / sigma)
) +
theme(legend.position="right")

ggsave("potenza_t_test.png", plot = p1, width = 7, height = 4.2, dpi = 300)