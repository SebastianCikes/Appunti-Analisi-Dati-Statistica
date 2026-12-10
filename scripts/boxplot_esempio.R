p1 <- tibble(
  y = c(2.1 , 3.9 , 6.2 , 7.8 , 34.5 , 12.1 , 14.0 , 16.2 , 17.9 , 20.1)
)%>%
  pivot_longer(y) %>%
  ggplot(aes(x=name, y=value)) +
  geom_boxplot() +
  labs(y="valore", x="campione")

ggsave("boxplot_esempio.png", plot = p1, width = 7, height = 4.2, dpi = 300)