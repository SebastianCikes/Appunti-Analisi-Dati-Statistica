set.seed(0)
N <- 10

# Costruzione manuale della tabella dei quantili
df <- tibble(
  i = 1:N,
  x = sort(rnorm(N)),                     # Osservazioni ordinate
  f = (i - 3/8) / (N + 1 - 3/4),          # Probabilità cumulata
  q = qnorm(f)                            # Quantili teorici N(0,1)
)

# Calcolo della retta passante per il I e III quartile (p = 0.25 e p = 0.75)
x_q   <- qnorm(c(0.25, 0.75))                             # Quantile teorico
y_q   <- as.vector(quantile(df$x, probs = c(0.25, 0.75))) # Quantile reale
pts   <- tibble(x = x_q, y = y_q)
# y = mx + q
slope <- diff(y_q) / diff(x_q)                            # Pendenza retta m
int   <- y_q[1] - slope * x_q[1]                          # Intercetta retta q

p1 <- df %>%
  ggplot(aes(x = q, y = x)) +
  geom_abline(slope = slope, intercept = int) + # Disegno la retta
  geom_point() + # Disegno i punti
  geom_point(data = pts, aes(x = x, y = y), color = "red", size = 4) + # Evidenzio i punti per il I e III quantile
  labs(y = "Quantili reali (x)", x = "Quantili teorici (q)") # Titoli assi

ggsave("qq.png", plot = p1, width = 7, height = 4.2, dpi = 300)

set.seed(0)
N <- 100

p2 <- tibble(
  n = rnorm(N, mean = 5), # Campione normale
  u = runif(N, 2, 8)      # Campione uniforme (non normale)
) %>%
  ggplot() +
  geom_qq(aes(sample = n, color = "normale")) +       # Punti dist. normale
  geom_qq_line(aes(sample = n, color = "normale")) +  # Retta dist. normale
  geom_qq(aes(sample = u, color = "uniforme")) +      # Punti dist. uniforme
  geom_qq_line(aes(sample = u, color = "uniforme")) + # Retta dist. uniforme
  labs(color = "Distribuzione:", y = "Quantili reali", x = "Quantili teorici") # Titoli

ggsave("qq2.png", plot = p2, width = 7, height = 4.2, dpi = 300)