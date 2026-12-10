library(ggplot2)

# 1. Parametri della popolazione reale
set.seed(42)
mu_vero <- 50
sigma_vera <- 2
n_simulazioni <- 10000

# 2. Simulazione delle stime al variare della dimensione campionaria n
n_valori <- c(5, 25, 100)
dati_simulati <- data.frame()

for (n in n_valori) {
  # Estrae 'n_simulazioni' campioni di ampiezza 'n' e ne calcola la media
  campioni <- matrix(rnorm(n_simulazioni * n, mean = mu_vero, sd = sigma_vera), 
                     nrow = n_simulazioni, ncol = n)
  medie <- rowMeans(campioni)
  
  dati_simulati <- rbind(
    dati_simulati, 
    data.frame(media = medie, n = factor(paste0("n = ", n), levels = paste0("n = ", n_valori)))
  )
}

# 3. Creazione del grafico con ggplot2
p <- ggplot(dati_simulati, aes(x = media, color = n, fill = n)) +
  geom_density(alpha = 0.25, linewidth = 1) +
  geom_vline(xintercept = mu_vero, linetype = "dashed", color = "black", linewidth = 0.8) +
  annotate("text", x = mu_vero + 0.15, y = 1.8, label = expression(mu == 50), 
           hjust = 0, fontface = "bold", size = 4) +
  scale_color_manual(values = c("#F8766D", "#00BA38", "#619CFF")) +
  scale_fill_manual(values = c("#F8766D", "#00BA38", "#619CFF")) +
  labs(
    title = expression(paste("Distribuzione campionaria della media ", bar(X))),
    subtitle = expression(paste("Convergenza verso il parametro reale (", mu == 50, ", ", sigma == 2, ")")),
    x = expression(paste("Valore stimato della media ", bar(x), " [mm]")),
    y = "Densità di probabilità",
    color = "Dimensione:",
    fill = "Dimensione:"
  ) +
  xlim(47, 53) +
  theme_minimal() +
  theme(
    legend.position = "top",
    plot.title = element_text(face = "bold", size = 13),
    axis.title = element_text(size = 10)
  )

# Mostra il grafico
print(p)

# Salva l'immagine pronta per LaTeX
#ggsave("convergenza_stimatori.png", plot = p, width = 7, height = 4.2, dpi = 300)