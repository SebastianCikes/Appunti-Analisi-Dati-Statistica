library(ggplot2)

# Griglia asse x
x_vals <- seq(-4.5, 4.5, length.out = 1000)

# Curve a confronto: Normale standard e t di Student con df = 2 e df = 8
df_plot <- rbind(
  data.frame(x = x_vals, y = dnorm(x_vals), tipo = "Normale N(0, 1)"),
  data.frame(x = x_vals, y = dt(x_vals, df = 8), tipo = "t di Student (nu = 8)"),
  data.frame(x = x_vals, y = dt(x_vals, df = 2), tipo = "t di Student (nu = 2)")
)

df_plot$tipo <- factor(df_plot$tipo, levels = c("Normale N(0, 1)", "t di Student (nu = 8)", "t di Student (nu = 2)"))

p_t <- ggplot(df_plot, aes(x = x, y = y, color = tipo, linetype = tipo)) +
  geom_line(linewidth = 1.1) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray50", linewidth = 0.6) +
  # Evidenzia la statistica osservata nell'esempio (t_oss = -2)
  geom_vline(xintercept = -2, color = "#C0392B", linetype = "dotted", linewidth = 0.9) +
  annotate("text", x = -2.1, y = 0.25, 
           label = expression(paste("Campione: ", t[oss] == -2.00)), 
           color = "#C0392B", hjust = 1, size = 3.3, fontface = "bold") +
  scale_color_manual(values = c("black", "#00BFC4", "#F8766D")) +
  scale_linetype_manual(values = c("solid", "longdash", "dotdash")) +
  scale_x_continuous(breaks = seq(-4, 4, 1)) +
  scale_y_continuous(limits = c(0, 0.42), breaks = seq(0, 0.40, 0.1)) +
  labs(
    title = expression(paste("Distribuzione ", italic(t), " di Student vs Normale Standard")),
    subtitle = "Code più pesanti per piccoli campioni; convergenza a N(0,1) al crescere dei gradi di libertà",
    x = "Valore statistico t",
    y = expression(paste("Densità di probabilità ", italic(f)(t))),
    color = "Distribuzione:",
    linetype = "Distribuzione:"
  ) +
  theme_minimal() +
  theme(
    legend.position = "top",
    plot.title = element_text(face = "bold", size = 12),
    axis.title = element_text(size = 10),
    panel.grid.minor = element_blank()
  )

print(p_t)
#ggsave("distribuzione_t_student.png", plot = p_t, width = 7, height = 4.2, dpi = 300)