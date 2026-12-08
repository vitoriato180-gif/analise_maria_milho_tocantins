library(dplyr)
library(ggplot2)
library(readxl)

dir.create("figuras", showWarnings = FALSE)

dados <- data %>%
  mutate(
    # aceita "Média" ou "Media"
    Classe = as.character(Classe_Produtividade),
    Classe = ifelse(grepl("^M", Classe), "Media", Classe),
    Classe = factor(Classe, levels = c("Baixa", "Media", "Alta"),
                    labels = c("Low", "Medium", "High"))
  )
stopifnot(!any(is.na(dados$Classe)), !any(is.na(dados$kgha)))

# Resumo por classe (confere com a tabela do artigo: 379/553/502 e centroides)
resumo <- dados %>%
  group_by(Classe) %>%
  summarise(n = n(), centroide = mean(kgha), minimo = min(kgha),
            maximo = max(kgha), .groups = "drop")
print(resumo)

# Limites entre classes: ponto médio entre o máximo de uma e o mínimo da seguinte
limites <- c((resumo$maximo[1] + resumo$minimo[2]) / 2,
             (resumo$maximo[2] + resumo$minimo[3]) / 2)
cat("Limites entre as classes (kg/ha):", round(limites), "\n")

cores <- c("Low" = "#d73027", "Medium" = "#fdae61", "High" = "#4575b4")

g <- ggplot(dados, aes(x = Classe, y = kgha)) +
  geom_hline(yintercept = limites, linetype = "dashed", colour = "grey55", linewidth = 0.4) +
  geom_jitter(aes(colour = Classe), width = 0.18, height = 0, alpha = 0.25, size = 1.2) +
  geom_boxplot(aes(fill = Classe), width = 0.45, alpha = 0.55,
               outlier.shape = NA, colour = "grey20", linewidth = 0.5) +
  geom_point(data = resumo, aes(x = Classe, y = centroide),
             shape = 23, size = 3.2, fill = "black", colour = "white") +
  geom_text(data = resumo, aes(x = Classe, y = centroide,
                               label = format(round(centroide), big.mark = ",")),
            nudge_x = 0.36, size = 3.3, colour = "grey15") +
  scale_colour_manual(values = cores, guide = "none") +
  scale_fill_manual(values = cores, guide = "none") +
  scale_y_continuous(labels = function(x) format(x, big.mark = ","),
                     breaks = seq(4000, 11000, 1000)) +
  labs(x = "Yield class",
       y = expression("Grain yield (kg ha"^-1*")"),
       caption = "") +
  theme_classic(base_size = 12) +
  theme(
    axis.title   = element_text(face = "bold"),
    axis.text.x  = element_text(face = "bold", size = 11),
    plot.caption = element_text(size = 9, colour = "grey40", hjust = 0),
    panel.grid.major.y = element_line(colour = "grey92", linewidth = 0.3)
  )

print(g)
ggsave("figuras/BOXPLOT_CLASSES_PRODUTIVIDADE.png", g,
       width = 7, height = 6, dpi = 300, bg = "white")
