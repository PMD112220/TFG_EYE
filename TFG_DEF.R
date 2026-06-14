file.choose()
BD_TFG <- read.csv("C:/Users/Msi/Downloads/BD_TFG (1).csv")
ncol(BD_TFG)
# =========================
# 6.1 PREPARACIÓN DE DATOS
# =========================
BD_TFG <- read.csv("C:/Users/Msi/Downloads/BD_TFG (1).csv")

dim(BD_TFG)
str(BD_TFG)
sum(is.na(BD_TFG))

tabla_dimensiones <- data.frame(
  Elemento = c("Número de observaciones", "Número de variables"),
  Valor = c(nrow(BD_TFG), ncol(BD_TFG))
)
View(tabla_dimensiones)

vars_excluidas <- c("profession", "content_type_social_media", "social_media_purpose")
BD_FAMD <- BD_TFG[, !names(BD_TFG) %in% vars_excluidas]

vars_ordinales <- c(
  "think_time_instagram", "think_time_whatsapp", "think_time_twitter",
  "think_time_facebook",  "think_time_youtube",  "think_time_linkedin",
  "actual_time_instagram", "actual_time_whatsapp", "actual_time_twitter",
  "actual_time_facebook",  "actual_time_youtube",  "actual_time_linkedin",
  "social_media_sleep", "binge_watch_reels", "sad_content_feed",
  "time_loss_social_media", "social_media_before_bed",
  "mood_disorder", "nervous_anxious", "compare_with_others",
  "social_relationship_impact", "focus_quality",
  "sleep_quality_general", "sleep_quality_month", "trouble_sleeping_month",
  "headaches_eyestrain", "smartphone_discomfort"
)

vars_binarias <- c("anxious_stressed", "refreshed_after_social_media")
for (v in vars_ordinales) BD_FAMD[[v]] <- factor(BD_FAMD[[v]], ordered = TRUE)
for (v in vars_binarias) BD_FAMD[[v]] <- factor(BD_FAMD[[v]])

cat("Variables en el análisis:", ncol(BD_FAMD), "\n")
# =========================
# 6.2.1 ESTADÍSTICOS DESCRIPTIVOS
# =========================

# =========================
# 6.2.1 ESTADÍSTICOS DESCRIPTIVOS
# =========================

moda <- function(x) as.numeric(names(sort(table(x), decreasing = TRUE)[1]))

summary_df <- data.frame(
  Variable = names(BD_TFG[, names(BD_FAMD)]),
  Min      = sapply(BD_TFG[, names(BD_FAMD)], min),
  Q1       = sapply(BD_TFG[, names(BD_FAMD)], function(x) quantile(x, 0.25)),
  Mediana  = sapply(BD_TFG[, names(BD_FAMD)], median),
  Media    = round(sapply(BD_TFG[, names(BD_FAMD)], mean), 3),
  Moda     = sapply(BD_TFG[, names(BD_FAMD)], moda),
  Q3       = sapply(BD_TFG[, names(BD_FAMD)], function(x) quantile(x, 0.75)),
  Max      = sapply(BD_TFG[, names(BD_FAMD)], max),
  Desv_Tip = round(sapply(BD_TFG[, names(BD_FAMD)], sd), 3)
)
rownames(summary_df) <- NULL
View(summary_df)

# Distribución de frecuencias por variable
for (v in names(BD_TFG[, names(BD_FAMD)])) {
  cat("\n", v, ":\n", sep = "")
  freq  <- table(BD_TFG[[v]])
  freqr <- round(prop.table(freq) * 100, 1)
  print(rbind(Frecuencia = as.integer(freq), Porcentaje = as.numeric(freqr)))
}

# =========================
# 6.2.2 MATRIZ Y HEATMAP DE CORRELACIONES
# =========================

cor_matrix <- cor(BD_TFG[, names(BD_FAMD)], method = "spearman")

cor_matrix[1:6, 1:6]

library(corrplot)

png("heatmap_correlaciones.png", width = 2200, height = 1800, res = 220)

corrplot(
  cor_matrix,
  method = "color",
  type = "upper",
  order = "hclust",
  addrect = 4,
  tl.col = "black",
  tl.cex = 0.75,
  tl.srt = 45,
  diag = FALSE,
  col = colorRampPalette(c("#3B4CC0", "white", "#B40426"))(200),
  mar = c(0, 0, 2, 0)
)

title("Heatmap de correlaciones entre variables", line = 1)

dev.off()


# =========================
# 6.3 PCA
# =========================

library(PCAmixdata)

# Separar variables cuantitativas (ninguna en nuestro caso)
# y cualitativas (todas nuestras variables)
X.quali <- BD_FAMD

set.seed(123)
famd_result <- PCAmix(X.quanti = NULL, X.quali = X.quali,
                      ndim = 20, graph = FALSE, rename.level = TRUE)
cat("FAMD ejecutado correctamente.\n")


# =========================
# 6.3.1 VARIANZA EXPLICADA
# =========================
# =========================
# 6.3.1 VARIANZA EXPLICADA
# =========================
df_var_plot <- df_var[df_var$Dimension <= 20, ]

ggplot(df_var_plot, aes(x = Dimension)) +
  geom_line(aes(y = Varianza), color = "#2c7fb8", linewidth = 1) +
  geom_point(aes(y = Varianza), color = "#2c7fb8", size = 2) +
  geom_line(aes(y = Acumulada), color = "#d7301f", linewidth = 1, linetype = "dashed") +
  geom_point(aes(y = Acumulada), color = "#d7301f", size = 2) +
  scale_x_continuous(breaks = 1:20) +
  labs(
    title    = "Varianza explicada y acumulada por dimensión (FAMD)",
    subtitle = "Azul: varianza individual | Rojo discontinuo: varianza acumulada",
    x        = "Dimensión",
    y        = "Porcentaje de varianza (%)"
  ) +
  theme_minimal() +
  theme(
    plot.title    = element_text(hjust = 0.5, size = 14, face = "bold"),
    plot.subtitle = element_text(hjust = 0.5, size = 10, color = "grey40")
  )
print(round(df_var[1:10, ], 2))

# =========================
# 6.3.3 REPRESENTACIÓN EN EL ESPACIO FAMD
# =========================

famd_data <- as.data.frame(famd_result$ind$coord[, 1:2])
names(famd_data) <- c("Dim1", "Dim2")

ggplot(famd_data, aes(x = Dim1, y = Dim2)) +
  geom_point(color = "#2c7fb8", alpha = 0.5, size = 2) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
  stat_density_2d(aes(fill = after_stat(level)), geom = "polygon", alpha = 0.2) +
  labs(
    title = "Representación de las observaciones en el espacio FAMD",
    x     = "Dimensión 1",
    y     = "Dimensión 2"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
    axis.title = element_text(size = 12)
  )
# =========================
# =========================
# 6.3.5 CONTRIBUCIÓN DE VARIABLES A LAS DIMENSIONES
# =========================

contrib <- as.data.frame(famd_result$sqload[, 1:2])
contrib$Variable <- rownames(contrib)
names(contrib)[1:2] <- c("Dim1", "Dim2")

ggplot(contrib, aes(x = reorder(Variable, Dim1), y = Dim1)) +
  geom_bar(stat = "identity", fill = "#2c7fb8") +
  geom_hline(yintercept = mean(contrib$Dim1), color = "#d7301f",
             linetype = "dashed", linewidth = 0.8) +
  coord_flip() +
  labs(
    title    = "Contribución de variables a la Dimensión 1 (FAMD)",
    subtitle = "Línea roja: contribución media",
    x        = NULL,
    y        = "R² con la dimensión"
  ) +
  theme_minimal() +
  theme(
    plot.title    = element_text(hjust = 0.5, face = "bold", size = 13),
    plot.subtitle = element_text(hjust = 0.5, size = 10, color = "grey40")
  )


ggplot(contrib, aes(x = reorder(Variable, Dim2), y = Dim2)) +
  geom_bar(stat = "identity", fill = "#74a9cf") +
  geom_hline(yintercept = mean(contrib$Dim2), color = "#d7301f",
             linetype = "dashed", linewidth = 0.8) +
  coord_flip() +
  labs(
    title    = "Contribución de variables a la Dimensión 2 (FAMD)",
    subtitle = "Línea roja: contribución media",
    x        = NULL,
    y        = "R² con la dimensión"
  ) +
  theme_minimal() +
  theme(
    plot.title    = element_text(hjust = 0.5, face = "bold", size = 13),
    plot.subtitle = element_text(hjust = 0.5, size = 10, color = "grey40")
  )

# =========================
# 6.4.1 MÉTODO DEL CODO
# =========================

set.seed(123)

wss <- sapply(1:10, function(k) {
  kmeans(famd_data[, 1:2], centers = k, nstart = 20)$tot.withinss
})

plot(
  1:10, wss,
  type = "b",
  xlab = "Número de clusters (k)",
  ylab = "Suma de cuadrados intra-cluster",
  main = "Método del codo"
)


# =========================
# 6.4.2 APLICACIÓN DE K-MEANS
# =========================

set.seed(123)

kmeans_result <- kmeans(famd_data[, 1:2], centers = 3, nstart = 20)

famd_data$cluster <- as.factor(kmeans_result$cluster)

# =========================
# 6.4.3 REPRESENTACIÓN DE CLUSTERS
# =========================
library(dplyr)
library(ggplot2)

centroides <- famd_data %>%
  group_by(cluster) %>%
  summarise(Dim1 = mean(Dim1), Dim2 = mean(Dim2))

ggplot(famd_data, aes(x = Dim1, y = Dim2, color = cluster)) +
  geom_point(size = 2, alpha = 0.7) +
  stat_ellipse(
    aes(fill = cluster),
    geom = "polygon",
    alpha = 0.2,
    color = NA
  ) +
  geom_point(data = centroides, aes(x = Dim1, y = Dim2),
             shape = 4, size = 5, color = "black", stroke = 1.5) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
  labs(
    title  = "Clusters identificados mediante k-means en el espacio FAMD",
    x      = "Dimensión 1",
    y      = "Dimensión 2",
    color  = "Cluster",
    fill   = "Cluster"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
    axis.title = element_text(size = 12),
    legend.position = "right"
  )

# =========================
# 6.4.4 CARACTERIZACIÓN DE CLUSTERS
# =========================

library(dplyr)
library(tidyr)

BD_TFG$cluster <- famd_data$cluster

cluster_summary <- BD_TFG %>%
  group_by(cluster) %>%
  summarise(
    think_time_instagram = mean(think_time_instagram),
    think_time_whatsapp  = mean(think_time_whatsapp),
    think_time_twitter   = mean(think_time_twitter),
    think_time_youtube   = mean(think_time_youtube),
    anxious_stressed     = mean(anxious_stressed),
    sleep_quality_general = mean(sleep_quality_general),
    focus_quality        = mean(focus_quality)
  )

cluster_summary

cluster_long <- cluster_summary %>%
  pivot_longer(-cluster, names_to = "Variable", values_to = "Valor")

ggplot(cluster_long, aes(x = Variable, y = Valor, fill = cluster)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(
    title = "Perfil medio de los clusters en variables seleccionadas",
    x     = NULL,
    y     = "Valor medio",
    fill  = "Cluster"
  ) +
  theme_minimal() +
  theme(
    plot.title  = element_text(hjust = 0.5, face = "bold", size = 14),
    axis.title  = element_text(size = 12),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

# =========================
# 6.4.5 SILHOUETTE
# =========================

library(cluster)

sil <- silhouette(kmeans_result$cluster, dist(famd_data[, 1:2]))

sil_df <- as.data.frame(sil)

sil_df <- sil_df %>%
  arrange(cluster, desc(sil_width)) %>%
  mutate(id = row_number())

ggplot(sil_df, aes(x = id, y = sil_width, fill = factor(cluster))) +
  geom_bar(stat = "identity", width = 1) +
  facet_wrap(~cluster, scales = "free_x") +
  labs(
    title = "Análisis de Silhouette por cluster",
    x     = "Observaciones",
    y     = "Valor de silhouette",
    fill  = "Cluster"
  ) +
  theme_minimal() +
  theme(
    plot.title   = element_text(hjust = 0.5, face = "bold"),
    axis.text.x  = element_blank(),
    axis.ticks.x = element_blank()
  )

aggregate(sil_width ~ cluster, data = sil_df, mean)
mean(sil_df$sil_width)


write.csv(summary_df, "descriptivos.csv", row.names = FALSE)





png("heatmap_spearman.png", width = 2400, height = 2000, res = 220)
corrplot(
  cor_matrix,
  method = "color", type = "upper", order = "hclust", addrect = 4,
  tl.col = "black", tl.cex = 0.70, tl.srt = 45, diag = FALSE,
  col = colorRampPalette(c("#3B4CC0", "white", "#B40426"))(200),
  mar = c(0, 0, 2, 0)
)
title("Heatmap de correlaciones de Spearman entre variables", line = 1)
dev.off()