library(ggplot2)
library(plotly)
library(htmlwidgets)

# Limpiar el entorno de trabajo
rm(list=ls())

# Cargar los datos
df <- read.table("snps_babA_730.tsv", sep = "\t", row.names = 1, header = TRUE)
md <- read.csv("metadatos.csv")

# Transponer los datos
df_t <- t(df)

# Realizar PCA
pca <- prcomp(df_t, scale. = TRUE)
#pca <- prcomp(df_t, scale. = TRUE, rank. = min(ncol(df_t), nrow(df_t))) 


plot(pca)
pca

# Crear un data frame con los resultados del PCA para ggplot
df_pca <- as.data.frame(pca$x[, 1:4])
df_pca$ID <- rownames(df_pca)
df_pca$Ancestry <- md$Ancestry

# Verificar la estructura del data frame de PCA
str(df_pca)

# Graficar el PCA utilizando ggplot2
pcaplot <- ggplot(data = df_pca, aes(x = PC1, y = PC2, label = ID)) +
  geom_point(aes(color = Ancestry)) +
  scale_color_manual(values = c('#000000', '#FFD966', '#008041', '#EB3D4F', '#d5b7ed',
                                '#B08958', '#947145', '#D9D9D9', '#7F7F7F', '#C93342',
                                '#DB5ABC', '#7B4BA0', '#d62fae', '#e6a5d6', '#aacde3',
                                '#0096FF', '#FAB778')) +
  theme_test() +
  #xlab(xlabel) +
  # ylab(ylabel) +
  ggtitle("PCA Plot")

# Mostrar el gráfico ggplot
print(pcaplot)

# Convertir el gráfico ggplot a plotly
gg_plotly <- ggplotly(pcaplot)
print(gg_plotly)

# Guardar el gráfico ggplot como imagen
ggsave(filename = '/Users/mpg/Downloads/Doctorado/1_sem/snps/pca_snps_ancestry.png', plot = pcaplot, width = 8, height = 6, units = 'in', bg = 'white')



# PCA 3D
# Graficar el PCA en 3D usando plotly
pca_3d <- plot_ly(df_pca, 
                  x = ~PC1, y = ~PC2, z = ~PC3, 
                  color = ~Ancestry, 
                  text = ~ID, 
                  colors = c('#000000', '#FFD966', '#008041', '#EB3D4F', '#d5b7ed',
                             '#B08958', '#947145', '#D9D9D9', '#7F7F7F', '#C93342',
                             '#DB5ABC', '#7B4BA0', '#d62fae', '#e6a5d6', '#aacde3',
                             '#0096FF', '#FAB778')) %>%
  add_markers() %>%
  layout(scene = list(xaxis = list(title = "PC1"),
                      yaxis = list(title = "PC2"),
                      zaxis = list(title = "PC3")),
         title = "PCA 3D Plot")

# Mostrar el gráfico
pca_3d

# Guardar en un archivo HTML
saveWidget(pca_3d, "/Users/mpg/Downloads/Doctorado/1_sem/snps/PCA_3D.html", selfcontained = TRUE)





# PCA PC1 vs PC3
pcaplot_pc1_pc3 <- ggplot(data = df_pca, aes(x = PC1, y = PC3, label = ID)) +
  geom_point(aes(color = Ancestry)) +
  scale_color_manual(values = c('#000000', '#FFD966', '#008041', '#EB3D4F', '#d5b7ed',
                                '#B08958', '#947145', '#D9D9D9', '#7F7F7F', '#C93342',
                                '#DB5ABC', '#7B4BA0', '#d62fae', '#e6a5d6', '#aacde3',
                                '#0096FF', '#FAB778')) +
  theme_test() +
  ggtitle("PCA Plot (PC1 vs PC3)")

# Convertir a plotly
ggplotly(pcaplot_pc1_pc3)
# Guardar el gráfico ggplot como imagen
ggsave(filename = '/Users/mpg/Downloads/Doctorado/1_sem/snps/pca_1vs3_snps_ancestry.png', plot = pcaplot_pc1_pc3, width = 8, height = 6, units = 'in', bg = 'white')




# PC1 vs PC4
pcaplot_pc1_pc4 <- ggplot(data = df_pca, aes(x = PC1, y = PC4, label = ID)) +
  geom_point(aes(color = Ancestry)) +
  scale_color_manual(values = c('#000000', '#FFD966', '#008041', '#EB3D4F', '#d5b7ed',
                                '#B08958', '#947145', '#D9D9D9', '#7F7F7F', '#C93342',
                                '#DB5ABC', '#7B4BA0', '#d62fae', '#e6a5d6', '#aacde3',
                                '#0096FF', '#FAB778')) +
  theme_test() +
  ggtitle("PCA Plot (PC1 vs PC4)")

# Convertir a plotly
ggplotly(pcaplot_pc1_pc4)

# Guardar el gráfico ggplot como imagen
ggsave(filename = '/Users/mpg/Downloads/Doctorado/1_sem/snps/pca_1vs4_snps_ancestry.png', plot = pcaplot_pc1_pc4, width = 8, height = 6, units = 'in', bg = 'white')



# Esto se coloca en la fila 21

# Obtener los eigenvalues (varianza explicada por cada componente principal)
# eigenvalues <- pca$sdev^2
# 
# # Crear un data frame para el gráfico
# df_eigenvalues <- data.frame(
#   PC = paste0("PC", 1:length(eigenvalues)),
#   Varianza = eigenvalues
# )
# 
# # Generar el gráfico de barras
# barras_pca <- ggplot(df_eigenvalues[1:9,], aes(x = PC, y = Varianza)) +
#   geom_bar(stat = "identity", fill = "lightgreen") +
#   geom_text(aes(label = sprintf("%.2f", Varianza)), vjust = -0.5) +
#   ylim(0, max(df_eigenvalues$Varianza[1:10]) + 10) +
#   xlab("Componentes Principales") +
#   ylab("Varianza Explicada (Eigenvalues)") +
#   ggtitle("Varianza Explicada por los Primeros 10 Componentes Principales (Eigenvalues)") +
#   theme_minimal()
# 
# # Mostrar el gráfico
# print(barras_pca)
# 
# ggsave(filename = '/Users/MPG/Documents/PROYECTO/SECUENCIAS_BabA/DATOS_CORRECTOS/cepas_codificables/ANALISIS/SNPS/9eigenvaluesPCAgreen.png', plot = barras_pca, width = 8, height = 6, units = 'in', bg = 'white')
# 
# 
# 
# 


# # Calcular los porcentajes de varianza explicada
# var_explicada <- pca$sdev^2 / sum(pca$sdev^2) * 100
# 
# # Crear un data frame para el gráfico
# df_varianza <- data.frame(
#   PC = paste0("PC", 1:10),
#   Porcentaje = var_explicada[1:10]
# )
# 
# # Generar el gráfico de barras
# barras_pca <- ggplot(df_varianza, aes(x = PC, y = Porcentaje)) +
#   geom_bar(stat = "identity", fill = "skyblue") +
#   geom_text(aes(label = sprintf("%.2f%%", Porcentaje)), vjust = -0.5) +
#   ylim(0, max(var_explicada[1:10]) + 10) +
#   xlab("Componentes Principales") +
#   ylab("Porcentaje de Varianza Explicada") +
#   ggtitle("Porcentaje de Varianza Explicada por los Primeros 10 Componentes Principales") +
#   theme_minimal()
# 
# # Mostrar el gráfico
# print(barras_pca)



# 
# # Crear etiquetas de los ejes con los porcentajes de varianza explicada
# xlabel <- paste("PC1 (", round(var_explicada[1], 2), "%)", sep="")
# ylabel <- paste("PC2 (", round(var_explicada[2], 2), "%)", sep="")

# # Graficar el PCA utilizando plot básico
# plot(pca$x[,1], pca$x[,2], xlab=xlabel, ylab=ylabel, main="PCA Plot")

