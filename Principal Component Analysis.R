library(permute)
library(lattice)
library(vegan)
library(ggplot2)
library(plyr)
library(Rmisc)
library(dplyr)
library(factoextra)
library(ggrepel)
library(GPArotation)
library(reshape2)
library(psych)
library(tidyr)

data <- read.csv("C:/Users/s5320637/OneDrive - Griffith University/3rd Paper/Data_manuscriptLU10kmNlog.csv")
data <- data %>% mutate_if(is.character, as.factor)

head(data)

# Subset the data to include only numerical variables
data_numerical <- data[, 1:17]
head(data_numerical)

data_numerical <- data_numerical %>% select(where(is.numeric))

# Scale the data 
data_scaled <- scale(data_numerical)


# Perform PCA
pca_result <- prcomp(data_scaled, center = TRUE, scale. = TRUE)

# View PCA summary
summary(pca_result)

# Extract eigenvalues (square of standard deviations)
eigenvalues <- pca_result$sdev^2

# View eigenvalues
eigenvalues

# Plot eigenvalues (scree plot)
plot(eigenvalues, type = "b", main = "Scree Plot", xlab = "Principal Components", ylab = "Eigenvalues")


# Select components with eigenvalues greater than 1
selected_components <- which(eigenvalues > 1)

# Print the selected components
selected_components


# View the loadings (contribution of variables to components) 
pca_result$rotation


# View the principal component scores
pca_result$x

# Scree plot
scree_values <- pca_result$sdev^2 / sum(pca_result$sdev^2) * 100
barplot(scree_values, main = "Scree Plot", xlab = "Principal Components", ylab = "Variance Explained (%)")


# Biplot of PCA (PC1 vs. PC2)
biplot(pca_result, scale = 0)

# Scree plot
fviz_screeplot(pca_result, addlabels = TRUE, ylim = c(0, 75))

# Biplot


fviz_pca_biplot(pca_result, 
                repel = TRUE, 
                col.var = "black", 
                col.ind = "purple4") +
  
  # Apply a clean background theme
  theme_bw(base_size = 14) +  # Change to theme_classic() if preferred
  
  # Customize title and axis labels
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 10),
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 12, color = "black"),
    panel.grid.major = element_line(color = "gray80", linetype = "dotted"),
    panel.grid.minor = element_blank(),
    legend.position = "bottom",  # Move legend to bottom
    legend.text = element_text(size = 12)
  )




###### Add physiochemical parametres ######

data_numerical <- data[, 3:17]
head(data_numerical)
data_numerical <- data_numerical %>% select(where(is.numeric))

# Scale the data 
data_scaled <- scale(data_numerical)


env_data <- data[, c("pH", "EC", "TOC", "AVS", "TN", "Clay", "Silt", "Sand")]

# Perform PCA
pca_result <- prcomp(data_scaled, center = TRUE, scale. = TRUE)

# View PCA summary
summary(pca_result)

# Extract principal component scores
pca_scores <- pca_result$x

# Correlate environmental variables with PCA axes
correlation_env <- cor(env_data, pca_scores)

# Display correlation matrix
print(correlation_env)


# Combine PCA and environmental variables
fviz_pca_biplot(pca_result, repel = TRUE,geom.var = "arrow",
  col.var = "blue",         # Color of PCA variable arrows
  col.ind = "red"   ) +         # Color of data points
geom_segment(aes( x = 0, y = 0,
      xend = correlation_env[,"PC1"],
      yend = correlation_env[,"PC2"] ),
    data = as.data.frame(correlation_env),
    arrow = arrow(length = unit(0.2, "cm")),
    color = "green"
  )

# Define a scaling factor for arrows
arrow_scaling <- 4  # Adjust this value to control the arrow length

# Scale the environmental variable coordinates
cor_env_df <- as.data.frame(correlation_env)
cor_env_df$Variable <- rownames(correlation_env)
cor_env_df$PC1 <- cor_env_df$PC1 * arrow_scaling
cor_env_df$PC2 <- cor_env_df$PC2 * arrow_scaling

# PCA scores for individuals
pca_scores_df <- as.data.frame(pca_scores)
pca_scores_df$Sample <- rownames(pca_scores_df)

# Merge the metadata (e.g., Site and Wet Type) into the PCA scores
pca_scores_df <- cbind(pca_scores_df, data[, c("Site", "Wet_type")])

# Improved PCA plot with scaled arrows
ggplot(pca_scores_df, aes(x = PC1, y = PC2)) +
  # Plot sample points categorized by Wet Type and Site
  geom_point(aes(color = Site, shape = Wet_type), size = 4) +
  scale_color_manual(values = c("Jacobs Well" = "purple4", "Logan" = "green4", "Tingalpa" = "yellow3"))+

  # Add scaled arrows for environmental variables 
  geom_segment(
    data = cor_env_df,
    aes(x = 0, y = 0, xend = PC1, yend = PC2),
    arrow = arrow(length = unit(0.2, "cm")),
    color = "darkgrey",
    size = 0.8
  ) +
  
  # Add variable labels with repel
  geom_text_repel(
    data = cor_env_df,
    aes(x = PC1, y = PC2, label = Variable),
    size = 5,
    color = "black"
  ) +
  
  # Customize the title and axis labels
  labs(
    title = "",
    x = "PC1 (59.3%)",
    y = "PC2 (13.4%)",
    color = "Wetland Type",
    shape = "Site"
  ) +
  
  # Enhance the theme
  theme_bw(base_size = 14) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
    axis.title = element_text(face = "bold")
  ) 










