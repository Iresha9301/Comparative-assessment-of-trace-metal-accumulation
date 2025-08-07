
library(Matrix)
library(ggplot2)
library(gridExtra)
library(lattice)
library(plyr)
library(Rmisc)
library(patchwork)
library(dplyr)
library(reshape2)
library(corrplot)
library(Hmisc)

dat <- read.csv("C:/Users/s5320637/OneDrive - Griffith University/3rd Paper/Manuscript edits/MetalPhysLog.csv")
dat <- dat %>% mutate_if(is.character, as.factor)
Mdat <- dat %>% filter(Wet_type == "Mangrove")

# Select only numeric columns
numeric_columns <- sapply(Mdat, is.numeric)
dat_numeric <- Mdat[, numeric_columns]

# Compute the correlation matrix
correlation_matrix <- cor(dat_numeric, method = "pearson")


# Calculate R-squared values
r_squared_matrix <- correlation_matrix^2

# Print R² matrix
print(r_squared_matrix)

#print(correlation_matrix)
print(correlation_matrix)

# Filter the correlation matrix to show only metals vs. soil properties
metal_cols <- c("Sc", "V", "Cr", "Mn", "Fe", "Co", "Ni", "Cu", "Zn", "As", "Se", "Mo", "Cd", "Sn", "Pb")
soil_cols <- c("pH", "EC", "TN","TOC","AVS","Clay","Silt","Sand")

# Extract the subset of the correlation matrix
metals_soil_cor <- correlation_matrix[metal_cols, soil_cols]

# Convert to long format
metals_soil_long <- melt(metals_soil_cor)

# Create the focused heatmap
ggplot(data = metals_soil_long, aes(x = Var2, y = Var1, fill = value)) +
  geom_tile(color = "white") +
  scale_fill_gradient2(low = "brown4", high = "blue4",
                       mid = "white", midpoint = 0,
                       limit = c(-1, 1), space = "Lab",
                       name = "pearson\nCorrelation") +
  theme_minimal() +
  labs(x = "Soil Properties", y = "Metals", 
       title = "Correlation between Metals and Soil Properties - Mangroves") +
  theme(axis.text.x = element_text(angle = 0, vjust = 0.5)) +
  coord_fixed()


# Add a column for absolute correlation value and direction
metals_soil_long$abs_value <- abs(metals_soil_long$value)
metals_soil_long$direction <- ifelse(metals_soil_long$value >= 0, "Positive", "Negative")


MangCorrBarPlot <- ggplot(metals_soil_long, aes(x = Var1, y = value, fill = direction)) +
  geom_bar(stat = "identity") +
  facet_wrap(~ Var2, ncol = 8) +
  scale_fill_manual(values = c("Negative" = "brown4", "Positive" = "blue4")) +
  labs(x = "Metals", y = "Correlation Coefficient", 
       title = "Mangroves") +
  coord_flip() +
  theme_bw() +
  theme(legend.position = "none") +
  ylim(-1, 1)

MangCorrBarPlot


#### Add significant marks ####

rcorr_res <- rcorr(as.matrix(dat_numeric), type = "pearson")
p_values <- rcorr_res$P

pval_subset <- p_values[metal_cols, soil_cols]
pval_long <- reshape2::melt(pval_subset, value.name = "p_value")

metals_soil_merged <- merge(metals_soil_long, pval_long, by = c("Var1", "Var2"))


metals_soil_merged$sig <- cut(metals_soil_merged$p_value,
                              breaks = c(-Inf, 0.01, Inf),
                              labels = c("*", ""))


MangCorrBarPlot1 <- ggplot(metals_soil_merged, aes(x = Var1, y = value, fill = direction)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = sig, y = ifelse(value > 0, value + 0.05, value - 0.05)),
            size = 8, fontface = "bold", color = "black") +
  facet_wrap(~ Var2, ncol = 8) +
  scale_fill_manual(values = c("Negative" = "brown4", "Positive" = "blue4")) +
  labs(x = "Metals", y = "Correlation Coefficient", 
       title = "Mangroves") +
  coord_flip() +
  theme_bw() +
  theme(legend.position = "none",
        text = element_text(size = 14),   # Increase text size globally
        axis.title = element_text(size = 16),  # Axis titles
        axis.text = element_text(size = 14),   # Axis labels
        plot.title = element_text(size = 18)  # Plot titles
  )  +
  ylim(-1.1, 1.1)

MangCorrBarPlot1


Sdat <- dat %>% filter(Wet_type == "Salt Marsh")

# Select only numeric columns
numeric_columns <- sapply(Sdat, is.numeric)
dat_numeric <- Sdat[, numeric_columns]

# Compute the correlation matrix
correlation_matrix <- cor(dat_numeric, method = "pearson")
print(correlation_matrix)

# Filter the correlation matrix to show only metals vs. soil properties
metal_cols <- c("Sc", "V", "Cr", "Mn", "Fe", "Co", "Ni", "Cu", "Zn", "As", "Se", "Mo", "Cd", "Sn", "Pb")
soil_cols <- c("pH", "EC", "TN","TOC","AVS","Clay","Silt","Sand")

# Extract the subset of the correlation matrix
metals_soil_cor <- correlation_matrix[metal_cols, soil_cols]

# Convert to long format
metals_soil_long <- melt(metals_soil_cor)

# Create the focused heatmap
ggplot(data = metals_soil_long, aes(x = Var2, y = Var1, fill = value)) +
  geom_tile(color = "white") +
  scale_fill_gradient2(low = "brown4", high = "blue4",
                       mid = "white", midpoint = 0,
                       limit = c(-1, 1), space = "Lab",
                       name = "pearson\nCorrelation") +
  theme_minimal() +
  labs(x = "Soil Properties", y = "Metals", 
       title = "Correlation between Metals and Soil Properties - Salt Marsh") +
  theme(axis.text.x = element_text(angle = 0, vjust = 0.5)) +
  coord_fixed()

# Add a column for absolute correlation value and direction
metals_soil_long$abs_value <- abs(metals_soil_long$value)
metals_soil_long$direction <- ifelse(metals_soil_long$value >= 0, "Positive", "Negative")

# Create a bar plot
SMCorrBarPlot1 <- ggplot(metals_soil_long, aes(x = Var1, y = value, fill = direction)) +
  geom_bar(stat = "identity") +
  facet_wrap(~ Var2, ncol = 8) +
  scale_fill_manual(values = c("Negative" = "brown4", "Positive" = "blue4")) +
  labs(x = "Metals", y = "Correlation Coefficient", 
       title = "Salt Marsh") +
  coord_flip() +
  theme_bw() +
  theme(legend.position = "none") +
  ylim(-1, 1)

SMCorrBarPlot1


#### Add significant marks ####

rcorr_res <- rcorr(as.matrix(dat_numeric), type = "pearson")
p_values <- rcorr_res$P

pval_subset <- p_values[metal_cols, soil_cols]
pval_long <- reshape2::melt(pval_subset, value.name = "p_value")

metals_soil_merged <- merge(metals_soil_long, pval_long, by = c("Var1", "Var2"))


metals_soil_merged$sig <- cut(metals_soil_merged$p_value,
                              breaks = c(-Inf, 0.01, Inf),
                              labels = c("*", ""))


SMCorrBarPlot2 <- ggplot(metals_soil_merged, aes(x = Var1, y = value, fill = direction)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = sig, y = ifelse(value > 0, value + 0.05, value - 0.05)),
            size = 8, fontface = "bold", color = "black") +
  facet_wrap(~ Var2, ncol = 8) +
  scale_fill_manual(values = c("Negative" = "brown4", "Positive" = "blue4")) +
  labs(x = "Metals", y = "Correlation Coefficient", 
       title = "Salt Marsh") +
  coord_flip() +
  theme_bw() +
  theme(legend.position = "none",
    text = element_text(size = 14),   # Increase text size globally
    axis.title = element_text(size = 16),  # Axis titles
    axis.text = element_text(size = 14),   # Axis labels
    plot.title = element_text(size = 18)  # Plot titles
  )  +
  ylim(-1.1, 1.1)

SMCorrBarPlot2

# Combine the plots side by side
combined_plot <-  MangCorrBarPlot1 / SMCorrBarPlot2 



# Display the combined plot
combined_plot



# Save the combined plot
ggsave("outputs/CombinedBarPlot.png", 
       plot = combined_plot,
       width = 7, 
       height = 6, 
       dpi = 300)





