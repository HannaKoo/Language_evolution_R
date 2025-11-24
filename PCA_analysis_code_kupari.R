# https://github.com/StatQuest/pca_demo/blob/master/pca_demo.R 
# This code is made taken model from the above mentioned
# Hanna-Mari Kupari
# PCA for some Indo-European languages and Finnish and Estonian, to see how Romance languages group

input_file <- "output/processed_data/GB_filtered_languages_features.tsv"
GB_raw <- read_tsv(input_file)

#should only have these

Language_ID | Parameter_ID | Value

# filtered data

GB_filtered <- GB_raw %>%
  select(Language_ID, Parameter_ID, Value)

# values for PCA need to be numeric

GB_filtered <- GB_filtered %>%
  mutate(Value = as.numeric(Value))

# make sure that this really is the case, i.e. should be zero that all 
#are numeric

sum(is.na(GB_filtered$Value))

# this = 0

# a second control to see if I have my chosen languages

unique(GB_filtered$Language_ID)

# this worked, I now have my hand picked languages
#[1] "anci1242" "esto1258" "finn1318" "icel1247" "ital1282" "lati1261" "mode1248" "stan1290" "stan1293" "swed1254"

# pivoting to wide format, this is what PCA code expects

GB_wide <- GB_filtered %>%
  pivot_wider(names_from = Language_ID,
              values_from = Value)

# to control that this pivot worked

cat("Wide table:", nrow(GB_wide), "features ×", ncol(GB_wide)-1, "languages.\n")

# Now it is necassary to have the data as a matrix

data.matrix <- GB_wide %>%
  column_to_rownames("Parameter_ID") %>%
  as.matrix()

# some values could be missing, this is to ensure my PCA works even then

if (any(is.na(data.matrix))) {
  cat("Replacing NA values with row means...\n")
  for (i in 1:nrow(data.matrix)) {
    row_mean <- mean(data.matrix[i, ], na.rm = TRUE)
    data.matrix[i, is.na(data.matrix[i, ])] <- row_mean
  }
}

# Quick check of the numeric matrix
# making sure the above block worked as should
head(data.matrix)
dim(data.matrix)

# Some features are constant (all 0s or all 1s) across the 10 languages.
# If we try to scale (divide by standard deviation), this would divide by 0,
# which causes an error. Setting scale = FALSE avoids this problem.

#No standardization of columns: PCA uses raw 0/1 values.
#Works even if some features are constant across languages.
#Fine for binary typological data, especially with small datasets.

# the actual PCA code block

pca <- prcomp(t(data.matrix), scale = FALSE)


## plot pc1 and pc2
plot(pca$x[,1], pca$x[,2])

## make a scree plot
# this explains how much each of the principal components accounts for the 
# variation in my data, it is typical to be the first 1 or 2 bars


pca.var <- pca$sdev^2
pca.var.per <- round(pca.var/sum(pca.var)*100, 1)

barplot(pca.var.per, main="Scree Plot", xlab="Principal Component", ylab="Percent Variation")


## now make a fancy looking plot that shows the PCs and the variation:
library(ggplot2)

pca.data <- data.frame(Sample=rownames(pca$x),
                       X=pca$x[,1],
                       Y=pca$x[,2])
pca.data

# plotting the graph and adding the actual points in blue, code example simply in
# language (gene) labels and not that neat
 
# make sure output directory exists
plot_dir <- "output/plots"
if (!dir.exists(plot_dir)) {
  dir.create(plot_dir, recursive = TRUE)
}

plot_dir <- "output/plots"

# then do the actual plot with ggplot


pca_plot <- ggplot(pca.data, aes(x=X, y=Y, label=Sample)) +
  geom_point(color="blue", size=3) +
  geom_text(vjust=-0.5) +
  xlab(paste("PC1 - ", pca.var.per[1], "%", sep="")) +
  ylab(paste("PC2 - ", pca.var.per[2], "%", sep="")) +
  theme_bw() +
  ggtitle("PCA Graph for selected languages in Grambank")

# the save the plot as a PNG file
ggsave(filename = file.path(plot_dir, "PCA_languages_kupari.png"),
       plot = pca_plot,
       width = 8, height = 6, units = "in", dpi = 300)

# thinking what are the most important features in this 

## Get the top 10 features that contribute most to PC1
loading_scores <- pca$rotation[,1]             # rotation matrix: features × PCs
feature_scores <- abs(loading_scores)          # magnitudes
feature_score_ranked <- sort(feature_scores, decreasing = TRUE)
top_10_features <- names(feature_score_ranked[1:10])

top_10_features                               # names of the top 10 features
pca$rotation[top_10_features, 1]             # their loading scores (with + / - sign)

#    GB130      GB126      GB021      GB075      GB119      GB022      GB020      GB137      GB042      GB023 
#-0.5233556  0.3469103  0.3338879 -0.3007322  0.2945791  0.2716326  0.2716326  0.2412525 -0.1862871  0.1442735 

#check again the names in the table

colnames(GB$tables$ParameterTable)

##  Get top 10 features contributing to PC1
loading_scores <- pca$rotation[,1]              # feature loadings for PC1
feature_scores <- abs(loading_scores)           # magnitude
feature_score_ranked <- sort(feature_scores, decreasing = TRUE)
top_features <- names(feature_score_ranked[1:10])   # top 10 features

## Get feature descriptions from ParameterTable
top_feature_info <- GB$tables$ParameterTable %>%
  filter(ID %in% top_features) %>%             # use correct column name "ID"
  select(ID, Description) %>%
  mutate(Loading = loading_scores[ID]) %>%     # add signed loadings
  arrange(desc(abs(Loading)))

top_feature_info

# check hot it looks
#   View(top_feature_info)

# this has unatrictive summary sections, cleaning those out

View(top_feature_info_clean <- top_feature_info %>%
       mutate(
         Description = gsub("## Summary.*", "", Description),  # remove everything starting with ## Summary
         Description = gsub("##", "", Description),            # remove leftover ##
         Description = gsub("\\s+", " ", Description)         # replace newlines/tabs with space
       ))

#And then output is saved

write_tsv(top_feature_info_clean, "output/processed_data/top_features_PC1.tsv")
