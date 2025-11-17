df <- data.frame(
  Latin   = c(0,0,0,0,1,1),
  English = c(1,1,1,0,0,1),
  Italian = c(1,1,1,0,0,1),
  Tsonga  = c(0,0,0,1,1,0),
  row.names = c(
    "Definite/specific articles",
    "Indefinite articles",
    "Prenominal articles",
    "Demonstrative classifiers",
    "3+ distance contrasts",
    "Conjugation classes"
  )
)


# Manhattan distance between the four language vectors
# the part in code: "t(df)" transposes the data frame
# the function "dist()" creates a distance matrix, 
# Using "manhattan" means as the argument for the method

d <- dist(t(df), method = "manhattan")

# Classical MDS for visualization (multi-directional scaling)
mds <- cmdscale(d, k = 2)


# MDS compresses this data into 2 dimensions (originally 6, as I have 6 featues)

plot(mds,
     type = "n",
     xlab = "Dimension 1",
     ylab = "Dimension 2",
     main = "Languages in feature space (Manhattan distance)"
)
text(mds, labels = rownames(mds), cex = 1.2)

# where:
# text() Draw labels at coordinates
# Show each language as a point

# finally make a small calculation matrix to show distances
dist(t(df), method = "manhattan")

# for illustration purpose

# Perform MDS
d <- dist(t(df), method = "manhattan")
mds <- cmdscale(d, k = 2)

# Prepare plot
plot(mds,
     type = "n",
     xlab = "Dim 1", ylab = "Dim 2",
     main = "Languages in Manhattan (City-block) Visualization")

# Add labels
text(mds, labels = rownames(mds), cex = 1.3)

# Function to draw a Manhattan path (L-shape)
manhattan_path <- function(p1, p2, ...) {
  # move horizontally, then vertically
  segments(p1[1], p1[2], p2[1], p1[2], ...)  # horizontal leg
  segments(p2[1], p1[2], p2[1], p2[2], ...)  # vertical leg
}

# Draw city-block paths between all languages
coords <- mds
langs <- rownames(coords)

# Choose a faint color
col <- rgb(0.2, 0.2, 0.8, alpha = 0.3)

for (i in 1:(nrow(coords)-1)) {
  for (j in (i+1):nrow(coords)) {
    manhattan_path(coords[i,], coords[j,], col = col, lwd = 2)
  }
}

# Manhattan distances
d <- dist(t(df), method = "manhattan")

# Classical MDS
mds <- cmdscale(d, k = 2)

# define colors for each language
cols <- c("red", "blue", "green", "purple")
# name the vector in the same order as the rows in mds
names(cols) <- rownames(mds)

# Plot without labels
plot(mds,
     type = "n",
     xlab = "Dimension 1",
     ylab = "Dimension 2",
     main = "Languages in Manhattan (City-block) Visualization")

# Draw colored points
points(mds, pch = 19, cex = 2, col = cols)

# Function to draw an L-shaped Manhattan path
manhattan_path <- function(p1, p2, col, ...) {
  segments(p1[1], p1[2], p2[1], p1[2], col = col, ...)  # horizontal
  segments(p2[1], p1[2], p2[1], p2[2], col = col, ...)  # vertical
}

# Draw paths between all language pairs
coords <- mds
n <- nrow(coords)

for (i in 1:(n-1)) {
  for (j in (i+1):n) {
    manhattan_path(coords[i,], coords[j,], col = "gray70", lwd = 1.5)
  }
}

