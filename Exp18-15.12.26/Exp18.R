# EXPERIMENT 18
# MULTIVARIATE DATA VISUALIZATION USING MATRIX PLOTS

# Load dataset
measurements <- iris[, 1:4]

names(measurements) <- c(
  "Sepal length",
  "Sepal width",
  "Petal length",
  "Petal width"
)

species <- iris$Species

# Define colours and plotting symbols
colours <- c("#0072B2", "#D55E00", "#00805C")
symbols <- c(16, 17, 15)

group <- as.integer(species)

# Draw scatterplot matrix
draw_matrix <- function() {
  
  old_par <- par(no.readonly = TRUE)
  
  on.exit(par(old_par))
  
  par(oma = c(4, 2, 4, 2))
  
  pairs(
    measurements,
    panel = function(x, y, ...) {
      points(
        x, y,
        col = colours[group],
        pch = symbols[group],
        cex = 0.65
      )
    },
    cex.labels = 0.9,
    gap = 1
  )
  
  mtext(
    "Measurements by Iris Species",
    side = 3,
    outer = TRUE,
    line = 1,
    font = 2,
    cex = 1.3
  )
  
  legend(
    "bottom",
    inset = -0.18,
    legend = levels(species),
    col = colours,
    pch = symbols,
    horiz = TRUE,
    bty = "n",
    xpd = TRUE
  )
}

# Export PNG image
png(
  "exp18_iris_matrix.png",
  width = 7,
  height = 6,
  units = "in",
  res = 300
)

draw_matrix()

invisible(dev.off())

# Calculate Pearson correlations
cat("Pearson correlations (all 150 flowers)\n")

print(round(cor(measurements), 3))

cat("\nPNG saved:",
    file.exists("exp18_iris_matrix.png"), "\n")

cat("File: exp18_iris_matrix.png\n")