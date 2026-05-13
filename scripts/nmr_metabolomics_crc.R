# Load libraries 
library(readxl)
library(rJava)
library(xlsxjars)
library(xlsx)

# Load dataset
cancer <- read_xlsx("bucket_tablenew.xlsx")

# Set column names
colnames(cancer) <- cancer[1, ]
cancer <- cancer[-1, ]

# Variables 'Control/Cancer' y 'Sucia/Limpia' into factors
cancer1 <- as.data.frame(cancer)
cancer1$`Control/Cancer` <- as.factor(cancer1$`Control/Cancer`)
cancer1$`Sucia/Limpia` <- as.factor(cancer1$`Sucia/Limpia`)

# Checking dimensions and NA 
dim(cancer1)
table(is.na(cancer1))

# Creation of the numeric dataset
cancernum1 <- cancer1[-c(1:3)]

# Sample names as column names 
rownames(cancernum1) <- cancer1$Names

# Removal of residual spectral signals (variables equal to 0)
remcol1 <- unlist(lapply(cancernum1, function(x) return(sum(x) == 0)))
cancernum1 <- cancernum1[, !remcol1]

# New dataset dimensions
dim(cancernum1)

# Function for Unit Variance
UV_scale <- function(z) {
  rowmean <- apply(z, 1, mean)
  rowsd <- apply(z, 1, sd)
  rv <- sweep(z, 1, rowmean, "-")
  rv <- sweep(rv, 1, rowsd, "/")
  return(rv)
}

# Scaling to Unit Variance
cancernum0 <- UV_scale(cancernum1)

# Checking scaling to Unit Variance
boxplot(cancernum0, horizontal = F, names = F, main = "Escalado a Unit Variance")
boxplot(cancernum1, horizontal = F, names = F, main = "Sin escalado")

# Creation of PCA Unit Variance
library(FactoMineR)
PCA_canc1 <- prcomp(cancernum1, scale = TRUE)

# Representation PCA Unit Variance
library(factoextra)
library(ggplot2)

fviz_pca_ind(
  PCA_canc1,
  habillage = cancer1$`Sucia/Limpia`,
  addEllipses = TRUE,
  geom = "point",
  ellipse.level = 0.95,
  ggtheme = theme_minimal()
)

# Representation loadings Unit Variance
fviz_pca_var(
  PCA_canc1,
  addEllipses = TRUE,
  geom = "text",
  label = "all",
  col.var = "darkblue",
  ellipse.level = 0.95,
  ggtheme = theme_minimal()
)

# Removal of variable 'Sucia' Unit Variance
cancer11 <- cancer1[!(cancer1$`Sucia/Limpia` == "Sucia"), ]
cancernum11 <- cancer11[-c(1, 2, 3)]

# Removal of variables equal to 0
remcol11 <- unlist(lapply(cancernum11, function(x) return(sum(x) == 0)))
cancernum11 <- cancernum11[, !remcol11]
rownames(cancernum11) <- cancer11$Names

# Creation PCA Unit Variance
PCA_canc11 <- prcomp(cancernum11, scale = TRUE)

# Representation PCA scores Unit Variance
fviz_pca_ind(
  PCA_canc11,
  habillage = cancer11$`Control/Cancer`,
  addEllipses = TRUE,
  geom = "point",
  ellipse.level = 0.95,
  ggtheme = theme_minimal()
)

# Representation loadings Unit Variance
fviz_pca_var(
  PCA_canc11,
  addEllipses = TRUE,
  geom = "text",
  label = "all",
  col.var = "darkblue",
  ellipse.level = 0.95,
  ggtheme = theme_minimal()
)

# Loadings values PCA Unit Variance
print("Seis primeros registros de Loadings")
head(PCA_canc11$rotation)[, 1:5]

# Scores values PCA Unit Variance
print("Seis primeros registros de Scores")
rownames(PCA_canc11$x) <- cancer11$Names
head(PCA_canc11$x)[, 1:5]

# Representation of variables that contribute most to PCA Unit Variance
fviz_contrib(PCA_canc11, choice = "var", axes = 1, top = 85)

# Representation of variance related to PCA Unit Variance
fviz_screeplot(PCA_canc11, addlabels = TRUE)

# Creation of a Pareto scaling function
pareto_scale <- function(z) {
  rowmean <- apply(z, 1, mean)
  rowsd <- apply(z, 1, sd)
  rowsqrtsd <- sqrt(rowsd)
  rv <- sweep(z, 1, rowmean, "-")
  rv <- sweep(rv, 1, rowsqrtsd, "/")
  return(rv)
}

# Aplication of the Pareto scaling
cancernum2 <- pareto_scale(cancernum1)

# Checking Pareto scaling
boxplot(cancernum2, horizontal = F, names = F, main = "Escalado a Pareto")
boxplot(cancernum1, horizontal = F, names = F, main = "Sin escalado")

# Removal of dirty samples
cancer12 <- cancer1[!(cancer1$`Sucia/Limpia` == "Sucia"), ]
cancernum12 <- cancer12[-c(1, 2, 3)]

# Removal of variables equal to 0
remcol12 <- unlist(lapply(cancernum12, function(x) return(sum(x) == 0)))
cancernum12 <- cancernum12[, !remcol12]
rownames(cancernum12) <- cancer12$Names

# Pareto scaling
cancernum12 <- pareto_scale(cancernum12)

# Aplication PCA Pareto
PCA_canc12 <- prcomp(cancernum12, scale = FALSE)

# Representation PCA Pareto
fviz_pca_ind(
  PCA_canc12,
  habillage = cancer12$`Control/Cancer`,
  addEllipses = TRUE,
  geom = "point",
  ellipse.level = 0.95,
  ggtheme = theme_minimal()
)

# Representation loadings Pareto
fviz_pca_var(
  PCA_canc12,
  addEllipses = TRUE,
  geom = "text",
  label = "all",
  col.var = "darkblue",
  ellipse.level = 0.95,
  ggtheme = theme_minimal()
)

# Loadings values PCA Pareto
print("Seis primeros registros de Loadings")
head(PCA_canc12$rotation)[, 1:5]

# Scores values PCA Pareto
print("Seis primeros registros de Scores")
rownames(PCA_canc12$x) <- cancer12$Names
head(PCA_canc12$x)[, 1:5]

# Representation of most contributing variables to PCA Pareto
fviz_contrib(PCA_canc12, choice = "var", axes = 1, top = 15)

# Representation of the explained variance of PCA Pareto
fviz_screeplot(PCA_canc12, addlabels = TRUE)

# Creation of function for scaling to Range Scaling
range_scale <- function(z) {
  rowmean <- apply(z, 1, mean)
  maxran <- apply(z, 1, max)
  minran <- apply(z, 1, min)
  rv <- (z - rowmean) / (maxran - minran)
  return(rv)
}

# Aplication Range Scaling
cancernum3 <- range_scale(cancernum1)

# Checking Range Scaling
boxplot(cancernum3, horizontal = F, names = F, main = "Escalado mediant Range Scaling")
boxplot(cancernum1, horizontal = F, names = F, main = "Sin escalado")

# Removal of dirty samples
cancer13 <- cancer1[!(cancer1$`Sucia/Limpia` == "Sucia"), ]
cancernum13 <- cancer13[-c(1, 2, 3)]

# Removal variables equal to 0
remcol13 <- unlist(lapply(cancernum13, function(x) return(sum(x) == 0)))
cancernum13 <- cancernum13[, !remcol13]
rownames(cancernum13) <- cancer13$Names

# Aplication of Range Scaling
cancernum13 <- range_scale(cancernum13)

# Aplication of PCA Range Scaling
PCA_canc13 <- prcomp(cancernum13, scale = FALSE)

# Representation PCA Range Scaling
fviz_pca_ind(
  PCA_canc13,
  habillage = cancer13$`Control/Cancer`,
  addEllipses = TRUE,
  geom = "point",
  ellipse.level = 0.95,
  ggtheme = theme_minimal()
)

# Representation loadings
fviz_pca_var(
  PCA_canc13,
  addEllipses = TRUE,
  geom = "text",
  label = "all",
  col.var = "darkblue",
  ellipse.level = 0.95,
  ggtheme = theme_minimal()
)

# Loadings values PCA Range Scaling
print("Seis primeros registros de Loadings")
head(PCA_canc13$rotation)[, 1:5]

# Scores values PCA Range Scaling
print("Seis primeros registros de Scores")
rownames(PCA_canc13$x) <- cancer13$Names
head(PCA_canc13$x)[, 1:5]

# Representation of most contributing variables to PCA Range Scaling
fviz_contrib(PCA_canc13, choice = "var", axes = 1, top = 21)

# Representation of the explained variance of PCA Range Scaling
fviz_screeplot(PCA_canc13, addlabels = TRUE)

# Creation function for scaling to Vast Scaling
vast_scale <- function(z) {
  rowmean <- apply(z, 1, mean)
  rowdev <- apply(z, 1, sd)
  rv <- ((z - rowmean) / rowdev) * ((rowmean) / (rowdev))
  return(rv)
}

# Aplication of Vast Scaling
cancernum4 <- vast_scale(cancernum1)

# Checking Vast Scaling
boxplot(cancernum4, horizontal = F, names = F, main = "Escalado mediante Vast Scaling")
boxplot(cancernum1, horizontal = F, names = F, main = "Sin escalado")

# Removal dirty samples
cancer14 <- cancer1[!(cancer1$`Sucia/Limpia` == "Sucia"), ]
cancernum14 <- cancer14[-c(1, 2, 3)]

# Removal of variables equal to 0
remcol14 <- unlist(lapply(cancernum14, function(x) return(sum(x) == 0)))
cancernum14 <- cancernum14[, !remcol14]
rownames(cancernum14) <- cancer14$Names

# Application of Vast Scaling
cancernum14 <- vast_scale(cancernum14)

# Application of PCA Vast Scaling
PCA_canc14 <- prcomp(cancernum14, scale = FALSE)

# Representation PCA Vast Scaling
fviz_pca_ind(
  PCA_canc14,
  habillage = cancer14$`Control/Cancer`,
  addEllipses = TRUE,
  geom = "point",
  ellipse.level = 0.95,
  ggtheme = theme_minimal()
)

# Representation loadings PCA Vast Scaling
fviz_pca_var(
  PCA_canc14,
  addEllipses = TRUE,
  geom = "text",
  label = "all",
  col.var = "darkblue",
  ellipse.level = 0.95,
  ggtheme = theme_minimal()
)

# Loadings values PCA Vast Scaling
print("Seis primeros registros de Loadings")
head(PCA_canc14$rotation)[, 1:5]

# Scores values PCA Vast Scaling
print("Seis primeros registros de Scores")
rownames(PCA_canc14$x) <- cancer14$Names
head(PCA_canc14$x)[, 1:5]

# Representation of most contributing variables to PCA Vast Scaling
fviz_contrib(PCA_canc14, choice = "var", axes = 1, top = 21)

# Representation of the explained variance
fviz_screeplot(PCA_canc14, addlabels = TRUE)

# Preparing clean samples dataset
cancerp <- as.data.frame(cancer)
cancerp$`Control/Cancer` <- as.factor(cancerp$`Control/Cancer`)
cancerp$`Sucia/Limpia` <- as.factor(cancerp$`Sucia/Limpia`)
rownames(cancerp) <- cancerp$Names
cancerlp <- cancerp[!(cancerp$`Sucia/Limpia` == "Sucia"), ]
cancerlp <- cancerlp[-c(1, 2)]

# Removal of variables equal to 0
remcollp <- unlist(lapply(cancerlp[-1], function(x) return(sum(x) == 0)))
cancerlp1 <- cancerlp[-1][, !remcollp]

library(ropls)

# PLS-DA Unit Variance
plsdacanc <- opls(cancerlp1, cancerlp$`Control/Cancer`, scaleC = "standard")

# Scores PLS-DA Unit Variance
plot(plsdacanc, typeVc = "x-score", parPaletteVc = c("coral1", "cyan3"))

# OPLS-DA Pareto
oplsdacanc <- opls(
  cancerlp1,
  cancerlp$`Control/Cancer`,
  scaleC = "pareto",
  predI = 1,
  orthoI = NA
)

# Scores OPLS-DA Pareto
plot(oplsdacanc, typeVc = "x-score", parPaletteVc = c("coral1", "cyan3"))


# NMR Metabolomics Workflow CRC
# Author: Ana del Mar Salmerón López
# Context: Master's thesis in Bioinformatics and Biostatistics, 2021
# Project: 1H NMR serum metabolomics analysis for colorectal cancer biomarker discovery
#
# Note:
# This script was originally included as Appendix B of the Master's thesis.
# Data files are not included due to privacy/confidentiality reasons.
