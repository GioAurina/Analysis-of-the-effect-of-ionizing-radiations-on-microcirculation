
# riempimento buchi attraverso formule 

library(readxl)

#### DATASET ####
data_micro1 <- read_excel("dataset_microcircolo.xlsx")
dim(data_micro1)
str(data_micro1)

data_micro2 <- read_excel("dataset_microcircolo.xlsx",sheet ="2mis_h&n")
dim(data_micro2)

data_micro3 <- read_excel("dataset_microcircolo.xlsx",sheet ="3mis_h&n")
dim(data_micro3)

data_micro4 <- read_excel("dataset_microcircolo.xlsx",sheet ="4mis_h&n")
dim(data_micro4)

data_micro5 <- read_excel("dataset_microcircolo.xlsx",sheet ="5mis_h&n")
dim(data_micro5)

data_micro6 <- read_excel("dataset_microcircolo.xlsx",sheet ="6mis_h&n")
dim(data_micro6)

data_micro7 <- read_excel("dataset_microcircolo.xlsx",sheet ="7mis_h&n")
dim(data_micro7)

# seleziono le colonne che possono essere utili per adesso
library(dplyr)

data_micro1 <-   data_micro1 %>%
  select(Name, `N MEASURE`, Status, TimePeriods, Flow, `Total density`, CBV_abs, 
         CBV_rel, CBV_RC, `CBV-dyn`, `PBR4-25`)
data_micro2 <- data_micro2 %>%
  select(Name, `N MEASURE`, Status, TimePeriods, Flow, `Total density`, CBV_abs, 
         CBV_rel, CBV_RC, `CBV-dyn`, `PBR4-25`)
data_micro3 <- data_micro3 %>%
  select(Name, `N MEASURE`, Status, TimePeriods, Flow, `Total density`, CBV_abs, 
         CBV_rel, CBV_RC, `CBV-dyn`, `PBR4-25`)
data_micro4 <- data_micro4 %>%
  select(Name, `N MEASURE`, Status, TimePeriods, Flow, `Total density`, CBV_abs, 
         CBV_rel, CBV_RC, `CBV-dyn`, `PBR4-25`)
data_micro5 <- data_micro5 %>%
  select(Name, `N MEASURE`, Status, TimePeriods, Flow, `Total density`, CBV_abs, 
         CBV_rel, CBV_RC, `CBV-dyn`, `PBR4-25`)
data_micro6 <- data_micro6 %>%
  select(Name, `N MEASURE`, Status, TimePeriods, Flow, `Total density`, CBV_abs, 
         CBV_rel, CBV_RC, `CBV-dyn`, `PBR4-25`)
data_micro7 <- data_micro7 %>%
  select(Name, `N MEASURE`, Status, TimePeriods, Flow, `Total density`, CBV_abs, 
         CBV_rel, CBV_RC, `CBV-dyn`, `PBR4-25`)

# unisco il dataset
data <- rbind( data_micro1, data_micro2, data_micro3, data_micro4, 
               data_micro5, data_micro6, data_micro7 )

#seleziono le colonne utili alla pca

microctot <- data %>%
  select(Name, `N MEASURE`, Flow, `Total density`, CBV_abs, 
         CBV_rel, CBV_RC, `CBV-dyn`, `PBR4-25`)
#rimozione  NA
microctot <- na.omit(microctot)
dim(microctot)

microc <- microctot %>%
  select( Flow, `Total density`, CBV_abs, 
         CBV_rel, CBV_RC, `CBV-dyn`, `PBR4-25`)




#### PCA ####

library(GGally)
ggpairs(microc)

boxplot(scale(x = microc, center = T, scale = F), las = 2, col = 'gold')


## PCA on the original data -------------------------------------------------------------------
# skippabile probabilmente


pc.microc <- princomp(microc, scores = T)
pc.microc
summary(pc.microc)

# To obtain the rows of the summary:
# Standard deviation of the components
pc.microc$sd
# Proportion of variance explained by each PC
pc.microc$sd^2 / sum(pc.microc$sd^2)
# Cumulative proportion of explained variance
cumsum(pc.microc$sd^2) / sum(pc.microc$sd^2)

# Get loadings (coefficients of the linear combination of the original variables that defines each
# principal component)
load.tour <- pc.microc$loadings
load.tour # P matrix (matrice diagonalizzante della matrice varianza)
load.tour[, 1:7]

# graphical representation of the loadings of the first three principal components
par(mfrow = c(3,1))
for(i in 1:3) barplot(load.tour[,i], ylim = c(-0.5, 0.5))

# Interpretation of the loadings:
# First PC: weighted average of the number of flow and total density
# Second PC: contrast(different sign loads) between flow and total density
# Third PC: weighted avarege of CBV abs and CBV dyn

# The loadings reflect the previous observation: the first 3 PCs are 
# driven by the variables displaying the highest variability

layout(matrix(c(2, 3, 1, 3), 2, byrow = TRUE))

# Variance explained by the principal components
plot(pc.microc, las = 2, main = 'Principal components', ylim = c(0, 1.7e5))

# Variances of original variables
barplot(sapply(microc, sd)^2, las = 2, main = 'Original Variables', ylim = c(0, 1.7e5),
        ylab = 'Variances')

# Plot contribution to the total variance by number of components
plot(cumsum(pc.microc$sd^2) / sum(pc.microc$sd^2), type = 'b', axes = FALSE,
     xlab = 'Number of components', ylab = 'Contribution to the total variance', ylim = c(0, 1))
abline(h = 1, col = 'blue')
abline(h = 0.8, lty = 2, col = 'blue')
box()
axis(2, at = 0:10/10, labels = 0:10/10)
axis(1, at = 1:ncol(microc), labels = 1:ncol(microc), las = 2)


## PCA on the standardized variables ----------------------------------------------------------
microc.sd <- scale(microc)
microc.sd <- data.frame(microc.sd)

head(microc.sd)

# Boxplot
par(mfrow = c(1, 1))
boxplot(microc.sd, las = 2, col = 'gold')

pc.microc <- princomp(microc.sd, scores = T)
pc.microc
summary(pc.microc)

layout(matrix(c(2, 3, 1, 3), 2, byrow = TRUE))

# Variance explained by the principal components
plot(pc.microc, las = 2, main = 'Principal Components', ylim = c(0, 7))
abline(h = 1, col = 'blue')

# Variances of original variables
barplot(sapply(microc.sd, sd)^2, las = 2, main = 'Original Variables', ylim = c(0, 7),
        ylab = 'Variances')
abline(h = 1, col = 'blue')

# Plot contribution to the total variance by number of components
plot(cumsum(pc.microc$sde^2) / sum(pc.microc$sde^2), type = 'b', axes = FALSE, 
     xlab = 'Number of components', ylab = 'Contribution to the total variance', ylim = c(0, 1))
abline(h = 1, col = 'blue')
abline(h = 0.8, lty = 2, col = 'blue')
box()
axis(2, at = 0:10/10, labels = 0:10/10)
axis(1, at = 1:ncol(microc.sd), labels = 1:ncol(microc.sd), las = 2)

####22 MAGGIO 2024

load.tour <- pc.microc$loadings
load.tour

# Graphical representation
par(mar = c(2,2,2,1), mfrow=c(3,1))
for(i in 1:3){barplot(load.tour[,i], ylim = c(-1, 1), main=paste('Loadings PC ',i,sep=''))
  abline(h = 0, col = 'blue')}
# Interpretation of the loadings:
# In this case, the first PC increases with FLOW, TOTAL DENSITY and CBV-ABS and
#                            decreases with CBV-REL and CBV-RC
# The second PC contrasts the more expensive solutions (4,5 stars hotels and residences)
# against the cheap solutions (1,2 stars hotels and B&B)

# High PC1: general high flow of tourists
# Low PC1: general low flow of tourists 
# High PC2: high flow for expensive solutions, low flow for cheap solutions
# Low PC2: low flow for expensive solutions, high flow for cheap solutions


## Scores -------------------------------------------------------------------------------------
scores.microc <- pc.microc$scores
scores.microc

# Scatter plot of the scores
par(mfrow = c(1,1))
plot(scores.microc[, 1:2])
abline(h=0, v=0, lty=2, col='grey')

# Biplot
par(mfrow = c(1, 1))
biplot(pc.microc)

# Let's use the CATEGORICAL variables to further interpret the results
head(microc.label)

# Color according to Month
# We order the labels according to time order

microc.label<- microctot %>%
  select(,1:2)
microc.label<-data.frame(microc.label)

head(microc.label)


meas<- c(" #01 Measurement", " #02 Measurement", " #03 Measurement", " #04 Measurement", " #05 Measurement", " #06 Measurement", " #07 Measurement")


microc.label[, 2] <- factor(microc.label[ ,2])
microc.label[, 2]
meas<-levels(microc.label[, 2])
# Define a cyclic palette
colors <- c("#2D1857", "#6C47C7", "#7A8CDD", "#68B5C5",
              "#108963", "#025A26", "#013814")
colors <- c("grey", "yellow", "orange", "red",
            "brown", "black", "black")

n<-dim(scores.microc)[1]

col.lab1 <- rep(NA, n)



for(i in 1:n)
 col.lab1[i] <- colors[which(microc.label[i, 2] == levels(microc.label[, 2]))]
 
col.lab1
plot(scores.microc[, 1:2], col = col.lab1, pch = 19, xlim = c(-8, 25), ylim = c(-3, 3.2), xlab='I principal component', ylab='II principal component')
abline(h = -3, v = -8, col = 1)
points(scores.microc[, 1], rep(-3, n), col = col.lab1, pch = 19)
points(rep(-8, n), scores.microc[, 2], col = col.lab1, pch = 19)
abline(h = 0, v = 0, lty = 2, col = 'grey')
legend('topright', levels(factor(microc.label[, 2])), fill = colors, bty = 'n')












#SPLITTO VARIABILI IN BASE A SCORE POSITIVO/NEGATIVO NEL I PRINCIPAL COMPONENT
#FLOW, TOT-DENSITY, CBV_ABS
microc.sd <- scale(microc)
microc.sd <- data.frame(microc.sd)
microc.sd<-microc.sd %>%
  select(Flow,Total.density,CBV_abs)
head(microc.sd)

# Boxplot
par(mfrow = c(1, 1))
boxplot(microc.sd, las = 2, col = 'gold')

#aggiungo pezzo prova
library(rgl)
options(rgl.printRglwidget = TRUE)

# theoretical mean and covariance matrix of the model

nobs <- 92

X <- microc.sd
# sample mean and covariance matrix
M <- colMeans(X)
M
S <- cov(X)

points3d(X, asp=1, size=4)  # plot the points
axes3d()                    # add the axes
plot3d(ellipse3d(S, centre=M, level= 9/10), alpha=0.15, add=TRUE) # add the ellipsoid

# Principal components
PC <- princomp(X)
summary(PC)

# "0" principal component: the best approximation of dimension 0 (a point)
open3d()
points3d(X, asp=1, size=4)
axes3d()

points3d(t(M), col='red', size=6)

for(i in 1:100)
  lines3d(rbind(X[i,], M))

## Space spanned by the first PC --------------------------------------------------------------
# I principal component: the best approximation of dimension 1 (a line)
open3d()
points3d(X, asp=1, size=4)
axes3d()

PC1 <- NULL
for(i in 1:nobs) {
  PC1 <- rbind(PC1, PC$loadings[,1]*PC$scores[i,1] + M)
}
points3d(PC1, col='red', size=6)

for(i in 1:nobs) {
  lines3d(rbind(X[i,], PC1[i,]), col='blue')
}

lines3d(rbind(M + 2*PC$sdev[1] * PC$loadings[,1], M - 2*PC$sdev[1] * PC$loadings[,1]),
        col='forestgreen',lwd=2)

## Space spanned by the first two PCs ----------------------------------------------------------
# I and II principal components: the best approximation of dimension 2 (a plane)
open3d()
points3d(X, asp=1, size=4)
axes3d()

PC12 <- NULL
for(i in 1:nobs) {
  PC12 <- rbind(PC12, PC$loadings[,1]*PC$scores[i,1] + PC$loadings[,2]*PC$scores[i,2] + M)
}
points3d(PC12, col='red', size=6)

for(i in 1:nobs) {
  lines3d(rbind(X[i,], PC12[i,]),col='blue')
}

lines3d(rbind(M + 2*PC$sdev[1] * PC$loadings[,1], M - 2*PC$sdev[1] * PC$loadings[,1]),
        col='forestgreen',lwd=2) 
lines3d(rbind(M + 2*PC$sdev[2] * PC$loadings[,2], M - 2*PC$sdev[2] * PC$loadings[,2]),
        col='forestgreen',lwd=2)




pc.microc <- princomp(microc.sd, scores = T)
pc.microc
summary(pc.microc)



layout(matrix(c(2, 3, 1, 3), 2, byrow = TRUE))

# Variance explained by the principal components
plot(pc.microc, las = 2, main = 'Principal Components', ylim = c(0, 7))
abline(h = 1, col = 'blue')

# Variances of original variables
barplot(sapply(microc.sd, sd)^2, las = 2, main = 'Original Variables', ylim = c(0, 7),
        ylab = 'Variances')
abline(h = 1, col = 'blue')

# Plot contribution to the total variance by number of components
plot(cumsum(pc.microc$sde^2) / sum(pc.microc$sde^2), type = 'b', axes = FALSE, 
     xlab = 'Number of components', ylab = 'Contribution to the total variance', ylim = c(0, 1))
abline(h = 1, col = 'blue')
abline(h = 0.8, lty = 2, col = 'blue')
box()
axis(2, at = 0:10/10, labels = 0:10/10)
axis(1, at = 1:ncol(microc.sd), labels = 1:ncol(microc.sd), las = 2)

####22 MAGGIO 2024

load.tour <- pc.microc$loadings
load.tour

# Graphical representation
par(mar = c(2,2,2,1), mfrow=c(3,1))
for(i in 1:3){barplot(load.tour[,i], ylim = c(-1, 1), main=paste('Loadings PC ',i,sep=''))
  abline(h = 0, col = 'blue')}
# Interpretation of the loadings:
# In this case, the first PC is a (almost equally) weighted avarage of FLOW, TOTAL DENSITY and CBV-ABS and
#                            
# The second PC contrasts FLOW and CBV_ABS


## Scores -------------------------------------------------------------------------------------
scores.microc <- pc.microc$scores
scores.microc

# Scatter plot of the scores
par(mfrow = c(1,1))
plot(scores.microc[, 1:2])
abline(h=0, v=0, lty=2, col='grey')

# Biplot
par(mfrow = c(1, 1))
biplot(pc.microc)

# Let's use the CATEGORICAL variables to further interpret the results
head(microc.label)

# Color according to Month
# We order the labels according to time order

microc.label<- microctot %>%
  select(,1:2)
microc.label<-data.frame(microc.label)

head(microc.label)


meas<- c(" #01 Measurement", " #02 Measurement", " #03 Measurement", " #04 Measurement", " #05 Measurement", " #06 Measurement", " #07 Measurement")


microc.label[, 2] <- factor(microc.label[ ,2])
microc.label[, 2]
meas<-levels(microc.label[, 2])
# Define a cyclic palette
colors <- c("#2D1857", "#6C47C7", "#7A8CDD", "#68B5C5",
            "#108963", "#025A26", "#013814")
colors <- c("grey", "yellow", "orange", "red",
            "brown", "black", "black")

n<-dim(scores.microc)[1]

col.lab1 <- rep(NA, n)



for(i in 1:n)
  col.lab1[i] <- colors[which(microc.label[i, 2] == levels(microc.label[, 2]))]

col.lab1
plot(scores.microc[, 1:2], col = col.lab1, pch = 19, xlim = c(-8, 25), ylim = c(-3, 3.2), xlab='I principal component', ylab='II principal component')
abline(h = -3, v = -8, col = 1)
points(scores.microc[, 1], rep(-3, n), col = col.lab1, pch = 19)
points(rep(-8, n), scores.microc[, 2], col = col.lab1, pch = 19)
abline(h = 0, v = 0, lty = 2, col = 'grey')
legend('topright', levels(factor(microc.label[, 2])), fill = colors, bty = 'n')






#PCA with CBV_REL and CBV_RC
microc.sd <- scale(microc)
microc.sd <- data.frame(microc.sd)
microc.sd<-microc.sd %>%
  select(CBV_rel,CBV_RC)
head(microc.sd)

# Boxplot
par(mfrow = c(1, 1))
boxplot(microc.sd, las = 2, col = 'gold')

pc.microc <- princomp(microc.sd, scores = T)
pc.microc
summary(pc.microc)

layout(matrix(c(2, 3, 1, 3), 2, byrow = TRUE))

# Variance explained by the principal components
plot(pc.microc, las = 2, main = 'Principal Components', ylim = c(0, 7))
abline(h = 1, col = 'blue')

# Variances of original variables
barplot(sapply(microc.sd, sd)^2, las = 2, main = 'Original Variables', ylim = c(0, 7),
        ylab = 'Variances')
abline(h = 1, col = 'blue')

# Plot contribution to the total variance by number of components
plot(cumsum(pc.microc$sde^2) / sum(pc.microc$sde^2), type = 'b', axes = FALSE, 
     xlab = 'Number of components', ylab = 'Contribution to the total variance', ylim = c(0, 1))
abline(h = 1, col = 'blue')
abline(h = 0.8, lty = 2, col = 'blue')
box()
axis(2, at = 0:10/10, labels = 0:10/10)
axis(1, at = 1:ncol(microc.sd), labels = 1:ncol(microc.sd), las = 2)

####22 MAGGIO 2024

load.tour <- pc.microc$loadings
load.tour

# Graphical representation
par(mar = c(2,2,2,1), mfrow=c(3,1))
for(i in 1:3){barplot(load.tour[,i], ylim = c(-1, 1), main=paste('Loadings PC ',i,sep=''))
  abline(h = 0, col = 'blue')}
# Interpretation of the loadings:
# In this case, the first PC is a (almost equally) weighted avarage of FLOW, TOTAL DENSITY and CBV-ABS and
#                            
# The second PC contrasts FLOW and CBV_ABS


## Scores -------------------------------------------------------------------------------------
scores.microc <- pc.microc$scores
scores.microc

# Scatter plot of the scores
par(mfrow = c(1,1))
plot(scores.microc[, 1:2])
abline(h=0, v=0, lty=2, col='grey')

# Biplot
par(mfrow = c(1, 1))
biplot(pc.microc)

# Let's use the CATEGORICAL variables to further interpret the results
head(microc.label)

# Color according to Month
# We order the labels according to time order

microc.label<- microctot %>%
  select(,1:2)
microc.label<-data.frame(microc.label)

head(microc.label)


meas<- c(" #01 Measurement", " #02 Measurement", " #03 Measurement", " #04 Measurement", " #05 Measurement", " #06 Measurement", " #07 Measurement")


microc.label[, 2] <- factor(microc.label[ ,2])
microc.label[, 2]
meas<-levels(microc.label[, 2])
# Define a cyclic palette
colors <- c("#2D1857", "#6C47C7", "#7A8CDD", "#68B5C5",
            "#108963", "#025A26", "#013814")
colors <- c("grey", "yellow", "orange", "red",
            "brown", "black", "black")

n<-dim(scores.microc)[1]

col.lab1 <- rep(NA, n)



for(i in 1:n)
  col.lab1[i] <- colors[which(microc.label[i, 2] == levels(microc.label[, 2]))]

col.lab1
plot(scores.microc[, 1:2], col = col.lab1, pch = 19, xlim = c(-8, 25), ylim = c(-3, 3.2), xlab='I principal component', ylab='II principal component')
abline(h = -3, v = -8, col = 1)
points(scores.microc[, 1], rep(-3, n), col = col.lab1, pch = 19)
points(rep(-8, n), scores.microc[, 2], col = col.lab1, pch = 19)
abline(h = 0, v = 0, lty = 2, col = 'grey')
legend('topright', levels(factor(microc.label[, 2])), fill = colors, bty = 'n')




###foglio1 : data_micro1

#riempimento cbv abs #la 'capillary density' è Dx -> quale x uso? (x va da 4 a 25)
#riempimento cbv rel serve vrbc

### -> i pazienti che hanno NA per cbv abs ( o rel) , hanno NA anche per tutte le altre variabili -> non serve calcolarli( vanno tolti quei pazienti)


#riempimento cbv_rc : serve VRBC 



#riempimento cbv_dyn 
data_micro1$`CBV-dyn`[is.na(data_micro1$`CBV-dyn`)] <- data_micro1$CBV_abs[is.na(data_micro1$`CBV-dyn`)]*data_micro1$CBV_rel[is.na(data_micro1$`CBV-dyn`)]*(1+data_micro1$CBV_RC[is.na(data_micro1$`CBV-dyn`)])


#riempimento pbr4-25 : avg of pbr from 4 to 25  #equivalente a pbr stat 
data_micro1$`PBR4-25`[is.na(data_micro1$`PBR4-25`)] <-(data_micro1$D4[is.na(data_micro1$`PBR4-25`)] + data_micro1$D5[is.na(data_micro1$`PBR4-25`)]+ data_micro1$D6[is.na(data_micro1$`PBR4-25`)]+data_micro1$D7[is.na(data_micro1$`PBR4-25`)]+data_micro1$D8[is.na(data_micro1$`PBR4-25`)]+data_micro1$D9[is.na(data_micro1$`PBR4-25`)]+data_micro1$D10[is.na(data_micro1$`PBR4-25`)]+data_micro1$D11[is.na(data_micro1$`PBR4-25`)]+data_micro1$D12[is.na(data_micro1$`PBR4-25`)]+data_micro1$D13[is.na(data_micro1$`PBR4-25`)]+data_micro1$D14[is.na(data_micro1$`PBR4-25`)]+data_micro1$D15[is.na(data_micro1$`PBR4-25`)]+data_micro1$D16[is.na(data_micro1$`PBR4-25`)]+ data_micro1$D17[is.na(data_micro1$`PBR4-25`)]+data_micro1$D18[is.na(data_micro1$`PBR4-25`)]+data_micro1$D19[is.na(data_micro1$`PBR4-25`)]+data_micro1$D20[is.na(data_micro1$`PBR4-25`)]+data_micro1$D21[is.na(data_micro1$`PBR4-25`)] +data_micro1$D22[is.na(data_micro1$`PBR4-25`)]+data_micro1$D23[is.na(data_micro1$`PBR4-25`)]+data_micro1$D24[is.na(data_micro1$`PBR4-25`)]+data_micro1$D25[is.na(data_micro1$`PBR4-25`)])/22                   

#riempimento pbr4-25(flow corrected): serve VRBC #equivalente a pbr dyn 

#riempimento mvhs_sta : cvbstat/ pbrstat = ( cvsass * cvb rel) / pbr stat 
data_micro1$MVHS_STA[is.na(data_micro1$MVHS_STA)] <- (data_micro1$CBV_abs[is.na(data_micro1$MVHS_STA)]*data_micro1$CBV_rel[is.na(data_micro1$MVHS_STA)])/ data_micro1$`PBR4-25`[is.na(data_micro1$MVHS_STA)]

#riempimento mvhs_dyn: cbv dyn / pbr dyn  
data_micro1$MVHS_dyn[is.na(data_micro1$MVHS_dyn)] <- data_micro1$`CBV-dyn`[is.na(data_micro1$MVHS_dyn)]/data_micro1$`PBR4-25 (flow corrected)`[is.na(data_micro1$MVHS_dyn)]


#visualizzo NA 

sum(is.na(data_micro1))
sum(is.na(data_micro1$CBV_abs)) 
sum(is.na(data_micro1$CBV_rel)) #stessi in cbv abs e cbv rel (e le altre variabili) -> va tolto il paziente
sum(is.na(data_micro1$`CBV-dyn`)) #31 na su 73, gli stessi di cbv rc 
sum(is.na(data_micro1$CBV_RC)) 
sum(is.na(data_micro1$`PBR4-25`))
sum(is.na(data_micro1$`PBR4-25 (flow corrected)`)) 
sum(is.na(data_micro1$MVHS_STA)) 
sum(is.na(data_micro1$MVHS_dyn))

#tolgo i pazienti che hanno na in cbv abs ( quindi anche in tutte le altre variabili)

data_micro1 <- data_micro1[complete.cases(data_micro1$CBV_abs), ]
data_micro2 <- data_micro2[complete.cases(data_micro2$CBV_abs), ]
data_micro3 <- data_micro3[complete.cases(data_micro3$CBV_abs), ]
data_micro4 <- data_micro4[complete.cases(data_micro4$CBV_abs), ]
data_micro5 <- data_micro5[complete.cases(data_micro5$CBV_abs), ] #praticamente vuoti dal 5 al 7
data_micro6 <- data_micro6[complete.cases(data_micro6$CBV_abs), ]
data_micro7 <- data_micro7[complete.cases(data_micro7$CBV_abs), ]



