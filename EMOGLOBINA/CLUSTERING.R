
##CLUSTERING  


#DBSCAN 

options(rgl.printRglwidget = TRUE)
library(carData)
library(mvtnorm)
library(MVN)
library(rgl)
library(car)
library(dbscan)
library(cluster)
library(fields)

library(readxl)
data <- read_excel('PatioAlbi.xlsx')
data <- data[ ,1:20] #tolgo var chemio ( ha tutti na )
data$zona<- as.factor(data$zona)
data$SMOKER<- as.factor(data$SMOKER)
data$ALCOHOL<- as.factor(data$ALCOHOL)
data$menopausal<- as.factor(data$menopausal)
data$chirurgia<- as.factor(data$chirurgia)
data$ipertensione<- as.factor(data$ipertensione)
data$malattie_cardiache<- as.factor(data$malattie_cardiache)
data$boost<- as.factor(data$boost)
#head(dataset)
dataN <- na.omit(data)
dataN <- dataN[-which(dataN$`dose alla fraz mim` == 0), ]

n <- dim(dataN)[1]
data.numvar <-  cbind(dataN[ ,2:5],dataN[ ,7:10], dataN[ ,17:19]) #dbscan just for numerical variables 
data.numvar2 <- cbind(data.numvar[ ,1:5], data.numvar[ ,8]) 
data.numvar3 <- cbind(data.numvar2[ ,c(2,6)] )
#dbscan
p3 <- dim(data.numvar3)[2]
#number of observations 
# Choice of hyperparameters for DBSCAN
# Rule of thumb, minPts should be at least p + 1
minPts3 <- p3 +1  #min number of points in the neighborhood 
# How to choose eps from minPts? #epsilon: radius of neighborhood 
# Plot of the distances to the minPts-1 nearest neighbor
kNNdistplot(data.numvar3, minPts = minPts3) #x axis=points, y axis= epsilon
#thershold: choose epsilon corresponding to the elbow of the graph
abline(h = 1.9, col = "red", lty = 2)
#points above the line are noise #30 is ok

# Run the dbscan
dbs3 <- dbscan(data.numvar3, eps =1.9, minPts = p3+1)
dbs3
#label 0: noise points 

# Plot of the resulting clustering
plot(data.numvar3, col = dbs3$cluster + 1L, pch=19)


data.numvar4 <- cbind(data.numvar2[ ,c(2,5,6)] )
#dbscan
p4 <- dim(data.numvar4)[2]
#number of observations 
# Choice of hyperparameters for DBSCAN
# Rule of thumb, minPts should be at least p + 1
minPts4 <- p4 +1  #min number of points in the neighborhood 
# How to choose eps from minPts? #epsilon: radius of neighborhood 
# Plot of the distances to the minPts-1 nearest neighbor
kNNdistplot(data.numvar4, minPts = minPts4) #x axis=points, y axis= epsilon
#thershold: choose epsilon corresponding to the elbow of the graph
abline(h = 4.2, col = "red", lty = 2)
#points above the line are noise #30 is ok

# Run the dbscan
dbs4 <- dbscan(data.numvar4, eps =4.2, minPts = p4+1)
dbs4
#label 0: noise points 

# Plot of the resulting clustering
plot(data.numvar4, col = dbs4$cluster + 1L, pch=19)



