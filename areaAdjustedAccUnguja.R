##Adapted from https://blogs.fu-berlin.de/reseda/area-adjusted-accuracies/

# area adjusted accuracy assessment 
# calculated as in Olofsson et al. 2014

library(raster)
library(xtable)
library(sf)

# import classification image and train and validation shapefiles
setwd("~/BSU/HES/pemba/coralRag")

## img 35
#img.class <- raster("pembaCoralRag21.tif")
img.class <- raster("ungujaCoralRag21.tif")
#valid <- st_read('ClassifiedStratPoints/pembaValstrat.shp')
valid <- read.csv("data/validationUnguja.csv")
plot(img.class)

#valid$map <- extract(img.class, valid)

class.names = c('Bare', 'CR Ag', 'CR Forest', 'CR Thicket', 'Plantation Ag',
                'Mangrove', 'Urban', 'Water') 
# create regular accuracy matrix (map (rows), reference (cols))
confmat <- table(as.factor(valid$classifica),as.factor(valid$Adjusted))
colnames(confmat) <- class.names
rownames(confmat) <- class.names

## Map area - UNGUJA
img.class.unguja = raster("ungujaCoralRag21.tif")
imgVal <- as.factor(getValues(img.class.unguja))

nclass <- length(unique(valid$classifica))
classes <- c(1:8)

maparea <- sapply(classes, function(x) sum(imgVal == x))*100/10000 ## convert to ha
#maparea <- maparea * res(img.class)[1] ^ 2 / 1000000 ## convert to km2

# set confidence interval
conf <- 1.96

# total  map area
A <- sum(maparea)
# proportion of area mapped as class i
W_i <- maparea / A
# number of map points per class
n_i <- rowSums(confmat) 

# population error matrix (Eq.4)
p <- W_i * confmat / n_i
p[is.na(p)] <- 0
p[is.infinite(p)] <- 0

# area estimation
p_area <- colSums(p) * A

# area estimation confidence interval (Eq.10)
p_area_CI <- conf * A * sqrt(colSums((W_i * p - p ^ 2) / (n_i - 1))) 

# overall accuracy (Eq.1)
OA <- sum(diag(p))
# producers accuracy (Eq.2)
PA <- diag(p) / colSums(p)

## swap NaNs for zeroes
PA[is.na(PA)] <- 0

# users accuracy (Eq.3)
UA <- diag(p) / rowSums(p)

## swap NaNs for zeroes
UA[is.na(UA)] <- 0

# overall accuracy confidence interval (Eq.5)
OA_CI <- conf * sqrt(sum(W_i ^ 2 * UA * (1 - UA) / (n_i - 1)))
# user accuracy confidence interval (Eq.6)
UA_CI <- conf * sqrt(UA * (1 - UA) / (n_i - 1)) 
# producer accuracy confidence interval (Eq.7)
N_j <- sapply(1:nclass, function(x) sum(maparea / n_i * confmat[ , x]) )
tmp <- sapply(1:nclass, function(x) sum(maparea[-x] ^ 2 * confmat[-x, x] / n_i[-x] * ( 1 - confmat[-x, x] / n_i[-x]) / (n_i[-x] - 1)) )

PA_CI <- conf * sqrt(1 / N_j ^ 2 * (maparea ^ 2 * ( 1 - PA ) ^ 2 * UA * (1 - UA) / (n_i - 1) + PA ^ 2 * tmp))
## swap NaNs for zeroes
PA_CI[is.na(PA_CI)] <- 0

# gather results
result <- matrix(c(p_area, p_area_CI, PA * 100, PA_CI * 100, UA * 100, UA_CI * 100, c(OA * 100, rep(NA, nclass-1)), c(OA_CI * 100, rep(NA, nclass-1))), nrow = nclass)
result <- round(result, digits = 2) 
#rownames(result) <- levels(as.factor(train$classes))
rownames(result) <- c('Bare', 'CR Ag', 'CR Forest', 'CR Thicket', 'Plantation Ag',
                      'Mangrove', 'Urban', 'Water') 
#colnames(result) <- c("m²", "m²±", "PA", "PA±", "UA", "UA±", "OA", "OA±")
colnames(result) <- c("ha", "ha±", "PA", "PA±", "UA", "UA±", "OA", "OA±")
class(result) <- "table"
result

xresult = xtable(result)

print(xresult, file = './output/accUnguja.html')
print(xresult, file = './output/accUnguja.txt')
write.table(result, "./output/accUnguja.csv", col.names = TRUE, row.names = TRUE, sep = ",",)

## conf mat
xconfmat = xtable(confmat)

print(xconfmat, file = './output/confmatUnguja.html')
print(xconfmat, file = './output/confmatUnguja.txt')
write.table(confmat, "./output/confmatUnguja.csv", col.names = TRUE,row.names = TRUE, sep = ",")
