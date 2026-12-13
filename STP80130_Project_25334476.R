library("flexclust")
require(cluster)

par(mfrow = c(1,1)) # plot DEFAULT
par(mfrow = c(2,2)) # plot 2x2
par(mfrow = c(1,2)) # plot two columns
par(mfrow = c(1,3)) # plot three columns

theme.ts <- theme(
  axis.title.x=element_text(angle = 0, color='black', face='bold', size = 10),
  axis.title.y=element_text(color='black', face='bold', size = 10),
  axis.text.x = element_text(color = 'black', size = 10),
  axis.text.y = element_text(color = 'black'),
  title = element_text(angle = 0, color='black', face='bold', size = 10)
)

set.seed(415)

# -------------------------------------------------------------------------------------
# Data Exploration & Manipulation -----------------------------------------------------
# -------------------------------------------------------------------------------------

fires.og <- read.csv("fires.csv", header = T)
View(fires.og)

# Cleaning missing values
fires1 <- fires.og[-c(7,27:33),] # remove full NA rows and total row
fires1$Smoking.Materials[is.na(fires1$Smoking.Materials)] <- 0 # Change Roscommon NA to zero
View(fires1)
summary(fires1)

which.max(fires1[,15]) #5
which.min(fires1[,15]) #12

fires1[5,]
fires1[12,]

dim(fires1)
str(fires1)
hist(as.data.frame(scale(fires1[,-1]))$Total, breaks = 5)
plot(fires1$County, as.data.frame(scale(fires1[,-1]))$Total)
plot(as.factor(fires1$County), as.data.frame(scale(fires1[,-1]))$Total)

# remove total
fires <- fires1[,-15] 
row.names(fires) <- 1:nrow(fires)
str(fires)
dim(fires)
# View(fires)

# Update the causes and county names
fires <- fires %>%
  dplyr::rename(Chimney = Chimneys.Flues.Soot.Hot.Ashes,
                Smoking = Smoking.Materials,
                Matches.Lighters = Matches..Cigarette.Lighters,
                RubbishBurning = Rubbish.Burning,
                Fuel.Kindle = Using.Fuels.to.Kindle.Fires,
                Cooking.Heating = Cooking.and.Heating,
                ElectricalEquip = Electrical.Equipment,
                OtherEquip = Other.Equipment,
                ElectricalWiring = Electrical.Wiring.Installations,
                Other = Other.Suspected.Causes,
                Unknown = Unknown.Causes)

county.names <- c("Carlow (1)","Cavan (2)","Clare (3)","Cork (4)" ,"Cork City (5)","Donegal (6)" ,"Galway (7)","Kerry (8)","Kildare (9)",
                 "Kilkenny (10)","Laois (11)","Leitrim (12)" ,"Limerick (13)","Longford (14)","Louth (15)" ,"Mayo (16)","Meath (17)",
                 "Monaghan (18)","Offaly (19)","Roscommon (20)","Sligo (21)","Tipperary (22)","Waterford (23)","Westmeath (24)","Wexford (25)")
fires.clean <- cbind(county.names, fires)
fires.clean <- fires.clean[,-2]

fires.clean <- fires.clean %>%
  dplyr::rename(County = county.names)
# View(fires.clean)

fires <- fires.clean

# create table with just the variables of interest
fire.causes <- fires[,-1] 
str(fire.causes)

#Check the variance of variables
cov.fire <- cov(fire.causes)
var.fire.causes <- diag(cov(fire.causes))
round(var.fire.causes, 2)

# for (i in 1:nrow(fire.causes)) {
#   fire.causes.prop[i,] <- (fire.causes[i,] / sum(fire.causes[i,]))*100
# }
# 
# View(fire.causes.prop)

# Create scaled version of the data
fire.causes.scale <- scale(fire.causes) 
fire.causes.scale <- as.data.frame(fire.causes.scale)

pairs(fire.causes.scale[c(1:5)])
pairs(fire.causes[c(1:4)], col = as.factor(fires$County), pch = 19)

# Correlation heatmap taken from : https://www.statology.org/correlation-heatmap-in-r/
# Calculate correlation between each pairwise combination of variables
cor.fire.causes <- round(cor(fire.causes), 2)

# Melt the data frame (needed to produce correlation graph)
melted.cormat <- melt(cor.fire.causes)
head(melted.cormat)

# Create correlation heatmap
ggplot(data = melted.cormat, aes(x = Var1, y = Var2, fill = value)) +
  geom_tile() +
  geom_text(aes(Var2, Var1, label = value), size = 3) +
  scale_fill_gradient2(low = "blue", high = "red",
                       limit = c(-1,1), name = "Correlation") +
  ggtitle("Correlation Heatmap") +
  theme(axis.title.x = element_blank(),
        axis.title.y = element_blank(),
        axis.text.y = element_text(color='black', face='bold', size = 8),
        axis.text.x = element_text(angle = 60, vjust = 1, hjust=1, color='black', face='bold', size = 8),
        panel.background = element_blank(),
        legend.position = "right")

str(fires)
str(fire.causes.scale)
dim(fire.causes.scale)

# Causes heatmap taken from : https://www.statology.org/correlation-heatmap-in-r/
# Melt the data frame (needed to produce correlation graph)
fires.scaled.sorted <- fires.scaled %>%
  arrange(desc(cluster))

melted.fires.scaled <- melt(fires.scaled.sorted[,-c(15,16)])
head(melted.fires.scaled)

# Reorder the county factor based on the current row order of the dataframe
melted.fires.scaled$county <- factor(melted.fires.scaled$county, 
                                     levels = unique(melted.fires.scaled$county))

# Define which counties you want to highlight
highlight_counties <- c("Donegal (6)",
                        "Kerry (8)",
                        "Tipperary (22)",
                        "Wexford (25)")

# Create a vector of colors: red for highlighted counties, black for others
label_colors <- ifelse(levels(factor(melted.fires.scaled$county)) %in% highlight_counties, "red", "black")
label_faces <- ifelse(levels(factor(melted.fires.scaled$county)) %in% highlight_counties, "bold.italic", "plain")

# Create causes heatmap
ggplot(data = melted.fires.scaled, aes(x = variable, y = county, fill = value)) +
  geom_tile() +
  geom_text(aes(x = variable, y = county, label = round(value, 1))) +
  scale_fill_gradient2(low = "blue", high = "red",
                       limit = c(-4,4), name = "Frequency") +
  ggtitle("Heatmap - Fire causes") +
  theme(axis.title.x = element_blank(),
        axis.title.y = element_blank(),
        axis.text.y = element_text(color = label_colors, face = label_faces),
        axis.text.x = element_text(angle = 60, vjust = 1, hjust=1, color='black', face='bold', size = 8),
        panel.background = element_blank(),
        legend.position = "right")

fires.long <- pivot_longer(fires, c(2:14), names_to = "cause", values_to = "count")
str(fires.long)
# ggplot(data = fires.long, aes(x = cause, y = count)) +
#   geom_boxplot() +
#   theme(axis.text.x = element_text(angle = 60, vjust = 1, hjust=1)) +
#   theme.ts

ggplot(data = fires.long, aes(x = reorder(cause, -count), y = count, fill = County)) +
  stat_summary(aes(y = count), fun = sum, geom = "bar") +
  ggtitle("Count of Causes of Fires") +
  xlab("Causes of Fires") +
  ylab("Count") +
  theme(axis.text.x = element_text(angle = 60, vjust = 1, hjust=1)) +
  theme.ts

fires.long.scale <- pivot_longer(fire.causes.scale, c(1:13), names_to = "cause", values_to = "count")

ggplot(data = fires.long.scale, aes(x = cause)) +
  stat_summary(aes(y = count), fun = sum, geom = "bar") +
  theme(axis.text.x = element_text(angle = 60, vjust = 1, hjust=1)) +
  theme.ts

ggplot(data = fires.long.scale, aes(x = cause, y = count)) +
  geom_boxplot() +
  theme(axis.text.x = element_text(angle = 60, vjust = 1, hjust=1)) +
  theme.ts

fires.scaled <- cbind(county = fires[,1], fire.causes.scale)
str(fires.scaled)

fires.scaled.long <- pivot_longer(fires.scaled, c(2:14), names_to = "cause", values_to = "count")
str(fires.scaled.long)

ggplot(data = fires.scaled.long, aes(x = county, y = count)) +
  geom_boxplot() +
  theme(axis.text.x = element_text(angle = 60, vjust = 1, hjust=1)) +
  theme.ts

ggplot(data = fires.scaled.long, aes(x = county, y = count, color = cause, group = cause)) +
  geom_point() +
  ylab("Standardized Count of Fires") +
  xlab("County") +
  ggtitle("Standardized Count of Fires by Cause per County") +
  theme.ts +
  theme(axis.text.x = element_text(angle = 60, vjust = 1, hjust=1, size = 8))

fires[c(15,4,7), 1]

# -------------------------------------------------------------------------------------
# Data Frames -------------------------------------------------------------------------
# -------------------------------------------------------------------------------------

fire.causes.scale # scaled version of fire causes data
fire.causes # unscaled version of fire causes data
fires # unscaled version of fire causes data with county names

# -------------------------------------------------------------------------------------
# Hierarchical clustering -------------------------------------------------------------
# -------------------------------------------------------------------------------------

## Manhattan dissimilarity matrix ##
fires.dist.man <- dist(fire.causes.scale, method = "manhattan")
fires.dist.man.mat <- as.matrix(fires.dist.man)

clust.man.avg <- hclust(fires.dist.man, method = "average")
plot(clust.man.avg)

clust.man.com <- hclust(fires.dist.man, method = "complete")
plot(clust.man.com, main = "Dendogram: Manhattan / Complete") # seems more stable <-- select COMPLETE clustering method

## Euclidean dissimilarity matrix ##
fires.dist.eu <- dist(fire.causes.scale, method = "euclidean")
fires.dist.eu.mat <- as.matrix(fires.dist.eu)

clust.eu.avg <- hclust(fires.dist.eu, method = "average")
plot(clust.eu.avg)

clust.eu.com <- hclust(fires.dist.eu, method = "complete")
plot(clust.eu.com, main = "Dendogram: Euclidean / Complete") # seems more stable <-- select COMPLETE clustering method

## height cut off exploration ##
h.eu.com <- mean(clust.eu.com$height) + 2*sd(clust.eu.com$height)
plot(clust.eu.com)
abline(h = h.eu.com, lty = c(2,2)) 

h.man.com.2 <- mean(clust.man.com$height) + 2*sd(clust.man.com$height)
h.man.com.1 <- mean(clust.man.com$height) + 1*sd(clust.man.com$height)
plot(clust.man.com, main = "Dendogram (Manhattan / Complete)")
abline(h = h.man.com.2, lty = 2, col = "blue") 
abline(h = h.man.com.1, lty = 2, col = "red") 
rect.hclust(clust.man.com, k = k, border = 'brown')

## clustering ##

# set k
k = 5

# plot clusters
plot(clust.eu.com, main = "Cluster Dendrogram (Euclidean & Complete Linkage)")
rect.hclust(clust.eu.com, k = k, border = 'red')

plot(clust.man.com, main = "Cluster Dendrogram (Manhattan & Complete Linkage)")
rect.hclust(clust.man.com, k = k, border = 'red')
fire.causes.scale[15,] #Louth county seems to be an outlier

#create clusters
fire.causes.label.man <- cutree(clust.man.com, k = k)
fire.causes.label.man2 <- cutree(clust.man.com, k = 2)
fire.causes.label.eu <- cutree(clust.eu.com, k = k)

#plot dataset, visualize by cluster
pairs(fire.causes, col = fire.causes.label.man)
pairs(fire.causes[,c(1:5)], col = fire.causes.label.eu)

## rand index ##
randIndex(fire.causes.label.man, fire.causes.label.eu, correct = FALSE) #0.94
randIndex(fire.causes.label.man, fire.causes.label.eu) #0.87

## table comparison ##
table(fire.causes.label.man, fire.causes.label.eu)
which(fire.causes.label.eu == 4)
which(fire.causes.label.man == 4)

fires[c(6,8,22,25),]

fire.causes.label.man #25 is in group 1
fire.causes.label.eu #25 is in group 4 (with 6, 9, and 23)

fire.causes.scale[c(6,8,22,25),]
sort(fire.causes.scale[,2])

tanglegram(clust.eu.com, clust.man.com, sort = T, 
           edge.lwd = 1.5, lwd = 2, main_left = "Euclidean / Complete", main_right = "Manhattan / Complete",
           common_subtrees_color_branches = F, k_branches = 5, highlight_distinct_edges = F)

#create table with clutering for easier visualization
fires.scaled$cluster <- as.matrix(fire.causes.label.man)[,1]
fires.scaled$cluster2 <- as.matrix(fire.causes.label.man2)[,1]

# write.csv(fires.scaled[,c(1,15,16)], "fires_clusters.csv")
fire.causes.label.man

fires.scaled.long.5 <- pivot_longer(fires.scaled, c(2:14), names_to = "cause", values_to = "count")
str(fires.scaled.long.5)

ggplot(data = fires.scaled.long.5, aes(x = cause, y = count, group = cause, color = cause)) +
  geom_boxplot() +
  ggtitle("Distribution of Fire Causes by Cluster (k = 5)") +
  xlab("Fire Causes") +
  ylab("Standardized Count") +
  theme.ts +
  theme(axis.text.x = element_blank()) +
  facet_grid(~cluster)

ggplot(data = fires.scaled.long.5, aes(x = cause, y = count, group = cause, color = cause)) +
  geom_boxplot() +
  ggtitle("Distribution of Fire Causes by Cluster (k = 2)") +
  xlab("Fire Causes") +
  ylab("Standardized Count") +
  theme.ts +
  theme(axis.text.x = element_blank()) +
  facet_grid(~cluster2)
  
# -------------------------------------------------------------------------------------
# K-means clustering ------------------------------------------------------------------
# -------------------------------------------------------------------------------------

#deciding best number of clusters
WSS.fires <- rep(0,10)

for (i in 1:10) {
  WSS.fires[i] <- sum(kmeans(fire.causes.scale, centers = i, nstart = 10)$withinss)
}

ggplot(data = as.data.frame(WSS.fires), mapping = aes(x = 1:length(WSS.fires), y = WSS.fires)) +
  geom_line() +
  geom_point() +
  ggtitle("Scree Plot - Number of Clusters vs. WSS") +
  ylab("Within Sun of Squares (WSS)") +
  xlab("Number of Clusters (k)") +
  scale_x_continuous(n.breaks = 10) #2 or 7

fviz_nbclust(fire.causes.scale, FUNcluster = cluster::pam, method = "silhouette") #2 or 7

#creating a silhouette plot k = 2
cl2 <- kmeans(fire.causes.scale, centers = 2, nstart = 10)
silhouette_cl2 <- silhouette(cl2$cluster, fires.dist.man)
summary(silhouette_cl2)
plot(silhouette_cl2, main = "Silhouette Plot (Manhattan Dissimilarity / Clusters k = 2)") 
fviz_silhouette(silhouette_cl2, print.summary = FALSE) #0.34
table(cl2$cluster)
table(cl2$size)
table(cl2$withinss)
table(cl2$centers)

cl2[1]
# cluster 1: 
# cluster 2: 4, 5, 7, 8, 15, 17, 18
fires1[c(4, 5, 7, 8, 15, 17, 18),]

# cl2 <- kmeans(fire.causes.prop, centers = 2, nstart = 10)
# silhouette_cl2 <- silhouette(cl2$cluster, dist(fire.causes.prop))
# summary(silhouette_cl2)
# plot(silhouette_cl2, border = NA)
# fviz_silhouette(silhouette_cl2, print.summary = FALSE)
# table(cl2$cluster)
# table(cl2$size)
# table(cl2$withinss)
# table(cl2$centers)

#creating a silhouette plot k = 7
cl7 <- kmeans(fire.causes.scale, centers = 7, nstart = 10)
silhouette_cl7 <- silhouette(cl7$cluster, fires.dist.man)
summary(silhouette_cl7)
plot(silhouette_cl7, border = NA) 
fviz_silhouette(silhouette_cl7, print.summary = FALSE) # 0.19
table(cl7$cluster)
table(cl2$size)
table(cl7$centers)
table(cl7$withinss)
cl7[2]

#creating a silhouette plot k = 5
cl5 <- kmeans(fire.causes.scale, centers = 5, nstart = 10)
silhouette_cl5 <- silhouette(cl5$cluster, fires.dist.man)
summary(silhouette_cl5)
plot(silhouette_cl5, border = NA) #0.25
fviz_silhouette(silhouette_cl5, print.summary = FALSE) # 0.19
table(cl5$cluster)
table(cl5$size)
table(cl5$centers)
table(cl5$withinss)
class(cl5[2])
cl5[1]

#plot the centers ---------------

# clusters k = 2
cl2.df <- as.data.frame(cl2[2])
cl2.df <- cbind(cluster = c(1,2), cl2.df)
cl2.df <- pivot_longer(cl2.df, cols = c(2:14), names_to =  "cause", values_to = "means")

ggplot(data = cl2.df, mapping = aes(x = cause, y = means, group = cause, color = cause)) +
  geom_point() +
  facet_grid(~cluster) +
  theme(axis.text.x = element_blank())

# clusters k = 5
cl5.df <- as.data.frame(cl5[2])
cl5.df <- cbind(cluster = c(1,2,3,4,5), cl5.df)
cl5.df <- pivot_longer(cl5.df, cols = c(2:14), names_to =  "cause", values_to = "means")

ggplot(data = cl5.df, mapping = aes(x = cause, y = means, group = cause, color = cause)) +
  geom_point() +
  facet_grid(~cluster) +
  theme(axis.text.x = element_blank())

# clusters k = 7
cl7.df <- as.data.frame(cl7[2])
cl7.df <- cbind(cluster = c(1,2,3,4,5,6,7), cl7.df)
cl7.df <- pivot_longer(cl7.df, cols = c(2:14), names_to =  "cause", values_to = "means")

ggplot(data = cl7.df, mapping = aes(x = cause, y = means, group = cause, color = cause)) +
  geom_point() +
  facet_grid(~cluster) +
  theme(axis.text.x = element_blank())

#distance between cluster centroids
dist(cl2$centers, method="manhattan") #12.67

g1 <- fire.causes.scale[which(cl2$cluster==1),]
ng1 <- cl2$size[1]
total1 <- sum(as.matrix(dist(rbind(g1, cl2$centers[1,])))[ng1+1,])
ave1 <- total1/ng1
ave1 #4.10

g2 <- fire.causes.scale[which(cl2$cluster==2),]
ng2 <- cl2$size[2]
total2 <- sum(as.matrix(dist(rbind(g2, cl2$centers[1,])))[ng2+1,])
ave2 <- total2/ng2
ave2 #4.78

#comparing k-means and cluster
table(h = fire.causes.label.man, kmeans = cl5$cluster)

## rand index ##
randIndex(fire.causes.label.man, cl5$cluster, correct = FALSE) #0.72
randIndex(fire.causes.label.man, cl5$cluster) #0.42

randIndex(fire.causes.label.man.2, cl2$cluster, correct = FALSE) #0.78
randIndex(fire.causes.label.man.2, cl2$cluster) #0.49

# visualize the kmeans clustering
plot(fire.causes.scale[,c(11:13)], col = cl2$cluster)
points(cl2$centers, col = 1:3, pch = 10, cex = 5)

# -------------------------------------------------------------------------------------
# Principal Component Analysis --------------------------------------------------------
# -------------------------------------------------------------------------------------

#create the PCs and explore
fires.pca <- prcomp(fire.causes.scale)
fires_pca_scaled <- prcomp(fire.causes, scale = TRUE)
summary(fires.pca) # first five PCAs help understand the underlying structure (77% of the variation)
round(fires.pca$sdev, 2)

round(fires.pca$rotation, 2) # PC1 is the eigenvector of the covariance matrix associated with the largest eigenvalue
# Variance explained by the PC comes from:
#PC1: Even weight to all fire types, except for unknown causes - counties that have a broad spread of fire types
#PC2: Puts more weight on Chimney fires, Other equipment, and other suspected causes in contrast to other causes, especially unknown and electrical
#PC3: explained by rubbish burning and fire kindles, contrasts unknown
#PC4: puts a lot of weight on malicious and matches/cigarette fires in contrast to non-behavioral causes like cooking/equipment causes
#PC5: weights electrical and matches

df <- as.data.frame(round(fires.pca$rotation, 2))
write_csv(df, "PCA.csv")

# visualize the variance explained by each PC
fviz_screeplot(fires.pca) # large kink at PC5

# create predictions from the PCs
fires.pca.predictions <- predict(fires.pca)
head(fires.pca.predictions)

str(fires)

# visualize predictions from the PCs
pairs(fires.pca.predictions[,c(1:5)], col = as.factor(fires.scaled$cluster), pch = 19)
pairs(fires.pca.predictions[,c(1:5)], col = as.factor(fires[,1]), pch = 19)
pairs(fires.pca.predictions[,c(1:5)], pch = 19)
pairs(fire.causes.scale[,c(1:5)], col = as.factor(fires[,1]), pch = 19)

fviz_contrib(fires.pca, choice = "var", axes = 1, top = 15)
fviz_contrib(fires.pca, choice = "var", axes = 2, top = 10)
fviz_contrib(fires.pca, choice = "var", axes = 3, top = 10)
fviz_contrib(fires.pca, choice = "var", axes = 4, top = 10)
fviz_contrib(fires.pca, choice = "var", axes = 5, top = 10)
fviz_pca_biplot(fires.pca)

fviz_pca_ind(fires.pca,
             axes = c(1, 3),
             label = "none",
             habillage = as.factor(fires.scaled$cluster), # color by groups
             palette = c("aquamarine3", "darkorange", "deepskyblue3", "deeppink","chartreuse3"),
             addEllipses = TRUE, # Concentration ellipses,
             mean.point = FALSE,
             pointsize = 3
)

# -------------------------------------------------------------------------------------
# Dimension Reduction -----------------------------------------------------------------
# -------------------------------------------------------------------------------------

# Classical MDS
loc.fires.2 <- cmdscale(fires.dist.man, k = 2, eig = TRUE)
loc.fires.2 #0.5

loc.fires.3 <- cmdscale(fires.dist.man, k = 3, eig = TRUE)
loc.fires.3 #0.61 <---- select this one

loc_total <- cmdscale(fires.dist.man, k = (nrow(fire.causes.scale)-1), eig=TRUE)
sum(abs(loc_total$eig[1:2])) / sum(abs(loc_total$eig)) #0.50
sum(abs(loc_total$eig[1:3])) / sum(abs(loc_total$eig)) #0.61

## Answer: Choose k = 3 (still allows for visualization, explains 60% instead of 50% of the variation)

# Samson MDS
loc.fires.sam.2 <- sammon(fires.dist.man, k = 2) # stress: 0.1
loc.fires.sam.3 <- sammon(fires.dist.man, k = 3) # stress: 0.02 <---- select this one
loc.fires.sam.4 <- sammon(fires.dist.man, k = 4) # stress: 0.007

## Answer: Choose k = 3 (still allows for visualization, cross the stress threshold of 0.02)

# Iso MDS
loc.fires.iso.2 <- isoMDS(fires.dist.man, k = 2) # stress: 16.26
loc.fires.iso.3 <- isoMDS(fires.dist.man, k = 3) # stress: 10.11
loc.fires.iso.4 <- isoMDS(fires.dist.man, k = 4) # stress: 6.24

ISO.fires <- rep(0,10)

for (i in 1:10) {
  ISO.fires[i] <- isoMDS(fires.dist.man, k = i)$stress
}

ggplot(data = as.data.frame(ISO.fires), mapping = aes(x = 1:length(ISO.fires), y = ISO.fires)) +
  geom_line() +
  geom_point() +
  ggtitle("Scree Plot - Number of Dimensions vs. Stress") +
  ylab("Stress Score (%)") +
  xlab("Number of Dimensions (k)") +
  scale_x_continuous(n.breaks = 10)

## Answer: Choose k = 3

# Visualizations 3D
loc.x <- loc.fires.3$points[,1]
loc.y <- loc.fires.3$points[,2]
loc.z <- loc.fires.3$points[,3]
plot_ly(data = as.data.frame(loc.fires.3$points), x = loc.x, y = loc.y, z = loc.z, color = as.factor(fires.scaled$cluster))

sam.x <- loc.fires.sam.3$points[,1]
sam.y <- loc.fires.sam.3$points[,2]
sam.z <- loc.fires.sam.3$points[,3]
plot_ly(data = as.data.frame(loc.fires.sam.3$points), x = sam.x, y = sam.y, z = sam.z, color = as.factor(fires.scaled$cluster))

iso.x <- loc.fires.iso.3$points[,1]
iso.y <- loc.fires.iso.3$points[,2]
iso.z <- loc.fires.iso.3$points[,3]
plot_ly(type="scatter3d", mode = "markers",
        data = as.data.frame(loc.fires.iso.3$points), x = iso.x, y = iso.y, z = iso.z, color = as.factor(fires.scaled$cluster))

# Visualization 3D - Kruskal
plot_ly(
  type = "scatter3d", 
  mode = "markers",
  data = as.data.frame(loc.fires.iso.3$points), 
  x = ~iso.x, 
  y = ~iso.y, 
  z = ~iso.z, 
  color = as.factor(fires.scaled$cluster)
) %>%
  layout(
    scene = list(
      xaxis = list(
        backgroundcolor = "rgb(230, 230,230)", # Light grey fill
        showbackground = TRUE
      ),
      yaxis = list(
        backgroundcolor = "rgb(230, 230,230)", # Light grey fill
        showbackground = TRUE
      ),
      zaxis = list(
        backgroundcolor = "rgb(230, 230,230)", # Light grey fill
        showbackground = TRUE
      )
    )
  )

# Visualizations 2D
iso.x.2 <- loc.fires.iso.2$points[,1]
iso.y.2 <- loc.fires.iso.2$points[,2]
plot(iso.x.2, iso.y.2, col = as.factor(fires.scaled$cluster), pch = 16)

sam.x.2 <- loc.fires.sam.2$points[,1]
sam.y.2 <- loc.fires.sam.2$points[,2]
plot(sam.x.2, sam.y.2, col = as.factor(fires.scaled$cluster), pch = 16)

loc.x.2 <- loc.fires.2$points[,1]
loc.y.2 <- loc.fires.2$points[,2]
plot(loc.x.2, loc.y.2, col = as.factor(fires.scaled$cluster), pch = 16)

# Procrustes analysis
proc_class_sam <- procrustes(loc.fires.3$points, loc.fires.sam.3$points)
proc_class_iso <- procrustes(loc.fires.3$points, loc.fires.iso.3$points)
proc_iso_sam <- procrustes(loc.fires.iso.3$points, loc.fires.sam.3$points)

plot(proc_class_sam) #SS = 133
plot(proc_class_iso) #SS = 125
plot(proc_iso_sam) #70



