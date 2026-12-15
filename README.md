# urban-fire-causes
Study patterns in urban fire causes to inform policy intervention and emergency service response

## Research Questions
1. Can clusters of counties be created based on similar breakdowns in causes of fires?
2. Do associations exist between causes of fires that explain the underlying structure in our data?
3. Can cause of fire data be reduced to easily ‘map’ different types of counties?

## Libraries used
* flexclust
* factoextra
* tidyverse
* cluster
* plotly
* reshape2 

## Data
[CAUSES OF FIRES ATTENDED BY FIRE BRIGADES IN 2016](https://data.gov.ie/dataset/causes-of-fires-attended-by-fire-brigades-in-2016)

## Data Processing
### Clean missing values
- Remove full `NA` rows
- Change Roscommon `NA` value to `0` (using mode to infer value)

### Remove unused fields and rows
- Remove row of `Total`
- Remove fields of `Total` and `County`

### Create a scaled version of the data
- Create and use a standardized version of the dataset to reduce influence from the large spread of variances between causes and counties

## Clustering
### Hierarchical Clustering
- Complete Linkage on Manhattan distance measurements (Adjusted Rand Index shows strong agreement between Manhattan and Euclidian ditance)
- h-bar + s<sub>h</sub> and horizontal line method to determine stable number of clusters (k): k = 2, k = 5
- k = 5 is more informative than k = 2. The latter clusters by high/low count of fires

### K-means Clustering
- Scree plot signals k = 2 has highest average silhouette width
- Poor overall fit at all tested cluster counts (k) up to k = 10
- K-means clustering not advised for this dataset

## Dimension Reduction
### Principal Component Analysis
- Scree plot and percentage of variation are used to select the number of principal components for the analysis
- 5 PCs adequately explain the underlying structure of the data (77% of the variation of the data)

### Multidimensional Scaling
- Apply Kruskal non-metric multidimensional scaling
- Scree plot used to select the number of dimensions (k): lowest stress score while allowing reasonable visualization: k = 3
- Procrustes analysis was performed to measure the difference between Kruskal, Sammon, and Classical scaling methods
