#Load the existing project data
library(cluster)
source("code/0_load_data.R")

#Select only right-side photographs
right_features <- subset(features, orientation == "right")

#Check how many photographs we have
nrow(right_features)
#selected 80 right-side photographs from the original dataset.

#Check how many different turtles we have
length(unique(right_features$identity))
#the 80 photographs represent 40 different turtles.

#Check how many photographs each turtle has
table(right_features$identity)
#output shows there's two photographs per turtle, taken in different years

#Select the 1,536 feature columns
feature_cols <- grep(
  "^feature_[0-9]+$",
  names(right_features),
  value = TRUE
)

#Convert the features into a numerical matrix
X_right <- as.matrix(right_features[, feature_cols])

#Check the dimensions
dim(X_right)
#output shows that there are 80 rows representing 80 photographs and 1536 columns representing the numerical features extracted from each photograph.
#each photograph is represented by a vector containing 1536 numbers.

#Calculate the length of each feature vector
vector_lengths <- sqrt(rowSums(X_right^2))

#Normalise each feature vector
X_normalised <- X_right / vector_lengths

#Calculate cosine similarities
similarity_matrix <- X_normalised %*% t(X_normalised)

#Convert similarity into cosine distance
distance_matrix <- 1 - similarity_matrix

#Set diagonal values to zero
diag(distance_matrix) <- 0

#Remove tiny negative values caused by rounding
distance_matrix[distance_matrix < 0] <- 0

#Check the distance matrix
dim(distance_matrix)
#the distance matrix contains 80 rows and 80 columns.

#Convert the matrix into a distance object
cosine_dist <- as.dist(distance_matrix)

#Perform agglomerative hierarchical clustering
A <- agnes(
  x = cosine_dist,
  diss = TRUE,
  method = "average"
)

hc_average <- as.hclust(A)

#I chose average linkage because we are working with cosine distances and want to group photographs according to their overall similarity.
#Average linkage works by calculating the average distance between all pairs of observations in two different clusters. It then merges the clusters with the smallest average distance.

plot(
  A,
  which.plot = 2,
  main = "Hierarchical Clustering of Right-Side Turtle Images",
  xlab = "Photographs",
  ylab = "Cosine Distance",
  sub = "",
  cex = 0.6
)

#Each label at the bottom of the plot represents one of the right-side photographs.
#Each identity appears twice since there are two photographs for each turtle.
#The vertical axis shows the distance at which clusters are joined together.
#Some photographs are joined together at relatively low distances, suggesting strong similarity.
#Other photographs only join at higher distances, suggesting weaker similarity.
#There are several larger groups that merge at relatively high distances.
#This suggests that the feature vectors do contain some useful information for distinguishing turtles, but the separation is not perfect.
#One limitation of this first plot is that the identity labels overlap considerably, making it difficult to identify every individual grouping visually,
#The plot below at the end of the doc is the improved plot:

#Cut the dendrogram into 40 clusters
clusters_40 <- cutree(hc_average, k = 40)

#Add the cluster assignments to the data
right_features$cluster <- clusters_40

#Display the cluster assignments
head(right_features[, c("identity", "date", "cluster")])
#For G16-25, both photographs were assigned to cluster 1, which is successful grouping.
#For t551, both photographs were assigned to cluster 2, so also successful.
#For G15-03, the photographs were assigned to cluster 3 and 4, which means it is unsuccessful since the two photographs of the same turtle were separated.

#Create a table comparing actual identities with clusters
comparison <- table(
  Actual_Identity = right_features$identity,
  Cluster = right_features$cluster
)

#Display the comparison
print(comparison)
#The clustering successfully grouped some photographs belonging to the same turtle, but it also separated photographs of some individuals into different clusters.

#Calculate cluster purity
cluster_purity <- sum(apply(comparison, 2, max)) /
  sum(comparison)

#Display the result
cat("Cluster purity:", cluster_purity, "\n")
#Cluster purity was 0.8 which means that 64 out of 80 photographs are counted as belonging to the majority identity in their assigned clusters. 
#This suggests that the clusters have a reasonably strong degree of identity consistency. 
#However, purity should not be considered on its own since purity can increase simply by creating more clusters, particularly if many clusters contain just one photograph.

library(mclust)

adjusted_rand_index <- adjustedRandIndex(
  right_features$identity,
  right_features$cluster
)

cat("Adjusted Rand Index:", adjusted_rand_index, "\n")
#The ARI compares the clustering results with the actual turtle identities.
#The ARI was approximately 0.5466 indicating a moderate level of agreement between the clustering and the actual turtle identities.
#This means clustering has identified some meaningful patterns, but there is still considerable room for improvement.
#Unlike purity, the ARI considers whether pairs of photographs that should be together are actually grouped together, and whether photographs from different turtles are kept apart. It also adjusts for agreement expected by chance.

#Try different numbers of clusters
for (k in c(20, 30, 40, 50, 60)) {
  
  clusters <- cutree(hc_average, k = k)
  
  purity_table <- table(
    Actual = right_features$identity,
    Cluster = clusters
  )
  
  purity <- sum(apply(purity_table, 2, max)) /
    length(clusters)
  
  ari <- adjustedRandIndex(
    right_features$identity,
    clusters
  )
  
  cat(
    "Clusters:", k,
    "| Purity:", round(purity, 3),
    "| ARI:", round(ari, 3),
    "\n"
  )
}
#For 20 clusters, purity was 48.8%, ARI was 0.295, suggesting there are too few clusters to represent all 40 turtle identities separately and many different turtles are being grouped together.
#For 30 clusters, purity was 66.2%, ARI was 0.431, suggesting that the clustering is improving but different turtle identities are still being grouped together.
#40 clusters is what we originally did, with purity being 80% and ARI being 0.547, which shows that the results are considerably better than with 20 or 30 clusters.
#For 50 clusters, purity was 88.7%, ARI was 0.590, suggesting that 50 clusters provides the best agreement with the known identities among these five cluster choices, since this gave the highest ARI of all the cluster numbers tested.
#For 60 clusters, purity was 95%, which is very high, but ARI is 0.535 which is lower compared with the 50 clusters. 
#This shows that purity alone can be misleading, as increasing the number of clusters can make the individual clusters more consistent but it does not necessarily improve the overall recovery of the true turtle identities.

#Show whether each turtle's two photographs
#were assigned to the same cluster
identity_check <- aggregate(
  cluster ~ identity,
  data = right_features,
  FUN = function(x) {
    length(unique(x))
  }
)

#Rename the column
names(identity_check)[2] <- "Number_of_Clusters"

#Display the results
print(identity_check)

#Count how many turtles were successfully grouped
sum(identity_check$Number_of_Clusters == 1)

#Count how many turtles were separated
sum(identity_check$Number_of_Clusters > 1)

plot(
  hc_average,
  labels = FALSE,
  main = "Hierarchical Clustering of Right-Side Turtle Images",
  xlab = "Photographs",
  ylab = "Cosine Distance",
  sub = "",
  hang = -1
)

abline(
  h = 0.5,
  col = "red",
  lty = 2
)
#There is a horizontal line at a cosine distance of 0.5, which is a reference line showing where we could cut the dendrogram to form clusters.
#Branches joining below 0.5 represent groups that merge at relatively small distances.
#Branches joining above 0.5 represent groups that only merge at larger distances.
#Cutting the tree at 0.5 means that groups which have not yet joined above that height remain separate clusters.
#So below the line, photographs or groups have already merged and above the line, the groups have not yet merged.

#Cut the dendrogram at cosine distance 0.5
clusters_05 <- cutree(hc_average, h = 0.5)

#Count the number of clusters
length(unique(clusters_05))

#Count photographs in each cluster
table(clusters_05)

#Compare the clusters with the actual identities
comparison_05 <- table(
  Actual_Identity = right_features$identity,
  Cluster = clusters_05
)

#Calculate purity
purity_05 <- sum(apply(comparison_05, 2, max)) /
  sum(comparison_05)

#Calculate Adjusted Rand Index
ari_05 <- adjustedRandIndex(
  right_features$identity,
  clusters_05
)

cat("Number of clusters:", length(unique(clusters_05)), "\n")
cat("Purity:", round(purity_05, 3), "\n")
cat("ARI:", round(ari_05, 3), "\n")

#Find clusters containing exactly two photographs
cluster_sizes <- table(clusters_05)

double_clusters <- as.numeric(
  names(cluster_sizes[cluster_sizes == 2])
)

#Display the two photographs in each paired cluster
for (cl in double_clusters) {
  
  cat("\nCluster:", cl, "\n")
  
  print(
    right_features[
      clusters_05 == cl,
      c("identity", "date")
    ]
  )
}

#Number of correctly grouped pairs
pair_correct <- sapply(double_clusters, function(cl) {
  identities <- right_features$identity[clusters_05 == cl]
  length(unique(identities)) == 1
})

correct_pairs <- sum(pair_correct)

#Number of incorrectly grouped pairs
incorrect_pairs <- sum(!pair_correct)

#Total number of genuine same-turtle pairs
total_same_turtle_pairs <- length(unique(right_features$identity))

#Calculate pair precision
pair_precision <- correct_pairs /
  (correct_pairs + incorrect_pairs)

#Calculate pair recall
pair_recall <- correct_pairs /
  total_same_turtle_pairs

cat("Correctly grouped pairs:", correct_pairs, "\n")

cat("Incorrectly grouped pairs:", incorrect_pairs, "\n")

cat("Pair precision:", round(pair_precision, 3), "\n")

cat("Pair recall:", round(pair_recall, 3), "\n")
