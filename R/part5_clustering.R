source("R/00_setup.R")
source("R/part1_cleaning_eda_full_model.R")
#add code below
#part 5
# making new dataset with dummy variables and standardised variables
train_final <- data.frame(Pclass1=ifelse(new_clean$Pclass == 1, 1, 0),
                          Pclass2=ifelse(new_clean$Pclass == 2, 1, 0),
                          Pclass3=ifelse(new_clean$Pclass == 3, 1, 0),
                          Sex=ifelse(new_clean$Sex == "female", 1, 0),
                          Age=scale(new_clean$Age),
                          SibSp=scale(new_clean$SibSp),
                          Parch=scale(new_clean$Parch),
                          Fare=scale(new_clean$Fare))

head(train_final)

# Euclidean distance matrix
dist_matrix <- dist(train_final, method = "euclidean") 

# Agglomerative clustering using Average linkage
train_clust <- agnes(dist_matrix, method = "average")

# Dendogram
plot(train_clust, main = "Agglomerative Clustering with Average Linkage", xlab = "Passengers", ylab = "Distance")

# Into 4 clusters
clusters4 <- cutree(train_clust, k=4)
train_final$Cluster4 <- clusters4
train_final$Survived <- new_clean$Survived 
table(train_final$Cluster4, train_final$Survived)
survival_prop4 <- prop.table(table(train_final$Cluster4, train_final$Survived), margin=1)*100
survival_prop4

# Into 5 clusters
clusters5<- cutree(train_clust, k=5)
train_final$Cluster5 <- clusters5
table(train_final$Cluster5, train_final$Survived)
survival_prop5 <- prop.table(table(train_final$Cluster5, train_final$Survived), margin=1)*100
survival_prop5

# Compare mean values across all 4 clusters
aggregate(
  cbind(
    Female = train_final$Sex,
    Pclass1 = train_final$Pclass1,
    Pclass2 = train_final$Pclass2,
    Pclass3 = train_final$Pclass3,
    Age = train_final$Age,
    SibSp = train_final$SibSp,
    Parch = train_final$Parch,
    Fare = train_final$Fare,
    Survived = train_final$Survived
  ) ~ Cluster4,
  data = train_final,
  FUN = mean
)
