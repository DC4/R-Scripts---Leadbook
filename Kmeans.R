require(sqldf)
require(ff)
require(reshape2)
install.packages("gtools")
library("reshape2")
library(calibrate)

# Reading datamart:
Data <- data.frame(read.csv(file="C:/Users/Dell/Desktop/Algo_files_ii_norm/Support_files/Integrated_cf_testData.csv", header=TRUE))
# Data frame of Accouunt id, recency, unit:
Data$shipping_date <- as.Date(Data$shipping_date, format = "%m/%d/%Y")
ARU <- (sqldf("select AccID AccountID, max(shipping_date) Recency, sum(Unit) Unit from Data group by AccountID"))
# Date_difference:
ARU[,2] <- as.numeric(difftime(strptime(Sys.Date(), format = "%Y-%m-%d"),
           strptime(ARU$Recency+as.Date("1970-01-01"), format = "%Y-%m-%d"), units="days"))
# Cluster - 1:
Recency_range <- range(ARU$Recency)
Unit_range <- range(ARU$Unit)
set.seed(14141)
c1_x1 <- as.integer(runif(1, Recency_range[1], Recency_range[2]))
c1_y1 <- as.integer(runif(1, Unit_range[1], Unit_range[2]))
c2_x1 <- as.integer(runif(1, Recency_range[1], Recency_range[2]))
c2_y1 <- as.integer(runif(1, Unit_range[1], Unit_range[2]))
c3_x1 <- as.integer(runif(1, Recency_range[1], Recency_range[2]))
c3_y1 <- as.integer(runif(1, Unit_range[1], Unit_range[2]))
c4_x1 <- as.integer(runif(1, Recency_range[1], Recency_range[2]))
c4_y1 <- as.integer(runif(1, Unit_range[1], Unit_range[2]))
Dist_c1 <- ARU$Unit
Dist_c2 <- ARU$Unit
Dist_c3 <- ARU$Unit
Dist_c4 <- ARU$Unit

for(i in 1:nrow(ARU))
{
  x2 <- ARU$Recency[i]
  y2 <- ARU$Unit[i]
  Dist_c1[i] <- (sqrt(((x2 - c1_x1)^2)+((y2 - c1_y1)^2)))
  Dist_c2[i] <- (sqrt(((x2 - c2_x1)^2)+((y2 - c2_y1)^2)))
  Dist_c3[i] <- (sqrt(((x2 - c3_x1)^2)+((y2 - c3_y1)^2)))
  Dist_c4[i] <- (sqrt(((x2 - c4_x1)^2)+((y2 - c4_y1)^2)))
}

ARU$Dist_c1 <- Dist_c1
ARU$Dist_c2 <- Dist_c2
ARU$Dist_c3 <- Dist_c3
ARU$Dist_c4 <- Dist_c4

# Final cluster allocation:
ARU$Clusters_Initial <- ARU$Unit
for (i in 1:nrow(ARU))
{
  ARU$Clusters_Initial[i] <- which.min(ARU[i,4:7])
}

# Cluster - 1,2,3,4:
Clust_1 <- data.frame(sqldf("select AccountID, Recency, Unit, Clusters_Initial from ARU where Clusters_Initial = 1"))
Clust_1_Recency_mean <- mean(Clust_1[,2])
Clust_1_Unit_mean <- mean(Clust_1[,3])

Clust_2 <- data.frame(sqldf("select AccountID, Recency, Unit, Clusters_Initial from ARU where Clusters_Initial = 2"))
Clust_2_Recency_mean <- mean(Clust_2[,2])
Clust_2_Unit_mean <- mean(Clust_2[,3])

Clust_3 <- data.frame(sqldf("select AccountID, Recency, Unit, Clusters_Initial from ARU where Clusters_Initial = 3"))
Clust_3_Recency_mean <- mean(Clust_3[,2])
Clust_3_Unit_mean <- mean(Clust_3[,3])

Clust_4 <- data.frame(sqldf("select AccountID, Recency, Unit, Clusters_Initial from ARU where Clusters_Initial = 4"))
Clust_4_Recency_mean <- mean(Clust_4[,2])
Clust_4_Unit_mean <- mean(Clust_4[,3])

# Iteration of k - means:

iterations = 0

repeat
{
  for(i in 1:nrow(ARU))
  {
    x2 <- ARU$Recency[i]
    y2 <- ARU$Unit[i]
    Dist2_c1[i] <- (sqrt(((x2 - Clust_1_Recency_mean)^2)+((y2 - Clust_1_Unit_mean)^2)))
    Dist2_c2[i] <- (sqrt(((x2 - Clust_2_Recency_mean)^2)+((y2 - Clust_2_Unit_mean)^2)))
    Dist2_c3[i] <- (sqrt(((x2 - Clust_3_Recency_mean)^2)+((y2 - Clust_3_Unit_mean)^2)))
    Dist2_c4[i] <- (sqrt(((x2 - Clust_4_Recency_mean)^2)+((y2 - Clust_4_Unit_mean)^2)))
  }
  
  ARU$Dist2_c1 <- Dist2_c1
  ARU$Dist2_c2 <- Dist2_c2
  ARU$Dist2_c3 <- Dist2_c3
  ARU$Dist2_c4 <- Dist2_c4
  
  # Final cluster allocation:
  ARU$Clusters_Final <- ARU$Unit
  for (i in 1:nrow(ARU))
  {
    ARU$Clusters_Final[i] <- which.min(ARU[i,9:12])
  }

  Clust2_1 <- data.frame(sqldf("select AccountID, Recency, Unit, Clusters_Final from ARU where Clusters_Final = 1"))
  Clust2_1_Recency_mean <- mean(Clust2_1[,2])
  Clust2_1_Unit_mean <- mean(Clust2_1[,3])
  
  Clust2_2 <- data.frame(sqldf("select AccountID, Recency, Unit, Clusters_Final from ARU where Clusters_Final = 2"))
  Clust2_2_Recency_mean <- mean(Clust2_2[,2])
  Clust2_2_Unit_mean <- mean(Clust2_2[,3])
  
  Clust2_3 <- data.frame(sqldf("select AccountID, Recency, Unit, Clusters_Final from ARU where Clusters_Final = 3"))
  Clust2_3_Recency_mean <- mean(Clust2_3[,2])
  Clust2_3_Unit_mean <- mean(Clust2_3[,3])
  
  Clust2_4 <- data.frame(sqldf("select AccountID, Recency, Unit, Clusters_Final from ARU where Clusters_Final = 4"))
  Clust2_4_Recency_mean <- mean(Clust2_4[,2])
  Clust2_4_Unit_mean <- mean(Clust2_4[,3])

  c1_x1 <- Clust_1_Recency_mean
  c2_x1 <- Clust_2_Recency_mean
  c3_x1 <- Clust_3_Recency_mean
  c4_x1 <- Clust_4_Recency_mean
  
  Clust_1_Recency_mean <- Clust2_1_Recency_mean
  Clust_2_Recency_mean <- Clust2_2_Recency_mean
  Clust_3_Recency_mean <- Clust2_3_Recency_mean
  Clust_4_Recency_mean <- Clust2_4_Recency_mean
  
  c1_y1 <- Clust_1_Unit_mean
  c2_y1 <- Clust_2_Unit_mean
  c3_y1 <- Clust_3_Unit_mean
  c4_y1 <- Clust_4_Unit_mean
  
  Clust_1_Unit_mean <- Clust2_1_Unit_mean
  Clust_2_Unit_mean <- Clust2_2_Unit_mean
  Clust_3_Unit_mean <- Clust2_3_Unit_mean
  Clust_4_Unit_mean <- Clust2_4_Unit_mean

  iterations = iterations + 1
  
  if ((c1_x1 == Clust_1_Recency_mean) && (c2_x1 == Clust_2_Recency_mean) && (c3_x1 == Clust_3_Recency_mean) &&
        (c4_x1 == Clust_4_Recency_mean) && (c1_y1 == Clust_1_Unit_mean) && (c2_y1 == Clust_2_Unit_mean) && 
        (c3_y1 == Clust_3_Unit_mean) && (c4_y1 == Clust_4_Unit_mean)){break}
}

write.csv(ARU, file = "C:/Users/Dell/Desktop/Algo_files_ii_norm/Clustered_Data.csv")

head(ARU, 20)
iterations

names(ARU)
library(ggplot2)
plot <- qplot(ARU$Recency, ARU$Unit, col = ARU$Clusters_Final)
plot + scale_y_continuous(limits=c(0, 500))