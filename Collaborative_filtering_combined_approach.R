# In this algorithm we have 3 methods of applying the formula uu*[[iu*ui]*ui] - without norm, Row_norm, Column_norm
# Row norm - Divide each row element by row sum
# Col norm - Divide each column element by col sum
# For both Row and col normalization we initially normalize ITEM-ITEM [iu*ui] matrix and use this as the basic matrix to apply uu*[[iu*ui]*ui]

# Libraries required:
require(sqldf)
require(ff)
require(reshape2)
install.packages("gtools")

#Fetching initial complete Data:
Data <- read.csv(file="C:/Users/Dell/Desktop/Algo_files_ii_norm/Support_files/Integrated_cf_testData.csv", header=TRUE)
#User item unit data fetch
ui <- data.frame(sqldf('select AccID, ProductID, sum(Unit) Units from Data group by AccID, ProductID'))
#User - item matrix
ui_mat <- acast(ui, AccID ~ ProductID)
ui_mat[is.na(ui_mat)] <- 0
z <- matrix(nrow=1386, ncol=339)
z <- ui_mat #backup of original user item matrix
write.csv(ui_mat, file = "C:/Users/Dell/Desktop/Algo_files_ii_norm/Basic/ui_mat.csv")

#####################################  Binarize original matrix  #######################################

#Testing with units matrix "z" converted to binary
z[z > 0] <- 1
write.csv(z, file = "C:/Users/Dell/Desktop/Algo_files_ii_norm/Basic/Binarized_ui_mat.csv")
ui_mat_bin <- z

# Recommendation procedure method - 1:
ui_final_bin <- ui_mat_bin
# Transpose of normalized user - item matrix
ui_transpose_bin <- t(ui_final_bin)
# item - item matrix derivation
ii_final_bin <- ui_transpose_bin %*% ui_final_bin
# Recommendation
reco_bin <- ii_final_bin %*% ui_transpose_bin
Reco_final_1_bin <- t(reco_bin)
write.csv(Reco_final_1_bin, file = "C:/Users/Dell/Desktop/Algo_files_ii_norm/Basic/Recommendation1_bin.csv")
# Fetching maximum row elements from the matrix:
recommendation <- data.frame(AccID = c("A"),Recommendation1 = c("A"),Recommendation2 = c("A"),Recommendation3 = c("A"),Recommendation4 = c("A"),Recommendation5 = c("A"))
levels(recommendation$Recommendation1)<- c(colnames(Reco_final_1_bin),"NA")
levels(recommendation$Recommendation2)<- c(colnames(Reco_final_1_bin),"NA")
levels(recommendation$Recommendation3)<- c(colnames(Reco_final_1_bin),"NA")
levels(recommendation$Recommendation4)<- c(colnames(Reco_final_1_bin),"NA")
levels(recommendation$Recommendation5)<- c(colnames(Reco_final_1_bin),"NA")
for(i in 1:nrow(Reco_final_1_bin)) 
{
  df <- data.frame(Reco_final_1_bin[i,])
  sort_df<-(apply(df,2,sort))
  names_df<- rownames(sort_df)
  sort_df_final <- names_df[length(names_df):1]
  recommendation[i,2] <-sort_df_final[1]
  recommendation[i,3] <-sort_df_final[2]
  recommendation[i,4] <-sort_df_final[3]
  recommendation[i,5] <-sort_df_final[4]
  recommendation[i,6] <-sort_df_final[5] 
}
recommendation[,1] <- rownames(Reco_final_1_bin)
write.csv(recommendation, file = "C:/Users/Dell/Desktop/Algo_files_ii_norm/Basic/Reco_final_1_bin_data.csv")

######################################################################################################################

# Recommendation procedure method - 2:

uu_final_bin <-  ui_final_bin %*% ui_transpose_bin
Reco_final_2_bin <- uu_final_bin %*% Reco_final_1_bin
write.csv(Reco_final_2_bin, file = "C:/Users/Dell/Desktop/Algo_files_ii_norm/Basic/Recommendation2_bin.csv")
# Fetching maximum row elements from the matrix:
recommendation_2 <- data.frame(AccID = c("A"),Recommendation1 = c("A"),Recommendation2 = c("A"),Recommendation3 = c("A"),Recommendation4 = c("A"),Recommendation5 = c("A"))
levels(recommendation_2$Recommendation1)<- c(colnames(Reco_final_2_bin),"NA")
levels(recommendation_2$Recommendation2)<- c(colnames(Reco_final_2_bin),"NA")
levels(recommendation_2$Recommendation3)<- c(colnames(Reco_final_2_bin),"NA")
levels(recommendation_2$Recommendation4)<- c(colnames(Reco_final_2_bin),"NA")
levels(recommendation_2$Recommendation5)<- c(colnames(Reco_final_2_bin),"NA")
for(i in 1:nrow(Reco_final_2_bin)) 
{
  df <- data.frame(Reco_final_2_bin[i,])
  sort_df<-(apply(df,2,sort))
  names_df<- rownames(sort_df)
  sort_df_final <- names_df[length(names_df):1]
  recommendation_2[i,2] <-sort_df_final[1]
  recommendation_2[i,3] <-sort_df_final[2]
  recommendation_2[i,4] <-sort_df_final[3]
  recommendation_2[i,5] <-sort_df_final[4]
  recommendation_2[i,6] <-sort_df_final[5] 
}
recommendation_2[,1] <- rownames(Reco_final_2_bin)
write.csv(recommendation_2, file = "C:/Users/Dell/Desktop/Algo_files_ii_norm/Basic/Reco_final_2_bin_data.csv")

######################################################################################################################

#Hit_Rate:

#MODEL - 1 - Reccomendation - 1:

Test_data <- data.frame(read.csv(file="C:/Users/Dell/Desktop/Algo_files_ii_norm/Support_files/Final_test_data_2012_End_user.csv", header=TRUE))
Reco_1 <- data.frame(read.csv(file="C:/Users/Dell/Desktop/Algo_files_ii_norm/Basic/Reco_final_1_bin_data.csv", header=TRUE))
Total_matching_Acc_ID <- data.frame(sqldf('SELECT count(DISTINCT Reco_1.AccID) MATCHING_Acc_ID FROM Reco_1, Test_data where Reco_1.AccID = Test_data.AccID'))
Eval_1 <- data.frame(sqldf('select distinct R.AccID, R.Recommendation1, T.ProductID from Reco_1 R, Test_data T Where R.AccID = T.AccID and R.Recommendation1 = T.ProductID'))
Satisfying_Reccommendations_1 <- nrow(Eval_1)
Hit_Rate_1  <-  Satisfying_Reccommendations_1/Total_matching_Acc_ID
df <- data.frame(Satisfying_Reccommendations_1, Total_matching_Acc_ID)
colnames(df) <- c("Satisfying_Reccommendations", "Total_matching_Acc_ID")

#MODEL - 1 - Reccomendation - 2:

Eval_2 <- data.frame(sqldf('select distinct R.AccID, R.Recommendation2, T.ProductID from Reco_1 R, Test_data T Where R.AccID = T.AccID and R.Recommendation2 = T.ProductID'))
Satisfying_Reccommendations_2 <- nrow(Eval_2)
Hit_Rate_2  <-  Satisfying_Reccommendations_2/Total_matching_Acc_ID
df[2,] <- data.frame(Satisfying_Reccommendations_2, Total_matching_Acc_ID)

#MODEL - 1 - Reccomendation - 3:

Eval_3 <- data.frame(sqldf('select distinct R.AccID, R.Recommendation3, T.ProductID from Reco_1 R, Test_data T Where R.AccID = T.AccID and R.Recommendation3 = T.ProductID'))
Satisfying_Reccommendations_3 <- nrow(Eval_3)
Hit_Rate_3  <-  Satisfying_Reccommendations_3/Total_matching_Acc_ID
df[3,] <- data.frame(Satisfying_Reccommendations_3, Total_matching_Acc_ID)

#MODEL - 1 - Reccomendation - 4:

Eval_4 <- data.frame(sqldf('select distinct R.AccID, R.Recommendation4, T.ProductID from Reco_1 R, Test_data T Where R.AccID = T.AccID and R.Recommendation4 = T.ProductID'))
Satisfying_Reccommendations_4 <- nrow(Eval_4)
Hit_Rate_4  <-  Satisfying_Reccommendations_4/Total_matching_Acc_ID
df[4,] <- data.frame(Satisfying_Reccommendations_4, Total_matching_Acc_ID)

#MODEL - 1 - Reccomendation - 5:

Eval_5 <- data.frame(sqldf('select distinct R.AccID, R.Recommendation5, T.ProductID from Reco_1 R, Test_data T Where R.AccID = T.AccID and R.Recommendation5 = T.ProductID'))
Satisfying_Reccommendations_5 <- nrow(Eval_5)
Hit_Rate_5  <-  Satisfying_Reccommendations_5/Total_matching_Acc_ID
df[5,] <- data.frame(Satisfying_Reccommendations_5, Total_matching_Acc_ID)

# File_output:
rownames(df) <- c("Reccomendation_1", "Reccomendation_2", "Reccomendation_3", "Reccomendation_4", "Reccomendation_5")
write.csv(df, file = "C:/Users/Dell/Desktop/Algo_files_ii_norm/model_1.csv")

#######################################################################################################

#MODEL - 2 - Reccomendation - 1:

Reco_1_1 <- data.frame(read.csv(file="C:/Users/Dell/Desktop/Algo_files_ii_norm/Basic/Reco_final_2_bin_data.csv", header=TRUE))
Total_matching_Acc_ID <- data.frame(sqldf('SELECT count(DISTINCT Reco_1_1.AccID) MATCHING_Acc_ID FROM Reco_1_1, Test_data where Reco_1_1.AccID = Test_data.AccID'))
Eval_1_1 <- data.frame(sqldf('select distinct R.AccID, R.Recommendation1, T.ProductID from Reco_1_1 R, Test_data T Where R.AccID = T.AccID and R.Recommendation1 = T.ProductID'))
Satisfying_Reccommendations_1_1 <- nrow(Eval_1_1)
Hit_Rate_1_1  <-  Satisfying_Reccommendations_1_1/Total_matching_Acc_ID
df_2 <- data.frame(Satisfying_Reccommendations_1_1, Total_matching_Acc_ID)
colnames(df_2) <- c("Satisfying_Reccommendations", "Total_matching_Acc_ID")

#MODEL - 2 - Reccomendation - 2:

Eval_2_1 <- data.frame(sqldf('select distinct R.AccID, R.Recommendation2, T.ProductID from Reco_1_1 R, Test_data T Where R.AccID = T.AccID and R.Recommendation2 = T.ProductID'))
Satisfying_Reccommendations_2_1 <- nrow(Eval_2_1)
Hit_Rate_2_1  <-  Satisfying_Reccommendations_2_1/Total_matching_Acc_ID
df_2[2,] <- data.frame(Satisfying_Reccommendations_2_1, Total_matching_Acc_ID)

#MODEL - 2 - Reccomendation - 3:

Eval_3_1 <- data.frame(sqldf('select distinct R.AccID, R.Recommendation3, T.ProductID from Reco_1_1 R, Test_data T Where R.AccID = T.AccID and R.Recommendation3 = T.ProductID'))
Satisfying_Reccommendations_3_1 <- nrow(Eval_3_1)
Hit_Rate_3_1  <-  Satisfying_Reccommendations_3_1/Total_matching_Acc_ID
df_2[3,] <- data.frame(Satisfying_Reccommendations_3_1, Total_matching_Acc_ID)

#MODEL - 2 - Reccomendation - 4:

Eval_4_1 <- data.frame(sqldf('select distinct R.AccID, R.Recommendation4, T.ProductID from Reco_1_1 R, Test_data T Where R.AccID = T.AccID and R.Recommendation4 = T.ProductID'))
Satisfying_Reccommendations_4_1 <- nrow(Eval_4_1)
Hit_Rate_4_1  <-  Satisfying_Reccommendations_4_1/Total_matching_Acc_ID
df_2[4,] <- data.frame(Satisfying_Reccommendations_4_1, Total_matching_Acc_ID)

#MODEL - 2 - Reccomendation - 5:

Eval_5_1 <- data.frame(sqldf('select distinct R.AccID, R.Recommendation5, T.ProductID from Reco_1_1 R, Test_data T Where R.AccID = T.AccID and R.Recommendation5 = T.ProductID'))
Satisfying_Reccommendations_5_1 <- nrow(Eval_5_1)
Hit_Rate_5_1  <-  Satisfying_Reccommendations_5_1/Total_matching_Acc_ID
df_2[5,] <- data.frame(Satisfying_Reccommendations_5_1, Total_matching_Acc_ID)

# File_output:
rownames(df_2) <- c("Reccomendation_1", "Reccomendation_2", "Reccomendation_3", "Reccomendation_4", "Reccomendation_5")
write.csv(df_2, file = "C:/Users/Dell/Desktop/Algo_files_ii_norm/model_2.csv")

###########################################################################################################################
############################################################################################################################

#####################################  Binarize original matrix - "NORMALIZED COLUMNWISE" #################################

z <- ui_mat #backup of original user item matrix
z[z > 0] <- 1 # Binarizing the entire user - item matrix
write.csv(z, file = "C:/Users/Dell/Desktop/Algo_files_ii_norm/Norm_Col/Binarized_ui_mat.csv")

# Recommendation procedure method - 1:

ui_final<- z
# Transpose of user - item matrix
ui_transpose <- t(ui_final)
# item - item matrix derivation
ii_final_bin <- ui_transpose %*% ui_final
#Normalizing ii matrix column wise - sum of each column adds upto 1:
col_sum <- apply(ii_final_bin, 2, sum)
ii_final_col_norm <- ii_final_bin
for (c in 1:ncol(ii_final_bin))
{
  for (r in 1:nrow(ii_final_bin))
  {
    ii_final_col_norm[r,c] <- ii_final_bin[r,c] / col_sum[c]
  }
}
write.csv(ii_final_col_norm, file = "C:/Users/Dell/Desktop/Algo_files_ii_norm/Norm_Col/ii_final_col_normalized.csv")
# Recommendation
reco <- ii_final_col_norm %*% ui_transpose
Reco_final_1_ii_col_norm <- t(reco)
write.csv(Reco_final_1_ii_col_norm, file = "C:/Users/Dell/Desktop/Algo_files_ii_norm/Norm_Col/Recommendation_1_ii_col_norm.csv")
# Fetching maximum row elements from the matrix:
recommendation <- data.frame(AccID = c("A"),Recommendation1 = c("A"),Recommendation2 = c("A"),Recommendation3 = c("A"),Recommendation4 = c("A"),Recommendation5 = c("A"))
levels(recommendation$Recommendation1)<- c(colnames(Reco_final_1_ii_col_norm),"NA")
levels(recommendation$Recommendation2)<- c(colnames(Reco_final_1_ii_col_norm),"NA")
levels(recommendation$Recommendation3)<- c(colnames(Reco_final_1_ii_col_norm),"NA")
levels(recommendation$Recommendation4)<- c(colnames(Reco_final_1_ii_col_norm),"NA")
levels(recommendation$Recommendation5)<- c(colnames(Reco_final_1_ii_col_norm),"NA")
for(i in 1:nrow(Reco_final_1_ii_col_norm)) 
{
  df <- data.frame(Reco_final_1_ii_col_norm[i,])
  sort_df<-(apply(df,2,sort))
  names_df<- rownames(sort_df)
  sort_df_final <- names_df[length(names_df):1]
  recommendation[i,2] <-sort_df_final[1]
  recommendation[i,3] <-sort_df_final[2]
  recommendation[i,4] <-sort_df_final[3]
  recommendation[i,5] <-sort_df_final[4]
  recommendation[i,6] <-sort_df_final[5] 
}
recommendation[,1] <- rownames(Reco_final_1_ii_col_norm)
write.csv(recommendation, file = "C:/Users/Dell/Desktop/Algo_files_ii_norm/Norm_Col/Reco_final_1_ii_col_norm.csv")

######################################################################################################################

# Recommendation procedure method - 2:

uu_final<-  ui_final %*% ui_transpose
Reco_final_2_ii_col_norm <- uu_final %*% Reco_final_1_ii_col_norm
write.csv(Reco_final_2_ii_col_norm, file = "C:/Users/Dell/Desktop/Algo_files_ii_norm/Norm_Col/Recommendation_2_ii_col_norm.csv")
# Fetching maximum row elements from the matrix:
recommendation_2 <- data.frame(AccID = c("A"),Recommendation1 = c("A"),Recommendation2 = c("A"),Recommendation3 = c("A"),Recommendation4 = c("A"),Recommendation5 = c("A"))
levels(recommendation_2$Recommendation1)<- c(colnames(Reco_final_2_ii_col_norm),"NA")
levels(recommendation_2$Recommendation2)<- c(colnames(Reco_final_2_ii_col_norm),"NA")
levels(recommendation_2$Recommendation3)<- c(colnames(Reco_final_2_ii_col_norm),"NA")
levels(recommendation_2$Recommendation4)<- c(colnames(Reco_final_2_ii_col_norm),"NA")
levels(recommendation_2$Recommendation5)<- c(colnames(Reco_final_2_ii_col_norm),"NA")
for(i in 1:nrow(Reco_final_2_ii_col_norm)) 
{
  df <- data.frame(Reco_final_2_ii_col_norm[i,])
  sort_df<-(apply(df,2,sort))
  names_df<- rownames(sort_df)
  sort_df_final <- names_df[length(names_df):1]
  recommendation_2[i,2] <-sort_df_final[1]
  recommendation_2[i,3] <-sort_df_final[2]
  recommendation_2[i,4] <-sort_df_final[3]
  recommendation_2[i,5] <-sort_df_final[4]
  recommendation_2[i,6] <-sort_df_final[5] 
}
recommendation_2[,1] <- rownames(Reco_final_2_ii_col_norm)
write.csv(recommendation_2, file = "C:/Users/Dell/Desktop/Algo_files_ii_norm/Norm_Col/Reco_final_2_ii_col_norm.csv")

######################################################################################################################

#Hit_Rate:

#MODEL - 1 - Reccomendation - 1:

Test_data_ii_col_norm <- data.frame(read.csv(file="C:/Users/Dell/Desktop/Algo_files_ii_norm/Support_files/Final_test_data_2012_End_user.csv", header=TRUE))
Reco_1_ii_col_norm <- data.frame(read.csv(file="C:/Users/Dell/Desktop/Algo_files_ii_norm/Norm_Col/Reco_final_1_ii_col_norm.csv", header=TRUE))
Total_matching_Acc_ID_ii_col_norm <- data.frame(sqldf('SELECT count(DISTINCT Reco_1_ii_col_norm.AccID) MATCHING_Acc_ID FROM Reco_1_ii_col_norm, Test_data_ii_col_norm where Reco_1_ii_col_norm.AccID = Test_data_ii_col_norm.AccID'))
Eval_1_ii_col_norm <- data.frame(sqldf('select distinct R.AccID, R.Recommendation1, T.ProductID from Reco_1_ii_col_norm R, Test_data_ii_col_norm T Where R.AccID = T.AccID and R.Recommendation1 = T.ProductID'))
Satisfying_Reccommendations_1_ii_col_norm <- nrow(Eval_1_ii_col_norm)
Hit_Rate_1_ii_col_norm  <-  Satisfying_Reccommendations_1_ii_col_norm/Total_matching_Acc_ID_ii_col_norm
df_3 <- data.frame(Satisfying_Reccommendations_1_ii_col_norm, Total_matching_Acc_ID_ii_col_norm)
colnames(df_3) <- c("Satisfying_Reccommendations", "Total_matching_Acc_ID")

#MODEL - 1 - Reccomendation - 2:

Eval_2_ii_col_norm <- data.frame(sqldf('select distinct R.AccID, R.Recommendation2, T.ProductID from Reco_1_ii_col_norm R, Test_data_ii_col_norm T Where R.AccID = T.AccID and R.Recommendation2 = T.ProductID'))
Satisfying_Reccommendations_2_ii_col_norm <- nrow(Eval_2_ii_col_norm)
Hit_Rate_2_ii_col_norm  <-  Satisfying_Reccommendations_2_ii_col_norm/Total_matching_Acc_ID_ii_col_norm
df_3[2,] <- data.frame(Satisfying_Reccommendations_2_ii_col_norm, Total_matching_Acc_ID_ii_col_norm)

#MODEL - 1 - Reccomendation - 3:

Eval_3_ii_col_norm <- data.frame(sqldf('select distinct R.AccID, R.Recommendation3, T.ProductID from Reco_1_ii_col_norm R, Test_data_ii_col_norm T Where R.AccID = T.AccID and R.Recommendation3 = T.ProductID'))
Satisfying_Reccommendations_3_ii_col_norm <- nrow(Eval_3_ii_col_norm)
Hit_Rate_3_ii_col_norm  <-  Satisfying_Reccommendations_3_ii_col_norm/Total_matching_Acc_ID_ii_col_norm
df_3[3,] <- data.frame(Satisfying_Reccommendations_3_ii_col_norm, Total_matching_Acc_ID_ii_col_norm)

#MODEL - 1 - Reccomendation - 4:

Eval_4_ii_col_norm <- data.frame(sqldf('select distinct R.AccID, R.Recommendation4, T.ProductID from Reco_1_ii_col_norm R, Test_data_ii_col_norm T Where R.AccID = T.AccID and R.Recommendation4 = T.ProductID'))
Satisfying_Reccommendations_4_ii_col_norm <- nrow(Eval_4_ii_col_norm)
Hit_Rate_4_ii_col_norm  <-  Satisfying_Reccommendations_4_ii_col_norm/Total_matching_Acc_ID_ii_col_norm
df_3[4,] <- data.frame(Satisfying_Reccommendations_4_ii_col_norm, Total_matching_Acc_ID_ii_col_norm)

#MODEL - 1 - Reccomendation - 5:

Eval_5_ii_col_norm <- data.frame(sqldf('select distinct R.AccID, R.Recommendation5, T.ProductID from Reco_1_ii_col_norm R, Test_data_ii_col_norm T Where R.AccID = T.AccID and R.Recommendation5 = T.ProductID'))
Satisfying_Reccommendations_5_ii_col_norm <- nrow(Eval_5_ii_col_norm)
Hit_Rate_5_ii_col_norm  <-  Satisfying_Reccommendations_5_ii_col_norm/Total_matching_Acc_ID_ii_col_norm
df_3[5,] <- data.frame(Satisfying_Reccommendations_5_ii_col_norm, Total_matching_Acc_ID_ii_col_norm)

# File_output:
rownames(df_3) <- c("Reccomendation_1", "Reccomendation_2", "Reccomendation_3", "Reccomendation_4", "Reccomendation_5")
write.csv(df_3, file = "C:/Users/Dell/Desktop/Algo_files_ii_norm/model_3.csv")

#######################################################################################################

#MODEL - 2 - Reccomendation - 1:

Reco_1_1_ii_col_norm <- data.frame(read.csv(file="C:/Users/Dell/Desktop/Algo_files_ii_norm/Norm_Col/Reco_final_2_ii_col_norm.csv", header=TRUE))
Total_matching_Acc_ID_ii_col_norm <- data.frame(sqldf('SELECT count(DISTINCT Reco_1_1_ii_col_norm.AccID) MATCHING_Acc_ID FROM Reco_1_1_ii_col_norm, Test_data_ii_col_norm where Reco_1_1_ii_col_norm.AccID = Test_data_ii_col_norm.AccID'))
Eval_1_1_ii_col_norm <- data.frame(sqldf('select distinct R.AccID, R.Recommendation1, T.ProductID from Reco_1_1_ii_col_norm R, Test_data_ii_col_norm T Where R.AccID = T.AccID and R.Recommendation1 = T.ProductID'))
Satisfying_Reccommendations_1_1_ii_col_norm <- nrow(Eval_1_1_ii_col_norm)
Hit_Rate_1_1_ii_col_norm  <-  Satisfying_Reccommendations_1_1_ii_col_norm/Total_matching_Acc_ID_ii_col_norm
df_4 <- data.frame(Satisfying_Reccommendations_1_1_ii_col_norm, Total_matching_Acc_ID_ii_col_norm)
colnames(df_4) <- c("Satisfying_Reccommendations","Total_matching_Acc_ID")

#MODEL - 2 - Reccomendation - 2:

Eval_2_1_ii_col_norm <- data.frame(sqldf('select distinct R.AccID, R.Recommendation2, T.ProductID from Reco_1_1_ii_col_norm R, Test_data_ii_col_norm T Where R.AccID = T.AccID and R.Recommendation2 = T.ProductID'))
Satisfying_Reccommendations_2_1_ii_col_norm <- nrow(Eval_2_1_ii_col_norm)
Hit_Rate_2_1_ii_col_norm  <-  Satisfying_Reccommendations_2_1_ii_col_norm/Total_matching_Acc_ID_ii_col_norm
df_4[2,] <- data.frame(Satisfying_Reccommendations_2_1_ii_col_norm, Total_matching_Acc_ID_ii_col_norm)

#MODEL - 2 - Reccomendation - 3:

Eval_3_1_ii_col_norm <- data.frame(sqldf('select distinct R.AccID, R.Recommendation3, T.ProductID from Reco_1_1_ii_col_norm R, Test_data_ii_col_norm T Where R.AccID = T.AccID and R.Recommendation3 = T.ProductID'))
Satisfying_Reccommendations_3_1_ii_col_norm <- nrow(Eval_3_1_ii_col_norm)
Hit_Rate_3_1_ii_col_norm  <-  Satisfying_Reccommendations_3_1_ii_col_norm/Total_matching_Acc_ID_ii_col_norm
df_4[3,] <- data.frame(Satisfying_Reccommendations_3_1_ii_col_norm, Total_matching_Acc_ID_ii_col_norm)

#MODEL - 2 - Reccomendation - 4:

Eval_4_1_ii_col_norm <- data.frame(sqldf('select distinct R.AccID, R.Recommendation4, T.ProductID from Reco_1_1_ii_col_norm R, Test_data_ii_col_norm T Where R.AccID = T.AccID and R.Recommendation4 = T.ProductID'))
Satisfying_Reccommendations_4_1_ii_col_norm <- nrow(Eval_4_1_ii_col_norm)
Hit_Rate_4_1_ii_col_norm  <-  Satisfying_Reccommendations_4_1_ii_col_norm/Total_matching_Acc_ID_ii_col_norm
df_4[4,] <- data.frame(Satisfying_Reccommendations_4_1_ii_col_norm, Total_matching_Acc_ID_ii_col_norm)

#MODEL - 2 - Reccomendation - 5:

Eval_5_1_ii_col_norm <- data.frame(sqldf('select distinct R.AccID, R.Recommendation5, T.ProductID from Reco_1_1_ii_col_norm R, Test_data_ii_col_norm T Where R.AccID = T.AccID and R.Recommendation5 = T.ProductID'))
Satisfying_Reccommendations_5_1_ii_col_norm <- nrow(Eval_5_1_ii_col_norm)
Hit_Rate_5_1_ii_col_norm  <-  Satisfying_Reccommendations_5_1_ii_col_norm/Total_matching_Acc_ID_ii_col_norm
df_4[5,] <- data.frame(Satisfying_Reccommendations_5_1_ii_col_norm, Total_matching_Acc_ID_ii_col_norm)

# File_output:
rownames(df_4) <- c("Reccomendation_1", "Reccomendation_2", "Reccomendation_3", "Reccomendation_4", "Reccomendation_5")
write.csv(df_4, file = "C:/Users/Dell/Desktop/Algo_files_ii_norm/model_4.csv")

###########################################################################################################################

#####################################  Binarize original matrix - "NORMALIZED ROWISE" #################################

z <- ui_mat #backup of original user item matrix
z[z > 0] <- 1 # Binarizing the entire user - item matrix
write.csv(z, file = "C:/Users/Dell/Desktop/Algo_files_ii_norm/Norm_Row/Binarized_ui_mat.csv")

# Recommendation procedure method - 1:

ui_final<- z
# Transpose of user - item matrix
ui_transpose <- t(ui_final)
# item - item matrix derivation
ii_final_bin <- ui_transpose %*% ui_final
#Normalizing ii matrix column wise - sum of each column adds upto 1:
row_sum <- apply(ii_final_bin, 1, sum)
ii_final_row_norm <- ii_final_bin
for (r in 1:nrow(ii_final_bin))
{
  for (c in 1:ncol(ii_final_bin))
  {
    ii_final_row_norm[r,c] <- ii_final_bin[r,c] / row_sum[r]
  }
}
write.csv(ii_final_row_norm, file = "C:/Users/Dell/Desktop/Algo_files_ii_norm/Norm_Row/ii_final_row_normalized.csv")
# Recommendation
reco <- ii_final_row_norm %*% ui_transpose
Reco_final_1_ii_row_norm <- t(reco)
write.csv(Reco_final_1_ii_row_norm, file = "C:/Users/Dell/Desktop/Algo_files_ii_norm/Norm_Row/Recommendation_1_ii_row_norm.csv")
# Fetching maximum row elements from the matrix:
recommendation <- data.frame(AccID = c("A"),Recommendation1 = c("A"),Recommendation2 = c("A"),Recommendation3 = c("A"),Recommendation4 = c("A"),Recommendation5 = c("A"))
levels(recommendation$Recommendation1)<- c(colnames(Reco_final_1_ii_row_norm),"NA")
levels(recommendation$Recommendation2)<- c(colnames(Reco_final_1_ii_row_norm),"NA")
levels(recommendation$Recommendation3)<- c(colnames(Reco_final_1_ii_row_norm),"NA")
levels(recommendation$Recommendation4)<- c(colnames(Reco_final_1_ii_row_norm),"NA")
levels(recommendation$Recommendation5)<- c(colnames(Reco_final_1_ii_row_norm),"NA")
for(i in 1:nrow(Reco_final_1_ii_row_norm)) 
{
  df <- data.frame(Reco_final_1_ii_row_norm[i,])
  sort_df<-(apply(df,2,sort))
  names_df<- rownames(sort_df)
  sort_df_final <- names_df[length(names_df):1]
  recommendation[i,2] <-sort_df_final[1]
  recommendation[i,3] <-sort_df_final[2]
  recommendation[i,4] <-sort_df_final[3]
  recommendation[i,5] <-sort_df_final[4]
  recommendation[i,6] <-sort_df_final[5] 
}
recommendation[,1] <- rownames(Reco_final_1_ii_row_norm)
write.csv(recommendation, file = "C:/Users/Dell/Desktop/Algo_files_ii_norm/Norm_Row/Reco_final_1_ii_row_norm.csv")

######################################################################################################################

# Recommendation procedure method - 2:

uu_final<-  ui_final %*% ui_transpose
Reco_final_2_ii_row_norm <- uu_final %*% Reco_final_1_ii_row_norm
write.csv(Reco_final_2_ii_row_norm, file = "C:/Users/Dell/Desktop/Algo_files_ii_norm/Norm_Row/Recommendation_2_ii_row_norm.csv")
# Fetching maximum row elements from the matrix:
recommendation_2 <- data.frame(AccID = c("A"),Recommendation1 = c("A"),Recommendation2 = c("A"),Recommendation3 = c("A"),Recommendation4 = c("A"),Recommendation5 = c("A"))
levels(recommendation_2$Recommendation1)<- c(colnames(Reco_final_2_ii_row_norm),"NA")
levels(recommendation_2$Recommendation2)<- c(colnames(Reco_final_2_ii_row_norm),"NA")
levels(recommendation_2$Recommendation3)<- c(colnames(Reco_final_2_ii_row_norm),"NA")
levels(recommendation_2$Recommendation4)<- c(colnames(Reco_final_2_ii_row_norm),"NA")
levels(recommendation_2$Recommendation5)<- c(colnames(Reco_final_2_ii_row_norm),"NA")
for(i in 1:nrow(Reco_final_2_ii_row_norm)) 
{
  df <- data.frame(Reco_final_2_ii_row_norm[i,])
  sort_df<-(apply(df,2,sort))
  names_df<- rownames(sort_df)
  sort_df_final <- names_df[length(names_df):1]
  recommendation_2[i,2] <-sort_df_final[1]
  recommendation_2[i,3] <-sort_df_final[2]
  recommendation_2[i,4] <-sort_df_final[3]
  recommendation_2[i,5] <-sort_df_final[4]
  recommendation_2[i,6] <-sort_df_final[5] 
}
recommendation_2[,1] <- rownames(Reco_final_2_ii_row_norm)
write.csv(recommendation_2, file = "C:/Users/Dell/Desktop/Algo_files_ii_norm/Norm_Row/Reco_final_2_ii_row_norm.csv")

######################################################################################################################

#Hit_Rate:

#MODEL - 1 - Reccomendation - 1:

Test_data_ii_row_norm <- data.frame(read.csv(file="C:/Users/Dell/Desktop/Algo_files_ii_norm/Support_files/Final_test_data_2012_End_user.csv", header=TRUE))
Reco_1_ii_row_norm <- data.frame(read.csv(file="C:/Users/Dell/Desktop/Algo_files_ii_norm/Norm_Row/Reco_final_1_ii_row_norm.csv", header=TRUE))
Total_matching_Acc_ID_ii_row_norm <- data.frame(sqldf('SELECT count(DISTINCT Reco_1_ii_row_norm.AccID) MATCHING_Acc_ID FROM Reco_1_ii_row_norm, Test_data_ii_row_norm where Reco_1_ii_row_norm.AccID = Test_data_ii_row_norm.AccID'))
Eval_1_ii_row_norm <- data.frame(sqldf('select distinct R.AccID, R.Recommendation1, T.ProductID from Reco_1_ii_row_norm R, Test_data_ii_row_norm T Where R.AccID = T.AccID and R.Recommendation1 = T.ProductID'))
Satisfying_Reccommendations_1_ii_row_norm <- nrow(Eval_1_ii_row_norm)
Hit_Rate_1_ii_row_norm  <-  Satisfying_Reccommendations_1_ii_row_norm/Total_matching_Acc_ID_ii_row_norm
df_5 <- data.frame(Satisfying_Reccommendations_1_ii_row_norm, Total_matching_Acc_ID_ii_row_norm)
colnames(df_5) <- c("Satisfying_Reccommendations", "Total_matching_Acc_ID")

#MODEL - 1 - Reccomendation - 2:

Eval_2_ii_row_norm <- data.frame(sqldf('select distinct R.AccID, R.Recommendation2, T.ProductID from Reco_1_ii_row_norm R, Test_data_ii_row_norm T Where R.AccID = T.AccID and R.Recommendation2 = T.ProductID'))
Satisfying_Reccommendations_2_ii_row_norm <- nrow(Eval_2_ii_row_norm)
Hit_Rate_2_ii_row_norm  <-  Satisfying_Reccommendations_2_ii_row_norm/Total_matching_Acc_ID_ii_row_norm
df_5[2,] <- data.frame(Satisfying_Reccommendations_2_ii_row_norm, Total_matching_Acc_ID_ii_row_norm)

#MODEL - 1 - Reccomendation - 3:

Eval_3_ii_row_norm <- data.frame(sqldf('select distinct R.AccID, R.Recommendation3, T.ProductID from Reco_1_ii_row_norm R, Test_data_ii_row_norm T Where R.AccID = T.AccID and R.Recommendation3 = T.ProductID'))
Satisfying_Reccommendations_3_ii_row_norm <- nrow(Eval_3_ii_row_norm)
Hit_Rate_3_ii_row_norm  <-  Satisfying_Reccommendations_3_ii_row_norm/Total_matching_Acc_ID_ii_row_norm
df_5[3,] <- data.frame(Satisfying_Reccommendations_3_ii_row_norm, Total_matching_Acc_ID_ii_row_norm)

#MODEL - 1 - Reccomendation - 4:

Eval_4_ii_row_norm <- data.frame(sqldf('select distinct R.AccID, R.Recommendation4, T.ProductID from Reco_1_ii_row_norm R, Test_data_ii_row_norm T Where R.AccID = T.AccID and R.Recommendation4 = T.ProductID'))
Satisfying_Reccommendations_4_ii_row_norm <- nrow(Eval_4_ii_row_norm)
Hit_Rate_4_ii_row_norm  <-  Satisfying_Reccommendations_4_ii_row_norm/Total_matching_Acc_ID_ii_row_norm
df_5[4,] <- data.frame(Satisfying_Reccommendations_4_ii_row_norm, Total_matching_Acc_ID_ii_row_norm)

#MODEL - 1 - Reccomendation - 5:

Eval_5_ii_row_norm <- data.frame(sqldf('select distinct R.AccID, R.Recommendation5, T.ProductID from Reco_1_ii_row_norm R, Test_data_ii_row_norm T Where R.AccID = T.AccID and R.Recommendation5 = T.ProductID'))
Satisfying_Reccommendations_5_ii_row_norm <- nrow(Eval_5_ii_row_norm)
Hit_Rate_5_ii_row_norm  <-  Satisfying_Reccommendations_5_ii_row_norm/Total_matching_Acc_ID_ii_row_norm
df_5[5,] <- data.frame(Satisfying_Reccommendations_5_ii_row_norm, Total_matching_Acc_ID_ii_row_norm)

# File_output:
rownames(df_5) <- c("Reccomendation_1", "Reccomendation_2", "Reccomendation_3", "Reccomendation_4", "Reccomendation_5")
write.csv(df_5, file = "C:/Users/Dell/Desktop/Algo_files_ii_norm/model_5.csv")

#######################################################################################################

#MODEL - 2 - Reccomendation - 1:

Reco_1_1_ii_row_norm <- data.frame(read.csv(file="C:/Users/Dell/Desktop/Algo_files_ii_norm/Norm_Row/Reco_final_2_ii_row_norm.csv", header=TRUE))
Total_matching_Acc_ID_ii_row_norm <- data.frame(sqldf('SELECT count(DISTINCT Reco_1_1_ii_row_norm.AccID) MATCHING_Acc_ID FROM Reco_1_1_ii_row_norm, Test_data_ii_row_norm where Reco_1_1_ii_row_norm.AccID = Test_data_ii_row_norm.AccID'))
Eval_1_1_ii_row_norm <- data.frame(sqldf('select distinct R.AccID, R.Recommendation1, T.ProductID from Reco_1_1_ii_row_norm R, Test_data_ii_row_norm T Where R.AccID = T.AccID and R.Recommendation1 = T.ProductID'))
Satisfying_Reccommendations_1_1_ii_row_norm <- nrow(Eval_1_1_ii_row_norm)
Hit_Rate_1_1_ii_row_norm  <-  Satisfying_Reccommendations_1_1_ii_row_norm/Total_matching_Acc_ID_ii_row_norm
df_6 <- data.frame(Satisfying_Reccommendations_1_1_ii_row_norm, Total_matching_Acc_ID_ii_row_norm)
colnames(df_6) <- c("Satisfying_Reccommendations", "Total_matching_Acc_ID")

#MODEL - 2 - Reccomendation - 2:

Eval_2_1_ii_row_norm <- data.frame(sqldf('select distinct R.AccID, R.Recommendation2, T.ProductID from Reco_1_1_ii_row_norm R, Test_data_ii_row_norm T Where R.AccID = T.AccID and R.Recommendation2 = T.ProductID'))
Satisfying_Reccommendations_2_1_ii_row_norm <- nrow(Eval_2_1_ii_row_norm)
Hit_Rate_2_1_ii_row_norm  <-  Satisfying_Reccommendations_2_1_ii_row_norm/Total_matching_Acc_ID_ii_row_norm
df_6[2,] <- data.frame(Satisfying_Reccommendations_2_1_ii_row_norm, Total_matching_Acc_ID_ii_row_norm)

#MODEL - 2 - Reccomendation - 3:

Eval_3_1_ii_row_norm <- data.frame(sqldf('select distinct R.AccID, R.Recommendation3, T.ProductID from Reco_1_1_ii_row_norm R, Test_data_ii_row_norm T Where R.AccID = T.AccID and R.Recommendation3 = T.ProductID'))
Satisfying_Reccommendations_3_1_ii_row_norm <- nrow(Eval_3_1_ii_row_norm)
Hit_Rate_3_1_ii_row_norm  <-  Satisfying_Reccommendations_3_1_ii_row_norm/Total_matching_Acc_ID_ii_row_norm
df_6[3,] <- data.frame(Satisfying_Reccommendations_3_1_ii_row_norm, Total_matching_Acc_ID_ii_row_norm)

#MODEL - 2 - Reccomendation - 4:

Eval_4_1_ii_row_norm <- data.frame(sqldf('select distinct R.AccID, R.Recommendation4, T.ProductID from Reco_1_1_ii_row_norm R, Test_data_ii_row_norm T Where R.AccID = T.AccID and R.Recommendation4 = T.ProductID'))
Satisfying_Reccommendations_4_1_ii_row_norm <- nrow(Eval_4_1_ii_row_norm)
Hit_Rate_4_1_ii_row_norm  <-  Satisfying_Reccommendations_4_1_ii_row_norm/Total_matching_Acc_ID_ii_row_norm
df_6[4,] <- data.frame(Satisfying_Reccommendations_4_1_ii_row_norm, Total_matching_Acc_ID_ii_row_norm)

#MODEL - 2 - Reccomendation - 5:

Eval_5_1_ii_row_norm <- data.frame(sqldf('select distinct R.AccID, R.Recommendation5, T.ProductID from Reco_1_1_ii_row_norm R, Test_data_ii_row_norm T Where R.AccID = T.AccID and R.Recommendation5 = T.ProductID'))
Satisfying_Reccommendations_5_1_ii_row_norm <- nrow(Eval_5_1_ii_row_norm)
Hit_Rate_5_1_ii_row_norm  <-  Satisfying_Reccommendations_5_1_ii_row_norm/Total_matching_Acc_ID_ii_row_norm
df_6[5,] <- data.frame(Satisfying_Reccommendations_5_1_ii_row_norm, Total_matching_Acc_ID_ii_row_norm)

# File_output:
rownames(df_6) <- c("Reccomendation_1", "Reccomendation_2", "Reccomendation_3", "Reccomendation_4", "Reccomendation_5")
write.csv(df_6, file = "C:/Users/Dell/Desktop/Algo_files_ii_norm/model_6.csv")

###########################################################################################################################

########################################################################################################################
########################################################################################################################

# Hit_Rate name assignment:

names(Hit_Rate_1) <- "Hit_Rate_Recommendation_1_1"
print(Hit_Rate_1)
names(Hit_Rate_2) <- "Hit_Rate_Recommendation_2_1"
print(Hit_Rate_2)
names(Hit_Rate_3) <- "Hit_Rate_Recommendation_3_1"
print(Hit_Rate_3)
names(Hit_Rate_4) <- "Hit_Rate_Recommendation_4_1"
print(Hit_Rate_4)
names(Hit_Rate_5) <- "Hit_Rate_Recommendation_5_1"
print(Hit_Rate_5)

names(Hit_Rate_1_1) <- "Hit_Rate_Recommendation_1_2"
names(Hit_Rate_5_1) <- "Hit_Rate_Recommendation_5_2"
print(Hit_Rate_5_1)

names(Hit_Rate_1_ii_col_norm) <- "Hit_Rate_Recommendation_1_1_ii_col_norm"
print(Hit_Rate_1_ii_col_norm)
names(Hit_Rate_2_ii_col_norm) <- "Hit_Rate_Recommendation_2_1_ii_col_norm"
print(Hit_Rate_2_ii_col_norm)
names(Hit_Rate_3_ii_col_norm) <- "Hit_Rate_Recommendation_3_1_ii_col_norm"
print(Hit_Rate_3_ii_col_norm)
names(Hit_Rate_4_ii_col_norm) <- "Hit_Rate_Recommendation_4_1_ii_col_norm"
print(Hit_Rate_4_ii_col_norm)
names(Hit_Rate_5_ii_col_norm) <- "Hit_Rate_Recommendation_5_1_ii_col_norm"
print(Hit_Rate_5_ii_col_norm)

names(Hit_Rate_1_1_ii_col_norm) <- "Hit_Rate_Recommendation_1_2_ii_col_norm"
print(Hit_Rate_1_1_ii_col_norm)
names(Hit_Rate_2_1_ii_col_norm) <- "Hit_Rate_Recommendation_2_2_ii_col_norm"
print(Hit_Rate_2_1_ii_col_norm)
names(Hit_Rate_3_1_ii_col_norm) <- "Hit_Rate_Recommendation_3_2_ii_col_norm"
print(Hit_Rate_3_1_ii_col_norm)
names(Hit_Rate_4_1_ii_col_norm) <- "Hit_Rate_Recommendation_4_2_ii_col_norm"
print(Hit_Rate_4_1_ii_col_norm)
names(Hit_Rate_5_1_ii_col_norm) <- "Hit_Rate_Recommendation_5_2_ii_col_norm"
print(Hit_Rate_5_1_ii_col_norm)

names(Hit_Rate_1_ii_row_norm) <- "Hit_Rate_Recommendation_1_1_ii_row_norm"
print(Hit_Rate_1_ii_row_norm)
names(Hit_Rate_2_ii_row_norm) <- "Hit_Rate_Recommendation_2_1_ii_row_norm"
print(Hit_Rate_2_ii_row_norm)
names(Hit_Rate_3_ii_row_norm) <- "Hit_Rate_Recommendation_3_1_ii_row_norm"
print(Hit_Rate_3_ii_row_norm)
names(Hit_Rate_4_ii_row_norm) <- "Hit_Rate_Recommendation_4_1_ii_row_norm"
print(Hit_Rate_4_ii_row_norm)
names(Hit_Rate_5_ii_row_norm) <- "Hit_Rate_Recommendation_5_1_ii_row_norm"
print(Hit_Rate_5_ii_row_norm)

names(Hit_Rate_1_1_ii_row_norm) <- "Hit_Rate_Recommendation_1_2_ii_row_norm"
print(Hit_Rate_1_1_ii_row_norm)
names(Hit_Rate_2_1_ii_row_norm) <- "Hit_Rate_Recommendation_2_2_ii_row_norm"
print(Hit_Rate_2_1_ii_row_norm)
names(Hit_Rate_3_1_ii_row_norm) <- "Hit_Rate_Recommendation_3_2_ii_row_norm"
print(Hit_Rate_3_1_ii_row_norm)
names(Hit_Rate_4_1_ii_row_norm) <- "Hit_Rate_Recommendation_4_2_ii_row_norm"
print(Hit_Rate_4_1_ii_row_norm)
names(Hit_Rate_5_1_ii_row_norm) <- "Hit_Rate_Recommendation_5_2_ii_row_norm"
print(Hit_Rate_5_1_ii_row_norm)

Basic_recos_1 <- cbind((Hit_Rate_1), (Hit_Rate_2), (Hit_Rate_3), (Hit_Rate_4), (Hit_Rate_5))
Basic_recos_2 <- cbind((Hit_Rate_1_1), (Hit_Rate_2_1), (Hit_Rate_3_1), (Hit_Rate_4_1), (Hit_Rate_5_1))
Reco_ii_col_norm_1 <- cbind((Hit_Rate_1_ii_col_norm), (Hit_Rate_2_ii_col_norm), (Hit_Rate_3_ii_col_norm), (Hit_Rate_4_ii_col_norm), (Hit_Rate_5_ii_col_norm))
Reco_ii_col_norm_2 <- cbind((Hit_Rate_1_1_ii_col_norm), (Hit_Rate_2_1_ii_col_norm), (Hit_Rate_3_1_ii_col_norm), (Hit_Rate_4_1_ii_col_norm), (Hit_Rate_5_1_ii_col_norm))
Reco_ii_row_norm_1 <- cbind((Hit_Rate_1_ii_row_norm), (Hit_Rate_2_ii_row_norm), (Hit_Rate_3_ii_row_norm), (Hit_Rate_4_ii_row_norm), (Hit_Rate_5_ii_row_norm))
Reco_ii_row_norm_2 <- cbind((Hit_Rate_1_1_ii_row_norm), (Hit_Rate_2_1_ii_row_norm), (Hit_Rate_3_1_ii_row_norm), (Hit_Rate_4_1_ii_row_norm), (Hit_Rate_5_1_ii_row_norm))

rownames(Basic_recos_1) <- "Basic_Reccomendation"
colnames(Basic_recos_1) <- c("Hit_Rate_1", "Hit_Rate_2", "Hit_Rate_3", "Hit_Rate_4", "Hit_Rate_5")
rownames(Basic_recos_2) <- "uu*Basic_Reccomendation"
colnames(Basic_recos_2) <- c("Hit_Rate_1", "Hit_Rate_2", "Hit_Rate_3", "Hit_Rate_4", "Hit_Rate_5")
rownames(Reco_ii_col_norm_1) <- "ii_col_norm_Reccomendation"
colnames(Reco_ii_col_norm_1) <- c("Hit_Rate_1", "Hit_Rate_2", "Hit_Rate_3", "Hit_Rate_4", "Hit_Rate_5")
rownames(Reco_ii_col_norm_2) <- "uu*ii_col_norm_Reccomendation"
colnames(Reco_ii_col_norm_2) <- c("Hit_Rate_1", "Hit_Rate_2", "Hit_Rate_3", "Hit_Rate_4", "Hit_Rate_5")
rownames(Reco_ii_row_norm_1) <- "ii_row_norm_Reccomendation"
colnames(Reco_ii_row_norm_1) <- c("Hit_Rate_1", "Hit_Rate_2", "Hit_Rate_3", "Hit_Rate_4", "Hit_Rate_5")
rownames(Reco_ii_row_norm_2) <- "uu*ii_row_norm_Reccomendation"
colnames(Reco_ii_row_norm_2) <- c("Hit_Rate_1", "Hit_Rate_2", "Hit_Rate_3", "Hit_Rate_4", "Hit_Rate_5")

Final_recom <- rbind(Basic_recos_1, Basic_recos_2, Reco_ii_col_norm_1, Reco_ii_col_norm_2, Reco_ii_row_norm_1, Reco_ii_row_norm_2)

write.csv(Final_recom, file = "C:/Users/Dell/Desktop/Algo_files_ii_norm/Final_result_with_all_operations_on_initially_normalized_ii.csv")

##################################################################################################################################
##################################################   COMBINING ALL FIVE MODELS   #################################################

# Obtaining unique account ids from all five algorithms where the account id and product id amtch for both the recommendation and the test data.
# Dividing the matching account ids on the unique test data account ids count.

Recommendation_1_All_5_models <- unique(c(Eval_1$AccID, Eval_1_1$AccID, Eval_1_ii_col_norm$AccID, Eval_1_1_ii_col_norm$AccID, Eval_1_ii_row_norm$AccID, Eval_1_1_ii_row_norm$AccID))
Recommendation_2_All_5_models <- unique(c(Eval_2$AccID, Eval_2_1$AccID, Eval_2_ii_col_norm$AccID, Eval_2_1_ii_col_norm$AccID, Eval_2_ii_row_norm$AccID, Eval_2_1_ii_row_norm$AccID))
Recommendation_3_All_5_models <- unique(c(Eval_3$AccID, Eval_3_1$AccID, Eval_3_ii_col_norm$AccID, Eval_3_1_ii_col_norm$AccID, Eval_3_ii_row_norm$AccID, Eval_3_1_ii_row_norm$AccID))
Recommendation_4_All_5_models <- unique(c(Eval_4$AccID, Eval_4_1$AccID, Eval_4_ii_col_norm$AccID, Eval_4_1_ii_col_norm$AccID, Eval_4_ii_row_norm$AccID, Eval_4_1_ii_row_norm$AccID))
Recommendation_5_All_5_models <- unique(c(Eval_5$AccID, Eval_5_1$AccID, Eval_5_ii_col_norm$AccID, Eval_5_1_ii_col_norm$AccID, Eval_5_ii_row_norm$AccID, Eval_5_1_ii_row_norm$AccID))                                
Recommendation_All_5_models <- unique(c(Recommendation_1_All_5_models, Recommendation_2_All_5_models, Recommendation_3_All_5_models, Recommendation_4_All_5_models, Recommendation_5_All_5_models))

Recommendation_1_All_5_models_count <- length(Recommendation_1_All_5_models)
Recommendation_2_All_5_models_count <- length(Recommendation_2_All_5_models)
Recommendation_3_All_5_models_count <- length(Recommendation_3_All_5_models)
Recommendation_4_All_5_models_count <- length(Recommendation_4_All_5_models)
Recommendation_5_All_5_models_count <- length(Recommendation_5_All_5_models)
Recommendation_All_5_models_count <- length(Recommendation_All_5_models)

Recommendation_1_combined <- Recommendation_1_All_5_models_count / Total_matching_Acc_ID_ii_row_norm
Recommendation_2_combined <- Recommendation_2_All_5_models_count / Total_matching_Acc_ID_ii_row_norm
Recommendation_3_combined <- Recommendation_3_All_5_models_count / Total_matching_Acc_ID_ii_row_norm
Recommendation_4_combined <- Recommendation_4_All_5_models_count / Total_matching_Acc_ID_ii_row_norm
Recommendation_5_combined <- Recommendation_5_All_5_models_count / Total_matching_Acc_ID_ii_row_norm
Recommendation_combined <- Recommendation_All_5_models_count / Total_matching_Acc_ID_ii_row_norm

df_7 <- data.frame(Recommendation_1_All_5_models_count, Total_matching_Acc_ID_ii_row_norm)
df_7[2,] <- data.frame(Recommendation_2_All_5_models_count, Total_matching_Acc_ID_ii_row_norm)
df_7[3,] <- data.frame(Recommendation_3_All_5_models_count, Total_matching_Acc_ID_ii_row_norm)
df_7[4,] <- data.frame(Recommendation_4_All_5_models_count, Total_matching_Acc_ID_ii_row_norm)
df_7[5,] <- data.frame(Recommendation_5_All_5_models_count, Total_matching_Acc_ID_ii_row_norm)
df_7[6,] <- data.frame(Recommendation_All_5_models_count, Total_matching_Acc_ID_ii_row_norm)
colnames(df_7) <- c("Recommendation_All_5_models_count", "Total_matching_Acc_ID")
rownames(df_7) <- c("All_Reccomendation_1", "All_Reccomendation_2", "All_Reccomendation_3", "All_Reccomendation_4", "All_Reccomendation_5", "All_Recommendations")
write.csv(df_7, file = "C:/Users/Dell/Desktop/Algo_files_ii_norm/model_7.csv")

##############################################    EXPLANATION    #######################################################

#### Initial reccommendations:  ####

#Problem to find out who will buy which product in the next year ?

#Training data - Data of transactions from in the past five years [ex: 2007-2011]
#Testing data - Data of transaction in a particular year [ex: 2012]

#We have reccomendations generated from the algorithm and testing data both the datas consists of Account_ids and Products.

#Hit_Rate = Satisfying_Reccommendations/Total_matching_Acc_ID
#Total_matching_Acc_ID - The number of account ids matching in the Recommendations and testing data.
#Satisfying_Reccommendations - Total number of matching account_ids and the products matching in both test data and reccomendations.

#### Recommedations combined: ####

#For each hit rate calculated the account ids and products purchased are matching, 
#hence firstly we consider all the first reccomendation for all the five algorithms,  we obtain unique account ids from all the algorithms,
#and see on the whole how many correct reccomendations have been done. Similarly we do for the top five recommendations for all five algorithms.

#Finally we combine top five reccomendations for all the five algorithms and obtain the unique matching account ids and check the hit rate.