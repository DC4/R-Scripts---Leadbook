# Data understanding:
require(ff)
Data <- data.frame(read.csv.ffdf(file="C:/Users/Dell/Desktop/datamart_f5.csv", header=TRUE, VERBOSE=TRUE, first.ro =10000, next.rows=50000, colClasses=NA))
# Total number of customers:
require(sqldf)
Total_Customers <- data.frame(sqldf('select count(DISTINCT account_id) Total_Customers from Data'))
# Total number of products:
Total_Products <- data.frame(sqldf('select count(DISTINCT product_id) Total_Products from Data'))
# Customer - products he purchased - total units of the product purchased:
Acc_prd_unit <-  data.frame(sqldf('select account_id, product_id, sum(Unit) Units from Data group by account_id, product_id'))
write.csv(Acc_prd_unit, file = 'C:/Users/Dell/Desktop/Acc_prd_unit.csv')
# Data frame of Accountid - products purchased - total number:
Acc_prd_unit <- data.frame(Acc_prd_unit$account_id, Acc_prd_unit$product_id, Acc_prd_unit$Units)
colnames(Acc_prd_unit) <- c("account_id", "product_id", "Units")
# Total number of units purchased:
Total_Units <- sum(Acc_prd_unit$Units)
# Average of the number of products purchased:
Mean_Units <- mean(Acc_prd_unit$Units)
# Standard deviation of the number of products purchased:
SD_Units <- sd(Acc_prd_unit$Units)
# Customer - Products - Total products purchased - mean -standard deviation:
data.frame(Total_Customers, Total_Products, Total_Units, Mean_Units, SD_Units)