# Libraries required:
require(sqldf)
require(ff)
require(reshape2)
require(ggplot2)

#Fetching initial complete Data:
New_Data <- data.frame(read.csv.ffdf(file="C:/Users/Dell/Desktop/F5_Data/datamart_f5.csv", header=TRUE, VERBOSE=TRUE, first.rows=10000, next.rows=50000, colClasses=NA))
x <- as.POSIXct(New_Data$shipping_date)
New_Data$shipping_date <- as.numeric(x)
# Top - customers - units purchased:
Plot_Data <- data.frame(sqldf('select DISTINCT account_id, sum(unit) units from New_Data group by account_id'))
Plot_Data <- Plot_Data[order(Plot_Data$units),] 
# Shipping date and products purchased - account_id = "1001583":
Top_1 <- data.frame(sqldf('select account_id, product_id, shipping_date from New_Data where account_id = "1001583"'))
qplot(Top_1$product_id, Top_1$shipping_date) + geom_point() + stat_smooth(method="lm")
qplot(Top_1$shipping_date, data=Top_1, geom="histogram", binwidth = 1181088)
qplot(Top_1$product_id, data=Top_1, geom="histogram", binwidth = 8)
# Shipping date and products purchased - account_id = "1000316":
Top_2 <- data.frame(sqldf('select account_id, product_id, shipping_date from New_Data where account_id = "1000316"'))
qplot(Top_2$product_id, Top_2$shipping_date) + geom_point() + stat_smooth(method="lm")
qplot(Top_2$shipping_date, data=Top_2, geom="histogram", binwidth = 13461120)
qplot(Top_2$product_id, data=Top_2, geom="histogram", binwidth = 10)
# Shipping date and products purchased - account_id = "1000366":
Top_3 <- data.frame(sqldf('select account_id, product_id, shipping_date from New_Data where account_id = "1000366"'))
qplot(Top_3$product_id, Top_3$shipping_date) + geom_point() + stat_smooth(method="lm")
qplot(Top_3$shipping_date, data=Top_3, geom="histogram", binwidth = 9760320)
qplot(Top_3$product_id, data=Top_3, geom="histogram", binwidth = 10)
# Shipping date and products purchased - account_id = "1000823":
Top_4 <- data.frame(sqldf('select account_id, product_id, shipping_date from New_Data where account_id = "1000823"'))
qplot(Top_4$product_id, Top_4$shipping_date) + geom_point() + stat_smooth(method="lm")
qplot(Top_4$shipping_date, data=Top_4, geom="histogram", binwidth = 8634240)
qplot(Top_4$product_id, data=Top_4, geom="histogram", binwidth = 12)
# Shipping date and products purchased - account_id = "1001501":
Top_5 <- data.frame(sqldf('select account_id, product_id, shipping_date from New_Data where account_id = "1001501"'))
qplot(Top_5$product_id, Top_5$shipping_date) + geom_point() + stat_smooth(method="lm")
qplot(Top_5$shipping_date, data=Top_5, geom="histogram", binwidth = 8118720)
qplot(Top_5$product_id, data=Top_5, geom="histogram", binwidth = 9)