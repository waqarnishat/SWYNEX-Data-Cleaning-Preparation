library(stringr)
library(skimr)
library(readxl)
library(janitor)
library(lubridate)
library(tibble)
library(tidyr)
library(dplyr)
## loaded required libraries for Data cleaning
df<-read.csv("D:/Internship projects/Swynex technologies/customer_transactions_raw.csv") ## importing raw dataset
view(df)           ## viewing and loading dataset
dim(df)  ## will display number of records and variables
colnames(df)  ##will display all variable names in the dataset
head(df)  ## preview 1st five records
tail(df)  ## preview last five records
str(df)   ## will display the whole structure like variable names, their types & their few values

## handling duplicates

sum(duplicated(df)) ## will tell you total number of records that are 100% duplicate of any other records

## before handling of missing values and outliers it is important to deal with duplicates so it maynot affect the statistics
cdf<-distinct(df)  ## it will remove the duplicate records and save it in another variable
cdf
## it deleted 1000 records
sum(duplicated(cdf))
## now dealing with inconsistent data

## as from datatype we can see that order_date and shipping_date have invalid datatype , so 1st we will deal with it
unique(cdf$Order_Date)
date_col<-trimws(as.character(cdf$Order_Date))
converted_dates<-as.Date(
  parse_date_time(
    date_col,
    orders=c("d-b-y","d-b-Y","dmy","mdy","ymd"),
    quiet = TRUE
  )
)
cdf$Order_Date<-converted_dates
mode_date<-names(
  sort(table(cdf$Order_Date),decreasing = TRUE)
)
mode_date
cdf$Order_Date[is.na(cdf$Order_Date)]<-as.Date(mode_date)
sum(is.na(cdf$Order_Date))
table(cdf$Order_Date)
mode_date
class(cdf$Order_Date) 

## datatype successfully changes to date format and type
str(cdf)    ## again checking datatypes
cdf$Order_date<-NULL
## for displaying classified summary of numeric and character variables

skimr::skim(cdf)
## it will give unique names used in string columns, number of missing values and other summary of numeric column

colSums(is.na(cdf))  ## will tell you number of missing values in each columns

## as we can see that there are 1079 and 1052 values missing in Quantity and Unit_Price columns so dropping those records would not be a good technique so we wil try to use alternate best method

## imputation of mean in numeric column(Quantity)
cdf$Quantity[is.na(cdf$Quantity)]<-mean(cdf$Quantity,na.rm=TRUE)  ## it will impute mean in missing cells
cdf$Unit_Price[is.na(cdf$Unit_Price)]<-mean(cdf$Unit_Price,na.rm=TRUE)
cdf$Unit_Price[is.na(cdf$Unit_Price)]
cdf$Quantity[is.na(cdf$Quantity)]

colSums(is.na(cdf)) ## for checking missing values in profit column
## now you can see that there are no missing values now 

## handling outliers now
numeric_data<-cdf[sapply(cdf, is.numeric)]  ## it will display numerical columns 
names(numeric_data)

new<-lapply(numeric_data,function(x){
  Q1<-quantile(x,0.25,na.rm=TRUE)
  Q3<-quantile(x,0.75,na.rm=TRUE)
  IQR_value<-IQR(x,na.rm=TRUE)
  lower=Q1-1.5*IQR_value
  upper=Q3+1.5*IQR_value
  sum(x<lower|x>upper,na.rm = TRUE)
})   ## it will display  number of outliers in each columns that are flagged as an outlier by RStudio
new
outlier_summary<-data.frame(
  variable=names(new),
  outliers=unlist(new)
)
outlier_summary

write.csv(cdf,"D:/Internship projects/Swynex technologies/Cleaned Data.csv",row.names = FALSE)

