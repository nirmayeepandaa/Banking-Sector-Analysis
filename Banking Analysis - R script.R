library(dplyr)
library(ggplot2)
library(forecast)
library(tseries)
library(tidyverse)
library(readxl)
library(ggthemes)
library(scales)

data <- read_xlsx("Bankingdata1.xlsx",skip=3)
View(data)
head(data)
str(data)

data <- data %>% rename(
  CD_Ratio= `C-D Ratio`,
  Repo_Rate=`Repo Rate`
)
data <- na.omit(data)

#PART A: DATA SUMMARY
#This section provides a summary of the key variables including descriptive statistics and visualization of their trends over time.
##Descriptive Statistics

###Summary Statistics
Summary_stats <- data %>% select(Credit,Deposit,CD_Ratio,Repo_Rate) %>% summary()
Summary_stats

###Standard Deviation
sd(data$Credit)
sd(data$Deposit)
sd(data$CD_Ratio)
sd(data$Repo_Rate)

##TIME SERIES-I
ggplot(data,aes(x=Year)) +
  ##DEPOSIT LINE
  geom_line(aes(y=Deposit,color="Deposit"),size=2.5) +
  geom_point(aes(y=Deposit,color="Deposit"),size=4) +  
  ##CREDIT LINE
  geom_line(aes(y=Credit,color="Credit"),size=1.5) +
  geom_point(aes(y=Credit,color="Credit"),size=3) +
  ##FORMAT AXIS & Color
  scale_y_continuous(labels = comma)+
  scale_color_manual(values=c("Deposit"="steelblue","Credit"="darkblue"))+
  ##LABELS
  labs(title="Credit & Deposit trend of SCB in India (2016-24)", 
       x="Year",
       y="Amount(in Rs. Crore)",
       caption="[Source:Data Compiled from Economic Survey Reports]",
       color="Series")+
  theme_minimal()+
  theme(
    plot.title = element_text(hjust=0.5,size=16,face="bold"),
    plot.caption = element_text(hjust=0,face="italic",size=10),
    axis.title =element_text(size=12,face="bold")
  )

##TIME SERIES-II
ggplot(data,aes(x=Year)) +
  ##CDR
  geom_line(aes(y=CD_Ratio,color="CD_Ratio"),size=1) +
  geom_point(aes(y=CD_Ratio,color="CD_Ratio"),size=3) +  
  ##RR
  geom_line(aes(y=Repo_Rate*10,color="Repo_Rate"),size=1.5,linetype = "dashed") +
  geom_point(aes(y=Repo_Rate*10,color="Repo_Rate"),size=3,shape=17) +
  ##FORMAT AXIS & Color
  scale_y_continuous(
    name = "Credit–Deposit Ratio (%)",
    sec.axis = sec_axis(~./10, name = "Repo Rate (%)")
  ) +
  ##LABELS
  labs(title="CDR vs RR in India (2016-24)", 
       x="Year",
       y="Amount(in Rs. Crore)",
       caption="[Source:Data Compiled from Economic Survey Reports]")+
  theme_minimal()+
  theme(
    plot.title = element_text(hjust=0.5,size=16,face="bold"),
    plot.caption = element_text(hjust=0,face="italic",size=10),
    axis.title =element_text(size=12,face="bold")
  )

#PART B: ECONOMETRIC MODEL

# Step 1: Convert data to time series objects
# This tells R that your data has a specific time sequence (yearly).
repo_rate_ts <- ts(data$Repo_Rate, start = 2016,frequency=1)
c_ts <- ts(data$Credit, start=2016)
repo_rate_ts
c_ts

# Step 2: Check for stationarity and autocorrelation
# We use the ADF test to see if the series is stationary.
# We want a p-value < 0.05 to show stationarity.
adf.test(c_ts)
adf.test(repo_rate_ts)

##As the data is non stationary - Taking the first difference
diff_repo_rate_ts <- diff(repo_rate_ts,differences=1)
diff_repo_rate_ts
diff_credit_ts <- diff(c_ts,differences=1)
diff_credit_ts
## Rerun ADF test
adf.test(diff_repo_rate_ts)
adf.test(diff_credit_ts)
##repo rate is now stationary whereas credit is still non-stationary taking second difference
diff2_c <- diff(c_ts,difference=2)
adf.test(diff2_c)
##Now both the variables are stationary

# Step 3: Check for autocorrelation
acf(diff2_c,main="ACF of second differenced credit")
pacf(diff2_c,main="PACF of second differenced credit")

acf(diff_repo_rate_ts ,main="ACF of differenced repo rate")
pacf(diff_repo_rate_ts, main= "PACF of differenced repo rate")

# Step 4 : Estimating the optimal ARIMA model
AM_credit <- auto.arima(c_ts)
summary(AM_credit)
AM_RR <- auto.arima(repo_rate_ts)
summary(AM_RR)

# Step 5: Forecasting
credit_forecast <- forecast(AM_credit,h=2)
credit_forecast
autoplot(credit_forecast)+
  labs(title="Credit Forecast of Scheduled Commercial Banks", 
       x= "Year", 
       y= "Credit (in Rs Crore)")+
  scale_y_continuous(labels = comma)+
  theme_minimal()+
  theme(
    plot.title = element_text(hjust=0.5,size=16,face="bold"),
    plot.caption = element_text(hjust=0,face="italic",size=10),
    axis.title =element_text(size=12,face="bold")
  )
repo_forecast <- forecast(AM_RR,h=2)
repo_forecast
autoplot(repo_forecast)+
  labs(title="Repo Rate Forecast", 
       x= "Year", 
       y= "Repo rate (%)")+
  theme_minimal()+
  theme(
    plot.title = element_text(hjust=0.5,size=16,face="bold"),
    plot.caption = element_text(hjust=0,face="italic",size=10),
    axis.title =element_text(size=12,face="bold")
  )