
###  نصب و بارگذاری پکیج ها
######################################################
install.packages("quantmod")
install.packages("PerformanceAnalytics")
install.packages("quantreg")
install.packages("brms")
install.packages("cmdstanr")
install.packages("shiny")
install.packages("igraph")
install.packages("DT")
install.packages("stringi")
install.packages("rstanarm")



library(quantmod)
library(PerformanceAnalytics)
library(quantreg)
library(brms)
library(dplyr)
library(shiny)
library(igraph)
library(DT)
library(stringi)
library(rstanarm)



######################################################
###   S&P500  داده مبنا
######################################################
getSymbols("^GSPC", from = "2021-01-01", to = "2025-01-01", src = "yahoo")
returnsSP <- dailyReturn(Ad(GSPC), type = "log")
returnsSP <- na.omit(returnsSP)


######################################################
### NVDA
######################################################
getSymbols("NVDA", from = "2021-01-01", to = "2025-01-01", src = "yahoo")
returnsNVDA <- dailyReturn(Ad(NVDA), type = "log")
returnsNVDA <- na.omit(returnsNVDA)

dev.new()
par(mfrow = c(2, 1), mar = c(4,4,2,1))
plot(Ad(NVDA), main = "NVDA Adjusted Close Price", col = "blue", ylab = "Price (USD)")
plot(returnsNVDA, main = "NVDA Daily Log Returns", col = "darkgreen", ylab = "Log Return")

combined <- merge(returnsSP, returnsNVDA, join = "inner")
colnames(combined) <- c("SP500","NVDA")

n <- nrow(combined)
train_size <- floor(0.8*n)
train_data <- combined[1:train_size,]
test_data  <- combined[(train_size+1):n,]
model <- lm(NVDA ~ SP500, data = as.data.frame(train_data))
test_df <- as.data.frame(test_data)
test_df$Predicted1 <- predict(model, newdata=test_df)
mse <- mean((test_df$NVDA - test_df$Predicted1)^2)
cat("NVDA Linear Regression MSE:", round(mse,8), "\n")

qr_model <- rq(NVDA ~ SP500, tau=0.5, data=as.data.frame(train_data))
test_df$Predicted2 <- predict(qr_model, newdata=test_df)
mse_qr <- mean((test_df$NVDA - test_df$Predicted2)^2)
cat("NVDA Quantile Regression MSE:", round(mse_qr,8), "\n")

model <- stan_glm(NVDA ~ SP500, data=as.data.frame(train_data))
preds <- predict(model, newdata=as.data.frame(test_data))
cat("NVDA Bayesian Regression MSE:", mean((test_data$NVDA - preds)^2), "\n")


######################################################
### MSFT
######################################################
getSymbols("MSFT", from="2021-01-01", to="2025-01-01", src="yahoo")
returnsMSFT <- dailyReturn(Ad(MSFT), type="log")
returnsMSFT <- na.omit(returnsMSFT)

dev.new()
par(mfrow=c(2,1), mar=c(4,4,2,1))
plot(Ad(MSFT), main="MSFT Adjusted Close Price", col="blue", ylab="Price (USD)")
plot(returnsMSFT, main="MSFT Daily Log Returns", col="darkgreen", ylab="Log Return")

combined <- merge(returnsSP, returnsMSFT, join="inner")
colnames(combined) <- c("SP500","MSFT")
n <- nrow(combined)
train_size <- floor(0.8*n)
train_data <- combined[1:train_size,]
test_data  <- combined[(train_size+1):n,]

model <- lm(MSFT ~ SP500, data=as.data.frame(train_data))
test_df <- as.data.frame(test_data)
test_df$Predicted1 <- predict(model, newdata=test_df)
mse <- mean((test_df$MSFT - test_df$Predicted1)^2)
cat("MSFT Linear Regression MSE:", round(mse,8), "\n")

qr_model <- rq(MSFT ~ SP500, tau=0.5, data=as.data.frame(train_data))
test_df$Predicted2 <- predict(qr_model, newdata=test_df)
mse_qr <- mean((test_df$MSFT - test_df$Predicted2)^2)
cat("MSFT Quantile Regression MSE:", round(mse_qr,8), "\n")

model <- stan_glm(MSFT ~ SP500, data=as.data.frame(train_data))
preds <- predict(model, newdata=as.data.frame(test_data))
cat("MSFT Bayesian Regression MSE:", mean((test_data$MSFT - preds)^2), "\n")


######################################################
### AAPL
######################################################
getSymbols("AAPL", from="2021-01-01", to="2025-01-01", src="yahoo")
returnsAAPL <- dailyReturn(Ad(AAPL), type="log")
returnsAAPL <- na.omit(returnsAAPL)

dev.new()
par(mfrow=c(2,1), mar=c(4,4,2,1))
plot(Ad(AAPL), main="AAPL Adjusted Close Price", col="blue", ylab="Price (USD)")
plot(returnsAAPL, main="AAPL Daily Log Returns", col="darkgreen", ylab="Log Return")

combined <- merge(returnsSP, returnsAAPL, join="inner")
colnames(combined) <- c("SP500","AAPL")
n <- nrow(combined)
train_size <- floor(0.8*n)
train_data <- combined[1:train_size,]
test_data  <- combined[(train_size+1):n,]

model <- lm(AAPL ~ SP500, data=as.data.frame(train_data))
test_df <- as.data.frame(test_data)
test_df$Predicted1 <- predict(model, newdata=test_df)
mse <- mean((test_df$AAPL - test_df$Predicted1)^2)
cat("AAPL Linear Regression MSE:", round(mse,8), "\n")

qr_model <- rq(AAPL ~ SP500, tau=0.5, data=as.data.frame(train_data))
test_df$Predicted2 <- predict(qr_model, newdata=test_df)
mse_qr <- mean((test_df$AAPL - test_df$Predicted2)^2)
cat("AAPL Quantile Regression MSE:", round(mse_qr,8), "\n")

model <- stan_glm(AAPL ~ SP500, data=as.data.frame(train_data))
preds <- predict(model, newdata=as.data.frame(test_data))
cat("AAPL Bayesian Regression MSE:", mean((test_data$AAPL - preds)^2), "\n")


######################################################
### AMZN
######################################################
getSymbols("AMZN", from="2021-01-01", to="2025-01-01", src="yahoo")
returnsAMZN <- dailyReturn(Ad(AMZN), type="log")
returnsAMZN <- na.omit(returnsAMZN)

dev.new()
par(mfrow=c(2,1), mar=c(4,4,2,1))
plot(Ad(AMZN), main="AMZN Adjusted Close Price", col="blue", ylab="Price (USD)")
plot(returnsAMZN, main="AMZN Daily Log Returns", col="darkgreen", ylab="Log Return")

combined <- merge(returnsSP, returnsAMZN, join="inner")
colnames(combined) <- c("SP500","AMZN")
n <- nrow(combined)
train_size <- floor(0.8*n)
train_data <- combined[1:train_size,]
test_data  <- combined[(train_size+1):n,]

model <- lm(AMZN ~ SP500, data=as.data.frame(train_data))
test_df <- as.data.frame(test_data)
test_df$Predicted1 <- predict(model, newdata=test_df)
mse <- mean((test_df$AMZN - test_df$Predicted1)^2)
cat("AMZN Linear Regression MSE:", round(mse,8), "\n")

qr_model <- rq(AMZN ~ SP500, tau=0.5, data=as.data.frame(train_data))
test_df$Predicted2 <- predict(qr_model, newdata=test_df)
mse_qr <- mean((test_df$AMZN - test_df$Predicted2)^2)
cat("AMZN Quantile Regression MSE:", round(mse_qr,8), "\n")

model <- stan_glm(AMZN ~ SP500, data=as.data.frame(train_data))
preds <- predict(model, newdata=as.data.frame(test_data))
cat("AMZN Bayesian Regression MSE:", mean((test_data$AMZN - preds)^2), "\n")


######################################################
### META
######################################################
getSymbols("META", from="2021-01-01", to="2025-01-01", src="yahoo")
returnsMETA <- dailyReturn(Ad(META), type="log")
returnsMETA <- na.omit(returnsMETA)

dev.new()
par(mfrow=c(2,1), mar=c(4,4,2,1))
plot(Ad(META), main="META Adjusted Close Price", col="blue", ylab="Price (USD)")
plot(returnsMETA, main="META Daily Log Returns", col="darkgreen", ylab="Log Return")

combined <- merge(returnsSP, returnsMETA, join="inner")
colnames(combined) <- c("SP500","META")
n <- nrow(combined)
train_size <- floor(0.8*n)
train_data <- combined[1:train_size,]
test_data  <- combined[(train_size+1):n,]

model <- lm(META ~ SP500, data=as.data.frame(train_data))
test_df <- as.data.frame(test_data)
test_df$Predicted1 <- predict(model, newdata=test_df)
mse <- mean((test_df$META - test_df$Predicted1)^2)
cat("META Linear Regression MSE:", round(mse,8), "\n")

qr_model <- rq(META ~ SP500, tau=0.5, data=as.data.frame(train_data))
test_df$Predicted2 <- predict(qr_model, newdata=test_df)
mse_qr <- mean((test_df$META - test_df$Predicted2)^2)
cat("META Quantile Regression MSE:", round(mse_qr,8), "\n")

model <- stan_glm(META ~ SP500, data=as.data.frame(train_data))
preds <- predict(model, newdata=as.data.frame(test_data))
cat("META Bayesian Regression MSE:", mean((test_data$META - preds)^2), "\n")


######################################################
### BRK-B
######################################################
getSymbols("BRK-B", from="2021-01-01", to="2025-01-01", src="yahoo")
returnsBRKB <- dailyReturn(Ad(`BRK-B`), type="log")
returnsBRKB <- na.omit(returnsBRKB)

dev.new()
par(mfrow=c(2,1), mar=c(4,4,2,1))
plot(Ad(`BRK-B`), main="BRK-B Adjusted Close Price", col="blue", ylab="Price (USD)")
plot(returnsBRKB, main="BRK-B Daily Log Returns", col="darkgreen", ylab="Log Return")

combined <- merge(returnsSP, returnsBRKB, join="inner")
colnames(combined) <- c("SP500","BRKB")
n <- nrow(combined)
train_size <- floor(0.8*n)
train_data <- combined[1:train_size,]
test_data  <- combined[(train_size+1):n,]

model <- lm(BRKB ~ SP500, data=as.data.frame(train_data))
test_df <- as.data.frame(test_data)
test_df$Predicted1 <- predict(model, newdata=test_df)
mse <- mean((test_df$BRKB - test_df$Predicted1)^2)
cat("BRK-B Linear Regression MSE:", round(mse,8), "\n")

qr_model <- rq(BRKB ~ SP500, tau=0.5, data=as.data.frame(train_data))
test_df$Predicted2 <- predict(qr_model, newdata=test_df)
mse_qr <- mean((test_df$BRKB - test_df$Predicted2)^2)
cat("BRK-B Quantile Regression MSE:", round(mse_qr,8), "\n")

model <- stan_glm(BRKB ~ SP500, data=as.data.frame(train_data))
preds <- predict(model, newdata=as.data.frame(test_data))
cat("BRK-B Bayesian Regression MSE:", mean((test_data$BRKB - preds)^2), "\n")


######################################################
### TSLA
######################################################
getSymbols("TSLA", from="2021-01-01", to="2025-01-01", src="yahoo")
returnsTSLA <- dailyReturn(Ad(TSLA), type="log")
returnsTSLA <- na.omit(returnsTSLA)

dev.new()
par(mfrow=c(2,1), mar=c(4,4,2,1))
plot(Ad(TSLA), main="TSLA Adjusted Close Price", col="blue", ylab="Price (USD)")
plot(returnsTSLA, main="TSLA Daily Log Returns", col="darkgreen", ylab="Log Return")

combined <- merge(returnsSP, returnsTSLA, join="inner")
colnames(combined) <- c("SP500","TSLA")
n <- nrow(combined)
train_size <- floor(0.8*n)
train_data <- combined[1:train_size,]
test_data  <- combined[(train_size+1):n,]

model <- lm(TSLA ~ SP500, data=as.data.frame(train_data))
test_df <- as.data.frame(test_data)
test_df$Predicted1 <- predict(model, newdata=test_df)
mse <- mean((test_df$TSLA - test_df$Predicted1)^2)
cat("TSLA Linear Regression MSE:", round(mse,8), "\n")

qr_model <- rq(TSLA ~ SP500, tau=0.5, data=as.data.frame(train_data))
test_df$Predicted2 <- predict(qr_model, newdata=test_df)
mse_qr <- mean((test_df$TSLA - test_df$Predicted2)^2)
cat("TSLA Quantile Regression MSE:", round(mse_qr,8), "\n")

model <- stan_glm(TSLA ~ SP500, data=as.data.frame(train_data))
preds <- predict(model, newdata=as.data.frame(test_data))
cat("TSLA Bayesian Regression MSE:", mean((test_data$TSLA - preds)^2), "\n")


######################################################
### UNH
######################################################
getSymbols("UNH", from="2021-01-01", to="2025-01-01", src="yahoo")
returnsUNH <- dailyReturn(Ad(UNH), type="log")
returnsUNH <- na.omit(returnsUNH)

dev.new()
par(mfrow=c(2,1), mar=c(4,4,2,1))
plot(Ad(UNH), main="UNH Adjusted Close Price", col="blue", ylab="Price (USD)")
plot(returnsUNH, main="UNH Daily Log Returns", col="darkgreen", ylab="Log Return")

combined <- merge(returnsSP, returnsUNH, join="inner")
colnames(combined) <- c("SP500","UNH")
n <- nrow(combined)
train_size <- floor(0.8*n)
train_data <- combined[1:train_size,]
test_data  <- combined[(train_size+1):n,]

model <- lm(UNH ~ SP500, data=as.data.frame(train_data))
test_df <- as.data.frame(test_data)
test_df$Predicted1 <- predict(model, newdata=test_df)
mse <- mean((test_df$UNH - test_df$Predicted1)^2)
cat("UNH Linear Regression MSE:", round(mse,8), "\n")

qr_model <- rq(UNH ~ SP500, tau=0.5, data=as.data.frame(train_data))
test_df$Predicted2 <- predict(qr_model, newdata=test_df)
mse_qr <- mean((test_df$UNH - test_df$Predicted2)^2)
cat("UNH Quantile Regression MSE:", round(mse_qr,8), "\n")

model <- stan_glm(UNH ~ SP500, data=as.data.frame(train_data))
preds <- predict(model, newdata=as.data.frame(test_data))
cat("UNH Bayesian Regression MSE:", mean((test_data$UNH - preds)^2), "\n")








######################################################
### BTC داده مبنا
######################################################
getSymbols("BTC-USD", from = "2021-01-01", to = "2025-01-01", src = "yahoo")
returnsBTC <- dailyReturn(Ad(`BTC-USD`), type = "log")
returnsBTC <- na.omit(returnsBTC)
head(returnsBTC)




######################################################
### ETH
######################################################
getSymbols("ETH", from = "2021-01-01", to = "2025-01-01", src = "yahoo")
returnsETH <- dailyReturn(Ad(ETH), type = "log")
returnsETH <- na.omit(returnsETH)
head(returnsETH)

dev.new()
par(mfrow = c(2, 1), mar = c(4,4,2,1))
plot(Ad(ETH), main = "ETH Adjusted Close Price", col = "blue", ylab = "Price (USD)")
plot(returnsETH, main = "ETH Daily Log Returns", col = "darkgreen", ylab = "Log Return")

combined <- merge(returnsBTC, returnsETH, join = "inner")
colnames(combined) <- c("BTC","ETH")

n <- nrow(combined)
train_size <- floor(0.8*n)
train_data <- combined[1:train_size,]
test_data  <- combined[(train_size+1):n,]
model <- lm(ETH ~ BTC, data = as.data.frame(train_data))
test_df <- as.data.frame(test_data)
test_df$Predicted1 <- predict(model, newdata=test_df)
mse <- mean((test_df$ETH - test_df$Predicted1)^2)
cat("ETH Linear Regression MSE:", round(mse,8), "\n")

qr_model <- rq(ETH ~ BTC, tau=0.5, data=as.data.frame(train_data))
test_df$Predicted2 <- predict(qr_model, newdata=test_df)
mse_qr <- mean((test_df$ETH - test_df$Predicted2)^2)
cat("ETH Quantile Regression MSE:", round(mse_qr,8), "\n")

model <- stan_glm(ETH ~ BTC, data=as.data.frame(train_data))
preds <- predict(model, newdata=as.data.frame(test_data))
cat("ETH Bayesian Regression MSE:", mean((test_data$ETH - preds)^2), "\n")




### BNB
######################################################
# Download BNB data
getSymbols("BNB-USD", 
           from = "2021-01-01", 
           to = "2025-01-01", 
           src = "yahoo",
           auto.assign = TRUE)

# CORRECTED: Use the object directly, not a string
returnsBNB <- dailyReturn(Ad(`BNB-USD`), type = "log")
returnsBNB <- na.omit(returnsBNB)

dev.new()
par(mfrow = c(2, 1), mar = c(4,4,2,1))
plot(Ad(`BNB-USD`), main = "BNB Adjusted Close Price", col = "blue", ylab = "Price (USD)")
plot(returnsBNB, main = "BNB Daily Log Returns", col = "darkgreen", ylab = "Log Return")

combined <- merge(returnsBTC, returnsBNB, join = "inner")
colnames(combined) <- c("BTC","BNB")

na.omit(combined)
n <- nrow(combined)
train_size <- floor(0.8*n)
train_data <- combined[1:train_size,]
length(train_data$BTC)
length(train_data$BNB)
test_data  <- combined[(train_size+1):n,]
model <- lm(BNB ~ BTC, data = as.data.frame(train_data))
test_df <- as.data.frame(test_data)
test_df$Predicted1 <- predict(model, newdata=test_df)
mse <- mean((test_df$BNB - test_df$Predicted1)^2)
cat("BNB Linear Regression MSE:", round(mse,8), "\n")

qr_model <- rq(BNB ~ BTC, tau=0.5, data=as.data.frame(train_data))
test_df$Predicted2 <- predict(qr_model, newdata=test_df)
mse_qr <- mean((test_df$BNB - test_df$Predicted2)^2)
cat("BNB Quantile Regression MSE:", round(mse_qr,8), "\n")

model <- stan_glm(BNB ~ BTC, data=as.data.frame(train_data))
preds <- predict(model, newdata=as.data.frame(test_data))
cat("BNB Bayesian Regression MSE:", mean((test_data$BNB - preds)^2), "\n")



### USDT-USD
######################################################
# Download USDT data
getSymbols("USDT-USD", 
           from = "2021-01-01", 
           to = "2025-01-01", 
           src = "yahoo",
           auto.assign = TRUE)

# CORRECTED: Use the object directly, not a string
returnsUSDT <- dailyReturn(Ad(`USDT-USD`), type = "log")
returnsUSDT <- na.omit(returnsUSDT)

dev.new()
par(mfrow = c(2, 1), mar = c(4,4,2,1))
plot(Ad(`USDT-USD`), main = "USDT Adjusted Close Price", col = "blue", ylab = "Price (USD)")
plot(returnsUSDT, main = "USDT Daily Log Returns", col = "darkgreen", ylab = "Log Return")

combined <- merge(returnsBTC, returnsUSDT, join = "inner")
colnames(combined) <- c("BTC","USDT")

na.omit(combined)
n <- nrow(combined)
train_size <- floor(0.8*n)
train_data <- combined[1:train_size,]
length(train_data$BTC)
length(train_data$USDT)
test_data  <- combined[(train_size+1):n,]
model <- lm(USDT ~ BTC, data = as.data.frame(train_data))
test_df <- as.data.frame(test_data)
test_df$Predicted1 <- predict(model, newdata=test_df)
mse <- mean((test_df$USDT - test_df$Predicted1)^2)
cat("USDT Linear Regression MSE:", round(mse,8), "\n")

qr_model <- rq(USDT ~ BTC, tau=0.5, data=as.data.frame(train_data))
test_df$Predicted2 <- predict(qr_model, newdata=test_df)
mse_qr <- mean((test_df$USDT - test_df$Predicted2)^2)
cat("USDT Quantile Regression MSE:", round(mse_qr,8), "\n")

model <- stan_glm(USDT ~ BTC, data=as.data.frame(train_data))
preds <- predict(model, newdata=as.data.frame(test_data))
cat("USDT Bayesian Regression MSE:", mean((test_data$USDT - preds)^2), "\n")







