library(lmtest)
library(fBasics)

######Importing data#######
data <- read.csv(file.choose(),header=TRUE)
data


attach(data)

######Descriptive Statistics#######

Infl <- data$Inflation ###Extract inflatiobn from data
Exc <- data$Exchange.rate ###Extract exchange rate from data

basicStats(Infl)
basicStats(Exc)


######Coverting variables#######
data$Moneysupply <- as.numeric(gsub(",", "", data$Moneysupply))
data$Tradebal <- as.numeric(gsub(",", "", data$Tradebal))

######Correlation between Exchange rate and the independent variables#######
cor(Exchange.rate,Inflation)
cor(Exchange.rate,FDI)
cor(Exchange.rate,data$Moneysupply)
cor(Exchange.rate,data$Tradebal)
cor(Exchange.rate,GDP)
cor(Exchange.rate,UnemploymenT)
cor(Exchange.rate,Debt)
cor(Exchange.rate,Oilprices)
cor(Exchange.rate,GoldPrices)


######Fitting the model#######
model= lm(Exchange.rate~Inflation+FDI+data$Moneysupply+data$Tradebal+GDP+UnemploymenT+Debt+Oilprices+GoldPrices, data=data)
summary(model)


######Model diagnostics#######
library(car) ###load car package

vif(model)  ###Multicolinearity diagnosis
durbinWatsonTest(model) ###Serial correlation diagnosis
