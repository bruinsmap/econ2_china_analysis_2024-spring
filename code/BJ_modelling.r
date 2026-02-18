rm(list=ls())
if (!require("rstudioapi", character.only = TRUE)) {install.packages("rstudioapi")}
library(rstudioapi)
library(ggplot2)
library(forecast)
library(lmtest)
library(aTSA)
library(readxl)
setwd(dirname(getActiveDocumentContext()$path))
getwd()

####  Groupwork: China BJ modelling  ####

china <- read_excel("../data/econometrics_gw_data.xlsx", sheet = "from 1950")


china$co2 <- as.numeric(china$co2)
china$gdp_per_capita <- as.numeric(china$gdp_per_capita)
co2 <- as.ts(china$co2)
gdp <- as.ts(china$gdp_per_capita)
population <- as.ts(china$population)
china$co2_per_capita <- china$co2/china$population


#plotting


ggplot(china, aes(x=year, y=co2_per_capita)) + geom_line()
ggsave("../outputs/figures/boxjenkins/BJ_co2_per_capita_ggplot.png")

#exponential increase

ggplot(china, aes(x=year, y=gdp_per_capita)) + geom_line()
ggsave("../outputs/figures/boxjenkins/BJ_gdp_per_capita_ggplot.png")

#exponential increase


ggplot(china, aes(x=year, y=population)) + geom_line()
ggsave("../outputs/figures/boxjenkins/BJ_population_ggplot.png")
#close to linear, but definitely not exponential



#test if they are unit root

aTSA::adf.test(china$co2_per_capita)
#H0: it is unit root
#H1: (trend)stationary
#for all three versions the p-values are high, so fail to reject H0 --> it is unit root
aTSA::adf.test(gdp)
#high p-values --> fail to reject H0, thus unit root
aTSA::adf.test(population)
#high p-values --> fail to reject H0, so it is unit root

#### CO2
#make co2 stationary: take the first difference of the ts (the first value is NA)
d_co2 <- diff(china$co2_per_capita)[-1]
#check it
png("../outputs/figures/boxjenkins/BJ_d_co2_ts.png")
plot.ts(d_co2)
dev.off()
# the variance is not time-invariant: it is increasing in time
#so taking the first difference is not a satisfactory solution

#the exponential increase in the unit root process might suggest that it is a geometric process
#so take the log-difference
ld_co2 <- diff(log(china$co2_per_capita))[-1]
png("../outputs/figures/boxjenkins/BJ_ld_co2_ts.png")
plot.ts(ld_co2)
dev.off()
#it seem stationary: the expected value and the variance is time-invariant and it deviates around the expected value

#arma modelling
png("../outputs/figures/boxjenkins/BJ_ld_co2_acf.png")
acf(ld_co2, main = "ACF")
dev.off()
#2 lags are significant --> MA(1)
png("../outputs/figures/boxjenkins/BJ_ld_co2_pacf.png")
pacf(ld_co2, main = "PACF")
dev.off()
#AR(1)
#possible models: AR(1), MA(1), ARMA(1,1)


#start with AR(1)
ar1 <- Arima(log(china$co2_per_capita), order = c(1,1,0), include.constant = T)
ar1
#ld_Y(t)=0.0575+0.4639*ld_Y(t-1)+u(t)

bgtest(ar1$residuals ~1, order = 10)
#fail to reject H0, so the error term is WN
#MA(1)
ma1 <- Arima(log(china$co2_per_capita), order = c(0,1,1), include.constant = T)
ma1
#ld_Y(t)=0.0562+0.4245*u(t-1)+u(t)
bgtest(ma1$residuals ~1, order = 10)
#fail to reject H0, so the error term is WN
#ARMA(1,1)
arma11 <- Arima(log(china$co2_per_capita), order = c(1,1,1), include.constant = T)
arma11
#ld_Y(t)=0.0570+0.3017*ld_Y(t-1)+0.2212*u(t-1)+u(t)
bgtest(arma11$residuals ~1, order = 10)
#fail to reject H0, so the error term is WN
AIC(ar1,ma1,arma11)
BIC(ar1,ma1,arma11)
#both suggest AR(1) to be the best

### GDP
#make GDP per capita stationary: take the first difference of the ts (the first value is NA)
d_gdp <- diff(gdp)[-1]
#check it
png("../outputs/figures/boxjenkins/BJ_d_gdp_ts.png")
plot.ts(d_gdp)
dev.off()
# the variance is not time-invariant: it is increasing in time
#so taking the first difference is not a satisfactory solution
#the exponential increase in the unit root process might suggest that it is a geometric process
#so take the log-difference
ld_gdp <- diff(log(gdp))[-1]
png("../outputs/figures/boxjenkins/BJ_ld_gdp_ts.png")
plot.ts(ld_gdp)
dev.off()
adf.test(ld_gdp)
#it seem stationary: the expected value and the variance is time-invariant and it deviates around the expected value

#arma modelling
png("../outputs/figures/boxjenkins/BJ_ld_gdp_acf.png")
acf(ld_gdp, main = "ACF")
dev.off()
#2 lags are significant --> MA(1)
png("../outputs/figures/boxjenkins/BJ_ld_gdp_pacf.png")
pacf(ld_gdp, main = "PACF")
dev.off()
#AR(1)
#possible models: AR(1), MA(1), ARMA(1,1)
#AR(1)
gdp_ar1 <- Arima(log(gdp), order = c(1,1,0), include.constant = T)
gdp_ar1
#ld_Y(t)=0.045+0.3518*ld_Y(t-1)+u(t)
bgtest(gdp_ar1$residuals ~1, order = 10)
#fail to reject H0, so the error term is WN
#MA(1)
gdp_ma1 <- Arima(log(gdp), order = c(0,1,1), include.constant = T)
gdp_ma1
#ld_Y(t)=0.0446+0.3039*u(t-1)+u(t)
bgtest(gdp_ma1$residuals ~1, order = 10)
#fail to reject H0, so the error term is WN
#ARMA(1,1)
gdp_arma11 <- Arima(log(gdp), order = c(1,1,1), include.constant = T)
gdp_arma11
#ld_Y(t)=0.0449+0.2939*ld_Y(t-1)+0.0664*u(t-1)+u(t)
bgtest(gdp_arma11$residuals ~1, order = 10)
#fail to reject H0, so the error term is WN
AIC(gdp_ar1,gdp_ma1,gdp_arma11)
BIC(gdp_ar1,gdp_ma1,gdp_arma11)
#both suggest AR(1) to be the best

### POP
#make Population stationary: take the first difference of the ts (the first value is NA)
d_population <- diff(population)[-1]
#check it
png("../outputs/figures/boxjenkins/BJ_d_population_ts.png")
plot.ts(d_population)
dev.off()
#take the log-difference
ld_population <- diff(log(population))[-1]
png("../outputs/figures/boxjenkins/BJ_ld_population_ts.png")
plot.ts(ld_population)
dev.off()
png("../outputs/figures/boxjenkins/BJ_ld_population_acf.png")
acf(ld_population, main = "ACF")
dev.off()
aa <- auto.arima(population, ic = c("aicc", "aic", "bic"), trace =T)
#the acf suggest that taking the log-difference is not a good solution
#autoarima suggest 2 differences, so try that
dd_population <- diff(d_population)[-1]
png("../outputs/figures/boxjenkins/BJ_dd_population_ts.png")
plot.ts(dd_population)
dev.off()
adf.test(dd_population)
#this seems stationary
par(mar=c(3,3,2,2))
png("../outputs/figures/boxjenkins/BJ_dd_population_acf.png")
acf(dd_population, main = "ACF")
dev.off()
#2 lags are significant --> MA(1)
png("../outputs/figures/boxjenkins/BJ_dd_population_pacf.png")
pacf(dd_population, main = "PACF")
dev.off()
#AR(1)
#possible models: AR(1), MA(1), ARMA(1,1)

#start with AR(1)
pop_ar1 <- Arima(population, order = c(1,2,0), include.constant = T)
pop_ar1
#dd_Y(t)=0.6193*dd_Y(t-1)+u(t)
bgtest(pop_ar1$residuals ~1, order = 10)
#reject H0, so the error term is not WN
#MA(1)
pop_ma1 <- Arima(population, order = c(0,2,1), include.constant = T)
pop_ma1
#dd_Y(t)=0.9471*u(t-1)+u(t)
bgtest(pop_ma1$residuals ~1, order = 10)
#fail to reject H0, so the error term is WN
#ARMA(1,1)
pop_arma11 <- Arima(population, order = c(1,2,1), include.constant = T)
pop_arma11
#dd_Y(t)=0.3823*dd_Y(t-1)+0.9223*u(t-1)+u(t)
bgtest(pop_arma11$residuals ~1, order = 10)
#fail to reject H0, so the error term is WN
AIC(pop_ma1,pop_arma11)
BIC(pop_ma1,pop_arma11)
#ARMA(1,1) seems better
pop_arma02 <- Arima(population, order = c(0,2,2), include.constant = T)
pop_arma02



