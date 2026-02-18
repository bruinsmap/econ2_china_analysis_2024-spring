rm(list=ls())
if (!require("rstudioapi", character.only = TRUE)) {install.packages("rstudioapi")}
library("rstudioapi")
setwd(dirname(getActiveDocumentContext()$path))
getwd()

####  China analysis  ####
library(readxl)
library(tseries)
library(forecast)
library(lmtest)
library(vars)
library(lattice)
library(urca)
library(aod)
library(extrafont)
library(ggplot2)
china <- read_excel("../data/econometrics_gw_data.xlsx", sheet = "from 1950")
china$co2 <- as.numeric(china$co2)
china$gdp_per_capita <- as.numeric(china$gdp_per_capita)
china$co2_per_capita <- china$co2/china$population

china_ts <- ts(china, start = 1950, frequency = 1)
#the fourth variable is a dummy
png("../outputs/figures/var/VAR_china_ts_exploratory.png")
plot.ts(china_ts[,2:4])
dev.off()
#they seem unit root and there is positive relation among them
coal_dummy <- data.frame(ts(china$coal_dummy[4:length(china$coal_dummy)],))

#make them stationary: with lag=1 it omits the NA
china_ts_diff <- diff(china_ts[,c(3,4,6)], differences = 3, lag = 1)
china_ts_diff <- as.data.frame(china_ts_diff)
adf.test(china_ts_diff$co2_per_capita)
adf.test(china_ts_diff$gdp_per_capita)
adf.test(china_ts_diff$population)
lapply(china_ts_diff, function(x){adf.test(x)})
#with p=3 the population is still not stationary

varlag <- VARselect(china_ts_diff)
varlag$selection
#all indicators suggest an unjustifiable high number of lags

# Let's omit population and use the difference of the logarithmic values for gdp and co2
china$ld_gdp <- c(NA, diff(log(china$gdp_per_capita)))
china$ldco2_per_capita <- c(NA, diff(log(china$co2_per_capita)))


# Test for cointegration
lm <- lm(gdp_per_capita~co2_per_capita, data = china)
aTSA::adf.test(lm$residuals)
#the residuals are not WN -> the variables are not cointegrated


varlag <- VARselect(china[2:nrow(china), c("ldco2_per_capita", "ld_gdp")])
varlag$selection
#shcwarz suggests one lag, others 7
#to see if they are good
coal_dummy <- data.frame(ts(china$coal_dummy[3:length(china$coal_dummy)],))
#VAR(2) model
varmodel2 <- VAR(china[2:nrow(china), c("ldco2_per_capita", "ld_gdp")], p=2, type = "const", exogen = china[2:nrow(china), 5])
summary(varmodel2)
roots(varmodel2)
residuals <- as.data.frame(resid(varmodel2))
lapply(residuals, function(x){bgtest(x~1, order = 10)})

serial.test(varmodel2, lags.pt = 10, type="PT.asymptotic")
#not good overall
varmodel3 <- VAR(china[2:nrow(china), c("ldco2_per_capita", "ld_gdp")], p=3, type = "const", exogen = china[2:nrow(china), 5])

summary(varmodel3)

roots(varmodel3)

residuals2 <- as.data.frame(resid(varmodel3))

lapply(residuals2, function(x){bgtest(x~1, order = 10)})

serial.test(varmodel3, lags.pt = 10, type = "PT.asymptotic")
#good overall

#granger causality
granger1 <- causality(varmodel3, cause="ld_gdp")
granger1
#GDP does not granger cause co2
granger2 <- causality(varmodel3, cause="ldco2_per_capita")
granger2
#Co2 does granger cause GDP

##plots
ggplot(china, aes(x=year))+
  geom_line(aes(y=log(china$co2_per_capita), colour = "CO2 Emissions Per Capita"), size=1)+
  geom_line(aes(y = log(china$gdp_per_capita), colour = "GDP Per Capita"), size =1)+
  theme_minimal()+
  labs(title = "Log-Transformed GDP per Capita and CO2 Emissions per Capita",
       y= "Value",
       x= "Date",
       caption="Source: OWID and World Bank",
       color="")+
  theme(text = element_text(family = "Times New Roman"))
ggsave("../outputs/figures/var/VAR_log_gdp_co2.png")





png("../outputs/figures/var/VAR_co2_per_capita_ts.png")
plot.ts(china$co2_per_capita)
dev.off()


#impulse plotting
infirf <- irf(varmodel3, impulse = "ld_gdp", response = "ldco2_per_capita", n.ahead = 15, ortho = FALSE)
infirf2 <- irf(varmodel3, impulse = "ldco2_per_capita", response = "ld_gdp", n.ahead = 15, ortho = FALSE)


p_irf_data <- function(irf_result, n.ahead) {
  time_horizon <- 1:n.ahead
  irf_data <- data.frame(
    time = time_horizon,
    irf = as.vector(irf_result$irf[[1]][1:n.ahead]),
    lower = as.vector(irf_result$Lower[[1]][1:n.ahead]),
    upper = as.vector(irf_result$Upper[[1]][1:n.ahead])
  )
  return(irf_data)
}


plot_irf1 <- function(irf_data, title) {
  ggplot(irf_data, aes(x = time, y = irf)) +
    geom_line(color = "red", size = 1) +
    geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.2) +
    geom_hline(yintercept = 0)+
    theme_minimal() +
    labs(title = title, x = "Time Horizon", y = "Impulse Response (CO2)") +
    theme(plot.title = element_text(hjust = 0.5, size = 12, face = "bold"),
          text = element_text(family = "Times New Roman"),
          axis.title = element_text(size = 14),
          axis.text = element_text(size = 12))
}
plot_irf2 <- function(irf_data, title) {
  ggplot(irf_data, aes(x = time, y = irf)) +
    geom_line(color = "red", size = 1) +
    geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.2) +
    geom_hline(yintercept = 0)+
    theme_minimal() +
    labs(title = title, x = "Time Horizon", y = "Impulse Response (GDP)") +
    theme(plot.title = element_text(hjust = 0.5, size = 12, face = "bold"),
          text = element_text(family = "Times New Roman"),
          axis.title = element_text(size = 14),
          axis.text = element_text(size = 12))
}



irf_data1 <- p_irf_data(infirf, 15)
irf_data2 <- p_irf_data(infirf2, 15)

plot1 <- plot_irf1(irf_data1, "Impulse Response Function to Shock in GDP per Capita")
plot2 <- plot_irf2(irf_data2, "Impulse Response Function to Shock in CO2 Emissions per Capita")


print(plot1)
ggsave("../outputs/figures/var/VAR_irf_gdp_to_co2.png")
print(plot2)
ggsave("../outputs/figures/var/VAR_irf_co2_to_gdp.png")
  
# FEVD
fevd(varmodel3, n.ahead = 10)



