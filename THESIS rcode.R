# Load libraries
install.packages("ggplot2")
install.packages("car")
install.packages("lmtest")
install.packages("olsrr")
install.packages("corrplot")
library(ggplot2)
library(car)
library(lmtest)
library(olsrr)
library(corrplot)
library(knitr)


data <- read.csv("Final Data Set 7-1.csv")


head(data)
summary(data)


hist(data$SP500, col="skyblue", breaks=20, 
     main="Histogram of S&P 500", xlab="S&P 500", probability=TRUE)
lines(density(data$SP500), col="red", lwd=2)
x <- seq(min(data$SP500), max(data$SP500), length = 100) 
y <- dnorm(x, mean = mean(data$SP500), sd = 
             sd(data$SP500)) 
lines(x, y, col = "blue", lwd = 2, lty = 2) 
legend("topright",legend = c("Density", "Normal Curve"),col = c( "red","blue"),lwd = 2,lty = c(1, 
                                                                                                2)) 

hist(data$Industrial_Production, col="skyblue", breaks=20, 
     main="Histogram of Industrial_Production ", xlab="Industrial_Production", probability=TRUE)
lines(density(data$Industrial_Production), col="red", lwd=2)
x <- seq(min(data$Industrial_Production), max(data$Industrial_Production), length = 100) 
y <- dnorm(x, mean = mean(data$Industrial_Production), sd = 
             sd(data$Industrial_Production)) 
lines(x, y, col = "blue", lwd = 2, lty = 2) 
legend("topright",legend = c("Density", "Normal Curve"),col = c( "red","blue"),lwd = 2,lty = c(1, 
                                                                                               2))

hist(data$Producer_Price_Index, col="skyblue", breaks=20, 
     main="Histogram of Producer_Price_Index", xlab="Producer_Price_Index", probability=TRUE)
lines(density(data$Producer_Price_Index), col="red", lwd=2)
x <- seq(min(data$Producer_Price_Index), max(data$Producer_Price_Index), length = 100) 
y <- dnorm(x, mean = mean(data$Producer_Price_Index), sd = 
             sd(data$Producer_Price_Index)) 
lines(x, y, col = "blue", lwd = 2, lty = 2) 
legend("topright",legend = c("Density", "Normal Curve"),col = c( "red","blue"),lwd = 2,lty = c(1, 
                                                                                               2))

hist(data$Federal_Funds_Effective_Rate, col="skyblue", breaks=20, 
     main="Histogram of Federal_Funds_Effective_Rate", xlab="Federal_Funds_Effective_Rate", probability=TRUE)
lines(density(data$Federal_Funds_Effective_Rate), col="red", lwd=2)
x <- seq(min(data$Federal_Funds_Effective_Rate), max(data$Federal_Funds_Effective_Rate), length = 100) 
y <- dnorm(x, mean = mean(data$Federal_Funds_Effective_Rate), sd = 
             sd(data$Federal_Funds_Effective_Rate)) 
lines(x, y, col = "blue", lwd = 2, lty = 2) 
legend("topright",legend = c("Density", "Normal Curve"),col = c( "red","blue"),lwd = 2,lty = c(1, 
                                                                                               2))

hist(data$Personal_Income, col="skyblue", breaks=20, 
     main="Histogram of Personal_Income", xlab="Personal_Income", probability=TRUE)
lines(density(data$Personal_Income), col="red", lwd=2)
x <- seq(min(data$Personal_Income), max(data$Personal_Income), length = 100) 
y <- dnorm(x, mean = mean(data$Personal_Income), sd = 
             sd(data$Personal_Income)) 
lines(x, y, col = "blue", lwd = 2, lty = 2) 
legend("topright",legend = c("Density", "Normal Curve"),col = c( "red","blue"),lwd = 2,lty = c(1, 
                                                                                               2))


hist(data$Consumer_Sentiment, col="skyblue", breaks=20, 
     main="Histogram of Consumer_Sentiment", xlab="Consumer_Sentiment", probability=TRUE)
lines(density(data$Consumer_Sentiment), col="red", lwd=2)
x <- seq(min(data$Consumer_Sentiment), max(data$Consumer_Sentiment), length = 100) 
y <- dnorm(x, mean = mean(data$Consumer_Sentiment), sd = 
             sd(data$Consumer_Sentiment)) 
lines(x, y, col = "blue", lwd = 2, lty = 2) 
legend("topright",legend = c("Density", "Normal Curve"),col = c( "red","blue"),lwd = 2,lty = c(1, 
                                                                                               2))

hist(data$UNEMPLOYMENT_RATE, col="skyblue", breaks=20, 
     main="Histogram of UNEMPLOYMENT_RATE", xlab="UNEMPLOYMENT_RATE", probability=TRUE)
lines(density(data$UNEMPLOYMENT_RATE), col="red", lwd=2)
x <- seq(min(data$UNEMPLOYMENT_RATE), max(data$UNEMPLOYMENT_RATE), length = 100) 
y <- dnorm(x, mean = mean(data$UNEMPLOYMENT_RATE), sd = 
             sd(data$UNEMPLOYMENT_RATE)) 
lines(x, y, col = "blue", lwd = 2, lty = 2) 
legend("topright",legend = c("Density", "Normal Curve"),col = c( "red","blue"),lwd = 2,lty = c(1, 
                                                                                               2))


hist(data$CONSUMER_PRICE_INDEX, col="skyblue", breaks=20, 
     main="Histogram of CONSUMER_PRICE_INDEX", xlab="CONSUMER_PRICE_INDEX", probability=TRUE)
lines(density(data$CONSUMER_PRICE_INDEX), col="red", lwd=2)
x <- seq(min(data$CONSUMER_PRICE_INDEX), max(data$CONSUMER_PRICE_INDEX), length = 100) 
y <- dnorm(x, mean = mean(data$CONSUMER_PRICE_INDEX), sd = 
             sd(data$CONSUMER_PRICE_INDEX)) 
lines(x, y, col = "blue", lwd = 2, lty = 2) 
legend("topright",legend = c("Density", "Normal Curve"),col = c( "red","blue"),lwd = 2,lty = c(1, 
                                                                                               2))

hist(data$LN.GDP., col="skyblue", breaks=20, 
     main="Histogram of LN.GDP.", xlab="LN.GDP.", probability=TRUE)
lines(density(data$LN.GDP.), col="red", lwd=2)
x <- seq(min(data$LN.GDP), max(data$LN.GDP), length = 100) 
y <- dnorm(x, mean = mean(data$LN.GDP), sd = 
             sd(data$LN.GDP)) 
lines(x, y, col = "blue", lwd = 2, lty = 2) 
legend("topright",legend = c("Density", "Normal Curve"),col = c( "red","blue"),lwd = 2,lty = c(1, 
                                                                                               2))









fivenum(SP500)

five_num_table <- function(var_name, data) {
  summ <- summary(data[[var_name]])
  five_num <- data.frame(
    Statistic = c("Min", "1st Qu.", "Median", "Mean", "3rd Qu.", "Max"),
    Value = as.numeric(summ)
  )
  kable(five_num, caption = paste("Five-Number Summary for", var_name), col.names = c("Statistic", "Value"))
}

five_num_table("LN.GDP.", data)




boxplot(data$SP500, col="skyblue", main="Boxplot of S&P 500")
boxplot(data$Industrial_Production, col="skyblue", main="Boxplot of Industrial_Production")
boxplot(data$Producer_Price_Index, col="skyblue", main="Boxplot of Producer_Price_Index")
boxplot(data$Federal_Funds_Effective_Rate, col="skyblue", main="Boxplot of Federal_Funds_Effective_Rate")
boxplot(data$Personal_Income, col="skyblue", main="Boxplot of Personal_Income")
boxplot(data$Consumer_Sentiment, col="skyblue", main="Boxplot of Consumer_Sentiment")
boxplot(data$UNEMPLOYMENT_RATE, col="skyblue", main="Boxplot of UNEMPLOYMENT_RATE")
boxplot(data$CONSUMER_PRICE_INDEX, col="skyblue", main="Boxplot of CONSUMER_PRICE_INDEX")
boxplot(data$LN.GDP., col="skyblue", main="Boxplot of LN.GDP.")

plot(data$UNEMPLOYMENT_RATE, data$SP500,
     main="Scatterplot: S&P 500 vs Unemployment Rate",
     xlab="Unemployment Rate", ylab="S&P 500", col="blue")
abline(lm(SP500 ~ UNEMPLOYMENT_RATE, data=data), col="red", lwd=2)
corval1<-cor(data$UNEMPLOYMENT_RATE, data$SP500)
mtext(paste("Correlation =", round(corval1, 3)),side = 1, line = 4, col = "black") 

plot(data$Industrial_Production, data$SP500,
     main="Scatterplot: S&P 500 vs Industrial_Production",
     xlab="Industrial_Production", ylab="S&P 500", col="blue")
abline(lm(SP500 ~ Industrial_Production, data=data), col="red", lwd=2)
corval2<-cor(data$Industrial_Production, data$SP500)
mtext(paste("Correlation =", round(corval2, 3)),side = 1, line = 4, col = "black") 


plot(data$Producer_Price_Index, data$SP500,
     main="Scatterplot: S&P 500 vs Producer_Price_Index",
     xlab="Producer_Price_Index", ylab="S&P 500", col="blue")
abline(lm(SP500 ~ Producer_Price_Index, data=data), col="red", lwd=2)
corval3<-cor(data$Producer_Price_Index, data$SP500)
mtext(paste("Correlation =", round(corval3, 3)),side = 1, line = 4, col = "black") 


plot(data$Federal_Funds_Effective_Rate, data$SP500,
     main="Scatterplot: S&P 500 vs Federal_Funds_Effective_Rate ",
     xlab="Federal_Funds_Effective_Rate", ylab="S&P 500", col="blue")
abline(lm(SP500 ~ Federal_Funds_Effective_Rate, data=data), col="red", lwd=2)
corval4<-cor(data$Federal_Funds_Effective_Rate, data$SP500)
mtext(paste("Correlation =", round(corval4, 3)),side = 1, line = 4, col = "black") 

plot(data$Personal_Income, data$SP500,
     main="Scatterplot: S&P 500 vs Personal_Income",
     xlab="Personal_Income", ylab="S&P 500", col="blue")
abline(lm(SP500 ~Personal_Income , data=data), col="red", lwd=2)
corval5<-cor(data$Personal_Income, data$SP500)
mtext(paste("Correlation =", round(corval5, 3)),side = 1, line = 4, col = "black") 


plot(data$Consumer_Sentiment, data$SP500,
     main="Scatterplot: S&P 500 vs Consumer_Sentiment",
     xlab="Consumer_Sentiment", ylab="S&P 500", col="blue")
abline(lm(SP500 ~ Consumer_Sentiment, data=data), col="red", lwd=2)
corval6<-cor(data$Consumer_Sentiment, data$SP500)
mtext(paste("Correlation =", round(corval6, 3)),side = 1, line = 4, col = "black") 

plot(data$UNEMPLOYMENT_RATE, data$SP500,
     main="Scatterplot: S&P 500 vs UNEMPLOYMENT_RATE",
     xlab="UNEMPLOYMENT_RATE", ylab="S&P 500", col="blue")
abline(lm(SP500 ~ UNEMPLOYMENT_RATE, data=data), col="red", lwd=2)
corval7<-cor(data$UNEMPLOYMENT_RATE, data$SP500)
mtext(paste("Correlation =", round(corval7, 3)),side = 1, line = 4, col = "black") 


plot(data$CONSUMER_PRICE_INDEX, data$SP500,
     main="Scatterplot: S&P 500 vs CONSUMER_PRICE_INDEX",
     xlab="CONSUMER_PRICE_INDEX", ylab="S&P 500", col="blue")
abline(lm(SP500 ~CONSUMER_PRICE_INDEX , data=data), col="red", lwd=2)
corval8<-cor(data$CONSUMER_PRICE_INDEX, data$SP500)
mtext(paste("Correlation =", round(corval8, 3)),side = 1, line = 4, col = "black") 


plot(data$LN.GDP., data$SP500,
     main="Scatterplot: S&P 500 vs LN.GDP.",
     xlab="LN.GDP.", ylab="S&P 500", col="blue")
abline(lm(SP500 ~ LN.GDP., data=data), col="red", lwd=2)
corval9<-cor(data$LN.GDP., data$SP500)
mtext(paste("Correlation =", round(corval9, 3)),side = 1, line = 4, col = "black") 







cor_data <- data[,c("SP500","Industrial_Production","Producer_Price_Index",
                    "Federal_Funds_Effective_Rate","Personal_Income",
                    "Consumer_Sentiment","UNEMPLOYMENT_RATE",
                    "CONSUMER_PRICE_INDEX","LN.GDP.")]

cor_matrix <- cor(cor_data, use="complete.obs")
cor_matrix
corrplot(cor_matrix, method="color", type="upper", 
         addCoef.col="black", tl.col="black", tl.srt=45)







# Full model
model <- lm(SP500 ~ Industrial_Production + Producer_Price_Index +
              Federal_Funds_Effective_Rate + Personal_Income +
              Consumer_Sentiment + UNEMPLOYMENT_RATE +
              CONSUMER_PRICE_INDEX + LN.GDP., data=data)

summary(model)

residuals<-resid(model)
residuals
plot(residuals,main = "Residual plot",ylab="Residual",xlab = "Index") 
qqnorm(residuals,col="blue") 
qqline(residuals,col="red") 




vif_values<-vif(model) 
vif_values 


vif_values <- vif(model)

vif_table <- data.frame(
  Variable = names(vif_values),
  VIF = as.numeric(vif_values)
)

print(vif_table)

vif_df <- data.frame(Variable = names(vif_values),VIF = vif_values) 
ggplot(vif_df, aes(x = reorder(Variable, VIF), y = VIF)) + 
  geom_bar(stat = "identity", fill = "steelblue") + 
  geom_hline(yintercept = 5, color = "red", linetype = "dashed") + 
  geom_hline(yintercept = 10, color = "darkred", linetype = "dotted") + 
  coord_flip() + 
  labs(title = "Variance Inflation Factor (VIF) for Predictors", 
       x = "Variables", 
       y = "VIF Value") + 
  theme_minimal() 





fitted_values_SP500<-fitted(modelB) 
standardized_residuals<-rstandard(modelB) 
plot(fitted_values_SP500, standardized_residuals, main = "Residuals vs Fitted Values", xlab = 
       "Fitted Values", ylab = " Standard Residuals")  
abline(h = 0, col = "red", lty = 2) 


summary(model)
anova(model)
 











# Model without CPI

modelA <- lm(SP500 ~ Industrial_Production + Producer_Price_Index +
               Federal_Funds_Effective_Rate + Personal_Income +
               Consumer_Sentiment + UNEMPLOYMENT_RATE + LN.GDP., data=data)

summary(modelA)
vif(modelA)

# Model without GDP
modelB <- lm(SP500 ~ Industrial_Production + Producer_Price_Index +
               Federal_Funds_Effective_Rate + Personal_Income +
               Consumer_Sentiment + UNEMPLOYMENT_RATE + CONSUMER_PRICE_INDEX, data=data)

summary(modelB)
install.packages("broom")
library(broom)
coef_table <- tidy(modelB)
print(coef_table)


model_stats <- glance(modelB)
print(model_stats)




vif(modelB)
Reduced_model_B_vif_values<-vif(modelB) 
vif_table_modelB <- data.frame(
  Variable = names(Reduced_model_B_vif_values),
  VIF = as.numeric(Reduced_model_B_vif_values)
)


print(vif_table_modelB)

vif(modelA)
Reduced_model_A_vif_values<-vif(modelA) 
vif_table_modelA <- data.frame(
  Variable = names(Reduced_model_A_vif_values),
  VIF = as.numeric(Reduced_model_A_vif_values)
)
print(vif_table_modelA)

# Shapiro-Wilk Test
shapiro.test(residuals(modelA))
shapiro.test(residuals(modelB))

# Histogram of residuals
hist(residuals(modelA), main="Residuals of Model A", xlab="Residuals")
hist(residuals(modelB), main="Residuals of Model B", xlab="Residuals")

# Residual plots
par(mfrow=c(2,2))
plot(modelB)
 ggsave("diagnostic_plots_modelB.pdf")


par(mfrow=c(2,2))
plot(modelA)
# Shapiro test
shapiro.test(residuals(modelB))

 # Durbin-Watson (autocorrelation)
dwtest(modelB)

# VIF (multicollinearity)
vif(modelB)
# Breusch-Pagan (heteroskedasticity)
bptest(modelB)

Reduced_mode_vif_values 
vif_df <- data.frame(Variable = names(Reduced_mode_vif_values),VIF = Reduced_mode_vif_values) 

print(vif_table)

ggplot(vif_df, aes(x = reorder(Variable, VIF), y = VIF)) + 
  geom_bar(stat = "identity", fill = "steelblue") + 
  geom_hline(yintercept = 5, color = "red", linetype = "dashed") + 
  geom_hline(yintercept = 10, color = "darkred", linetype = "dotted") + 
  coord_flip() + 
  labs(title = "Variance Inflation Factor (VIF) for Predictors", 
       x = "Variables", 
       y = "VIF Value") + 
  theme_minimal() 






anova(modelB)


residuals_B<-resid(modelB)
residuals_B
plot(residuals_B,main = "Residual plot",ylab="Residual",xlab = "Index") 
qqnorm(residuals_B,col="blue") 
qqline(residuals_B,col="red")

dwtest(modelB)


# Both directions
stepwise <- ols_step_both_p(modelB, pent=0.05, prem=0.05)
stepwise

# Forward
forward <- ols_step_forward_p(modelB, pent=0.05)
forward

# Backward
backward <- ols_step_backward_p(modelB, prem=0.05)
backward

# Best subset
subset_method <- ols_step_best_subset(modelB)
subset_method






#transformed model
transformed_model <- lm(log(SP500) ~ Industrial_Production + Producer_Price_Index +
               Federal_Funds_Effective_Rate + Personal_Income +
               Consumer_Sentiment + UNEMPLOYMENT_RATE + CONSUMER_PRICE_INDEX, data)

               
summary ( transformed_model)
               vif ( transformed_model )
               newresiduals<-resid(transformed_model)
               newresiduals
               plot(newresiduals,main = "Residual plot",ylab="Residual",xlab = "Index") 
               qqnorm(newresiduals,col="blue") 
               qqline(newresiduals,col="red")
dwtest(transformed_model)
