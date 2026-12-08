library(lme4)
library(lmerTest)
library(ggplot2)
library(patchwork)

data = read.table("penstemon-2.txt", header=T)
summary(data)

table(data$Pop)
table(data$Block)

#Ensure categorical variables are factors
data$Pop <- as.factor(data$Pop)
data$Block <- as.factor(data$Block)

#Histogram of reproductive fitness
hist(data$fitness,
     main = "Distribution of Reproductive Fitness",
     xlab = "Fitness",
     ylab = "Frequency",
     col = "lightblue",
     border = "black")

#Compare fitness between populations
boxplot(fitness ~ Pop,
        data = data,
        main = "Fitness Across Populations",
        xlab = "Population",
        ylab = "Reproductive Fitness",
        col = "lightblue")

#------------Fit 3 potential models---------------------------------------------
#Use the same complete observations in all models
variables <- c("fitness", "Pop", "Block",
               "flwsize", "height", "FlwDate")

analysis_data <- data[
  complete.cases(data[, variables]), ]

#Model 1: Population effect only
#Block is included as a random intercept

m1 <- lmer(fitness ~ Pop + (1 | Block),
           data = analysis_data,
           REML = FALSE)

#Model 2: Add plant characteristics
#Tests the effects of flower size, height and flowering date

m2 <- lmer(fitness ~ Pop + flwsize + height + FlwDate +
             (1 | Block),
           data = analysis_data,
           REML = FALSE)


#Model 3: Add interactions with population
#Tests whether plant trait relationships with fitness differ between populations
m3 <- lmer(fitness ~ Pop * (flwsize + height + FlwDate) +
             (1 | Block),
           data = analysis_data,
           REML = FALSE)

#Compare model fit using AIC
AIC(m1, m2, m3)

aic_table <- AIC(m1, m2, m3)

aic_table$Delta_AIC <-
  aic_table$AIC - min(aic_table$AIC)

aic_table


#Compare the additive model (m2) with the interaction model (m3)
anova(m2, m3)

summary(m3)

#Summary table for m3
model_results <- as.data.frame(coef(summary(m3)))
model_results$Effect <- rownames(model_results)
model_results <- model_results[, c(
  "Effect", "Estimate", "Std. Error", "t value", "Pr(>|t|)"
)]

colnames(model_results) <- c(
  "Effect", "Estimate", "SE", "t-value", "p-value"
)
model_results[, 2:5] <- round(model_results[, 2:5], 3)
model_results

VarCorr(m3)

#------------Check model assumption---------------------------------------------
#Extract model residuals and fitted values
residuals_m3 <- resid(m3)
fitted_m3 <- fitted(m3)

#Normality of residuals Q-Q plot
qqnorm(residuals_m3,
       main = "Normal Q-Q Plot of Residuals")

qqline(residuals_m3, col = "red")

#Shapiro-Wilk test for normality
shapiro.test(residuals_m3)

#Homogeneity of variance
plot(fitted_m3, residuals_m3,
     main = "Residuals vs Fitted Values",
     xlab = "Fitted Values",
     ylab = "Residuals",
     pch = 19)

abline(h = 0, col = "red", lty = 2)


#Identify unusually large residuals
standardised_residuals <-
  residuals_m3 / sigma(m3)

#Identify observations with standardized residuals greater than +2 or smaller 
#than -2
which(abs(standardised_residuals) > 2)

analysis_data[
  abs(standardised_residuals) > 2, ]

#--------------------Plots------------------------------------------------------
p1 <- ggplot(data, aes(x = flwsize, y = fitness,
                       colour = Pop)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE) +
  labs(x = "Flower size (mm)", y = "Reproductive fitness") +
  theme_classic()

p2 <- ggplot(data, aes(x = height, y = fitness,
                       colour = Pop)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE) +
  labs(x = "Plant height (cm)", y = "Reproductive fitness") +
  theme_classic()

p3 <- ggplot(data, aes(x = FlwDate, y = fitness,
                       colour = Pop)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE) +
  labs(x = "Flowering date", y = "Reproductive fitness") +
  theme_classic()

(p1 | p2 | p3) +
  plot_annotation(tag_levels = "A")
