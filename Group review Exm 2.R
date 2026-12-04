#########################  GROUP REVIEW ################################3


# ###################    EXM 2 REVIEW   #########################

#----------------------------------------------------------------------------------------------
# ######################### Group A — Units and logs  ################        #

## A1
## A regression of a state’s crime rate (crimes per 1,000 people) on its unemployment rate, 
## measured as a decimal (so 0.05 means 5%), has slope 124.
## If the unemployment rate were measured in percent instead, what would slope be??
#  (so 5 means 5%)


# Given slope when unemployment is measured as a decimal
beta1 <- 124

# Decimal unemployment:
# 0.05 = 5%

# Convert to percent units
new_slope <- beta1 / 100

new_slope


## A.2
## Salary is in thousands of dollars and sales in millions of dollars.
## By about how much does predicted salary change when sales rise by 10%, if:


##1: salary_^ = 50 + 20*log(sales)     (LOG-LEVEL)   HINT: Δy = β1*  % Δx

beta1 <- 20
pct_change <- 0.10

salary_chnge <- beta1 * pct_change
salary_chnge

##2: log(salary)_^ = 4.6 + 0.31 log(sales)?     (LOG-LOG)  HINT: % Δy = β1 * % Δx

b1 <- 0.31
pct_sales_change <- 10

pct_salary_change <- b1 * pct_sales_change

pct_salary_change

#----------------------------------------------------------------------------------------------

#                            Group B — Standard-error pieces

#B1. Under MLR1–MLR5, a regression has sd( ˆβ1) = 0.84

## 1) If the sample were approximately 4 times as large, with SST1 4 times as large and R2_1 
## unchanged,what would    SD( ˆβ1) be?????

## HINT : sd(β^1) = σ / sqrt ( SST * (1−R^2) )

sd_old <- 0.84
sst_multiplier <- 4

sd_new <- sd_old / sqrt(sst_multiplier)
sd_new

## 2) About how many times as large would the sample need to be to bring sd( ˆβ1) down to 0.28???
## (same assumptions as in (a))


sd_old <- 0.84
sd_target <- 0.28

m <- (sd_old / sd_target)^2
m
summary(reg)$coefficients[3,2]





## B2. gpa1 (colGPA = college GPA, hsGPA = high-school GPA, ACT = ACT score). 
## Run REG <- lm(colGPA ~ hsGPA + ACT, data = gpa1). 
## With Xj = ACT,  find:

## (a) the standard error of the regression, ˆσ = sqrt ( SSR / (n − K − 1) )

library(wooldridge)

reg <- lm(colGPA ~ hsGPA + ACT, data = gpa1)

### (a) Standard error of regression
SSR <- sum(residuals(reg)^2)

n <- nrow(gpa1)            # sample size
K <- 2                    # hsGPA and ACT

sigma_hat <- sqrt(SSR / (n - K - 1))
sigma_hat


### (b) R_j^2 for ACT
act_ <- lm(ACT ~ hsGPA, data = gpa1)

Rj2 <- summary(act_)$r.squared
Rj2


### c): SE(β^1) = σ / sqrt ( SST * (1−R^2) ), to four decimals, and check it against
## summary(reg)$coefficients[3, 2].


SSTj <- sum((gpa1$ACT - mean(gpa1$ACT))^2)

SE_act <- sigma_hat / sqrt(SSTj * (1 - Rj2))
SE_act

summary(reg)$coefficients[3, 2]

#----------------------------------------------------------------------------------------------

#                   Group C — Predictions from log models in R

## C1. wage1 (wage = hourly earnings in dollars, educ, exper, tenure in years).
## REGRESS:  log(wage) oneduc, exper and tenure (Example 4.1). 
## What is the predicted hourly wage of a worker with education = 12 yrs,
## EXPER = 10 yrs , and tenure = 2 yrs?

library(wooldridge)

reg1 <- lm(log(wage) ~ educ + exper + tenure, data = wage1)
reg1

b <- coef(reg1)
#                   int   educ       exper     tenure
wage_predict <- exp( b[1] + b[2]*12 + b[3]*10 + b[4]*2 )
wage_predict


summary(reg1)


## C2. ceosal1 (salary = CEO salary in thousands of dollars, 
##             sales = firm sales in millions of dollars,
##            roe = return on equity in percent). 
## REG:  log(salary) on log(sales) and roe.
## What is the predicted salary of a CEO ???
## whose firm has sales of 5,000 ($5 billion) and an roe of 15?


reg2 <- lm(log(salary) ~ log(sales) + roe, data = ceosal1)
reg2

b <- coef(reg2)
#                     int     log(sles)        roe
salary_predict <- exp( b[1] + b[2]*log(5000) + b[3]*15 )
salary_predict


#----------------------------------------------------------------------------------------------
#                 Group D — Omitted-variable bias and the assumptions


## D1. In wage = β0 + β1 educ + U , ability is part of U .
## Ability raises wages, and it is positively (but not perfectly) correlated with education

## a) Which assumption fails, MLR3 (no perfect collinearity) or MLR4 (zero conditional mean)??
##      Explain in one or two sentences??
MLR4 (Zero Conditional Mean) fails.

Ability inthe error term U, and ability is positively correlated w/ education. Therefore,
E(U∣educ)≠ 0   which violates MLR4.
MLR3 (no perfect collinearity) does not fail because the correlation is not perfect.

### (b) Is the simple-regression slope on educ biased upward or downward?
Upward biased

bc:  1. Ability raises wages (β2 > 0) POS
2. Ability is positively correlated with education



## D2. 
## (a) In the population, wage = β0 + β1*educ + β2*ability + U  ,  with β2 = 4.2. 
#                       
## The slope from REG ability on educ is ˜δ1 = 0.6. 
##  What is Bias( ˜β1) if ability is omitted???    


b2 <- 4.2
squiggly_1 <- 0.6

bias <- b2 * squiggly_1

round(bias, 2)     



### (b) wage1. Run lm(wage ~ educ + exper, data = wage1) 
#and               lm(exper ~ educ, data = wage1). 
##Which way does leaving out exper push the educ slope?
reg1 <- lm(wage ~ educ + exper, data = wage1)
reg1
b2_hat <- coef(reg1)["exper"]

reg2 <- lm(exper ~ educ, data = wage1)
reg2
squiggly <- coef(reg2)["educ"]

Bias <- b2_hat * squiggly

round(Bias, 2)


