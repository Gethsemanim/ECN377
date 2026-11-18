
# ui 13#

#1

## Under MLR1–MLR6, (Bj^ - Bj) / sd(Bj^) has N(0,1) distribution, but (Bj^ - Bj) / SE(Bj^) 
## has t distribution. Why?

##  Hint: sd uses σ; SE(Bj^) uses σ^ Which of the two changes from sample to sample?

The standard error replaces the unknown σ with the estimate σ^,
which varies from sample to sample.
  
  
#----------------------------------------------------------------------------------------------
#3

## A multiple regression with K=4 independent variables is estimated on n=70 
## How many degrees of freedom does the t--statistic for Bj^ have?
  
#  Hint: df = n-k-1 : subtract one for each slope and one for the intercept.


n <- 70
K <- 4

df <- n - K - 1
df

#----------------------------------------------------------------------------------------------

#4

## An estimate is Bj^= -1.81 with  SE(Bj^)= 1.09  Find the t-statistic for H0: Bj=0 ???

# Hint: t = Bj^ / SE(Bj^)  It has the same sign as Bj^.

Bj_ht <- -1.81
SE <- 1.09

t_stat <- Bj_ht / SE
round(t_stat, 2)

#----------------------------------------------------------------------------------------------
#7

## You test H0: Bj=0  against H1: Bj>0 at the 5% level with df=25, so C=1.71
## The t-statistic is t=1.52,  What do you conclude?

#  Hint: against H1: Bj>0,  reject H0 only if t>C.


# Decision rule
t <- 1.52
c <- 1.71

if (t > c) {
  print("Reject H0")
} else {
  print("Fail to reject H0")
}


#----------------------------------------------------------------------------------------------

#14

## Data: bwght (bwght = birth weight in ounces; 
##             cigs = cigarettes the mother smoked per day while pregnant; 
##             faminc = family income in thousands of dollars). 

## Run reg <- lm(bwght ~ cigs + faminc, data = bwght). You want to test
## H0: B_cigs = 0  against H1: B_cigs < 0 at the 1% level. FIND the t -statistic for cigs?????? 

## Hint: cigs is row 2 of summary(reg)$coefficients, and the “t value” is column 3.

library(wooldridge)

reg <- lm(bwght ~ cigs + faminc, data = bwght)

summary(reg)$coefficients
round(summary(reg)$coefficients["cigs","t value"], 2)

#----------------------------------------------------------------------------------------------
#17

## A REG of the number of hours a student studies per week on the student's financial-aid share,
## measured in percent (so 40 means 40%), has slope 0.224.
## If the aid share were measured as a decimal instead (so 0.40 means 40%), 
##  what would the slope be???

## Hint: measuring X  as a decimal divides every X by 100. 
## A one-unit change in the decimal is a 100-point change in the percent.


# Original slope when x is measured in percent
old_slope <- 0.224

# Convert x from percent to decimal
new_slope <- old_slope * 100
new_slope

#----------------------------------------------------------------------------------------------
#20

## Data: hprice1 (price = house price in thousands of dollars;
##              sqrft = size of the house in square feet;
##                bdrms = number of bedrooms).

## Run reg <- lm(log(price) ~ log(sqrft) + bdrms, data = hprice1). 
## What is the predicted price of a 2,000-square-foot house with 3 bedrooms (thous. dollars)???
  
## Hint: plug in log(2000), not 2000, and use exp() at the end.

reg <- lm(log(price) ~ log(sqrft) + bdrms, data = hprice1)
reg

b <- coef(reg)

pred_log <- b[1] + b[2] * log(2000) + b[3] * 3

pred_price <- exp(pred_log)

round(pred_price, 2)


#    END   #
#----------------------------------------------------------------------------------------------
                                 #  EXM 2 REVIEW #

#                              Group A — Units and logs          #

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



############################################################################################################
# NOT ON UI   #

#2

#5

#6

#For a test of H0: Bj=0  against  H1: Bj> 0 at the 5% level with 
#df = 19,  find the critical value C ???

#Hint: the rejection region is the right tail, so C is the 95th percentile of the t_df
# distribution: qt(0.95, df = ...).   The normal cutoff 1.64 is not accepted.

# Critical value
qt(0.95, df = 19)    #*****

#----------------------------------------------------------------------------------------------

#8

#For a test of H0: Bj=0 against H1: Bj<0 at the 5% level with df=8, find the critical value C ??

#Hint: for  H1: Bj<0, the rejection region is the left tail, 
#so C is negative: qt(0.05, df = ...). 

qt(0.05, df = 18)


#9

#You test H0: Bj=0 against H1: Bj<0 at the 5% level with df=30, so C=-1.70
#Two researchers with different samples get t= -2.10 and t= -1.20
#Which conclusions are correct?

#  Hint: against H1: Bj<0 reject H0 only if t<c

c <- -1.70

t1 <- -2.10
t2 <- -1.20

t1 < c  # TRUE -> Reject H0
t2 < c  # FALSE -> Fail to reject H0





#10

#11

#12

#13

#15

#16

#18

#19
