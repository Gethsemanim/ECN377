

                                   #  Problem set 15  #
#---------------------------------------------------------------------------------------------- 
#----------------------------------------------------------------------------------------------
#####################   Find the two-sided P-value  ####################################
#---------------------------------------------------------------------------------------------- 

 #9
 
# Data: ceosal2 (salary = 1990 CEO compensation in thousands of dollars;
#                sales = firm sales in millions of dollars; 
#                mktval = market value of the firm in millions of dollars;
#                ceoten = years as CEO of the company). 
# 
# Run REG <- lm(log(salary) ~ log(sales) + log(mktval) + ceoten, data = ceosal2). 
# 
# Find the two-sided P-value for  H0: B_log (mktval) = 0 ????
# 
# Hint: summary(reg)$coefficients: which column holds the p-value?   
  
 
 library(wooldridge)
 
 data("ceosal2")
 
 reg <- lm(log(salary) ~ log(sales) + log(mktval) + ceoten, data = ceosal2)
 reg
 
 summary(reg)$coefficients            #  Answer: P-value of log (mktval) = 2.893641e-02
                                      #                                   = 0.028936   
 
 
 
 #----------------------------------------------------------------------------------------------
 #----------------------------------------------------------------------------------------------
################################ Find the t-statistic ---  B_log (sales)  (rstudio) #########
 #----------------------------------------------------------------------------------------------
 

 #12
# Data: ceosal2 (salary = 1990 CEO compensation in thousands of dollars; 
#                sales = firm sales in millions of dollars; 
#                mktval = market value of the firm in millions of dollars; 
#               ceoten = years as CEO of the company).
 
# In the same regression, is the elasticity of salary with respect to sales. 
# Find the t-statistic for  H0 : B_log (sales) = 0.20 ??
 
 # Hint:     t = (B^ - 0.20 )/ SE(B^) ...   The t-value column tests  B = 0
   
 reg <- lm(log(salary) ~ log(sales) + log(mktval) + ceoten, data = ceosal2)
s <-  summary(reg)$coefficients   
  
 
 Bj <- s[2,1]     # coefficient estimate of     B_log (sales)
 SE  <- s[2,2]   # standard error
 
 aj    <- 0.20           # GIVEN  ---- null hypothesis value
 
 
 t_stat <- (Bj - aj) / SE
 round(t_stat, 2)
 
 
 #----------------------------------------------------------------------------------------------
 #----------------------------------------------------------------------------------------------
 ############################# Find the two-sided P-value  #################
 
 #                         2 * (1 - pt(abs(t), df = reg$df.residual)     #
 #----------------------------------------------------------------------------------------------
 
 
 #13
 
# Data: ceosal2 (salary = 1990 CEO compensation in thousands of dollars; 
#                sales = firm sales in millions of dollars; 
#                mktval = market value of the firm in millions of dollars; 
#                ceoten = years as CEO of the company). 
 
# Find the two-sided P-value for the test in problem 12 ???
 
# Hint: 2 * (1 - pt(abs(t), df = reg$df.residual)), with the  t  from problem 12. 
# The Pr ( > |t|) column tests B = 0
 
 reg <- lm(log(salary) ~ log(sales) + log(mktval) + ceoten, data = ceosal2)   
 s <-  summary(reg)$coefficients   
 
 
 Bj <- s[2,1]     # coefficient estimate of     B_log (sales)
 SE  <- s[2,2]   # standard error
 
 aj    <- 0.20  # GIVEN  ---- null hypothesis value
 
 
 t_stat <- (Bj - aj) / SE
 df <- reg$df.residual
 
 
 
 p_value <- 2 * (1 - pt(abs(t_stat), df))
 round(p_value, 2)
 
 
 #----------------------------------------------------------------------------------------------
 #---------------------------------------------------------------------------------------------- 
############################   Find LOWER BOUND of the 95% confidence interval  ##############
 #---------------------------------------------------------------------------------------------- 

 
 #14
 
 #Data: ceosal2 (salary = 1990 CEO compensation in thousands of dollars;
#                sales = firm sales in millions of dollars; 
#                mktval = market value of the firm in millions of dollars;
#                ceoten = years as CEO of the company). 
 
# RUN: confint(reg, level = 0.95). 
# Find the lower bound of the 95% confidence interval for B_log (sales)???
   
# Hint: confint(reg, level = 0.95): one row per coefficient. Is 0.2 inside the interval?
#       Compare with problem 13.
   
 confint(reg, level = 0.95)   # just need this ---- lower bound = first column |

 round(confint(reg, level = 0.95)["log(sales)", 1], 2)
   