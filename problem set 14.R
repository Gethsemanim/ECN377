

                          #             Problem Set 14           #

#----------------------------------------------------------------------------------------------
#----------------------------------------------------------------------------------------------
       #########################  SET UP H1   ################################
#----------------------------------------------------------------------------------------------
#1
# Using data on manufacturing firms, you regress the scrap rate on hours of job training 
#  per employee, plus controls. 
# You want to know whether training REDUCES the scrap rate, ceteris paribus.

# Which alternative hypothesis fits, with B1 the training coefficient???
 

# Hint: H0: B1 = 0 is the baseline. H1 says what you are looking for evidence of.

Answer: H1: B1 < 0           # REDUCES   --->  B1 Neg

#----------------------------------------------------------------------------------------------

#2

# You regress a school’s average test score on its student-teacher ratio, plus controls.
# You want to know whether the ratio has any c.p effect on test scores, in either direction.

# Which alternative hypothesis fits, with B1 the ratio’s coefficient???

#  Hint: an effect in either direction counts as evidence.

H1:β1 =/ 0


#----------------------------------------------------------------------------------------------
#----------------------------------------------------------------------------------------------'
############################### FIND   Critical value C ####################################
#----------------------------------------------------------------------------------------------

#3

# Which R command gives the critical value C for testing  H0: Bj = 0  
#                                                against  H1: Bj =/ 0 at the 5% level?

#  Hint: a two-sided test puts α/2 in each tail.

Answer:  qt(0.975, df = df)              # if α = 5%   --> α/2 = 0.025    OR   qt(1 - 0.025, df)
        gives critical value  :)                                             # if one tail: 0.95
                                       # H1:β>0 → right-tailed (one-sided)
                                      # H1:β≠0 → two-tailed (two-sided) 
                                      # H1:β<0 → left-tailed (one-sided)

#----------------------------------------------------------------------------------------------

#5

 # For a test of  H0:Bj = 0  against  H1:Bj =/ 0  at the 5% level with df= 23, 
 # Find the critical value (the positive one)??
   
 # Hint: 2.5% in each tail, so is the 97.5th percentile of  run:  
#                                                           t_df = qt(0.975, df = ...).
#  The normal cutoff 1.96 is not accepted.
 
critical_value <-  qt(0.975, df = 23)     # C = 2.068


#----------------------------------------------------------------------------------------------

#18

#Data: discrim (each observation is a fast-food restaurant; 
#               psoda = price of a medium soda, in dollars; 
#               prpblck = proportion of the zip code’s population that is Black; 
#               income = median family income in the zip code, in dollars; 
#               prppov = proportion of the zip code’s population in poverty). 

# For H0: B_prpblck = 0 against   H1: B_prpblck =/ 0       # TWO-SIDED
# Find the critical value C at the 1% level???? 

# Hint: two-sided, α = 0.01, Use df = reg$df.residual:
# some restaurants have missing values, so n is not nrow(discrim)

Critical_Value <-   qt(0.995, df = reg$df.residual)
Critical_Value  

#----------------------------------------------------------------------------------------------
 #6

 # For a test of  H0:Bj = 0   against  H1:Bj =/ 0  at the 1% level with df= 10, 
 # Find the critical value C (the positive one)??
 
 # Hint: α/2 = 0.005  in each tail: qt(1 - alpha/2, df = ...) with alpha = 0.01.
 
 
 alpha <- 0.01
 critical_value <- qt(1 - alpha/2, df = 10)
 critical_value
 
                                                #####    NOTE: CRITICaL VaLUE   #######
 
                                              # two-sided
                                                      round(qt(1 - alpha/2, df), 2)
 
                                             # one-sided right-tail
                                                       round(qt(1 - alpha, df), 2)
                                                       
  #----------------------------------------------------------------------------------------------                          
  ####################### FIND critical value C ......  ONE-SIDED #############################################
   #----------------------------------------------------------------------------------------------
                                                       
  #15
                                                       
 #  Data: sleep75 (sleep = minutes of sleep at night per week; 
 #                 totwrk = minutes worked per week;
 #                  educ = years of education; age = age in years). 
 #  For the test in problem 14, find the critical value C at the 5% level. 
                                                       
#  Hint: left tail, so C is negative.  Use df = reg$df.residual.
                                                       
                                                       
  Critical_value <- qt(0.05, reg$df.residual)
  Critical_value
                                                       
                                                       
                                                      
                                                                                    
 #----------------------------------------------------------------------------------------------
#----------------------------------------------------------------------------------------------                                                      #----------------------------------------------------------------------------------------------
  #########################     Find  t-statistic   (NOT RSTUDIO ver.)  #############################                                        
#----------------------------------------------------------------------------------------------                       
                                                       
#7
                                                       
# An estimate is Bj^ = -0.59 with  SE(Bj^)= 0.41.
# Find the t-statistic for testing H0: Bj = -1 ????
   
# Hint:  t= (Bj^ - aj) /SE( Bj^) with aj the value in H0. Watch the sign when aj is neg.
 
 
 Bj <- -0.59
 SE <- 0.41
 aj <- -1
 
 t_stat <- (Bj - aj)/SE
 t_stat

 #---------------------------------------------------------------------------------------------- 
 
 #20
 
 
 #Data: hprice1 (price = house price in thousands of dollars;
 #               assess = the house’s assessed value for property tax, in thousands of dollars).
 
 # Run reg <- lm(log(price) ~ log(assess), data = hprice1). 
 
 # If assessments are proportional to prices, a 1% higher assessed value goes 
 # with a 1% higher price, so B1 = 1
 
 # Find the t-statistic for  H0: B1 = 1 ??
 
 
 # Hint: the t-value column tests  B1 = 0 . Build t from the estimate and the standard error.
 #                        B1^ - 1 is only about 0.01, so keep at least four decimals of both.
 #  ***   t = Bj - aj  / SE(Bj)
 
 reg <- lm(log(price) ~ log(assess), data = hprice1)
 reg
 s <- summary(reg)$coefficients
 s
 
 
 bj <- summary(reg)$coefficients["log(assess)", "Estimate"]     # b1 , estimate   s[2,1]
 SE <- summary(reg)$coefficients["log(assess)", "Std. Error"]   # Std. Error    s[2, 2]
 
 
 t_stat <-   (bj - 1) / SE
 t_stat
 
 
         
 #----------------------------------------------------------------------------------------------
 ############################  REGULAR t-stat ( rstudio) #############################
 #----------------------------------------------------------------------------------------------
 
 
 #14
 
 #Data: sleep75 (sleep = minutes of sleep at night per week;
#                totwrk = minutes worked per week; 
#                educ = years of education; 
#                age = age in years). 
         
# RUN reg <- lm(sleep ~ totwrk + educ + age, data = sleep75).
         
# You want to test whether more education reduces sleep, holding work and age fixed:
# H0: B_educ= 0    against  H1: B_educ < 0 
         
# Find the t-statistic for educ??? 
 
         
# Hint: summary(reg)$coefficients: which row is educ, and which column is the t value?
         
 library(wooldridge)
 
  reg <- lm(sleep ~ totwrk + educ + age, data = sleep75)
  reg
  s <- summary(reg)$coefficients 

  
  t_stat <- s[3,3]
  t_stat
  
  #----------------------------------------------------------------------------------------------
  
  
  #17
  #
  # Data: discrim (each observation is a fast-food restaurant; 
  #                psoda = price of a medium soda, in dollars;
  #                prpblck = proportion of the zip code’s population that is Black;
  #                income = median family income in the zip code, in dollars; 
  #                prppov = proportion of the zip code’s population in poverty).
  
  # RUN reg <- lm(log(psoda) ~ prpblck + log(income) + prppov, data = discrim).
  
  # Find the t-statistic for  H0: B_prpblck = 0????
  
  
  #   Hint: prpblck is the first independent variable.
  
  reg <- lm(log(psoda) ~ prpblck + log(income) + prppov, data = discrim)
  s <- summary(reg)$coefficients
  s
  
  t_stat <- s[2,3]
  t_stat
  
  #OR
  round(summary(reg)$coefficients["prpblck", "t value"], 2)
  
  
  #----------------------------------------------------------------------------------------------
