
                        #             Problem Set 14           #
#----------------------------------------------------------------------------------------------
                                     # LONG Answer   #


#----------------------------------------------------------------------------------------------
#----------------------------------------------------------------------------------------------
    ################   TWO-SIDED Crititcal value C Larger than ONE- SIDED ##################
#----------------------------------------------------------------------------------------------


#4

# With df= 40 , α= 0.05 , critical value is  C= 1.68   against  H1: Bj > 0  #(one-sided tail)
#                                         but C= 2.02    against  H1:βj =/ 0  #(Two-sided tail)
#  Why is the two-sided C larger???

# Hint: draw the t_df density and shade the rejection region for each test

Answer: A two-sided test splits α between the tails, 2.5% in each,
so c must cut off only 2.5% on the right, which is farther out.

# recll:                One-sided 5% =	qt(0.95, df)
#                        One-sided 1%	= qt(0.99, df)
#                        Two-sided 5%	= qt(0.975, df)
#                        Two-sided 1%	= qt(0.995, df)


#----------------------------------------------------------------------------------------------
#####    NOTE: CRITICaL VaLUE   #######

# two-sided
round(qt(1 - alpha/2, df), 2)

# one-sided right-tail
round(qt(1 - alpha, df), 2)


#----------------------------------------------------------------------------------------------
#----------------------------------------------------------------------------------------------
############################  What do you conclude???  ####################
#----------------------------------------------------------------------------------------------


#8

# With df=60 , α=0.05 , C = −1.67 , against H1 : Bj < 0           # ONE(left)
#                   and C = 2.00 ,  against H1 : Bj =/ 0 
# The t-statistic for H0: Bj = 0  is t= - 1.80    What do you conclude???

#Hint: against H1 : Bj < 0  reject if t < C       # ONE SIDE
#     Against H1 : Bj =/ 0   reject if |t| > C    # TWO-SIDE


Answer: Reject H0 against H1:βj < 0,   but fail to reject against H1:βj ≠/ 0

#      ONE: bc t=  -1.80 < -1.67        TWO:     bc t= |1.80| < 2.00  C


#----------------------------------------------------------------------------------------------
#9

# With df=40 ,  α=0.05 ,    C = 1.68 , against H1 : Bj > 0     # ONE (right)
#                       and C = 2.02 , against H1 : Bj =/ 0 

# The t-statistic for H0: Bj = 0  is t= -2.50    What do you conclude???  

# Hint: against H1 : Bj > 0 , only a large positive t  is evidence.   t > C --> reject


Answer: Fail to reject H0 against H1: βj > 0,   but reject H0 against H1:βj =/ 0
#           bc t  -2.50 <  1.68                 bc t |-2.50|  >  1.68 C


#----------------------------------------------------------------------------------------------
#16

#  Data: sleep75 (sleep = minutes of sleep at night per week; 
#                 totwrk = minutes worked per week;
#                 educ = years of education;
#                 age = age in years). 
#  Use problems 14 and 15. 

#  The two-sided 5%   critical value is qt(0.975, df = reg$df.residual) ->  C = 1.96  
#  What do you conclude at the 5% level???

#  Hint: the same t can reject against one alternative and not the other.

reg <- lm(log(psoda) ~ prpblck + log(income) + prppov, data = discrim)
reg
summary(reg)$coefficients

#            ONE:    t -1.89 <  -1.65 C              TWO:      t |1.89| <  1.96 C              

Answer: Reject H0 in favor of H1: β_educ < 0,     but fail to reject against H1: β_educ ≠/ 0.


# testing idea that if  a one-sided test = reject ;  two-sided test = FTR 

#----------------------------------------------------------------------------------------------
#21

# Data: hprice1 (price = house price in thousands of dollars; 
#                assess = the house’s assessed value for property tax, in thousands of dollars)

# Use problem 20 to test H0 : B1 = 1 against H1 : B1 =/ 1 at the 5% level, with c= 1.99
# What do you conclude?

#   Hint: reject if |t| > C  with the t from problem 20.

#                                0.22 < 1.99
Answer: Fail to reject H0 because |t| < 1.99.  The data are consistent with assessments being proportional to prices.


# and becuse Two-sided 


#----------------------------------------------------------------------------------------------
#----------------------------------------------------------------------------------------------
########################### SIGNIFICaNT When ######################
#----------------------------------------------------------------------------------------------

#10

# With df=100 , the two-sided critical values are C = 1.98  at the 5% level and
#                                                 C = 2.63  at the 1% level. 

# The t-statistic for H0: Bj = 0  and   H1 : Bj =/ 0  is     t= -2.30  
# Which statement is correct?

# Hint: compare |t| with each critical value.


Answer: Bj  is statistically significant at the 5% level but not at the 1% level. 

#    bc at 5%  : |t| > C   SIGNIFICNT                   at 1% : |t| < C  NOT SIGNIFICNT



NOTE :  IF  p ≤ α  -> Significant -> Reject H0

            p > α  -> Not Significant -> Fail to Reject H0
            
OR   TWO-SIDED:     |t| > c  -> Significant -> Reject H₀

                    |t| ≤ c  -> Not Significant -> Fail to Reject H₀ 

OR B>0  ONE(RIGHT):      t > c  -> Significant -> Reject H₀
                         t ≤ c  -> Not Significant -> Fail to Reject H₀

   B<0    ONE(LEFT): t < -c  -> Significant -> Reject H₀
                     t ≥ -c  -> Not Significant -> Fail to Reject H₀
#----------------------------------------------------------------------------------------------

#11

# In some regression, you reject H0: Bj= 0 in favor of 
#                              H1 : Bj > 0  at the 1% level. 
# Using the same t-statistic and df, what happens at the 5% level?

# Hint: in Example 4.1, C= 2.33 at the 1% level and C= 1.65 at the 5% level.


Answer: You also reject: the 5% critical value is smaller,
                                                          so t > C_1%  implies t > C_ 5

#NOTE: If  significant at 1%, it's signif. at everything larger (5%, 10%).

# If it's significant at 5%, you don't know about 1%.


#----------------------------------------------------------------------------------------------
#19

#Data: discrim (each observation is a fast-food restaurant; 
#               psoda = price of a medium soda, in dollars; 
#               prpblck = proportion of the zip code’s population that is Black; 
#               income = median family income in the zip code, in dollars; 
#               prppov = proportion of the zip code’s population in poverty).

#Use problems 17 and 18.
#The two-sided 5% critical value is C = 1.97,   Which statement is correct??

#  Hint: compare |t| with each critical value.

#         TWO:      t |2.37| > 1.97 C                   ONE:     t  < 1.97 C

 Answer: prpblck is statistically significant at the 5% level,  but not at the 1% level. 



#----------------------------------------------------------------------------------------------
#----------------------------------------------------------------------------------------------
###############################  Rstudio t-stat   VS  t-stat (BY HAND)  ##################
#----------------------------------------------------------------------------------------------

#12

#  A classmate tests H0: Bj = 1 against H1 : Bj =/ 1
# by comparing the absolute value of the t-value column of summary(reg)$coefficients with C
# What is wrong?

#   Hint: what null hypothesis does R’s t-value column test

summary(reg)$coefficients


Answer: The t-value column is Bj^ / SE(Bj^) , which tests Bj = 0  for Bj = 1
They need:  t= Bj - 1 / SE(Bj^)

#     BECASUE RECALL:   Rstudio only does t-value   when Bj = 0  [zero]         

#----------------------------------------------------------------------------------------------
#----------------------------------------------------------------------------------------------
##########################   FAil to Reject  INTERPRET  AT 5 %    ##############################
#----------------------------------------------------------------------------------------------

#13

# At the 5% level, you fail to reject  H0: Bj= 0 against  H1: Bj=/ 0
# What does this mean?

#  Hint: H0 is kept unless the data strongly contradict it.


Answer: The data do not give strong enough evidence, at the 5% level, that Bj=/ 0.
Bj could still be different from 0.

# AKA:  Fail to reject == NOT enough evidence that Bj is  different from 0

