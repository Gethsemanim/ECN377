

                                     #  Problem set 15  #    ---- LONG Answers
#----------------------------------------------------------------------------------------------
 ###############   P- VALUE SIGNIFICANCE LEVEL ##############################
#----------------------------------------------------------------------------------------------                 


#1

# What is the p-value of a test of  H0: Bj = 0 ?

# Hint: think about which significance levels lead to rejecting H0

 Answer: The smallest significance level α at which we would reject H0

                 NOTE: because when P = α is the last reject rule

#----------------------------------------------------------------------------------------------

#3

# A wage regression reports (two-sided P-values for H0: Bj = 0 in the last column):

#       Estimate	 Std. Error	 t-value 	Pr(>|t|)
# educ	   0.0830 	0.0070	    11.86  	< 0.001
# exper	  0.0120 	  0.0047	    2.55	  0.011
# tenure	 0.0090	  0.0045    	2.00	  0.046
# female	-0.0400	  0.0340	   -1.18	  0.240      

# Which variables are statistically significant at the 5 level but not at the 1% level?
#  SO    significant if ------->   [ 0.01 < p < 0.05 ] 

#Hint: compare each P with 0.05 and with 0.01.

Answer:  exper and tenure           
         
         
         
 #----------------------------------------------------------------------------------------------                 
#----------------------------------------------------------------------------------------------
######################   two-sided P-value ---- What do you conclude ? ##############
 #----------------------------------------------------------------------------------------------                      
         
#2
         
 # The two-sided P-value for H0: Bj = 0 is P = 0.02.
 # What do you conclude?
         
 #  Hint: given p: reject H0 if α > P ; fail to reject if  α <= P
         
 Answer: Reject H0 at the 5 level, but not at the 1% level.
         
 #----------------------------------------------------------------------------------------------          

 #10
 # Data: ceosal2 (salary = 1990 CEO compensation in thousands of dollars; 
 #                sales = firm sales in millions of dollars; 
 #                mktval = market value of the firm in millions of dollars;
 #                ceoten = years as CEO of the company). 
                 
# Using problem 9, what do you conclude about H0: B_log (mktval) = 0
#                                            against a two-sided alternative?
#  Hint: reject H0 if α > P
                 
#  Recall #9:  P = 0.03     Compare at sig levels: 
#                               5% level: 0.03 < 0.05 ⇒ Reject H0
#                               1% level: 0.03 > 0.05⇒ Fail to reject H0
                 \
  Answer: Reject at the 5% level, but not at the 1% level.
                 
           
                       
#----------------------------------------------------------------------------------------------                 
 #----------------------------------------------------------------------------------------------
 ######################### 99% vs 95 % CI    FOR α ##################################
 #----------------------------------------------------------------------------------------------                 
                                  
 #4
                 
# In any regression, how does the 99% confidence interval for Bj compare with
 # the 95% confidence interval?
                 
#  Hint: the CI =  Bj^ ± C * SE(Bj^)  with  C = qt(1 - alpha/2 ,df)
 #        What is α for a 99% CI?
 
                 
 Answer: It is wider, because c = qt(0.995,df)  is larger than  qt(0.975,df).
                 
 REMEMBER: Higher confidence ⇒ larger critical value ⇒ larger margin of error ⇒                  
 
                                                                     wider confidence interval.  
 #----------------------------------------------------------------------------------------------        
 #########################   Confidence INterval ##################################                
                 
 #5
 
 # The two-sided P-value for H0: Bj = 0  is P = 0.03 
 
 # Does 0 lie In the 95% confidence interval for Bj ??
 #            In the 99% confidence interval?
 
 #   Hint: a 95% CI goes with α = 0.05,
 #         a 99%  CI with α = 0.01 . 
 #    0 is in the CI exactly when we fail to reject H0: Bj = 0  at that level.
 
 Answer: 0 is not in the 95% interval, but it is in the 99 interval.
 
 #SHORTCUT:  p-value:	          95% CI contains 0?:	      99 CI contains 0?:
 #            p < 0.01	               No	                      No
 #         0.01 < p < 0.05            No	                      Yes
 #            p > 0.05	               Yes	                    Yes
 
 
 
 #----------------------------------------------------------------------------------------------        
 ######################### TWO-SIDED ..... INSIDE INTERVAL????  Confidence INterval ##################################           
                 
 #----------------------------------------------------------------------------------------------
 
 
 #7
 
 # The 95% CI confidence interval for Bj is [ - 0.30, 0.10] 
 # Which conclusions about two-sided tests at the 5% level are correct?
 
 #   Hint:if  aj in the CI -> fail to reject H0: Bj = aj ;
 #        if  aj not in the CI -> reject.
 
 
 #                  bc 0 inside CI            bc 0.2 NOT in
 Answer:  Fail to reject H0:βj = 0;   reject H0: βj = 0.2
 #----------------------------------------------------------------------------------------------                  
 
 #8
 
 # The 99% confidence interval for Bj is  [ - 0.05, 0.40]
 # Which conclusion about H0: Bj = 0 against H1 : Bj =/ 0 follows from this interval?
 
 #   Hint: a ( 1 - α ) * 100%  CI gives the two-sided test at significance level α?
 
 Answer: Fail to reject H0 at the 1% level.
 
 #----------------------------------------------------------------------------------------------                
                 
 #11
 
 # Data: ceosal2 (salary = 1990 CEO compensation in thousands of dollars;
 #                sales = firm sales in millions of dollars;
 #                mktval = market value of the firm in millions of dollars; 
 #                ceoten = years as CEO of the company).
 # 
 # RUN:   confint(reg, level = 0.99). 
 #What does the 99% confidence interval for B_log (mktval) say about
 #                                                          H0: B_log (mktval) = 0 ??
 
 #  Hint: is 0 in the interval? A 99% CI gives the two-sided test at the 1% level.
 
 
 confint(reg, level = 0.99)      #                     0.5 %       99.5 %
 #log(mktval) -0.01992856   0.23841459    0 IN CI
 
 # RECALL: P = 0.0289
 #        At the 1% level, 0.03 > 0.010, so fail to reject H0.
 
 Answer: 0 is in the interval: fail to reject H0 at the 1% level, which matches problem 10. 
 
 #----------------------------------------------------------------------------------------------                
 