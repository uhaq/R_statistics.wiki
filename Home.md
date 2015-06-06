Welcome to the R_statistics wiki!
#Note some symbols may not be converted properly in this wiki 
http://lib.stat.cmu.edu/DASL/Datafiles/magadsdat.html

a) Define the factor, factor levels, treatment, and response variate for this study?

The factor in this study is the education level.
There are 3 factor levels for education which are: high =1, medium=2, low=3.
The treatment is the education type.
The response variate for this model is the number of 3 syllables in each treatment level 

b) Blocking has not been used in this study. 

Randomization in this study has been used since we are applied the same treatment to magazines from different categories 1~9. 

Replication has been used by applying treatment of education level to each of the 18 advertisements. 



c) 

Response Model:
 Yij = µ + I + Rij    |  Rij ~ G(0,σ) for i=1,2,3  j=1,….,18

There are 3 treatments and 18 observations in each study. 

d) #generating an anova table using the method provided on page VI-6

> dataedu<-read.csv("Assignmentdata.csv")
> attach(dataedu)
> head(dataedu)
  WDS SEN X3SYL MAG GROUP
1 205   9    34   1     1
2 203  20    21   1     1
3 229  18    37   1     1
4 208  16    31   1     1
5 146   9    10   1     1
6 230  16    24   1     1
> #since the every 18 observations belong to one education level(treatment), I will parse the data to each group 
> g1 <- list(X3SYL[1:18],GROUP[1:18]) 
> g2 <- list(X3SYL[19:36],GROUP[19:36]) 
> g3 <- list(X3SYL[37:54],GROUP[37:54])
> mean(g1[[1]]) #group 1 with highest education 
[1] 18.11111
> mean(g2[[1]]) #group 2 with medium education
[1] 11.16667
> mean(g3[[1]]) #group 3 with lowest education++
[1] 14.27778
> r =18
> Y_bar_all_t <- (mean(g1[[1]])+mean(g2[[1]])+mean(g3[[1]]))/3
> Y_bar_all_t 
[1] 14.51852
> sum_sqr_trt <- *(((mean(g1[[1]]))-Y_bar_all_t)^2+((mean(g2[[1]]))-Y_bar_all_t)^2+  ((mean(g3[[1]]))-Y_bar_all_t)^2 )
> sum_sqr_trt_f <- sum_sqr_trt *r
> sum_sqr_trt_f
[1] 435.5926

> meansqr_trt <- sum_sqr_trt_f/(3-1)
> meansqr_trt 
[1] 217.7963

> res_sum_sqr_g1 <- sum((g1[[1]]-mean(g1[[1]])*unit_vector)^2) 
> res_sum_sqr_g2 <- sum((g2[[1]]-mean(g2[[1]])*unit_vector)^2) 
> res_sum_sqr_g3 <- sum((g3[[1]]-mean(g3[[1]])*unit_vector)^2) 
> RSS_all <- res_sum_sqr_g1 +res_sum_sqr_g2 +res_sum_sqr_g3
> RSS_all
[1] 5781.889

> RSS_all_meansqr <- RSS_all/(3*(18-1))
> RSS_all_meansqr
[1] 113.3704


> sd(g1[[1]])
[1] 12.0971
> sd(g2[[1]])
[1] 9.75735
> sd(g3[[1]])
[1] 9.928009






ANOVA Table 
Source 	Sum of Sqr	Dg of freedom	Mean Sqr	Ratio to resids
Treatments	435.5926	2	217.7963	1.921104
Residuals	5781.889	51	113.3704	
Total 	6217.482	53		

Comments:

SS(treatment) & SS(Residuals) have been calculated using the R codes above.




e) Using Anova to test the hypothesis that there is no difference in the effect of advertisement readability among the 3 education levels.  

Step 1: 
Assumption
Ho: I+2+3 = 0 

Step 2: 
Find the estimate and the sd of the corresponding estimator: 
^I-^2-^3 = Ф
> dif_treat = mean(g1[[1]])-mean(g2[[1]])-mean(g3[[1]])
> dif_treat
[1] -7.333333
>sigma_hat = sqrt(((length(g1[[1]])-1)*(sd(g1[[1]])^2)+ (length(g2[[1]])-1)*(sd(g2[[1]])^2) + (length(g3[[1]]-1)*(sd(g3[[1]])^2))/(54-3)) #using formula to find sigma with 3 treatments 
> sigma_hat
[1] 10.64755
 
> sd_diff_treat <- (sigma_hat) *sqrt(3/18)
> sd_diff_treat 
[1] 4.346845

Step 3: 
We now calculate the discrepancy measure d
> mod <- function(x) {  #function to find the mod of any number
+ if(x<0){
+ return(-1*x)}
+ else 
+ return(x)}

> discrepency_m <- mod(dif_treat-0)/sd_diff_treat
