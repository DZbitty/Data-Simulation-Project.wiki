---
title: "Data Simulation Project"
author: "David Zablotny"
date: "May 18, 2017"
output: html_document
---

```{r setup, include=FALSE}
knitr::opts_chunk$set(echo = TRUE)
```

##A Novel Method of Measuring Sleep Duration to Assess Susceptability to the Common Cold
Sources: Behaviorally Assessed Sleep and Susceptability to the Common Cold
Aric A. Prather el al. SLEEP, Vol 38, No. 9, 2015, 1353:1359 
<https://academic.oup.com/sleep/article-lookup/doi/10.5665/sleep.4968#78064297>

####Introduction:

Previous studies by the same group had shown that short sleep duration and quality increased the liklihood of developing a cold using self-reported sleep metrics. The researchers wanted to confirm the previous study results using a more objective measurment, so they used wrist actigraphy to measure sleep duration and quality as well as using self-reported methods.

Participants were heathly adults (18-55 years old, N=164).Sleep measurements were taken over 7 consecutive days, after which participants were quarantined for 5 days and exposed to rhinovirus. Actigraphy measurement of sleep duration was predictive for likelihood of developing a cold, with shorter sleep duration increasing the odds. 

####Simulation Methodology:

Over 20 variables were measured in the study, including season of infection, income status and behavioral measurements. In the interests of time and simplification of the simulation some variables were excluded. The remaining variables were:

* Sex
* Age
* BMI
* (smoke) Smoking Status (daily smoker, yes/no)            
* (physact) Physical Activity (1hr/week, yes/no)                       
* (alcons) Alcohol Consumption (drinks/week)
* (preAbs) Pre-Challenge Antibody titer

Sleep measurements:

Diary:      
* (slpdur) Sleep Duration (hours)  
* (slpeff) Sleep Efficiency (time asleep vs. waking, %)

Actigraphy:

* (Aslpdur) Sleep Duration (hours)
* (Afrag) Sleep Fragmentation (time asleep (motionless) vs. movement, %)
####Data Generation:

Note: study provided mean, standard deviation and correlation coefficients for each variable used in simulation.

```{r}

generateDataset <- function(N)
{
  set.seed=1
  sex <- rbinom(n=N, size=1 ,prob = .427) # prob = % female
  age <- round(rnorm(N, mean=29.9, sd=10.9))
  ind <- which(18-age > 0) 
  age[ind] = age[ind] + 18 *1.4 # adjusted to fit study age range
  BMI <- round(rnorm(N, mean=27.4, sd=6.5))
  alcons <- round(rpois(N, lambda=4.5))
  physact <- rbinom(n=N, size=1, prob=.848) # prob = % engage in regular activity
  smoke <- rbinom(n=N, size=1, prob=.329) # prob = % current smoker
  preAbs <- round(rpois(N, lambda = 1.55))
  slpdur <- round(rnorm(N, mean=7.5, sd=1.2))
  slpeff <- round(rnorm(N, mean=96.1, sd=3.6))
  Afrag <- round(rnorm(N, mean=33.3, sd=13.4))
  Aslpdur <- round(1.05 * (preAbs-2.45)+5.8+rnorm(N, sd=1.1)) # adjusted to correlate with preAbs
  #(mean=5.8, sd=1.1))
  
  simulate_infection <- function(Aslpdur, smoke, alcons, physact)
  {
      logistic <- function(t) 1 / (1 + exp(-t))
      score <- 0.64*smoke + 0.76*alcons -.44*Aslpdur -.2*physact  
    
      prob <- logistic(score)
    
      result <- ifelse(runif(length(prob)) < prob, "Y", "N")
      return(result)
  }
    
  infected <- simulate_infection(Aslpdur, smoke, alcons, physact)
  
  df <- data.frame(sex,age,BMI,alcons, physact, smoke, preAbs, slpdur, slpeff, Aslpdur, Afrag, infected)
  
  return(df)
}
  
study.df <- generateDataset(150)

```

####Analysis
Logistic Regression of Full Model:

```{r, eval=F}
fit_main <- glm(infected~., family = "binomial", data = study.df)
summary(fit_main)

Call:
glm(formula = infected ~ ., family = "binomial", data = study.df)

Deviance Residuals: 
    Min       1Q   Median       3Q      Max  
-1.7498  -0.6556  -0.3015   0.5838   2.4230  

Coefficients:
             Estimate Std. Error z value Pr(>|z|)    
(Intercept)  4.837823   5.936663   0.815 0.415126    
sex          0.223772   0.455826   0.491 0.623487    
age          0.013619   0.029776   0.457 0.647406    
BMI          0.039044   0.041854   0.933 0.350882    
alcons       0.309502   0.122472   2.527 0.011500 *  
physact     -0.629093   0.684269  -0.919 0.357904    
smoke        1.547682   0.465823   3.322 0.000892 ***
preAbs      -0.197521   0.276122  -0.715 0.474399    
slpdur      -0.288991   0.214237  -1.349 0.177360    
slpeff      -0.031450   0.059338  -0.530 0.596104    
Aslpdur     -0.721871   0.221623  -3.257 0.001125 ** 
Afrag       -0.004805   0.015896  -0.302 0.762436    
---
Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

(Dispersion parameter for binomial family taken to be 1)

    Null deviance: 186.52  on 149  degrees of freedom
Residual deviance: 125.41  on 138  degrees of freedom
AIC: 149.41

Number of Fisher Scoring iterations: 5

```
Actigraphy sleep duration is strongly (-0.72 coefficient) negatively correlated with infection status, but smoking status is also positively correlated.

Logistic Regression of Model less Smoking Status:
```{r, eval=F}
fit_less_smoke <- glm(infected~. -smoke, family="binomial", data = study.df)
summary(fit_less_smoke)

Call:
glm(formula = infected ~ . - smoke, family = "binomial", data = study.df)

Deviance Residuals: 
    Min       1Q   Median       3Q      Max  
-2.0309  -0.7489  -0.3538   0.7921   2.1865  

Coefficients:
            Estimate Std. Error z value Pr(>|z|)   
(Intercept)  4.66678    5.67826   0.822  0.41115   
sex          0.21708    0.43633   0.498  0.61883   
age          0.01441    0.02862   0.504  0.61461   
BMI          0.03052    0.03920   0.779  0.43624   
alcons       0.30116    0.10938   2.753  0.00590 **
physact     -0.58745    0.66652  -0.881  0.37812   
preAbs      -0.22089    0.28053  -0.787  0.43105   
slpdur      -0.19991    0.19881  -1.006  0.31463   
slpeff      -0.02692    0.05599  -0.481  0.63072   
Aslpdur     -0.69064    0.21836  -3.163  0.00156 **
Afrag       -0.01007    0.01474  -0.683  0.49463   
---
Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

(Dispersion parameter for binomial family taken to be 1)

    Null deviance: 186.52  on 149  degrees of freedom
Residual deviance: 137.32  on 139  degrees of freedom
AIC: 159.32

Number of Fisher Scoring iterations: 5
```
Here actigraphy sleep duration correlation is about the same as the previous model (-.69), while alcohol consumption is positively correlated (0.30) with infection status.


Logistic Regression of Model less Smoking Status and Alcohol Consumption:
```{r, eval=F}
fit_less_smk_alk <- glm(infected~. -smoke -alcons, family="binomial", data = study.df)
summary(fit_less_smk_alk)

Call:
glm(formula = infected ~ . - smoke - alcons, family = "binomial", 
    data = study.df)

Deviance Residuals: 
    Min       1Q   Median       3Q      Max  
-1.9473  -0.7732  -0.3931   0.8719   2.2046  

Coefficients:
            Estimate Std. Error z value Pr(>|z|)    
(Intercept)  3.78640    5.37530   0.704 0.481179    
sex          0.34236    0.42442   0.807 0.419863    
age          0.02069    0.02698   0.767 0.443278    
BMI          0.01713    0.03730   0.459 0.645972    
physact     -0.74644    0.66173  -1.128 0.259316    
preAbs      -0.16549    0.26545  -0.623 0.533003    
slpdur      -0.25475    0.19158  -1.330 0.183603    
slpeff       0.00651    0.05148   0.126 0.899362    
Aslpdur     -0.71705    0.21007  -3.413 0.000642 ***
Afrag       -0.01488    0.01418  -1.049 0.293958    
---
Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

(Dispersion parameter for binomial family taken to be 1)

    Null deviance: 186.52  on 149  degrees of freedom
Residual deviance: 145.52  on 140  degrees of freedom
AIC: 165.52

Number of Fisher Scoring iterations: 5
```
Here actigraphy sleep duration correlation is about the same as the previous model (-.72), with no other variables signifigantly correlated.

But there's a problem: for each consecutive model, the AIC value has gone up! When comparing models, a lower AIC value indicates a better fit. Let's confim using the logisticPseudoR2s function:

```{r, eval=F}
logisticPseudoR2s <- function(LogModel) {
  dev <- LogModel$deviance 
  nullDev <- LogModel$null.deviance 
  modelN <-  length(LogModel$fitted.values)
  R.l <-  1 -  dev / nullDev
  R.cs <- 1- exp ( -(nullDev - dev) / modelN)
  R.n <- R.cs / ( 1 - ( exp (-(nullDev / modelN))))
  cat("Pseudo R^2 for logistic regression\n")
  cat("Hosmer and Lemeshow R^2  ", round(R.l, 3), "\n")
  cat("Cox and Snell R^2        ", round(R.cs, 3), "\n")
  cat("Nagelkerke R^2           ", round(R.n, 3),    "\n")
}

> logisticPseudoR2s(fit_main)
Pseudo R^2 for logistic regression
Hosmer and Lemeshow R^2   0.328 
Cox and Snell R^2         0.335 
Nagelkerke R^2            0.47 

> logisticPseudoR2s(fit_less_smoke)
Pseudo R^2 for logistic regression
Hosmer and Lemeshow R^2   0.264 
Cox and Snell R^2         0.28 
Nagelkerke R^2            0.393 

> logisticPseudoR2s(fit_less_smk_alk)
Pseudo R^2 for logistic regression
Hosmer and Lemeshow R^2   0.22 
Cox and Snell R^2         0.239 
Nagelkerke R^2            0.336 

```
The more variables taken away, the lower the pseudo R^2 values. It looks like the best model is the full model. The negative correlation is higher between actigraphy sleep duration and infection status compared to the study (-0.72 vs. -044), but this could be related to the variables that were excluded.

The study also lumped actigraphy-based sleep duration into quartiles, <5 hours, 5 to 6 hours, 6 to 7 hours and >7 hours, so this was also included in the simulation:
```{r}
study2.df <- study.df
study2.df$Aslpdur_f <- factor( rep("<5",nrow(study2.df)), ordered=T,levels =c("<5", "5-6", "6.01-7", ">7"))
study2.df$Aslpdur_f[study2.df$Aslpdur<5] <- "<5"
study2.df$Aslpdur_f[study2.df$Aslpdur>=5 & study2.df$Aslpdur<=6] <- "5-6"
study2.df$Aslpdur_f[study2.df$Aslpdur>=6.01 & study2.df$Aslpdur<=7] <- "6.01-7"
study2.df$Aslpdur_f[study2.df$Aslpdur>7] <- ">7"
```

The resulting comparison of infection to quartile sleep duration was similar to study results:

```{r, echo=F}
library(ggplot2)
Aslpdur_plot <- ggplot(study2.df, aes(x=Aslpdur_f))
Aslpdur_plot + geom_bar(aes(fill=infected),position = "dodge")+ labs(title="Infection vs. Actigraphy Sleep Duration", x="Sleep Duration (hours)")
```

With <5 hours of sleep, ~35% of participants were infected. Between 5 and 6 hours, ~20% were infected. Between 6 and 7 hours ~6% were infected, and for >7 hours ~3% were infected.
(Original study: <5 h = ~45%, 5-6 h = ~30%, 6-7 h = ~20%, >7 h = ~17%)


