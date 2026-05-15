

# L20-88: parametric g-formula



#library(ForCausality)
library(causaldata)

#data(package = "causaldata")
#data("nhefs")
nhefs
#View(nhefs_codebook)

# qsmk: QUIT SMOKING BETWEEN 1ST QUESTIONNAIRE AND 1982: Exposed 
# wt82_71: Weight change                               : Outcome    

#-------------------------------------------------------------------------------------------------------------------Data set of causaldata

#-------Outcome regression
outcome_model <- lm(wt82_71 ~ qsmk + age + sex + race + smokeintensity, data = nhefs)
summary(outcome_model)


#---------------------------------------------- Predicted potential outcomes
dat1 <- nhefs
dat1$qsmk <- 1

dat0 <- nhefs
dat0$qsmk <- 0

nhefs$m1 <- predict(outcome_model, newdata = dat1) #If all people are exposed
nhefs$m0 <- predict(outcome_model, newdata = dat0) #If all people are not exposed

g_estimator <- mean(nhefs$m1 - nhefs$m0, na.rm =TRUE)
print(g_estimator)



#--------------------------------------------------------------------- Bootstrap confidence interval for 
set.seed(123)

B <- 1000
n <- nrow(nhefs)
boot_aipw <- numeric(B)

for(b in 1:B){
  #-------------------------------- Bootstrap sample
  idx <- sample(1:n, n, replace = TRUE)
  dat_b <- nhefs[idx, ]
  
  #-------------------------------- Outcome regression
  outcome_model_b <- lm(
    wt82_71 ~ qsmk + age + sex + race + smokeintensity,
    data = dat_b
  )
  
  #-------------------------------- Predict potential outcomes
  dat1_b <- dat_b
  dat1_b$qsmk <- 1
  
  dat0_b <- dat_b
  dat0_b$qsmk <- 0
  
  dat_b$m1 <- predict(outcome_model_b, newdata = dat1_b)
  dat_b$m0 <- predict(outcome_model_b, newdata = dat0_b)
  

  boot_aipw[b] <- mean(dat_b$m1 - dat_b$m0, na.rm = TRUE)
}

#------------------------------------------------ Bootstrap results


mean(boot_aipw)
quantile(boot_aipw, probs = c(0.025, 0.5, 0.975), na.rm = TRUE)

# bootstrap standard error
sd(boot_aipw, na.rm = TRUE)

# histogram
hist(
  boot_aipw,
  breaks = 30,
  main = "Bootstrap distribution of AIPW estimator",
  xlab = "AIPW estimate"
)




