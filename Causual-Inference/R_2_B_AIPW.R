


#library(ForCausality)
library(causaldata)

#data(package = "causaldata")
#data("nhefs")
nhefs
#View(nhefs_codebook)

# qsmk: QUIT SMOKING BETWEEN 1ST QUESTIONNAIRE AND 1982
# wt82_71: Weight change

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


#------Propensity score 
ps_model <- glm(qsmk ~ age + sex + race + smokeintensity, family = binomial(), data = nhefs)
nhefs$ps <- predict(ps_model, type = "response")



#------------------------------------------------ AIPW estimator

A <- nhefs$qsmk     #Exposed
Y <- nhefs$wt82_71  #Outcome
e <- nhefs$ps       #Propensity score

m1 <- nhefs$m1      #Prediction
m0 <- nhefs$m0      #Prediction



mu1 <- mean(A * Y / e + (1 - A/e) * m1, na.rm = TRUE)
mu0 <- mean((1 - A) * Y / (1 - e) + (1 - (1-A)/(1-e)) * m0, na.rm = TRUE)

AIPW <- mu1 - mu0
print(AIPW)




#------------------------------------------------ Bootstrap confidence interval for AIPW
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
  
  #-------------------------------- Propensity score model
  ps_model_b <- glm(qsmk ~ age + sex + race + smokeintensity, family = binomial(), data = dat_b)
  dat_b$ps <- predict(ps_model_b, type = "response")
  
  #-------------------------------- AIPW estimator
  A <- dat_b$qsmk
  Y <- dat_b$wt82_71
  e <- dat_b$ps
  
  m1 <- dat_b$m1
  m0 <- dat_b$m0
  
  mu1 <- mean(A * Y / e + (1 - A/e) * m1, na.rm = TRUE)
  mu0 <- mean((1 - A) * Y / (1 - e) + (1 - (1-A)/(1-e)) * m0, na.rm = TRUE)
  boot_aipw[b] <- mu1 - mu0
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



