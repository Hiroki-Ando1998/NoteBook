
#library(ForCausality)
library(causaldata)

data(package = "causaldata")
#data("nhefs")
nhefs
View(nhefs_codebook)

# qsmk: QUIT SMOKING BETWEEN 1ST QUESTIONNAIRE AND 1982
# wt82_71: Weight change

#-----------------------------------------------------------------------------------------Data set of causaldata

#------Prosperity score 
ps_model <- glm(qsmk ~ age + sex + race + smokeintensity, family = binomial(), data = nhefs)
nhefs$ps <- predict(ps_model, type = "response")


#----------IPW
nhefs$w <- ifelse(nhefs$qsmk == 1, 1 / nhefs$ps, 1 / (1 - nhefs$ps)) #inverse wieghted probability

#Hájek estimator
EY1 <- weighted.mean(nhefs$wt82_71[nhefs$qsmk == 1], nhefs$w[nhefs$qsmk == 1]) #qsmk == 1の人を対象
EY0 <- weighted.mean(nhefs$wt82_71[nhefs$qsmk == 0], nhefs$w[nhefs$qsmk == 0]) #qsmk == 0の人を対象

IPW <- EY1 - EY0
print(IPW)

#Horvitz–Thompson:
n <- nrow(nhefs)

EY1_HT <- sum(nhefs$qsmk * nhefs$wt82_71 / nhefs$ps,na.rm = TRUE) / n
EY0_HT <- sum((1 - nhefs$qsmk) * nhefs$wt82_71 / (1 - nhefs$ps), na.rm = TRUE) / n
IPW_HT <- EY1_HT - EY0_HT
print(IPW_HT)



#------------------------------------------(1) Boot strap
set.seed(123)
B <- 1000

boot_est <- numeric(B)
n <- nrow(nhefs)
for(b in 1:B){
  idx <- sample(1:n, n, replace = TRUE)
  dat_b <- nhefs[idx, ]
  #------------------------------------------------propensity score model
  ps_model_b <- glm(qsmk ~ age + sex + race + smokeintensity, family = binomial(), data = dat_b)
  dat_b$ps <- predict(ps_model_b, type = "response")

  #-----------------------------------------------HT estimator
  EY1_b <- sum(dat_b$qsmk * dat_b$wt82_71 / dat_b$ps, na.rm = TRUE) / n
  EY0_b <- sum((1 - dat_b$qsmk) * dat_b$wt82_71 / (1 - dat_b$ps), na.rm = TRUE) / n
  boot_est[b] <- EY1_b - EY0_b
}

mean(boot_est)
quantile(boot_est, c(0.025, 0.50, 0.975))
hist(boot_est)


#------------------------------------------(2) sandwich（ロバスト分散）



