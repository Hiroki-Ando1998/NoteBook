
#library(ForCausality)
library(causaldata)

data(package = "causaldata")
#data("nhefs")
nhefs
View(nhefs_codebook)

# qsmk: QUIT SMOKING BETWEEN 1ST QUESTIONNAIRE AND 1982
# wt82_71: Weight change

#-----------------------------------------------------------------------------------------Data set of causaldata




#----------(1) Simple comparison
tapply(nhefs$wt82_71, nhefs$qsmk, mean, na.rm = TRUE)

#----------(2) adjusting counfounder
fit <- lm(wt82_71 ~ qsmk + age + sex + race + smokeintensity, data = nhefs)
summary(fit)

#----------(3) Prosperity score 
ps_model <- glm(qsmk ~ age + sex + race + smokeintensity, family = binomial(), data = nhefs)
nhefs$ps <- predict(ps_model, type = "response")


#----------(4) IPW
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
