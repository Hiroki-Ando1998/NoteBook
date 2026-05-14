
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
nhefs$w <- ifelse(nhefs$qsmk == 1, 1 / nhefs$ps, 1 / (1 - nhefs$ps))

IPW <- weighted.mean(nhefs$wt82_71[nhefs$qsmk == 1], nhefs$w[nhefs$qsmk == 1], na.rm = TRUE)-
  weighted.mean(nhefs$wt82_71[nhefs$qsmk == 0], nhefs$w[nhefs$qsmk == 0], na.rm = TRUE)
print(IPW)
