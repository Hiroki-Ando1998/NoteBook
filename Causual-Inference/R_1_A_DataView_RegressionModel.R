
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



#------------------------------------------------------------------------------------------(2) Regression model to adjust counfounders
fit_1 <- lm(wt82_71 ~ qsmk + + smokeintensity + age + sex + race, data = nhefs)
summary(fit_1)

ggplot(nhefs,　aes(x = smokeintensity, y = wt82_71, color = factor(qsmk))) +
  geom_point(alpha = 0.2) +
  geom_smooth(method = "lm", formula = y ~ x ) # +geom_smooth(method = "loess")



#------------------------------------------Effect modification
fit_2 <- lm(wt82_71 ~ qsmk + smokeintensity + qsmk:smokeintensity + age + sex + race, data = nhefs)
fit_2 <- lm(wt82_71 ~ qsmk*smokeintensity + age + sex + race, data = nhefs)
summary(fit_2)


#------------------------------------------------------------------------------------------------------Logistic model
lo_1 <- glm(disease ~ passive, data = ex_1[ex_1$personal ==0, ], family = binomial(link = “logit”)) 
Lo_lred <- glm(disease ~ 1, data = ex_1[ex_1$personal == 0, ], family = binomial(link = “logit”)[AH2] 
 
#The likelihood ratio test
library(mdscore)
lr.test(lo_lred, lo_1)
 
#compute the odds ratio
library(oddsratio)
or_glm(ex_1, lo_1, incr = list(passive = 1))









