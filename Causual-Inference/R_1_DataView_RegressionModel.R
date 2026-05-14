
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



#----------(2) Regression model to adjust counfounders
fit_1 <- lm(wt82_71 ~ qsmk + + smokeintensity + age + sex + race, data = nhefs)
summary(fit_1)

# Effect modification
fit_2 <- lm(wt82_71 ~ qsmk + smokeintensity + qsmk:smokeintensity + age + sex + race, data = nhefs)
fit_2 <- lm(wt82_71 ~ qsmk*smokeintensity + age + sex + race, data = nhefs)
summary(fit_2)












