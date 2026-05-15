
# Moidified possison regression

#For rare prevalence, odds ratio (OR) represents risk ratio
# Prevalence < 5% : 	logisticで十分
# Prevalence < 5–10%  :	OR/RR比較した方が良い
# Prevalence < 10% :	RR推定を真剣に考える

#疫学では：OR≈RRが成り立つ条件として：p0*(OR−1)≪1, p0=baseline risk

# case-control studyではoutcome dependentでrisk が直接推定不能なので OR が自然
# logistic は：likelihood が綺麗、probability が0–1、convergence が強いのでかなり robust

# Cohort study/RCTではRisk ratioが直感的





#library(ForCausality)
library(causaldata)

#data(package = "causaldata")
#data("nhefs")
nhefs
#View(nhefs_codebook)

# qsmk: QUIT SMOKING BETWEEN 1ST QUESTIONNAIRE AND 1982: Exposed 
# wt82_71: Weight change                               : Outcome    

#-------------------------------------------------------------------------------------------------------------------Data set of causaldata

Prevalence <- mean(nhefs$qsmk, na.rm = TRUE)
print(Prevalence)



library(sandwich)
library(lmtest)

mod_poisson <- glm(qsmk ~ smokeintensity + age + sex + race, family = poisson(link = "log"), data = nhefs)

coeftest(mod_poisson, vcov = sandwich)

exp(coef(mod_poisson))

#-----------------------------Sandwich variance assumes normal distribution for estimated parameters
V <- sandwich(mod_poisson)
beta <- coef(mod_poisson)

# robust standard errors
se <- sqrt(diag(V))
lower <- beta - 1.96 * se  #95% interval
upper <- beta + 1.96 * se  #95% interval

# transform to RR scale
RR <- exp(beta)
RR_lower <- exp(lower)
RR_upper <- exp(upper)

# summary table
result <- data.frame(
  Estimate = RR,
  Lower95 = RR_lower,
  Upper95 = RR_upper
)

print(result)





