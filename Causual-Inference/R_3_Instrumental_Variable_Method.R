
# when using instrumental variable method, measured confounders must be included.

#library(ForCausality)
library(causaldata)

#data(package = "causaldata")
#data("nhefs")
nhefs
#View(nhefs_codebook)

# qsmk: QUIT SMOKING BETWEEN 1ST QUESTIONNAIRE AND 1982
# wt82_71: Weight change

#-------------------------------------------------------------------------------------------------------------------Data set of causaldata


library(AER)

iv_model <- ivreg(
  wt82_71 ~ qsmk + age + race + smokeintensity | #sex is not included.
    sex + age + race + smokeintensity, #sex is used as an instrumental variable method
  data = nhefs
)

summary(iv_model)
confint(iv_model)

#この場合のIV推定量は、性別によって禁煙が促されたグループとそうでないグループの間で、純粋に性別による「強制的な曝露変動」がアウトカム（体重変化）に及ぼす"局所的な平均因果効果（LATE）"を表す。
#つまり、性別が禁煙を変動させた人たち（compliers）に限って、その禁煙が体重変化に与える効果を推定する。

#現実的な場面では、医師の指導とかになる。意思の指導によって曝露がランダムに決まって、その指示に従った集団での因果効果をみる。

#--------------------------------------------(1) Diagnostic

#操作変数法（Instrumental Variables method, IV）において、操作変数が「妥当」であると言えるためには、大きく分けて2つの条件を満たす必要があります。
#結論から言うと、「データで直接確認できること」と「理論的に信じるしかないこと（データでは証明できないこと）」に分かれます。

#1. 関連性 (Relevance): データで確認可能操作変数 $Z$ が内生変数 $X$ と十分に相関しているかという条件です。これはデータから統計的に確認できます。
#確認方法: 第一段階の回帰（$X$ を $Z$ と他の制御変数に回帰させる）におけるF統計量を確認します。
#基準: 一般的に $F > 10$（最近の基準ではより厳しく $F > 104.7$ など）であれば、弱い操作変数（Weak Instrument）の問題は回避できていると判断されます。

#2. 外生性・除外制約 (Exogeneity / Exclusion Restriction): データでは確認不可ここが最も重要かつ難しいポイントです。
#操作変数 $Z$ が誤差項 $u$ と相関せず、「$Z$ は $X$ を通じてのみ $Y$ に影響を与える」という条件です。
#なぜ確認できないのか: 誤差項 $u$ はそもそも「観測できない変数」の集まりだからです。
#$Z$ と $u$ の相関を計算しようにも、$u$ がデータに存在しないため、直接的な検定は不可能です。
#どう対応するか:理論的妥当性: 制度的な仕組みや自然実験の背景から、論理的に「$Z$ が $Y$ に直接影響を与えるルートがないこと」を説明する必要があります。
#DAG（有向非巡回グラフ）: 因果構造を可視化し、交絡因子が適切にブロックされているかを検討します。

summary(iv_model, diagnostics = TRUE)

# see "weak instruments" "statistic"


#--------------------------------------------(2) Sandwich SE
library(sandwich)
library(lmtest)

# robust covariance matrix
V <- vcovHC(iv_model, type = "HC1")

# robust SE
robust_se <- sqrt(diag(V))

# coefficients
beta <- coef(iv_model)

# 95% CI
lower <- beta - 1.96 * robust_se
upper <- beta + 1.96 * robust_se

# table
result <- data.frame(
  Estimate = beta,
  Robust_SE = robust_se,
  Lower95 = lower,
  Upper95 = upper
)

print(result)



