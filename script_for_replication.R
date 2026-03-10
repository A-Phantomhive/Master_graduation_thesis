library("readxl")
library("dplyr")
library("psych")
library("lavaan")
library("interplot")
library("interactions")

# 导入数据 ----
data <- readxl::read_excel("Full_study_clear.xlsx")
nrow(data)

# 数据清洗 ----

data <- data %>%
  filter(
    fail_1 == 1,
    fail_2 == 2
  )
nrow(data)

# 全部转化为数值型----

data[] <- lapply(data, function(x) as.numeric(as.character(x)))

# 处理反向题
source("basic_psycho_calcu.R")
data <- data %>%
  mutate(
    dis_4 = reverse_scale(dis_4, 7),
    dis_5 = reverse_scale(dis_5, 7),
    help_1_r = reverse_scale(help_1, 7),
    help_2_r = reverse_scale(help_2, 7),
    help_3_r = reverse_scale(help_3, 7),
  )

# 计算内部一致性
alpha_warmth <- psych::alpha(data[, 7:12])
print(alpha_warmth)

alpha_competence <- psych::alpha(data[, 13:17])
print(alpha_competence)

alpha_disgust <- psych::alpha(data[, c("disgust_1", "disgust_2", "disgust_3")])
print(alpha_disgust)

alpha_anger <- psych::alpha(data[, c("anger_1", "anger_2", "anger_3")])
print(alpha_anger)

alpha_fear <- psych::alpha(data[, c("fear_1", "fear_2", "fear_3")])
print(alpha_fear)

alpha_pity <- psych::alpha(data[, c("pity_1", "pity_2", "pity_3")])
print(alpha_pity)

alpha_dis <- psych::alpha(data[, 35:39])
print(alpha_dis)




# 生成treatment变量----

data <- data %>%
  mutate(
    treatment_warm = case_when(
      Q1 == 1 ~ 1,    # Q1 对应 (1, 1)
      Q2 == 1 ~ 0,    # Q2 对应 (0, 1)
      Q3 == 1 ~ 1,    # Q3 对应 (1, 0)
      Q4 == 1 ~ 0,    # Q4 对应 (0, 0)
      TRUE ~ NA_real_ 
    ),
    treatment_positive = case_when(
      Q1 == 1 ~ 1,    # Q1 对应 (1, 1)
      Q2 == 1 ~ 1,    # Q2 对应 (0, 1)
      Q3 == 1 ~ 0,    # Q3 对应 (1, 0)
      Q4 == 1 ~ 0,    # Q4 对应 (0, 0)
      TRUE ~ NA_real_ 
    )
  )



# 操纵检验----
t.test(data$treatment_warm,data$mani_warm)
t.test(data$treatment_positive,data$mani_positive)

# 查看不同组的标准差----
data_warm <- data %>%
  filter(treatment_warm == 1)
sd_warm <- sd(data_warm$mani_warm)
sd_warm
data_cold <- data %>%
  filter(treatment_warm == 0)
sd_cold <- sd(data_cold$mani_warm)
sd_cold

data_posi <- data %>%
  filter(treatment_positive == 1)
sd_posi <- sd(data_posi$mani_positive)
sd_posi
data_nega <- data %>%
  filter(treatment_positive == 0)
sd_nega <- sd(data_nega$mani_positive)
sd_nega

# 计算各变量均值----

data <- data %>%
  mutate(
    warmth     = rowMeans(across(starts_with("warmth_")), na.rm = TRUE),
    competence = rowMeans(across(starts_with("competence_")), na.rm = TRUE),
    disgust    = rowMeans(across(starts_with("disgust_")), na.rm = TRUE),
    anger      = rowMeans(across(starts_with("anger_")), na.rm = TRUE),
    fear       = rowMeans(across(starts_with("fear_")), na.rm = TRUE),
    pity       = rowMeans(across(starts_with("pity_")), na.rm = TRUE),
    stigma     = rowMeans(across(starts_with("stigma_")), na.rm = TRUE),
    dis        = rowMeans(across(starts_with("dis_")), na.rm = TRUE),
    help       = rowMeans(across(starts_with("help_")), na.rm = TRUE),
    fami       = rowMeans(across(starts_with("fami_")), na.rm = TRUE)
  )


# 正式开始数据分析----

# >>>查看零阶相关----

# 生成一个只包含数值型变量的新数据框data_zero_cor
data_zero_cor <- data %>%
  dplyr::select(treatment_warm, treatment_positive, warmth, competence, disgust, anger, pity, fear, fami, dis)


# 计算相关系数、p 值和描述统计
cor_test_result <- corr.test(data_zero_cor, method = "pearson", adjust = "none")

# 查看相关系数矩阵
print(cor_test_result$r)

# 查看 p 值矩阵
print(cor_test_result$p)





# >>>定义回归路径----
model <- '
  warmth ~ treatment_warm + treatment_positive
  competence ~ treatment_warm + treatment_positive
  anger ~ warmth + competence
  fear ~ warmth + competence
  pity ~ warmth + competence
  disgust ~ warmth + competence
  dis ~  anger+pity+fear+disgust + fami
  warmth ~~ competence
  anger ~~ fear
  pity ~~ anger
  pity ~~ fear
  disgust ~~ pity
  disgust ~~ anger
  disgust ~~ fear
'

# 拟合路径模型
fit <- sem(model, data = data)

# 查看结果
summary(fit, fit.measures = TRUE, standardized = TRUE)






# 人口统计学变量分布
table(data$gender)
summary(data$gender)

table(data$age)
summary(data$age)

table(data$education)
summary(data$education)

table(data$income)
summary(data$income)

# 交互效应与可视化----

mod <- lm(dis ~ warmth * competence, data = data)
p <- interplot(m = mod, var1 = "warmth", var2 = "competence", hist = TRUE, pointwise = TRUE, ci.level = 0.95, partial.residuals = TRUE)
p + labs(
  x = "Competence",
  y = "Marginal Effect of Warmth",
  title = "Interaction: Warmth × Competence"
)

mod_2 <- aov(dis ~ warmth * competence + fami, data = data)
summary(mod_2)



p <- interact_plot(mod_2,
              pred = warmth,
              modx = competence,
              interval = TRUE,    # 显示置信区间
              int.type = "confidence",
              point.size = 3,
              point.col = "black") 

p