
# Researcher: Alejandro Fallas Godinez
# E-mail: jose-alejandro.fallas-godinez.1@ulaval.ca 

# Note. For each question, clean your console and R enviroment, 
# upload the data set, and perform the analysis separately.


################################################################# 
#                                                               #
#                       Question 1                              #
#                                                               #   
#################################################################

library(tidyverse)
library(afex)       
library(rstatix)  
library(dplyr)
library(car)        
library(ggplot2)
library(ggpubr)
library(readxl)

##############----------- Short Pauses -----------##############

#---------------------------
# 1. Prepare the data
#---------------------------

Data <- read_excel("Sample_POA_IE_2024.xlsx")

Data <- Data %>%
  mutate(
    pronunciation_score = gsub("\\+", "", pronunciation_score),
    vocab_score = gsub("\\+", "", vocab_score),
    grammar_score = gsub("\\+", "", grammar_score),
    fluency_score = gsub("\\+", "", fluency_score),
    pronunciation_score = factor(pronunciation_score, levels = c("A1", "A2", "B1", "B2", "C1")),
    vocab_score = factor(vocab_score, levels = c("A1", "A2", "B1", "B2", "C1")),
    grammar_score = factor(grammar_score, levels = c("A1", "A2", "B1", "B2", "C1")),
    fluency_score = factor(fluency_score, levels = c("A1", "A2", "B1", "B2", "C1")))

data_long <- Data %>%
  select(Final_Grade, ID_unit, T1_SP, T2_SP, T3_SP) %>%
  pivot_longer(
    cols = starts_with("T"),
    names_to = "Task",
    values_to = "Pauses") %>%
  mutate(
    Task = factor(Task,
                  levels = c("T1_SP", "T2_SP", "T3_SP"),
                  labels = c("T1", "T2", "T3")),
    Score = factor(Final_Grade))

data_long$Final_Grade<-as.factor(data_long$Final_Grade)

#---------------------------
# 2. Explore the data
#---------------------------

data_long %>%
  group_by(Final_Grade, Task) %>%
  get_summary_stats(Pauses, type = "mean_sd")

ggboxplot(
  data_long, x = "Task", y = "Pauses",
  color = "Final_Grade", palette = "jco")

data_long %>%
  group_by(Final_Grade) %>%
  get_summary_stats(Pauses, type = "mean_sd")

ggboxplot(
  data_long, x = "Final_Grade", y = "Pauses",
  color = "Final_Grade", palette = "jco")


# 3. Repeated measures ANOVA ()
model <- aov(Pauses ~ Task+Final_Grade + Error(ID_unit/Task), data = data_long)
resid_model <- model[["Within"]][["residuals"]]

shapiro.test(resid_model)
qqnorm(resid_model); qqline(resid_model, col = "red")

# Sphericity
anova_test(data = data_long, dv = Pauses, wid = ID_unit, within = Task)
# p < 0.05 → sphericity violated → report corrected p-values (GG/HF).

# Homogeneity of variances
leveneTest(Pauses ~ Final_Grade, data = data_long)
# p < 0.05 → heterogeneity (can report Welch correction or use robust/nonparametric methods)


#---------------------------
# 3. Friedman Test
#---------------------------

friedman_results <- data_long %>%
  group_by(Final_Grade) %>%
  friedman_test(Pauses ~ Task | ID_unit)

friedman_results

pairwise_results <- data_long %>%
  group_by(Final_Grade) %>%
  wilcox_test(Pauses ~ Task, paired = TRUE, p.adjust.method = "bonferroni") %>%
  add_significance() %>%
  left_join(
    data_long %>%
      group_by(Final_Grade) %>%
      wilcox_effsize(Pauses ~ Task, paired = TRUE),
    by = c("Final_Grade", "group1", "group2"))

options(scipen = 999)
pairwise_results[,c(1,3,4,6,7,9,12,15)]

data_long %>%
  group_by(Final_Grade,Task) %>%
  get_summary_stats(Pauses, type = "mean")

data_long %>%
  group_by(Final_Grade, Task) %>%
  filter(Final_Grade %in% c("B1", "C1")) %>% 
  summarise(mean_pauses = mean(Pauses), se = sd(Pauses)/sqrt(n()), .groups = "drop") %>%
  ggplot(aes(x = Task, y = mean_pauses, fill = Task)) +
  geom_col(position = "dodge") +
  geom_errorbar(aes(ymin = mean_pauses - se, ymax = mean_pauses + se), width = 0.2) +
  facet_wrap(~Final_Grade) +
  theme_minimal(base_size = 14) +
  ylim(0, 8) +
  labs(y = "Mean Short Pauses", x = "Task")+
  scale_fill_manual(
    values = c("T1" = "navy", "T2" = "steelblue1", "T3" = "gray60"))+
  theme(legend.position = "none")


#---------------------------
# 5. Kruskall-Wallis Test
#---------------------------

DataMean <- data_long %>%
  group_by(ID_unit, Final_Grade) %>%
  summarise(mean_pauses = mean(Pauses, na.rm = TRUE), .groups = "drop")

kruskal_results <- DataMean %>%
  kruskal_test(mean_pauses ~ Final_Grade)

kruskal_results


posthoc_results <- DataMean %>%
  dunn_test(mean_pauses ~ Final_Grade, p.adjust.method = "bonferroni") %>%
  add_significance()

L<-posthoc_results %>%
  mutate(
    statistic = format(statistic, scientific = FALSE, digits = 3),
    p = format(p, scientific = FALSE, digits = 3),
    p.adj = format(p.adj, scientific = FALSE, digits = 3))


DataMean %>%
  group_by(Final_Grade) %>%
  get_summary_stats(mean_pauses, type = "median_mad")


ggplot(DataMean, aes(x = Final_Grade, y = mean_pauses, fill = Final_Grade)) +
  geom_boxplot(outlier.shape = 21, alpha = 0.7) +
  theme_minimal(base_size = 14) +
  labs(y = "Mean Short Pauses", x = "Fluency Test Score") +
  scale_fill_manual(values = c(
    "A2" = "gold1", 
    "B1" = "navyblue", 
    "B2" = "steelblue1", 
    "C1" = "gray60")) +
  stat_compare_means(
    method = "kruskal.test", 
    label.y = max(data_long$Pauses) * 1.05) +
  stat_compare_means(
    method = "wilcox.test", 
    comparisons = list(c("A2","B1"), c("A2","B2"), c("A2","C1")),  
    label = "p.signif", 
    hide.ns = FALSE)  +
  theme(legend.position = "none")    


##############----------- Medium Pauses -----------##############

#---------------------------
# 1. Prepare the data
#---------------------------

Data <- read_excel("Sample_POA_IE_2024.xlsx")

Data <- Data %>%
  mutate(
    pronunciation_score = gsub("\\+", "", pronunciation_score),
    vocab_score = gsub("\\+", "", vocab_score),
    grammar_score = gsub("\\+", "", grammar_score),
    fluency_score = gsub("\\+", "", fluency_score),
    pronunciation_score = factor(pronunciation_score, levels = c("A1", "A2", "B1", "B2", "C1")),
    vocab_score = factor(vocab_score, levels = c("A1", "A2", "B1", "B2", "C1")),
    grammar_score = factor(grammar_score, levels = c("A1", "A2", "B1", "B2", "C1")),
    fluency_score = factor(fluency_score, levels = c("A1", "A2", "B1", "B2", "C1")))

data_long <- Data %>%
  select(Final_Grade, ID_unit, T1_MP, T2_MP, T3_MP) %>%
  pivot_longer(cols = starts_with("T"),
               names_to = "Task",
               values_to = "Pauses") %>%
  mutate(Task = factor(Task,
                       levels = c("T1_MP", "T2_MP", "T3_MP"),
                       labels = c("T1", "T2", "T3")),
         Score = factor(Final_Grade))

#---------------------------
# 2. Explore the data
#---------------------------

data_long %>%
  group_by(Final_Grade, Task) %>%
  get_summary_stats(Pauses, type = "mean_sd")

ggboxplot(
  data_long, x = "Task", y = "Pauses",
  color = "Final_Grade", palette = "jco")

data_long %>%
  group_by(Final_Grade) %>%
  get_summary_stats(Pauses, type = "mean_sd")

ggboxplot(
  data_long, x = "Final_Grade", y = "Pauses",
  color = "Final_Grade", palette = "jco")


# 3. Repeated measures ANOVA ()
model <- aov(Pauses ~ Task+Final_Grade + Error(ID_unit/Task), data = data_long)
resid_model <- model[["Within"]][["residuals"]]

shapiro.test(resid_model)
qqnorm(resid_model); qqline(resid_model, col = "red")

# Sphericity
anova_test(data = data_long, dv = Pauses, wid = ID_unit, within = Task)
# p < 0.05 → sphericity violated → report corrected p-values (GG/HF).

# Homogeneity of variances
leveneTest(Pauses ~ Final_Grade, data = data_long)
# p < 0.05 → heterogeneity (can report Welch correction or use robust/nonparametric methods)


#---------------------------
# 3. Friedman Test
#---------------------------

friedman_results <- data_long %>%
  group_by(Final_Grade) %>%
  friedman_test(Pauses ~ Task | ID_unit)

friedman_results

pairwise_results <- data_long %>%
  group_by(Final_Grade) %>%
  wilcox_test(Pauses ~ Task, paired = TRUE, p.adjust.method = "bonferroni") %>%
  add_significance() %>%
  left_join(
    data_long %>%
      group_by(Final_Grade) %>%
      wilcox_effsize(Pauses ~ Task, paired = TRUE),
    by = c("Final_Grade", "group1", "group2"))


pairwise_results[,-2]


#data_long %>%
#  group_by(Final_Grade, Task) %>%
#  filter(Final_Grade %in% c("B1")) %>% 
#  summarise(mean_pauses = mean(Pauses), se = sd(Pauses)/sqrt(n()), .groups = "drop") %>%
#  ggplot(aes(x = Task, y = mean_pauses, fill = Task)) +
#  geom_col(position = "dodge") +
#  geom_errorbar(aes(ymin = mean_pauses - se, ymax = mean_pauses + se), width = 0.2) +
#  facet_wrap(~Final_Grade) +
#  theme_minimal(base_size = 14) +
#  labs(y = "Mean Total Pauses", x = "Task")+
#  scale_fill_manual(
#    values = c("T1" = "navy", "T2" = "steelblue1", "T3" = "gray60"))+
#  theme(legend.position = "none")


#---------------------------
# 5. Kruskall-Wallis Test
#---------------------------

DataMean <- data_long %>%
  group_by(ID_unit, Final_Grade) %>%
  summarise(mean_pauses = mean(Pauses, na.rm = TRUE), .groups = "drop")

kruskal_results <- DataMean %>%
  kruskal_test(mean_pauses ~ Final_Grade)

kruskal_results

posthoc_results <- DataMean %>%
  dunn_test(mean_pauses ~ Final_Grade, p.adjust.method = "bonferroni") %>%
  add_significance()

posthoc_results %>%
  mutate(
    statistic = format(statistic, scientific = FALSE, digits = 3),
    p = format(p, scientific = FALSE, digits = 3),
    p.adj = format(p.adj, scientific = FALSE, digits = 3))


DataMean %>%
  group_by(Final_Grade) %>%
  get_summary_stats(mean_pauses, type = "median_mad")


ggplot(DataMean, aes(x = Final_Grade, y = mean_pauses, fill = Final_Grade)) +
  geom_boxplot(outlier.shape = 21, alpha = 0.7) +
  theme_minimal(base_size = 14) +
  labs(y = "Mean Medium Pauses", x = "General Test Score") +
  scale_fill_manual(values = c(
    "A2" = "gold1", 
    "B1" = "navyblue", 
    "B2" = "steelblue1", 
    "C1" = "gray60")) +
  stat_compare_means(
    method = "kruskal.test", 
    label.y = max(data_long$Pauses) * 1.05) +
  stat_compare_means(
    method = "wilcox.test", 
    comparisons = list(c("A2","B1"), c("A2","C1"), c("B1","B2"), c("B1","C1")),  
    label = "p.signif", 
    hide.ns = FALSE)+
  theme(legend.position = "none")    



##############----------- Long Pauses -----------##############

#---------------------------
# 1. Prepare the data
#---------------------------

Data <- read_excel("Sample_POA_IE_2024.xlsx")

Data <- Data %>%
  mutate(
    pronunciation_score = gsub("\\+", "", pronunciation_score),
    vocab_score = gsub("\\+", "", vocab_score),
    grammar_score = gsub("\\+", "", grammar_score),
    fluency_score = gsub("\\+", "", fluency_score),
    pronunciation_score = factor(pronunciation_score, levels = c("A1", "A2", "B1", "B2", "C1")),
    vocab_score = factor(vocab_score, levels = c("A1", "A2", "B1", "B2", "C1")),
    grammar_score = factor(grammar_score, levels = c("A1", "A2", "B1", "B2", "C1")),
    fluency_score = factor(fluency_score, levels = c("A1", "A2", "B1", "B2", "C1")))


data_long <- Data %>%
  select(Final_Grade, ID_unit, T1_LP, T2_LP, T3_LP) %>%
  pivot_longer(cols = starts_with("T"),
               names_to = "Task",
               values_to = "Pauses") %>%
  mutate(Task = factor(Task,
                       levels = c("T1_LP", "T2_LP", "T3_LP"),
                       labels = c("T1", "T2", "T3")),
         Score = factor(Final_Grade))


#---------------------------
# 2. Explore the data
#---------------------------

data_long %>%
  group_by(Final_Grade, Task) %>%
  get_summary_stats(Pauses, type = "mean_sd")

ggboxplot(
  data_long, x = "Task", y = "Pauses",
  color = "Final_Grade", palette = "jco")

data_long %>%
  group_by(Final_Grade) %>%
  get_summary_stats(Pauses, type = "mean_sd")

ggboxplot(
  data_long, x = "Final_Grade", y = "Pauses",
  color = "Final_Grade", palette = "jco")


# 3. Repeated measures ANOVA ()
model <- aov(Pauses ~ Task+Final_Grade + Error(ID_unit/Task), data = data_long)
resid_model <- model[["Within"]][["residuals"]]

shapiro.test(resid_model)
qqnorm(resid_model); qqline(resid_model, col = "red")

# Sphericity
anova_test(data = data_long, dv = Pauses, wid = ID_unit, within = Task)
# p < 0.05 → sphericity violated → report corrected p-values (GG/HF).

# Homogeneity of variances
leveneTest(Pauses ~ Final_Grade, data = data_long)
# p < 0.05 → heterogeneity (can report Welch correction or use robust/nonparametric methods)


#---------------------------
# 3. Friedman Test
#---------------------------

friedman_results <- data_long %>%
  group_by(Final_Grade) %>%
  friedman_test(Pauses ~ Task | ID_unit)

friedman_results

pairwise_results <- data_long %>%
  group_by(Final_Grade) %>%
  wilcox_test(Pauses ~ Task, paired = TRUE, p.adjust.method = "bonferroni") %>%
  add_significance() %>%
  left_join(
    data_long %>%
      group_by(Final_Grade) %>%
      wilcox_effsize(Pauses ~ Task, paired = TRUE),
    by = c("Final_Grade", "group1", "group2"))


pairwise_results[,c(1,3,4,6,7,9,12,15)]


data_long %>%
  group_by(Final_Grade, Task) %>%
  get_summary_stats(Pauses, type = "mean")

data_long %>%
  group_by(Final_Grade, Task) %>%
  filter(Final_Grade %in% c("B1")) %>% 
  summarise(mean_pauses = mean(Pauses), se = sd(Pauses)/sqrt(n()), .groups = "drop") %>%
  ggplot(aes(x = Task, y = mean_pauses, fill = Task)) +
  geom_col(position = "dodge") +
  geom_errorbar(aes(ymin = mean_pauses - se, ymax = mean_pauses + se), width = 0.2) +
  facet_wrap(~Final_Grade) +
  theme_minimal(base_size = 14) +
  ylim(0, 8) +
  labs(y = "Mean Long Pauses", x = "Task")+
  scale_fill_manual(
    values = c("T1" = "navy", "T2" = "steelblue1", "T3" = "gray60"))+
  theme(legend.position = "none")


#---------------------------
# 5. Kruskall-Wallis Test
#---------------------------

DataMean <- data_long %>%
  group_by(ID_unit, Final_Grade) %>%
  summarise(mean_pauses = mean(Pauses, na.rm = TRUE), .groups = "drop")

kruskal_results <- DataMean %>%
  kruskal_test(mean_pauses ~ Final_Grade)

kruskal_results


posthoc_results <- DataMean %>%
  dunn_test(mean_pauses ~ Final_Grade, p.adjust.method = "bonferroni") %>%
  add_significance()

posthoc_results %>%
  mutate(
    statistic = format(statistic, scientific = FALSE, digits = 3),
    p = format(p, scientific = FALSE, digits = 3),
    p.adj = format(p.adj, scientific = FALSE, digits = 3))


DataMean %>%
  group_by(Final_Grade) %>%
  get_summary_stats(mean_pauses, type = "median_mad")


ggplot(DataMean, aes(x = Final_Grade, y = mean_pauses, fill = Final_Grade)) +
  geom_boxplot(outlier.shape = 21, alpha = 0.7) +
  theme_minimal(base_size = 14) +
  labs(y = "Mean Long Pauses", x = "General Test Score") +
  scale_fill_manual(values = c(
    "A2" = "gold1", 
    "B1" = "navyblue", 
    "B2" = "steelblue1", 
    "C1" = "gray60")) +
  stat_compare_means(
    method = "kruskal.test", 
    label.y = max(data_long$Pauses) * 1.05) +
  stat_compare_means(
    method = "wilcox.test", 
    comparisons = list(c("A1","B2"), c("A1","C1"), c("A2","B1"), c("A2","B2"), c("A2","C1"), c("B1","B2"), c("B1","C1"), c("B2","C1")),  
    label = "p.signif", 
    hide.ns = FALSE)+
  theme(legend.position = "none") 


################################################################# 
#                                                               #
#                       Question 2                              #
#                                                               #   
#################################################################

library(readxl)
library(rpart)
library(rpart.plot)
library(dplyr)
library(randomForest)
library(randomForestExplainer)
library(caret)

#---------------------------
# 1. Prepare the data
#---------------------------

Data <- read_excel("C:/Users/alefa/OneDrive - Université Laval/D. Papers/2025 Pause IA Oral Test/Sample_POA_IE_2024.xlsx")

Data <- Data %>%
  mutate(
    pronunciation_score = gsub("\\+", "", pronunciation_score),
    vocab_score = gsub("\\+", "", vocab_score),
    grammar_score = gsub("\\+", "", grammar_score),
    fluency_score = gsub("\\+", "", fluency_score),
    pronunciation_score = factor(pronunciation_score, levels = c("A1", "A2", "B1", "B2", "C1")),
    vocab_score = factor(vocab_score, levels = c("A1", "A2", "B1", "B2", "C1")),
    grammar_score = factor(grammar_score, levels = c("A1", "A2", "B1", "B2", "C1")),
    fluency_score = factor(fluency_score, levels = c("A1", "A2", "B1", "B2", "C1")))

Data <- Data %>%
  mutate(
    Final_Grade = ordered(Final_Grade, levels = c("A1", "A2", "B1", "B2", "C1")),
    pronunciation_score = ordered(pronunciation_score, levels = c("A1", "A2", "B1", "B2", "C1")),
    vocab_score = ordered(vocab_score, levels = c("A1", "A2", "B1", "B2", "C1")),
    grammar_score = ordered(grammar_score, levels = c("A1", "A2", "B1", "B2", "C1")),
    fluency_score = ordered(fluency_score, levels = c("A1", "A2", "B1", "B2", "C1"))
  )

Data <- Data %>%
  rowwise() %>%
  mutate(PT_Mean = mean(c_across(c(T1_Sys, T2_Sys, T3_Sys)), na.rm = TRUE),
         PL_Mean = mean(c_across(c(T1_LP, T2_LP, T3_LP)), na.rm = TRUE),
         PS_Mean = mean(c_across(c(T1_SP, T2_SP, T3_SP)), na.rm = TRUE),
         PM_Mean = mean(c_across(c(T1_MP, T2_MP, T3_MP)), na.rm = TRUE),
         WPM_Mean = mean(c_across(c(T1_WPM, T2_WPM, T3_WPM)), na.rm = TRUE)) %>%
  ungroup()

Data <- Data[,c(4,28:31)]

set.seed(7)
n <- nrow(Data)
n_train <-  n*0.8
idx_tr  <- sample(seq_len(n), n_train)
train <- Data[idx_tr, ]
test <- Data[-idx_tr, ]
table(test$fluency_score)

#---------------------------
# 2. One Tree
#---------------------------
set.seed(7)
tree_rpart <- rpart(fluency_score ~ ., data = train, 
                    method = "class", 
                    control = rpart.control(cp = 0.01))

plotcp(tree_rpart)

set.seed(7)
opt_index <- which.min(tree_rpart$cptable[, "xerror"])
opt_cp <- tree_rpart$cptable[opt_index, "CP"]
pruned_tree <- prune(tree_rpart, cp = opt_cp)

set.seed(7)
rpart.plot(pruned_tree,
           type = 5,
           extra = 106,
           fallen.leaves = TRUE,
           under = T,
           box.palette = "Blues",
           branch.lwd = 1.5,
           shadow.col = NA,
           cex = 0.75,
           tweak = 0.85,
           gap = 3,
           main = "")


#---------------------------
# 2. Random Forest
#---------------------------


set.seed(7)
RF<-randomForest(
  fluency_score ~ ., 
  data = train,
  ntree = 5000,
  mtry  = floor(sqrt(ncol(train) - 1)),  # use train.Carseats to count predictors
  importance = TRUE)

RF


# Confusion matrix
set.seed(7)
y_pred <- predict(RF, newdata = test, type = "class")
y_true <- test$fluency_score
confusionMatrix(y_pred, y_true)


# Importance 
set.seed(7)
importance(RF)
varImpPlot(RF)


## Minimal Depth Distribution
min_depth <- min_depth_distribution(RF)
min_depth
plot_min_depth_distribution(min_depth, main="")



################################################################# 
#                                                               #
#                       Question 3                              #
#                                                               #   
#################################################################

library(readxl)
library(ggplot2)
library(dplyr)
library(Hmisc)
library(tidyverse)
library(corrplot)

#---------------------------
# 1. Prepare the data
#---------------------------

read_excel("Sample_POA_IE_2024.xlsx")

Data <- Data %>%
  mutate(grammar_score = case_when(
    grammar_score == "C2" ~ 9,
    grammar_score == "C1+" ~ 8,
    grammar_score == "C1" ~ 7.5,
    grammar_score == "B2" ~ 7,
    grammar_score == "B1+" ~ 6.5,
    grammar_score == "B1" ~ 6,
    grammar_score == "A2+" ~ 5.5,
    grammar_score == "A2" ~ 5,
    grammar_score == "A1+" ~ 4.5,
    grammar_score == "A1" ~ 4,
    TRUE ~ 3.5))

Data <- Data %>%
  mutate(vocab_score = case_when(
    vocab_score == "C2" ~ 9,
    vocab_score == "C1+" ~ 8,
    vocab_score == "C1" ~ 7.5,
    vocab_score == "B2" ~ 7,
    vocab_score == "B1+" ~ 6.5,
    vocab_score == "B1" ~ 6,
    vocab_score == "A2+" ~ 5.5,
    vocab_score == "A2" ~ 5,
    vocab_score == "A1+" ~ 4.5,
    vocab_score == "A1" ~ 4,
    TRUE ~ 3.5))


Data <- Data %>%
  mutate(pronunciation_score = case_when(
    pronunciation_score == "C2" ~ 9,
    pronunciation_score == "C1+" ~ 8,
    pronunciation_score == "C1" ~ 7.5,
    pronunciation_score == "B2" ~ 7,
    pronunciation_score == "B1+" ~ 6.5,
    pronunciation_score == "B1" ~ 6,
    pronunciation_score == "A2+" ~ 5.5,
    pronunciation_score == "A2" ~ 5,
    pronunciation_score == "A1+" ~ 4.5,
    pronunciation_score == "A1" ~ 4,
    TRUE ~ 3.5))

Data <- Data %>%
  rowwise() %>%
  mutate(PT_Mean = mean(c_across(c(T1_Sys, T2_Sys, T3_Sys)), na.rm = TRUE),
         PL_Mean = mean(c_across(c(T1_LP, T2_LP, T3_LP)), na.rm = TRUE),
         PS_Mean = mean(c_across(c(T1_SP, T2_SP, T3_SP)), na.rm = TRUE),
         PM_Mean = mean(c_across(c(T1_MP, T2_MP, T3_MP)), na.rm = TRUE),
         WPM_Mean = mean(c_across(c(T1_WPM, T2_WPM, T3_WPM)), na.rm = TRUE)) %>%
  ungroup()


#---------------------------
# 2. Pauses Vr Grammar
#---------------------------


Pause_Gram <- rcorr(as.matrix(Data[, c(6, 28:31)]), type = "spearman")

Pause_Gram

corrplot(Pause_Gram$r, method = "color", type = "lower", 
         addCoef.col = "black", tl.col = "black", tl.srt = 45,
         p.mat = Pause_Gram$P, sig.level = 0.05, insig = "blank")


#---------------------------
# 2. Pauses Vr Vocabulary
#---------------------------


Pause_Voc <- rcorr(as.matrix(Data[, c(5, 28:31)]), type = "spearman")

Pause_Voc

corrplot(Pause_Voc$r, method = "color", type = "lower", 
         addCoef.col = "black", tl.col = "black", tl.srt = 45,
         p.mat = Pause_Voc$P, sig.level = 0.05, insig = "blank")


#---------------------------
# 2. Pauses Vr Pronunciation
#---------------------------


Pause_Pr <- rcorr(as.matrix(Data[, c(3, 28:31)]), type = "spearman")

Pause_Pr

corrplot(Pause_Pr$r, method = "color", type = "lower", 
         addCoef.col = "black", tl.col = "black", tl.srt = 45,
         p.mat = Pause_Pr$P, sig.level = 0.05, insig = "blank")

