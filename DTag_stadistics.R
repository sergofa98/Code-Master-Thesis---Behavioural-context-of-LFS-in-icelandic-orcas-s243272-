## STADISTICS

## LIBRARIES
library(ggplot2)    
library(dplyr)      
library(readr)     
library(ggeffects)  
library(patchwork)  
library(lme4) 
library(DHARMa)
library(statmod)

theme_classic(base_family = "serif")

## IMPORT DATA

tags <- read_csv("C://MSc Ocenography//Master Thesis - Orca Project//Coding//Data//DTag//tags.csv", show_col_types = FALSE)

# check how many LFS we have in each bin

ggplot(tags[tags$LFS == 1, ], aes(x = factor(bin))) +
  geom_bar() +
  facet_wrap(~Tag) +
  theme_minimal() +
  theme(text = element_text(family = "serif")) +
  labs(
    x     = "Bin duration (s)",
    y     = "Number of LFS",
    title = "Number of LFS per bin and tag"
  )
#====
# We use GLM becuase our data is not normal distributed
# For GLM we include binomial because LFS is defined with 0 - 1. 

#=====
# HYPOTHESIS 

# H01 - There is no temporal relationship between LFS and tailslap events; LFS are 
#randomly distributed in time relative to prey-handling behaviors.

# H11 - LFS significantly more often around tailslap events, suggesting a 
# functional relationship with prey-handling or coord.


# H02 - The depth and angular deviation distribution during LFS events do not 
# differ significantly from those recorded during non-LFS periods, suggesting no 
# association between LFS production and foraging-related movement patterns.

# H12 - LFS events are associated with greater depths and higher angular deviations 
# compared to non-LFS periods, consistent with active foraging behaviour such as 
# pursuit dives and directional changes during prey capture attempts
#====

# use # if we want the data with or without TAILSLAP factor
tags$TAILSLAP <- factor(tags$TAILSLAP, levels = c(0, 1))

# H1 #

# lo que tenemos que hacer es usar gamma GLM per estudiar primero la distribución 
# de los LFS que esten cerca de TAILSLAP, pero claro es muy importante considerar
# primero que como hay bins de 5min a lomejor justo estan fuera de ese bin un tailslap.
# convertir TAILSLAP en factor covariance.
# time considered between LFS and TAILSLAP for the research


H1 <- glm(LFS ~ TAILSLAP, data = tags[tags$bin == 300, ], family = binomial)
H1n <- glm(LFS ~ TAILSLAPn, data = tags %>% filter(bin == 300), family = binomial)
H1_23 <- glm(LFS2 ~ TAILSLAP, data = tags[tags$bin == 300, ], family = binomial)
H1n_23 <- glm(LFS2 ~ TAILSLAPn, data = tags %>% filter(bin == 300), family = binomial)


common_theme <- theme_classic(base_family = "serif") +
  theme(
    panel.grid.major.y = element_line(colour = "grey85", linewidth = 0.4),
    panel.grid.major.x = element_line(colour = "grey90", linewidth = 0.3),
    panel.grid.minor = element_blank(),
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 11),
    plot.title = element_text(size = 13, face = "bold", hjust = 0.5)
  )

pH1 <- plot(ggpredict(H1, terms = "TAILSLAP")) + labs(title = "H1 - Predicted LFS ~ Tailslap (Q3)")+
  theme_classic(base_family = "serif") + common_theme
pH1n <- plot(ggpredict(H1n, terms = "TAILSLAPn")) + labs(title = "H1n - Predicted LFS ~ Tailslap (Q3)") + theme_classic(base_family = "serif")+ common_theme
pH1_23 <- plot(ggpredict(H1_23, terms = "TAILSLAP")) + labs(title = "H1 - Predicted LFS ~ Tailslap (Q2+3)") + theme_classic(base_family = "serif")+ common_theme
pH1n_23 <- plot(ggpredict(H1n_23, terms = "TAILSLAPn")) + labs(title = "H1n - Predicted LFSn ~ Tailslap (Q2+3)") + theme_classic(base_family = "serif")+ common_theme

pH1 + pH1_23
pH1n + pH1n_23



# CHECK WITH ALL BINS
##====

pH1_1 <- plot(ggpredict(H1_1, terms = "TAILSLAP")) + labs(title = "60s") + theme_classic(base_family = "serif")
pH1_2 <- plot(ggpredict(H1_2, terms = "TAILSLAP")) + labs(title = "120s") + theme_classic(base_family = "serif")
pH1_3 <- plot(ggpredict(H1_3, terms = "TAILSLAP")) + labs(title = "180s") + theme_classic(base_family = "serif")
pH1_4 <- plot(ggpredict(H1_4, terms = "TAILSLAP")) + labs(title = "240s") + theme_classic(base_family = "serif")
pH1_5 <- plot(ggpredict(H1_5, terms = "TAILSLAP")) + labs(title = "300s") + theme_classic(base_family = "serif")
pH1_6 <- plot(ggpredict(H1_6, terms = "TAILSLAP")) + labs(title = "600s") + theme_classic(base_family = "serif")
pH1_7 <- plot(ggpredict(H1_7, terms = "TAILSLAP")) + labs(title = "900s") + theme_classic(base_family = "serif")

pH1_1n <- plot(ggpredict(H1_1n, terms = "TAILSLAPn")) + labs(title = "60s") + theme_classic(base_family = "serif")
pH1_2n <- plot(ggpredict(H1_2n, terms = "TAILSLAPn")) + labs(title = "120s") + theme_classic(base_family = "serif")
pH1_3n <- plot(ggpredict(H1_3n, terms = "TAILSLAPn")) + labs(title = "180s") + theme_classic(base_family = "serif")
pH1_4n <- plot(ggpredict(H1_4n, terms = "TAILSLAPn")) + labs(title = "240s") + theme_classic(base_family = "serif")
pH1_5n <- plot(ggpredict(H1_5n, terms = "TAILSLAPn")) + labs(title = "300s") + theme_classic(base_family = "serif")
pH1_6n <- plot(ggpredict(H1_6n, terms = "TAILSLAPn")) + labs(title = "600s") + theme_classic(base_family = "serif")
pH1_7n <- plot(ggpredict(H1_7n, terms = "TAILSLAPn")) + labs(title = "900s") + theme_classic(base_family = "serif")


(pH1_1n + pH1_2n + pH1_3n + pH1_4n + pH1_5n + pH1_6n + pH1_7n) +plot_annotation(title = "H1 - Predicted Probability of LFS in Relation to tailslap",theme = theme(plot.title = element_text(family = "serif", size = 16, face = "bold", hjust = 0.5)))

(pH1_1 + pH1_2 + pH1_3 + pH1_4 + pH1_5 + pH1_6 + pH1_7) +  plot_annotation(title = "H1n - Predicted Probability of LFS in Relation to the number of tailslap", theme = theme(plot.title = element_text(family = "serif", size = 16, face = "bold", hjust = 0.5)))

##====

# H4 #


H2_AD <- glm(LFS ~ AngularDeviation, data = tags %>% filter(bin == 300), family = binomial)
H2_23_AD <- glm(LFS2 ~ AngularDeviation, data = tags %>% filter(bin == 300), family = binomial)
H2_D <- glm(LFS ~ MeanDepth, data = tags %>% filter(bin == 300), family = binomial)
H2_23_D <- glm(LFS2 ~ MeanDepth, data = tags %>% filter(bin == 300), family = binomial)


H2_AD <- glm(LFS ~ AngularDeviation, data = tags %>% filter(bin == 300), family = binomial)
H2_23_AD <- glm(LFS2 ~ AngularDeviation, data = tags %>% filter(bin == 300), family = binomial)
H2_D <- glm(LFS ~ MeanDepth, data = tags %>% filter(bin == 300), family = binomial)
H2_23_D <- glm(LFS2 ~ MeanDepth, data = tags %>% filter(bin == 300), family = binomial)

pAD <- plot(ggpredict(H2_AD, terms = "AngularDeviation [all]")) +
  labs(title = "H2 - Predicted LFS ~ Angular Deviation (Q3)") +
  theme_classic(base_family = "serif") + common_theme

pAD_23 <- plot(ggpredict(H2_23_AD, terms = "AngularDeviation [all]")) +
  labs(title = "H2 - Predicted LFS ~ Angular Deviation (Q2+3)") +
  theme_classic(base_family = "serif") + common_theme

pD <- plot(ggpredict(H2_D, terms = "MeanDepth [0:40]")) +
  labs(title = "H2 - Predicted LFS ~ Mean Depth (Q3)") +
  theme_classic(base_family = "serif") + common_theme

pD_23 <- plot(ggpredict(H2_23_D, terms = "MeanDepth [0:40]")) +
  labs(title = "H2 - Predicted LFS ~ Mean Depth (Q2+3)") +
  theme_classic(base_family = "serif") + common_theme

pAD + pAD_23
pD + pD_23


# CHECK WITH ALL BINS
##====

H2_AD_1 <- glm(LFS ~ AngularDeviation, data = tags[tags$bin == 60, ], family = binomial)
H2_AD_2 <- glm(LFS ~ AngularDeviation, data = tags[tags$bin == 120, ], family = binomial)
H2_AD_3 <- glm(LFS ~ AngularDeviation, data = tags[tags$bin == 180, ], family = binomial)
H2_AD_4 <- glm(LFS ~ AngularDeviation, data = tags[tags$bin == 240, ], family = binomial)
H2_AD_5 <- glm(LFS ~ AngularDeviation, data = tags[tags$bin == 300, ], family = binomial)
H2_AD_6 <- glm(LFS ~ AngularDeviation, data = tags[tags$bin == 600, ], family = binomial)
H2_AD_7 <- glm(LFS ~ AngularDeviation, data = tags[tags$bin == 900, ], family = binomial)

H2_23_AD_1 <- glm(LFS2 ~ AngularDeviation, data = tags[tags$bin == 60, ], family = binomial)
H2_23_AD_2 <- glm(LFS2 ~ AngularDeviation, data = tags[tags$bin == 120, ], family = binomial)
H2_23_AD_3 <- glm(LFS2 ~ AngularDeviation, data = tags[tags$bin == 180, ], family = binomial)
H2_23_AD_4 <- glm(LFS2 ~ AngularDeviation, data = tags[tags$bin == 240, ], family = binomial)
H2_23_AD_5 <- glm(LFS2 ~ AngularDeviation, data = tags[tags$bin == 300, ], family = binomial)
H2_23_AD_6 <- glm(LFS2 ~ AngularDeviation, data = tags[tags$bin == 600, ], family = binomial)
H2_23_AD_7 <- glm(LFS2 ~ AngularDeviation, data = tags[tags$bin == 900, ], family = binomial)

H2_D_1 <- glm(LFS ~ MeanDepth, data = tags[tags$bin == 60, ], family = binomial)
H2_D_2 <- glm(LFS ~ MeanDepth, data = tags[tags$bin == 120, ], family = binomial)
H2_D_3 <- glm(LFS ~ MeanDepth, data = tags[tags$bin == 180, ], family = binomial)
H2_D_4 <- glm(LFS ~ MeanDepth, data = tags[tags$bin == 240, ], family = binomial)
H2_D_5 <- glm(LFS ~ MeanDepth, data = tags[tags$bin == 300, ], family = binomial)
H2_D_6 <- glm(LFS ~ MeanDepth, data = tags[tags$bin == 600, ], family = binomial)
H2_D_7 <- glm(LFS ~ MeanDepth, data = tags[tags$bin == 900, ], family = binomial)

H2_23_D_1 <- glm(LFS2 ~ MeanDepth, data = tags[tags$bin == 60, ], family = binomial)
H2_23_D_2 <- glm(LFS2 ~ MeanDepth, data = tags[tags$bin == 120, ], family = binomial)
H2_23_D_3 <- glm(LFS2 ~ MeanDepth, data = tags[tags$bin == 180, ], family = binomial)
H2_23_D_4 <- glm(LFS2 ~ MeanDepth, data = tags[tags$bin == 240, ], family = binomial)
H2_23_D_5 <- glm(LFS2 ~ MeanDepth, data = tags[tags$bin == 300, ], family = binomial)
H2_23_D_6 <- glm(LFS2 ~ MeanDepth, data = tags[tags$bin == 600, ], family = binomial)
H2_23_D_7 <- glm(LFS2 ~ MeanDepth, data = tags[tags$bin == 900, ], family = binomial)


pAD_1 <- plot(ggpredict(H2_AD_1, terms = "AngularDeviation")) + labs(title = "60 s") + theme_classic(base_family = "serif")
pAD_2 <- plot(ggpredict(H2_AD_2, terms = "AngularDeviation")) + labs(title = "120 s") + theme_classic(base_family = "serif")
pAD_3 <- plot(ggpredict(H2_AD_3, terms = "AngularDeviation")) + labs(title = "180 s") + theme_classic(base_family = "serif")
pAD_4 <- plot(ggpredict(H2_AD_4, terms = "AngularDeviation")) + labs(title = "240 s") + theme_classic(base_family = "serif")
pAD_5 <- plot(ggpredict(H2_AD_5, terms = "AngularDeviation")) + labs(title = "300 s") + theme_classic(base_family = "serif")
pAD_6 <- plot(ggpredict(H2_AD_6, terms = "AngularDeviation")) + labs(title = "600 s") + theme_classic(base_family = "serif")
pAD_7 <- plot(ggpredict(H2_AD_7, terms = "AngularDeviation")) + labs(title = "900 s") + theme_classic(base_family = "serif")

pAD23_1 <- plot(ggpredict(H2_23_AD_1, terms = "AngularDeviation")) + labs(title = "60 s") + theme_classic(base_family = "serif")
pAD23_2 <- plot(ggpredict(H2_23_AD_2, terms = "AngularDeviation")) + labs(title = "120 s") + theme_classic(base_family = "serif")
pAD23_3 <- plot(ggpredict(H2_23_AD_3, terms = "AngularDeviation")) + labs(title = "180 s") + theme_classic(base_family = "serif")
pAD23_4 <- plot(ggpredict(H2_23_AD_4, terms = "AngularDeviation")) + labs(title = "240 s") + theme_classic(base_family = "serif")
pAD23_5 <- plot(ggpredict(H2_23_AD_5, terms = "AngularDeviation")) + labs(title = "300 s") + theme_classic(base_family = "serif")
pAD23_6 <- plot(ggpredict(H2_23_AD_6, terms = "AngularDeviation")) + labs(title = "600 s") + theme_classic(base_family = "serif")
pAD23_7 <- plot(ggpredict(H2_23_AD_7, terms = "AngularDeviation")) + labs(title = "900 s") + theme_classic(base_family = "serif")

pD_1 <- plot(ggpredict(H2_D_1, terms = "MeanDepth")) + labs(title = "60 s") + theme_classic(base_family = "serif")
pD_2 <- plot(ggpredict(H2_D_2, terms = "MeanDepth")) + labs(title = "120 s") + theme_classic(base_family = "serif")
pD_3 <- plot(ggpredict(H2_D_3, terms = "MeanDepth")) + labs(title = "180 s") + theme_classic(base_family = "serif")
pD_4 <- plot(ggpredict(H2_D_4, terms = "MeanDepth")) + labs(title = "240 s") + theme_classic(base_family = "serif")
pD_5 <- plot(ggpredict(H2_D_5, terms = "MeanDepth")) + labs(title = "300 s") + theme_classic(base_family = "serif")
pD_6 <- plot(ggpredict(H2_D_6, terms = "MeanDepth")) + labs(title = "600 s") + theme_classic(base_family = "serif")
pD_7 <- plot(ggpredict(H2_D_7, terms = "MeanDepth")) + labs(title = "900 s") + theme_classic(base_family = "serif")

pD23_1 <- plot(ggpredict(H2_23_D_1, terms = "MeanDepth")) + labs(title = "60 s") + theme_classic(base_family = "serif")
pD23_2 <- plot(ggpredict(H2_23_D_2, terms = "MeanDepth")) + labs(title = "120 s") + theme_classic(base_family = "serif")
pD23_3 <- plot(ggpredict(H2_23_D_3, terms = "MeanDepth")) + labs(title = "180 s") + theme_classic(base_family = "serif")
pD23_4 <- plot(ggpredict(H2_23_D_4, terms = "MeanDepth")) + labs(title = "240 s") + theme_classic(base_family = "serif")
pD23_5 <- plot(ggpredict(H2_23_D_5, terms = "MeanDepth")) + labs(title = "300 s") + theme_classic(base_family = "serif")
pD23_6 <- plot(ggpredict(H2_23_D_6, terms = "MeanDepth")) + labs(title = "600 s") + theme_classic(base_family = "serif")
pD23_7 <- plot(ggpredict(H2_23_D_7, terms = "MeanDepth")) + labs(title = "900 s") + theme_classic(base_family = "serif")


pAD_1 + pAD_2 + pAD_3 + pAD_4 + pAD_5 + pAD_6 + pAD_7
pAD23_1 + pAD23_2 + pAD23_3 + pAD23_4 + pAD23_5 + pAD23_6 + pAD23_7

pD_1 + pD_2 + pD_3 + pD_4 + pD_5 + pD_6 + pD_7
pD23_1 + pD23_2 + pD23_3 + pD23_4 + pD23_5 + pD23_6 + pD23_7

#====
## QQ Plot


qq_H1 <- ggplot(data.frame(res = qresid(H1)), aes(sample = res)) +
  stat_qq(size = 2) +
  stat_qq_line(colour = "red") +
  labs(title = "QQ plot - H1 (LFS ~ TAILSLAP Q3)",
       x = "Theorical Quantiles", y = "Sample Quantiles") +
  common_theme

hist_H1 <- ggplot(data.frame(res = qresid(H1)), aes(res)) +
  geom_histogram(bins = 20, fill = "grey80", colour = "black") +
  labs(title = "Histogram of quantile residuals",
       x = "Quantile residuals", y = "Frequency") +
  common_theme

qq_H1 + hist_H1


# H1 (QC2 & QC3)
qq_H1_23 <- ggplot(data.frame(res = qresid(H1_23)), aes(sample = res)) +
  stat_qq(size = 2) +
  stat_qq_line(colour = "red") +
  labs(title = "QQ plot - H1 (LFS ~ TAILSLAP Q2+3)",
       x = "Theorical Quantiles", y = "Sample Quantiles") +
  common_theme

hist_H1_23 <- ggplot(data.frame(res = qresid(H1_23)), aes(res)) +
  geom_histogram(bins = 20, fill = "grey80", colour = "black") +
  labs(title = "Histogram of quantile residuals",
       x = "Quantile residuals", y = "Frequency") +
  common_theme

qq_H1_23 + hist_H1_23


# H1n
qq_H1n <- ggplot(data.frame(res = qresid(H1n)), aes(sample = res)) +
  stat_qq(size = 2) +
  stat_qq_line(colour = "red") +
  labs(title = "QQ plot - H1n (LFS ~ TAILSLAPn Q3)",
       x = "Theorical Quantiles", y = "Sample Quantiles") +
  common_theme

hist_H1n <- ggplot(data.frame(res = qresid(H1n)), aes(res)) +
  geom_histogram(bins = 20, fill = "grey80", colour = "black") +
  labs(title = "Histogram of quantile residuals",
       x = "Quantile residuals", y = "Frequency") +
  common_theme

qq_H1n + hist_H1n


# H1n (QC2 & QC3)
qq_H1n_23 <- ggplot(data.frame(res = qresid(H1n_23)), aes(sample = res)) +
  stat_qq(size = 2) +
  stat_qq_line(colour = "red") +
  labs(title = "QQ plot - H1n (LFS ~ TAILSLAPn Q2 ",
       x = "Theorical Quantiles", y = "Sample Quantiles") +
  common_theme

hist_H1n_23 <- ggplot(data.frame(res = qresid(H1n_23)), aes(res)) +
  geom_histogram(bins = 20, fill = "grey80", colour = "black") +
  labs(title = "Histogram of quantile residuals",
       x = "Quantile residuals", y = "Frequency") +
  common_theme

qq_H1n_23 + hist_H1n_23


# H2 (Angular Deviation )
qq_H2_AD <- ggplot(data.frame(res = qresid(H2_AD)), aes(sample = res)) +
  stat_qq(size = 2) +
  stat_qq_line(colour = "red") +
  labs(title = "QQ plot - H2 (LFS ~ Angular deviation Q3)",
       x = "Theorical Quantiles", y = "Sample Quantiles") +
  common_theme

hist_H2_AD <- ggplot(data.frame(res = qresid(H2_AD)), aes(res)) +
  geom_histogram(bins = 20, fill = "grey80", colour = "black") +
  labs(title = "Histogram of quantile residuals",
       x = "Quantile residuals", y = "Frequency") +
  common_theme

qq_H2_AD + hist_H2_AD


# H2 (Angular Deviation, QC2)
qq_H2_23_AD <- ggplot(data.frame(res = qresid(H2_23_AD)), aes(sample = res)) +
  stat_qq(size = 2) +
  stat_qq_line(colour = "red") +
  labs(title = "QQ plot - H2 (LFS ~ Angular deviation Q2+3)",
       x = "Theorical Quantiles", y = "Sample Quantiles") +
  common_theme

hist_H2_23_AD <- ggplot(data.frame(res = qresid(H2_23_AD)), aes(res)) +
  geom_histogram(bins = 20, fill = "grey80", colour = "black") +
  labs(title = "Histogram of quantile residuals",
       x = "Quantile residuals", y = "Frequency") +
  common_theme

qq_H2_23_AD + hist_H2_23_AD


# H2 (Depth)
qq_H2_D <- ggplot(data.frame(res = qresid(H2_D)), aes(sample = res)) +
  stat_qq(size = 2) +
  stat_qq_line(colour = "red") +
  labs(title = "QQ plot - H2 (LFS ~ Mean Depth Q3)",
       x = "Theorical Quantiles", y = "Sample Quantiles") +
  common_theme

hist_H2_D <- ggplot(data.frame(res = qresid(H2_D)), aes(res)) +
  geom_histogram(bins = 20, fill = "grey80", colour = "black") +
  labs(title = "Histogram of quantile residuals",
       x = "Quantile residuals", y = "Frequency") +
  common_theme

qq_H2_D + hist_H2_D


# H2 (Depth, QC2)
qq_H2_23_D <- ggplot(data.frame(res = qresid(H2_23_D)), aes(sample = res)) +
  stat_qq(size = 2) +
  stat_qq_line(colour = "red") +
  labs(title = "QQ plot - H2 (LFS ~ Mean Depth Q2+3)",
       x = "Theorical Quantiles", y = "Sample Quantiles") +
  common_theme

hist_H2_23_D <- ggplot(data.frame(res = qresid(H2_23_D)), aes(res)) +
  geom_histogram(bins = 20, fill = "grey80", colour = "black") +
  labs(title = "Histogram of quantile residuals",
       x = "Quantile residuals", y = "Frequency") +
  common_theme

qq_H2_23_D + hist_H2_23_D

