df <- read.csv("core-temperature.csv")

df$SurgeryType <- NULL

df <- subset(df, BMI >= 10)

df$Hypothermia <- ifelse(df$TWATemp < 36, 1, 0)

summary_table <- data.frame(
  Variable = c("Age",
               "BMI",
               "SurgDuration",
               "TWATemp"),
  
  Mean = c(mean(df$Age),
           mean(df$BMI),
           mean(df$SurgDuration),
           mean(df$TWATemp)),
  
  SD = c(sd(df$Age),
         sd(df$BMI),
         sd(df$SurgDuration),
         sd(df$TWATemp)),
  
  Median = c(median(df$Age),
             median(df$BMI),
             median(df$SurgDuration),
             median(df$TWATemp)),
  
  Min = c(min(df$Age),
          min(df$BMI),
          min(df$SurgDuration),
          min(df$TWATemp)),
  
  Max = c(max(df$Age),
          max(df$BMI),
          max(df$SurgDuration),
          max(df$TWATemp))
)

summary_table[,2:6] <- round(summary_table[,2:6],2)

print(summary_table)

# Mean surgical duration by hypothermia status
print(aggregate(SurgDuration ~ Hypothermia, data = df, FUN = mean))

tab2x2 <- table(
  Hypothermia = df$Hypothermia,
  SeriousInfection = df$SeriousInfection
)

cat("\n==============================\n")
cat("2×2 CONTINGENCY TABLE\n")
cat("==============================\n")

addmargins(tab2x2)

cat("\n==============================\n")
cat("ROW PROPORTIONS\n")
cat("==============================\n")

round(prop.table(tab2x2,1),4)

cat("\n==============================\n")
cat("DIFFERENCE OF PROPORTIONS\n")
cat("==============================\n")

prop.test(
  x = c(tab2x2[2,2], tab2x2[1,2]),
  n = c(sum(tab2x2[2,]), sum(tab2x2[1,])),
  correct = FALSE
)

cat("\n==============================\n")
cat("PEARSON CHI-SQUARE TEST\n")
cat("==============================\n")

chi <- chisq.test(tab2x2, correct = FALSE)

chi

cat("\n==============================\n")
cat("ODDS RATIO\n")
cat("==============================\n")

fisher.test(tab2x2)

cat("\n==============================\n")
cat("STANDARDIZED RESIDUALS\n")
cat("==============================\n")

print(chi$stdres)

cat("\n==============================\n")
cat("2×2×2 TABLE STRATIFIED BY DIABETES\n")
cat("==============================\n")

tab3way <- xtabs(~ Hypothermia + SeriousInfection + DM,
                 data = df)

ftable(tab3way)

cat("\n==============================\n")
cat("COCHRAN-MANTEL-HAENSZEL TEST\n")
cat("==============================\n")

storage.mode(tab3way) <- "double"

cmh <- mantelhaen.test(tab3way,
                       correct = FALSE)

cmh

df_model <- df[, c("SeriousInfection", "Hypothermia", "DM", "Age", "BMI", "SurgDuration")]

options(width = 150)

head(df_model)

df_model$DM <- factor(df_model$DM,
                      levels=c(0,1),
                      labels=c("No","Yes"))

df_model$Hypothermia <- factor(df_model$Hypothermia,
                               levels=c(0,1),
                               labels=c("No","Yes"))

cat("\n==============================\n")
cat("MULTIPLE LOGISTIC REGRESSION\n")
cat("==============================\n")


model_main <- glm(
  SeriousInfection ~ Hypothermia + DM + Age + BMI + SurgDuration,
  family = binomial,
  data = df_model
)

summary(model_main)$coef


cat("\n==============================\n")
cat("Confint\n")
cat("==============================\n")

confint(model_main, test="LRT")

exp(confint(model_main))

model_int <- glm(
  SeriousInfection ~ Hypothermia*DM +
    Age + BMI + SurgDuration,
  family = binomial,
  data = df_model
)

summary(model_int)$coef


cat("\n==============================\n")
cat("LIKELIHOOD RATIO TEST\n")
cat("==============================\n")

anova(model_main,
      model_int,
      test = "Chisq")


drop1(model_main,
      test="Chisq")

library(ggplot2)

plot_data <- data.frame(
  SurgDuration = seq(
    min(df_model$SurgDuration),
    max(df_model$SurgDuration),
    length.out = 200
  ),
  Hypothermia = factor("No", levels = c("No","Yes")),
  DM = factor("No", levels = c("No","Yes")),
  Age = mean(df_model$Age),
  BMI = mean(df_model$BMI)
)

pred <- predict(
  model_main,
  newdata = plot_data,
  type = "link",
  se.fit = TRUE
)

plot_data$Probability <- plogis(pred$fit)
plot_data$Lower <- plogis(pred$fit - 1.96*pred$se.fit)
plot_data$Upper <- plogis(pred$fit + 1.96*pred$se.fit)

ggplot(plot_data,
       aes(x = SurgDuration,
           y = Probability)) +
  
  geom_line(linewidth = 1.3,
            color = "#D55E00") +
  
  geom_ribbon(aes(ymin = Lower,
                  ymax = Upper),
              alpha = 0.20,
              fill = "#D55E00") +
  
  labs(
    title = "Predicted Probability of Serious Infection",
    subtitle = "Adjusted for age, BMI and diabetes",
    x = "Surgical Duration (minutes)",
    y = "Serious Infection"
  ) +
  
  theme_minimal(base_size = 13)

library(ggplot2)

plot_data <- expand.grid(
  Hypothermia = factor(c("No","Yes"),
                       levels = c("No","Yes")),
  DM = factor(c("No","Yes"),
              levels = c("No","Yes")),
  Age = mean(df_model$Age),
  BMI = mean(df_model$BMI),
  SurgDuration = mean(df_model$SurgDuration)
)

pred <- predict(model_int,
                newdata = plot_data,
                type = "response")

plot_data$Probability <- pred


library(ggplot2)

or_summary <- as.data.frame(exp(cbind(OR = coef(model_main), confint(model_main))))
colnames(or_summary) <- c("OR", "Lower", "Upper")
or_summary <- or_summary[-1, ]
or_summary$Variable <- rownames(or_summary)

or_summary$Scale_Group <- ifelse(
  or_summary$Variable %in% c("Age", "BMI", "SurgDuration"),
  "Continuous Variables",
  "Categorical Variables"
)

ggplot(or_summary, aes(x = OR, y = reorder(Variable, OR))) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "red") +
  geom_errorbarh(aes(xmin = Lower, xmax = Upper), height = 0.2, linewidth = 1) +
  geom_point(size = 3, color = "#0072B2") +
  scale_x_log10() +
  facet_wrap(~ Scale_Group, scales = "free_x", ncol = 1) +
  labs(
    title = "Odds Ratios and 95% Confidence Intervals",
    subtitle = "First Logistic Regression Model",
    x = "Odds Ratio (log scale)",
    y = ""
  ) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.minor.x = element_blank(),
    strip.text = element_text(face = "bold", size = 12)
  )

library(ggplot2)
library(patchwork)

p1 <- ggplot(df, aes(x = TWATemp)) +
  geom_histogram(fill = "#607d8b", color = "white", bins = 30) +
  labs(x = "TWATemp", y = "Count") +
  theme_minimal()

p2 <- ggplot(df, aes(x = SurgDuration)) +
  geom_histogram(fill = "#607d8b", color = "white", bins = 30) +
  labs(x = "SurgDuration", y = "Count") +
  theme_minimal()

p3 <- ggplot(df, aes(x = Age)) +
  geom_histogram(fill = "#607d8b", color = "white", bins = 30) +
  labs(x = "Age", y = "Count") +
  theme_minimal()

p4 <- ggplot(df, aes(x = BMI)) +
  geom_histogram(fill = "#607d8b", color = "white", bins = 30) +
  labs(x = "BMI", y = "Count") +
  theme_minimal()

p5 <- ggplot(df, aes(x = factor(Hypothermia))) +
  geom_bar(fill = "#ff8c00", width = 0.5) +
  labs(x = "Hypothermia (0/1)", y = "Count") +
  theme_minimal()

p6 <- ggplot(df, aes(x = factor(SeriousInfection))) +
  geom_bar(fill = "#ff8c00", width = 0.5) +
  labs(x = "SeriousInfection (0/1)", y = "Count") +
  theme_minimal()

p7 <- ggplot(df, aes(x = factor(DM))) +
  geom_bar(fill = "#ff8c00", width = 0.5) +
  labs(x = "DM (0/1)", y = "Count") +
  theme_minimal()

combined_plot <- (p1 | p2) / (p3 | p4) / (p5 | p6 | p7) +
  plot_annotation(title = "Distributions of All Variables")

print(combined_plot)

library(ggplot2)
library(dplyr)

plot_data_strat <- df %>%
  group_by(DM, Hypothermia) %>%
  summarise(InfectionRate = mean(SeriousInfection) * 100, .groups = "drop") %>%
  mutate(
    DM_Label = factor(DM, levels = c(0, 1), 
                      labels = c("DM = No (Non-Diabetic)", "DM = Yes (Diabetic)")),
    Hypothermia_Label = factor(Hypothermia, levels = c(0, 1), 
                               labels = c("No", "Yes"))
  )

ggplot(plot_data_strat, aes(x = Hypothermia_Label, y = InfectionRate, fill = Hypothermia_Label)) +
  geom_col(width = 0.45) +
  geom_text(aes(label = sprintf("%.1f%%", InfectionRate)), 
            vjust = -0.5, size = 5.5) +
  facet_wrap(~ DM_Label) +
  scale_fill_manual(values = c("No" = "#999999", "Yes" = "#D55E00")) +
  scale_y_continuous(limits = c(0, 11), breaks = seq(0, 10, by = 2.5)) +
  labs(
    title = "Serious Infection Rate by Hypothermia Stratified by Diabetes Status",
    x = "Hypothermia",
    y = "Serious Infection Rate (%)"
  ) +
  theme_minimal(base_size = 15) +
  theme(
    legend.position = "none",
    plot.title = element_text(hjust = 0.5, size = 18),
    strip.text = element_text(face = "bold", size = 15),
    panel.grid.major.x = element_blank()
  )

library(ggplot2)
library(dplyr)

plot_data_univar <- df %>%
  group_by(Hypothermia) %>%
  summarise(InfectionRate = mean(SeriousInfection) * 100, .groups = "drop") %>%
  mutate(
    Hypothermia_Label = factor(
      Hypothermia, 
      levels = c(0, 1), 
      labels = c("No (\u2265 36.0\u00B0C)", "Yes (< 36.0\u00B0C)")
    )
  )

ggplot(plot_data_univar, aes(x = Hypothermia_Label, y = InfectionRate, fill = Hypothermia_Label)) +
  geom_col(width = 0.5) +
  geom_text(aes(label = sprintf("%.2f%%", InfectionRate)), 
            vjust = -0.6, fontface = "bold", size = 6) +
  scale_fill_manual(values = c("No (\u2265 36.0\u00B0C)" = "#9e9e9e", 
                               "Yes (< 36.0\u00B0C)" = "#1e88e5")) +
  scale_y_continuous(limits = c(0, 11), breaks = seq(0, 10, by = 2.5)) +
  labs(
    title = "Serious Infection Rate by Hypothermia Status",
    x = "Hypothermia Status",
    y = "Serious Infection Rate (%)"
  ) +
  theme_minimal(base_size = 15) +
  theme(
    legend.position = "none",
    plot.title = element_text(hjust = 0.5, face = "bold", size = 20),
    axis.title = element_text(size = 16),
    axis.text = element_text(size = 14),
    panel.grid.major.x = element_blank()
  )
