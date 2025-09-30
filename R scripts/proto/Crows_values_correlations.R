# Load necessary libraries
library(ggplot2)
library(dplyr)
library(car)
library(tidyverse)
library(gridExtra)
library(RColorBrewer)
#~~~~~~~~~~~~~~~~그룹 사이즈~~~~~~~~~~~~~~~~~
# Load the data
data <- read.csv("/Users/ilsongjeon/Desktop/For_Job_Interviews/Crows/data/Crows_2.csv")

# Data cleaning and preparation
data <- data %>% 
  mutate(Group_size = ifelse(Group_size == "pair", "pair", Group_size)) %>%
  mutate(Group_size = ifelse(Group_size == "Group", "Group", as.character(Group_size))) %>%
  mutate(Group_size = factor(Group_size, levels = unique(Group_size))) %>%
  filter(!is.na(Group_size), !is.na(feeding), !is.na(robbery))

# Increase font size using theme
font_size <- 20

#Y axis limitation
y_min <- min(data$feeding, data$robbery)
y_max <- max(data$feeding, data$robbery)

# Convert Group_size to ranks for Spearman's correlation
data <- data %>%
  mutate(Group_size_rank = as.numeric(factor(Group_size, levels = unique(Group_size))))

# Calculate Spearman's rank correlation Feeding
spearman_corr_Feed_Group <- cor(data$Group_size_rank, data$feeding, method = "spearman")

# Calculate Spearman's rank correlation Robbery
spearman_corr_Robb_Group <- cor(data$Group_size_rank, data$robbery, method = "spearman")

# Box plot with jitter for correlation between Group Size and Feeding
ggplot(data, aes(x = Group_size, y = feeding)) +
  scale_x_discrete(limits = c("Single", "Pair", "Group")) +
  geom_boxplot(outlier.shape = NA, width=0.55) +
  geom_jitter(aes(color = Group_size), width = 0.2, height = 0.1, alpha = 0.5) +
  scale_color_manual(values = c("Single" = "lightgreen", "Pair" = "green", "Group" = "darkgreen")) +
  # 평균(=비율) 포인트 + 신뢰구간(정규근사)
  stat_summary(fun = mean, geom = "point", size = 3.5, shape = 21, fill = "white", color = "black") +
  stat_summary(fun.data = mean_cl_normal, geom = "errorbar", width = 0.15, linewidth = 0.7) +
  scale_color_manual(values = c("Single"="lightgreen","Pair"="green","Group"="darkgreen")) +
  scale_y_continuous(breaks = seq(0,1,0.25), limits = c(0,1)) +
  labs(title = paste("Correlation between Group Size and Feeding (Spearman r =", round(spearman_corr_Feed_Group, 2), ")"),
       x = "Group Size", y = "Feeding") +
  theme_minimal() +
  theme(axis.text = element_text(size = font_size + 3),
        axis.title = element_text(size = font_size + 3),
        plot.title = element_text(size = font_size + 5))+
  theme(legend.position = 'none')

# Box plot with jitter for correlation between Group Size and Robbery
ggplot(data, aes(x = Group_size, y = robbery)) +
  scale_x_discrete(limits=c("Single", "Pair", "Group")) +
  geom_boxplot(outlier.shape = NA, width=0.55) +
  geom_jitter(aes(color = Group_size), width = 0.2, height = 0.1, alpha = 0.5) +
  scale_color_manual(values = c("Single" = "lightgreen", "Pair" = "green", "Group" = "darkgreen")) +
  # 평균(=비율) 포인트 + 신뢰구간(정규근사)
  stat_summary(fun = mean, geom = "point", size = 3.5, shape = 21, fill = "white", color = "black") +
  stat_summary(fun.data = mean_cl_normal, geom = "errorbar", width = 0.15, linewidth = 0.7) +
  scale_color_manual(values = c("Single"="lightgreen","Pair"="green","Group"="darkgreen")) +
  scale_y_continuous(breaks = seq(0,1,0.25), limits = c(0,1)) +
  labs(title = paste("Correlation between Group Size and Robbery (Spearman r =", round(spearman_corr_Robb_Group, 2), ")"),
       x = "Group Size", y = "Robbery") +
  theme_minimal()+
  theme(axis.text = element_text(size = font_size + 3),
        axis.title = element_text(size = font_size + 3),
        plot.title = element_text(size = font_size + 5))+
  theme(legend.position = 'none')

# Perform ANOVA
anova_model_Feed_Group <- aov(feeding ~ Group_size, data = data)
anova_summary_Feed_Group <- summary(anova_model_Feed_Group)

# Extract F-value and p-value from ANOVA summary
f_value_Feed_Group <- anova_summary_Feed_Group[[1]]$`F value`[1]
p_value_Feed_Group <- anova_summary_Feed_Group[[1]]$`Pr(>F)`[1]

# Bar plot for ANOVA results
ANOVA_Group_size_Feeding <- ggplot(data, aes(x = Group_size, y = feeding)) +
  scale_x_discrete(limits=c("Single", "Pair", "Group")) +
  stat_summary(fun = mean, geom = "bar", aes(fill = Group_size), color = "black") +
  scale_fill_manual(values = c("Single" = "lightgreen", "Pair" = "green", "Group" = "darkgreen")) +
  labs(title = paste("Feeding by Group Size (F =", round(f_value_Feed_Group, 2), ", p =", format(p_value_Feed_Group, digits = 2), ")"),
       x = "Group Size", y = "Average Feeding") +
  ylim(y_min, y_max) +
  theme_minimal()+
  theme(axis.text = element_text(size = font_size + 3),
        axis.title = element_text(size = font_size + 3),
        plot.title = element_text(size = font_size + 5))+
  theme(legend.position = 'none')
ANOVA_Group_size_Feeding

# Perform ANOVA
anova_model_Robb_Group <- aov(robbery ~ Group_size, data = data)
anova_summary_Robb_Group <- summary(anova_model_Robb_Group)

# Extract F-value and p-value from ANOVA summary
f_value_Robb_Group <- anova_summary_Robb_Group[[1]]$`F value`[1]
p_value_Robb_Group <- anova_summary_Robb_Group[[1]]$`Pr(>F)`[1]

# Bar plot for ANOVA results
ANOVA_Group_size_Robbery <- ggplot(data, aes(x = Group_size, y = robbery)) +
  scale_x_discrete(limits=c("Single", "Pair", "Group")) +
  stat_summary(fun = mean, geom = "bar", aes(fill = Group_size), color = "black") +
  scale_fill_manual(values = c("Single" = "lightgreen", "Pair" = "green", "Group" = "darkgreen")) +
  labs(title = paste("Robbery by Group Size (F =", round(f_value_Robb_Group, 2), ", p =", format(p_value_Robb_Group, digits = 2), ")"),
       x = "Group Size", y = "Average Robbery") +
  ylim(y_min, y_max) +
  theme_minimal()+
  theme(axis.text = element_text(size = font_size + 3),
        axis.title = element_text(size = font_size + 3),
        plot.title = element_text(size = font_size + 5))+
  theme(legend.position = 'none')
ANOVA_Group_size_Robbery
grid.arrange(ANOVA_Group_size_Feeding, ANOVA_Group_size_Robbery, ncol = 2)


#~~~~~~~~~~~~~날씨~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~`~~~~~~
# Perform ANOVA
anova_model_weather <- aov(feeding ~ weather, data = data)
anova_summary_weather <- summary(anova_model_weather)

# Extract F-value and p-value from ANOVA summary
f_value_weather <- anova_summary_weather[[1]]$`F value`[1]
p_value_weather <- anova_summary_weather[[1]]$`Pr(>F)`[1]

# Bar plot for ANOVA results
ggplot(data, aes(x = weather, y = feeding)) +
  stat_summary(fun = mean, geom = "bar", aes(fill = weather), color = "black") +
  scale_fill_manual(values = c("Cloudy" = "lightgreen", "Rainy" = "green", "Sunny" = "darkgreen")) +
  labs(title = paste("Feeding Behavior by Weather Condition (F =", round(f_value_weather, 2), ", p =", format(p_value_weather, digits = 2), ")"),
       x = "Weather Condition", y = "Average Feeding") +
  ylim(y_min, y_max) +
  theme_minimal()+
  theme(axis.text = element_text(size = font_size + 3),
        axis.title = element_text(size = font_size + 3),
        plot.title = element_text(size = font_size + 5))+
  theme(legend.position = 'none')

# Perform ANOVA
anova_model_Robb_weather <- aov(robbery ~ weather, data = data)
anova_summary_Robb_weather <- summary(anova_model_Robb_weather)

# Extract F-value and p-value from ANOVA summary
f_value_Robb_weather <- anova_summary_Robb_weather[[1]]$`F value`[1]
p_value_Robb_weather <- anova_summary_Robb_weather[[1]]$`Pr(>F)`[1]

# Bar plot for ANOVA results
ggplot(data, aes(x = weather, y = robbery)) +
  stat_summary(fun = mean, geom = "bar", aes(fill = weather), color = "black") +
  scale_fill_manual(values = c("Cloudy" = "lightgreen", "Rainy" = "green", "Sunny" = "darkgreen")) +
  labs(title = paste("Robbery Behavior by Weather Condition (F =", round(f_value_Robb_weather, 2), ", p =", format(p_value_Robb_weather,digits = 2), ")"),
       x = "Weather Condition", y = "Average Robbery") +
  ylim(y_min, y_max) +
  theme_minimal()+
  theme(axis.text = element_text(size = font_size + 3),
        axis.title = element_text(size = font_size + 3),
        plot.title = element_text(size = font_size + 5))+
  theme(legend.position = 'none')

#~~~~~~~~~~~~~~~~~~~~~~~~~나이 별~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~``

# Data cleaning and preparation
data <- data %>% 
  mutate(feeding = as.numeric(feeding),  # Ensure feeding is numeric
         age = as.factor(age)) %>%       # Convert age to factor
  filter(!is.na(age), !is.na(feeding), !is.na(robbery))   # Remove rows with NA in age or feeding

# Convert Age to ranks for Spearman's correlation
data <- data %>%
  mutate(age_rank = as.numeric(factor(age, levels = unique(age))))

# Calculate Spearman's rank correlation Feeding
spearman_corr_Feed_Age <- cor(data$age_rank, data$feeding, method = "spearman")

# Calculate Spearman's rank correlation Robbery
spearman_corr_Robb_Age <- cor(data$age_rank, data$robbery, method = "spearman")

# Box plot with jitter for correlation between Group Size and Feeding
ggplot(data, aes(x = age, y = feeding)) +
  scale_x_discrete(limits=c("Child", "Child and Adult", "Adult", "Old")) +
  geom_boxplot() +
  geom_jitter(aes(color = age), width = 0.2, height = 0.1, alpha = 0.5) +
  scale_color_manual(values = c("Child" = "lightgreen", "Child and Adult" = "green", "Adult" = "darkgreen", "Old" = 'black')) +
  # 평균(=비율) 포인트 + 신뢰구간(정규근사)
  stat_summary(fun = mean, geom = "point", size = 3.5, shape = 21, fill = "white", color = "black") +
  stat_summary(fun.data = mean_cl_normal, geom = "errorbar", width = 0.15, linewidth = 0.7) +
  scale_color_manual(values = c("Child" = "lightgreen", "Child and Adult" = "green", "Adult" = "darkgreen", "Old" = 'black')) +
  scale_y_continuous(breaks = seq(0,1,0.25), limits = c(0,1)) +
  labs(title = paste("Correlation between Age and Feeding (Spearman r =", round(spearman_corr_Feed_Age, 2), ")"),
       x = "Age", y = "Feeding") +
  theme_minimal()+
  theme(axis.text = element_text(size = font_size + 3),
        axis.title = element_text(size = font_size + 3),
        plot.title = element_text(size = font_size + 5))+
  theme(legend.position = 'none')

# Box plot with jitter for correlation between Group Size and Robbery
ggplot(data, aes(x = age, y = robbery)) +
  scale_x_discrete(limits=c("Child", "Child and Adult", "Adult", "Old")) +
  geom_boxplot() +
  geom_jitter(aes(color = age), width = 0.2, height = 0.1, alpha = 0.5) +
  scale_color_manual(values = c("Child" = "lightgreen", "Child and Adult" = "green", "Adult" = "darkgreen", "Old" = 'black')) +
  # 평균(=비율) 포인트 + 신뢰구간(정규근사)
  stat_summary(fun = mean, geom = "point", size = 3.5, shape = 21, fill = "white", color = "black") +
  stat_summary(fun.data = mean_cl_normal, geom = "errorbar", width = 0.15, linewidth = 0.7) +
  scale_color_manual(values = c("Child" = "lightgreen", "Child and Adult" = "green", "Adult" = "darkgreen", "Old" = 'black')) +
  scale_y_continuous(breaks = seq(0,1,0.25), limits = c(0,1)) +
  labs(title = paste("Correlation between Age and Robbery (Spearman r =", round(spearman_corr_Robb_Age, 2), ")"),
       x = "Age", y = "Robbery") +
  theme_minimal()+
  theme(axis.text = element_text(size = font_size + 3),
        axis.title = element_text(size = font_size + 3),
        plot.title = element_text(size = font_size + 5))+
  theme(legend.position = 'none')

# Perform ANOVA
anova_model_Age_Feed <- aov(feeding ~ age, data = data)
anova_summary_Age_Feed <- summary(anova_model_Age_Feed)

# Extract F-value and p-value from ANOVA summary
f_value_Age_Feed <- anova_summary_Age_Feed[[1]]$`F value`[1]
p_value_Age_Feed <- anova_summary_Age_Feed[[1]]$`Pr(>F)`[1]

# Bar plot for ANOVA results
ggplot(data, aes(x = age, y = feeding)) +
  scale_x_discrete(limits=c("Child", "Child and Adult", "Adult", "Old")) +
  stat_summary(fun = mean, geom = "bar", aes(fill = age), color = "black") +
  scale_fill_manual(values = c("Child" = "lightgreen", "Child and Adult" = "green", "Adult" = "darkgreen", "Old" = 'black')) +
  labs(title = paste("Feeding by Age (F =", round(f_value_Age_Feed, 2), ", p =", format(p_value_Age_Feed, digits = 2), ")"),
       x = "Age", y = "Average Feeding") +
  ylim(y_min, y_max) +
  theme_minimal()+
  theme(axis.text = element_text(size = font_size + 3),
        axis.title = element_text(size = font_size + 3),
        plot.title = element_text(size = font_size + 5))+
  theme(legend.position = 'none')

# Perform ANOVA
anova_model_Age_Robb <- aov(robbery ~ age, data = data)
anova_summary_Age_Robb <- summary(anova_model_Age_Robb)

# Extract F-value and p-value from ANOVA summary
f_value_Age_Robb <- anova_summary_Age_Robb[[1]]$`F value`[1]
p_value_Age_Robb <- anova_summary_Age_Robb[[1]]$`Pr(>F)`[1]

# Bar plot for ANOVA results
ggplot(data, aes(x = age, y = robbery)) +
  scale_x_discrete(limits=c("Child", "Child and Adult", "Adult", "Old")) +
  stat_summary(fun = mean, geom = "bar", aes(fill = age), color = "black") +
  scale_fill_manual(values = c("Child" = "lightgreen", "Child and Adult" = "green", "Adult" = "darkgreen", "Old" = 'black')) +
  labs(title = paste("Robbery by Age (F =", round(f_value_Age_Robb, 2), ", p =", format(p_value_Age_Robb, digits = 2), ")"),
       x = "Age", y = "Average Robbery") +
  ylim(y_min, y_max) +
  theme_minimal()+
  theme(axis.text = element_text(size = font_size + 3),
        axis.title = element_text(size = font_size + 3),
        plot.title = element_text(size = font_size + 5))+
  theme(legend.position = 'none')
#~~~~~~~~~~~~~~~~~~~~~~유동인구~~~~`~~~~~~~~~~~~~~

data <- data %>% 
  mutate(feeding = as.numeric(feeding),
         robbery = as.numeric(robbery),# Ensure feeding is numeric
         visitor_density = as.factor(visitor_density)) %>%  # Convert visitor_density to factor
  filter(!is.na(visitor_density), !is.na(feeding), !is.na(robbery))  # Remove rows with NA in visitor_density or feeding

# Convert visitor_density to ranks for Spearman's correlation
data <- data %>%
  mutate(visitor_density_rank = as.numeric(factor(visitor_density, levels = unique(visitor_density))))

# Calculate Spearman's rank correlation
spearman_corr_Feed_Visitor <- cor(data$visitor_density_rank, data$feeding, method = "spearman")

# Box plot with jitter for correlation between Visitor Density and Feeding
ggplot(data, aes(x = visitor_density, y = feeding)) +
  scale_x_discrete(limits=c("Low", "Middle", "High")) +
  geom_boxplot() +
  geom_jitter(aes(color = visitor_density), width = 0.2, height = 0.1, alpha = 0.5) +
  scale_color_manual(values = c("Low" = "lightgreen", "Middle" = "green", "High" = "darkgreen")) +
  # 평균(=비율) 포인트 + 신뢰구간(정규근사)
  stat_summary(fun = mean, geom = "point", size = 3.5, shape = 21, fill = "white", color = "black") +
  stat_summary(fun.data = mean_cl_normal, geom = "errorbar", width = 0.15, linewidth = 0.7) +
  scale_color_manual(values = c("Low" = "lightgreen", "Middle" = "green", "High" = "darkgreen")) +
  scale_y_continuous(breaks = seq(0,1,0.25), limits = c(0,1)) +
  labs(title = paste("Correlation between Visitor Density and Feeding (Spearman r =", round(spearman_corr_Feed_Visitor, 2), ")"),
       x = "Visitor Density", y = "Feeding") +
  theme_minimal()+
  theme(axis.text = element_text(size = font_size + 3),
        axis.title = element_text(size = font_size + 3),
        plot.title = element_text(size = font_size + 5))+
  theme(legend.position = 'none')

# Calculate Spearman's rank correlation
spearman_corr_Robb_Visitor <- cor(data$visitor_density_rank, data$robbery, method = "spearman")

# Box plot with jitter for correlation between Visitor Density and robbery
ggplot(data, aes(x = visitor_density, y = robbery)) +
  scale_x_discrete(limits=c("Low", "Middle", "High")) +
  geom_boxplot() +
  geom_jitter(aes(color = visitor_density), width = 0.2, height = 0.1, alpha = 0.5) +
  scale_color_manual(values = c("Low" = "lightgreen", "Middle" = "green", "High" = "darkgreen")) +
  # 평균(=비율) 포인트 + 신뢰구간(정규근사)
  stat_summary(fun = mean, geom = "point", size = 3.5, shape = 21, fill = "white", color = "black") +
  stat_summary(fun.data = mean_cl_normal, geom = "errorbar", width = 0.15, linewidth = 0.7) +
  scale_color_manual(values = c("Low" = "lightgreen", "Middle" = "green", "High" = "darkgreen")) +
  scale_y_continuous(breaks = seq(0,1,0.25), limits = c(0,1)) +
  labs(title = paste("Correlation between Visitor Density and robbery (Spearman r =", round(spearman_corr_Robb_Visitor, 2), ")"),
       x = "Visitor Density", y = "Robbery") +
  theme_minimal()+
  theme(axis.text = element_text(size = font_size + 3),
        axis.title = element_text(size = font_size + 3),
        plot.title = element_text(size = font_size + 5))+
  theme(legend.position = 'none')

# Perform ANOVA
anova_model_Visitor <- aov(feeding ~ visitor_density, data = data)
anova_summary_Visitor <- summary(anova_model_Visitor)

# Extract F-value and p-value from ANOVA summary
f_value_Visitor <- anova_summary_Visitor[[1]]$`F value`[1]
p_value_Visitor <- anova_summary_Visitor[[1]]$`Pr(>F)`[1]

# Bar plot for ANOVA results
ggplot(data, aes(x = visitor_density, y = feeding)) +
  scale_x_discrete(limits=c("Low", "Middle", "High")) +
  stat_summary(fun = mean, geom = "bar", aes(fill = visitor_density), color = "black") +
  scale_fill_manual(values = c("Low" = "lightgreen", "Middle" = "green", "High" = "darkgreen")) +
  labs(title = paste("Feeding by Visitor Density (F =", round(f_value_Visitor, 2), ", p =", format(p_value_Visitor, digits = 2), ")"),
       x = "Visitor", y = "Average Feeding") +
  ylim(y_min, y_max) +
  theme_minimal()+
  theme(axis.text = element_text(size = font_size + 3),
        axis.title = element_text(size = font_size + 3),
        plot.title = element_text(size = font_size + 5))+
  theme(legend.position = 'none')

# Perform ANOVA
anova_model_Robb_Visitor <- aov(robbery ~ visitor_density, data = data)
anova_summary_Robb_Visitor <- summary(anova_model_Robb_Visitor)

# Extract F-value and p-value from ANOVA summary
f_value_Robb_Visitor <- anova_summary_Robb_Visitor[[1]]$`F value`[1]
p_value_Robb_Visitor <- anova_summary_Robb_Visitor[[1]]$`Pr(>F)`[1]

ggplot(data, aes(x = visitor_density, y = robbery)) +
  scale_x_discrete(limits=c("Low", "Middle", "High")) +
  stat_summary(fun = mean, geom = "bar", aes(fill = visitor_density), color = "black") +
  scale_fill_manual(values = c("Low" = "lightgreen", "Middle" = "green", "High" = "darkgreen")) +
  labs(title = paste("Robbery by Visitor Density (F =", round(f_value_Robb_Visitor, 2), ", p =", format(p_value_Robb_Visitor, digits = 2), ")"),
       x = "Visitor", y = "Average Robbery") +
  ylim(y_min, y_max) +
  theme_minimal()+
  theme(axis.text = element_text(size = font_size + 3),
        axis.title = element_text(size = font_size + 3),
        plot.title = element_text(size = font_size + 5))+
  theme(legend.position = 'none')
#~~~~~~~~~~~~~~~~~~~먹이 종류~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
food_type_colors <- brewer.pal(n = length(unique(data$food_type)), name = "GnBu")

# Data cleaning and preparation
data <- data %>% 
  mutate(feeding = as.numeric(feeding),  # Ensure feeding is numeric
         robbery = as.numeric(robbery),  # Ensure robbery is numeric
         food_type = as.factor(food_type)) %>%  # Convert food_type to factor
  filter(!is.na(food_type), !is.na(feeding), !is.na(robbery))  # Remove rows with NA in food_type, feeding, or robbery

# Convert food_type to ranks for Spearman's correlation
data <- data %>%
  mutate(food_type_rank = as.numeric(factor(food_type, levels = unique(food_type))))

# Calculate Spearman's rank correlation for feeding
spearman_corr_feeding <- cor(data$food_type_rank, data$feeding, method = "spearman")

# Perform ANOVA for feeding
anova_model_feeding <- aov(feeding ~ food_type, data = data)
anova_summary_feeding <- summary(anova_model_feeding)

# Extract F-value and p-value for feeding
f_value_feeding <- anova_summary_feeding[[1]]$`F value`[1]
p_value_feeding <- anova_summary_feeding[[1]]$`Pr(>F)`[1]

# Calculate Spearman's rank correlation for robbery
spearman_corr_robbery <- cor(data$food_type_rank, data$robbery, method = "spearman")

# Perform ANOVA for robbery
anova_model_robbery <- aov(robbery ~ food_type, data = data)
anova_summary_robbery <- summary(anova_model_robbery)

# Extract F-value and p-value for robbery
f_value_robbery <- anova_summary_robbery[[1]]$`F value`[1]
p_value_robbery <- anova_summary_robbery[[1]]$`Pr(>F)`[1]

# Create the Feeding ANOVA plot
plot_feeding <- ggplot(data, aes(x = food_type, y = feeding)) +
  stat_summary(fun = mean, geom = "bar", aes(fill = as.numeric(as.factor(food_type))), color = "black") +
  scale_fill_gradient(low = "lightgreen", high = "blue") +
  labs(title = paste("Feeding Behavior by Food Type (F =", round(f_value_feeding, 2), ", p =", format(p_value_feeding, digits = 2), ")"),
       x = "Food Type", y = "Average Feeding") +
  ylim(y_min, y_max) +
  theme_minimal()+
  theme(axis.text = element_text(size = font_size + 3),
        axis.title = element_text(size = font_size + 3),
        plot.title = element_text(size = font_size + 5))+
  theme(legend.position = 'none')

plot_feeding

# Create the Robbery ANOVA plot
plot_robbery <- ggplot(data, aes(x = food_type, y = robbery)) +
  stat_summary(fun = mean, geom = "bar", aes(fill = as.numeric(as.factor(food_type))), color = "black") +
  scale_fill_gradient(low = "lightgreen", high = "blue") +
  labs(title = paste("Robbery Behavior by Food Type (F =", round(f_value_robbery, 2), ", p =", format(p_value_robbery, digits = 2), ")"),
       x = "Food Type", y = "Average Robbery") +
  ylim(y_min, y_max) +
  theme_minimal()+
  theme(axis.text = element_text(size = font_size + 3),
        axis.title = element_text(size = font_size + 3),
        plot.title = element_text(size = font_size + 5))+
  theme(legend.position = 'none')

plot_robbery

# Box plot with jitter for correlation between Food type and Feeding
ggplot(data, aes(x = food_type, y = feeding)) +
  geom_boxplot() +
  scale_fill_gradient(low = "lightgreen", high = "blue") +
  geom_jitter(aes(color = food_type), width = 0.2, height = 0.1, alpha = 0.5) +
  scale_color_manual(values = food_type_colors) +
  # 평균(=비율) 포인트 + 신뢰구간(정규근사)
  stat_summary(fun = mean, geom = "point", size = 3.5, shape = 21, fill = "white", color = "black") +
  stat_summary(fun.data = mean_cl_normal, geom = "errorbar", width = 0.15, linewidth = 0.7) +
  scale_color_manual(values = food_type_colors) +
  scale_y_continuous(breaks = seq(0,1,0.25), limits = c(0,1)) +
  labs(title = paste("Correlation between Food Type and Feeding (Spearman r =", round(spearman_corr_feeding, 2), ")"),
       x = "Food Type", y = "Feeding") +
  theme_minimal() +
  theme(axis.text = element_text(size = font_size + 3),
        axis.title = element_text(size = font_size + 3),
        plot.title = element_text(size = font_size + 5))+
  theme(legend.position = 'none')

# Box plot with jitter for correlation between Food type and Robbery
ggplot(data, aes(x = food_type, y = robbery)) +
  geom_boxplot() +
  scale_fill_gradient(low = "lightgreen", high = "blue") +
  geom_jitter(aes(color = food_type), width = 0.2, height = 0.1, alpha = 0.5) +
  scale_color_manual(values = food_type_colors) +
  # 평균(=비율) 포인트 + 신뢰구간(정규근사)
  stat_summary(fun = mean, geom = "point", size = 3.5, shape = 21, fill = "white", color = "black") +
  stat_summary(fun.data = mean_cl_normal, geom = "errorbar", width = 0.15, linewidth = 0.7) +
  scale_color_manual(values = food_type_colors) +
  scale_y_continuous(breaks = seq(0,1,0.25), limits = c(0,1)) +
  labs(title = paste("Correlation between Food Type and Robbery (Spearman r =", format(spearman_corr_robbery, digits = 2), ")"),
       x = "Food Type", y = "Robbery") +
  theme_minimal() +
  theme(axis.text = element_text(size = font_size + 3),
        axis.title = element_text(size = font_size + 3),
        plot.title = element_text(size = font_size + 5))+
  theme(legend.position = 'none')

#~~~~~~~~~~~~~~~위치~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Data cleaning and preparation
data <- data %>% 
  mutate(feeding = as.numeric(feeding),  # Ensure feeding is numeric
         robbery = as.numeric(robbery),  # Ensure robbery is numeric
         place = as.factor(place),
         kiosk = ifelse(place %in% c("Polar bears", "Cheetah"), "With kiosk", "Without kiosk")) %>%  # Create kiosk variable
  filter(!is.na(place), !is.na(feeding), !is.na(robbery))  # Remove rows with NA in place, feeding, or robbery
# Convert place to ranks for Spearman's correlation
data <- data %>%
  mutate(place_rank = as.numeric(factor(place, levels = unique(place))))

# Calculate Spearman's rank correlation for feeding
spearman_corr_feeding <- cor(data$place_rank, data$feeding, method = "spearman")

# Perform ANOVA for feeding
anova_model_feeding <- aov(feeding ~ place, data = data)
anova_summary_feeding <- summary(anova_model_feeding)

# Extract F-value and p-value for feeding
f_value_feeding <- anova_summary_feeding[[1]]$`F value`[1]
p_value_feeding <- anova_summary_feeding[[1]]$`Pr(>F)`[1]

# Calculate Spearman's rank correlation for robbery
spearman_corr_robbery <- cor(data$place_rank, data$robbery, method = "spearman")

# Perform ANOVA for robbery
anova_model_robbery <- aov(robbery ~ place, data = data)
anova_summary_robbery <- summary(anova_model_robbery)

# Extract F-value and p-value for robbery
f_value_robbery <- anova_summary_robbery[[1]]$`F value`[1]
p_value_robbery <- anova_summary_robbery[[1]]$`Pr(>F)`[1]

# Create the Feeding ANOVA plot
plot_feeding <- ggplot(data, aes(x = place, y = feeding)) +
  scale_x_discrete(limits = c("Polar bears", "Cheetah", "Nyala", "Budgerigars")) +
  stat_summary(fun = mean, geom = "bar", aes(fill = kiosk), color = "black") +
  scale_fill_manual(values = c("With kiosk" = "lightgreen", "Without kiosk" = "darkgreen")) +
  labs(title = paste("Feeding Behavior by Place (F =", round(f_value_feeding, 2), ", p =", round(p_value_feeding, 3), ")"),
       x = "Place", y = "Average Feeding  ", fill = "Kiosk") +
  ylim(y_min, y_max) +
  theme_minimal() +
  theme(axis.text = element_text(size = font_size + 3),
        axis.title = element_text(size = font_size + 3),
        plot.title = element_text(size = font_size + 5), 
        legend.text = element_text(size = 20),
        legend.title = element_text(size = 20))
  
plot_feeding

# Create the Robbery ANOVA plot
plot_robbery <- ggplot(data, aes(x = place, y = robbery, fill = place)) +
  scale_x_discrete(limits = c("Polar bears", "Cheetah", "Nyala", "Budgerigars")) +
  stat_summary(fun = mean, geom = "bar", aes(fill = kiosk), color = "black") +
  scale_fill_manual(values = c("With kiosk" = "lightgreen", "Without kiosk" = "darkgreen")) +
  labs(title = paste("Robbery Behavior by Place (F =", round(f_value_robbery, 2), ", p =", round(p_value_robbery, 3), ")"),
       x = "Place", y = "Average Robbery") +
  ylim(y_min, y_max) +
  theme_minimal()+
  theme(axis.text = element_text(size = font_size + 3),
        axis.title = element_text(size = font_size + 3),
        plot.title = element_text(size = font_size + 5), 
        legend.text = element_text(size = 20),
        legend.title = element_text(size = 20))+
  guides(fill=guide_legend(title="Kiosk"))

plot_robbery
