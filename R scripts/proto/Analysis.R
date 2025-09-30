setwd('/Users/ilsongjeon/Desktop/For_Job_Interviews/Crows/data')
library(ggplot2)
library(dplyr)

data <- read.csv('Crows_2.csv')
data_clean <- na.omit(data)
data$feeding <- factor(data_clean$feeding)
data$feeding_type <- factor(data_clean$feeding_type)
data$robbery <- factor(data_clean$robbery)
data$robbery_type <- factor(data_clean$robbery_type)
data$Group_size <- factor(data_clean$Group_size)



# Plotting Group Size vs Feeding
ggplot(data, aes(x = Group_size, fill = feeding)) + 
  geom_bar(position = "dodge") + 
  labs(title = "Group Size vs Feeding", x = "Group Size", y = "Count")

# Plotting Group Size vs Feeding Type
ggplot(data, aes(x = Group_size, fill = feeding_type)) + 
  geom_bar(position = "dodge") + 
  labs(title = "Group Size vs Feeding Type", x = "Group Size", y = "Count")

# Plotting Group Size vs Robbery
ggplot(data, aes(x = Group_size, fill = robbery)) + 
  geom_bar(position = "dodge") + 
  labs(title = "Group Size vs Robbery", x = "Group Size", y = "Count")

# Plotting Group Size vs Robbery Type
ggplot(data, aes(x = Group_size, fill = robbery_type)) + 
  geom_bar(position = "dodge") + 
  labs(title = "Group Size vs Robbery Type", x = "Group Size", y = "Count")

# Save or display the plots as needed