library(dplyr)
library(ggplot2)
getwd()
data1 <- read.csv('student_lifestyle_dataset..csv')
data2 <- read.csv('student_habits_performance.csv')

#question 1 - describing data analysis 
lifestyle_habits <- data1 %>% 
  select(Social_Hours_Per_Day, Sleep_Hours_Per_Day, Physical_Activity_Hours_Per_Day) %>% 
  filter(complete.cases(.)) 
summary(lifestyle_habits)

#sleep hours graph
ggplot(lifestyle_habits, aes(x = Sleep_Hours_Per_Day)) +
  geom_histogram(binwidth = 0.3, fill = "#ADD8E5", color = "white", linewidth = 2) +
  geom_vline(xintercept = 7.5, linetype = "dashed", color = "darkblue", linewidth = 1)+
  labs(title = "Distribution of Daily Sleep Hours",
       x = "Sleep Hours Per Day",
       y = "Number of Students") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 18),
        axis.title.x = element_text(face = "bold", size = 12),
        axis.title.y = element_text(face = "bold", size = 12),
        panel.grid.major.x = element_blank(),
        panel.border = element_blank())

#social hours graph
ggplot(lifestyle_habits, aes(x = Social_Hours_Per_Day)) +
  geom_histogram(binwidth = 0.3, fill = "#C0FFC0", color = "white", linewidth = 2) +
  geom_vline(xintercept= 2.6, linetype = "dashed", color = "darkgreen", linewidth = 1)+
  labs(title = "Distribution of Daily Social Hours",
       x = "Social Hours Per Day",
       y = "Number of Students") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 18),
        axis.title.x = element_text(face = "bold", size = 12),
        axis.title.y = element_text(face = "bold", size = 12),
        panel.grid.major.x = element_blank(),
        panel.border = element_blank())

#physical activity hours
ggplot(lifestyle_habits, aes(x = Physical_Activity_Hours_Per_Day)) +
  geom_histogram(binwidth = 0.5, fill = "#B0C4DE", color = "white", linewidth = 2) +
  geom_vline(xintercept = 4.1, linetype = "dashed", color = "#5F9EA0", linewidth = 1) +
  labs(title = "Distribution of Daily Physical Activity Hours",
       x = "Physical Activity Hours Per Day",
       y = "Number of Students") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 18),
        axis.title.x = element_text(face = "bold", size = 12),
        axis.title.y = element_text(face = "bold", size = 12),
        panel.grid.major.x = element_blank(),
        panel.border = element_blank())


digital_habits <- data2 %>% 
  select(social_media_hours, netflix_hours) %>% 
  filter(complete.cases(.)) #filtering only full rows
digital_habits<- digital_habits %>% 
  mutate(digital_hours = social_media_hours + netflix_hours)
summary(digital_habits$digital_hours)

#screen time graph
ggplot(digital_habits, aes(x = digital_hours)) +
  geom_histogram(binwidth = 0.5, fill = "#FFB6C1", color = "white", linewidth = 2) +
  geom_vline(xintercept = 4.4, linetype = "dashed", color = "#C71585", linewidth = 1) +
  labs(title = "Distribution of Daily Screen Time",
       x = "Screen Time",
       y = "Number of Students") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 18),
        axis.title.x = element_text(face = "bold", size = 12),
        axis.title.y = element_text(face = "bold", size = 12),
        panel.grid.major.x = element_blank(),
        panel.border = element_blank())



#question 2  - checking the connection between physical activity hours per day and the students' grades
df_for_q2 <- data1 %>% #filtering the data frame
  select(Physical_Activity_Hours_Per_Day, Grades, Study_Hours_Per_Day) %>% 
  filter(!is.na(Physical_Activity_Hours_Per_Day)& !is.na(Grades) & !is.na(Study_Hours_Per_Day)) #removing NA 
grades_median <- median(df_for_q2$Grades) #calculating the median and the standars deviation of the grades and the physical activity of the students
grades_sd <- sd(df_for_q2$Grades)
excercise_median <-  median(df_for_q2$Physical_Activity_Hours_Per_Day)
excercise_sd <- sd(df_for_q2$Physical_Activity_Hours_Per_Day)

#נחשב את מתאם פירסון כדי בדוק את הקשר בין הנתונים
pearson_for_q2 <- cor.test(df_for_q2$Physical_Activity_Hours_Per_Day, df_for_q2$Grades, method = "pearson")
print(pearson_for_q2)

#אפיון המשתנים - שעות לימוד ביום ושעות פעילות גופנית 
study_hour_median <- median(df_for_q2$Study_Hours_Per_Day)
study_hour_sd <- sd(df_for_q2$Study_Hours_Per_Day)
#מתאם פירסון בין שעות הלימוד היומיות לבין שעות פעילות גופנית
pearson_study_hour_activity_hour <- cor.test(df_for_q2$Physical_Activity_Hours_Per_Day, df_for_q2$Study_Hours_Per_Day, method = "pearson")
print(pearson_study_hour_activity_hour)

#גרף לחלק השני של הניתוח
ggplot(df_for_q2, aes(x = Physical_Activity_Hours_Per_Day, y = Study_Hours_Per_Day))+
  geom_point(alpha = 0.5, color = "darkgreen")+
  geom_smooth(method = "lm", se = FALSE, color = "red")+
  labs( title = "Relationship between Physical Activity and Study Hours",
        x = "Physical Activity Hours Per Day",
        y = "Study Hours Per Day")+
  theme_minimal()+
  theme(plot.title = element_text(hjust = 0.5, face= "bold", size = 16),
        axis.title.x = element_text(face = "bold", size = 12),
        axis.title.y = element_text(face = "bold", size = 12),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank())
  
#question 3 - checking the connection between study hours and exam scores - bootstrap
study_data <- data2 %>% 
  select(study_hours_per_day, exam_score) %>% 
  filter(complete.cases(.))

N <- nrow(study_data)
B <- 2000
correlations <- vector("numeric", length = B)
set.seed(2025)
for (b in seq_len(B)) {
  sample_indices <- sample(seq_len(N), size = N, replace = TRUE)
  study_data_boot <- study_data[sample_indices, ]
  correlations[b] <- cor(study_data_boot$study_hours_per_day, study_data_boot$exam_score, method = "pearson")}
estimated_correlation <- mean(correlations)
confidence_interval <- quantile(correlations, probs = c(0.05, 0.95))
print(estimated_correlation)
print(confidence_interval)

ggplot(data.frame(correlations = correlations), aes(x = correlations)) +
  geom_density(fill = "#C6D2D9", color = "#4A6076", alpha = 0.8) +
  geom_vline(aes(xintercept = mean(correlations)),
             color = "#4A6076", linetype = "solid", linewidth = 1) +
  geom_vline(aes(xintercept = quantile(correlations, probs = 0.05)),
             color = "#8A9BAA", linetype = "dashed", linewidth = 1) +
  geom_vline(aes(xintercept = quantile(correlations, probs = 0.95)),
             color = "#8A9BAA", linetype = "dashed", linewidth = 1) +
  labs(title = "Bootstrap Sampling Distribution of Correlation",
       subtitle = "Correlation between Study Hours and Exam Score",
       x = "Correlation Coefficient (r)",
       y = "Density") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
        plot.subtitle = element_text(hjust = 0.5, size = 12, color = "#4A6076"),
        axis.title.x = element_text(face = "bold", size = 12),
        axis.title.y = element_text(face = "bold", size = 12),
        panel.grid.major = element_line(color = "grey90"),
        panel.grid.minor = element_blank())


#question 4 - relationship between students' habits and their stress level
stress_map <- c("Low" = 1, "Moderate" = 2, "High" = 3) #mapping results by numbers 
data1$Stress_Level_Num <- stress_map[data1$Stress_Level]

#making a function to use for every graph
plot_var <- function(data, xvar, yvar, xlab) {
  ggplot(data, aes_string(x = xvar, y = yvar)) +
    geom_point(alpha = 0.5, color = "darkgreen") +
    geom_smooth(method = "lm", se = FALSE, color = "red") +
    labs(
      title = paste("Relationship between", xlab, "and Stress Level"),
      x = xlab,
      y = "Stress Level (numeric)"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
      axis.title.x = element_text(face = "bold", size = 12),
      axis.title.y = element_text(face = "bold", size = 12),
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank()
    )
}
#making the specific graphs
p1 <- plot_var(data1, "Sleep_Hours_Per_Day", "Stress_Level_Num", "Sleep Hours Per Day")
p2 <- plot_var(data1, "Study_Hours_Per_Day", "Stress_Level_Num", "Study Hours Per Day")
p3 <- plot_var(data1, "Physical_Activity_Hours_Per_Day", "Stress_Level_Num", "Physical Activity Hours Per Day")

print(p1)
print(p2)
print(p3)


#question 5 - social media and grades - pearson
df1_reduced <- data1[, c("Social_Hours_Per_Day", "Grades")]
df2_reduced <- data2[, c("social_media_hours", "exam_score")]

cor_test1 <- cor.test(df1_reduced$Social_Hours_Per_Day, df1_reduced$Grades, method = "pearson")
cor_test2 <- cor.test(df2_reduced$social_media_hours, df2_reduced$exam_score, method = "pearson")

print(cor_test1)
print(cor_test2)

ggplot(df1_reduced, aes(x = Social_Hours_Per_Day, y = Grades)) +
  geom_point(alpha = 0.6, color = "#1f78b4") +
  geom_smooth(method = "lm", se = FALSE, color = "darkblue") +
  labs(
    title = "Social Media affects Grades (Lifestyle)",
    x = "Social Hours Per Day",
    y = "Grades"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
    axis.title.x = element_text(face = "bold", size = 12),
    axis.title.y = element_text(face = "bold", size = 12),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank()
  )

ggplot(df2_reduced, aes(x = social_media_hours, y = exam_score)) +
  geom_point(alpha = 0.6, color = "#1f78b4") +
  geom_smooth(method = "lm", se = FALSE, color = "darkblue") +
  labs(
    title = "Social Media affects on Grades",
    x = "Social Media Hours Per Day",
    y = "Exam Score"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
    axis.title.x = element_text(face = "bold", size = 12),
    axis.title.y = element_text(face = "bold", size = 12),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank()
  )

