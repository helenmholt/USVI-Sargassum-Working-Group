#10/14/2025
#USVI Sarg Working Group Evaluation

#load libraries 
library(tidyverse)
library(readxl)

#import data
sarg_WG_data <- read_excel("./data/USVI_WG_Evaluation.xlsx")

#Gemini prompt: 
#I want to evaluate the success of the working group using basic metrics of evaluating: number of people invited, number of ppl attending meetings, different entities represented (provided csv file)

#output: The working group can be evaluated using the following basic metrics from the data:Number of people invited: $13$Number of people attending at least one meeting (either general or working group): $11$Number of people attending at least one Working Group meeting: $10$Number of unique organizations represented: $6$Number of unique types of organizations represented: $4$ (local government, research/education, third party consulting, and research).

#follow up request: is there a way to use R studio to get these stats printed out and used in graphs 

#OUTPUT

# 3. Calculate Evaluation Metrics
metrics <- sarg_WG_data %>%
  summarise(
    total_invited = n(),
    attended_any_meet = sum(att > 0),
    attended_any_wg_meet = sum(WG_att > 0),
    unique_org = n_distinct(org),
    unique_types_org = n_distinct(type_org)
)


#### create a bar chart for type of org ####

#calc counts per type_of_org
org_counts <- sarg_WG_data %>%
  count(type_org, sort = TRUE) %>%
  mutate(type_org = factor(type_org, levels = type_org)) 

#plot
type_org_plot <- ggplot(org_counts, aes(x = type_org, y = n, fill = type_org)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = n), vjust = -0.5, size = 4) + 
  labs(
    title = "Working Group Representation by Organization Type",
    x = "Type of Organization",
    y = "Number of People Invited"
  ) +
  scale_fill_brewer(palette = "Set2") + #color palette
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1), #rotate x-labels
    legend.position = "none"
  )

print(type_org_plot)

ggsave("./outputs/type_org_plot.jpeg", width = 8, height = 6)

#### create a bar chart for attendance by org type ####

#calc mean number of meetings attended by someone from each type of org
WG_attendance_summary <- sarg_WG_data %>%
  group_by(type_org) %>%
  summarise(
    mean_meetings_attended = mean(WG_att, na.rm = TRUE),
    total_attendees = n()
  ) %>%
  ungroup() %>%
  mutate(type_org = reorder(type_org, mean_meetings_attended)) #order by mean attendance

#plot
avg_WG_attendence <- ggplot(WG_attendance_summary, aes(x = type_org, y = mean_meetings_attended, fill = type_org)) +
  geom_bar(stat = "identity") +
  geom_text(
    aes(label = round(mean_meetings_attended, 1)),
    vjust = -0.5, size = 4
  ) +
  labs(
    title = "Average Meeting Attendance by Organization Type",
    x = "Type of Organization",
    y = "Average Number of Working Group Meetings Attended"
  ) +
  scale_fill_brewer(palette = "Paired") +
  theme_bw() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none"
  )

print(avg_WG_attendence)

ggsave("./outputs/avg_WG_attendence.jpeg", width = 8, height = 6)

# ggsave("attendance_by_type.png", width = 8, height = 6)
