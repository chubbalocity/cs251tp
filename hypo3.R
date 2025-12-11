# Load Libraries
library(dplyr)
library(ggplot2)

# Load and Prepare Data
crime_data <- read.csv("C:/Users/ianch/OneDrive/CityU/CS251/TP/Crime_Data_from_2020_to_Present.csv",
                       stringsAsFactors = FALSE,
                       header = TRUE,
                       check.names = TRUE)

# Clean column names
names(crime_data) <- make.names(names(crime_data))

# Filter valid rows
crime_data <- crime_data[!is.na(crime_data$AREA.NAME) & !is.na(crime_data$Status.Desc), ]

# Chi-Square Test
status_table <- table(crime_data$AREA.NAME, crime_data$Status.Desc)
chi_status <- chisq.test(status_table)
print(chi_status)

# Visualize Resolution Rates by District
status_summary <- crime_data %>%
  group_by(AREA.NAME, Status.Desc) %>%
  summarise(Count = n()) %>%
  arrange(desc(Count))

print(ggplot(status_summary, aes(x = AREA.NAME, y = Count, fill = Status.Desc)) +
  geom_bar(stat = "identity", position = "fill") +
  labs(title = "Case Resolution Rates by District",
       x = "District", y = "Proportion", fill = "Status") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)))
