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

# Convert time column
crime_data$TIME.OCC <- sprintf("%04d", crime_data$TIME.OCC)
crime_data$TIME.OCC <- strptime(crime_data$TIME.OCC, format = "%H%M")
crime_data$Hour <- as.numeric(format(crime_data$TIME.OCC, "%H"))

# Filter valid rows
crime_data <- crime_data[!is.na(crime_data$Hour), ]

# 2. Classify Crime Type
crime_data$Crime.Type <- ifelse(grepl("ASSAULT|BATTERY|ROBBERY|HOMICIDE", crime_data$Crm.Cd.Desc, ignore.case = TRUE),
                                "Violent", "Property")

# Summarize Hourly Counts
hourly_counts <- crime_data %>%
  group_by(Hour, Crime.Type) %>%
  summarise(Count = n())

# .Visualize
print(ggplot(hourly_counts, aes(x = Hour, y = Count, fill = Crime.Type)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(title = "Crime Type Frequency by Hour",
       x = "Hour of Day", y = "Number of Crimes", fill = "Crime Type") +
  theme_minimal())

# Statistical Test
violent_hours <- crime_data$Hour[crime_data$Crime.Type == "Violent"]
property_hours <- crime_data$Hour[crime_data$Crime.Type == "Property"]

# Run t-test
t_test_result <- t.test(violent_hours, property_hours)
print(t_test_result)
