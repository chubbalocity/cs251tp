# “Certain crime types are significantly more likely 
# to occur in specific premises.”

# This is testable using a chi-square test of independence 
# between Crm.Cd.Desc (crime type) and Premis.Desc 
#(location type). We’ll also visualize the top combinations 
#to make the insight clear.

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

# Convert date and time
crime_data$DATE.OCC <- as.POSIXct(crime_data$DATE.OCC, format = "%m/%d/%Y %I:%M:%S %p")
crime_data$TIME.OCC <- sprintf("%04d", crime_data$TIME.OCC)
crime_data$TIME.OCC <- strptime(crime_data$TIME.OCC, format = "%H%M")
crime_data$Hour <- as.numeric(format(crime_data$TIME.OCC, "%H"))

# Convert victim age
crime_data$Vict.Age <- as.numeric(crime_data$Vict.Age)

# Filter out incomplete rows
crime_data <- crime_data[!is.na(crime_data$DATE.OCC) &
                         !is.na(crime_data$Vict.Age) &
                         !is.na(crime_data$LAT) &
                         !is.na(crime_data$LON), ]

# Focused Subset for Analysis 
# Limit to top 10 crime types and top 10 premises for clarity
top_crimes <- names(sort(table(crime_data$Crm.Cd.Desc), decreasing = TRUE))[1:10]
top_premises <- names(sort(table(crime_data$Premis.Desc), decreasing = TRUE))[1:10]

subset_data <- crime_data %>%
  filter(Crm.Cd.Desc %in% top_crimes,
         Premis.Desc %in% top_premises)

#  Chi-Square Test
# Create contingency table
crime_premise_table <- table(subset_data$Crm.Cd.Desc, subset_data$Premis.Desc)

# Run chi-square test
chi_result <- chisq.test(crime_premise_table)

# Show result
print(chi_result)

# Visualize Top Combinations
# Count combinations
combo_counts <- subset_data %>%
  group_by(Crm.Cd.Desc, Premis.Desc) %>%
  summarise(Count = n()) %>%
  arrange(desc(Count))

# Plot top 20 combinations
top_combo <- combo_counts[1:20, ]

print(ggplot(top_combo, aes(x = reorder(Crm.Cd.Desc, -Count),
  y = Count, fill = Premis.Desc)) +
  geom_bar(stat = "identity", position = "dodge") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "Top Crime Type and Premise Combinations",
       x = "Crime Type", y = "Count", fill = "Premise"))
