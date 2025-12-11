# === 0. Load Libraries ===
library(dplyr)
library(ggplot2)

# === 1. Load and Prepare Data ===
crime_data <- read.csv("C:/Users/ianch/OneDrive/CityU/CS251/TP/Crime_Data_from_2020_to_Present.csv",
                       stringsAsFactors = FALSE,
                       header = TRUE,
                       check.names = TRUE)

# Clean column names
names(crime_data) <- make.names(names(crime_data))

# Filter valid rows
crime_data <- crime_data[!is.na(crime_data$Crm.Cd) & !is.na(crime_data$Premis.Desc), ]

# === 2. Create Numeric Crime Code and Factor Premise ===
crime_data$CrmCdNum <- as.numeric(crime_data$Crm.Cd)
crime_data$Premis.Desc <- as.factor(crime_data$Premis.Desc)

# Optional: Filter to top 10 premises for clarity
top_premises <- names(sort(table(crime_data$Premis.Desc), decreasing = TRUE))[1:10]
filtered_data <- crime_data %>% filter(Premis.Desc %in% top_premises)

# === 3. Linear Model ===
lm_model <- lm(CrmCdNum ~ Premis.Desc, data = filtered_data)
summary(lm_model)

# === 4. ANOVA ===
anova_model <- aov(CrmCdNum ~ Premis.Desc, data = filtered_data)
summary(anova_model)

# === 5. Visualize Crime Code Distribution by Premise ===
print(ggplot(filtered_data, aes(x = Premis.Desc, y = CrmCdNum)) +
  geom_boxplot(fill = "steelblue") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "Crime Code Distribution by Premise",
       x = "Premise Type", y = "Crime Code"))
