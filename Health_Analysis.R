# Health Data Analysis in R
# Author: Samuel Adebusuyi
# Plymouth NHS Trust — Patient Analysis

library(ggplot2)

# Patient dataset
patient_name <- c("Amina Bello","Chidi Okafor","Fatima Yusuf",
                  "David Eze","Grace Adamu","Ibrahim Musa",
                  "Ngozi Obi","Samuel Dada","Aisha Garba","Emeka Nwosu")
age <- c(45,52,38,61,29,55,43,67,35,48)
blood_pressure <- c(130,145,120,160,115,155,128,172,122,138)
cholesterol <- c(200,240,185,270,175,260,195,290,180,210)
blood_sugar <- c(95,110,88,130,82,125,91,145,85,105)
patients_df <- data.frame(patient_name, age, blood_pressure,
                          cholesterol, blood_sugar)

# Statistical summary
print(summary(patients_df))

# Correlation analysis
cat("Age vs BP correlation:", cor(patients_df$age, patients_df$blood_pressure), "\n")
cat("BP vs Cholesterol:", cor(patients_df$blood_pressure, patients_df$cholesterol), "\n")

# Risk stratification
patients_df$risk <- ifelse(patients_df$blood_pressure > 150, "High",
                    ifelse(patients_df$blood_pressure > 130, "Medium", "Normal"))

# Visualisation
ggplot(patients_df, aes(x=patient_name, y=blood_pressure, fill=risk)) +
  geom_bar(stat="identity") +
  scale_fill_manual(values=c("High"="red","Medium"="orange","Normal"="green")) +
  theme_minimal() +
  labs(title="Patient Blood Pressure by Risk Level",
       x="Patient", y="BP (mmHg)") +
  theme(axis.text.x=element_text(angle=45, hjust=1))
