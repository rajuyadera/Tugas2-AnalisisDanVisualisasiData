
install.packages("ggplot2")
install.packages("dplyr")
install.packages("broom")
install.packages("ggpubr")
library(ggplot2)
library(dplyr)
library(broom)
library(ggpubr)
library(readxl)

#Sesuaikan folder path dengan data masing masing
data <- read_excel("project/semester_4/AnalisisDanVisualData/Tugas 2 - data_pendapatan.xlsx")

data_clean <- data %>%
  mutate(
    # Konversi ke numeric
    pendapatan = as.numeric(pendapatan),
    kebahagiaan = as.numeric(kebahagiaan)
  )

data_clean$pendapatan <- data_clean$pendapatan * 10000

# Histogram untuk variabel terikat (kebahagiaan)
ggplot(data_clean, aes(x=kebahagiaan))+
  geom_histogram(bins = 15, fill= "blue", color="black", alpha=0.7)+
  labs(title = "Histogram Kebahagiaan", x="Kebahagiaan", y= "frequency")+
  theme_minimal()

#Scatter Plot
ggplot(data_clean, aes(x= pendapatan, y = kebahagiaan))+
  geom_point(color = "green")+
  labs(title = "Scatter plot pendapatan vs kebahagiaan",
       x = "Pendapatan", y = "Kebahagiaan")+
  theme_minimal()

# Regresi Linear
model <- lm(kebahagiaan ~ pendapatan, data = data_clean)
summary(model)

intercept <- coef(model)[1]
coefficients <- coef(model)[2]
rsquared <- summary(model)$r.squared

cat("Persamaan regresi, Y = ", intercept, "+", coefficients, "X\n")
cat("Koefisien determinasi : ", rsquared, "\n")

# Cek Homoskedastisitas
plot(model, which = 1)

#Visualisasikan hasil regresi menggunakan grafik
ggplot(data_clean, aes(x = pendapatan, y = kebahagiaan))+
  geom_point(color = "green", alpha = 0.7)+
  geom_smooth(method = "lm", color="yellow")+
  labs(title = "Regression Analysis: Pendapatan vs Kebahagiaan",
       x = "pendapatan", y = "kebahagiaan")+
  annotate("text", x = 5, y = 2,
           label = paste("Y=", round(coef(model)[1],2), "+", round(coef(model)[2],2), "X"), color = "darkred")+
  theme_minimal()
