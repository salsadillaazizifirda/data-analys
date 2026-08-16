library(readxl)
library(dplyr)
library(lmtest)
library(car)
library(nortest)
library(moments)
library(MASS)

data_clean <- read_excel(
  "D:/sertifikasi data analys unib/2/dataset_clean.xlsx"
)

#Transformasi Refleksi + Log
#==================================================

# pastikan tidak ada missing
summary(data_clean$Post_Semester_GPA)

# nilai maksimum
max_y <- max(data_clean$Post_Semester_GPA, na.rm = TRUE)

# refleksi + log
data_clean$log_reflect_gpa <- log(max_y + 1 - data_clean$Post_Semester_GPA)

#Model Regresi
#==================================================

model_log_reflect <- lm(
  log_reflect_gpa ~ . - Student_ID - Burnout_Risk_Level -
    Post_Semester_GPA - log_gpa,
  data = data_clean
)

summary(model_log_reflect)

#Uji Multikolinearitas
#==================================================
vif(model_log_reflect)

#Uji Heteroskedastisitas
#==================================================
bptest(model_log_reflect)

#Uji Normalitas Residual
#==================================================
ks.test(
  scale(residuals(model_log_reflect)),
  "pnorm"
)
lillie.test(residuals(model_log_reflect))
ad.test(residuals(model_log_reflect))

#Skewness & Kurtosis Residual
#==================================================
skewness(residuals(model_log_reflect))
kurtosis(residuals(model_log_reflect))

#Visualisasi Residual
#==================================================

hist(
  residuals(model_log_reflect),
  main = "Histogram Residual Refleksi + Log",
  xlab = "Residual"
)

qqnorm(residuals(model_log_reflect))
qqline(residuals(model_log_reflect), col = "red")

plot(
  fitted(model_log_reflect),
  residuals(model_log_reflect),
  xlab = "Fitted Value",
  ylab = "Residual"
)
abline(h = 0, col = "red")

#Box-Cox (Perbandingan)
#==================================================

boxcox(
  lm(
    Post_Semester_GPA ~ . - Student_ID - Burnout_Risk_Level,
    data = data_clean
  )
)